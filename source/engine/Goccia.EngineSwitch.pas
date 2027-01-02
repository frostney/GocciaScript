{ The engines of one thread, and which of them is current (ADR 0387).

  An engine's state is its thread's threadvars (Goccia.ThreadState), and compiled code reads them where the thread has
  them, so one engine at a time can have them: the current one. The others' are saved in a block of memory each. A use
  of an engine makes it current and, when it took the thread from an engine that is in use further up the stack, gives
  the thread back as it ends. An engine displaced between two uses is left saved, so a host that stays with one engine
  for a while pays for one change. The only engine of a thread is always current: it has no block, and nothing is ever
  copied for it.

  What does not move: the thread-owned and thread-scratch threadvars, and the engine's own memory, whose addresses
  stay what they are. What another thread writes into an engine's threadvars (its deadline, its abort handle) is told
  where they went (Goccia.VM StopsLeaveThread). Every use of an engine is on the thread that made it.

  It need not be on that thread's own stack: a program can call from a coroutine or a fiber, which has a stack of its
  own. What keeps a script from running past the end of the stack are addresses in the engine's threadvars, so a use on
  another stack than they are for sets them for that one, and puts them back as it ends (ADR 0445). }

unit Goccia.EngineSwitch;

{$mode delphiunicode}{$H+}
{$I Goccia.Checks.inc}

interface

uses
  SysUtils,

  Goccia.NativeStackBounds,
  Goccia.ThreadState,
  Goccia.VM;

type
  TEngineState = class;

  { a use on a stack that the program made, and nothing tells where it ends }
  EStackWithoutEnd = class(Exception)
  public
    constructor Create;
  end;

  { one use of an engine, from BeginUse to EndUse }
  TEngineUse = record
  private
    { the engine that it took the thread from, in use itself: it gets the thread back }
    FBack: TEngineState;
    { the used engine's own count of nested calls, to which the use added that of FBack }
    FNesting: TNesting;
    { SetNestingFloor's before the use }
    FFloor: Integer;
    { it runs on another stack than the engine's limits were for, and gets them back }
    FMoved: Boolean;
    FWithoutEnd: Boolean;
  public
    { the use is inside another engine's, which gets the thread back }
    function Nested: Boolean; inline;
    { there is something to put back as it ends }
    function GivesBack: Boolean; inline;
    { BeginUse would have refused it: EStackWithoutEnd }
    property WithoutEnd: Boolean read FWithoutEnd;
  end;

  { a stack that an engine's use left for another one, and the engine's limits there. High 0: they are for one that the
    next use does not take for granted (MakeCurrent). HasLimits False: the engine was made on the other one }
  TLeftStack = record
    Low, High: NativeUInt;
    HasLimits: Boolean;
    Limits: TStackLimits;
  end;

  { one engine's place among its thread's. Made before the engine's threadvars are set up, ended after they were torn
    down, freed on any thread }
  TEngineState = class
  private
    { the uses under way but for the entries, and those of other engines that give the thread back to this one }
    FUses: Integer;
    FEntries: Integer;
    { its threadvars while it is not current; nil while it has been its thread's only engine }
    FSaved: PByte;
    { the stack that its limits are for: the thread's own or, while a use is under way on it, another one. High 0: none
      yet }
    FStackLow, FStackHigh: NativeUInt;
    FLeftStacks: array of TLeftStack;
    FLeftCount: Integer;
    procedure Save;
    procedure Load;
    procedure Take(out AUse: TEngineUse);
    procedure Use(out AUse: TEngineUse); inline;
    procedure FollowStack(var AUse: TEngineUse);
    procedure LeaveStack(AHasLimits: Boolean);
    procedure ReturnToStack;
    procedure PutBack(const AUse: TEngineUse);
    procedure NeedEnd(const AUse: TEngineUse); inline;
    { this engine gets the thread back from AUse, and cannot be freed until then: raw values or a native frame of its
      own can be all that says it is in use }
    procedure WaitFor(var AUse: TEngineUse);
    procedure GiveBack(const AUse: TEngineUse);
    function InUse: Boolean;
  public
    { the calling thread's next engine: the thread's threadvars are as a new engine finds them, and AUse lasts until
      the engine is made. Raises when code that made an engine without a TEngineState (EngineInit) has the thread, and
      on a stack without a known end }
    constructor Create(out AUse: TEngineUse);
    destructor Destroy; override;
    { raises EStackWithoutEnd, and has begun no use then }
    procedure BeginUse(out AUse: TEngineUse);
    { on such a stack too, for the caller that cannot raise or has to go on: the engine then takes it that the smallest
      stack it supports is left }
    procedure BeginUseAnywhere(out AUse: TEngineUse);
    procedure EndUse(const AUse: TEngineUse);
    { the calling code is on another stack than the engine's limits are for, so it needs a use }
    function RunsOffItsStack: Boolean; inline;
    { the same for an entry (Goccia.Embed). It ends in two steps, for what is due once no other one is under way, which
      is when EndEntry answers True, and still needs the engine. LeaveEntry then gives the thread back }
    procedure BeginEntry(out AUse: TEngineUse);
    function EndEntry: Boolean;
    procedure LeaveEntry(const AUse: TEngineUse);
    { in place of EndUse, once the engine's teardown is done: the thread has one engine less }
    procedure EndEngine(const AUse: TEngineUse);
    { current from now on, until another engine is used. False when another one is in use further up the stack, and
      when this one is on another stack than the calling code: its limits there are to come back as that use ends }
    function MakeCurrent: Boolean;
    { a use is under way further up the stack }
    function Used: Boolean;
    { the entries under way }
    property Entries: Integer read FEntries;
  end;

{ the engine whose threadvars the thread has; nil without one, and for one made without a TEngineState }
function CurrentEngine: TEngineState; noinline;
{ why a use on a stack without a known end is refused, and what the host can do }
function StackWithoutEndText: UnicodeString;
{ the calling thread's engines, the saved ones included }
function EnginesOnThread: Integer; noinline;
{ the parts of a thread's threadvars that a change of engine saves and loads, for a test (their names are empty) }
function EngineSwitchRanges: TArray<TThreadStateVar>;

implementation

uses
  Math,

  Goccia.Core,
  Goccia.StringIndex,
  Goccia.ThreadCleanupRegistry;

type
  { threadvars that lie side by side: At is their place in a saved block }
  TRange = record
    Offset, Size, At: PtrInt;
  end;

threadvar
  { thread-owned: which engine has the thread }
  CurrentState: TEngineState;
  { thread-owned: EnginesOnThread }
  EngineCount: Integer;

var
  RangesLock: TRTLCriticalSection;
  Ranges: TArray<TRange>;
  SavedBytes: PtrInt;
  { where the two words of StopWords are in a saved block }
  InterruptAt, FrameLimitAt: PtrInt;

{ a range keeps its address's remainder by this in the saved block: other threads write to words of it }
const
  SAVED_ALIGN = 16;

{ the places in AList in the order of their offsets, by merging. AList stays as it is: a move of one of its records
  counts a reference to the name, and there are over eight hundred }
function PlacesByOffset(const AList: TArray<TThreadStateVar>): TArray<Integer>;
var
  Merged, Swap: TArray<Integer>;
  Width, Start, Middle, Finish, L, R, I: Integer;
begin
  SetLength(Result, Length(AList));
  SetLength(Merged, Length(AList));
  for I := 0 to High(Result) do Result[I] := I;
  Width := 1;
  while Width < Length(Result) do
  begin
    Start := 0;
    while Start < Length(Result) do
    begin
      Middle := Min(Start + Width, Length(Result));
      Finish := Min(Middle + Width, Length(Result));
      L := Start;
      R := Middle;
      for I := Start to Finish - 1 do
        if (L < Middle) and ((R = Finish) or (AList[Result[L]].Offset <= AList[Result[R]].Offset)) then
        begin
          Merged[I] := Result[L];
          Inc(L);
        end
        else
        begin
          Merged[I] := Result[R];
          Inc(R);
        end;
      Start := Finish;
    end;
    Swap := Result;
    Result := Merged;
    Merged := Swap;
    Width := Width * 2;
  end;
end;

{ the engine's threadvars in the order of their addresses, as few ranges as they need, since most of a change's time is
  in how many there are. One goes on over a gap between two threadvars of the same unit: every threadvar of a unit is
  registered, so a gap that none of the thread's own is in is padding. Between two units one of the host's or of
  Free Pascal's can lie, which nobody registers }
procedure MakeRanges;
var
  Stays: TArray<TThreadStateVar>;
  List: TArray<TThreadStateVar>;
  Found: TArray<TRange>;
  Order: TArray<Integer>;
  V: TThreadStateVar;
  I, N: Integer;
  Base: PByte;
  Interrupt, FrameLimit: PLongInt;
  function PlaceOf(P: Pointer): PtrInt;
  var K: Integer; Off: PtrInt;
  begin
    Off := PtrInt(PtrUInt(P)) - PtrInt(PtrUInt(Base));
    for K := 0 to High(Found) do
      if (Off >= Found[K].Offset) and (Off < Found[K].Offset + Found[K].Size) then
        Exit(Found[K].At + Off - Found[K].Offset);
    raise Exception.Create('a threadvar that stops an engine is not registered');
  end;
  function UnitOf(const AVar: TThreadStateVar): string;
  begin
    Result := Copy(AVar.Name, 1, LastCharIndex('.', AVar.Name));
  end;
  function GoesOn(const ABefore, AVar: TThreadStateVar): Boolean;
  var From: PtrInt; K: Integer;
  begin
    From := ABefore.Offset + ABefore.Size;
    if AVar.Offset = From then Exit(True);
    if (AVar.Offset - From >= SAVED_ALIGN) or (UnitOf(ABefore) <> UnitOf(AVar)) then Exit(False);
    for K := 0 to High(Stays) do
      if (Stays[K].Offset < AVar.Offset) and (Stays[K].Offset + Stays[K].Size > From) then Exit(False);
    Result := True;
  end;
begin
  EnterCriticalSection(RangesLock);
  try
    if Ranges <> nil then Exit;
    Stays := Concat(ThreadOwnedVars, ThreadScratchVars);
    Base := ThreadStateBase;
    List := ThreadContextVars;
    N := Length(List);
    SetLength(List, N + ThreadStateCount);
    for I := 0 to ThreadStateCount - 1 do List[N + I] := ThreadStateAt(I);
    Order := PlacesByOffset(List);
    SetLength(Found, Length(List));
    N := 0;
    for I := 0 to High(Order) do
    begin
      V := List[Order[I]];
      if (I > 0) and GoesOn(List[Order[I - 1]], V) then
        Found[N - 1].Size := V.Offset + V.Size - Found[N - 1].Offset
      else
      begin
        Found[N].Offset := V.Offset;
        Found[N].Size := V.Size;
        Inc(N);
      end;
    end;
    SetLength(Found, N);
    SavedBytes := 0;
    for I := 0 to N - 1 do
    begin
      Inc(SavedBytes, PtrInt((PtrUInt(Base + Found[I].Offset) - PtrUInt(SavedBytes)) and (SAVED_ALIGN - 1)));
      Found[I].At := SavedBytes;
      Inc(SavedBytes, Found[I].Size);
    end;
    StopWords(Interrupt, FrameLimit);
    InterruptAt := PlaceOf(Interrupt);
    FrameLimitAt := PlaceOf(FrameLimit);
    { last, so that a failure above leaves nothing half made }
    Ranges := Found;
  finally
    LeaveCriticalSection(RangesLock);
  end;
end;

function CurrentEngine: TEngineState;
begin
  Result := CurrentState;
end;

function EnginesOnThread: Integer;
begin
  Result := EngineCount;
end;

function EngineSwitchRanges: TArray<TThreadStateVar>;
var I: Integer;
begin
  MakeRanges;
  Result := nil;
  SetLength(Result, Length(Ranges));
  for I := 0 to High(Ranges) do
  begin
    Result[I].Offset := Ranges[I].Offset;
    Result[I].Size := Ranges[I].Size;
  end;
end;

{ the thread's threadvars as on a thread that never had an engine }
procedure ClearThread;
var I: Integer; Base: PByte;
begin
  Base := ThreadStateBase;
  for I := 0 to High(Ranges) do FillChar((Base + Ranges[I].Offset)^, Ranges[I].Size, 0);
  ForgetThreadHadEngine;
end;

function TEngineUse.Nested: Boolean;
begin
  Result := FBack <> nil;
end;

function TEngineUse.GivesBack: Boolean;
begin
  Result := (FBack <> nil) or FMoved;
end;

function StackWithoutEndText: UnicodeString;
begin
  Result :=
    {$IFDEF MSWINDOWS}
    'This call runs on a stack that Windows does not know. Make it with CreateFiber'
    {$ELSE}
    'This call runs on a stack that the program made, and nothing tells where it ends. Put a page that nobody may ' +
    'access (PROT_NONE) directly below it'
    {$IFDEF LINUX} + '. (Linux tells it in /proc/self/maps, which has to be there.)'{$ENDIF}
    {$ENDIF};
end;

constructor EStackWithoutEnd.Create;
begin
  inherited Create(StackWithoutEndText);
  { it is about to be raised there (TEngineState.Create says why) }
  RaiseMaxFrameCount := 0;
end;

constructor TEngineState.Create(out AUse: TEngineUse);
var Current: TEngineState; Stack: TNativeStack;
begin
  inherited Create;
  AUse := Default(TEngineUse);
  Stack := FindNativeStack;
  if Stack.Kind = nskWithoutEnd then raise EStackWithoutEnd.Create;
  Current := CurrentState;
  if (Current = nil) and ThreadHasEngine then
    raise Exception.Create('This thread has an engine that was made without a TGocciaEngine: end it first');
  { whatever can fail does before anything moves }
  if EngineCount > 0 then
  begin
    MakeRanges;
    FSaved := GetMem(SavedBytes);
    if (Current <> nil) and (Current.FSaved = nil) then Current.FSaved := GetMem(SavedBytes);
  end;
  if Stack.Kind = nskOther then SetLength(FLeftStacks, 1);
  if Current <> nil then
  begin
    if Current.InUse then
    begin
      Current.WaitFor(AUse);
      AUse.FFloor := SetNestingFloor(CountNesting.Entries);
    end;
    Current.Save;
    ClearThread;
  end;
  { the engine's set-up takes its limits from here }
  UseNativeStack(Stack);
  if Stack.Kind = nskOther then
  begin
    LeaveStack(False);
    AUse.FMoved := True;
    { Raising an exception, Free Pascal walks over the frames above, up to the top of the thread's own stack. From a
      stack below that one it would read past the end }
    RaiseMaxFrameCount := 0;
  end;
  FStackLow := Stack.Low;
  FStackHigh := Stack.High;
  Inc(EngineCount);
  CurrentState := Self;
  FUses := 1;
end;

destructor TEngineState.Destroy;
begin
  if FSaved <> nil then FreeMem(FSaved);
  inherited Destroy;
end;

procedure TEngineState.Save;
var I: Integer; Base: PByte;
begin
  HeapLeaves(Self);
  Base := ThreadStateBase;
  for I := 0 to High(Ranges) do Move((Base + Ranges[I].Offset)^, (FSaved + Ranges[I].At)^, Ranges[I].Size);
  StopsLeaveThread(PLongInt(FSaved + InterruptAt), PLongInt(FSaved + FrameLimitAt));
end;

procedure TEngineState.Load;
var I: Integer; Base: PByte;
begin
  Base := ThreadStateBase;
  for I := 0 to High(Ranges) do Move((FSaved + Ranges[I].At)^, (Base + Ranges[I].Offset)^, Ranges[I].Size);
  { (another one's end may have told the thread to forget it) }
  MarkThreadHadEngine;
  CurrentState := Self;
  StopsTakeThread(PLongInt(FSaved + InterruptAt));
  HeapReturns;
end;

{ Goccia.Core's HeapCollectWaiting: the current engine is in the middle of an allocation, and goes on as if nothing had
  happened. No code of a host's or a script's runs in a collection }
procedure CollectWaiting(AEngine: TObject);
var Current, Waiting: TEngineState;
begin
  Current := CurrentState;
  Waiting := TEngineState(AEngine);
  Current.Save;
  try
    Waiting.Load;
    try
      HeapCollect;
    except
      { cells of its stay where they are, and its next collection is due: that is its state now, and the current
        engine's own limit says whether it goes on }
      on EOutOfMemory do;
    end;
    Waiting.Save;
  finally
    Current.Load;
  end;
end;

function TEngineState.InUse: Boolean;
var Now: TActivation;
begin
  if Used then Exit(True);
  { by code that uses the engine's own routines, outside any entry }
  Now := ActivationNow;
  Result := (Now.Frames > 0) or (Now.Roots > 0);
end;

procedure TEngineState.Take(out AUse: TEngineUse);
var Current: TEngineState; Outer, Nested: TNesting;
begin
  AUse := Default(TEngineUse);
  Current := CurrentState;
  if Current <> nil then
  begin
    if Current.InUse then
    begin
      Current.WaitFor(AUse);
      Outer := CountNesting;
    end;
    Current.Save;
  end;
  Load;
  if AUse.FBack = nil then Exit;
  { the stack under this use is the outer engine's: its nested calls count for both }
  AUse.FNesting := CountNesting;
  Nested := AUse.FNesting;
  if Outer.Entries > Nested.Entries then Nested.Entries := Outer.Entries;
  if Outer.Compiled > Nested.Compiled then Nested.Compiled := Outer.Compiled;
  SetNesting(Nested);
  AUse.FFloor := SetNestingFloor(Nested.Entries);
end;

procedure TEngineState.WaitFor(var AUse: TEngineUse);
begin
  AUse.FBack := Self;
  Inc(FUses);
end;

procedure TEngineState.GiveBack(const AUse: TEngineUse);
begin
  Dec(AUse.FBack.FUses);
  SetNesting(AUse.FNesting);
  SetNestingFloor(AUse.FFloor);
  Save;
  AUse.FBack.Load;
end;

function TEngineState.RunsOffItsStack: Boolean;
begin
  Result := RunsOffNativeStack(FStackLow, FStackHigh);
end;

procedure TEngineState.LeaveStack(AHasLimits: Boolean);
var Left: ^TLeftStack;
begin
  if FLeftCount = Length(FLeftStacks) then SetLength(FLeftStacks, 2 * FLeftCount + 1);
  Left := @FLeftStacks[FLeftCount];
  Left^.Low := FStackLow;
  Left^.High := FStackHigh;
  Left^.HasLimits := AHasLimits;
  if AHasLimits then Left^.Limits := StackLimitsNow;
  Inc(FLeftCount);
end;

procedure TEngineState.ReturnToStack;
var Left: ^TLeftStack;
begin
  Dec(FLeftCount);
  Left := @FLeftStacks[FLeftCount];
  FStackLow := Left^.Low;
  FStackHigh := Left^.High;
  { (an engine made on the stack that it leaves finds its thread's at its next use, and until then whatever else checks
    the stack finds its own) }
  if Left^.HasLimits then RestoreStackLimits(Left^.Limits) else ForgetNativeStack;
end;

{ The current engine's limits for the stack that the thread runs on. Those for the thread's own stay, so that it is
  found once. Another one can be gone once the use has ended, and memory of another size have its addresses }
procedure TEngineState.FollowStack(var AUse: TEngineUse);
var Stack: TNativeStack;
begin
  try
    Stack := FindNativeStack;
    AUse.FWithoutEnd := Stack.Kind = nskWithoutEnd;
    if InUse or (Stack.Kind in [nskOther, nskWithoutEnd]) then
    begin
      LeaveStack(True);
      AUse.FMoved := True;
      RaiseMaxFrameCount := 0;
    end;
  except
    if AUse.FBack <> nil then GiveBack(AUse);
    raise;
  end;
  FStackLow := Stack.Low;
  FStackHigh := Stack.High;
  FollowNativeStack(Stack);
end;

procedure TEngineState.Use(out AUse: TEngineUse);
begin
  if CurrentState <> Self then Take(AUse)
  else
  begin
    AUse.FBack := nil;
    AUse.FMoved := False;
    AUse.FWithoutEnd := False;
  end;
  if RunsOffItsStack then FollowStack(AUse);
end;

procedure TEngineState.PutBack(const AUse: TEngineUse);
begin
  if AUse.FMoved then ReturnToStack;
  if AUse.FBack <> nil then GiveBack(AUse);
end;

procedure TEngineState.NeedEnd(const AUse: TEngineUse);
begin
  if not AUse.FWithoutEnd then Exit;
  PutBack(AUse);
  raise EStackWithoutEnd.Create;
end;

procedure TEngineState.BeginUse(out AUse: TEngineUse);
begin
  Use(AUse);
  NeedEnd(AUse);
  Inc(FUses);
end;

procedure TEngineState.BeginUseAnywhere(out AUse: TEngineUse);
begin
  Use(AUse);
  Inc(FUses);
end;

procedure TEngineState.EndUse(const AUse: TEngineUse);
begin
  Dec(FUses);
  if AUse.GivesBack then PutBack(AUse);
end;

procedure TEngineState.BeginEntry(out AUse: TEngineUse);
begin
  Use(AUse);
  NeedEnd(AUse);
  Inc(FEntries);
end;

function TEngineState.EndEntry: Boolean;
begin
  Dec(FEntries);
  Result := FEntries = 0;
end;

procedure TEngineState.LeaveEntry(const AUse: TEngineUse);
begin
  if AUse.GivesBack then PutBack(AUse);
end;

procedure TEngineState.EndEngine(const AUse: TEngineUse);
begin
  FUses := 0;
  CurrentState := nil;
  Dec(EngineCount);
  try
    if EngineCount > 0 then
      try
        { what the teardown left: the thread's next engine may be one that was saved }
        RunThreadvarCleanups;
      finally
        ClearThread;
      end
    else if AUse.FMoved or RunsOffItsStack then
      { they are not for the thread's own stack, where what else it runs, such as a parser, goes on }
      ForgetNativeStack;
  finally
    if AUse.FBack <> nil then
    begin
      SetNestingFloor(AUse.FFloor);
      Dec(AUse.FBack.FUses);
      AUse.FBack.Load;
    end;
  end;
end;

function TEngineState.MakeCurrent: Boolean;
var Current: TEngineState; Kept: TEngineUse; Stack: TNativeStack;
begin
  Current := CurrentState;
  Result := (Current = nil) or not Current.InUse or (Current = Self) and ((FStackHigh = 0) or not RunsOffItsStack);
  if not Result then Exit;
  if RunsOffItsStack then
  begin
    Stack := FindNativeStack;
    if Stack.Kind = nskWithoutEnd then raise EStackWithoutEnd.Create;
  end;
  if Current <> Self then Take(Kept);
  if not RunsOffItsStack then Exit;
  FollowNativeStack(Stack);
  if Stack.Kind = nskOther then
  begin
    RaiseMaxFrameCount := 0;
    { nothing tells when the host leaves a stack that is not the thread's own: the next use looks again }
    Stack := Default(TNativeStack);
  end;
  FStackLow := Stack.Low;
  FStackHigh := Stack.High;
end;

function TEngineState.Used: Boolean;
begin
  Result := (FUses > 0) or (FEntries > 0);
end;

initialization
  InitCriticalSection(RangesLock);
  HeapCollectWaiting := @CollectWaiting;
  {$I Goccia.EngineSwitch.ThreadState.inc}

finalization
  DoneCriticalSection(RangesLock);

end.
