unit Goccia.RegExp.VM;

{$I Goccia.inc}

interface

uses
  SysUtils,

  Goccia.RegExp.&Program,
  Goccia.RegExp.Compiler;

type
  ERegExpRuntimeError = class(Exception);
  // Lookarounds nested deeper than the native stack left at the start of the
  // match allows. The pattern itself is valid; the runtime reports it as the
  // RangeError for any other exhausted call stack.
  ERegExpStackExhausted = class(ERegExpRuntimeError);

  TRegExpInputUnits = array of Cardinal;

  TRegExpInput = record
    Units: TRegExpInputUnits;
    Length: Integer;
  end;

  TBacktrackEntry = record
    // A negative PC, -(target + 1), marks a greedy run: the entry stands for
    // every position from RunStart up to InputPos that a greedy
    // single-character loop passed, and is popped once per position,
    // highest first. RunStart is set only on such entries.
    PC: Integer;
    InputPos: Integer;
    RunStart: Integer;
    RepeatDepth: Integer;
    RepeatStack: array of Integer;
    Slots: array of Integer;
  end;

  TBacktrackStack = array of TBacktrackEntry;
  PBacktrackEntry = ^TBacktrackEntry;

  TRegExpSlots = array of Integer;

  { Matches one program against one subject repeatedly, as a global
    replace, match, split or matchAll does: the subject is decoded once and
    the capture slots and backtrack stack are reused by every Exec. }
  TRegExpMatcher = class
  private
    FProgram: TRegExpProgram;
    FText: string;
    FInput: TRegExpInput;
    FDecoded: Boolean;
    FSlotCount: Integer;
    FSlots: TRegExpSlots;
    FStack: TBacktrackStack;
  public
    constructor Create(const AProgram: TRegExpProgram; const AText: string);
    { Same matching as ExecuteRegExpVM; on success the capture slots are
      read with Slot. }
    function Exec(const AStartIndex: Integer;
      const ARequireStart: Boolean): Boolean;
    function Slot(const AIndex: Integer): Integer; {$IFDEF FPC}inline;{$ENDIF}
    property SlotCount: Integer read FSlotCount;
    { A start and an end offset per group, -1 for a group that did not
      participate; overwritten by the next Exec. }
    property Slots: TRegExpSlots read FSlots;
    { Backtrack entries kept for the next Exec. }
    function RetainedBacktrackCapacity: Integer;
    { Drops the decoded subject and the backtrack stack; the next Exec gets
      the subject again through the per-thread decode memo. }
    procedure ReleaseBuffers;
  end;

  TRegExpVMResult = record
    Matched: Boolean;
    CaptureSlots: array of Integer;
  end;

function ExecuteRegExpVM(const AProgram: TRegExpProgram;
  const AInput: string; const AStartIndex: Integer;
  const ARequireStart: Boolean; out AResult: TRegExpVMResult): Boolean;
function RegExpInputCodeUnitLength(const AInput: string): Integer;

{ The number of VM steps one match attempt may take on a subject of
  AInputLength code units: proportional to the subject, never below the fixed
  floor. Computed in 64 bits so a subject of any length gets its full budget. }
function RegExpStepLimit(const AInputLength: Integer): Int64;

{ Release the per-thread input-decode memo. Registered with
  Goccia.ThreadCleanupRegistry from this unit's initialization, so the drain
  releases it on worker exit (ShutdownThreadRuntime) and on the main thread (the
  registry's finalization), because FPC does not auto-finalize managed
  threadvars at thread exit. }
procedure ClearRegExpInputMemo;

implementation

uses
  Goccia.NativeLimits,
  Goccia.NestingLimit,
  Goccia.RegExp.UnicodeData,
  Goccia.TextSemantics,
  Goccia.ThreadCleanupRegistry,
  Goccia.ThreadState;

const
  { the run's limits are charged a unit of native work every this-plus-one PollMatcher calls }
  POLLS_PER_CHARGE_MASK = 255;
  { a backreference comparison polls every this many code points it compares }
  BACKREF_POLL_INTERVAL = 256;
  { the matcher's dispatch loop polls every this-plus-one steps, its lookarounds' included }
  DISPATCH_POLL_MASK = 255;

threadvar
  MatcherPolls: Cardinal;

{ the matcher's checkpoint: a unit of native work every 256 polls (CheckNativeWork), which observes the run's
  deadline, its instruction budget, a memory refusal and a host's abort }
procedure PollMatcher;
var Polls: Cardinal;
begin
  { the threadvar read and written in statements of their own (docs/core-patterns.md); masked, so the count never
    reaches the top of its range on a thread that matches for ever }
  Polls := (MatcherPolls + 1) and POLLS_PER_CHARGE_MASK;
  MatcherPolls := Polls;
  if Polls = 0 then CheckNativeWork;
end;


const
  MIN_STEP_LIMIT = 10000000;
  STEPS_PER_INPUT_BYTE = 100;
  DEFAULT_BACKTRACK_CAP = 10000000;
  SStepLimitExceeded = 'Maximum regular expression step count exceeded';
  SErrorRegExpLookaroundStack = 'Maximum call stack size exceeded';
  MAX_RETAINED_BACKTRACK_ENTRIES = 1024;
  MEMO_INITIAL_CAPACITY = 64;
  MEMO_MAX_CAPACITY = 65536;
  MEMO_MAX_PROBES = 16;
  SIMPLE_GREEDY_LOOP_MIN_REMAINING = 32;
  HIGH_SURROGATE_START = $D800;
  HIGH_SURROGATE_END = $DBFF;
  LOW_SURROGATE_START = $DC00;
  LOW_SURROGATE_END = $DFFF;

type
  TMemoEntry = record
    Occupied: Boolean;
    PC: Integer;
    InputPos: Integer;
  end;

  TMemoEntries = array of TMemoEntry;

  TMemoTable = record
    Entries: TMemoEntries;
    Count: Integer;
    // Nothing is recorded, so every lookup misses without allocating.
    Disabled: Boolean;
  end;

procedure MemoInit(var AMemo: TMemoTable; const ADisabled: Boolean);
begin
  AMemo.Count := 0;
  AMemo.Disabled := ADisabled;
end;

procedure MemoEnsureAllocated(var AMemo: TMemoTable); {$IFDEF FPC}inline;{$ENDIF}
begin
  if Length(AMemo.Entries) = 0 then
    SetLength(AMemo.Entries, MEMO_INITIAL_CAPACITY);
end;

function MemoHash(APC, APos, ACapacity: Integer): Integer; {$IFDEF FPC}inline;{$ENDIF}
var
  H: Cardinal;
begin
  H := Cardinal(APC);
  H := (H shl 5) xor (H shr 3) xor Cardinal(APos);
  H := H xor (H shr 7) xor (H shr 15);
  Result := Integer(H and Cardinal(ACapacity - 1));
end;

function MemoContains(var AMemo: TMemoTable; APC, APos: Integer): Boolean;
var
  Capacity, Idx, I: Integer;
begin
  Capacity := Length(AMemo.Entries);
  if Capacity = 0 then
    Exit(False);
  Idx := MemoHash(APC, APos, Capacity);
  for I := 0 to MEMO_MAX_PROBES - 1 do
  begin
    if not AMemo.Entries[Idx].Occupied then
      Exit(False);
    if (AMemo.Entries[Idx].PC = APC) and (AMemo.Entries[Idx].InputPos = APos) then
      Exit(True);
    Idx := (Idx + 1) and (Capacity - 1);
  end;
  Result := False;
end;

procedure MemoGrow(var AMemo: TMemoTable);
var
  Capacity, Idx, I, NewCapacity, Probe: Integer;
  OldEntries: TMemoEntries;
begin
  Capacity := Length(AMemo.Entries);
  if Capacity >= MEMO_MAX_CAPACITY then
    Exit;

  NewCapacity := Capacity * 2;
  if NewCapacity > MEMO_MAX_CAPACITY then
    NewCapacity := MEMO_MAX_CAPACITY;
  OldEntries := AMemo.Entries;
  SetLength(AMemo.Entries, NewCapacity);
  FillChar(AMemo.Entries[0], NewCapacity * SizeOf(TMemoEntry), 0);
  AMemo.Count := 0;

  for I := 0 to High(OldEntries) do
    if OldEntries[I].Occupied then
    begin
      Idx := MemoHash(OldEntries[I].PC, OldEntries[I].InputPos, NewCapacity);
      for Probe := 0 to MEMO_MAX_PROBES - 1 do
      begin
        if not AMemo.Entries[Idx].Occupied then
        begin
          AMemo.Entries[Idx] := OldEntries[I];
          Inc(AMemo.Count);
          Break;
        end;
        Idx := (Idx + 1) and (NewCapacity - 1);
      end;
    end;
end;

function MemoTryAdd(var AMemo: TMemoTable; APC, APos: Integer): Boolean;
var
  Capacity, Idx, I: Integer;
begin
  Capacity := Length(AMemo.Entries);
  Idx := MemoHash(APC, APos, Capacity);
  for I := 0 to MEMO_MAX_PROBES - 1 do
  begin
    if not AMemo.Entries[Idx].Occupied then
    begin
      AMemo.Entries[Idx].Occupied := True;
      AMemo.Entries[Idx].PC := APC;
      AMemo.Entries[Idx].InputPos := APos;
      Inc(AMemo.Count);
      Exit(True);
    end;
    if (AMemo.Entries[Idx].PC = APC) and (AMemo.Entries[Idx].InputPos = APos) then
      Exit(True);
    Idx := (Idx + 1) and (Capacity - 1);
  end;
  Result := False;
end;

procedure MemoAdd(var AMemo: TMemoTable; APC, APos: Integer);
var
  Capacity: Integer;
begin
  if AMemo.Disabled then
    Exit;
  MemoEnsureAllocated(AMemo);
  while True do
  begin
    Capacity := Length(AMemo.Entries);
    if (Capacity = MEMO_MAX_CAPACITY) and
       (AMemo.Count * 4 >= Capacity * 3) then
      Exit;
    if (AMemo.Count * 4 >= Capacity * 3) and
       (Capacity < MEMO_MAX_CAPACITY) then
      MemoGrow(AMemo);
    if MemoTryAdd(AMemo, APC, APos) then
      Exit;
    if Capacity >= MEMO_MAX_CAPACITY then
      Exit;
    MemoGrow(AMemo);
  end;
end;

function CharClassContains(const AClass: TRegExpCharClass;
  ACodePoint: Cardinal): Boolean; {$IFDEF FPC}inline;{$ENDIF}
var
  Hi: Integer;
  Index: Integer;
  RangeCount: Integer;
  Lo: Integer;
  Mid: Integer;
begin
  RangeCount := Length(AClass.Ranges);
  if RangeCount <= 8 then
  begin
    for Index := 0 to RangeCount - 1 do
      if (ACodePoint >= AClass.Ranges[Index].Lo) and
         (ACodePoint <= AClass.Ranges[Index].Hi) then
        Exit(True);
    Exit(False);
  end;

  if Length(AClass.PageFirstRange) = REGEXP_CHAR_CLASS_PAGE_COUNT then
  begin
    Index := AClass.PageFirstRange[ACodePoint shr REGEXP_CHAR_CLASS_PAGE_BITS];
    while (Index <= High(AClass.Ranges)) and
          (AClass.Ranges[Index].Lo <= ACodePoint) do
    begin
      if ACodePoint <= AClass.Ranges[Index].Hi then
        Exit(True);
      Inc(Index);
    end;
    Exit(False);
  end;

  Lo := 0;
  Hi := High(AClass.Ranges);
  while Lo <= Hi do
  begin
    Mid := Lo + ((Hi - Lo) div 2);
    if ACodePoint < AClass.Ranges[Mid].Lo then
      Hi := Mid - 1
    else if ACodePoint > AClass.Ranges[Mid].Hi then
      Lo := Mid + 1
    else
      Exit(True);
  end;
  Result := False;
end;

function IsBasicWordChar(ACodePoint: Cardinal): Boolean; {$IFDEF FPC}inline;{$ENDIF}
begin
  Result := ((ACodePoint >= Ord('a')) and (ACodePoint <= Ord('z'))) or
            ((ACodePoint >= Ord('A')) and (ACodePoint <= Ord('Z'))) or
            ((ACodePoint >= Ord('0')) and (ACodePoint <= Ord('9'))) or
            (ACodePoint = Ord('_'));
end;

function IsWordChar(ACodePoint: Cardinal; AUnicodeAware,
  AIgnoreCase: Boolean): Boolean; {$IFDEF FPC}inline;{$ENDIF}
begin
  if IsBasicWordChar(ACodePoint) then
    Exit(True);
  if not AUnicodeAware or not AIgnoreCase then
    Exit(False);
  Result := IsBasicWordChar(RegExpCanonicalizeCodePoint(ACodePoint,
    AUnicodeAware, AIgnoreCase));
end;

function IsLineTerminator(ACodePoint: Cardinal): Boolean; {$IFDEF FPC}inline;{$ENDIF}
begin
  Result := (ACodePoint = $0A) or (ACodePoint = $0D) or
            (ACodePoint = $2028) or (ACodePoint = $2029);
end;

function IsHighSurrogate(ACodeUnit: Cardinal): Boolean; {$IFDEF FPC}inline;{$ENDIF}
begin
  Result := (ACodeUnit >= HIGH_SURROGATE_START) and
    (ACodeUnit <= HIGH_SURROGATE_END);
end;

function IsLowSurrogate(ACodeUnit: Cardinal): Boolean; {$IFDEF FPC}inline;{$ENDIF}
begin
  Result := (ACodeUnit >= LOW_SURROGATE_START) and
    (ACodeUnit <= LOW_SURROGATE_END);
end;

function SurrogatePairToCodePoint(const AHighSurrogate,
  ALowSurrogate: Cardinal): Cardinal; {$IFDEF FPC}inline;{$ENDIF}
begin
  Result := $10000 + ((AHighSurrogate - HIGH_SURROGATE_START) shl 10) +
    (ALowSurrogate - LOW_SURROGATE_START);
end;

procedure BuildRegExpInput(const AText: string; out AInput: TRegExpInput);
var
  ByteLength: Integer;
  CodePoint: Cardinal;
  Count: Integer;
  Index: Integer;
  Supplementary: Cardinal;
begin
  SetLength(AInput.Units, Length(AText));
  Count := 0;
  Index := 1;
  while Index <= Length(AText) do
  begin
    if Ord(AText[Index]) < $80 then
    begin
      AInput.Units[Count] := Ord(AText[Index]);
      Inc(Count);
      Inc(Index);
    end
    else if TryReadCodePointAtAllowSurrogates(AText, Index, CodePoint,
      ByteLength) then
    begin
      if CodePoint <= $FFFF then
      begin
        AInput.Units[Count] := CodePoint;
        Inc(Count);
      end
      else
      begin
        Supplementary := CodePoint - $10000;
        AInput.Units[Count] := HIGH_SURROGATE_START + (Supplementary shr 10);
        Inc(Count);
        if Count >= Length(AInput.Units) then
          SetLength(AInput.Units, Count + 1);
        AInput.Units[Count] := LOW_SURROGATE_START + (Supplementary and $3FF);
        Inc(Count);
      end;
      Inc(Index, ByteLength);
    end
    else
    begin
      AInput.Units[Count] := Ord(AText[Index]);
      Inc(Count);
      Inc(Index);
    end;

    if Count >= Length(AInput.Units) then
      SetLength(AInput.Units, Count + 16);
  end;
  SetLength(AInput.Units, Count);
  AInput.Length := Count;
end;

function ReadInputCodePoint(const AInput: TRegExpInput; APos: Integer;
  const AUnicode: Boolean; out ACodePoint: Cardinal;
  out AWidth: Integer): Boolean; {$IFDEF FPC}inline;{$ENDIF}
var
  CodeUnit: Cardinal;
begin
  if (APos < 0) or (APos >= AInput.Length) then
  begin
    ACodePoint := 0;
    AWidth := 0;
    Exit(False);
  end;

  CodeUnit := AInput.Units[APos];
  if AUnicode and IsHighSurrogate(CodeUnit) and
     (APos + 1 < AInput.Length) and IsLowSurrogate(AInput.Units[APos + 1]) then
  begin
    ACodePoint := SurrogatePairToCodePoint(CodeUnit, AInput.Units[APos + 1]);
    AWidth := 2;
  end
  else
  begin
    ACodePoint := CodeUnit;
    AWidth := 1;
  end;
  Result := True;
end;

function GetCodePointBefore(const AInput: TRegExpInput; APos: Integer;
  const AUnicode: Boolean; out ACodePoint: Cardinal): Boolean;
var
  CodeUnit: Cardinal;
begin
  Result := False;
  ACodePoint := 0;
  if APos <= 0 then
    Exit;

  CodeUnit := AInput.Units[APos - 1];
  if AUnicode and IsLowSurrogate(CodeUnit) and (APos >= 2) and
     IsHighSurrogate(AInput.Units[APos - 2]) then
    ACodePoint := SurrogatePairToCodePoint(AInput.Units[APos - 2], CodeUnit)
  else
    ACodePoint := CodeUnit;
  Result := True;
end;

function ReadInputCodePointBefore(const AInput: TRegExpInput; APos: Integer;
  const AUnicode: Boolean; out ACodePoint: Cardinal;
  out AWidth: Integer): Boolean;
var
  CodeUnit: Cardinal;
begin
  Result := False;
  ACodePoint := 0;
  AWidth := 0;
  if APos <= 0 then
    Exit;

  CodeUnit := AInput.Units[APos - 1];
  if AUnicode and IsLowSurrogate(CodeUnit) and (APos >= 2) and
     IsHighSurrogate(AInput.Units[APos - 2]) then
  begin
    ACodePoint := SurrogatePairToCodePoint(AInput.Units[APos - 2], CodeUnit);
    AWidth := 2;
  end
  else
  begin
    ACodePoint := CodeUnit;
    AWidth := 1;
  end;
  Result := True;
end;

function AdvanceInputIndex(const AInput: TRegExpInput; const AIndex: Integer;
  const AUnicode: Boolean): Integer;
var
  CodePoint: Cardinal;
  Width: Integer;
begin
  if AIndex >= AInput.Length then
    Exit(AIndex + 1);
  if not AUnicode then
    Exit(AIndex + 1);
  if ReadInputCodePoint(AInput, AIndex, True, CodePoint, Width) then
    Result := AIndex + Width
  else
    Result := AIndex + 1;
end;

function NormalizeInputIndex(const AInput: TRegExpInput; const AIndex: Integer;
  const AUnicode: Boolean): Integer;
begin
  Result := AIndex;
  if AUnicode and (AIndex > 0) and (AIndex < AInput.Length) and
     IsLowSurrogate(AInput.Units[AIndex]) and
     IsHighSurrogate(AInput.Units[AIndex - 1]) then
    Dec(Result);
end;

function StartCheckMatches(const ACheck: TRegExpStartCheck;
  const AInput: TRegExpInput; const AIndex: Integer; const AUnicode: Boolean): Boolean;
var
  CodePoint: Cardinal;
  Width: Integer;
begin
  if not ReadInputCodePoint(AInput, AIndex, AUnicode, CodePoint, Width) then
    Exit(False);
  if CodePoint > $FF then
    Exit(ACheck.HasNonLatin1);
  Result := (ACheck.Latin1Bits[CodePoint shr 5] and
    (UInt32(1) shl (CodePoint and 31))) <> 0;
end;

function StartCheckMatchesLatin1Unit(const ACheck: TRegExpStartCheck;
  ACodeUnit: Cardinal): Boolean; {$IFDEF FPC}inline;{$ENDIF}
begin
  Result := (ACodeUnit <= $FF) and
    ((ACheck.Latin1Bits[ACodeUnit shr 5] and
    (UInt32(1) shl (ACodeUnit and 31))) <> 0);
end;

function StartCheckIsASCIIOnly(const ACheck: TRegExpStartCheck): Boolean;
var
  I: Integer;
begin
  if not ACheck.Enabled or ACheck.HasNonLatin1 then
    Exit(False);
  for I := 4 to High(ACheck.Latin1Bits) do
    if ACheck.Latin1Bits[I] <> 0 then
      Exit(False);
  Result := True;
end;

function RawInputHasASCIIStartCandidate(const ACheck: TRegExpStartCheck;
  const AText: string): Boolean;
var
  CodeUnit: Cardinal;
  I: Integer;
begin
  for I := 1 to Length(AText) do
  begin
    CodeUnit := Ord(AText[I]);
    if (CodeUnit <= $7F) and StartCheckMatchesLatin1Unit(ACheck, CodeUnit) then
      Exit(True);
  end;
  Result := False;
end;

function FindNextStartCandidate(const ACheck: TRegExpStartCheck;
  const AInput: TRegExpInput; AStartPos: Integer; const AUnicode: Boolean): Integer;
var
  Skipped: Integer;
begin
  Result := AStartPos;
  Skipped := 0;
  if not ACheck.HasNonLatin1 then
  begin
    while Result < AInput.Length do
    begin
      if StartCheckMatchesLatin1Unit(ACheck, AInput.Units[Result]) then
        Exit;
      if AUnicode and IsHighSurrogate(AInput.Units[Result]) and
         (Result + 1 < AInput.Length) and IsLowSurrogate(AInput.Units[Result + 1]) then
        Inc(Result, 2)
      else
        Inc(Result);
      Inc(Skipped);
      if (Skipped and 4095) = 0 then
        PollMatcher;
    end;
    Exit(AInput.Length + 1);
  end;

  while Result < AInput.Length do
  begin
    if StartCheckMatches(ACheck, AInput, Result, AUnicode) then
      Exit;
    Result := AdvanceInputIndex(AInput, Result, AUnicode);
    Inc(Skipped);
    if (Skipped and 4095) = 0 then
      PollMatcher;
  end;
  Result := AInput.Length + 1;
end;

function RegExpStepLimit(const AInputLength: Integer): Int64;
begin
  // From 21,474,837 code units on the product exceeds High(Integer). The cast
  // keeps 32-bit targets, which multiply two Integers in 32 bits, from
  // overflowing; the Int64 result keeps 64-bit targets from narrowing it.
  // Not inlined: inlining it into RunVM made the step loop spill registers.
  Result := Int64(AInputLength) * STEPS_PER_INPUT_BYTE;
  if Result < MIN_STEP_LIMIT then
    Result := MIN_STEP_LIMIT;
end;

// A lookaround runs its body by a recursive call, one per nesting level.
// The compiler bounds how deeply lookarounds nest (Goccia.NestingLimit), but
// a match can start deep in the native stack, in a callback that recursion
// has re-entered many times; past NESTING_UNCHECKED_DEPTH levels the match
// fails with ERegExpStackExhausted instead of running off the end of the
// stack. Out of line: RunVM calls it only for lookarounds nested that deep.
procedure CheckLookaroundStack(const ALookDepth: Integer);
begin
  if NativeStackNearlyExhausted(ALookDepth + 1) then
    raise ERegExpStackExhausted.Create(SErrorRegExpLookaroundStack);
end;

function RunVM(const AProgram: TRegExpProgram; const AInput: TRegExpInput;
  AStartPos: Integer; var ASlots: array of Integer;
  ASlotCount: Integer; var AStack: TBacktrackStack; AStartPC: Integer = 0;
  AEndPos: PInteger = nil; ABackward: Boolean = False;
  ALookDepth: Integer = 0; APollSteps: PInteger = nil): Boolean;
var
  { steps since the last dispatch poll, shared with the lookarounds this call runs (APollSteps): their short runs
    add up to a poll, while each call keeps its own step ceiling }
  OwnPollSteps: Integer;
  PollSteps: PInteger;
  PC, InputPos: Integer;
  Instr: UInt32;
  Op: TRegExpOpCode;
  Bx: Integer;
  CodePoint: Cardinal;
  ByteLen: Integer;
  StackTop: Integer;
  StepCount: Int64;
  StepLimit: Int64;
  Memo: TMemoTable;
  SlotCount: Integer;
  MatchCP: Cardinal;
  BeforeCP: Cardinal;
  BeforeIsWord, AfterIsWord: Boolean;
  WordIgnoreCase: Boolean;
  Negated: Boolean;
  BackrefGroup: Integer;
  BackrefICase: Boolean;
  BackrefUnicode: Boolean;
  BackrefCodePoints: Boolean;
  LookEnd: Integer;
  LookStack: TBacktrackStack;
  LookSlots: array of Integer;
  LookMatched: Boolean;
  RefStart, RefEnd, RefPos: Integer;
  ComparePos: Integer;
  RefCP, InputCP: Cardinal;
  RefByteLen, InputByteLen: Integer;
  BackrefPollLeft: Integer;
  RepeatStack: array of Integer;
  RepeatDepth: Integer;

  procedure PushBacktrack(APC, AInputPos: Integer);
  var
    Entry: PBacktrackEntry;
  begin
    if StackTop >= DEFAULT_BACKTRACK_CAP then
      raise ERegExpRuntimeError.Create('Maximum regular expression backtrack stack size exceeded');
    Inc(StackTop);
    if Length(AStack) = 0 then
      SetLength(AStack, 256)
    else if StackTop >= Length(AStack) then
      SetLength(AStack, StackTop * 2 + 16);
    Entry := @AStack[StackTop];
    Entry^.PC := APC;
    Entry^.InputPos := AInputPos;
    Entry^.RepeatDepth := RepeatDepth;
    if RepeatDepth = 0 then
      SetLength(Entry^.RepeatStack, 0)
    else
    begin
      if Length(Entry^.RepeatStack) <> RepeatDepth then
        SetLength(Entry^.RepeatStack, RepeatDepth);
      Move(RepeatStack[0], Entry^.RepeatStack[0],
        RepeatDepth * SizeOf(Integer));
    end;
    if Length(Entry^.Slots) <> SlotCount then
      SetLength(Entry^.Slots, SlotCount);
    if SlotCount > 0 then
      Move(ASlots[0], Entry^.Slots[0], SlotCount * SizeOf(Integer));
  end;

  // ES2026 §22.2.2.7.3 Canonicalize(rer, ch): with AIgnoreCase the sequence
  // is stored simple-case-folded, so the input's code point is folded before
  // the comparison.
  function MatchStringSequence(const ASequence: TRegExpStringSequence;
    AIgnoreCase: Boolean; AStartPos: Integer; out AEndPos: Integer): Boolean;
  var
    CandidatePos: Integer;
    I: Integer;
  begin
    CandidatePos := AStartPos;
    for I := 0 to High(ASequence.CodePoints) do
    begin
      if not ReadInputCodePoint(AInput, CandidatePos, AProgram.FullUnicode,
         CodePoint, ByteLen) then
        Exit(False);
      if AIgnoreCase then
        CodePoint := RegExpCanonicalizeCodePoint(CodePoint, True, True);
      if CodePoint <> ASequence.CodePoints[I] then
        Exit(False);
      Inc(CandidatePos, ByteLen);
    end;
    AEndPos := CandidatePos;
    Result := True;
  end;

  function TryMatchStringSet(ASetIndex, ANextPC: Integer): Boolean;
  var
    FirstEndPos: Integer;
    FirstIndex: Integer;
    I: Integer;
    RangeEndPos: Integer;
    RangeMatches: Boolean;
    SequenceEndPos: Integer;
    StringSet: TRegExpStringSet;
  begin
    Result := False;
    if (ASetIndex < 0) or (ASetIndex > High(AProgram.StringSets)) then
      Exit;

    StringSet := AProgram.StringSets[ASetIndex];
    FirstIndex := -1;
    FirstEndPos := -1;
    for I := 0 to High(StringSet.Strings) do
    begin
      if MatchStringSequence(StringSet.Strings[I], StringSet.IgnoreCase,
         InputPos, SequenceEndPos) then
      begin
        FirstIndex := I;
        FirstEndPos := SequenceEndPos;
        Break;
      end;
    end;

    RangeMatches := False;
    RangeEndPos := -1;
    if ReadInputCodePoint(AInput, InputPos, AProgram.FullUnicode,
       CodePoint, ByteLen) and (StringSet.CharClassIndex >= 0) and
       (StringSet.CharClassIndex <= High(AProgram.CharClasses)) and
       CharClassContains(AProgram.CharClasses[StringSet.CharClassIndex],
       CodePoint) then
    begin
      RangeMatches := True;
      RangeEndPos := InputPos + ByteLen;
    end;

    if FirstIndex < 0 then
    begin
      if RangeMatches then
      begin
        InputPos := RangeEndPos;
        Exit(True);
      end;
      Exit(False);
    end;

    if RangeMatches and not MemoContains(Memo, ANextPC, RangeEndPos) then
      PushBacktrack(ANextPC, RangeEndPos);

    for I := High(StringSet.Strings) downto FirstIndex + 1 do
    begin
      if MatchStringSequence(StringSet.Strings[I], StringSet.IgnoreCase,
         InputPos, SequenceEndPos) and
         not MemoContains(Memo, ANextPC, SequenceEndPos) then
        PushBacktrack(ANextPC, SequenceEndPos);
    end;

    InputPos := FirstEndPos;
    Result := True;
  end;

  // The width of the code point that ends at APos, never reaching below
  // ALow: 2 for a surrogate pair in full Unicode mode, else 1.
  function CodePointWidthBefore(APos, ALow: Integer): Integer;
  begin
    if AProgram.FullUnicode and (APos - 2 >= ALow) and
       IsLowSurrogate(AInput.Units[APos - 1]) and
       IsHighSurrogate(AInput.Units[APos - 2]) then
      Result := 2
    else
      Result := 1;
  end;

  function PopBacktrack: Boolean;
  var
    Entry: PBacktrackEntry;
  begin
    while StackTop >= 0 do
    begin
      Entry := @AStack[StackTop];
      PC := Entry^.PC;
      InputPos := Entry^.InputPos;
      RepeatDepth := Entry^.RepeatDepth;
      if RepeatDepth > 0 then
      begin
        if Length(RepeatStack) < RepeatDepth then
          SetLength(RepeatStack, RepeatDepth);
        Move(Entry^.RepeatStack[0], RepeatStack[0],
          RepeatDepth * SizeOf(Integer));
      end;
      if SlotCount > 0 then
        Move(Entry^.Slots[0], ASlots[0], SlotCount * SizeOf(Integer));
      if PC >= 0 then
        Dec(StackTop)
      else
      begin
        // A greedy run: keep the entry for the next lower position, one
        // code point back, until its lowest position has been handed out.
        PC := -PC - 1;
        if InputPos > Entry^.RunStart then
          Entry^.InputPos := InputPos - CodePointWidthBefore(InputPos,
            Entry^.RunStart)
        else
          Dec(StackTop);
      end;
      if not MemoContains(Memo, PC, InputPos) then
        Exit(True);
    end;
    Result := False;
  end;

  function BacktrackOrFail: Boolean;
  begin
    if StackTop >= 0 then
      MemoAdd(Memo, PC, InputPos);
    Result := PopBacktrack;
  end;

  function TailIsSimpleAccept(APC: Integer): Boolean;
  var
    TailBx: Integer;
    TailInstr: UInt32;
    TailOp: TRegExpOpCode;
  begin
    if (APC < 0) or (APC >= Length(AProgram.Code)) then
      Exit(False);

    TailInstr := AProgram.Code[APC];
    TailOp := TRegExpOpCode(TailInstr and $FF);
    TailBx := Integer(TailInstr shr 8);
    if TailOp = RX_ASSERT_END then
    begin
      if TailBx <> 0 then
        Exit(False);
      Inc(APC);
    end;

    while APC < Length(AProgram.Code) do
    begin
      TailOp := TRegExpOpCode(AProgram.Code[APC] and $FF);
      case TailOp of
        RX_SAVE:
          Inc(APC);
        RX_MATCH:
          Exit(True);
      else
        Exit(False);
      end;
    end;

    Result := False;
  end;

  // A loop whose body is one character-matching instruction (x*, [a-z]*,
  // .*) consumes as many characters as it can in one step. When the rest of
  // the pattern can only accept, no alternative is kept; otherwise one
  // backtrack entry stands for every shorter count, instead of one entry
  // per iteration, so the loop's backtracking state does not grow with the
  // subject.
  function TrySimpleGreedyLoop(ASplitPC, AExitPC: Integer): Boolean;
  var
    BodyBx: Integer;
    BodyInstr: UInt32;
    BodyOp: TRegExpOpCode;
    JumpInstr: UInt32;
    Matched: Boolean;
    Iterations: Integer;
    RunStart: Integer;
    SimpleTail: Boolean;
  begin
    Result := False;
    if ABackward or (ASplitPC + 2 >= Length(AProgram.Code)) then
      Exit;

    BodyInstr := AProgram.Code[ASplitPC + 1];
    BodyOp := TRegExpOpCode(BodyInstr and $FF);
    BodyBx := Integer(BodyInstr shr 8);
    case BodyOp of
      RX_CHAR, RX_CHAR_CLASS, RX_CHAR_CLASS_NEG, RX_ANY:
        ;
    else
      Exit;
    end;

    JumpInstr := AProgram.Code[ASplitPC + 2];
    if (TRegExpOpCode(JumpInstr and $FF) <> RX_JUMP) or
       (Integer(JumpInstr shr 8) <> ASplitPC) then
      Exit;

    SimpleTail := TailIsSimpleAccept(AExitPC);
    RunStart := InputPos;
    Iterations := 0;
    while ReadInputCodePoint(AInput, InputPos, AProgram.FullUnicode,
      CodePoint, ByteLen) do
    begin
      case BodyOp of
        RX_CHAR:
          Matched := CodePoint = Cardinal(BodyBx);
        RX_CHAR_CLASS:
          Matched := CharClassContains(AProgram.CharClasses[BodyBx], CodePoint);
        RX_CHAR_CLASS_NEG:
          Matched := not CharClassContains(AProgram.CharClasses[BodyBx], CodePoint);
        RX_ANY:
          Matched := (BodyBx <> 0) or not IsLineTerminator(CodePoint);
      else
        Matched := False;
      end;
      if not Matched then
        Break;

      Inc(InputPos, ByteLen);
      Inc(Iterations);
      if (Iterations and 4095) = 0 then
        PollMatcher;
    end;

    if not SimpleTail then
    begin
      // Before runs were kept, a loop whose tail can fail iterated one
      // character at a time, at three steps (split, body, jump) each. The
      // scan is charged the same, so a rescan (^a*a*b rescans the second a*
      // for every count of the first) reaches the step limit where it did
      // before; at a lower charge an unanchored search runs its larger
      // budget at every start position. A loop whose tail can only accept
      // was scanned without a charge and still is: charging it would make
      // /^[ab]*a*$/ throw on 5,000 characters, where it returns false.
      Inc(StepCount, 3 * Int64(Iterations));
      if StepCount > StepLimit then
        raise ERegExpRuntimeError.Create(SStepLimitExceeded);
      // The protocol's order: continue after the loop at the longest count,
      // then at each shorter count down to zero iterations.
      if InputPos > RunStart then
      begin
        PushBacktrack(-AExitPC - 1, InputPos - CodePointWidthBefore(InputPos,
          RunStart));
        AStack[StackTop].RunStart := RunStart;
      end;
    end;
    PC := AExitPC;
    Result := True;
  end;

begin
  Result := False;
  SlotCount := ASlotCount;
  PC := AStartPC;
  InputPos := AStartPos;
  StepCount := 0;
  StepLimit := RegExpStepLimit(AInput.Length);
  if APollSteps = nil then
  begin
    OwnPollSteps := 0;
    PollSteps := @OwnPollSteps;
  end
  else
    PollSteps := APollSteps;
  StackTop := -1;
  RepeatDepth := 0;
  // The memo records that a path failed at an instruction and position, and
  // a later path with other captures can still succeed there when a back
  // reference reads them: /(a+){1,3}\1/ on "aaa" must try every count of
  // (a+). Such a program runs without the memo; the step limit still bounds it.
  MemoInit(Memo, AProgram.HasBackreferences);

  while PC < Length(AProgram.Code) do
  begin
    Inc(StepCount);
    if StepCount > StepLimit then
      raise ERegExpRuntimeError.Create(SStepLimitExceeded);
    // Catastrophic backtracking can spin here for seconds inside a single
    // exec/test call; poll the run's limits periodically. The 255 mask
    // composes with PollMatcher's own 1/256 throttle: one unit of native work
    // per 64K steps here. The count runs on through the lookarounds this
    // call starts, so their short runs reach a poll too.
    Inc(PollSteps^);
    if PollSteps^ > DISPATCH_POLL_MASK then
    begin
      PollSteps^ := 0;
      PollMatcher;
    end;

    Instr := AProgram.Code[PC];
    Op := TRegExpOpCode(Instr and $FF);
    Bx := Integer(Instr shr 8);

    case Op of
      RX_CHAR:
        begin
          if ABackward then
          begin
            if not ReadInputCodePointBefore(AInput, InputPos,
               AProgram.FullUnicode, CodePoint, ByteLen) then
            begin
              if not BacktrackOrFail then Exit;
              Continue;
            end;
          end
          else if not ReadInputCodePoint(AInput, InputPos,
             AProgram.FullUnicode, CodePoint, ByteLen) then
          begin
            if not BacktrackOrFail then Exit;
            Continue;
          end;
          MatchCP := Cardinal(Bx);
          if CodePoint <> MatchCP then
          begin
            if not BacktrackOrFail then Exit;
            Continue;
          end;
          if ABackward then
            Dec(InputPos, ByteLen)
          else
            Inc(InputPos, ByteLen);
          Inc(PC);
        end;

      RX_CHAR_CLASS:
        begin
          if ABackward then
          begin
            if not ReadInputCodePointBefore(AInput, InputPos,
               AProgram.FullUnicode, CodePoint, ByteLen) then
            begin
              if not BacktrackOrFail then Exit;
              Continue;
            end;
          end
          else if not ReadInputCodePoint(AInput, InputPos,
             AProgram.FullUnicode, CodePoint, ByteLen) then
          begin
            if not BacktrackOrFail then Exit;
            Continue;
          end;
          if not CharClassContains(AProgram.CharClasses[Bx], CodePoint) then
          begin
            if not BacktrackOrFail then Exit;
            Continue;
          end;
          if ABackward then
            Dec(InputPos, ByteLen)
          else
            Inc(InputPos, ByteLen);
          Inc(PC);
        end;

      RX_CHAR_CLASS_NEG:
        begin
          if ABackward then
          begin
            if not ReadInputCodePointBefore(AInput, InputPos,
               AProgram.FullUnicode, CodePoint, ByteLen) then
            begin
              if not BacktrackOrFail then Exit;
              Continue;
            end;
          end
          else if not ReadInputCodePoint(AInput, InputPos,
             AProgram.FullUnicode, CodePoint, ByteLen) then
          begin
            if not BacktrackOrFail then Exit;
            Continue;
          end;
          if CharClassContains(AProgram.CharClasses[Bx], CodePoint) then
          begin
            if not BacktrackOrFail then Exit;
            Continue;
          end;
          if ABackward then
            Dec(InputPos, ByteLen)
          else
            Inc(InputPos, ByteLen);
          Inc(PC);
        end;

      RX_ANY:
        begin
          if ABackward then
          begin
            if not ReadInputCodePointBefore(AInput, InputPos,
               AProgram.FullUnicode, CodePoint, ByteLen) then
            begin
              if not BacktrackOrFail then Exit;
              Continue;
            end;
          end
          else if not ReadInputCodePoint(AInput, InputPos,
             AProgram.FullUnicode, CodePoint, ByteLen) then
          begin
            if not BacktrackOrFail then Exit;
            Continue;
          end;
          if (Bx = 0) and IsLineTerminator(CodePoint) then
          begin
            if not BacktrackOrFail then Exit;
            Continue;
          end;
          if ABackward then
            Dec(InputPos, ByteLen)
          else
            Inc(InputPos, ByteLen);
          Inc(PC);
        end;

      RX_SPLIT:
        begin
          if ((AInput.Length - InputPos) >= SIMPLE_GREEDY_LOOP_MIN_REMAINING) and
             TrySimpleGreedyLoop(PC, Bx) then
          begin
            // The per-iteration path reached the loop's exit at the run's
            // end through a memo-checked backtrack entry; so does this.
            if MemoContains(Memo, PC, InputPos) and not PopBacktrack then
              Exit;
            Continue;
          end;
          if not MemoContains(Memo, Bx, InputPos) then
            PushBacktrack(Bx, InputPos);
          Inc(PC);
        end;

      RX_SPLIT_LAZY:
        begin
          if not MemoContains(Memo, PC + 1, InputPos) then
            PushBacktrack(PC + 1, InputPos);
          PC := Bx;
        end;

      RX_JUMP:
        begin
          if (Bx >= 0) and (Bx < Length(AProgram.Code)) and
             (TRegExpOpCode(AProgram.Code[Bx] and $FF) = RX_SPLIT) then
          begin
          if (StackTop >= 0) and
             (AStack[StackTop].PC = Integer(AProgram.Code[Bx] shr 8)) and
             (AStack[StackTop].InputPos = InputPos) then
          begin
            PC := Integer(AProgram.Code[Bx] shr 8);
            if SlotCount > 0 then
              Move(AStack[StackTop].Slots[0], ASlots[0],
                SlotCount * SizeOf(Integer));
            RepeatDepth := AStack[StackTop].RepeatDepth;
            Dec(StackTop);
            Continue;
          end;
          end;
          PC := Bx;
        end;

      RX_SAVE:
        begin
          if Bx < SlotCount then
            ASlots[Bx] := InputPos;
          Inc(PC);
        end;

      RX_CLEAR_CAPTURES:
        begin
          RefStart := Bx shr CLEAR_CAPTURE_COUNT_BITS;
          RefEnd := RefStart + (Bx and CLEAR_CAPTURE_COUNT_MASK) - 1;
          for RefPos := RefStart to RefEnd do
          begin
            if (RefPos * 2) < SlotCount then
              ASlots[RefPos * 2] := -1;
            if (RefPos * 2 + 1) < SlotCount then
              ASlots[RefPos * 2 + 1] := -1;
          end;
          Inc(PC);
        end;

      RX_REPEAT_ENTER:
        begin
          if RepeatDepth >= Length(RepeatStack) then
            SetLength(RepeatStack, RepeatDepth * 2 + 8);
          RepeatStack[RepeatDepth] := InputPos;
          Inc(RepeatDepth);
          Inc(PC);
        end;

      RX_REPEAT_CHECK:
        begin
          if RepeatDepth <= 0 then
            raise ERegExpRuntimeError.Create('Invalid regular expression bytecode: repeat check without enter');
          Dec(RepeatDepth);
          if RepeatStack[RepeatDepth] = InputPos then
          begin
            if not BacktrackOrFail then Exit;
            Continue;
          end;
          Inc(PC);
        end;

      RX_CAPTURE_UNDEFINED_JUMP:
        begin
          if (PC + 1) >= Length(AProgram.Code) then
            raise ERegExpRuntimeError.Create('Invalid regular expression bytecode: capture guard without target');
          RefStart := -1;
          RefEnd := -1;
          if (Bx * 2) < SlotCount then
            RefStart := ASlots[Bx * 2];
          if (Bx * 2 + 1) < SlotCount then
            RefEnd := ASlots[Bx * 2 + 1];
          if (RefStart < 0) or (RefEnd < 0) or (RefStart > RefEnd) then
            PC := Integer(AProgram.Code[PC + 1] shr 8)
          else
            Inc(PC, 2);
        end;

      RX_STRING_SET:
        begin
          if ABackward or (not TryMatchStringSet(Bx, PC + 1)) then
          begin
            if not BacktrackOrFail then Exit;
            Continue;
          end;
          Inc(PC);
        end;

      RX_BACKREF:
        begin
          Negated := (Bx and BACKREF_STRICT_FLAG) <> 0;
          BackrefICase := (Bx and BACKREF_ICASE_FLAG) <> 0;
          BackrefUnicode := (Bx and BACKREF_UNICODE_FLAG) <> 0;
          // A program that reads code points compares them here too; only the
          // u flag also folds case as Unicode does (CompileRegExp's
          // AMatchCodePoints keeps the folding of a pattern without it).
          BackrefCodePoints := BackrefUnicode or AProgram.FullUnicode;
          BackrefGroup := Bx and BACKREF_INDEX_MASK;
          RefStart := -1;
          RefEnd := -1;
          if (BackrefGroup * 2) < SlotCount then
            RefStart := ASlots[BackrefGroup * 2];
          if (BackrefGroup * 2 + 1) < SlotCount then
            RefEnd := ASlots[BackrefGroup * 2 + 1];
          if (RefStart < 0) or (RefEnd < 0) or (RefStart > RefEnd) then
          begin
            if Negated then
            begin
              if not BacktrackOrFail then Exit;
              Continue;
            end;
            Inc(PC);
            Continue;
          end;
          RefEnd := ASlots[BackrefGroup * 2 + 1];
          ComparePos := InputPos;
          if ABackward then
          begin
            ComparePos := InputPos - (RefEnd - RefStart);
            // A program that reads code points never starts a comparison
            // inside a surrogate pair. Under u and v the input is a list of
            // code points (ES2026 §22.2.7.2 RegExpBuiltinExec), and a back
            // reference matched backwards starts len characters before the
            // current one (ES2026 §22.2.2.7.2 BackreferenceMatcher);
            // CompileRegExp's AMatchCodePoints reads code points the same way
            // (ADR 0312). So an unpaired surrogate the group took is never
            // compared with the half of a pair.
            if (ComparePos < 0) or (AProgram.FullUnicode and
               (ComparePos > 0) and (ComparePos < AInput.Length) and
               IsLowSurrogate(AInput.Units[ComparePos]) and
               IsHighSurrogate(AInput.Units[ComparePos - 1])) then
            begin
              if not BacktrackOrFail then Exit;
              Continue;
            end;
          end;
          RefPos := RefStart;
          LookMatched := True;
          BackrefPollLeft := BACKREF_POLL_INTERVAL;
          while RefPos < RefEnd do
          begin
            { one step compares the whole capture: a long one is polled as it goes. A countdown, not
              `Inc(N); if (N and 255) = 0`: FPC 3.3.1's i386 optimizer drops that test's low-byte compare and
              branches on the add's flags, so the poll never ran }
            Dec(BackrefPollLeft);
            if BackrefPollLeft = 0 then
            begin
              BackrefPollLeft := BACKREF_POLL_INTERVAL;
              PollMatcher;
            end;
            if not ReadInputCodePoint(AInput, RefPos, BackrefCodePoints,
               RefCP, RefByteLen) then
            begin
              LookMatched := False;
              Break;
            end;
            if not ReadInputCodePoint(AInput, ComparePos, BackrefCodePoints,
               InputCP, InputByteLen) then
            begin
              LookMatched := False;
              Break;
            end;
            if RefCP <> InputCP then
            begin
              if BackrefICase then
              begin
                RefCP := RegExpCanonicalizeCodePoint(RefCP, BackrefUnicode, True);
                InputCP := RegExpCanonicalizeCodePoint(InputCP, BackrefUnicode,
                  True);
              end;
              if RefCP <> InputCP then
              begin
                LookMatched := False;
                Break;
              end;
            end;
            Inc(RefPos, RefByteLen);
            Inc(ComparePos, InputByteLen);
          end;
          if not LookMatched then
          begin
            if not BacktrackOrFail then Exit;
            Continue;
          end;
          if ABackward then
            InputPos := InputPos - (RefEnd - RefStart)
          else
            InputPos := ComparePos;
          Inc(PC);
        end;

      RX_ASSERT_START:
        begin
          if Bx <> 0 then
          begin
            if InputPos > 0 then
            begin
              if not GetCodePointBefore(AInput, InputPos,
                 AProgram.FullUnicode, BeforeCP) or
                 not IsLineTerminator(BeforeCP) then
              begin
                if not BacktrackOrFail then Exit;
                Continue;
              end;
            end;
          end
          else
          begin
            if InputPos > 0 then
            begin
              if not BacktrackOrFail then Exit;
              Continue;
            end;
          end;
          Inc(PC);
        end;

      RX_ASSERT_END:
        begin
          if Bx <> 0 then
          begin
            if ReadInputCodePoint(AInput, InputPos, AProgram.FullUnicode,
               CodePoint, ByteLen) then
            begin
              if not IsLineTerminator(CodePoint) then
              begin
                if not BacktrackOrFail then Exit;
                Continue;
              end;
            end;
          end
          else
          begin
            if InputPos < AInput.Length then
            begin
              if not BacktrackOrFail then Exit;
              Continue;
            end;
          end;
          Inc(PC);
        end;

      RX_ASSERT_WORD:
        begin
          Negated := (Bx and WORD_ASSERT_NEGATED_FLAG) <> 0;
          WordIgnoreCase := (Bx and WORD_ASSERT_ICASE_FLAG) <> 0;
          BeforeIsWord := False;
          AfterIsWord := False;
          if GetCodePointBefore(AInput, InputPos, AProgram.FullUnicode,
             BeforeCP) then
            BeforeIsWord := IsWordChar(BeforeCP, AProgram.FullUnicode,
              WordIgnoreCase);
          if ReadInputCodePoint(AInput, InputPos, AProgram.FullUnicode,
             CodePoint, ByteLen) then
            AfterIsWord := IsWordChar(CodePoint, AProgram.FullUnicode,
              WordIgnoreCase);
          if Negated then
          begin
            if BeforeIsWord <> AfterIsWord then
            begin
              if not BacktrackOrFail then Exit;
              Continue;
            end;
          end
          else
          begin
            if BeforeIsWord = AfterIsWord then
            begin
              if not BacktrackOrFail then Exit;
              Continue;
            end;
          end;
          Inc(PC);
        end;

      RX_LOOKAHEAD:
        begin
          Negated := (Bx and LOOK_NEGATED_FLAG) <> 0;
          LookEnd := Bx and LOOK_TARGET_MASK;
          SetLength(LookSlots, SlotCount);
          Move(ASlots[0], LookSlots[0], SlotCount * SizeOf(Integer));
          if ALookDepth >= NESTING_UNCHECKED_DEPTH then
            CheckLookaroundStack(ALookDepth);
          LookMatched := RunVM(AProgram, AInput, InputPos, LookSlots,
            SlotCount, LookStack, PC + 1, nil, False, ALookDepth + 1, PollSteps);
          if Negated then
          begin
            if LookMatched then
            begin
              if not BacktrackOrFail then Exit;
              Continue;
            end;
          end
          else
          begin
            if not LookMatched then
            begin
              if not BacktrackOrFail then Exit;
              Continue;
            end;
            Move(LookSlots[0], ASlots[0], SlotCount * SizeOf(Integer));
          end;
          PC := LookEnd;
        end;

      RX_LOOKBEHIND:
        begin
          Negated := (Bx and LOOK_NEGATED_FLAG) <> 0;
          LookEnd := Bx and LOOK_TARGET_MASK;
          SetLength(LookSlots, SlotCount);
          Move(ASlots[0], LookSlots[0], SlotCount * SizeOf(Integer));
          if ALookDepth >= NESTING_UNCHECKED_DEPTH then
            CheckLookaroundStack(ALookDepth);
          LookMatched := RunVM(AProgram, AInput, InputPos, LookSlots,
            SlotCount, LookStack, PC + 1, nil, True, ALookDepth + 1, PollSteps);
          if Negated then
          begin
            if LookMatched then
            begin
              if not BacktrackOrFail then Exit;
              Continue;
            end;
          end
          else
          begin
            if not LookMatched then
            begin
              if not BacktrackOrFail then Exit;
              Continue;
            end;
            Move(LookSlots[0], ASlots[0], SlotCount * SizeOf(Integer));
          end;
          PC := LookEnd;
        end;

      RX_MATCH:
        begin
          if AEndPos <> nil then
            AEndPos^ := InputPos;
          Result := True;
          Exit;
        end;

      RX_FAIL:
        begin
          if not BacktrackOrFail then Exit;
          Continue;
        end;
    else
      raise ERegExpRuntimeError.CreateFmt(
        'Invalid regular expression bytecode: opcode %d at PC %d',
        [Ord(Op), PC]);
    end;
  end;
end;

// Per-thread memo of the most recently decoded subjects. Repeated exec/test
// calls (and the global loops of replace/match/split/matchAll when they run
// through the RegExpExec protocol) re-enter ExecuteRegExpVM once per match
// against the same immutable subject string, so caching the decode avoids
// re-decoding the whole input on every match. TRegExpMatcher, which those
// loops use with the built-in exec, decodes through the same memo once.
// Identity-keyed (the driver passes the same string instance each iteration),
// so the hit check is O(1). Pure optimization — clearing it is always safe.
// Two entries, most recent first: a decode evicts the older one (the managed
// assignments release its string/array, so the cache never grows), and a hit
// on the older one swaps them. Two entries let a loop over one long subject
// (matchAll's next() calls, an exec loop) match other strings in its body
// without re-decoding the long one on every step.
// FPC does not auto-finalize managed threadvars at thread exit. ClearRegExpInputMemo
// is registered with Goccia.ThreadCleanupRegistry from this unit's initialization,
// so the registry drain releases each thread's entries on worker exit
// (ShutdownThreadRuntime) and the main thread's on process shutdown (the
// registry's finalization) — no thread retains a residual.
threadvar
  GRegExpInputMemoStr: string;
  GRegExpInputMemoUnits: TRegExpInputUnits;
  GRegExpInputMemoLength: Integer;
  GRegExpInputMemoValid: Boolean;
  GRegExpInputMemoOlderStr: string;
  GRegExpInputMemoOlderUnits: TRegExpInputUnits;
  GRegExpInputMemoOlderLength: Integer;
  GRegExpInputMemoOlderValid: Boolean;

// Swaps the two entries. Kept out of TryGetRegExpInputMemo, whose hit path
// must stay free of managed temporaries.
procedure PromoteOlderRegExpInputMemo;
var
  Str: string;
  Units: TRegExpInputUnits;
  Len: Integer;
begin
  Str := GRegExpInputMemoStr;
  Units := GRegExpInputMemoUnits;
  Len := GRegExpInputMemoLength;
  GRegExpInputMemoOlderValid := GRegExpInputMemoValid;
  GRegExpInputMemoStr := GRegExpInputMemoOlderStr;
  GRegExpInputMemoUnits := GRegExpInputMemoOlderUnits;
  GRegExpInputMemoLength := GRegExpInputMemoOlderLength;
  GRegExpInputMemoValid := True;
  GRegExpInputMemoOlderStr := Str;
  GRegExpInputMemoOlderUnits := Units;
  GRegExpInputMemoOlderLength := Len;
end;

function TryGetRegExpInputMemo(const AInput: string;
  out ADecodedInput: TRegExpInput): Boolean; {$IFDEF FPC}inline;{$ENDIF}
begin
  Result := GRegExpInputMemoValid and
    (Pointer(AInput) = Pointer(GRegExpInputMemoStr));
  if not Result and GRegExpInputMemoOlderValid and
     (Pointer(AInput) = Pointer(GRegExpInputMemoOlderStr)) then
  begin
    PromoteOlderRegExpInputMemo;
    Result := True;
  end;
  if Result then
  begin
    ADecodedInput.Units := GRegExpInputMemoUnits;
    ADecodedInput.Length := GRegExpInputMemoLength;
  end;
end;

procedure GetRegExpInput(const AInput: string;
  out ADecodedInput: TRegExpInput); {$IFDEF FPC}inline;{$ENDIF}
begin
  if TryGetRegExpInputMemo(AInput, ADecodedInput) then
    Exit;

  BuildRegExpInput(AInput, ADecodedInput);
  GRegExpInputMemoOlderStr := GRegExpInputMemoStr;
  GRegExpInputMemoOlderUnits := GRegExpInputMemoUnits;
  GRegExpInputMemoOlderLength := GRegExpInputMemoLength;
  GRegExpInputMemoOlderValid := GRegExpInputMemoValid;
  GRegExpInputMemoStr := AInput;
  GRegExpInputMemoUnits := ADecodedInput.Units;
  GRegExpInputMemoLength := ADecodedInput.Length;
  GRegExpInputMemoValid := True;
end;

function RegExpInputCodeUnitLength(const AInput: string): Integer;
var
  Input: TRegExpInput;
begin
  GetRegExpInput(AInput, Input);
  Result := Input.Length;
end;

// Runs the program from AStartIndex (only there when ARequireStart, else at
// the first matching position from there on), leaving the capture slots of a
// match in ASlots.
function ScanRegExpInput(const AProgram: TRegExpProgram;
  const AInput: TRegExpInput; const AStartIndex: Integer;
  const ARequireStart: Boolean; var ASlots: array of Integer;
  const ASlotCount: Integer; var AStack: TBacktrackStack): Boolean;
var
  StartPos: Integer;
begin
  StartPos := NormalizeInputIndex(AInput, AStartIndex, AProgram.FullUnicode);
  if ARequireStart then
  begin
    FillChar(ASlots[0], ASlotCount * SizeOf(Integer), $FF);
    Exit(RunVM(AProgram, AInput, StartPos, ASlots, ASlotCount, AStack));
  end;
  if AProgram.StartCheck.Enabled then
    StartPos := FindNextStartCandidate(AProgram.StartCheck, AInput, StartPos,
      AProgram.FullUnicode);
  while StartPos <= AInput.Length do
  begin
    // Unanchored scans re-run the VM at every input position; on a long
    // non-matching subject this loop runs millions of times inside one
    // exec/test call, so poll the run's limits here too. Deliberately
    // unmasked: PollMatcher's own 1/256 counter throttles it.
    PollMatcher;
    FillChar(ASlots[0], ASlotCount * SizeOf(Integer), $FF);
    if RunVM(AProgram, AInput, StartPos, ASlots, ASlotCount, AStack) then
      Exit(True);
    if StartPos >= AInput.Length then
      Break;
    StartPos := AdvanceInputIndex(AInput, StartPos, AProgram.FullUnicode);
    if AProgram.StartCheck.Enabled then
      StartPos := FindNextStartCandidate(AProgram.StartCheck, AInput, StartPos,
        AProgram.FullUnicode);
  end;
  Result := False;
end;

function ExecuteRegExpVM(const AProgram: TRegExpProgram;
  const AInput: string; const AStartIndex: Integer;
  const ARequireStart: Boolean; out AResult: TRegExpVMResult): Boolean;
var
  Input: TRegExpInput;
  SlotCount: Integer;
  Slots: array of Integer;
  Stack: TBacktrackStack;
begin
  Result := False;
  AResult.Matched := False;
  if not TryGetRegExpInputMemo(AInput, Input) then
  begin
    if (not ARequireStart) and StartCheckIsASCIIOnly(AProgram.StartCheck) and
       not RawInputHasASCIIStartCandidate(AProgram.StartCheck, AInput) then
      Exit;
    GetRegExpInput(AInput, Input);
  end;
  SlotCount := (AProgram.CaptureCount + 1) * 2;
  SetLength(Slots, SlotCount);
  if ScanRegExpInput(AProgram, Input, AStartIndex, ARequireStart, Slots,
     SlotCount, Stack) then
  begin
    AResult.Matched := True;
    SetLength(AResult.CaptureSlots, SlotCount);
    Move(Slots[0], AResult.CaptureSlots[0], SlotCount * SizeOf(Integer));
    Result := True;
  end;
end;

{ TRegExpMatcher }

constructor TRegExpMatcher.Create(const AProgram: TRegExpProgram;
  const AText: string);
begin
  inherited Create;
  FProgram := AProgram;
  FText := AText;
  FSlotCount := (AProgram.CaptureCount + 1) * 2;
  SetLength(FSlots, FSlotCount);
end;

function TRegExpMatcher.Exec(const AStartIndex: Integer;
  const ARequireStart: Boolean): Boolean;
begin
  // Decoded once for all matches: unlike ExecuteRegExpVM, no raw scan for a
  // possible first character first, which a subject that has one would pay
  // on top of the decode. (The global loops decoded the subject up front
  // before this class existed, to measure it.)
  if not FDecoded then
  begin
    GetRegExpInput(FText, FInput);
    FDecoded := True;
  end;
  Result := ScanRegExpInput(FProgram, FInput, AStartIndex, ARequireStart,
    FSlots, FSlotCount, FStack);
  // Reusing the stack saves allocations only while it is small; a large one
  // (each entry holds two dynamic arrays) is not kept for the next match.
  // When a VM limit or a timeout ends the scan, the caller frees the matcher
  // or calls ReleaseBuffers.
  if Length(FStack) > MAX_RETAINED_BACKTRACK_ENTRIES then
    SetLength(FStack, 0);
end;

procedure TRegExpMatcher.ReleaseBuffers;
begin
  FInput.Units := nil;
  FInput.Length := 0;
  FDecoded := False;
  SetLength(FStack, 0);
end;

function TRegExpMatcher.RetainedBacktrackCapacity: Integer;
begin
  Result := Length(FStack);
end;

function TRegExpMatcher.Slot(const AIndex: Integer): Integer;
begin
  Result := FSlots[AIndex];
end;

// FPC does not auto-finalize managed threadvars at thread exit; registered in
// this unit's initialization so the registry drain releases this thread's memo
// on worker exit and at main-thread shutdown, keeping its retained subject/units
// from leaking.
procedure ClearRegExpInputMemo;
begin
  GRegExpInputMemoStr := '';
  SetLength(GRegExpInputMemoUnits, 0);
  GRegExpInputMemoLength := 0;
  GRegExpInputMemoValid := False;
  GRegExpInputMemoOlderStr := '';
  SetLength(GRegExpInputMemoOlderUnits, 0);
  GRegExpInputMemoOlderLength := 0;
  GRegExpInputMemoOlderValid := False;
end;

initialization
  {$I Goccia.RegExp.VM.ThreadState.inc}
  RegisterThreadvarCleanup(@ClearRegExpInputMemo);

end.
