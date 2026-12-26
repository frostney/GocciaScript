program NativeStackReserveTest;

{ The native stack a host's own natives find, however deep the script that calls them is.

  A script recurses until its calls throw a RangeError, and the engine lets it use the thread's stack down to a margin
  of 512 KiB. That is enough for the engine's built-ins, and it can be too little for a native of the host's that
  recurses on its own, such as one that walks a nested document. A host that has such natives sets
  Engine.NativeStackReserve, and a call that would leave less than the reserve free throws the RangeError.

  This program defines a native, stackLeft(), that measures how much of the thread's stack lies below it, and runs
  scripts that call it at every level of a recursion on threads with stacks of a known size:

  - through a built-in ([1].map(go), "a".replace("a", go)): each level enters the interpreter again from native code.
  - through plain calls, which nest on the native stack only where they are compiled (GOCCIA_JIT=1 GOCCIA_JIT_HOT=1
    compiles every function on its first entry).

  The least stackLeft() measured must be the reserve or more, the scripts must use the stack above it, and the script
  must be able to catch the RangeError and go on. The nesting checks of the parser stand on the same floor, which is read
  from the shared unit that holds it. Each thread runs one engine after another: the reserve ends with its engine, and
  the next engine's natives, one from a template included, find what the engine itself keeps. An engine from a template keeps the reserve
  it is given, also when a setting changed after it was made has it built again. A stack of 2 MiB or less keeps none, and
  a larger one always leaves 2 MiB beside the reserve.

  Prints "Native stack reserve: passed". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes,
  SysUtils,

  Goccia.NativeStackBounds,

  Goccia.Core,
  Goccia.Embed,
  Goccia.VM;

const
  KIB = 1024;
  MIB = 1024 * KIB;
  LARGE_STACK = 64 * MIB;
  MIDDLE_STACK = 8 * MIB;
  { keeps 512 KiB for a host that asks for more: the engine leaves 2 MiB of a stack beside a reserve (Goccia.Core) }
  LOW_STACK = 5 * MIB div 2;
  { keep none }
  BARE_STACK = 3 * MIB div 2;
  SMALL_STACK = 512 * KIB;
  RESERVE_LEAVES = 2 * MIB;
  { how far above its bound the deepest call may stay: the native frames of one level and the engine's headroom for a
    re-entry, or for compiled code, above its guard }
  SLACK = 512 * KIB;
  { how far apart the same recursion may end in two runs }
  SAME = 16 * KIB;
  { what the engine keeps by itself on a stack of 1.25 MiB or more: its margin of 512 KiB, less the frames between its
    check of a native's call and the native }
  ENGINE_BOUND = 448 * KIB;

  { every way back into the script is tried to its end; the last line shows that the script goes on after it }
  THROUGH_BUILT_INS: UnicodeString =
    'const ends = [];' +
    'const viaMap = () => { stackLeft(); [1].map(viaMap); };' +
    'const viaReplace = () => { stackLeft(); "a".replace("a", viaReplace); return ""; };' +
    'for (const go of [viaMap, viaReplace]) { try { go(); ends.push("returned"); } catch (e) { ends.push(e.name); } }' +
    'stackLeft();' +
    'if (ends.join() !== "RangeError,RangeError") throw new Error("the recursions ended as " + ends.join());';
  { a depth the frame bound allows; compiled calls stop nesting on the native stack above the reserve, and the rest
    are interpreted, so that no level finds a native refused }
  THROUGH_CALLS: UnicodeString =
    'const go = (n) => { stackLeft(); return n === 0 ? 0 : 1 + go(n - 1); };' +
    'if (go(190000) !== 190000) throw new Error("the calls gave another count");';

type
  { a thread asked to have a stack of ASize bytes; the engines it runs, one after another, are held to the bounds the
    system gives for it (a build with stack checking gives the part Free Pascal's runtime recorded) }
  TStackThread = class(TThread)
  protected
    procedure Execute; override;
  public
    Asked: PtrUInt;
    Tries: Integer;
    constructor Create(ASize: PtrUInt; ATries: Integer);
  end;

threadvar
  { the thread's stack: its lowest address, and the least a call of stackLeft() found below it }
  StackLow, LeastLeft: NativeUInt;

var
  Failures: string;
  Template: TGocciaEngineTemplate;
  { every function is compiled on its first entry (GOCCIA_JIT_HOT=1), so that plain calls nest on the native stack }
  AllCompiled: Boolean;

{ stackLeft(): notes how much native stack is left below the call }
function StackLeft(AArgs: PValue; AArgc: Integer; var AValue: TValue): Boolean;
var
  Left: NativeUInt;
begin
  Left := NativeUInt(@Left) - StackLow;
  if Left < LeastLeft then LeastLeft := Left;
  AValue := VUndefined;
  Result := True;
end;

procedure Check(const AWhat, AWrong: string);
begin
  if AWrong <> '' then
    Failures := Failures + LineEnding + '  ' + AWhat + ': ' + AWrong;
end;

{ Whether the floor of the parser's nesting checks lies above AReserve bytes of the thread's stack, and close to it. What
  is wrong with it, or '' }
function NestingFloor(AReserve: NativeUInt): string;
var
  Floor: NativeUInt;
begin
  Floor := NativeStackLimit - StackLow;
  if (Floor > AReserve + ENGINE_BOUND) and (Floor <= AReserve + ENGINE_BOUND + SLACK) then Exit('');
  Result := Format('source nests down to %d KiB of the stack, and %d KiB are reserved',
    [Floor div KIB, AReserve div KIB]);
end;

{ One run of ASource on AEngine, which it frees: the least stack a native may find is ABound, and one of the calls must
  come within SLACK of it, unless ANear is False. What went wrong, or '' }
function RunOn(AEngine: TGocciaEngine; const ASource: UnicodeString; ABound: NativeUInt; ANear: Boolean): string;
var
  RunResult: TGocciaRunResult;
  ErrorText: UnicodeString;
begin
  Result := '';
  LeastLeft := High(NativeUInt);
  try
    if not AEngine.PrepareHost(ErrorText) then Exit('host setup: ' + string(ErrorText));
    if ABound >= ENGINE_BOUND then Result := NestingFloor(ABound - ENGINE_BOUND);
    if Result <> '' then Exit;
    DefineNative(GlobalObj, 'stackLeft', @StackLeft, 0);
    RunResult := AEngine.Run('recursion.js', ASource);
    if not RunResult.Ok then
      Result := 'the script should run to its end: ' + string(RunResult.ErrorMessage)
    else if LeastLeft < ABound then
      Result := Format('a native was called with %d KiB of the stack left, less than %d KiB',
        [LeastLeft div KIB, ABound div KIB])
    else if ANear and (LeastLeft > ABound + SLACK) then
      Result := Format('the script should use the stack down to about %d KiB, and stopped with %d KiB left',
        [ABound div KIB, LeastLeft div KIB]);
  finally
    AEngine.Free;
  end;
  if (Result = '') and (ABound >= ENGINE_BOUND) then
  begin
    Result := NestingFloor(0);
    if Result <> '' then Result := 'after the engine ended, ' + Result;
  end;
end;

{ the same on an engine of its own with a reserve of AReserve bytes }
function Run(AReserve: PtrUInt; const ASource: UnicodeString; ABound: NativeUInt; ANear: Boolean): string;
var
  Engine: TGocciaEngine;
begin
  Engine := TGocciaEngine.Create;
  if AReserve <> 0 then Engine.NativeStackReserve := AReserve;
  if Engine.NativeStackReserve <> AReserve then
  begin
    Engine.Free;
    Exit('the property should read back as it was set');
  end;
  Result := RunOn(Engine, ASource, ABound, ANear);
end;

{ the same on an engine from Template: a clone, or, with AChanged, one whose timers were switched off after it was
  made, which its host's set-up builds again }
function RunFromTemplate(AChanged: Boolean; AReserve: PtrUInt; const ASource: UnicodeString; ABound: NativeUInt;
  ANear: Boolean): string;
var
  Engine: TGocciaEngine;
begin
  Engine := Template.NewEngine;
  if AReserve <> 0 then Engine.NativeStackReserve := AReserve;
  if AChanged then Engine.ExposeTimers := not Engine.ExposeTimers;
  Result := RunOn(Engine, ASource, ABound, ANear);
end;

{ runs the checks on a new thread with a stack of ASize bytes and waits for it }
procedure RunThread(ASize: PtrUInt; ATries: Integer);
var
  Thread: TStackThread;
begin
  Thread := TStackThread.Create(ASize, ATries);
  try
    Thread.Start;
    Thread.WaitFor;
  finally
    Thread.Free;
  end;
end;

constructor TStackThread.Create(ASize: PtrUInt; ATries: Integer);
begin
  Asked := ASize;
  Tries := ATries;
  inherited Create(True, ASize);
end;

procedure TStackThread.Execute;
var
  Found, Unreserved, Quarter, Most: NativeUInt;
  { whether plain calls use the stack up: only compiled ones do, at about 48 bytes each, so 190,000 of
    them take more than 8 MiB }
  CallsNear: Boolean;
begin
  try
    if not TryGetThreadStackBounds(StackLow, Found) then
      raise Exception.Create('the thread''s stack bounds are unknown');
    { glibc gives a new thread the larger stack of one that has ended: this thread keeps it while another asks again }
    if Found > Asked + Asked div 4 then
    begin
      if Tries = 0 then raise Exception.CreateFmt('the thread has a stack of %d KiB', [Found div KIB]);
      RunThread(Asked, Tries - 1);
      Exit;
    end;
    { compiled code runs only on the thread that holds the JIT }
    JitTakeThread;
    if Found <= RESERVE_LEAVES then
    begin
      Check('built-ins, no reserve', Run(0, THROUGH_BUILT_INS, 64 * KIB, False));
      Unreserved := LeastLeft;
      Check('a reserve on a small stack', Run(16 * MIB, THROUGH_BUILT_INS, 64 * KIB, False));
      if (LeastLeft + SAME < Unreserved) or (LeastLeft > Unreserved + SAME) then
        Check('a reserve on a small stack', Format('should change nothing: %d KiB left, and %d KiB without it',
          [LeastLeft div KIB, Unreserved div KIB]));
      Exit;
    end;
    Quarter := Found div 4;
    if Quarter > Found - RESERVE_LEAVES then Quarter := Found - RESERVE_LEAVES;
    Most := Found div 2;
    if Most > Found - RESERVE_LEAVES then Most := Found - RESERVE_LEAVES;
    CallsNear := AllCompiled and (Found <= MIDDLE_STACK + MIB);
    Check('built-ins, no reserve', Run(0, THROUGH_BUILT_INS, ENGINE_BOUND, True));
    Check('calls, no reserve', Run(0, THROUGH_CALLS, ENGINE_BOUND, CallsNear));
    Check('built-ins, a quarter of the stack', Run(Quarter, THROUGH_BUILT_INS, Quarter + ENGINE_BOUND, True));
    Check('calls, a quarter of the stack', Run(Quarter, THROUGH_CALLS, Quarter + ENGINE_BOUND, CallsNear));
    Check('built-ins, more than the stack', Run(4 * Found, THROUGH_BUILT_INS, Most + ENGINE_BOUND, True));
    Check('calls, more than the stack', Run(4 * Found, THROUGH_CALLS, Most + ENGINE_BOUND, CallsNear));
    Check('built-ins, the engine after a reserve', Run(0, THROUGH_BUILT_INS, ENGINE_BOUND, True));
    Check('built-ins, from a template', RunFromTemplate(False, Quarter, THROUGH_BUILT_INS, Quarter + ENGINE_BOUND, True));
    Check('calls, from a template', RunFromTemplate(False, Quarter, THROUGH_CALLS, Quarter + ENGINE_BOUND, CallsNear));
    Check('built-ins, built again', RunFromTemplate(True, Quarter, THROUGH_BUILT_INS, Quarter + ENGINE_BOUND, True));
    Check('calls, built again', RunFromTemplate(True, Quarter, THROUGH_CALLS, Quarter + ENGINE_BOUND, CallsNear));
    Check('calls, the engine after a reserve', Run(0, THROUGH_CALLS, ENGINE_BOUND, CallsNear));
    Check('calls, a quarter again', Run(Quarter, THROUGH_CALLS, Quarter + ENGINE_BOUND, CallsNear));
    Check('built-ins, from a template after a reserve', RunFromTemplate(False, 0, THROUGH_BUILT_INS, ENGINE_BOUND, True));
    Check('calls, a quarter once more', Run(Quarter, THROUGH_CALLS, Quarter + ENGINE_BOUND, CallsNear));
    Check('calls, from a template after a reserve', RunFromTemplate(False, 0, THROUGH_CALLS, ENGINE_BOUND, CallsNear));
  except
    on E: Exception do Check('the thread', E.Message);
  end;
end;

procedure RunOnStack(ASize: PtrUInt);
var
  Before: string;
begin
  Before := Failures;
  Failures := '';
  RunThread(ASize, 8);
  if Failures <> '' then Failures := LineEnding + Format('on a stack of %d KiB:', [ASize div KIB]) + Failures;
  Failures := Before + Failures;
end;

begin
  Failures := '';
  AllCompiled := GetEnvironmentVariable('GOCCIA_JIT_HOT') = '1';
  Template := TGocciaEngineTemplate.Create(DefaultHostSettings);
  try
    RunOnStack(SMALL_STACK);
    RunOnStack(BARE_STACK);
    RunOnStack(LOW_STACK);
    RunOnStack(MIDDLE_STACK);
    RunOnStack(LARGE_STACK);
  finally
    Template.Free;
  end;
  if Failures <> '' then
  begin
    WriteLn('Native stack reserve: FAILED: ', Failures);
    Halt(1);
  end;
  WriteLn('Native stack reserve: passed');
end.
