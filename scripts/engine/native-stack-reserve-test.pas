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
  must be able to catch the RangeError and go on. Each thread runs one engine after another: the reserve ends with its
  engine, and the next engine's natives find what the engine itself keeps.

  Prints "Native stack reserve: passed". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes,
  SysUtils,

  NativeStackBounds,

  Goccia.Core,
  Goccia.Embed,
  Goccia.VM;

const
  KIB = 1024;
  MIB = 1024 * KIB;
  LARGE_STACK = 64 * MIB;
  MIDDLE_STACK = 8 * MIB;
  SMALL_STACK = 512 * KIB;
  { how far above its bound the deepest call may stay: the native frames of one level and the engine's headroom for a
    re-entry above its guard }
  SLACK = 1 * MIB;
  { what the engine keeps by itself on a stack that is not small: its margin of 512 KiB, less the frames between its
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
    'if (go(100000) !== 100000) throw new Error("the calls gave another count");';

type
  { a thread asked to have a stack of ASize bytes; the engines it runs, one after another, are held to the bounds the
    system gives for it (a build with stack checking gives the part Free Pascal's runtime recorded) }
  TStackThread = class(TThread)
  protected
    procedure Execute; override;
  public
    constructor Create(ASize: PtrUInt);
  end;

threadvar
  { the thread's stack: its lowest address, and the least a call of stackLeft() found below it }
  StackLow, LeastLeft: NativeUInt;

var
  Failures: string;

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

{ One run of ASource on its own engine with a reserve of AReserve bytes: the least stack a native may find is ABound,
  and one of the calls must come within SLACK of it, unless ANear is False. What went wrong, or '' }
function Run(AReserve: PtrUInt; const ASource: UnicodeString; ABound: NativeUInt; ANear: Boolean): string;
var
  Engine: TGocciaEngine;
  RunResult: TGocciaRunResult;
  ErrorText: UnicodeString;
begin
  Result := '';
  LeastLeft := High(NativeUInt);
  Engine := TGocciaEngine.Create;
  try
    if AReserve <> 0 then Engine.NativeStackReserve := AReserve;
    if Engine.NativeStackReserve <> AReserve then Exit('the property should read back as it was set');
    if not Engine.PrepareHost(ErrorText) then Exit('host setup: ' + string(ErrorText));
    DefineNative(GlobalObj, 'stackLeft', @StackLeft, 0);
    RunResult := Engine.Run('recursion.js', ASource);
    if not RunResult.Ok then
      Result := 'the script should run to its end: ' + string(RunResult.ErrorMessage)
    else if LeastLeft < ABound then
      Result := Format('a native was called with %d KiB of the stack left, less than %d KiB',
        [LeastLeft div KIB, ABound div KIB])
    else if ANear and (LeastLeft > ABound + SLACK) then
      Result := Format('the script should use the stack down to about %d KiB, and stopped with %d KiB left',
        [ABound div KIB, LeastLeft div KIB]);
  finally
    Engine.Free;
  end;
end;

constructor TStackThread.Create(ASize: PtrUInt);
begin
  inherited Create(True, ASize);
end;

procedure TStackThread.Execute;
var
  Found: NativeUInt;
begin
  try
    { compiled code runs only on the thread that holds the JIT }
    JitTakeThread;
    if not TryGetThreadStackBounds(StackLow, Found) then
      raise Exception.Create('the thread''s stack bounds are unknown');
    if Found < 2 * MIB then
    begin
      { a small stack has no room to keep a reserve: the script gets what it would get without one }
      Check('a reserve on a small stack', Run(16 * MIB, THROUGH_BUILT_INS, Found div 8, True));
      Exit;
    end;
    Check('built-ins, no reserve', Run(0, THROUGH_BUILT_INS, ENGINE_BOUND, True));
    Check('calls, no reserve', Run(0, THROUGH_CALLS, ENGINE_BOUND, False));
    Check('built-ins, a quarter of the stack', Run(Found div 4, THROUGH_BUILT_INS, Found div 4 + ENGINE_BOUND, True));
    Check('calls, a quarter of the stack', Run(Found div 4, THROUGH_CALLS, Found div 4 + ENGINE_BOUND, False));
    Check('built-ins, more than the stack', Run(4 * Found, THROUGH_BUILT_INS, Found div 2 + ENGINE_BOUND, True));
    Check('calls, more than the stack', Run(4 * Found, THROUGH_CALLS, Found div 2 + ENGINE_BOUND, False));
    Check('built-ins, the engine after a reserve', Run(0, THROUGH_BUILT_INS, ENGINE_BOUND, True));
  except
    on E: Exception do Check('the thread', E.Message);
  end;
end;

procedure RunOnStack(ASize: PtrUInt);
var
  Thread: TStackThread;
  Before: string;
begin
  Before := Failures;
  Failures := '';
  Thread := TStackThread.Create(ASize);
  try
    Thread.Start;
    Thread.WaitFor;
  finally
    Thread.Free;
  end;
  if Failures <> '' then Failures := LineEnding + Format('on a stack of %d KiB:', [ASize div KIB]) + Failures;
  Failures := Before + Failures;
end;

begin
  Failures := '';
  RunOnStack(LARGE_STACK);
  RunOnStack(MIDDLE_STACK);
  RunOnStack(SMALL_STACK);
  if Failures <> '' then
  begin
    WriteLn('Native stack reserve: FAILED: ', Failures);
    Halt(1);
  end;
  WriteLn('Native stack reserve: passed');
end.
