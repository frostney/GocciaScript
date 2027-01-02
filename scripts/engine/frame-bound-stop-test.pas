program FrameBoundStopTest;

{ A stop that another thread publishes while the engine's thread raises its frame bound.

  Another thread stops a run by setting the engine thread's interrupt and then dropping its frame bound to 0: a
  host's abort request (its abort handle) and the fire of the deadline's timer. Every call that pushes a frame
  checks the frame bound, so the next call ends the run. The engine's thread raises the frame bound again in four
  places, each after a look at the interrupt: where a run sets its bound (SetMaxFrames), before and after the call
  of a test function whose frames count from its own frame (CallRebased, the test runner's deadline.callTest), and
  where a memory refusal is delivered. The system can suspend the thread between the look and the write. A stop
  published meanwhile has its frame bound overwritten, and unless it is put in force again the interrupt is set
  over a positive frame bound: no call notices the stop, and the run goes on to its next loop.

  Timing cannot place another thread's stores inside those few instructions, so the engine calls a hook there
  (Goccia.VM's FrameBoundWindowHook, for tests only) and this program publishes the stop from it. A request is made
  by a second thread, which the engine's thread waits for. A timer's fire is made by the run's own timer thread:
  the hook moves the deadline to a millisecond from now and waits until that thread has made its stores and let go
  of the timer's lock (LimitTimerKeepsLockMs, which makes the thread say when it is past them).

  Each case is one run on an engine of its own with a frame bound of 100 nested calls, without which a test
  function's frames are not counted from its own frame. After the write the script calls a function whose body
  counts the call. That function must not be entered, and the run must end as the stop says: cancelled by the host,
  or timed out. An engine that leaves the frame bound positive enters the function.

  - Before the call of a test function: a module imports goccia:test, registers one test and runs it; the test
    function is the call after the write.
  - After the call of a test function: a native of this program calls a first function as the test runner calls a
    test function, and then a second one. Through the test runner the native returns to the testing library's
    code next, which notices a request as a native returns, whatever the frame bound says, so this case makes the
    next call itself.
  - Where the run sets its bound: the entry's own frame is the call after the write. A request there was put in
    force again before this program existed; its case guards that.
  - Where a memory refusal is delivered: under a memory limit the script keeps more than the limit in objects it
    fills one statement after another, so a refusal waits, and then asks for an ArrayBuffer, whose reservation is
    refused with that refusal as an error the script catches. Its catch block makes the call after the write. A
    request there ends the run before the catch block, because a native's error is not handed to a catch once the
    host has asked; its case guards that.

  The request cases run without a deadline, so no timer exists and only the abort handle can put the request back
  in force; the timer cases capture no abort handle.

  Prints "Frame bound stop: passed". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes,
  SysUtils,
  Goccia.Core,
  Goccia.Embed,
  Goccia.VM;

const
  { nested calls below the entry's frame: any bound makes a test function's frames count from its own frame }
  MAX_FRAMES = 100;
  { the deadline of a run whose timer is to fire inside the window: the run never gets there by itself }
  RUN_TIMEOUT_MS = 60000;
  { how long the engine's thread waits inside the window for the stop: a wide margin for a busy machine }
  STOP_WAIT_MS = 20000;
  MEMORY_LIMIT = 8 * 1024 * 1024;
  { what the script keeps before it asks for the ArrayBuffer: objects of empty objects, stored into an array made with
    room for them all. The property slots of an object below Goccia.Core's WIDE_SHAPE_KEYS grow unreserved, so the
    refusal waits; those of a wider one (#3748) and an array's growth, a long literal's included (#3655), are reserved
    first and would throw it at once. The heap passes the limit before the 1,200th object, and the rest is margin }
  REFUSAL_ARRAYS = 2000;
  REFUSAL_OBJECTS = 60;

type
  TStop = (stRequest, stTimerFire);

  { makes the host's abort request from a thread of its own }
  TRequester = class(TThread)
  private
    FHandle: IGocciaAbortHandle;
  protected
    procedure Execute; override;
  public
    constructor Create(const AHandle: IGocciaAbortHandle);
  end;

var
  { the write the stop is published before, the kind of stop, and whether it is still to be published }
  StopAt: TFrameBoundWrite;
  StopWith: TStop;
  StopArmed: Boolean;
  { the stops published from the window, and those that were not in place when the engine's thread went on }
  StopsMade, StopsLost: Integer;
  AbortHandle: IGocciaAbortHandle;
  { the calls of the function after the write, and of reached() }
  EnteredCount, ReachedCount: Integer;
  Failures: string;

constructor TRequester.Create(const AHandle: IGocciaAbortHandle);
begin
  inherited Create(True);
  FHandle := AHandle;
  Start;
end;

procedure TRequester.Execute;
begin
  FHandle.Request;
end;

{ Goccia.VM's FrameBoundWindowHook: the engine's thread is between its look at the interrupt and the write AWhere.
  The armed stop is published here, once, and is in place when this returns }
procedure StopInWindow(AWhere: TFrameBoundWrite);
var
  Requester: TRequester;
  Started: QWord;
begin
  if not StopArmed or (AWhere <> StopAt) then Exit;
  StopArmed := False;
  Inc(StopsMade);
  if StopWith = stRequest then
  begin
    Requester := TRequester.Create(AbortHandle);
    try
      while not Requester.Finished do Sleep(1);
      Requester.WaitFor;
    finally
      Requester.Free;
    end;
  end
  else
  begin
    { the run's timer thread fires: its interrupt is stored with the timer's lock held, and LimitTimerHolding is 0
      again once the thread has made both stores and let go of the lock }
    LimitsSetDeadline(1);
    Started := GetTickCount64;
    while ((CurrentInterruptWord^ = 0) or (LimitTimerHolding <> 0)) and (GetTickCount64 - Started < STOP_WAIT_MS) do
      Sleep(1);
  end;
  if (CurrentInterruptWord^ = 0) or (LimitTimerHolding <> 0) then Inc(StopsLost);
end;

{ entered(): the body of the function called after the write }
function Entered(AArgs: PValue; AArgc: Integer; var AValue: TValue): Boolean;
begin
  Inc(EnteredCount);
  AValue := VUndefined;
  Result := True;
end;

{ reached(): the script got to the place its case names }
function Reached(AArgs: PValue; AArgc: Integer; var AValue: TValue): Boolean;
begin
  Inc(ReachedCount);
  AValue := VUndefined;
  Result := True;
end;

{ callThenCall(first, next): first called as the test runner calls a test function, its frames counted from its
  own frame, and then next }
function CallThenCall(AArgs: PValue; AArgc: Integer; var AValue: TValue): Boolean;
begin
  AValue := VUndefined;
  if (AArgc < 2) or not IsCallable(AArgs[1]) or not IsCallable(AArgs[2]) then
    Exit(ThrowTypeError('callThenCall needs two functions'));
  if not CallRebased(AArgs[1], VUndefined, nil, 0, AValue) then Exit(False);
  Result := CallValue(AArgs[2], VUndefined, nil, 0, AValue);
end;

{ One run on its own engine, with the stop AWith published before the write AAt. AReached is how often the script
  must call reached(). What went wrong, or '' }
function StopInside(AAt: TFrameBoundWrite; AWith: TStop; const AFileName, ASource: UnicodeString;
  AMemoryLimit: Int64; AReached: Integer): string;
var
  Engine: TGocciaEngine;
  RunResult: TGocciaRunResult;
  ErrorText: UnicodeString;
  Expected: TGocciaAbort;
  Got: string;
begin
  Result := '';
  StopAt := AAt;
  StopWith := AWith;
  StopsMade := 0;
  StopsLost := 0;
  EnteredCount := 0;
  ReachedCount := 0;
  Engine := TGocciaEngine.Create;
  try
    Engine.MaxFrames := MAX_FRAMES;
    Engine.MaxMemory := AMemoryLimit;
    if AWith = stTimerFire then Engine.TimeoutMs := RUN_TIMEOUT_MS;
    if not Engine.PrepareHost(ErrorText) then Exit('host setup: ' + string(ErrorText));
    DefineNative(GlobalObj, 'entered', @Entered, 0);
    DefineNative(GlobalObj, 'reached', @Reached, 0);
    DefineNative(GlobalObj, 'callThenCall', @CallThenCall, 2);
    if AWith = stRequest then AbortHandle := Engine.CaptureAbortHandle;
    StopArmed := True;
    try
      RunResult := Engine.Run(AFileName, ASource);
    finally
      StopArmed := False;
      AbortHandle := nil;
    end;
    if AWith = stRequest then Expected := gaHostAbort else Expected := gaTimeout;
    Got := Format('ok=%s, aborted=%d, %d stops published and %d of them not in place, the function after the ' +
      'write entered %d times, reached() called %d times, %s', [BoolToStr(RunResult.Ok, True),
      Ord(RunResult.Aborted), StopsMade, StopsLost, EnteredCount, ReachedCount, string(RunResult.ErrorMessage)]);
    if StopsMade <> 1 then
      Result := 'the engine''s thread should come to that write once, with no interrupt set: ' + Got
    else if StopsLost <> 0 then
      Result := 'the stop should be in place before the write (a build without threads has no thread to ' +
        'publish it): ' + Got
    else if ReachedCount <> AReached then
      Result := Format('the script should call reached() %d times: ', [AReached]) + Got
    else if EnteredCount <> 0 then
      Result := 'the call after the write should notice the stop, and its function not be entered: ' + Got
    else if RunResult.Ok or (RunResult.Aborted <> Expected) then
      Result := Format('the run should end as the stop says (aborted=%d): ', [Ord(Expected)]) + Got;
  finally
    Engine.Free;
  end;
end;

{ the stop before the write that precedes a test function's call: goccia:test's runTests calls the test function
  through deadline.callTest }
function BeforeTestFunction(AWith: TStop): string;
begin
  Result := StopInside(fbwCallEntry, AWith, 'before-test-function.mjs',
    'import { test, runTests } from "goccia:test";' +
    'test("is not entered", () => { entered(); });' +
    'reached();' +
    'runTests({ showTestResults: false });', 0, 1);
end;

{ the stop before the write that follows a test function's call }
function AfterTestFunction(AWith: TStop): string;
begin
  Result := StopInside(fbwCallReturn, AWith, 'after-test-function.js',
    'const first = () => { reached(); };' +
    'const next = () => { entered(); };' +
    'callThenCall(first, next);', 0, 1);
end;

{ the stop before the write with which a run sets its frame bound: the entry's frame is the next call }
function AtRunStart(AWith: TStop): string;
begin
  Result := StopInside(fbwMaxFrames, AWith, 'run-start.js',
    'const next = () => { entered(); };' +
    'next();', 0, 0);
end;

{ the stop before the write that delivers a memory refusal as an error the script catches. The catch block is
  reached after a timer's fire, and not after a request }
function AtMemoryRefusal(AWith: TStop): string;
var
  Objects, Source: UnicodeString;
  I: Integer;
begin
  Objects := '{p1:{}';
  for I := 2 to REFUSAL_OBJECTS do Objects := Objects + ',p' + UnicodeString(IntToStr(I)) + ':{}';
  Objects := Objects + '}';
  Source := 'const next = () => { entered(); }; const keep = [0';
  for I := 2 to REFUSAL_ARRAYS do Source := Source + ',0';
  Source := Source + '];';
  for I := 0 to REFUSAL_ARRAYS - 1 do
    Source := Source + 'keep[' + UnicodeString(IntToStr(I)) + '] = ' + Objects + ';';
  Source := Source + 'try { new ArrayBuffer(1024); } catch (e) { reached(); next(); }';
  Result := StopInside(fbwMemoryRefusal, AWith, 'memory-refusal.js', Source, MEMORY_LIMIT, Ord(AWith = stTimerFire));
end;

procedure Check(const AWhat, AWrong: string);
begin
  if AWrong <> '' then
    Failures := Failures + LineEnding + '  ' + AWhat + ': ' + AWrong;
end;

begin
  try
    Failures := '';
    { before any engine starts: every timer thread of this process says when it is past its stores }
    LimitTimerKeepsLockMs := 1;
    FrameBoundWindowHook := @StopInWindow;
    Check('a request before a test function''s call', BeforeTestFunction(stRequest));
    Check('a timer''s fire before a test function''s call', BeforeTestFunction(stTimerFire));
    Check('a request after a test function''s call', AfterTestFunction(stRequest));
    Check('a timer''s fire after a test function''s call', AfterTestFunction(stTimerFire));
    Check('a request where the run sets its frame bound', AtRunStart(stRequest));
    Check('a timer''s fire where the run sets its frame bound', AtRunStart(stTimerFire));
    Check('a request where a memory refusal is delivered', AtMemoryRefusal(stRequest));
    Check('a timer''s fire where a memory refusal is delivered', AtMemoryRefusal(stTimerFire));
    if Failures <> '' then
      raise Exception.Create(Failures);

    WriteLn('Frame bound stop: passed');
  except
    on E: Exception do
    begin
      WriteLn('Frame bound stop: FAILED: ', E.Message);
      Halt(1);
    end;
  end;
end.
