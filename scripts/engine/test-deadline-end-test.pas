program TestDeadlineEndTest;

{ What the end of a deadline of a test's own leaves behind (the test runner's --test-timeout and --describe-timeout,
  deadline.callWithin in Goccia.HostAPI).

  A late fire. A test's deadline that fires after the test's body has ended does not end what runs next. After its
  look at the clock the system can suspend the timer thread, and it then goes on to its stores whenever it runs
  again, at the latest when the engine's thread stops it or moves its deadline. Every timer thread of this process
  is that late (Goccia.VM's LimitTimerHoldsFire), so it gets to its stores inside the code that ends the test's
  deadline every time, however fast or busy the machine is. Each file has two tests under a deadline for each test.
  The first waits inside its body until the timer thread is due and holding its fire, then ends: it returns, or it
  throws. Neither is a timeout, because the deadline had not fired when the body ended, and the second test must run
  and pass. Checked for a body that returns and one that throws, each with no deadline on the file, where the test's
  timer is stopped, and with one, where the timer is moved to what is left of the file's deadline. With no file
  deadline the thread fires as it is stopped: an engine that clears a timeout's abort before it stops the timer, or
  clears nothing after a body that threw, ends the file as a run timeout with no results. With a file deadline the
  thread must not fire at all, because its deadline has moved: an engine whose timer thread does not look at the
  deadline again fires into the next test.

  A fire that is under way. The other place the system can suspend the timer thread is after it has found its
  deadline unchanged and before its stores. There it holds the timer's lock, and a move of the deadline waits for
  the lock, so the stores are made before the move and the clear that goes with the move takes them. Every timer
  thread keeps the lock, before its stores, until a move waits for it (LimitTimerKeepsLockMs), and the first test
  ends meanwhile, in a file with a deadline: the move that ends the test's deadline must be counted as one that
  waited (LimitTimerMoveWaits). It is the only move between the two reads of the count, the first in the body, once
  the thread keeps the lock, and the second in the test's onTestFinished callback, which runs after the test's
  deadline has ended and before the next test. Any other move can find the lock held too, for the moment the timer
  thread reads its deadline. An engine whose move does not wait for the lock, or whose timer thread does not take
  it, clears first and gets the fire later. In every case that callback waits until the timer thread is past its
  stores, so a fire that is still to come lands there or in the next test.

  A fire of the file's deadline. When a test's deadline ends, the file's deadline is back in force, and its fire must
  not be lost to the clear that ends the test's. The system can suspend the engine's thread right after it has moved
  the timer back to the file's deadline, and the timer thread then fires that deadline before the engine's thread
  runs again. The first test's body makes the engine's thread wait exactly there, after the move, until the timer
  thread has fired the deadline it moved to (LimitTimerMoveAwaitsFireMs). The file must then end as a run timeout
  and the next test must not run: an engine that clears after the move, as a step of its own, clears the file's
  fire, which is never made again, and runs the next test. The wait must have ended with that fire, once, and not by
  running out of time (LimitTimerMoveSawFire, LimitTimerMoveGaveUp): a file that timed out some other way does not
  pass. Checked for a body that returns and for one its own deadline ends.

  A memory refusal that is waiting. A collection that leaves the heap over the memory limit makes the next back edge
  or call throw a RangeError, and it asks for that through the interrupt a timer's fire sets. A describe callback
  under a deadline of its own allocates past the limit in code that takes no back edge and makes no call, then throws
  a number, so the refusal is still waiting when the callback's deadline ends. It must still be waiting afterwards:
  the runner's next call gets it, and the run reports the memory limit's error (the callback is called as RunTests
  collects the suites, ADR 0392). An engine that clears the interrupt with the deadline loses the refusal and makes
  no later one: the run reports the number.

  A timer that cannot start. Making a timer's event, lock or thread can fail, and Windows reports an event it could
  not make by giving nil, with no error raised. A run under a deadline whose timer's event comes back nil, and one
  whose timer's lock or thread cannot be made (LimitTimerFailsStart 1 to 3), must fail and must come back: an engine that
  takes nil for an event runs with a timer that never sleeps, and one that holds the timer before it is complete
  joins a thread that never started as it gives the run's limits up. A run on a new engine
  afterwards must still be ended by its deadline.

  Prints "Test deadline end: passed". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  SysUtils,
  Goccia.Core,
  Goccia.Embed,
  Goccia.HostAPI,
  Goccia.VM;

const
  { long enough that the second test, which does nothing, ends inside it on a busy machine }
  TEST_TIMEOUT_MS = 500;
  { how long a body waits for the timer thread to hold its fire: its deadline, and a wide margin for a busy machine }
  HOLD_WAIT_MS = 20000;
  { the longest a timer thread keeps the lock when no move comes to wait for it: half of that, so that with an engine
    whose move never waits the stores are made while the first test's callback still waits for them }
  KEEP_LOCK_MAX_MS = HOLD_WAIT_MS div 2;
  { a file deadline that comes while the engine's thread waits after the move that ends the first test's deadline,
    and the test's own deadline, which is sooner: both long enough for the file to load and the first body to start
    on a busy machine }
  RESTORED_FILE_MS = 1500;
  RESTORED_TEST_MS = 750;
  { the deadline of the run after the one whose timer could not start: it ends a loop of a billion steps }
  AFTER_FAILED_START_MS = 200;
  THROWN = 'thrown by the test';
  { the describe callback's deadline, which it does not reach }
  DESCRIBE_TIMEOUT_MS = 60000;
  MEMORY_LIMIT = 8 * 1024 * 1024;
  { what the describe callback keeps until it throws: objects of empty objects, stored into an array made with room
    for them all. The property slots of an object below Goccia.Core's WIDE_SHAPE_KEYS grow unreserved, so the refusal
    waits; those of a wider one (#3748) and an array's growth, a long literal's included (#3655), are reserved first
    and would throw it at once, where this case wants it waiting. The heap passes the limit before the 1,200th object,
    and the rest is margin }
  REFUSAL_ARRAYS = 2000;
  REFUSAL_OBJECTS = 60;

type
  TBodyEnd = (beReturns, beTimesOut);

var
  { the bodies that returned from untilTimerHolds with the timer thread holding its fire, and those that gave up }
  HeldCount, GaveUpCount: Integer;
  { LimitTimerMoveWaits as the first test's body ended and once the timer thread was past its stores }
  MoveWaitsAtHold, MoveWaitsAtLetGo: LongInt;
  { the bodies that asked for the wait after the next move, and the second tests that ran }
  AwaitCount, SecondRanCount: Integer;
  Failures: string;

{ untilTimerHolds(): returns once the timer thread of the test's deadline is due and holding its fire }
function UntilTimerHolds(AArgs: PValue; AArgc: Integer; var AValue: TValue): Boolean;
var
  Started: QWord;
begin
  Started := GetTickCount64;
  while (LimitTimerHolding = 0) and (GetTickCount64 - Started < HOLD_WAIT_MS) do
    Sleep(1);
  if LimitTimerHolding = 0 then
    Inc(GaveUpCount)
  else
    Inc(HeldCount);
  MoveWaitsAtHold := LimitTimerMoveWaits;
  MoveWaitsAtLetGo := MoveWaitsAtHold;
  AValue := VUndefined;
  Result := True;
end;

{ untilTimerLetsGo(): returns once no timer thread is at its fire: the one of the first test's deadline is past its
  stores, made or not, or was stopped }
function UntilTimerLetsGo(AArgs: PValue; AArgc: Integer; var AValue: TValue): Boolean;
var
  Started: QWord;
begin
  Started := GetTickCount64;
  while (LimitTimerHolding <> 0) and (GetTickCount64 - Started < HOLD_WAIT_MS) do
    Sleep(1);
  if LimitTimerHolding <> 0 then
    Inc(GaveUpCount);
  MoveWaitsAtLetGo := LimitTimerMoveWaits;
  AValue := VUndefined;
  Result := True;
end;

{ awaitFireAfterMove(): the engine's thread waits after its next move of the timer's deadline until the timer thread
  has fired the deadline it moved to }
function AwaitFireAfterMove(AArgs: PValue; AArgc: Integer; var AValue: TValue): Boolean;
begin
  LimitTimerMoveAwaitsFireMs := HOLD_WAIT_MS;
  Inc(AwaitCount);
  AValue := VUndefined;
  Result := True;
end;

{ secondTestRan(): the test after the first one ran }
function SecondTestRan(AArgs: PValue; AArgc: Integer; var AValue: TValue): Boolean;
begin
  Inc(SecondRanCount);
  AValue := VUndefined;
  Result := True;
end;

{ One file on its own engine: a test whose body ends after its deadline came and before its timer fired, by
  returning or (AThrows) by throwing, and whose onTestFinished callback waits for the timer thread to be past its
  stores, then a test that must pass. The timer thread holds its fire until it is stopped or moved, or (AKeepsLock)
  keeps the lock before its stores until a move waits for it. What went wrong, or '' }
function LateFire(AThrows: Boolean; AFileTimeoutMs: Int64; AKeepsLock: Boolean): string;
var
  Engine: TGocciaEngine;
  RunResult: TGocciaRunResult;
  ErrorText, Json, Err, LateTest: UnicodeString;
  Aborted: TGocciaAbort;
  Got: string;
begin
  Result := '';
  HeldCount := 0;
  GaveUpCount := 0;
  MoveWaitsAtHold := 0;
  MoveWaitsAtLetGo := 0;
  Engine := nil;
  TestTimeoutMs := TEST_TIMEOUT_MS;
  { before the engine starts: what every timer thread of this process does at its fire }
  LimitTimerHoldsFire := not AKeepsLock;
  if AKeepsLock then
    LimitTimerKeepsLockMs := KEEP_LOCK_MAX_MS
  else
    LimitTimerKeepsLockMs := 0;
  try
    Engine := TGocciaEngine.Create;
    Engine.TestMode := True;
    Engine.TimeoutMs := AFileTimeoutMs;
    if not Engine.PrepareHost(ErrorText) then Exit('host setup: ' + string(ErrorText));
    if not InstallTestingAPI(ErrorText) then Exit('testing API: ' + string(ErrorText));
    DefineNative(GlobalObj, 'untilTimerHolds', @UntilTimerHolds, 0);
    DefineNative(GlobalObj, 'untilTimerLetsGo', @UntilTimerLetsGo, 0);
    { after its deadline came the body compiles nothing and calls nothing: the engine's own thread fires a passed
      deadline where it compiles, and that would be a timeout }
    if AThrows then
      LateTest := 'test("throws after its deadline came", () => { onTestFinished(untilTimerLetsGo); ' +
        'untilTimerHolds(); throw thrown; });'
    else
      LateTest := 'test("returns after its deadline came", () => { onTestFinished(untilTimerLetsGo); ' +
        'untilTimerHolds(); });';
    RunResult := Engine.Run('late-fire.test.js',
      'const thrown = new Error("' + THROWN + '");' + LateTest +
      'test("the next test", () => { let n = 0; for (const i of [1, 2, 3, 4]) n += i; ' +
      'expect(n).toBe(10); });');
    if not RunResult.Ok then Exit('the test file did not load: ' + string(RunResult.ErrorMessage));
    Json := '';
    Err := '';
    Aborted := gaNone;
    Engine.RunTests(Json, Err, Aborted);
    Got := Format('aborted=%d, %d bodies saw the timer hold and %d gave up, %d moves waited for the lock, ' +
      'results %s %s', [Ord(Aborted), HeldCount, GaveUpCount, MoveWaitsAtLetGo - MoveWaitsAtHold, string(Json),
      string(Err)]);
    if Aborted <> gaNone then
      Result := 'a fire after the test''s body ended should not end the run: ' + Got
    else if (HeldCount <> 1) or (GaveUpCount <> 0) then
      Result := 'the timer thread should hold its fire in the first test (a build without threads has no timer ' +
        'thread): ' + Got
    else if AKeepsLock and (MoveWaitsAtLetGo - MoveWaitsAtHold <> 1) then
      Result := 'the move that ends the first test''s deadline should wait for the lock: ' + Got
    else if Pos('TIMEOUT after', Json) > 0 then
      Result := 'no test should fail as a timeout: ' + Got
    else if AThrows and ((Pos('"passed":1', Json) = 0) or (Pos('"failed":1', Json) = 0) or
      (Pos(THROWN, Json) = 0)) then
      Result := 'the first test should fail with the error it threw and the second pass: ' + Got
    else if not AThrows and ((Pos('"passed":2', Json) = 0) or (Pos('"failed":0', Json) = 0)) then
      Result := 'both tests should pass: ' + Got;
  finally
    TestTimeoutMs := 0;
    Engine.Free;
    LimitTimerHoldsFire := False;
    LimitTimerKeepsLockMs := 0;
  end;
end;

{ One file on its own engine, under a deadline for the file and a sooner one for each test: a test whose body makes
  the engine's thread wait, after the move that ends the test's deadline, until the timer thread has fired the
  file's deadline; then a test that must not run. The first body returns, or (beTimesOut) loops until its own
  deadline ends it. What went wrong, or '' }
function RestoredFire(AEnd: TBodyEnd): string;
var
  Engine: TGocciaEngine;
  RunResult: TGocciaRunResult;
  ErrorText, Json, Err, FirstTest: UnicodeString;
  Aborted: TGocciaAbort;
  Got: string;
  SawFire, GaveUp: LongInt;
begin
  Result := '';
  AwaitCount := 0;
  SecondRanCount := 0;
  SawFire := LimitTimerMoveSawFire;
  GaveUp := LimitTimerMoveGaveUp;
  Engine := nil;
  TestTimeoutMs := RESTORED_TEST_MS;
  try
    Engine := TGocciaEngine.Create;
    Engine.TestMode := True;
    Engine.TimeoutMs := RESTORED_FILE_MS;
    if not Engine.PrepareHost(ErrorText) then Exit('host setup: ' + string(ErrorText));
    if not InstallTestingAPI(ErrorText) then Exit('testing API: ' + string(ErrorText));
    DefineNative(GlobalObj, 'awaitFireAfterMove', @AwaitFireAfterMove, 0);
    DefineNative(GlobalObj, 'secondTestRan', @SecondTestRan, 0);
    if AEnd = beTimesOut then
      { a billion steps, which the test's deadline ends long before }
      FirstTest := 'test("is ended by its own deadline", () => { awaitFireAfterMove(); ' +
        'const a = new Array(1000).fill(0); let n = 0; for (const i of a) for (const j of a) for (const k of a) ' +
        'n += 1; });'
    else
      FirstTest := 'test("returns before its deadline", () => { awaitFireAfterMove(); });';
    RunResult := Engine.Run('restored-fire.test.js',
      FirstTest + 'test("the next test", () => { secondTestRan(); });');
    if not RunResult.Ok then Exit('the test file did not load: ' + string(RunResult.ErrorMessage));
    Json := '';
    Err := '';
    Aborted := gaNone;
    Engine.RunTests(Json, Err, Aborted);
    Got := Format('aborted=%d, %d bodies asked for the wait, %d moves waited until the fire and %d gave up, the ' +
      'next test ran %d times, results %s %s', [Ord(Aborted), AwaitCount, LimitTimerMoveSawFire - SawFire,
      LimitTimerMoveGaveUp - GaveUp, SecondRanCount, string(Json), string(Err)]);
    if AwaitCount <> 1 then
      Result := 'the first test''s body should run once, before the file''s deadline: ' + Got
    else if (Aborted <> gaTimeout) or (SecondRanCount <> 0) then
      Result := 'the file''s deadline, fired right after the test''s deadline ended, should end the run as a ' +
        'timeout before the next test: ' + Got
    else if (LimitTimerMoveSawFire - SawFire <> 1) or (LimitTimerMoveGaveUp - GaveUp <> 0) then
      Result := 'the engine''s thread should wait once, after the move that ends the test''s deadline, and see ' +
        'the file''s deadline fire there (a build without threads has no timer thread): ' + Got;
  finally
    TestTimeoutMs := 0;
    Engine.Free;
    LimitTimerMoveAwaitsFireMs := 0;
  end;
end;

{ One file on its own engine, under a memory limit and a deadline for each describe callback: a callback that keeps
  more than the limit in arrays it fills one statement after another, then throws a number. No back edge and no call
  lies between the collection that leaves the refusal waiting and the end of the callback's deadline. What went
  wrong, or '' }
function WaitingRefusal: string;
var
  Engine: TGocciaEngine;
  RunResult: TGocciaRunResult;
  ErrorText, Objects, Source, Json, Err: UnicodeString;
  Aborted: TGocciaAbort;
  I: Integer;
begin
  Result := '';
  Engine := nil;
  DescribeTimeoutMs := DESCRIBE_TIMEOUT_MS;
  try
    Engine := TGocciaEngine.Create;
    Engine.TestMode := True;
    Engine.MaxMemory := MEMORY_LIMIT;
    if not Engine.PrepareHost(ErrorText) then Exit('host setup: ' + string(ErrorText));
    if not InstallTestingAPI(ErrorText) then Exit('testing API: ' + string(ErrorText));
    Objects := '{p1:{}';
    for I := 2 to REFUSAL_OBJECTS do Objects := Objects + ',p' + UnicodeString(IntToStr(I)) + ':{}';
    Objects := Objects + '}';
    Source := 'describe("keeps more than the memory limit, then throws", () => { const keep = [0';
    for I := 2 to REFUSAL_ARRAYS do Source := Source + ',0';
    Source := Source + '];';
    for I := 0 to REFUSAL_ARRAYS - 1 do
      Source := Source + 'keep[' + UnicodeString(IntToStr(I)) + '] = ' + Objects + ';';
    Source := Source + 'throw 1; });';
    RunResult := Engine.Run('waiting-refusal.test.js', Source);
    if not RunResult.Ok then
      Exit('the file should load, its describe callback called by RunTests: ' + string(RunResult.ErrorMessage));
    Json := '';
    Err := '';
    Aborted := gaNone;
    Engine.RunTests(Json, Err, Aborted);
    if Pos('memory limit', string(Json + Err)) = 0 then
      Result := 'the run should report the memory limit''s error: ' + string(Json) + ' ' + string(Err);
  finally
    DescribeTimeoutMs := 0;
    Engine.Free;
  end;
end;

{ Two engines, one after the other, each with a script under a deadline. The first one's timer cannot be started
  (LimitTimerFailsStart set to AHow: 1 its event comes back nil, 2 its lock cannot be made, 3 its thread cannot be
  made): its run must fail and come back. The second starts as usual, and its deadline must end a loop of a billion
  steps. What went wrong, or '' }
function FailedStart(AHow: LongInt): string;
var
  Engine: TGocciaEngine;
  RunResult: TGocciaRunResult;
  ErrorText: UnicodeString;
  Failure: string;
begin
  Result := '';
  Engine := nil;
  try
    Engine := TGocciaEngine.Create;
    Engine.TimeoutMs := 60000;
    if not Engine.PrepareHost(ErrorText) then Exit('host setup: ' + string(ErrorText));
    LimitTimerFailsStart := AHow;
    try
      RunResult := Engine.Run('failed-start.js', '1 + 1;');
      if RunResult.Ok then Exit('a run whose deadline could not start should fail: it ran with no deadline');
      Failure := string(RunResult.ErrorMessage);
    except
      { the failure the run raised: what a host that cannot start a thread for the timer gets too }
      on E: Exception do Failure := string(E.Message);
    end;
    if Pos('could not be started', Failure) = 0 then
      Exit('a run whose deadline could not start should say so: ' + Failure);
  finally
    LimitTimerFailsStart := 0;
    Engine.Free;
  end;
  Engine := nil;
  try
    Engine := TGocciaEngine.Create;
    Engine.TimeoutMs := AFTER_FAILED_START_MS;
    if not Engine.PrepareHost(ErrorText) then Exit('host setup after the failed start: ' + string(ErrorText));
    RunResult := Engine.Run('after-failed-start.js', 'const a = new Array(1000).fill(0); let n = 0; ' +
      'for (const i of a) for (const j of a) for (const k of a) n += 1;');
    if RunResult.Ok or (RunResult.Aborted <> gaTimeout) then
      Result := Format('the run after it should be ended by its deadline: ok=%s, aborted=%d, %s',
        [BoolToStr(RunResult.Ok, True), Ord(RunResult.Aborted), string(RunResult.ErrorMessage)]);
  finally
    Engine.Free;
  end;
end;

procedure Check(const AWhat, AWrong: string);
begin
  if AWrong <> '' then
    Failures := Failures + LineEnding + '  ' + AWhat + ': ' + AWrong;
end;

begin
  try
    Failures := '';
    Check('a body that returns, no file deadline', LateFire(False, 0, False));
    Check('a body that throws, no file deadline', LateFire(True, 0, False));
    Check('a body that returns, a file deadline of a minute', LateFire(False, 60000, False));
    Check('a body that throws, a file deadline of a minute', LateFire(True, 60000, False));
    Check('a body that returns as its timer fires, a file deadline of a minute', LateFire(False, 60000, True));
    Check('a body that throws as its timer fires, a file deadline of a minute', LateFire(True, 60000, True));
    Check('the file''s deadline fires right after a test that returned', RestoredFire(beReturns));
    Check('the file''s deadline fires right after a test its own deadline ended', RestoredFire(beTimesOut));
    Check('a memory refusal waiting when a describe callback''s deadline ends', WaitingRefusal);
    Check('a deadline whose timer''s event cannot be made', FailedStart(1));
    Check('a deadline whose timer''s lock cannot be made', FailedStart(2));
    Check('a deadline whose timer''s thread cannot be made', FailedStart(3));
    if Failures <> '' then
      raise Exception.Create(Failures);

    WriteLn('Test deadline end: passed');
  except
    on E: Exception do
    begin
      WriteLn('Test deadline end: FAILED: ', E.Message);
      Halt(1);
    end;
  end;
end.
