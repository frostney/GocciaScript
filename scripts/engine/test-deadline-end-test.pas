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
  deadline unchanged and before its stores. There it has the timer's claim, and a move of the deadline waits for
  the claim, so the stores are made before the move returns and the clear after the move takes them. Every timer
  thread keeps the claim that long before its stores (LimitTimerKeepsClaimMs), and the first test ends meanwhile, in
  a file with a deadline. An engine whose move does not wait for the claim, or whose timer thread does not take it,
  clears first and gets the fire in the next test. In every case the next test waits until the timer thread is past
  its stores before it does anything, so a fire that is still to come lands in it.

  A memory refusal that is waiting. A collection that leaves the heap over the memory limit makes the next back edge
  or call throw a RangeError, and it asks for that through the interrupt a timer's fire sets. A describe callback
  under a deadline of its own allocates past the limit in code that takes no back edge and makes no call, then throws
  a number, so the refusal is still waiting when the callback's deadline ends. It must still be waiting afterwards:
  the runner's next call gets it, and the file fails to load with the memory limit's error. An engine that clears
  the interrupt with the deadline loses the refusal and makes no later one: the file loads.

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
  { how long a timer thread keeps the claim before its stores: time for the first test to end and, in an engine that
    does not wait for the claim, for the clear to come before the stores }
  KEEP_CLAIM_MS = 200;
  THROWN = 'thrown by the test';
  { the describe callback's deadline, which it does not reach }
  DESCRIBE_TIMEOUT_MS = 60000;
  MEMORY_LIMIT = 8 * 1024 * 1024;
  { what the describe callback keeps until it throws: arrays of empty objects. The heap passes the limit between the
    30th array and the 35th, and the rest is margin }
  REFUSAL_ARRAYS = 60;
  REFUSAL_OBJECTS = 2000;

var
  { the bodies that returned from untilTimerHolds with the timer thread holding its fire, and those that gave up }
  HeldCount, GaveUpCount: Integer;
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
  AValue := VUndefined;
  Result := True;
end;

{ One file on its own engine: a test whose body ends after its deadline came and before its timer fired, by
  returning or (AThrows) by throwing, then a test that waits for the timer thread to be past its stores. The timer
  thread holds its fire until it is stopped or moved, or (AKeepsClaim) keeps the claim before its stores. What went
  wrong, or '' }
function LateFire(AThrows: Boolean; AFileTimeoutMs: Int64; AKeepsClaim: Boolean): string;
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
  Engine := nil;
  TestTimeoutMs := TEST_TIMEOUT_MS;
  { before the engine starts: what every timer thread of this process does at its fire }
  LimitTimerHoldsFire := not AKeepsClaim;
  if AKeepsClaim then
    LimitTimerKeepsClaimMs := KEEP_CLAIM_MS
  else
    LimitTimerKeepsClaimMs := 0;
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
      LateTest := 'test("throws after its deadline came", () => { untilTimerHolds(); throw thrown; });'
    else
      LateTest := 'test("returns after its deadline came", () => { untilTimerHolds(); });';
    RunResult := Engine.Run('late-fire.test.js',
      'const thrown = new Error("' + THROWN + '");' + LateTest +
      'test("the next test", () => { untilTimerLetsGo(); let n = 0; for (const i of [1, 2, 3, 4]) n += i; ' +
      'expect(n).toBe(10); });');
    if not RunResult.Ok then Exit('the test file did not load: ' + string(RunResult.ErrorMessage));
    Json := '';
    Err := '';
    Aborted := gaNone;
    Engine.RunTests(Json, Err, Aborted);
    Got := Format('aborted=%d, %d bodies saw the timer hold and %d gave up, results %s %s',
      [Ord(Aborted), HeldCount, GaveUpCount, string(Json), string(Err)]);
    if Aborted <> gaNone then
      Result := 'a fire after the test''s body ended should not end the run: ' + Got
    else if (HeldCount <> 1) or (GaveUpCount <> 0) then
      Result := 'the timer thread should hold its fire in the first test (a build without threads has no timer ' +
        'thread): ' + Got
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
    LimitTimerKeepsClaimMs := 0;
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
  ErrorText, Objects, Source: UnicodeString;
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
    Objects := '[{}';
    for I := 2 to REFUSAL_OBJECTS do Objects := Objects + ',{}';
    Objects := Objects + ']';
    Source := 'describe("keeps more than the memory limit, then throws", () => { const keep = [];';
    for I := 0 to REFUSAL_ARRAYS - 1 do
      Source := Source + 'keep[' + UnicodeString(IntToStr(I)) + '] = ' + Objects + ';';
    Source := Source + 'throw 1; });';
    RunResult := Engine.Run('waiting-refusal.test.js', Source);
    if RunResult.Ok then
      Result := 'the file should fail to load with the memory limit''s error: it loaded'
    else if Pos('memory limit', string(RunResult.ErrorMessage)) = 0 then
      Result := 'the file should fail to load with the memory limit''s error: ' + string(RunResult.ErrorMessage);
  finally
    DescribeTimeoutMs := 0;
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
    Check('a memory refusal waiting when a describe callback''s deadline ends', WaitingRefusal);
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
