program CompileDeadlineClockTest;

{ A compile past its run's deadline stops at its own look, by the clock, without waiting for the timer thread (ADR
  0281). The timer thread is held back ten minutes (Goccia.VM's LimitTimerHoldBackMs), as a system that delays its
  timed wait does, so a stop can come only from the engine's own thread: a build without the clock read runs every
  source here to its end, and fails, however fast or busy the machine is. Checked with the timer held back: the
  entry's own compile (one long string token, and statements compiled many times), a compile that running code starts
  (the Function constructor), and that what an engine runs next is untouched by a deadline its own thread fired: a
  short run under a new deadline ends normally, and the long compile stops again at a deadline of its own. A test's
  own deadline (the test runner's --test-timeout) is held the same way: a compile the test starts stops by the clock,
  that test fails as a timeout, and the next test passes, with a deadline on the file and without one. Prints
  "Compile deadline by the clock: passed". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  SysUtils,
  Goccia.Core,
  Goccia.Embed,
  Goccia.HostAPI,
  Goccia.VM;

const
  HOLD_BACK_MS = 600000;
  { each source's last statement, so a run that reaches its end has this result }
  RAN = 'RAN';
  ENDS_RAN = '"' + RAN + '";';
  { a compile that running code starts: the source around it compiles at once, and the time goes inside the call }
  LONG_FUNCTION = 'new Function("let x = 0;" + "x += 1;".repeat(600000));';

procedure Check(ACondition: Boolean; const AMessage: string);
begin
  if ACondition then Exit;
  raise Exception.Create(AMessage);
end;

function Repeated(const AText: UnicodeString; ACount: Integer): UnicodeString;
var
  I, L: Integer;
begin
  L := Length(AText);
  SetLength(Result, L * ACount);
  for I := 0 to ACount - 1 do
    Move(AText[1], Result[1 + I * L], L * SizeOf(WideChar));
end;

{ A block run once per way out of each enclosing try, nested ADepth deep: its statements compile 2^ADepth times
  against one parse. }
function FinallyNest(ADepth: Integer; const ABody: UnicodeString): UnicodeString;
var
  I: Integer;
begin
  Result := ABody;
  for I := 1 to ADepth do
    Result := 'try {' + #10 + '} finally {' + #10 + Result + #10 + '}' + #10;
  Result := 'if (globalThis.neverSet) {' + #10 + Result + '}' + #10;
end;

function RunOn(AEngine: TGocciaEngine; const ASource: UnicodeString; ATimeoutMs: Int64;
  out AElapsedMs: Int64): TGocciaRunResult;
var
  Started: QWord;
begin
  AEngine.TimeoutMs := ATimeoutMs;
  Started := GetTickCount64;
  Result := AEngine.Run('compile-deadline.js', ASource);
  AElapsedMs := Int64(GetTickCount64 - Started);
end;

function Outcome(const AResult: TGocciaRunResult): string;
begin
  if AResult.Aborted = gaTimeout then
    Result := 'a timeout'
  else if AResult.Ok then
    Result := 'a run to its end'
  else
    Result := 'the error ' + string(AResult.ErrorMessage);
end;

{ the profile that lets a run's code compile more code: the Function constructor is off in the recommended one }
function FunctionConstructorProfile: TLangProfile;
begin
  Result := RecommendedProfile;
  Result.FunctionCtor := True;
end;

{ ASource, which declares nothing, on one engine: without a deadline it runs to its end; under a deadline a quarter
  into that time it must end as a timeout, before half of the time that was left. A burst of load during one run can
  push it past that bound, so it gets three attempts; a run that is not stopped by the clock fails all of them.
  The engine's next run, a short one under a deadline of a minute, must end normally, and the long source must then
  stop again at a deadline of its own. }
procedure CheckStops(const AWhat: string; const ASource: UnicodeString; AFunctionConstructor: Boolean = False);
var
  Engine: TGocciaEngine;
  RunResult: TGocciaRunResult;
  Attempt: Integer;
  WholeMs, LimitMs, BoundMs, ElapsedMs: Int64;
  Stopped: Boolean;
  Report: string;
begin
  Engine := TGocciaEngine.Create;
  try
    Engine.ResultForm := grfString;
    if AFunctionConstructor then
      Engine.Profile := FunctionConstructorProfile;
    Report := '';
    Stopped := False;
    LimitMs := 0;
    for Attempt := 1 to 3 do
    begin
      RunResult := RunOn(Engine, ASource, 0, WholeMs);
      Check(RunResult.Ok and (RunResult.ResultText = RAN),
        AWhat + ': without a deadline the source should run to its end, got ' + Outcome(RunResult));
      LimitMs := WholeMs div 4;
      if LimitMs < 20 then
        LimitMs := 20;
      BoundMs := LimitMs + (WholeMs - LimitMs) div 2;
      RunResult := RunOn(Engine, ASource, LimitMs, ElapsedMs);
      if (RunResult.Aborted = gaTimeout) and (ElapsedMs < BoundMs) then
      begin
        Stopped := True;
        Break;
      end;
      Report := Report + Format(' attempt %d: a deadline of %d ms should end the run within %d ms (it takes %d ms), ' +
        'got %s after %d ms;', [Attempt, LimitMs, BoundMs, WholeMs, Outcome(RunResult), ElapsedMs]);
    end;
    Check(Stopped, AWhat + ': with the timer thread held back, the compile should stop by the clock:' + Report);

    RunResult := RunOn(Engine, ENDS_RAN, 60000, ElapsedMs);
    Check(RunResult.Ok and (RunResult.ResultText = RAN) and (ElapsedMs < 10000),
      AWhat + ': the run after a stop, under a new deadline of a minute, should end normally, got ' +
      Outcome(RunResult) + ' after ' + IntToStr(ElapsedMs) + ' ms');

    RunResult := RunOn(Engine, ASource, LimitMs, ElapsedMs);
    Check(RunResult.Aborted = gaTimeout,
      AWhat + ': the compile should stop again at a deadline of its own, got ' + Outcome(RunResult) + ' after ' +
      IntToStr(ElapsedMs) + ' ms');
  finally
    Engine.Free;
  end;
end;

{ Two tests under a deadline for each test, a quarter into the time the first one's compile takes: the first must
  fail at its deadline and the second pass, and the file's own deadline (AFileTimeoutMs, 0 for none) must not end
  the run. A compile that is not stopped by the clock runs to its end, and both tests pass. A burst of load while
  the compile's time is measured can leave the deadline too long for the next compile to pass it, so this gets
  three attempts as well; a compile that is not stopped by the clock fails all of them. }
procedure CheckTestDeadline(const AWhat: string; AFileTimeoutMs: Int64);
var
  Engine: TGocciaEngine;
  RunResult: TGocciaRunResult;
  Attempt: Integer;
  WholeMs: Int64;
  ErrorText, Json, Err: UnicodeString;
  Aborted: TGocciaAbort;
  Held: Boolean;
  Report: string;
begin
  Report := '';
  Held := False;
  for Attempt := 1 to 3 do
  begin
    Engine := TGocciaEngine.Create;
    try
      Engine.ResultForm := grfString;
      Engine.Profile := FunctionConstructorProfile;
      RunResult := RunOn(Engine, LONG_FUNCTION + #10 + ENDS_RAN, 0, WholeMs);
      Check(RunResult.Ok and (RunResult.ResultText = RAN),
        AWhat + ': without a deadline the source should run to its end, got ' + Outcome(RunResult));
    finally
      Engine.Free;
    end;

    Engine := nil;
    TestTimeoutMs := WholeMs div 4;
    if TestTimeoutMs < 20 then
      TestTimeoutMs := 20;
    try
      Engine := TGocciaEngine.Create;
      Engine.TestMode := True;
      Engine.Profile := FunctionConstructorProfile;
      Engine.TimeoutMs := AFileTimeoutMs;
      Check(Engine.PrepareHost(ErrorText), string(ErrorText));
      Check(InstallTestingAPI(ErrorText), string(ErrorText));
      RunResult := Engine.Run('compile-deadline.test.js',
        'test("compiles past its deadline", () => { ' + LONG_FUNCTION + ' });' +
        'test("the next test", () => { expect(1 + 1).toBe(2); });');
      Check(RunResult.Ok, AWhat + ': the test file did not load: ' + string(RunResult.ErrorMessage));
      Json := '';
      Err := '';
      Aborted := gaNone;
      Engine.RunTests(Json, Err, Aborted);
      { the failed test's name carries the reason: a test that failed another way would say so here }
      Held := (Aborted = gaNone) and (Pos('"passed":1', Json) > 0) and (Pos('"failed":1', Json) > 0) and
        (Pos('TIMEOUT after ' + IntToStr(TestTimeoutMs) + 'ms', Json) > 0);
      if not Held then
        Report := Report + Format(' attempt %d: a test deadline of %d ms should fail the first test as a timeout ' +
          '(its compile takes %d ms) and pass the second, got %s%s;',
          [Attempt, TestTimeoutMs, WholeMs, string(Json), string(Err)]);
    finally
      TestTimeoutMs := 0;
      Engine.Free;
    end;
    if Held then
      Break;
  end;
  Check(Held, AWhat + ': with the timer thread held back, the test''s compile should stop by the clock:' + Report);
end;

begin
  try
    { before any engine starts: every timer thread of this process fires ten minutes late }
    LimitTimerHoldBackMs := HOLD_BACK_MS;

    { the lexer's look inside one token }
    CheckStops('one string token', '("' + Repeated('a', 16000000) + '");' + #10 + ENDS_RAN);
    { the compiler's look at each statement }
    CheckStops('statements compiled many times',
      FinallyNest(12, Repeated('{', 900) + Repeated('}', 900) + #10) + ENDS_RAN);
    { a compile started by running code: the entry's own compile is short, and the stop comes inside the call }
    CheckStops('the Function constructor', LONG_FUNCTION + #10 + ENDS_RAN, True);
    { a test's own deadline, set and dropped around the test's body }
    CheckTestDeadline('a test deadline', 0);
    CheckTestDeadline('a test deadline under a file deadline', 60000);

    WriteLn('Compile deadline by the clock: passed');
  except
    on E: Exception do
    begin
      WriteLn('Compile deadline by the clock: FAILED: ', E.Message);
      Halt(1);
    end;
  end;
end.
