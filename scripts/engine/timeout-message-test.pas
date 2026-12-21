program TimeoutMessageTest;

{ The number in a timeout's message when part of a test file ran under a deadline of its own (the test runner's
  --test-timeout and --describe-timeout, deadline.callWithin in Goccia.HostAPI).

  A run that its file's deadline ends reports the file's limit: "Execution timed out after Nms" with N the engine's
  TimeoutMs, whatever deadlines its tests and describe callbacks ran under. Under a deadline of its own a test or a
  describe callback has the run's timer moved to that deadline, and when it ends the timer goes back to what is left
  of the file's. An engine that takes what is left for the limit reports that remainder from then on: "Execution
  timed out after 994ms" for a file with a limit of 2,000 ms whose first test took a second.

  Each file runs on its own engine under a deadline for the file. One unit of it, a test or a describe callback,
  runs under a sooner deadline of its own, lets some milliseconds pass so that what is left of the file's deadline
  is no longer its length, and ends: it returns, it throws, its own deadline ends it, or it stays in a native past
  both deadlines, which leaves nothing of the file's. Then code that runs under the file's deadline alone outlasts
  it: an afterAll hook, the file's top level, a test of a file with no deadline for its tests, or the code that
  follows a unit with nothing left. The run must end as a timeout whose message names the file's limit: from
  RunTests in Err, and from Run in ErrorText and, after the error's name, in ErrorMessage. The file of the report
  this fixes is here too: two tests, the second started with less of the file's deadline left than a test gets.

  Every file also shows that its unit did run under its own deadline: the time left before the unit is more than
  the unit's deadline, and the deadline in force inside it falls before the one in force before it. The time left
  inside the unit would not show that: after a stall before the unit it is no more than the unit's deadline under
  the file's deadline alone, and a unit's deadline that would fall after the one in force is never set. A machine
  too slow for a case fails it, where it would otherwise pass unchecked.

  While a unit's own deadline is in force the message names that deadline, as before. A script sees it as the reason
  of a promise the deadline rejected. Checked for a test's deadline, and for a test's deadline that is back in force
  after a describe callback nested in the test ran under a sooner one: the reason names the test's deadline, not
  what was left of it when the callback ended.

  Prints "Timeout message: passed". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  SysUtils,
  Goccia.Core,
  Goccia.Embed,
  Goccia.HostAPI,
  Goccia.VM;

const
  { the file's deadline, which ends the run, and the sooner deadline of one unit: the file loads and its unit starts
    with more than OWN_MS of FILE_MS left, on a busy machine too }
  FILE_MS = 800;
  OWN_MS = 200;
  { what a unit lets pass before it ends: what is left of the file's deadline is then that much less than its length }
  PASS_MS = 25;
  { the report's file, at three quarters of its times: its first test takes FIRST_TEST_MS under a deadline of
    REPORT_TEST_MS, which leaves the second less of REPORT_FILE_MS than a test gets }
  REPORT_FILE_MS = 1500;
  REPORT_TEST_MS = 1000;
  FIRST_TEST_MS = 700;
  { the file whose promise a test's deadline rejects: a file deadline it does not reach, the test's deadline, and
    the sooner one of the describe callback nested in the test }
  UNREACHED_FILE_MS = 60000;
  REJECTING_TEST_MS = 600;
  NESTED_DESCRIBE_MS = 200;
  { the natives' own limits }
  MAX_NOTED = 8;
  { outlast(): a million million steps, which every deadline here ends long before }
  OUTLAST = 'const outlast = () => { const a = new Array(1000).fill(0); let n = 0; ' +
    'for (const i of a) for (const j of a) for (const k of a) for (const l of a) n += 1; };';

type
  TFileResult = record
    { Run: whether the file loaded, else the limit that ended it and its error }
    Loaded: Boolean;
    LoadAborted: TGocciaAbort;
    LoadName, LoadText, LoadMessage: UnicodeString;
    { RunTests, for a file that loaded: the limit that ended the suites, its message, else their report }
    SuitesAborted: TGocciaAbort;
    Err, Json: UnicodeString;
    { why the file could not be run at all, else '' }
    Setup: string;
  end;

var
  { at each noteLeft(): the time left of the deadline in force, and the tick that deadline falls at }
  Noted: array[0..MAX_NOTED - 1] of Int64;
  NotedAt: array[0..MAX_NOTED - 1] of QWord;
  NotedCount: Integer;
  { the text given to noteReason() }
  Reason: UnicodeString;
  Failures: string;

{ sleepMs(ms): the thread sleeps that long }
function SleepMs(AArgs: PValue; AArgc: Integer; var AValue: TValue): Boolean;
begin
  if (AArgc >= 1) and IsNumber(AArgs[1]) then
    Sleep(Trunc(NumOf(AArgs[1])));
  AValue := VUndefined;
  Result := True;
end;

{ noteLeft(): records the milliseconds left of the deadline in force and the tick it falls at }
function NoteLeft(AArgs: PValue; AArgc: Integer; var AValue: TValue): Boolean;
begin
  if NotedCount < MAX_NOTED then
  begin
    Noted[NotedCount] := LimitRemainingMs;
    NotedAt[NotedCount] := LimitDeadline;
  end;
  Inc(NotedCount);
  AValue := VUndefined;
  Result := True;
end;

{ noteReason(text): records the text }
function NoteReason(AArgs: PValue; AArgc: Integer; var AValue: TValue): Boolean;
begin
  if (AArgc >= 1) and IsString(AArgs[1]) then
    Reason := StrToUnicode(StrOf(AArgs[1]))
  else
    Reason := '(not a string)';
  AValue := VUndefined;
  Result := True;
end;

function Number(AValue: Int64): UnicodeString;
begin
  Result := UnicodeString(IntToStr(AValue));
end;

function TimeoutMessage(AMs: Int64): UnicodeString;
begin
  Result := 'Execution timed out after ' + Number(AMs) + 'ms';
end;

{ a statement that lets PASS_MS pass }
function PassTime: UnicodeString;
begin
  Result := 'sleepMs(' + Number(PASS_MS) + ');';
end;

{ the start of a file of tests: the time left noted before the first test, and an afterAll hook, under the file's
  deadline alone, that outlasts it }
function TestsHead: UnicodeString;
begin
  Result := 'beforeAll(() => { noteLeft(); }); afterAll(() => { outlast(); });';
end;

{ a file's top level up to the start of its describe callback: the time left noted before the callback and again
  inside it, which then lets PASS_MS pass }
function DescribeHead: UnicodeString;
begin
  Result := 'noteLeft(); describe("under its own deadline", () => { noteLeft(); ' + PassTime;
end;

function NotedText: string;
var
  I: Integer;
begin
  Result := '';
  for I := 0 to NotedCount - 1 do
  begin
    if I > 0 then
      Result := Result + ', ';
    if I < MAX_NOTED then
      Result := Result + IntToStr(Noted[I])
    else
      Result := Result + '?';
  end;
  Result := 'time left noted [' + Result + '] ms, each deadline [';
  for I := 0 to NotedCount - 1 do
  begin
    if I > 0 then
      Result := Result + ', ';
    if I < MAX_NOTED then
      Result := Result + IntToStr(Int64(NotedAt[I]) - Int64(NotedAt[0]))
    else
      Result := Result + '?';
  end;
  Result := Result + '] ms after the first';
end;

{ the deadline in force at noteLeft() call AInner falls before the one in force at call AOuter: a deadline of its
  own was set between the two calls }
function SoonerDeadline(AInner, AOuter: Integer): Boolean;
begin
  Result := (NotedAt[AInner] <> 0) and (NotedAt[AInner] < NotedAt[AOuter]);
end;

{ One file on its own engine, under AFileMs for the file, ATestMs for each test and ADescribeMs for each describe
  callback (0: none): loaded, and its suites run when it loaded }
function RunFile(const ASource: UnicodeString; AFileMs, ATestMs, ADescribeMs: Int64): TFileResult;
var
  Engine: TGocciaEngine;
  RunResult: TGocciaRunResult;
  ErrorText: UnicodeString;
begin
  Result := Default(TFileResult);
  NotedCount := 0;
  Reason := '';
  Engine := nil;
  TestTimeoutMs := ATestMs;
  DescribeTimeoutMs := ADescribeMs;
  try
    Engine := TGocciaEngine.Create;
    Engine.TestMode := True;
    Engine.TimeoutMs := AFileMs;
    if not Engine.PrepareHost(ErrorText) then
    begin
      Result.Setup := 'host setup: ' + string(ErrorText);
      Exit;
    end;
    if not InstallTestingAPI(ErrorText) then
    begin
      Result.Setup := 'testing API: ' + string(ErrorText);
      Exit;
    end;
    DefineNative(GlobalObj, 'sleepMs', @SleepMs, 1);
    DefineNative(GlobalObj, 'noteLeft', @NoteLeft, 0);
    DefineNative(GlobalObj, 'noteReason', @NoteReason, 1);
    RunResult := Engine.Run('timeout-message.test.js', OUTLAST + ASource);
    Result.Loaded := RunResult.Ok;
    Result.LoadAborted := RunResult.Aborted;
    Result.LoadName := RunResult.ErrorName;
    Result.LoadText := RunResult.ErrorText;
    Result.LoadMessage := RunResult.ErrorMessage;
    if not RunResult.Ok then Exit;
    Result.SuitesAborted := gaNone;
    Engine.RunTests(Result.Json, Result.Err, Result.SuitesAborted);
  finally
    TestTimeoutMs := 0;
    DescribeTimeoutMs := 0;
    Engine.Free;
  end;
end;

function Got(const AFile: TFileResult): string;
begin
  if not AFile.Loaded then
    Result := Format('the file did not load: aborted=%d, name %s, text %s, message %s', [Ord(AFile.LoadAborted),
      string(AFile.LoadName), string(AFile.LoadText), string(AFile.LoadMessage)])
  else
    Result := Format('the file loaded, its suites: aborted=%d, error %s, results %s', [Ord(AFile.SuitesAborted),
      string(AFile.Err), string(AFile.Json)]);
  Result := Result + '; ' + NotedText;
end;

{ The unit ran under its own deadline of AOwnMs: noteLeft() was called ACount times, the first time before the unit,
  under the file's deadline with more than AOwnMs of it left, and the second time inside the unit, under a deadline
  that falls before the file's and with no more than AOwnMs left. What went wrong, or '' }
function RanUnderOwnDeadline(AOwnMs: Int64; ACount: Integer): string;
begin
  Result := '';
  if (NotedCount <> ACount) or (ACount > MAX_NOTED) then
    Result := Format('noteLeft() should be called %d times', [ACount])
  else if Noted[0] <= AOwnMs then
    Result := Format('the unit should start with more than its own %d ms of the file''s deadline left (a machine ' +
      'too slow for this case, or a build without the file''s deadline)', [AOwnMs])
  else if not SoonerDeadline(1, 0) or (Noted[1] <= 0) or (Noted[1] > AOwnMs) then
    Result := Format('the unit should run under its own deadline of %d ms, one that falls before the file''s (a ' +
      'machine too slow for this case, or a build without the unit''s deadline)', [AOwnMs]);
end;

{ A file that loads and whose suites the file's deadline then ends, after a unit that ran under AOwnMs of its own
  (0: no unit did): RunTests reports the file's limit. What went wrong, or '' }
function SuitesEndAtFileLimit(const ASource: UnicodeString; AFileMs, ATestMs, ADescribeMs, AOwnMs: Int64): string;
var
  Ran: TFileResult;
begin
  Ran := RunFile(ASource, AFileMs, ATestMs, ADescribeMs);
  if Ran.Setup <> '' then Exit(Ran.Setup);
  Result := '';
  if AOwnMs > 0 then
    Result := RanUnderOwnDeadline(AOwnMs, 2);
  if Result = '' then
    if not Ran.Loaded then
      Result := 'the file should load'
    else if Ran.SuitesAborted <> gaTimeout then
      Result := 'the file''s deadline should end the suites as a timeout'
    else if Ran.Err <> TimeoutMessage(AFileMs) then
      Result := 'the timeout should report the file''s limit, "' + string(TimeoutMessage(AFileMs)) + '"';
  if Result <> '' then
    Result := Result + ': ' + Got(Ran);
end;

{ A file whose load the file's deadline ends, after a describe callback that ran under OWN_MS of its own: Run reports
  the file's limit. What went wrong, or '' }
function LoadEndsAtFileLimit(const ASource: UnicodeString): string;
var
  Ran: TFileResult;
begin
  Ran := RunFile(ASource, FILE_MS, 0, OWN_MS);
  if Ran.Setup <> '' then Exit(Ran.Setup);
  Result := RanUnderOwnDeadline(OWN_MS, 2);
  if Result = '' then
    if Ran.Loaded or (Ran.LoadAborted <> gaTimeout) then
      Result := 'the file''s deadline should end the load as a timeout'
    else if (Ran.LoadText <> TimeoutMessage(FILE_MS)) or (Ran.LoadName <> 'Error') or
      (Ran.LoadMessage <> 'Error: ' + TimeoutMessage(FILE_MS)) then
      Result := 'the timeout should report the file''s limit, "' + string(TimeoutMessage(FILE_MS)) + '"';
  if Result <> '' then
    Result := Result + ': ' + Got(Ran);
end;

{ A file whose first test's own deadline ends a loop in an async function, which rejects that function's promise
  with the timeout's error; the second test reads the reason. With ANested the first test, before the loop, calls
  describe with a callback that runs under a sooner deadline of its own and returns. The reason names the test's
  deadline. What went wrong, or '' }
function RejectionNamesTestDeadline(ANested: Boolean): string;
var
  Ran: TFileResult;
  Nested: UnicodeString;
  DescribeMs: Int64;
  Count: Integer;
begin
  Nested := '';
  DescribeMs := 0;
  Count := 2;
  if ANested then
  begin
    Nested := 'describe("nested in the test", () => { noteLeft(); ' + PassTime + ' });';
    DescribeMs := NESTED_DESCRIBE_MS;
    Count := 3;
  end;
  Ran := RunFile('let rejected; beforeAll(() => { noteLeft(); });' +
    'test("is ended by its own deadline", () => { noteLeft(); ' + PassTime + ' ' + Nested +
    'rejected = (async () => { outlast(); })(); });' +
    'test("reads the reason", async () => { let reason = "fulfilled"; ' +
    'try { await rejected; } catch (e) { reason = String(e && e.message); } noteReason(reason); });',
    UNREACHED_FILE_MS, REJECTING_TEST_MS, DescribeMs);
  if Ran.Setup <> '' then Exit(Ran.Setup);
  Result := RanUnderOwnDeadline(REJECTING_TEST_MS, Count);
  if (Result = '') and ANested and (not SoonerDeadline(2, 1) or (Noted[2] <= 0) or
    (Noted[2] > NESTED_DESCRIBE_MS)) then
    Result := Format('the nested describe callback should run under its own deadline of %d ms, one that falls ' +
      'before the test''s (a machine too slow for this case)', [NESTED_DESCRIBE_MS]);
  if Result = '' then
    if not Ran.Loaded or (Ran.SuitesAborted <> gaNone) then
      Result := 'the file should load and its suites finish'
    else if Pos('TIMEOUT after ' + IntToStr(REJECTING_TEST_MS) + 'ms', string(Ran.Json)) = 0 then
      Result := 'the first test should fail as a timeout of its own deadline'
    else if Reason <> TimeoutMessage(REJECTING_TEST_MS) then
      Result := 'the promise''s reason should name the test''s deadline, "' +
        string(TimeoutMessage(REJECTING_TEST_MS)) + '"';
  if Result <> '' then
    Result := Result + ': the reason read "' + string(Reason) + '", ' + Got(Ran);
end;

procedure Check(const AWhat, AWrong: string);
begin
  if AWrong <> '' then
    Failures := Failures + LineEnding + '  ' + AWhat + ': ' + AWrong;
end;

begin
  try
    Failures := '';
    Check('no deadline for a test, an afterAll hook outlasts the file',
      SuitesEndAtFileLimit('afterAll(() => { outlast(); }); test("returns", () => { ' + PassTime + ' });',
        FILE_MS, 0, 0, 0));
    Check('a test that returns, then an afterAll hook outlasts the file',
      SuitesEndAtFileLimit(TestsHead + 'test("returns", () => { noteLeft(); ' + PassTime + ' });',
        FILE_MS, OWN_MS, 0, OWN_MS));
    Check('a test that throws, then an afterAll hook outlasts the file',
      SuitesEndAtFileLimit(TestsHead + 'test("throws", () => { noteLeft(); ' + PassTime +
        ' throw new Error("thrown"); });', FILE_MS, OWN_MS, 0, OWN_MS));
    Check('a test its own deadline ends, then an afterAll hook outlasts the file',
      SuitesEndAtFileLimit(TestsHead + 'test("is ended by its own deadline", () => { noteLeft(); outlast(); });',
        FILE_MS, OWN_MS, 0, OWN_MS));
    Check('a test that stays in a native past both deadlines, which leaves nothing of the file''s',
      SuitesEndAtFileLimit(TestsHead + 'test("sleeps past both deadlines", () => { noteLeft(); sleepMs(' +
        Number(FILE_MS + PASS_MS) + '); outlast(); });', FILE_MS, OWN_MS, 0, OWN_MS));
    Check('the report''s file: a test that takes most of a test''s deadline, then a test that outlasts the file',
      SuitesEndAtFileLimit('beforeAll(() => { noteLeft(); });' +
        'test("takes most of its deadline", () => { noteLeft(); sleepMs(' + Number(FIRST_TEST_MS) +
        '); expect(1).toBe(1); });' +
        'test("outlasts the file", () => { outlast(); });', REPORT_FILE_MS, REPORT_TEST_MS, 0, REPORT_TEST_MS));
    Check('a describe callback that returns, then the top level outlasts the file',
      LoadEndsAtFileLimit(DescribeHead + ' }); outlast();'));
    Check('a describe callback that throws, then the top level outlasts the file',
      LoadEndsAtFileLimit(DescribeHead + ' throw new Error("thrown"); }); outlast();'));
    Check('a describe callback its own deadline ends, then the top level outlasts the file',
      LoadEndsAtFileLimit(DescribeHead + ' outlast(); }); outlast();'));
    Check('a describe callback that returns, then a test of its suite outlasts the file',
      SuitesEndAtFileLimit(DescribeHead + ' test("outlasts the file", () => { outlast(); }); });',
        FILE_MS, 0, OWN_MS, OWN_MS));
    Check('a promise a test''s own deadline rejected', RejectionNamesTestDeadline(False));
    Check('a promise a test''s own deadline rejected after a describe callback nested in the test ended',
      RejectionNamesTestDeadline(True));
    if Failures <> '' then
      raise Exception.Create(Failures);

    WriteLn('Timeout message: passed');
  except
    on E: Exception do
    begin
      WriteLn('Timeout message: FAILED: ', E.Message);
      Halt(1);
    end;
  end;
end.
