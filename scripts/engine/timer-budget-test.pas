program TimerBudgetTest;

{ A run fires at most 10,000 of the virtual timers started, or repeated, since its first one, and each run on an engine
  has that budget anew (ADR 0347, #3509): what an engine fired before never keeps a later run's timers from firing, the
  timers already waiting when the first one fires cost nothing, and a run that spends the budget fails with an error
  that names it. Prints "Timer budget: passed". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes, SysUtils,
  Goccia.Embed,
  Goccia.HostAPI;

const
  { a chain whose first timer costs nothing, so Length - 1 of its timers do }
  CHAIN = 'globalThis.chain = (length) => { globalThis.fired = 0; const next = () => { fired++; ' +
    'if (fired < length) setTimeout(next, 1); }; setTimeout(next, 1); }; 0; ';
  LIMIT_ERROR = 'Error: Timer limit reached: 10000 timers';

procedure Check(ACondition: Boolean; const AMessage: UnicodeString);
begin
  if not ACondition then raise Exception.Create(AMessage);
end;

procedure CheckRun(AEngine: TGocciaEngine; const ASource, AExpected: UnicodeString);
var
  R: TGocciaRunResult;
begin
  R := AEngine.Run('/timers.js', ASource);
  Check(R.Ok and (R.ResultText = AExpected), ASource + ' gave ' + R.ResultText + R.ErrorMessage);
end;

procedure CheckSpent(AEngine: TGocciaEngine; const ASource: UnicodeString);
var
  R: TGocciaRunResult;
begin
  R := AEngine.Run('/timers.js', ASource);
  Check(not R.Ok and (Pos(LIMIT_ERROR, R.ErrorMessage) = 1) and (R.ErrorName = 'Error') and (R.Aborted = gaNone),
    ASource + ' did not end at the timer limit: ' + R.ResultText + R.ErrorMessage);
end;

procedure CheckEachRun(AEngine: TGocciaEngine);
var
  Bytes: TBytes;
  Artifact: RawByteString;
  R: TGocciaRunResult;
  I: Integer;
begin
  CheckRun(AEngine, CHAIN, '0');
  { more timers than one run's budget, across runs }
  for I := 1 to 4 do
  begin
    CheckRun(AEngine, 'chain(4000);', 'undefined');
    CheckRun(AEngine, 'fired;', '4000');
  end;
  { a run's whole budget, and one timer more }
  CheckRun(AEngine, 'chain(10001);', 'undefined');
  CheckRun(AEngine, 'fired;', '10001');
  CheckSpent(AEngine, 'chain(10002);');
  { the timers went with the run that failed, and the next one has its own budget }
  CheckRun(AEngine, 'fired;', '10001');
  CheckRun(AEngine, 'chain(10001);', 'undefined');
  CheckRun(AEngine, 'fired;', '10001');
  { so has a run that starts from an artifact }
  Check(AEngine.CompileArtifact('/artifact.js', 'chain(9000);', Bytes, R), 'an artifact: ' + R.ErrorMessage);
  SetString(Artifact, PAnsiChar(@Bytes[0]), Length(Bytes));
  for I := 1 to 2 do
  begin
    R := AEngine.RunArtifact('/artifact.js', Artifact);
    Check(R.Ok, 'an artifact''s timers: ' + R.ErrorMessage);
    CheckRun(AEngine, 'fired;', '9000');
  end;
end;

procedure CheckPending(AEngine: TGocciaEngine);
const
  { finding the next of 50,000 timers by looking at each would take more than a billion }
  LINEAR_INSTRUCTIONS = 200000000;
begin
  { timers a script leaves waiting are finitely many: they cost nothing, whether its own or AbortSignal.timeout's, and
    the work of firing them grows with their number, not with its square }
  AEngine.MaxInstructions := LINEAR_INSTRUCTIONS;
  CheckRun(AEngine, 'fired = 0; for (const i of Array(50000).keys()) setTimeout(() => { fired++; }, i % 7); 0;', '0');
  CheckRun(AEngine, 'fired;', '50000');
  CheckRun(AEngine, 'fired = 0; for (const i of Array(50000).keys()) ' +
    'AbortSignal.timeout(i % 7).addEventListener("abort", () => { fired++; }); 0;', '0');
  CheckRun(AEngine, 'fired;', '50000');
  AEngine.MaxInstructions := 0;
  { an interval repeats for as long as another timer waits, its first tick free as that of any timer that waited }
  CheckSpent(AEngine, 'fired = 0; setInterval(() => { fired++; }, 10); setTimeout(() => {}, 1000000000);');
  CheckRun(AEngine, 'fired;', '10001');
  CheckRun(AEngine, 'fired;', '10001');
end;

{ a file's tests have a budget of their own beside its load's, and a run after them has its own too, in which nothing
  the tests left fires }
procedure CheckAfterTests;
var
  Engine: TGocciaEngine;
  Json, Err: UnicodeString;
  Aborted: TGocciaAbort;
begin
  Engine := TGocciaEngine.Create;
  try
    Engine.TestMode := True;
    Engine.ResultForm := grfString;
    Check(Engine.PrepareHost(Err), Err);
    Check(InstallTestingAPI(Err), Err);
    CheckRun(Engine, CHAIN + 'chain(15000);' +
      'test("waits", async () => {' +
      '  if (fired !== 10001) throw new Error("the load fired " + fired);' +
      '  await new Promise((resolve) => setTimeout(resolve, 1000000));' +
      '  if (fired !== 15000) throw new Error("the tests fired up to " + fired);' +
      '});' +
      'globalThis.left = 0;' +
      'afterAll(() => {' +
      '  const again = () => { left++; setTimeout(again, 1); };' +
      '  again();' +
      '  setInterval(() => { left++; }, 1);' +
      '}); fired;', '0');
    Check(Engine.RunTests(Json, Err, Aborted) and (Pos('"failed":0', Json) > 0), 'the tests: ' + Err + Json);
    Engine.EndTests;
    CheckRun(Engine, 'globalThis.seen = left; setTimeout(() => {}, 1000); seen > 1000;', 'true');
    CheckRun(Engine, 'left === seen;', 'true');
    CheckRun(Engine, 'chain(9000);', 'undefined');
    CheckRun(Engine, 'fired;', '9000');
    CheckSpent(Engine, 'chain(10002);');
  finally
    Engine.Free;
  end;
end;

var
  Engine: TGocciaEngine;
begin
  Engine := TGocciaEngine.Create;
  try
    Engine.ResultForm := grfString;
    CheckEachRun(Engine);
    CheckPending(Engine);
  finally
    Engine.Free;
  end;
  CheckAfterTests;
  WriteLn('Timer budget: passed');
end.
