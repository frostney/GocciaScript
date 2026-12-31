program AbortedRunTest;

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  SysUtils,
  Goccia.Atomics,
  Goccia.Capabilities,
  Goccia.Core,
  Goccia.Embed,
  Goccia.Fetch,
  Goccia.HostAPI,
  Goccia.Promise,
  Goccia.VM,
  Goccia.Weak;

var
  CallbackCount: Integer;

procedure Check(ACondition: Boolean; const AMessage: string);
begin
  if ACondition then Exit;
  raise Exception.Create(AMessage);
end;

function CountCallback(AArgs: PValue; AArgc: Integer; var AValue: TValue): Boolean;
begin
  Inc(CallbackCount);
  AValue := VUndefined;
  Result := True;
end;

function StopRun(AArgs: PValue; AArgc: Integer; var AValue: TValue): Boolean;
begin
  Result := HostAbort('host ended the test run');
end;

function RefuseMemory(AArgs: PValue; AArgc: Integer; var AValue: TValue): Boolean;
begin
  { Lower the limit inside the test's handler, without growing an unbounded object graph. }
  HeapCeiling := 1;
  CollectMinor;
  CollectMajor;
  AValue := VUndefined;
  Result := True;
end;

procedure QueueCallbacks;
var Timer, Ignored: TValue; Args: array[0..1] of TValue; Base: Integer;
begin
  Base := TempTop;
  PushRoot(NewNativeFunction(@CountCallback, 'countCallback', 0));
  PushRoot(NewPendingPromise);
  PushRoot(NewPendingPromise);
  PromiseThenNative(RootAt(Base + 1), RootAt(Base), VUndefined, RootAt(Base + 2));
  ResolvePendingPromise(RootAt(Base + 1), VUndefined);
  Check(GetV(GlobalObj, AtomOf('setTimeout'), Timer), 'could not read setTimeout');
  Args[0] := RootAt(Base);
  Args[1] := MkInt(0);
  Check(CallValue(Timer, VUndefined, @Args[0], Length(Args), Ignored), 'could not schedule a timer');
  PopRoots(3);
end;

procedure CheckAbort(AExpected: TGocciaAbort; AFromArtifact: Boolean = False);
var
  Engine: TGocciaEngine;
  RunResult: TGocciaRunResult;
  Source, ErrorText: UnicodeString;
  Bytes: TBytes;
  Artifact: RawByteString;
  LabelText: UnicodeString;
  Profile: TLangProfile;
begin
  LabelText := 'abort ' + IntToStr(Ord(AExpected));
  Engine := TGocciaEngine.Create;
  try
    Profile := Engine.Profile;
    Profile.WhileLoop := True;
    Engine.Profile := Profile;
    if not Engine.PrepareHost(ErrorText) then Check(False, LabelText + ' host setup: ' + ErrorText);
    Engine.ResultForm := grfString;
    DefineNative(GlobalObj, 'stopRun', @StopRun, 0);
    DefineNative(GlobalObj, 'refuseMemory', @RefuseMemory, 0);
    Source := 'while (true) {}';
    case AExpected of
      gaTimeout: Engine.TimeoutMs := 100;
      gaInstructionLimit: Engine.MaxInstructions := 1000;
      gaMemoryLimit:
        begin
          Engine.MaxInstructions := 100000;
          Source := 'while (true) { try { refuseMemory(); while (true) {} } catch {} }';
        end;
      gaHostAbort: Source := 'stopRun();';
    else
      Check(False, 'expected an abort reason');
    end;
    if AFromArtifact then
    begin
      if not Engine.CompileArtifact('entry.js', Source, Bytes, RunResult) then
        Check(False, LabelText + ' artifact compile: ' + RunResult.ErrorMessage);
      SetString(Artifact, PAnsiChar(@Bytes[0]), Length(Bytes));
    end;
    CallbackCount := 0;
    QueueCallbacks;
    Check(PendingJobCount = 1, LabelText + ' setup should queue one promise job');
    if AFromArtifact then RunResult := Engine.RunArtifact('entry.gbc', Artifact)
    else RunResult := Engine.Run('entry.js', Source);
    Check((not RunResult.Ok) and (RunResult.Aborted = AExpected),
      LabelText + ' returned ' + IntToStr(Ord(RunResult.Aborted)) + ': ' + RunResult.ErrorMessage);
    Check(PendingJobCount = 0, LabelText + ' should discard its queued job');
    Check(CallbackCount = 0, LabelText + ' should run no callbacks');

    Engine.MaxMemory := 0;
    Engine.TimeoutMs := 0;
    Engine.MaxInstructions := 0;
    RunResult := Engine.Run('next.js', '1 + 1;');
    Check(RunResult.Ok and (RunResult.ResultText = '2'), LabelText + ' should allow a new run');
    Check(CallbackCount = 0, LabelText + ' should discard its queued timer');
    QueueCallbacks;
    RunResult := Engine.Run('normal.js', '1 + 1;');
    Check(RunResult.Ok and (CallbackCount = 2), LabelText + ' should allow new work to drain');
  finally
    Engine.Free;
  end;
end;

{ AProject: the folder its scripts may import from, none by default }
function NewWhileEngine(const AProject: string = ''): TGocciaEngine;
var Profile: TLangProfile; ErrorText: UnicodeString;
begin
  Result := TGocciaEngine.Create;
  Profile := Result.Profile;
  Profile.WhileLoop := True;
  Result.Profile := Profile;
  if not Result.PrepareHost(ErrorText) then Check(False, 'host setup: ' + ErrorText);
  Result.ResultForm := grfString;
  Result.ProjectRoot := AProject;
end;

{ a run that fails with an uncaught exception takes the jobs and timers it queued with it, as an aborted run does;
  the next run neither runs them nor is blamed for them. AHostWork: a job and a timer the host queued before the
  run, which go with it too. }
procedure CheckFailedRun(const ALabel, AFileName, ASource, AExpected: UnicodeString; AHostWork: Boolean = True);
var
  Engine: TGocciaEngine;
  RunResult: TGocciaRunResult;
begin
  Engine := NewWhileEngine;
  try
    RunResult := Engine.Run('setup.js', 'globalThis.log = [];');
    Check(RunResult.Ok, ALabel + ' setup: ' + RunResult.ErrorMessage);
    CallbackCount := 0;
    if AHostWork then QueueCallbacks;
    RunResult := Engine.Run(AFileName, ASource);
    Check(not RunResult.Ok and (RunResult.Aborted = gaNone) and (RunResult.ErrorMessage = AExpected),
      ALabel + ' should fail with ' + AExpected + ', got ' + RunResult.ErrorMessage);
    Check(PendingJobCount = 0, ALabel + ' should discard its queued jobs');
    RunResult := Engine.Run('next.js', 'log.push("next"); log.join();');
    Check(RunResult.Ok and (RunResult.ResultText = 'next'),
      ALabel + ': the next run should run only its own code, got ' + RunResult.ResultText + RunResult.ErrorMessage);
    Check(CallbackCount = 0, ALabel + ' should discard the host''s job and timer');
    QueueCallbacks;
    RunResult := Engine.Run('normal.js', '1 + 1;');
    Check(RunResult.Ok and (CallbackCount = 2), ALabel + ' should allow new work to drain');
  finally
    Engine.Free;
  end;
end;

{ a timer callback that throws fails the run with its exception, as a queued callback does: the run's error is the
  timer's, located where it was thrown, and the timers behind it do not run (Node exits on an exception that reaches
  its event loop) }
procedure CheckTimerThrow;
var
  Engine: TGocciaEngine;
  RunResult: TGocciaRunResult;
begin
  Engine := NewWhileEngine;
  try
    RunResult := Engine.Run('timer-setup.js', 'globalThis.log = [];');
    Check(RunResult.Ok, 'timer setup: ' + RunResult.ErrorMessage);
    RunResult := Engine.Run('timer-throws.js', 'setTimeout(() => log.push("before"), 0);' + LineEnding +
      'setTimeout(() => { throw new TypeError("from a timer"); }, 0);' + LineEnding +
      'setTimeout(() => log.push("after"), 0);' + LineEnding + '"completed";');
    Check(not RunResult.Ok and (RunResult.Aborted = gaNone), 'a throwing timer should fail the run: ' +
      RunResult.ResultText + RunResult.ErrorMessage);
    Check((RunResult.ErrorMessage = 'TypeError: from a timer') and RunResult.ErrorIsError and
      (RunResult.ErrorName = 'TypeError') and (RunResult.ErrorText = 'from a timer'),
      'a throwing timer reported ' + RunResult.ErrorMessage);
    Check((RunResult.ErrorFile = 'timer-throws.js') and (RunResult.ErrorLine = 2),
      'a throwing timer was located at ' + RunResult.ErrorFile + ':' + IntToStr(RunResult.ErrorLine));
    Check(not RunResult.HasResult, 'a run a timer failed reported a completion value: ' + RunResult.ResultText);
    RunResult := Engine.Run('timer-next.js', 'log.join();');
    Check(RunResult.Ok and (RunResult.ResultText = 'before'),
      'only the timers before the throwing one should have run, got ' + RunResult.ResultText + RunResult.ErrorMessage);
  finally
    Engine.Free;
  end;
end;

{ a test host's attribution of callback errors is its engine's: an ordinary engine made after one on the same thread
  still fails the run with a throwing timer }
procedure CheckTimerThrowAfterTestHost;
var
  Engine: TGocciaEngine;
  RunResult: TGocciaRunResult;
  ErrorText: UnicodeString;
begin
  Engine := TGocciaEngine.Create;
  try
    Engine.TestMode := True;
    Check(Engine.PrepareHost(ErrorText), 'test host setup: ' + ErrorText);
    Check(InstallTestingAPI(ErrorText), 'testing API: ' + ErrorText);
  finally
    Engine.Free;
  end;
  Engine := NewWhileEngine;
  try
    RunResult := Engine.Run('after-test-host.js', 'setTimeout(() => { throw new Error("after a test host"); }, 0);');
    Check(not RunResult.Ok and (RunResult.ErrorMessage = 'Error: after a test host'),
      'a throwing timer after a test host should fail the run, got ' + RunResult.ErrorMessage);
  finally
    Engine.Free;
  end;
end;

{ a limit met inside a promise job reports its own error, as one met in the entry's code or a timer does }
procedure CheckAbortMessage(const ALabel, AFileName, ASource: UnicodeString);
var
  Engine: TGocciaEngine;
  RunResult: TGocciaRunResult;
begin
  Engine := NewWhileEngine;
  try
    Engine.MaxInstructions := 100000;
    RunResult := Engine.Run(AFileName, ASource);
    Check(RunResult.Aborted = gaInstructionLimit, ALabel + ' should meet the instruction limit');
    Check(RunResult.ErrorMessage = 'Error: Execution exceeded instruction limit of 100000',
      ALabel + ' reported ' + RunResult.ErrorMessage);
    Check((RunResult.ErrorName = 'Error') and (RunResult.ErrorText = 'Execution exceeded instruction limit of 100000'),
      ALabel + ' reported the name ' + RunResult.ErrorName + ' and the text ' + RunResult.ErrorText);
  finally
    Engine.Free;
  end;
end;

procedure WriteModule(const APath, ASource: string); forward;

{ a limit met while the host-environment provider loads, after its top-level await, reports its own error too }
procedure CheckHostEnvironmentAbort(const ADir: string);
var
  Engine: TGocciaEngine;
  RunResult: TGocciaRunResult;
begin
  WriteModule(ADir + 'env-loop.mjs', 'await Promise.resolve(); while (true) {}' + LineEnding +
    'export const epochNanoseconds = () => 0n; export const monotonicNanoseconds = () => 0n;' +
    'export const timeZoneIdentifier = () => "UTC"; export const random = () => 0.5;');
  Engine := NewWhileEngine;
  try
    Engine.HostEnvironment := UnicodeString(ADir + 'env-loop.mjs');
    Engine.MaxInstructions := 100000;
    RunResult := Engine.Run('entry.js', '1;');
    Check(RunResult.Aborted = gaInstructionLimit, 'the provider should meet the instruction limit: ' +
      RunResult.ErrorMessage);
    Check((RunResult.ErrorMessage = 'Error: Execution exceeded instruction limit of 100000') and
      (RunResult.ErrorName = 'Error') and (RunResult.ErrorText = 'Execution exceeded instruction limit of 100000'),
      'the provider''s abort reported ' + RunResult.ErrorMessage + ' (' + RunResult.ErrorName + ', ' +
      RunResult.ErrorText + ')');
  finally
    Engine.Free;
  end;
end;

{ a globals module that fails takes the module evaluations it started with it, and they record the very value it
  threw, undefined included }
procedure CheckGlobalsModuleFailure(const ADir: string);
var
  Engine: TGocciaEngine;
  RunResult: TGocciaRunResult;
  ErrorText: UnicodeString;
begin
  WriteModule(ADir + 'globals-pending.mjs',
    'globalThis.pendingRuns = (globalThis.pendingRuns ?? 0) + 1; await new Promise((r) => setTimeout(r, 0));');
  WriteModule(ADir + 'globals-throws.mjs',
    'import("./globals-pending.mjs"); await Promise.resolve(); await Promise.resolve(); throw undefined;' +
    'export const x = 1;');
  Engine := NewWhileEngine(ADir);
  try
    ErrorText := '';
    Check(not Engine.InjectModuleGlobals(UnicodeString(ADir + 'globals-throws.mjs'), ErrorText),
      'the globals module should fail');
    RunResult := Engine.Run(ADir + 'after-globals.mjs',
      'try { await import("./globals-pending.mjs"); "imported" }' +
      'catch (e) { (e === undefined) + " runs=" + pendingRuns }');
    Check(RunResult.Ok and (RunResult.ResultText = 'true runs=1'),
      'a module the failed globals module started should reject with its undefined, got ' + RunResult.ResultText +
      RunResult.ErrorMessage);
  finally
    Engine.Free;
  end;
end;

procedure WriteModule(const APath, ASource: string);
var F: TextFile;
begin
  AssignFile(F, APath);
  Rewrite(F);
  Write(F, ASource);
  CloseFile(F);
end;

{ An abort of any kind (here the instruction limit) leaves the module evaluations it cut short to load again: a later
  import evaluates the module afresh, its top-level code included (ADR 0242). A run that fails on its own throw leaves
  its error in the modules it started, as ECMA-262 16.2.1.6.1.3 Evaluate stores an abrupt completion as
  [[EvaluationError]]: a later import rejects with it. }
procedure CheckModuleRecords(const ADir: string);
var
  Engine: TGocciaEngine;
  RunResult: TGocciaRunResult;

  procedure CheckImport(const AModule, AFirst, AExpected: string; ALimit: Boolean);
  var LabelText: string;
  begin
    LabelText := 'module ' + AModule;
    if ALimit then Engine.MaxInstructions := 100000;
    RunResult := Engine.Run(ADir + 'first-' + AModule, UnicodeString(AFirst));
    Check(not RunResult.Ok, LabelText + ': the first run should fail');
    if ALimit then
      Check(RunResult.Aborted = gaInstructionLimit, LabelText + ': the first run should meet the instruction limit');
    Engine.MaxInstructions := 0;
    RunResult := Engine.Run(ADir + 'again-' + AModule,
      UnicodeString('try { const m = await import("./' + AModule + '"); "imported " + m.value + " runs=" + runs } ' +
      'catch (e) { String(e) + " runs=" + runs }'));
    Check(RunResult.Ok and (RunResult.ResultText = UnicodeString(AExpected)),
      LabelText + ': a later import gave ' + RunResult.ResultText + RunResult.ErrorMessage);
  end;

begin
  { each loops only on its first evaluation, so the one a later run starts afresh finishes }
  WriteModule(ADir + 'sync-loop.mjs', 'globalThis.runs = (globalThis.runs ?? 0) + 1; ' +
    'if (globalThis.runs === 1) while (true) {} export const value = "sync";');
  WriteModule(ADir + 'await-loop.mjs', 'globalThis.runs = (globalThis.runs ?? 0) + 1; await Promise.resolve(); ' +
    'if (globalThis.runs === 1) while (true) {} export const value = "await";');
  WriteModule(ADir + 'await-timer.mjs',
    'globalThis.runs = (globalThis.runs ?? 0) + 1; await new Promise((r) => setTimeout(r, 0));' +
    'globalThis.done = true; export const value = "timer";');
  Engine := NewWhileEngine(ADir);
  try
    CheckImport('sync-loop.mjs', 'import "./sync-loop.mjs";', 'imported sync runs=2', True);
  finally
    Engine.Free;
  end;
  Engine := NewWhileEngine(ADir);
  try
    CheckImport('await-loop.mjs', 'import "./await-loop.mjs";', 'imported await runs=2', True);
  finally
    Engine.Free;
  end;
  { a run that fails while a module it imported waits for a timer: the timer goes with the run, and the module keeps
    the run's error. The module starts in the import's job, before the run's own timer fails it. }
  Engine := NewWhileEngine(ADir);
  try
    CheckImport('await-timer.mjs', 'import("./await-timer.mjs");' +
      'setTimeout(() => queueMicrotask(() => { throw new Error("left by the failed run"); }), 0);',
      'Error: left by the failed run runs=1', False);
    RunResult := Engine.Run('done.js', 'globalThis.done === undefined;');
    Check(RunResult.Ok and (RunResult.ResultText = 'true'), 'the failed run''s module should not finish later');
  finally
    Engine.Free;
  end;
end;

{ eight runs on one engine that each meet the instruction limit after ASource made about 2 MB a module exports: the
  heap after a full collection grows by less than one such copy, so the records the aborts ended keep none of it }
procedure CheckRepeatedAborts(const ALabel, ADir, ASource: string);
var
  Engine: TGocciaEngine;
  RunResult: TGocciaRunResult;
  Before, After: Int64;
  I: Integer;
begin
  Engine := NewWhileEngine(ADir);
  try
    Engine.MaxInstructions := 2000000;
    for I := 0 to 8 do
    begin
      RunResult := Engine.Run(ADir + 'retained-entry-' + IntToStr(I) + '.mjs', UnicodeString(ASource));
      Check(RunResult.Aborted = gaInstructionLimit, ALabel + ': run ' + IntToStr(I) +
        ' did not meet the instruction limit: ' + RunResult.ErrorMessage);
      if I = 0 then
      begin
        CollectMinor;
        CollectMajor;
        Before := HeapUsedBytes;
      end;
    end;
    CollectMinor;
    CollectMajor;
    After := HeapUsedBytes;
    WriteLn('repeated aborts, ', ALabel, ': heap ', Before, ' -> ', After, ' bytes');
    Check(After - Before < 1000000, ALabel + ': eight aborted evaluations kept ' + IntToStr(After - Before) + ' bytes');
  finally
    Engine.Free;
  end;
end;

{ Every abort kind leaves what it cut short to load again on the same engine (ADR 0242): an entry module a timeout
  stopped, a dependency the memory limit stopped, a deferred namespace's module an earlier run linked and the aborted
  run evaluated, the members of an async cycle whose root the abort interrupted, and a globals module the host's setup
  aborted. Repeated aborts of a module that allocates do not keep one copy of what it made each. }
procedure CheckAbortedModulesRecover(const ADir: string);
const
  LIMIT = 'Error: Execution exceeded instruction limit of 100000';
var
  Engine: TGocciaEngine;
  RunResult: TGocciaRunResult;
  ErrorText, Json: UnicodeString;
  Aborted: TGocciaAbort;
  Profile: TLangProfile;
  Nested: string;
  I: Integer;
  Started, Elapsed: QWord;

  procedure Expect(const ALabel, AExpected: UnicodeString);
  begin
    Check(RunResult.Ok and (RunResult.ResultText = AExpected), ALabel + ' gave ' + RunResult.ResultText +
      RunResult.ErrorMessage);
  end;

begin
  { an entry module a timeout stopped: importing its file later evaluates it afresh }
  WriteModule(ADir + 'timed-entry.mjs', 'globalThis.entryRuns = (globalThis.entryRuns ?? 0) + 1; ' +
    'if (globalThis.entryRuns === 1) while (true) {} export const value = "entry";');
  Engine := NewWhileEngine(ADir);
  try
    Engine.TimeoutMs := 100;
    RunResult := Engine.Run(ADir + 'timed-entry.mjs', 'globalThis.entryRuns = (globalThis.entryRuns ?? 0) + 1; ' +
      'if (globalThis.entryRuns === 1) while (true) {} export const value = "entry";');
    Check(RunResult.Aborted = gaTimeout, 'the entry should time out: ' + RunResult.ErrorMessage);
    Engine.TimeoutMs := 0;
    RunResult := Engine.Run(ADir + 'timed-entry-check.mjs',
      'const m = await import("./timed-entry.mjs"); m.value + " runs=" + globalThis.entryRuns;');
    Expect('a timed-out entry imported later', 'entry runs=2');
  finally
    Engine.Free;
  end;

  { a dependency the memory limit stopped }
  WriteModule(ADir + 'memory-dep.mjs', 'globalThis.memoryRuns = (globalThis.memoryRuns ?? 0) + 1; ' +
    'if (globalThis.memoryRuns === 1) while (true) { try { refuseMemory(); while (true) {} } catch {} } ' +
    'export const value = "memory";');
  Engine := NewWhileEngine(ADir);
  try
    DefineNative(GlobalObj, 'refuseMemory', @RefuseMemory, 0);
    Engine.MaxInstructions := 100000;
    RunResult := Engine.Run(ADir + 'memory-entry.mjs', 'import "./memory-dep.mjs";');
    Check(RunResult.Aborted = gaMemoryLimit, 'the dependency should meet the memory limit: ' + RunResult.ErrorMessage);
    Engine.MaxInstructions := 0;
    RunResult := Engine.Run(ADir + 'memory-check.mjs',
      'const m = await import("./memory-dep.mjs"); m.value + " runs=" + globalThis.memoryRuns;');
    Expect('a dependency the memory limit stopped', 'memory runs=2');
  finally
    Engine.Free;
  end;

  { a deferred namespace's module, linked by an earlier run and evaluated by the aborted one: a later import loads it
    again, while the namespace taken before the abort stays with the record the abort ended }
  WriteModule(ADir + 'deferred-loop.mjs', 'globalThis.deferredRuns = (globalThis.deferredRuns ?? 0) + 1; ' +
    'if (globalThis.deferredRuns === 1) while (true) {} export const value = "deferred";');
  Engine := NewWhileEngine(ADir);
  try
    RunResult := Engine.Run(ADir + 'deferred-link.mjs',
      'globalThis.deferred = await import.defer("./deferred-loop.mjs"); globalThis.deferredRuns ?? 0;');
    Expect('linking a deferred import', '0');
    Engine.MaxInstructions := 100000;
    RunResult := Engine.Run(ADir + 'deferred-read.js', 'globalThis.deferred.value;');
    Check(RunResult.Aborted = gaInstructionLimit, 'reading the deferred namespace should meet the instruction limit: ' +
      RunResult.ErrorMessage);
    Engine.MaxInstructions := 0;
    RunResult := Engine.Run(ADir + 'deferred-check.mjs',
      'let held; try { held = globalThis.deferred.value; } catch (e) { held = String(e); } ' +
      'const m = await import("./deferred-loop.mjs"); `${m.value} runs=${globalThis.deferredRuns} held: ${held}`;');
    Expect('a deferred module an earlier run linked', 'deferred runs=2 held: ' + LIMIT);
    { a newer file then lets go of what earlier versions held, but not of that error }
    FileSetDate(ADir + 'deferred-loop.mjs', DateTimeToFileDate(EncodeDate(2030, 1, 1)));
    RunResult := Engine.Run(ADir + 'deferred-newer.mjs',
      'const m = await import("./deferred-loop.mjs"); let held; try { held = globalThis.deferred.value; } ' +
      'catch (e) { held = String(e); } `${m.value} runs=${globalThis.deferredRuns} held: ${held}`;');
    Expect('a deferred module whose file is newer', 'deferred runs=3 held: ' + LIMIT);
  finally
    Engine.Free;
  end;

  { an async cycle whose root the abort interrupted after its top-level await: its other member loads again with it }
  WriteModule(ADir + 'cycle-root.mjs', 'import "./cycle-member.mjs"; ' +
    'globalThis.cycleRuns = (globalThis.cycleRuns ?? 0) + 1; await Promise.resolve(); ' +
    'if (globalThis.cycleRuns === 1) while (true) {} export const root = 1;');
  WriteModule(ADir + 'cycle-member.mjs', 'import "./cycle-root.mjs"; ' +
    'globalThis.memberRuns = (globalThis.memberRuns ?? 0) + 1; export const member = 2;');
  Engine := NewWhileEngine(ADir);
  try
    Engine.MaxInstructions := 100000;
    RunResult := Engine.Run(ADir + 'cycle-entry.mjs', 'import "./cycle-root.mjs";');
    Check(RunResult.Aborted = gaInstructionLimit, 'the cycle root should meet the instruction limit: ' +
      RunResult.ErrorMessage);
    Engine.MaxInstructions := 0;
    RunResult := Engine.Run(ADir + 'cycle-check.mjs', 'const m = await import("./cycle-member.mjs"); ' +
      '`${m.member} root=${globalThis.cycleRuns} member=${globalThis.memberRuns}`;');
    Expect('a member of a cycle the abort interrupted', '2 root=2 member=2');
  finally
    Engine.Free;
  end;

  { a globals module the host's setup aborted: setting up again evaluates it afresh }
  WriteModule(ADir + 'globals-loop.mjs', 'globalThis.globalsRuns = (globalThis.globalsRuns ?? 0) + 1; ' +
    'if (globalThis.globalsRuns === 1) while (true) {} export const fromGlobals = "globals";');
  Engine := NewWhileEngine(ADir);
  try
    Engine.MaxInstructions := 100000;
    ErrorText := '';
    Check(not Engine.InjectModuleGlobals(UnicodeString(ADir + 'globals-loop.mjs'), ErrorText),
      'the globals module should meet the instruction limit');
    Check(Engine.SetupAborted = gaInstructionLimit, 'the globals module''s abort was not reported');
    Engine.MaxInstructions := 0;
    ErrorText := '';
    Check(Engine.InjectModuleGlobals(UnicodeString(ADir + 'globals-loop.mjs'), ErrorText),
      'the globals module did not load again: ' + ErrorText);
    RunResult := Engine.Run('globals-check.js', 'fromGlobals + " runs=" + globalThis.globalsRuns;');
    Expect('a globals module the setup aborted', 'globals runs=2');
  finally
    Engine.Free;
  end;

  { a module a test imports, which the suites' abort cut short: a later run's import evaluates it afresh }
  WriteModule(ADir + 'tests-loop.mjs', 'globalThis.testsRuns = (globalThis.testsRuns ?? 0) + 1; ' +
    'if (globalThis.testsRuns === 1) while (true) {} export const value = "tests";');
  Engine := TGocciaEngine.Create;
  Engine.ProjectRoot := ADir;
  try
    Profile := Engine.Profile;
    Profile.WhileLoop := True;
    Engine.Profile := Profile;
    Engine.TestMode := True;
    Engine.ResultForm := grfString;
    Check(Engine.PrepareHost(ErrorText), 'test host setup: ' + ErrorText);
    Check(InstallTestingAPI(ErrorText), 'testing API: ' + ErrorText);
    Engine.MaxInstructions := 100000;
    RunResult := Engine.Run(ADir + 'tests-entry.mjs',
      'test("imports a module that loops", async () => { await import("./tests-loop.mjs"); });');
    Check(RunResult.Ok, 'the test file did not load: ' + RunResult.ErrorMessage);
    Json := '';
    ErrorText := '';
    Aborted := gaNone;
    Check(not Engine.RunTests(Json, ErrorText, Aborted) and (Aborted = gaInstructionLimit),
      'the suites should meet the instruction limit: ' + ErrorText);
    Engine.EndTests;
    Engine.MaxInstructions := 0;
    RunResult := Engine.Run(ADir + 'tests-check.mjs',
      'const m = await import("./tests-loop.mjs"); m.value + " runs=" + globalThis.testsRuns;');
    Expect('a module the suites'' abort cut short', 'tests runs=2');
  finally
    Engine.Free;
  end;

  { repeated aborts of a module that allocates: what each aborted evaluation made is released, whether the module the
    abort ended made it, a cycle member that finished before its root went did, or a deferred namespace held its cells }
  WriteModule(ADir + 'retained.mjs', 'export const big = Array.from({ length: 20000 }, (_, i) => ({ i, s: "x" + i })); ' +
    'while (true) {}');
  CheckRepeatedAborts('an aborted module''s exports', ADir, 'import "./retained.mjs";');
  WriteModule(ADir + 'retained-root.mjs', 'import "./retained-member.mjs"; await Promise.resolve(); while (true) {}');
  WriteModule(ADir + 'retained-member.mjs', 'import "./retained-root.mjs"; ' +
    'export const big = Array.from({ length: 20000 }, (_, i) => ({ i, s: "x" + i }));');
  CheckRepeatedAborts('a finished cycle member''s exports', ADir, 'import "./retained-root.mjs";');
  WriteModule(ADir + 'retained-deferred.mjs', 'export const big = Array.from({ length: 20000 }, (_, i) => ({ i, s: "x" + i })); ' +
    'while (true) {}');
  CheckRepeatedAborts('a deferred namespace''s exports', ADir,
    'globalThis.held = await import.defer("./retained-deferred.mjs"); globalThis.held.big;');
  WriteModule(ADir + 'retained-meta.mjs', 'import.meta.keep = Array.from({ length: 20000 }, (_, i) => ({ i, s: "x" + i })); ' +
    'while (true) {}');
  CheckRepeatedAborts('what an aborted module put on import.meta', ADir, 'import "./retained-meta.mjs";');

  { a thrown value the aborted run caught: the module that threw loads again, and its error is not kept }
  WriteModule(ADir + 'retained-throw.mjs', 'throw Array.from({ length: 20000 }, (_, i) => ({ i, s: "x" + i }));');
  CheckRepeatedAborts('what a module threw before the abort', ADir,
    'try { await import("./retained-throw.mjs"); } catch {} while (true) {}');

  { recovery after an abort takes time in proportion to the module's code, however deeply its classes nest their
    field initializers (each initializer is both a function of its class's parent and the constructor's) }
  Nested := 'class C0 { f = 0 }';
  for I := 1 to 32 do Nested := 'class C' + IntToStr(I) + ' { f = ' + Nested + ' }';
  WriteModule(ADir + 'nested-fields.mjs', 'globalThis.nested = ' + Nested + '; while (true) {}');
  Engine := NewWhileEngine(ADir);
  try
    Engine.MaxInstructions := 100000;
    Started := GetTickCount64;
    RunResult := Engine.Run(ADir + 'nested-fields-entry.mjs', 'import "./nested-fields.mjs";');
    Elapsed := GetTickCount64 - Started;
    WriteLn('nested field initializers: run and recovery took ', Elapsed, ' ms');
    Check(RunResult.Aborted = gaInstructionLimit, 'the nested classes'' module should meet the instruction limit: ' +
      RunResult.ErrorMessage);
    Check(Elapsed < 5000, 'recovering nested field initializers took ' + IntToStr(Elapsed) + ' ms');
  finally
    Engine.Free;
  end;

  { a function the aborted module let out still reads the same import.meta object afterwards }
  WriteModule(ADir + 'meta-escape.mjs', 'import.meta.tag = "kept"; globalThis.readMeta = () => import.meta.tag; ' +
    'while (true) {}');
  Engine := NewWhileEngine(ADir);
  try
    Engine.MaxInstructions := 100000;
    RunResult := Engine.Run(ADir + 'meta-escape-entry.mjs', 'import "./meta-escape.mjs";');
    Check(RunResult.Aborted = gaInstructionLimit, 'the module should meet the instruction limit: ' +
      RunResult.ErrorMessage);
    Engine.MaxInstructions := 0;
    RunResult := Engine.Run(ADir + 'meta-escape-check.js', 'globalThis.readMeta();');
    Expect('import.meta read by a function the aborted module let out', 'kept');
  finally
    Engine.Free;
  end;
end;

procedure CheckSyncWaitTimeout;
var
  Engine: TGocciaEngine;
  RunResult: TGocciaRunResult;
begin
  Engine := TGocciaEngine.Create;
  try
    Engine.ResultForm := grfString;
    RunResult := Engine.Run('setup.js', 'globalThis.cells = new Int32Array(new SharedArrayBuffer(4));');
    Check(RunResult.Ok, 'synchronous wait fixture setup: ' + RunResult.ErrorMessage);
    Engine.TimeoutMs := 100;
    RunResult := Engine.Run('wait.js', 'Atomics.wait(cells, 0, 0);');
    Check(RunResult.Aborted = gaTimeout, 'a synchronous wait should respect the run deadline');
    Engine.TimeoutMs := 0;
    RunResult := Engine.Run('notify.js', 'Atomics.notify(cells, 0);');
    Check(RunResult.Ok and (RunResult.ResultText = '0'), 'timeout should unregister the synchronous waiter');
  finally
    Engine.Free;
  end;
end;

procedure CheckAsyncWaitTimeout;
var
  Engine: TGocciaEngine;
  RunResult: TGocciaRunResult;
  StartWait, Ignored: TValue;
  StartedAt: QWord;
begin
  Engine := TGocciaEngine.Create;
  try
    RunResult := Engine.Run('setup.js',
      'globalThis.cells = new Int32Array(new SharedArrayBuffer(4));' +
      'globalThis.startWait = () => Atomics.waitAsync(cells, 0, 0, 5000);');
    Check(RunResult.Ok, 'wait fixture setup: ' + RunResult.ErrorMessage);
    Check(GetV(GlobalObj, AtomOf('startWait'), StartWait), 'could not read wait fixture');
    Check(CallValue(StartWait, VUndefined, nil, 0, Ignored), 'could not start an async wait');
    Check(AsyncWaitsPending, 'setup should have a pending wait');
    Engine.TimeoutMs := 100;
    StartedAt := GetTickCount64;
    RunResult := Engine.Run('idle.js', '0;');
    Check(RunResult.Aborted = gaTimeout, 'an asynchronous wait should respect the run deadline');
    Check(GetTickCount64 - StartedAt < 3000, 'the run should stop before the wait expires');
    Check(not AsyncWaitsPending, 'timeout should remove the pending wait');
    Engine.TimeoutMs := 0;
    Engine.ResultForm := grfString;
    RunResult := Engine.Run('notify.js', 'Atomics.notify(cells, 0);');
    Check(RunResult.Ok and (RunResult.ResultText = '0'), 'timeout should unregister the waiter');
  finally
    Engine.Free;
  end;
end;

procedure CheckFinalizationAbort;
var
  Engine: TGocciaEngine;
  RunResult: TGocciaRunResult;
  RegisterTarget, Ignored: TValue;
  ErrorText: UnicodeString;
begin
  Engine := TGocciaEngine.Create;
  try
    if not Engine.PrepareHost(ErrorText) then Check(False, 'finalization host setup: ' + ErrorText);
    DefineNative(GlobalObj, 'stopRun', @StopRun, 0);
    DefineNative(GlobalObj, 'countCallback', @CountCallback, 0);
    RunResult := Engine.Run('setup.js',
      'globalThis.registry = new FinalizationRegistry(countCallback);' +
      'globalThis.registerTarget = () => {' +
      '  let target = {};' +
      '  const held = {};' +
      '  registry.register(target, held);' +
      '  globalThis.heldRef = new WeakRef(held);' +
      '  target = undefined;' +
      '};');
    Check(RunResult.Ok, 'finalization fixture setup: ' + RunResult.ErrorMessage);
    Check(GetV(GlobalObj, AtomOf('registerTarget'), RegisterTarget), 'could not read finalization fixture');
    Check(CallValue(RegisterTarget, VUndefined, nil, 0, Ignored), 'could not register weak target');
    CollectMinor;
    CollectMajor;
    Check(WeakCleanupPending, 'setup should queue finalization work');
    CallbackCount := 0;
    RunResult := Engine.Run('stop.js', 'stopRun();');
    Check(RunResult.Aborted = gaHostAbort, 'finalization fixture should abort');
    Check(not WeakCleanupPending, 'abort should discard finalization work');
    CollectMinor;
    CollectMajor;
    Engine.ResultForm := grfString;
    RunResult := Engine.Run('next.js', 'heldRef.deref() === undefined;');
    Check(RunResult.Ok and (CallbackCount = 0), 'aborted finalization must not run later');
    Check(RunResult.ResultText = 'true', 'a discarded registration should release its held value');
  finally
    Engine.Free;
  end;
end;

procedure CheckFetchAbort(const AURL: UnicodeString);
var
  Engine: TGocciaEngine;
  RunResult: TGocciaRunResult;
  StartFetch, Request, Argument, Ignored: TValue;
  ErrorText: UnicodeString;
begin
  Engine := TGocciaEngine.Create;
  try
    Engine.Capabilities := TGocciaCapabilities.None.Allow(gcNet, '127.0.0.1');
    if not Engine.PrepareHost(ErrorText) then Check(False, 'fetch host setup: ' + ErrorText);
    DefineNative(GlobalObj, 'stopRun', @StopRun, 0);
    RunResult := Engine.Run('setup.js',
      'globalThis.controller = new AbortController();' +
      'globalThis.startFetch = (url) => fetch(url, { signal: controller.signal });');
    Check(RunResult.Ok, 'fetch fixture setup: ' + RunResult.ErrorMessage);
    Check(GetV(GlobalObj, AtomOf('startFetch'), StartFetch), 'could not read fetch fixture');
    PushRoot(StartFetch);
    Argument := StrFromUnicode(AURL);
    Check(CallValue(RootAt(TempTop - 1), VUndefined, @Argument, 1, Request), 'could not start a fetch');
    PopRoots(1);
    PushRoot(Request);
    try
      Check(FetchPending, 'setup should have a fetch completion pending');
      RunResult := Engine.Run('stop.js', 'stopRun();');
      Check(RunResult.Aborted = gaHostAbort, 'fetch fixture should abort');
      Check(not FetchPending, 'abort should drop the pending fetch completion');
      RunResult := Engine.Run('next.js', 'controller.abort();');
      Check(RunResult.Ok and (PromiseStatus(RootAt(TempTop - 1), Ignored) = 0),
        'the old fetch promise should stay pending');
    finally
      PopRoots(1);
    end;
  finally
    Engine.Free;
  end;
end;

{ an aborted run drops the fetch tasks it left (a data: URL's response, ADR 0284): the engine's next run does not
  deliver the response, and the old promise stays pending }
procedure CheckFetchTaskAbort;
var
  Engine: TGocciaEngine;
  RunResult: TGocciaRunResult;
  StartFetch, Request, Ignored: TValue;
  ErrorText: UnicodeString;
begin
  Engine := TGocciaEngine.Create;
  try
    Engine.Capabilities := TGocciaCapabilities.None;
    if not Engine.PrepareHost(ErrorText) then Check(False, 'fetch host setup: ' + ErrorText);
    DefineNative(GlobalObj, 'stopRun', @StopRun, 0);
    RunResult := Engine.Run('setup.js', 'globalThis.startFetch = () => fetch("data:,a");');
    Check(RunResult.Ok, 'fetch task fixture setup: ' + RunResult.ErrorMessage);
    Check(GetV(GlobalObj, AtomOf('startFetch'), StartFetch), 'could not read the fetch task fixture');
    PushRoot(StartFetch);
    Check(CallValue(RootAt(TempTop - 1), VUndefined, nil, 0, Request), 'could not start a data: fetch');
    PopRoots(1);
    PushRoot(Request);
    try
      Check(FetchTaskPending, 'setup should have a fetch task waiting');
      RunResult := Engine.Run('stop.js', 'stopRun();');
      Check(RunResult.Aborted = gaHostAbort, 'fetch task fixture should abort');
      Check(not FetchTaskPending, 'abort should drop the waiting fetch task');
      RunResult := Engine.Run('next.js', 'undefined;');
      Check(RunResult.Ok and (PromiseStatus(RootAt(TempTop - 1), Ignored) = 0),
        'the old data: fetch promise should stay pending');
    finally
      PopRoots(1);
    end;
  finally
    Engine.Free;
  end;
end;

{ an aborted run drops the requests still waiting for a worker as well as the running ones, and the engine's next
  run gets its slots: its own request is answered }
procedure CheckFetchQueueAbort(const AURL: UnicodeString);
var
  Engine: TGocciaEngine;
  RunResult: TGocciaRunResult;
  StartFetches, Argument, Status, Waiting, Element, Ignored: TValue;
  ErrorText: UnicodeString;
  I: Integer;
begin
  Engine := TGocciaEngine.Create;
  try
    Engine.Capabilities := TGocciaCapabilities.None.Allow(gcNet, '127.0.0.1');
    if not Engine.PrepareHost(ErrorText) then Check(False, 'fetch host setup: ' + ErrorText);
    DefineNative(GlobalObj, 'stopRun', @StopRun, 0);
    RunResult := Engine.Run('setup.js',
      'globalThis.startFetches = (url) => { globalThis.waiting = Array.from({ length: 40 }, () => fetch(url)); };');
    Check(RunResult.Ok, 'fetch queue fixture setup: ' + RunResult.ErrorMessage);
    Check(GetV(GlobalObj, AtomOf('startFetches'), StartFetches), 'could not read fetch queue fixture');
    PushRoot(StartFetches);
    Argument := StrFromUnicode(AURL);
    Check(CallValue(RootAt(TempTop - 1), VUndefined, @Argument, 1, Status), 'could not start the fetches');
    PopRoots(1);
    Check(FetchPending, 'setup should have fetches pending');
    RunResult := Engine.Run('stop.js', 'stopRun();');
    Check(RunResult.Aborted = gaHostAbort, 'fetch queue fixture should abort');
    Check(not FetchPending, 'abort should drop the running and the waiting fetches');
    { none was refused for want of a worker: the dropped requests' promises stay pending }
    Check(GetV(GlobalObj, AtomOf('waiting'), Waiting), 'could not read the waiting fetches');
    PushRoot(Waiting);
    try
      for I := 0 to 39 do
      begin
        Check(GetElemV(RootAt(TempTop - 1), MkInt(I), Element), 'could not read a waiting fetch');
        Check(PromiseStatus(Element, Ignored) = 0, 'every dropped fetch promise should stay pending');
      end;
    finally
      PopRoots(1);
    end;
    Argument := StrFromUnicode(AURL);
    PushRoot(Argument);
    Check(SetV(GlobalObj, AtomOf('nextURL'), RootAt(TempTop - 1)), 'could not set the next URL');
    PopRoots(1);
    RunResult := Engine.Run('next.js',
      'globalThis.status = 0; fetch(nextURL).then((r) => { globalThis.status = r.status; });');
    Check(RunResult.Ok, 'the next run should fetch: ' + RunResult.ErrorMessage);
    Check(GetV(GlobalObj, AtomOf('status'), Status) and IsNumber(Status) and (NumOf(Status) = 200),
      'the next run''s request should be answered after the aborted run''s queue was dropped');
  finally
    Engine.Free;
  end;
end;

{ the URL global name set to AURL for the engine's next run }
procedure SetGlobalURL(const AName, AURL: UnicodeString);
var Value: TValue;
begin
  Value := StrFromUnicode(AURL);
  PushRoot(Value);
  Check(SetV(GlobalObj, AtomOf(AName), RootAt(TempTop - 1)), 'could not set ' + AName);
  PopRoots(1);
end;

{ the global status is the 200 a run's request to okURL settled with }
procedure CheckAnswered(const AMessage: string);
var Status: TValue;
begin
  Check(GetV(GlobalObj, AtomOf('status'), Status) and IsNumber(Status) and (NumOf(Status) = 200), AMessage);
end;

const
  { requests that hold every one of the thread's worker slots }
  FETCH_WORKER_SLOTS = 16;
  { an aborted request's worker stops within one network poll (50 ms): the next request is answered well within
    this, where before it waited for the hung requests' sockets, which never return }
  PROMPT_ANSWER_MS = 2000;
  NEXT_RUN_TIMEOUT_MS = 5000;

{ a run that ends at its instruction limit with every worker slot taken by a request to a server that never answers:
  its requests are dropped and their workers stop, so the engine's next run gets the slots at once (#2216) }
procedure CheckFetchRunAbortFreesSlots(const AHangURL, AOkURL: UnicodeString);
var
  Engine: TGocciaEngine;
  RunResult: TGocciaRunResult;
  ErrorText: UnicodeString;
  Profile: TLangProfile;
  StartedAt: QWord;
begin
  Engine := TGocciaEngine.Create;
  try
    Engine.Capabilities := TGocciaCapabilities.None.Allow(gcNet, '127.0.0.1');
    Profile := Engine.Profile;
    Profile.WhileLoop := True;
    Engine.Profile := Profile;
    if not Engine.PrepareHost(ErrorText) then Check(False, 'fetch host setup: ' + ErrorText);
    SetGlobalURL('hangURL', AHangURL);
    SetGlobalURL('okURL', AOkURL);
    Engine.MaxInstructions := 500000;
    RunResult := Engine.Run('hang.js',
      'let i = 0; while (i < ' + IntToStr(FETCH_WORKER_SLOTS) + ') { fetch(hangURL).catch(() => {}); i++; } ' +
      'while (true) {}');
    Check(RunResult.Aborted = gaInstructionLimit, 'the hung run should end at its instruction limit: ' +
      RunResult.ErrorMessage);
    Check(not FetchPending, 'the instruction limit should drop the hung requests');
    Engine.MaxInstructions := 0;
    Engine.TimeoutMs := NEXT_RUN_TIMEOUT_MS;
    StartedAt := GetTickCount64;
    RunResult := Engine.Run('next.js',
      'globalThis.status = 0; fetch(okURL).then((r) => { globalThis.status = r.status; });');
    Check(RunResult.Ok, 'the next run''s request should not wait for the aborted run''s hung requests: ' +
      RunResult.ErrorMessage);
    CheckAnswered('the next run''s request should be answered');
    Check(GetTickCount64 - StartedAt < PROMPT_ANSWER_MS, 'the next run''s request should be answered promptly, not ' +
      'after ' + IntToStr(GetTickCount64 - StartedAt) + ' ms');
  finally
    Engine.Free;
  end;
end;

{ every worker slot taken by a request to a server that never answers, each aborted through its own
  AbortController: the aborted requests' workers stop, so a request made after them starts and is answered at once
  (#2216) }
procedure CheckFetchControllerAbortFreesSlots(const AHangURL, AOkURL: UnicodeString);
var
  Engine: TGocciaEngine;
  RunResult: TGocciaRunResult;
  ErrorText: UnicodeString;
  StartedAt: QWord;
begin
  Engine := TGocciaEngine.Create;
  try
    Engine.Capabilities := TGocciaCapabilities.None.Allow(gcNet, '127.0.0.1');
    if not Engine.PrepareHost(ErrorText) then Check(False, 'fetch host setup: ' + ErrorText);
    SetGlobalURL('hangURL', AHangURL);
    SetGlobalURL('okURL', AOkURL);
    Engine.TimeoutMs := NEXT_RUN_TIMEOUT_MS;
    StartedAt := GetTickCount64;
    RunResult := Engine.Run('controllers.js',
      'globalThis.status = 0;' +
      'const controllers = Array.from({ length: ' + IntToStr(FETCH_WORKER_SLOTS + 4) + ' }, () => new AbortController());' +
      'const hung = controllers.map((c) => fetch(hangURL, { signal: c.signal }).catch((e) => e.name));' +
      'controllers.forEach((c) => c.abort());' +
      'Promise.all(hung).then((names) => {' +
      '  if (!names.every((n) => n === "AbortError")) throw new Error("not aborted: " + names);' +
      '  return fetch(okURL);' +
      '}).then((r) => { globalThis.status = r.status; });');
    Check(RunResult.Ok, 'the request after the aborted ones should not wait for their workers: ' +
      RunResult.ErrorMessage);
    CheckAnswered('the request after the aborted ones should be answered');
    Check(GetTickCount64 - StartedAt < PROMPT_ANSWER_MS, 'the request after the aborted ones should be answered ' +
      'promptly, not after ' + IntToStr(GetTickCount64 - StartedAt) + ' ms');
  finally
    Engine.Free;
  end;
end;

begin
  try
    CheckAbort(gaHostAbort);
    CheckAbort(gaInstructionLimit, True);
    CheckAbort(gaTimeout);
    CheckAbort(gaMemoryLimit);
    CheckSyncWaitTimeout;
    CheckAsyncWaitTimeout;
    CheckFinalizationAbort;
    CheckFetchTaskAbort;
    CheckFailedRun('a script that throws', 'thrown.js',
      'Promise.resolve().then(() => log.push("job")); setTimeout(() => log.push("timer"), 0);' +
      'throw new Error("boom");', 'Error: boom');
    CheckFailedRun('a module that throws', 'thrown.mjs',
      'Promise.resolve().then(() => log.push("job")); setTimeout(() => log.push("timer"), 0);' +
      'throw new Error("boom");', 'Error: boom');
    CheckFailedRun('a microtask that throws', 'microtask-throws.js',
      'queueMicrotask(() => { Promise.resolve().then(() => log.push("job")); setTimeout(() => log.push("timer"), 0);' +
      'throw new Error("from a microtask"); });', 'Error: from a microtask', False);
    CheckFailedRun('a timer callback that throws', 'timer-throws.js',
      'setTimeout(() => { Promise.resolve().then(() => log.push("job")); setTimeout(() => log.push("timer"), 0);' +
      'throw new Error("from a timer"); }, 0);', 'Error: from a timer', False);
    CheckTimerThrow;
    CheckTimerThrowAfterTestHost;
    CheckAbortMessage('a limit met in the entry', 'entry.js', 'while (true) {}');
    CheckAbortMessage('a limit met in a timer', 'timer.js', 'setTimeout(() => { while (true) {} }, 0);');
    CheckAbortMessage('a limit met in a promise job', 'job.js', 'Promise.resolve().then(() => { while (true) {} });');
    CheckAbortMessage('a limit met after a top-level await', 'tla.mjs', 'await Promise.resolve(); while (true) {}');
    CheckModuleRecords(IncludeTrailingPathDelimiter(ExtractFilePath(ExpandFileName(ParamStr(0)))));
    CheckAbortedModulesRecover(IncludeTrailingPathDelimiter(ExtractFilePath(ExpandFileName(ParamStr(0)))));
    CheckHostEnvironmentAbort(IncludeTrailingPathDelimiter(ExtractFilePath(ExpandFileName(ParamStr(0)))));
    CheckGlobalsModuleFailure(IncludeTrailingPathDelimiter(ExtractFilePath(ExpandFileName(ParamStr(0)))));
    if ParamCount >= 1 then
    begin
      CheckFetchAbort(ParamStr(1));
      CheckFetchQueueAbort(ParamStr(1));
    end;
    if ParamCount >= 2 then
    begin
      CheckFetchRunAbortFreesSlots(ParamStr(2), ParamStr(1));
      CheckFetchControllerAbortFreesSlots(ParamStr(2), ParamStr(1));
    end;
    WriteLn('Aborted run tests passed');
  except
    on Error: Exception do
    begin
      WriteLn(StdErr, Error.Message);
      Halt(1);
    end;
  end;
end.
