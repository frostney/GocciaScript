program ModuleOnlyVitestTest;

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  SysUtils,

  Goccia.Embed,
  Goccia.HostAPI;

const
  UnresolvedVitest = 'Cannot resolve bare module specifier "vitest"';
  { every name the test runner installs as a global; an import of vitest must publish none of them }
  NoTestGlobals = '["describe", "test", "it", "expect", "mock", "spyOn", "beforeAll", "beforeEach", "afterEach",' +
    ' "afterAll", "onTestFinished", "onTestFailed", "runTests", "__gocciaTest262Describe", "__gocciaTest262Test", "vi"]' +
    '.every(name => globalThis[name] === undefined)';

procedure Check(const ACondition: Boolean; const AMessage: UnicodeString);
begin
  if not ACondition then raise Exception.Create(AMessage);
end;

{ vitest stays unresolvable, with the resolver's own diagnostic, unless the embedder opts in with timers on }
procedure CheckUnresolved(const AConfigJson: UnicodeString; const AExposeTimers, ABare: Boolean;
  const AWhat: UnicodeString);
var
  Engine: TGocciaEngine;
  RunResult: TGocciaRunResult;
begin
  Engine := TGocciaEngine.Create;
  try
    if AConfigJson <> '' then Engine.ConfigJson := AConfigJson;
    Engine.ExposeTimers := AExposeTimers;
    Engine.Bare := ABare;
    RunResult := Engine.Run('vitest-unresolved.mjs', 'import "vitest";');
    Check(not RunResult.Ok and (Pos(UnresolvedVitest, RunResult.ErrorMessage) > 0),
      AWhat + ': ' + RunResult.ErrorMessage);
  finally
    Engine.Free;
  end;
end;

procedure CheckOptIn;
const
  Source = 'import { describe, expect, test, vi } from "vitest";' +
    'import { runTests } from "goccia:test";' +
    'describe("embedded", () => {' +
    '  test("async assertion", async () => expect(await Promise.resolve(42)).toBe(42));' +
    '  test("failed assertion", () => expect(1).toBe(2));' +
    '});' +
    { vi.mock and vi.unmock give the hoisting reason; the other members keep their own, after the host's note }
    'const refused = (member, reason) => { try { vi[member]("./dep.mjs"); return false; }' +
    '  catch (e) { return e.message.includes("vi." + member + " ") && e.message.includes(reason) &&' +
    '    (member === "mock" || member === "unmock" || e.message.includes("This host applies no module mocks")); } };' +
    'const summary = runTests({ showTestResults: false });' +
    'summary.passed === 1 && summary.failed === 1 && summary.totalRunTests === 2 &&' +
    '  summary.failedTests[0].includes("failed assertion") && ' +
    '  refused("mock", "this host does not") && refused("unmock", "this host does not") &&' +
    '  refused("doMock", "module-cache eviction") && refused("doUnmock", "module-cache eviction") &&' +
    '  refused("resetModules", "module-cache eviction") && refused("importActual", "real module is not") &&' +
    '  refused("importMock", "real module is not") && refused("hoisted", "own module scope") && ' +
    NoTestGlobals + ';';
var
  Engine: TGocciaEngine;
  RunResult: TGocciaRunResult;
begin
  Engine := TGocciaEngine.Create;
  try
    Engine.ConfigJson := '{"vitest-compat": "true"}';
    Engine.ResultForm := grfString;
    RunResult := Engine.Run('vitest-opt-in.mjs', Source);
    Check(RunResult.Ok and (RunResult.ResultText = 'true'),
      'expected a synchronous test report, refused module mocks and no test globals: ' + RunResult.ResultText +
      RunResult.ErrorMessage);
  finally
    Engine.Free;
  end;
end;

{ the shim is a prelude: a script that changed the built-ins before the first import of vitest gets the same shim, and
  its members go on using what the engine had }
procedure CheckChangedBuiltins;
const
  Changes = 'const broken = () => { throw new Error("a changed built-in ran"); };' +
    'const own = { push: Array.prototype.push, iterator: Array.prototype[Symbol.iterator], apply: Reflect.apply,' +
    '  define: Object.defineProperty, describe: Object.getOwnPropertyDescriptor, has: Object.prototype.hasOwnProperty,' +
    '  time: Date.prototype.getTime, Date, Error, String };' +
    'Array.prototype.push = broken; Array.prototype[Symbol.iterator] = broken; Reflect.apply = broken;' +
    'Object.defineProperty = broken; Object.getOwnPropertyDescriptor = broken;' +
    'Object.prototype.hasOwnProperty = broken; Date.prototype.getTime = broken;' +
    'globalThis.Date = broken; globalThis.Error = broken; globalThis.String = broken;' +
    'globalThis.process = { env: { SET: "before" } };';
  Source = 'const { vi } = await import("vitest");' +
    'const target = { twice: (n) => 2 * n };' +
    'const fn = vi.fn((n) => n + 1);' +
    'const spy = vi.spyOn(target, "twice");' +
    'const seen = [fn(1), target.twice(4), fn.mock.calls.length, spy.mock.calls.length];' +
    'vi.clearAllMocks(); seen[4] = fn.mock.calls.length; seen[5] = spy.mock.calls.length;' +
    'vi.stubEnv("SET", 7); seen[6] = process.env.SET; vi.unstubAllEnvs(); seen[7] = process.env.SET;' +
    'vi.stubGlobal("added", 1); seen[8] = added; vi.unstubAllGlobals(); seen[9] = "added" in globalThis;' +
    'vi.useFakeTimers({ now: 5 }); seen[10] = own.time.call(vi.getMockedSystemTime()); vi.useRealTimers();' +
    'vi.restoreAllMocks(); seen[11] = target.twice(5);' +
    'try { vi.resetModules(); } catch (e) { seen[12] = e instanceof own.Error; }' +
    'Array.prototype.push = own.push; Array.prototype[Symbol.iterator] = own.iterator; Reflect.apply = own.apply;' +
    'Object.defineProperty = own.define; Object.getOwnPropertyDescriptor = own.describe;' +
    'globalThis.Date = own.Date; globalThis.Error = own.Error; globalThis.String = own.String;' +
    'Object.prototype.hasOwnProperty = own.has; Date.prototype.getTime = own.time;' +
    'JSON.stringify(seen);';
  Expected = '[2,8,1,1,0,0,"7","before",1,false,5,10,true]';
var
  Engine: TGocciaEngine;
  RunResult: TGocciaRunResult;
begin
  Engine := TGocciaEngine.Create;
  try
    Engine.ConfigJson := '{"vitest-compat": "true"}';
    Engine.ResultForm := grfString;
    RunResult := Engine.Run('vitest-changed-builtins.mjs', Changes + Source);
    Check(RunResult.Ok and (RunResult.ResultText = Expected),
      'the shim read a built-in the script had changed: ' + RunResult.ResultText + RunResult.ErrorMessage);
  finally
    Engine.Free;
  end;
end;

{ a TestMode host that has not called InstallTestingAPI: the import says what is missing }
procedure CheckTestModeWithoutTestingAPI;
var
  Engine: TGocciaEngine;
  RunResult: TGocciaRunResult;
begin
  Engine := TGocciaEngine.Create;
  try
    Engine.TestMode := True;
    RunResult := Engine.Run('vitest-no-testing-api.mjs', 'import "vitest";');
    Check(not RunResult.Ok and (Pos('vitest needs goccia:test', RunResult.ErrorMessage) > 0),
      'vitest without the testing API: ' + RunResult.ErrorMessage);
  finally
    Engine.Free;
  end;
end;

{ TestMode with the opt-in keeps the test host's shim, whose vi.mock is a hoisted directive, not a refusal }
procedure CheckTestModeKeepsRunnerShim;
var
  Engine: TGocciaEngine;
  RunResult: TGocciaRunResult;
  ErrorText: UnicodeString;
begin
  Engine := TGocciaEngine.Create;
  try
    Engine.TestMode := True;
    Engine.ConfigJson := '{"vitest-compat": "true"}';
    Engine.ResultForm := grfString;
    Check(Engine.PrepareHost(ErrorText) and InstallTestingAPI(ErrorText), ErrorText);
    RunResult := Engine.Run('vitest-test-mode.mjs',
      'import { vi } from "vitest"; String(vi.mock("./dep.mjs", () => ({})));');
    Check(RunResult.Ok and (RunResult.ResultText = 'undefined'),
      'TestMode lost the hoisted vi.mock: ' + RunResult.ResultText + RunResult.ErrorMessage);
  finally
    Engine.EndTests;
    Engine.Free;
  end;
end;

begin
  CheckUnresolved('', True, False, 'Vitest was installed by default');
  CheckUnresolved('{"vitest-compat": "true"}', False, False, 'Vitest was installed without timers');
  CheckUnresolved('{"vitest-compat": "true"}', True, True, 'Vitest was installed on a bare host');
  CheckOptIn;
  CheckChangedBuiltins;
  CheckTestModeWithoutTestingAPI;
  CheckTestModeKeepsRunnerShim;
  WriteLn('Embedded module-only Vitest: passed');
end.
