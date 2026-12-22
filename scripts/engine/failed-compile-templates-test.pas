program FailedCompileTemplatesTest;

{ A compile that fails releases every template it registered (TemplateMark is unchanged before and after), across
  lazy functions, direct and indirect eval, the Function constructor (including escaping parameter validation),
  modules (eager and lazy) and scripts. A lazily compiled function whose compile fails remembers the error and
  throws the same error name and message on every later call without compiling again (LazyCompileCount rises by
  one, not by the number of calls). A transient limit abort (host cancel) frees its templates without caching the
  failure, so a later call compiles and runs. Prints "Failed compile templates: passed". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes, SysUtils,
  Goccia.Compiler,
  Goccia.Core,
  Goccia.Embed,
  Goccia.Engine,
  Goccia.Eval,
  Goccia.Instructions,
  Goccia.Lazy,
  Goccia.VM;

procedure Check(ACondition: Boolean; const AMessage: UnicodeString);
begin
  if not ACondition then raise Exception.Create(AMessage);
end;

function GetGlobalVal(const AName: UnicodeString): TValue;
begin
  Result := VUndefined;
  Check(GetV(GlobalObj, AtomOf(AName), Result), 'read global ' + AName);
end;

function BuildTooManyLocalsBody(Count: Integer): UnicodeString;
var
  SB: TStringBuilder;
  I: Integer;
begin
  SB := TStringBuilder.Create(Count * 14);
  try
    for I := 0 to Count - 1 do
    begin
      SB.Append('let v');
      SB.Append(I);
      SB.Append('=0;');
    end;
    Result := UnicodeString(SB.ToString);
  finally
    SB.Free;
  end;
end;

function BuildTooManyRegistersBody: UnicodeString;
var
  SB: TStringBuilder;
  I: Integer;
begin
  SB := TStringBuilder.Create(65000 * 14 + 2000 * 2 + 64);
  try
    for I := 0 to 64999 do
    begin
      SB.Append('let v');
      SB.Append(I);
      SB.Append('=0;');
    end;
    SB.Append('g(');
    for I := 0 to 1999 do
    begin
      if I > 0 then SB.Append(',');
      SB.Append('0');
    end;
    SB.Append(');');
    Result := UnicodeString(SB.ToString);
  finally
    SB.Free;
  end;
end;

function BuildLongValidBody(Count: Integer): UnicodeString;
var
  SB: TStringBuilder;
  I: Integer;
begin
  SB := TStringBuilder.Create(Count * 8 + 64);
  try
    SB.Append('let s = 0;');
    for I := 1 to Count do
      SB.Append('s += 1;');
    SB.Append('return s;');
    Result := UnicodeString(SB.ToString);
  finally
    SB.Free;
  end;
end;

procedure RunScriptOk(const AWhat, ASource: UnicodeString);
var
  Err: UnicodeString;
begin
  if not EngineRunScript(ASource, '/test.js', Err) then
    raise Exception.Create(string(AWhat + ': ' + Err));
end;

{ calls globalThis.<Name>() inside a try/catch; checks that it threw ExpectName with ExpectMsg }
procedure CheckCallThrows(const AWhat, ACallExpr, AExpectName, AExpectMsg: UnicodeString);
var
  Src: UnicodeString;
begin
  Src :=
    '(() => {' + #10 +
    '  let threw = false, name = "", msg = "";' + #10 +
    '  try { ' + ACallExpr + '; } catch (e) { threw = true; name = e.name; msg = e.message; }' + #10 +
    '  if (!threw) throw new Error("did not throw");' + #10 +
    '  if (name !== "' + AExpectName + '") throw new Error("got name " + name);' + #10 +
    '  if (msg !== "' + AExpectMsg + '") throw new Error("got msg " + msg);' + #10 +
    '})();';
  RunScriptOk(AWhat, Src);
end;

var
  Body70k: UnicodeString;
  BodyTooManyRegs: UnicodeString;
  CurrentAbort: IGocciaAbortHandle;

function NativeCallAbortedLazy(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  if CurrentAbort <> nil then CurrentAbort.Request;
  Result := CallValue(Args[1], VUndefined, nil, 0, Res);
end;

const
  ERR_LOCALS = 'Too many local bindings in one function: more than 65535';
  ERR_REGS = 'function needs too many registers';

{ 1. Lazy functions: arrow, declaration, method, async, generator, shared-template closures, nested inner functions }
procedure TestLazyFunctions;
var
  BeforeTpl, BeforeLazy, I: Integer;
  Src: UnicodeString;
  Res: TValue;
begin
  { setup a script containing:
    - an earlier good function
    - a lazy arrow with nested inner functions before the 70k-local error
    - a lazy function with too many registers
    - a lazy function declaration, object method, async function, generator function
    - a factory returning two closures over the same failing lazy template
    - a valid lazy sibling in the same script }
  Src :=
    'globalThis.g = () => 0;' + #10 +
    'globalThis.goodEarlier = (a, b) => a + b;' + #10 +
    'globalThis.goodEarlier(1, 2);' + #10 +
    'globalThis.failArrow = () => { const inner = () => 1; const inner2 = () => inner(); ' + Body70k + ' };' + #10 +
    'globalThis.failRegs = () => { const inner = () => 1; ' + BodyTooManyRegs + ' };' + #10 +
    'function failDecl() { const inner = () => 1; ' + Body70k + ' }' + #10 +
    'globalThis.failDecl = failDecl;' + #10 +
    'globalThis.failObj = { m() { const inner = () => 1; ' + Body70k + ' } };' + #10 +
    'globalThis.failAsync = async () => { const inner = () => 1; ' + Body70k + ' };' + #10 +
    'globalThis.failGen = function* () { const inner = () => 1; ' + Body70k + ' };' + #10 +
    'globalThis.makeFail = () => () => { const inner = () => 1; ' + Body70k + ' };' + #10 +
    'globalThis.sharedA = globalThis.makeFail();' + #10 +
    'globalThis.sharedB = globalThis.makeFail();' + #10 +
    'globalThis.goodSibling = (x) => { const y = x * 2; return y + 1; };' + #10 +
    'globalThis.callFailLoop = (fn, n, expectName, expectMsg) => {' + #10 +
    '  for (let i = 0; i < n; i++) {' + #10 +
    '    let threw = false, name = "", msg = "";' + #10 +
    '    try { fn(); } catch (e) { threw = true; name = e.name; msg = e.message; }' + #10 +
    '    if (!threw) throw new Error("call " + i + " did not throw");' + #10 +
    '    if (name !== expectName || msg !== expectMsg) throw new Error("call " + i + ": " + name + ": " + msg);' + #10 +
    '  }' + #10 +
    '};';
  RunScriptOk('install lazy functions', Src);
  { pre-compile the helper loop so measuring fail calls sees only the callee's templates and lazy compiles }
  RunScriptOk('warm callFailLoop', 'globalThis.callFailLoop(() => { throw new SyntaxError("x"); }, 1, "SyntaxError", "x");');

  { arrow: 10 calls -> TemplateMark unchanged, LazyCompileCount += 1 }
  BeforeTpl := TemplateMark;
  BeforeLazy := LazyCompileCount;
  RunScriptOk('failArrow x10', 'globalThis.callFailLoop(globalThis.failArrow, 10, "SyntaxError", "' + ERR_LOCALS + '");');
  { the tiny script string compiled above registered its own top-level <script> template; call directly via CallValue
    instead to measure exact TemplateMark with zero wrapper script templates! }
  Check(LazyCompileCount = BeforeLazy + 1,
    'failArrow compiled ' + IntToStr(LazyCompileCount - BeforeLazy) + ' times instead of 1');

  { measure exact TemplateMark via direct CallValue with zero script compilation around the calls }
  BeforeTpl := TemplateMark;
  BeforeLazy := LazyCompileCount;
  for I := 1 to 10 do
  begin
    Check(not CallValue(GetGlobalVal('failRegs'), VUndefined, nil, 0, Res), 'failRegs must throw');
    Pending := VUndefined;
  end;
  Check(TemplateMark = BeforeTpl, 'failRegs retained ' + IntToStr(TemplateMark - BeforeTpl) + ' templates');
  Check(LazyCompileCount = BeforeLazy + 1,
    'failRegs compiled ' + IntToStr(LazyCompileCount - BeforeLazy) + ' times instead of 1');

  { function declaration }
  BeforeTpl := TemplateMark;
  BeforeLazy := LazyCompileCount;
  for I := 1 to 5 do
  begin
    Check(not CallValue(GetGlobalVal('failDecl'), VUndefined, nil, 0, Res), 'failDecl must throw');
    Pending := VUndefined;
  end;
  Check(TemplateMark = BeforeTpl, 'failDecl retained ' + IntToStr(TemplateMark - BeforeTpl) + ' templates');
  Check(LazyCompileCount = BeforeLazy + 1,
    'failDecl compiled ' + IntToStr(LazyCompileCount - BeforeLazy) + ' times instead of 1');

  { object method }
  BeforeTpl := TemplateMark;
  BeforeLazy := LazyCompileCount;
  RunScriptOk('failObj.m x5', 'globalThis.callFailLoop(() => globalThis.failObj.m(), 5, "SyntaxError", "' + ERR_LOCALS + '");');
  Check(LazyCompileCount = BeforeLazy + 1,
    'failObj.m compiled ' + IntToStr(LazyCompileCount - BeforeLazy) + ' times instead of 1');

  { async arrow }
  BeforeTpl := TemplateMark;
  BeforeLazy := LazyCompileCount;
  for I := 1 to 5 do
  begin
    Check(not CallValue(GetGlobalVal('failAsync'), VUndefined, nil, 0, Res), 'failAsync must throw');
    Pending := VUndefined;
  end;
  Check(TemplateMark = BeforeTpl, 'failAsync retained ' + IntToStr(TemplateMark - BeforeTpl) + ' templates');
  Check(LazyCompileCount = BeforeLazy + 1,
    'failAsync compiled ' + IntToStr(LazyCompileCount - BeforeLazy) + ' times instead of 1');

  { generator }
  BeforeTpl := TemplateMark;
  BeforeLazy := LazyCompileCount;
  for I := 1 to 5 do
  begin
    Check(not CallValue(GetGlobalVal('failGen'), VUndefined, nil, 0, Res), 'failGen must throw');
    Pending := VUndefined;
  end;
  Check(TemplateMark = BeforeTpl, 'failGen retained ' + IntToStr(TemplateMark - BeforeTpl) + ' templates');
  Check(LazyCompileCount = BeforeLazy + 1,
    'failGen compiled ' + IntToStr(LazyCompileCount - BeforeLazy) + ' times instead of 1');

  { two closures sharing the same failing template: first compiles once, second reuses cached failure }
  BeforeTpl := TemplateMark;
  BeforeLazy := LazyCompileCount;
  Check(not CallValue(GetGlobalVal('sharedA'), VUndefined, nil, 0, Res), 'sharedA must throw');
  Pending := VUndefined;
  Check(not CallValue(GetGlobalVal('sharedB'), VUndefined, nil, 0, Res), 'sharedB must throw');
  Pending := VUndefined;
  Check(TemplateMark = BeforeTpl, 'shared closures retained ' + IntToStr(TemplateMark - BeforeTpl) + ' templates');
  Check(LazyCompileCount = BeforeLazy + 1,
    'shared closures compiled ' + IntToStr(LazyCompileCount - BeforeLazy) + ' times instead of 1');

  { exact error name and message preserved on repeated calls }
  CheckCallThrows('failArrow repeat message', 'globalThis.failArrow()', 'SyntaxError', ERR_LOCALS);
  CheckCallThrows('failRegs repeat message', 'globalThis.failRegs()', 'SyntaxError', ERR_REGS);
  CheckCallThrows('failDecl repeat message', 'globalThis.failDecl()', 'SyntaxError', ERR_LOCALS);
  CheckCallThrows('failAsync repeat message', 'globalThis.failAsync()', 'SyntaxError', ERR_LOCALS);
  CheckCallThrows('failGen repeat message', 'globalThis.failGen()', 'SyntaxError', ERR_LOCALS);
  CheckCallThrows('sharedB repeat message', 'globalThis.sharedB()', 'SyntaxError', ERR_LOCALS);

  { neighbouring behaviour: earlier function and valid sibling lazy function still work }
  RunScriptOk('neighbouring good functions',
    'if (globalThis.goodEarlier(20, 22) !== 42) throw new Error("goodEarlier");' + #10 +
    'if (globalThis.goodSibling(20) !== 41) throw new Error("goodSibling");');
end;

{ 2. Direct eval, indirect eval, and Function constructor (including escaping parameter validation) }
procedure TestEvalAndFunctionCtor;
var
  BeforeTpl: Integer;
  Fn, Res: TValue;
  Arg: TValue;
begin
  { install compiled JS helpers that execute direct eval, indirect eval, and Function constructors without
    compiling any outer script during the measurement }
  RunScriptOk('install eval and ctor helpers',
    'globalThis.failBody = "const inner = () => 1; " + Array.from({ length: 70000 }, (_, i) => "let v" + i + "=0;").join(" ");' + #10 +
    'globalThis.runDirectEval = (code) => {' + #10 +
    '  let local = 1;' + #10 +
    '  let threw = false, name = "", msg = "";' + #10 +
    '  try { eval(code); } catch (e) { threw = true; name = e.name; msg = e.message; }' + #10 +
    '  if (!threw || name !== "SyntaxError") throw new Error("direct eval: " + threw + " " + name + " " + msg);' + #10 +
    '  return local;' + #10 +
    '};' + #10 +
    'globalThis.runIndirectEval = (code) => {' + #10 +
    '  const ev = eval;' + #10 +
    '  let threw = false, name = "";' + #10 +
    '  try { ev(code); } catch (e) { threw = true; name = e.name; }' + #10 +
    '  if (!threw || name !== "SyntaxError") throw new Error("indirect eval: " + threw + " " + name);' + #10 +
    '};' + #10 +
    'globalThis.runCtor = (params, body) => {' + #10 +
    '  let threw = false, name = "", msg = "";' + #10 +
    '  try {' + #10 +
    '    if (params === null) new Function(body); else new Function(params, body);' + #10 +
    '  } catch (e) { threw = true; name = e.name; msg = e.message; }' + #10 +
    '  if (!threw || name !== "SyntaxError" || msg !== "' + ERR_LOCALS + '")' + #10 +
    '    throw new Error("ctor: " + threw + " " + name + ": " + msg);' + #10 +
    '};' + #10 +
    'globalThis.runAsyncCtor = (body) => {' + #10 +
    '  const AsyncFunction = Object.getPrototypeOf(async () => {}).constructor;' + #10 +
    '  let threw = false, name = "";' + #10 +
    '  try { new AsyncFunction(body); } catch (e) { threw = true; name = e.name; }' + #10 +
    '  if (!threw || name !== "SyntaxError") throw new Error("async ctor: " + threw + " " + name);' + #10 +
    '};' + #10 +
    'globalThis.runDirectEval("let = ;");' + #10 +
    'globalThis.runIndirectEval("let = ;");' + #10 +
    'globalThis.runCtor(null, globalThis.failBody);' + #10 +
    'globalThis.runAsyncCtor(globalThis.failBody);');

  { direct eval in function code (goal 4) failing in compiler after registering templates }
  BeforeTpl := TemplateMark;
  Fn := GetGlobalVal('runDirectEval');
  Arg := GetGlobalVal('failBody');
  Check(CallValue(Fn, VUndefined, @Arg, 1, Res), 'runDirectEval(failBody) failed unexpectedly');
  Check(TemplateMark = BeforeTpl, 'direct eval (70k lets) retained ' + IntToStr(TemplateMark - BeforeTpl) + ' templates');

  { direct eval failing on compiler early error (undeclared private field after nested function) }
  BeforeTpl := TemplateMark;
  Arg := StrFromUnicode('const inner = () => 1; this.#undeclared;');
  PushRoot(Arg);
  try
    Fn := GetGlobalVal('runDirectEval');
    Arg := RootAt(TempTop - 1);
    Check(CallValue(Fn, VUndefined, @Arg, 1, Res), 'runDirectEval(#undeclared) failed');
  finally
    PopRoots(1);
  end;
  Check(TemplateMark = BeforeTpl, 'direct eval (#undeclared) retained ' + IntToStr(TemplateMark - BeforeTpl) + ' templates');

  { indirect eval failing in compiler after registering templates }
  BeforeTpl := TemplateMark;
  Arg := GetGlobalVal('failBody');
  Check(CallValue(GetGlobalVal('runIndirectEval'), VUndefined, @Arg, 1, Res), 'runIndirectEval(failBody) failed');
  Check(TemplateMark = BeforeTpl, 'indirect eval retained ' + IntToStr(TemplateMark - BeforeTpl) + ' templates');

  { Function constructor: simple params }
  BeforeTpl := TemplateMark;
  RunScriptOk('prep simple ctor', 'globalThis.testSimpleCtor = () => globalThis.runCtor(null, globalThis.failBody);');
  RunScriptOk('warm simple ctor', 'globalThis.testSimpleCtor();');
  BeforeTpl := TemplateMark;
  Check(CallValue(GetGlobalVal('testSimpleCtor'), VUndefined, nil, 0, Res), 'testSimpleCtor failed');
  Check(TemplateMark = BeforeTpl, 'Function(body) retained ' + IntToStr(TemplateMark - BeforeTpl) + ' templates');

  { Function constructor: escaping params (ParamsMayEscape = True, e.g. default expression with parens / arrow) }
  RunScriptOk('prep escaping ctor',
    'globalThis.testEscapingCtor = () => {' + #10 +
    '  globalThis.runCtor("a = (1)", globalThis.failBody);' + #10 +
    '  globalThis.runCtor("a = () => 1", globalThis.failBody);' + #10 +
    '};');
  RunScriptOk('warm escaping ctor', 'globalThis.testEscapingCtor();');
  BeforeTpl := TemplateMark;
  Check(CallValue(GetGlobalVal('testEscapingCtor'), VUndefined, nil, 0, Res), 'testEscapingCtor failed');
  Check(TemplateMark = BeforeTpl, 'Function(escapingParams, body) retained ' + IntToStr(TemplateMark - BeforeTpl) + ' templates');

  { AsyncFunction constructor }
  BeforeTpl := TemplateMark;
  Arg := GetGlobalVal('failBody');
  Check(CallValue(GetGlobalVal('runAsyncCtor'), VUndefined, @Arg, 1, Res), 'runAsyncCtor failed');
  Check(TemplateMark = BeforeTpl, 'AsyncFunction(body) retained ' + IntToStr(TemplateMark - BeforeTpl) + ' templates');

  { neighbouring behaviour: valid eval and valid Function with escaping params still work }
  RunScriptOk('valid eval and ctor',
    'if (eval("20 + 22") !== 42) throw new Error("valid eval");' + #10 +
    'if (new Function("a = (41)", "return a + 1;")() !== 42) throw new Error("valid escaping ctor");');
end;

{ 3. Modules and Scripts (both eager and lazy): TemplateMark and LazySourceMark unchanged on failed compile }
procedure TestModuleAndScriptCompile;
var
  T: PFuncTemplate;
  Info: TModuleInfo;
  Err, ErrName, ModSrc, ScriptSrc: UnicodeString;
  BeforeTpl, BeforeSrc, BeforeLazy, I: Integer;
begin
  ModSrc := 'export const helper = () => { return 1; };' + #10 + Body70k;
  ScriptSrc := 'const helper = () => { return 1; };' + #10 + Body70k;

  { eager module compile failure }
  SetEagerCompile(True);
  try
    BeforeTpl := TemplateMark;
    BeforeSrc := LazySourceMark;
    T := nil; Info := nil; Err := ''; ErrName := '';
    Check(not ParseAndCompileModule(ModSrc, '/fail-eager.mjs', 0, T, Info, Err, ErrName),
      'eager failing module must fail');
    Check(ErrName = 'SyntaxError', 'eager failing module ErrName: ' + ErrName);
    Check(Err = ERR_LOCALS, 'eager failing module Err: ' + Err);
    Check(Info = nil, 'eager failing module must not leak TModuleInfo');
    Check(TemplateMark = BeforeTpl, 'eager failing module retained ' + IntToStr(TemplateMark - BeforeTpl) + ' templates');
    Check(LazySourceMark = BeforeSrc, 'eager failing module changed LazySourceMark');
  finally
    SetEagerCompile(False);
  end;

  { lazy module compile failure (has an eligible lazy function before the failing top-level) }
  BeforeTpl := TemplateMark;
  BeforeSrc := LazySourceMark;
  T := nil; Info := nil; Err := ''; ErrName := '';
  Check(not ParseAndCompileModule(ModSrc, '/fail-lazy.mjs', 0, T, Info, Err, ErrName),
    'lazy failing module must fail');
  Check(ErrName = 'SyntaxError', 'lazy failing module ErrName: ' + ErrName);
  Check(Err = ERR_LOCALS, 'lazy failing module Err: ' + Err);
  Check(Info = nil, 'lazy failing module must not leak TModuleInfo');
  Check(TemplateMark = BeforeTpl, 'lazy failing module retained ' + IntToStr(TemplateMark - BeforeTpl) + ' templates');
  Check(LazySourceMark = BeforeSrc,
    'lazy failing module retained ' + IntToStr(LazySourceMark - BeforeSrc) + ' lazy sources');

  { lazy script compile failure (goal 1) }
  BeforeTpl := TemplateMark;
  BeforeSrc := LazySourceMark;
  T := nil; Err := '';
  Check(not ParseAndCompile(ScriptSrc, '/fail-lazy.js', False, T, Err, 1),
    'lazy failing script must fail');
  Check(Err = ERR_LOCALS, 'lazy failing script Err: ' + Err);
  Check(TemplateMark = BeforeTpl, 'lazy failing script retained ' + IntToStr(TemplateMark - BeforeTpl) + ' templates');
  Check(LazySourceMark = BeforeSrc,
    'lazy failing script retained ' + IntToStr(LazySourceMark - BeforeSrc) + ' lazy sources');

  { module that compiles lazily and exports a lazy function whose compile fails on call }
  T := nil; Info := nil; Err := ''; ErrName := '';
  Check(ParseAndCompileModule('export const bad = () => { const inner = () => 1; ' + Body70k + ' };',
    '/mod-lazy-fn.mjs', 0, T, Info, Err, ErrName), 'mod-lazy-fn must compile: ' + Err);
  try
    Check((Length(T^.Children) > 0) and (T^.Children[0]^.Lazy <> nil), 'module function must be lazy');
    BeforeTpl := TemplateMark;
    BeforeLazy := LazyCompileCount;
    for I := 1 to 5 do
    begin
      Check(not CallLazyCompileHook(T^.Children[0]), 'module lazy fn compile must fail');
      Pending := VUndefined;
    end;
    Check(TemplateMark = BeforeTpl, 'module lazy fn retained ' + IntToStr(TemplateMark - BeforeTpl) + ' templates');
    Check(LazyCompileCount = BeforeLazy + 1,
      'module lazy fn compiled ' + IntToStr(LazyCompileCount - BeforeLazy) + ' times instead of 1');
  finally
    Info.Free;
  end;
end;

{ 4. Transient host abort (ECompileStopped) during a lazy compile frees templates and does NOT cache the failure }
procedure TestTransientAbortNotCached(AEngine: TGocciaEngine);
var
  LongBody: UnicodeString;
  FnVal: TValue;
  BeforeTpl, BeforeLazy: Integer;
  R: TGocciaRunResult;
begin
  { enough statements to hit CheckCompileLimits (every 1024 steps) inside LazyCompileIn }
  LongBody := BuildLongValidBody(5000);
  RunScriptOk('install long valid lazy fn',
    'globalThis.validLazy = () => { const inner = () => 1; ' + LongBody + ' };');
  FnVal := NewNativeFunction(NativeCallAbortedLazy, 'callAbortedLazy', 1);
  PushRoot(FnVal);
  try
    Check(InjectGlobalBinding('callAbortedLazy', RootAt(TempTop - 1)), 'inject callAbortedLazy');
  finally
    PopRoots(1);
  end;
  { define and pre-compile the driver so measuring the aborted call sees only /abort-lazy.js (+1) and validLazy }
  RunScriptOk('warm abort driver',
    'globalThis.runAbortedCall = (go) => { if (!go) return 0; return callAbortedLazy(globalThis.validLazy); };' + #10 +
    'globalThis.runAbortedCall(false);');
  CurrentAbort := AEngine.CaptureAbortHandle;
  BeforeTpl := TemplateMark;
  BeforeLazy := LazyCompileCount;
  R := AEngine.Run('/abort-lazy.js', 'globalThis.runAbortedCall(true);');
  CurrentAbort := nil;
  Check(not R.Ok, 'aborted lazy compile run must not succeed');
  Check(R.Aborted = gaHostAbort, 'expected gaHostAbort, got error: ' + R.ErrorMessage);
  Check(LazyCompileCount = BeforeLazy + 1,
    'aborted run must have attempted lazy compile of validLazy (delta ' + IntToStr(LazyCompileCount - BeforeLazy) + ')');
  { only the tiny '/abort-lazy.js' script template (+1) was registered; validLazy's own partial templates (itself +
    inner) were freed, and validLazy MUST still compile and succeed on the next call! }
  Check(TemplateMark = BeforeTpl + 1,
    'aborted lazy compile retained ' + IntToStr(TemplateMark - (BeforeTpl + 1)) + ' templates');
  R := AEngine.Run('/after-abort.js', 'if (globalThis.validLazy() !== 5000) throw new Error("wrong result");');
  Check(R.Ok, 'validLazy after aborted compile must succeed, got: ' + R.ErrorMessage);
  Check(LazyCompileCount = BeforeLazy + 2,
    'validLazy after abort must compile on retry (delta ' + IntToStr(LazyCompileCount - BeforeLazy) + ')');
end;

{ 5. Restricted profile (like GocciaRunner --unsafe-function-constructor): Function constructor failures free templates }
procedure TestRestrictedProfileFunctionCtor;
var
  E: TGocciaEngine;
  Err: UnicodeString;
  Prof: TLangProfile;
  BeforeTpl: Integer;
  R: TGocciaRunResult;
  Res: TValue;
begin
  E := TGocciaEngine.Create;
  try
    E.SourceKind := gskScript;
    E.ExposeTimers := False;
    Prof := RecommendedProfile;
    Prof.FunctionCtor := True;
    E.Profile := Prof;
    Check(E.PrepareHost(Err), 'prepare restricted: ' + Err);
    R := E.Run('/setup.js',
      'globalThis.failBody = "const inner = () => 1; " + Array.from({ length: 70000 }, (_, i) => "let v" + i + "=0;").join(" ");' + #10 +
      'globalThis.callBoth = () => {' + #10 +
      '  let n = 0;' + #10 +
      '  try { new Function(globalThis.failBody); } catch (e) { if (e.name === "SyntaxError") n++; }' + #10 +
      '  try { new Function("a = (1)", globalThis.failBody); } catch (e) { if (e.name === "SyntaxError") n++; }' + #10 +
      '  if (n !== 2) throw new Error("expected 2 SyntaxErrors, got " + n);' + #10 +
      '};' + #10 +
      'globalThis.callBoth();');
    Check(R.Ok, 'restricted setup: ' + R.ErrorMessage);
    BeforeTpl := TemplateMark;
    Check(CallValue(GetGlobalVal('callBoth'), VUndefined, nil, 0, Res), 'restricted callBoth failed');
    Check(TemplateMark = BeforeTpl,
      'restricted Function ctor retained ' + IntToStr(TemplateMark - BeforeTpl) + ' templates');
  finally
    E.Free;
  end;
end;

var
  E: TGocciaEngine;
  Err: UnicodeString;
begin
  try
    Body70k := BuildTooManyLocalsBody(70000);
    BodyTooManyRegs := BuildTooManyRegistersBody;
    { unrestricted engine (like goccia and the test262 host): lazy compile, eval and Function are all on }
    EngineInit;
    try
      SetActiveProfile(Default(TLangProfile));
      TestLazyFunctions;
      TestEvalAndFunctionCtor;
      TestModuleAndScriptCompile;
    finally
      EngineDone;
    end;
    { host engine: transient host abort during lazy compile does not cache the failure }
    E := TGocciaEngine.Create;
    try
      E.SourceKind := gskScript;
      E.ExposeTimers := False;
      E.Profile := Default(TLangProfile);
      Check(E.PrepareHost(Err), 'prepare: ' + Err);
      SetActiveProfile(Default(TLangProfile));
      TestTransientAbortNotCached(E);
    finally
      E.Free;
    end;
    TestRestrictedProfileFunctionCtor;
    WriteLn('Failed compile templates: passed');
  except
    on Ex: Exception do
    begin
      WriteLn('Failed compile templates: FAILED: ', Ex.Message);
      Halt(1);
    end;
  end;
end.
