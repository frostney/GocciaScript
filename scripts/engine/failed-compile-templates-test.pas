program FailedCompileTemplatesTest;

{ A compile that fails gives back what it registered and is not repeated (#3005).

  1. A lazy function whose compile fails on its source throws the same error at every call and compiles once:
     LazyCompileCount rises by one over many calls, and TemplateMark (the templates registered) does not rise.
  2. A direct eval, an indirect eval and the Function constructor whose compile fails leave TemplateMark as it was.
  3. A Script or a Module whose compile fails, eager or lazy, leaves TemplateMark and LazySourceMark as they were.
  4. A bytecode file that fails after its templates were read leaves TemplateMark as it was.
  5. A compile stopped by something other than its source is not remembered, and a later call compiles: the run's
     deadline, its instruction limit and the host's cancel, each spent before the compile looks at it; the
     memory limit, no memory from the system, which ends the run, and the native stack running short (simulated
     through the compiler's regular expression check); and an engine fault, which keeps propagating as the Pascal
     exception it is.

  Prints "Failed compile templates: passed". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes, SysUtils,
  Goccia.Artifact,
  Goccia.Compiler,
  Goccia.Core,
  Goccia.Embed,
  Goccia.Engine,
  Goccia.EngineFault,
  Goccia.Error.Messages,
  Goccia.Eval,
  Goccia.Instructions,
  Goccia.Lazy,
  Goccia.NativeLimits,
  Goccia.NativeStackBounds,
  Goccia.VM;

const
  ERR_LOCALS = 'Too many local bindings in one function: more than 65535';

var
  Body70k: UnicodeString;

procedure Check(ACondition: Boolean; const AMessage: UnicodeString);
begin
  if not ACondition then raise Exception.Create(string(AMessage));
end;

function GetGlobalVal(const AName: UnicodeString): TValue;
begin
  Result := VUndefined;
  Check(GetV(GlobalObj, AtomOf(AName), Result), 'read global ' + AName);
end;

{ the template of a function value }
function TemplateOf(const F: TValue): PFuncTemplate;
begin
  Check(IsPtr(F) and (ObjOf(F)^.OKind = okFunction), 'not a function');
  Result := PFuncTemplate(ObjOf(F)^.Native);
end;

{ T is still to compile, and no failure is remembered for it }
function NotRemembered(T: PFuncTemplate): Boolean;
begin
  Result := (T^.Lazy <> nil) and not PLazyStub(T^.Lazy)^.Failed;
end;

function BuildTooManyLocalsBody(Count: Integer): UnicodeString;
var SB: TStringBuilder; I: Integer;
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

{ a valid body long enough for a compile to look at the run's limits on the way (every 1024 steps) }
function BuildLongValidBody(Count: Integer): UnicodeString;
var SB: TStringBuilder; I: Integer;
begin
  SB := TStringBuilder.Create(Count * 8 + 64);
  try
    SB.Append('let s = 0;');
    for I := 1 to Count do SB.Append('s += 1;');
    SB.Append('return s;');
    Result := UnicodeString(SB.ToString);
  finally
    SB.Free;
  end;
end;

procedure RunScriptOk(const AWhat, ASource: UnicodeString);
var Err: UnicodeString;
begin
  if not EngineRunScript(ASource, '/test.js', Err) then raise Exception.Create(string(AWhat + ': ' + Err));
end;

{ calls the global function Name Calls times, each time expecting it to throw SyntaxError ERR_LOCALS, with no script
  compiled around the calls: TemplateMark is unchanged and LazyCompileCount rises by one }
procedure CheckFailsOnce(const Name: UnicodeString; Calls: Integer);
var BeforeTpl, BeforeLazy, I: Integer; Res, Err: TValue; Nm, Msg: TValue;
begin
  BeforeTpl := TemplateMark;
  BeforeLazy := LazyCompileCount;
  for I := 1 to Calls do
  begin
    Check(not CallValue(GetGlobalVal(Name), VUndefined, nil, 0, Res), Name + ' must throw');
    Err := Pending;
    Pending := VUndefined;
    Check(GetV(Err, AtomOf('name'), Nm) and GetV(Err, AtomOf('message'), Msg), Name + ': the error has no name');
    Check(StrToUnicode(StrOf(Nm)) = 'SyntaxError', Name + ' call ' + IntToStr(I) + ' threw ' + StrToUnicode(StrOf(Nm)));
    Check(StrToUnicode(StrOf(Msg)) = ERR_LOCALS, Name + ' call ' + IntToStr(I) + ': ' + StrToUnicode(StrOf(Msg)));
  end;
  Check(TemplateMark = BeforeTpl, Name + ' kept ' + IntToStr(TemplateMark - BeforeTpl) + ' templates');
  Check(LazyCompileCount = BeforeLazy + 1,
    Name + ' compiled ' + IntToStr(LazyCompileCount - BeforeLazy) + ' times in ' + IntToStr(Calls) + ' calls');
end;

{ 1 }
procedure TestLazyFunctions;
var BeforeTpl, BeforeLazy: Integer; Res: TValue;
begin
  RunScriptOk('install lazy functions',
    'globalThis.goodEarlier = (a, b) => a + b;' + #10 +
    'globalThis.goodEarlier(1, 2);' + #10 +
    'globalThis.failArrow = () => { const inner = () => 1; const inner2 = () => inner(); ' + Body70k + ' };' + #10 +
    'function failDecl() { const inner = () => 1; ' + Body70k + ' }' + #10 +
    'globalThis.failDecl = failDecl;' + #10 +
    'globalThis.failMethod = { m() { const inner = () => 1; ' + Body70k + ' } }.m;' + #10 +
    'globalThis.failAsync = async () => { const inner = () => 1; ' + Body70k + ' };' + #10 +
    'globalThis.failGen = function* () { const inner = () => 1; ' + Body70k + ' };' + #10 +
    'globalThis.makeFail = () => () => { const inner = () => 1; ' + Body70k + ' };' + #10 +
    'globalThis.sharedA = globalThis.makeFail();' + #10 +
    'globalThis.sharedB = globalThis.makeFail();' + #10 +
    'globalThis.goodSibling = (x) => { const y = x * 2; return y + 1; };');
  CheckFailsOnce('failArrow', 10);
  CheckFailsOnce('failDecl', 5);
  CheckFailsOnce('failMethod', 5);
  CheckFailsOnce('failAsync', 5);
  { a generator's body compiles at the call, before the generator object is made }
  CheckFailsOnce('failGen', 5);
  { two closures of one template: the second meets the first one's failure }
  BeforeTpl := TemplateMark;
  BeforeLazy := LazyCompileCount;
  Check(not CallValue(GetGlobalVal('sharedA'), VUndefined, nil, 0, Res), 'sharedA must throw');
  Pending := VUndefined;
  Check(not CallValue(GetGlobalVal('sharedB'), VUndefined, nil, 0, Res), 'sharedB must throw');
  Pending := VUndefined;
  Check(TemplateMark = BeforeTpl, 'shared closures kept ' + IntToStr(TemplateMark - BeforeTpl) + ' templates');
  Check(LazyCompileCount = BeforeLazy + 1,
    'shared closures compiled ' + IntToStr(LazyCompileCount - BeforeLazy) + ' times instead of once');
  { the error reaches a script's catch as it did at the first call }
  RunScriptOk('failArrow caught',
    'let caught = null; try { globalThis.failArrow(); } catch (e) { caught = e; }' + #10 +
    'if (!(caught instanceof SyntaxError) || caught.message !== "' + ERR_LOCALS + '") throw new Error("got " + caught);');
  RunScriptOk('neighbouring functions',
    'if (globalThis.goodEarlier(20, 22) !== 42) throw new Error("goodEarlier");' + #10 +
    'if (globalThis.goodSibling(20) !== 41) throw new Error("goodSibling");');
end;

{ 2 }
procedure TestEvalAndFunctionCtor;
var BeforeTpl: Integer; Res, Arg: TValue;

  procedure CallWith(const Helper: UnicodeString; const What: UnicodeString);
  begin
    BeforeTpl := TemplateMark;
    Arg := GetGlobalVal('failBody');
    Check(CallValue(GetGlobalVal(Helper), VUndefined, @Arg, 1, Res), What + ' did not throw a SyntaxError');
    Check(TemplateMark = BeforeTpl, What + ' kept ' + IntToStr(TemplateMark - BeforeTpl) + ' templates');
  end;

begin
  { the helpers run once first, so that the calls measured compile nothing but the failing code }
  RunScriptOk('install eval and Function helpers',
    'globalThis.failBody = "const inner = () => 1; const inner2 = function () { return inner(); }; " +' + #10 +
    '  Array.from({ length: 70000 }, (_, i) => "let v" + i + "=0;").join(" ");' + #10 +
    'const expect = (f) => {' + #10 +
    '  try { f(); } catch (e) { if (e instanceof SyntaxError) return; throw e; }' + #10 +
    '  throw new Error("no SyntaxError");' + #10 +
    '};' + #10 +
    'globalThis.runDirectEval = (code) => { let local = 1; expect(() => eval(code)); return local; };' + #10 +
    'globalThis.runIndirectEval = (code) => { const ev = eval; expect(() => ev(code)); };' + #10 +
    'globalThis.runCtor = (body) => expect(() => new Function(body));' + #10 +
    'globalThis.runCtorParams = (body) => expect(() => new Function("a = (1)", "b = () => 2", body));' + #10 +
    'globalThis.runAsyncCtor = (body) => {' + #10 +
    '  const AsyncFunction = Object.getPrototypeOf(async () => {}).constructor;' + #10 +
    '  expect(() => new AsyncFunction(body));' + #10 +
    '};' + #10 +
    'for (const f of [runDirectEval, runIndirectEval, runCtor, runCtorParams, runAsyncCtor]) f("let = ;");');
  CallWith('runDirectEval', 'a direct eval');
  CallWith('runIndirectEval', 'an indirect eval');
  CallWith('runCtor', 'the Function constructor');
  CallWith('runCtorParams', 'the Function constructor with parameters');
  CallWith('runAsyncCtor', 'the AsyncFunction constructor');
  RunScriptOk('valid eval and Function',
    'if (eval("20 + 22") !== 42) throw new Error("valid eval");' + #10 +
    'if (new Function("a = (41)", "return a + 1;")() !== 42) throw new Error("valid Function");');
end;

{ 3 }
procedure TestScriptAndModule;
var T: PFuncTemplate; Info: TModuleInfo; Err, ErrName, ModSrc, ScriptSrc: UnicodeString;
  BeforeTpl, BeforeSrc, BeforeLazy, I: Integer;

  procedure CheckMarks(const What: UnicodeString);
  begin
    Check(TemplateMark = BeforeTpl, What + ' kept ' + IntToStr(TemplateMark - BeforeTpl) + ' templates');
    Check(LazySourceMark = BeforeSrc, What + ' kept ' + IntToStr(LazySourceMark - BeforeSrc) + ' lazy sources');
  end;

  procedure CompileModule(const What, FileName: UnicodeString);
  begin
    BeforeTpl := TemplateMark;
    BeforeSrc := LazySourceMark;
    T := nil; Info := nil; Err := ''; ErrName := '';
    Check(not ParseAndCompileModule(ModSrc, FileName, 0, T, Info, Err, ErrName), What + ' compiled');
    Check((ErrName = 'SyntaxError') and (Err = ERR_LOCALS), What + ': ' + ErrName + ': ' + Err);
    Check(Info = nil, What + ' left its module record');
    CheckMarks(What);
  end;

  procedure CompileScript(const What, FileName: UnicodeString);
  begin
    BeforeTpl := TemplateMark;
    BeforeSrc := LazySourceMark;
    T := nil; Err := '';
    Check(not ParseAndCompile(ScriptSrc, FileName, False, T, Err, 1), What + ' compiled');
    Check(Err = ERR_LOCALS, What + ': ' + Err);
    CheckMarks(What);
  end;

begin
  { a function before the failing statements: compiled (eager) or recorded for later (lazy) first }
  ModSrc := 'export const helper = () => { const inner = () => 1; return inner(); };' + #10 + Body70k;
  ScriptSrc := 'const helper = () => { const inner = () => 1; return inner(); };' + #10 + Body70k;
  SetEagerCompile(True);
  try
    CompileModule('an eager module', '/fail-eager.mjs');
    CompileScript('an eager script', '/fail-eager.js');
  finally
    SetEagerCompile(False);
  end;
  CompileModule('a lazy module', '/fail-lazy.mjs');
  CompileScript('a lazy script', '/fail-lazy.js');

  { a module's lazy function whose compile fails at its call }
  T := nil; Info := nil; Err := ''; ErrName := '';
  Check(ParseAndCompileModule('export const bad = () => { const inner = () => 1; ' + Body70k + ' };',
    '/mod-lazy-fn.mjs', 0, T, Info, Err, ErrName), 'the module with a lazy function did not compile: ' + Err);
  try
    Check((Length(T^.Children) > 0) and (T^.Children[0]^.Lazy <> nil), 'the module''s function is not lazy');
    BeforeTpl := TemplateMark;
    BeforeLazy := LazyCompileCount;
    for I := 1 to 5 do
    begin
      Check(not CallLazyCompileHook(T^.Children[0]), 'the module''s lazy function compiled');
      Pending := VUndefined;
    end;
    Check(TemplateMark = BeforeTpl, 'the module''s lazy function kept ' + IntToStr(TemplateMark - BeforeTpl) +
      ' templates');
    Check(LazyCompileCount = BeforeLazy + 1, 'the module''s lazy function compiled ' +
      IntToStr(LazyCompileCount - BeforeLazy) + ' times instead of once');
  finally
    Info.Free;
  end;
end;

{ 4 }
procedure TestArtifact;
var T: PFuncTemplate; Err: UnicodeString; A, B: TGocciaArtifact; Bytes: TBytes; Unr: Boolean; BeforeTpl: Integer;
begin
  SetEagerCompile(True);
  try
    T := nil; Err := '';
    Check(ParseAndCompile('const f = () => { const g = () => 1; return g(); }; f();', '/artifact.js', False, T, Err),
      'the bytecode file''s script did not compile: ' + Err);
  finally
    SetEagerCompile(False);
  end;
  A := Default(TGocciaArtifact);
  A.SourcePath := '/artifact.js';
  A.Profile := CurrentArtifactProfile(False, False, Unr);
  A.Unrestricted := Unr;
  A.Top := T;
  Bytes := SaveArtifact(A);
  BeforeTpl := TemplateMark;
  Err := '';
  Check(LoadArtifact(PByte(Bytes), Length(Bytes), '/artifact.js', 0, B, Err), 'the bytecode file is refused: ' + Err);
  Check(TemplateMark > BeforeTpl, 'reading the bytecode file registered no template');
  { one byte past its end: refused once every template was read }
  SetLength(Bytes, Length(Bytes) + 1);
  Bytes[High(Bytes)] := 0;
  BeforeTpl := TemplateMark;
  Err := '';
  Check(not LoadArtifact(PByte(Bytes), Length(Bytes), '/artifact.js', 0, B, Err), 'the longer bytecode file was read');
  Check(Pos('trailing data', Err) > 0, 'the longer bytecode file was refused for ' + Err);
  Check(TemplateMark = BeforeTpl, 'the refused bytecode file kept ' + IntToStr(TemplateMark - BeforeTpl) + ' templates');
end;

{ 5 }
var
  Host: TGocciaEngine;
  CurrentAbort: IGocciaAbortHandle;
  Stage: Integer;
  { what the last compileAfterLimit saw: the compile was attempted, and failed }
  Attempted, CompileFailed, StubKept: Boolean;
  RegExpFault: Integer;
  PrevRegExpValidate: function(const Pattern, Flags: UnicodeString; LimitIsError: Boolean;
    out Transient: Boolean): UnicodeString;

const
  STAGE_ABORT = 1;
  STAGE_SPIN = 2;
  STAGE_DEADLINE = 3;

{ compileAfterLimit(spin, fn): spends the run's limit (the host's cancel; or a call of spin, which the instruction
  limit ends; or the deadline, which passes while it waits), then compiles fn's template, as a later call would }
function NativeCompileAfterLimit(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var T: PFuncTemplate; R: TValue; Before: Integer;
begin
  T := TemplateOf(Args[2]);
  if T^.Lazy = nil then
  begin
    { compiled already: the helper's own first run }
    Res := VUndefined;
    Exit(True);
  end;
  case Stage of
    STAGE_ABORT: CurrentAbort.Request;
    STAGE_SPIN: Check(not CallValue(Args[1], VUndefined, nil, 0, R), 'the spin did not stop');
    STAGE_DEADLINE: Sleep(400);
  end;
  Before := LazyCompileCount;
  CompileFailed := not CallLazyCompileHook(T);
  Attempted := LazyCompileCount = Before + 1;
  StubKept := NotRemembered(T);
  Result := False;
  if not CompileFailed then
  begin
    Pending := VUndefined;
    Result := True;
    Res := VUndefined;
  end;
end;

{ CompileLimitHook while a pattern compiles: its first look finds no memory }
function OutOfMemoryAtStep: Boolean;
begin
  Result := False;
  raise EOutOfMemory.Create('Out of memory');
end;

{ the compiler's check of a regular expression literal, failing as RegExpFault says once: 1 the memory limit,
  2 an out-of-memory error, 3 the native stack running short for the parser's or the compiler's nesting, 4 an
  engine fault, 5 a stack overflow (an engine fault too), 6 and 7 what 2 and 3 are, met inside a pattern's compile }
function FaultingRegExpValidate(const Pattern, Flags: UnicodeString; LimitIsError: Boolean;
  out Transient: Boolean): UnicodeString;
var F: Integer; PrevHook: TCompileLimitHook; PrevLimit: NativeUInt; PrevSmall: Boolean;
begin
  F := RegExpFault;
  RegExpFault := 0;
  Transient := False;
  case F of
    1: raise EHeapExternalMemoryLimit.Create(SErrorMemoryLimitExceeded);
    2: raise EOutOfMemory.Create('Out of memory');
    3: raise ECompileError.Create(SErrorNestingStackExhausted);
    4: raise EInvalidPointer.Create('Invalid pointer operation (planted engine fault)');
    5: raise EStackOverflow.Create('Stack overflow (planted)');
    6:
      begin
        PrevHook := CompileLimitHook;
        CompileLimitHook := OutOfMemoryAtStep;
        try
          Exit(PrevRegExpValidate(UnicodeString(StringOfChar('a', 20000)), Flags, LimitIsError, Transient));
        finally
          CompileLimitHook := PrevHook;
        end;
      end;
    7:
      begin
        PrevLimit := NativeStackLimit;
        PrevSmall := NativeStackIsSmall;
        SetNativeStackLimit(High(NativeUInt), PrevSmall);
        try
          Exit(PrevRegExpValidate(UnicodeString(StringOfChar('(', 100) + 'x' + StringOfChar(')', 100)), Flags, LimitIsError, Transient));
        finally
          SetNativeStackLimit(PrevLimit, PrevSmall);
        end;
      end;
  end;
  Result := PrevRegExpValidate(Pattern, Flags, LimitIsError, Transient);
end;

procedure RunOk(const What, Source: UnicodeString);
var R: TGocciaRunResult;
begin
  R := Host.Run('/' + string(What) + '.js', Source);
  Check(R.Ok, What + ': ' + R.ErrorMessage);
end;

{ a limit spent before the compile of a valid lazy function: the compile stops, nothing is remembered, and the next
  run's call compiles and runs it }
procedure CheckStoppedCompile(const What, Fn: UnicodeString; AStage: Integer; Expect: TGocciaAbort);
var R: TGocciaRunResult; BeforeLazy: Integer;
begin
  Stage := AStage;
  if AStage = STAGE_ABORT then CurrentAbort := Host.CaptureAbortHandle;
  BeforeLazy := LazyCompileCount;
  R := Host.Run('/stop-' + string(Fn) + '.js', 'compileAfterLimit(() => { for (;;) {} }, globalThis.' + Fn + ');');
  CurrentAbort := nil;
  Host.TimeoutMs := 0;
  Host.MaxInstructions := 0;
  Stage := 0;
  Check(not R.Ok and (R.Aborted = Expect), What + ': the run ended with ok ' + BoolToStr(R.Ok, True) + ', abort ' +
    IntToStr(Ord(R.Aborted)) + ', ' + R.ErrorMessage + ' (the compile attempted ' + BoolToStr(Attempted, True) +
    ', failed ' + BoolToStr(CompileFailed, True) + ')');
  Check(Attempted and CompileFailed, What + ': the compile was not stopped');
  Check(StubKept, What + ': the stopped compile was remembered as failed');
  RunOk(What + '-after', 'if (globalThis.' + Fn + '() !== 5000) throw new Error("wrong result");');
  Check(LazyCompileCount = BeforeLazy + 2,
    What + ': the call after the stop compiled ' + IntToStr(LazyCompileCount - BeforeLazy - 1) + ' times');
end;

{ a compile that fails for a reason other than its source: the error, then a call that compiles }
procedure CheckTransientFailure(const What, Fn: UnicodeString; Fault: Integer; const ExpectName: UnicodeString);
var BeforeLazy: Integer;
begin
  BeforeLazy := LazyCompileCount;
  RegExpFault := Fault;
  RunOk(What,
    '{ let caught = null; try { globalThis.' + Fn + '(); } catch (e) { caught = e; }' + #10 +
    'if (!(caught instanceof ' + ExpectName + ')) throw new Error("got " + caught); }');
  Check(RegExpFault = 0, What + ': the compile did not reach the regular expression');
  Check(NotRemembered(TemplateOf(GetGlobalVal(Fn))), What + ': the failure was remembered');
  RunOk(What + '-after', 'if (globalThis.' + Fn + '() !== 5000) throw new Error("wrong result");');
  Check(LazyCompileCount = BeforeLazy + 2,
    What + ': compiled ' + IntToStr(LazyCompileCount - BeforeLazy) + ' times instead of twice');
end;

{ a compile that the system has no memory for: the run ends with that exception, which no script catches, and a later
  call compiles }
procedure CheckNoMemory(const What, Fn: UnicodeString; Fault: Integer);
var BeforeLazy: Integer; Ended: Boolean; R: TGocciaRunResult;
begin
  BeforeLazy := LazyCompileCount;
  RegExpFault := Fault;
  Ended := False;
  try
    R := Host.Run('/' + string(What) + '.js', 'try { globalThis.' + Fn + '(); } catch {}');
    Check(False, What + ': the run ended with ok ' + BoolToStr(R.Ok, True) + ', ' + R.ErrorMessage);
  except
    on EOutOfMemory do Ended := True;
  end;
  Check(Ended, What + ': the run did not end as out of memory');
  Check(RegExpFault = 0, What + ': the compile did not reach the regular expression');
  Check(NotRemembered(TemplateOf(GetGlobalVal(Fn))), What + ': the failure was remembered');
  RunOk(What + '-after', 'if (globalThis.' + Fn + '() !== 5000) throw new Error("wrong result");');
  Check(LazyCompileCount = BeforeLazy + 1, What + ': the call after it compiled ' +
    IntToStr(LazyCompileCount - BeforeLazy) + ' times');
end;

{ an engine fault in a compile: raised on to the host as it was, and not remembered }
procedure CheckFaultPropagates(const What, Fn: UnicodeString; Fault: Integer);
var T: PFuncTemplate; Raised: Boolean;
begin
  T := TemplateOf(GetGlobalVal(Fn));
  RegExpFault := Fault;
  Raised := False;
  try
    CallLazyCompileHook(T);
  except
    on E: Exception do Raised := IsEngineFault(E);
  end;
  Pending := VUndefined;
  Check(RegExpFault = 0, What + ': the compile did not reach the regular expression');
  Check(Raised, What + ': did not propagate');
  Check(NotRemembered(T), What + ': remembered as the source''s failure');
end;

procedure TestNotRemembered;
var Err: UnicodeString; Body, Src: UnicodeString; I: Integer; FnV: TValue; T: PFuncTemplate; Transient: Boolean;
begin
  Host := TGocciaEngine.Create;
  try
    Host.SourceKind := gskScript;
    Host.ExposeTimers := False;
    Host.Profile := Default(TLangProfile);
    Check(Host.PrepareHost(Err), 'prepare: ' + Err);
    SetActiveProfile(Default(TLangProfile));
    FnV := NewNativeFunction(NativeCompileAfterLimit, 'compileAfterLimit', 2);
    PushRoot(FnV);
    try
      Check(InjectGlobalBinding('compileAfterLimit', RootAt(TempTop - 1)), 'inject compileAfterLimit');
    finally
      PopRoots(1);
    end;
    Body := BuildLongValidBody(5000);
    Src := '';
    for I := 1 to 10 do
      Src := Src + 'globalThis.valid' + IntToStr(I) + ' = () => { const re = /x+/; const inner = () => re; ' + Body + ' };' + #10;
    { a host's entry compiles whole (TGocciaEngine.Run): the functions come from a script compiled as a lazy one is
      (ParseAndCompile) and run on the host's engine }
    RunOk('ready', 'globalThis.ready = true;');
    T := nil;
    Err := '';
    Check(ParseAndCompile(Src, '/install.js', False, T, Err, 1), 'install: ' + Err);
    Check(RunScript(T), 'install did not run');
    { the helper runs before any stage, so that each stage compiles only its own function }
    RunOk('helper', 'compileAfterLimit(() => {}, () => 1);');
    for I := 1 to 10 do
      Check(TemplateOf(GetGlobalVal('valid' + IntToStr(I)))^.Lazy <> nil, 'valid' + IntToStr(I) + ' is not lazy');

    CheckStoppedCompile('the host''s cancel', 'valid1', STAGE_ABORT, gaHostAbort);
    Host.MaxInstructions := 100000;
    CheckStoppedCompile('the instruction limit', 'valid2', STAGE_SPIN, gaInstructionLimit);
    Host.TimeoutMs := 100;
    CheckStoppedCompile('the deadline', 'valid3', STAGE_DEADLINE, gaTimeout);

    PrevRegExpValidate := RegExpValidateHook;
    RegExpValidateHook := FaultingRegExpValidate;
    try
      CheckTransientFailure('the memory limit', 'valid4', 1, 'RangeError');
      CheckTransientFailure('the native stack', 'valid5', 3, 'Error');
      CheckNoMemory('out of memory', 'valid6', 2);
      { the same two met inside the pattern's compile, which reports the native stack as text (Goccia.RegExpV
        TryCompile) }
      CheckNoMemory('out of memory in a pattern', 'valid9', 6);
      CheckTransientFailure('the native stack in a pattern', 'valid10', 7, 'SyntaxError');
      Check(PrevRegExpValidate('(', '', True, Transient) <> '', 'an invalid pattern passed');
      Check(not Transient, 'an invalid pattern''s error is called transient');
      { an engine fault, a stack overflow among them, is not the script's to catch: it reaches the host }
      CheckFaultPropagates('an engine fault', 'valid7', 4);
      CheckFaultPropagates('a stack overflow', 'valid8', 5);
    finally
      RegExpValidateHook := PrevRegExpValidate;
    end;
    RunOk('after-faults', 'if (globalThis.valid7() !== 5000 || globalThis.valid8() !== 5000) throw new Error("wrong");');
  finally
    Host.Free;
  end;
end;

begin
  try
    Body70k := BuildTooManyLocalsBody(70000);
    { an unrestricted engine (as goccia and the test262 host): lazy compiles, eval and Function all on }
    EngineInit;
    try
      SetActiveProfile(Default(TLangProfile));
      TestLazyFunctions;
      TestEvalAndFunctionCtor;
      TestScriptAndModule;
      TestArtifact;
    finally
      EngineDone;
    end;
    TestNotRemembered;
    WriteLn('Failed compile templates: passed');
  except
    on Ex: Exception do
    begin
      WriteLn('Failed compile templates: FAILED: ', Ex.Message);
      Halt(1);
    end;
  end;
end.
