program JitPermissionsTest;

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes,
  SysUtils,
  Goccia.Core,
  Goccia.Embed,
  Goccia.Instructions,
  Goccia.ThreadCleanupRegistry,
  Goccia.VM;

procedure Check(ACondition: Boolean; const AMessage: UnicodeString);
begin
  if not ACondition then raise Exception.Create(AMessage);
end;

{ the permissions of the mapping that holds AAddress, '' when none does }
function MappingPermissions(AAddress: PtrUInt): UnicodeString;
var
  Maps: TextFile;
  Line: UnicodeString;
  Dash, Space: Integer;
  FirstAddress, EndAddress: QWord;
begin
  Result := '';
  AssignFile(Maps, '/proc/self/maps');
  Reset(Maps);
  try
    while not Eof(Maps) do
    begin
      ReadLn(Maps, Line);
      Dash := Pos('-', Line);
      Space := Pos(' ', Line);
      if (Dash = 0) or (Space < Dash) then Continue;
      FirstAddress := StrToQWord('$' + Copy(Line, 1, Dash - 1));
      EndAddress := StrToQWord('$' + Copy(Line, Dash + 1, Space - Dash - 1));
      if (FirstAddress <= AAddress) and (AAddress < EndAddress) then
        Exit(Copy(Line, Space + 1, 4));
    end;
  finally
    CloseFile(Maps);
  end;
end;

{ runs the hot loop on AEngine and returns the hot function's compiled code, checked read-execute }
function RunFixture(AEngine: TGocciaEngine; const AFileName: string): PtrUInt;
var
  Profile: TLangProfile;
  RunResult: TGocciaRunResult;
  Closure: TValue;
  Permissions: UnicodeString;
begin
  Profile := AEngine.Profile;
  Profile.ForLoop := True;
  AEngine.Profile := Profile;
  AEngine.ResultForm := grfString;
  RunResult := AEngine.Run(AFileName,
    'globalThis.hot = (n) => n + 3;' +
    'let sum = 0; for (let i = 0; i < 5000; i++) sum += hot(i); sum;');
  Check(RunResult.Ok and (RunResult.ResultText = '12512500'),
    'JIT fixture did not finish: ' + RunResult.ResultText + RunResult.ErrorMessage);
  Check(GetV(GlobalObj, AtomOf('hot'), Closure) and IsObject(Closure) and
    (ObjOf(Closure)^.OKind = okFunction), 'missing fixture bytecode closure');
  Result := PtrUInt(PFuncTemplate(ObjOf(Closure)^.Native)^.Jit);
  Check(Result <> 0, 'fixture was not compiled');
  Permissions := MappingPermissions(Result);
  Check(Permissions = 'r-xp', 'compiled code permissions are ' + Permissions);
end;

procedure CheckEngine;
var
  Engine: TGocciaEngine;
  CodeAddress: PtrUInt;
begin
  Engine := TGocciaEngine.Create;
  try
    CodeAddress := RunFixture(Engine, 'jit-permissions.js');
  finally
    Engine.Free;
  end;
  Check(MappingPermissions(CodeAddress) = '', 'compiled code survived engine teardown');
end;

type
  { a thread that compiles code and ends without freeing its engine, as a host that skips
    teardown does: its thread cleanup unmaps the code }
  TLeakingEngineThread = class(TThread)
  public
    CodeAddress: PtrUInt;
    Failure: UnicodeString;
  protected
    procedure Execute; override;
  end;

procedure TLeakingEngineThread.Execute;
begin
  try
    { the engine is never freed }
    CodeAddress := RunFixture(TGocciaEngine.Create, 'jit-thread.js');
    RunThreadvarCleanups;
  except
    on E: Exception do Failure := UnicodeString(E.Message);
  end;
end;

procedure CheckThreadCleanup;
var Thread: TLeakingEngineThread;
begin
  Thread := TLeakingEngineThread.Create(True);
  try
    Thread.Start;
    Thread.WaitFor;
    Check(Thread.Failure = '', Thread.Failure);
    Check(MappingPermissions(Thread.CodeAddress) = '', 'compiled code survived the thread''s cleanup');
  finally
    Thread.Free;
  end;
end;

{ the bytes of the process's anonymous read-execute mappings: compiled code, the JIT's stubs included }
function CodeBytes: QWord;
var
  Maps: TextFile;
  Line: UnicodeString;
  Dash, Space, I, Fields: Integer;
  InField: Boolean;
begin
  Result := 0;
  AssignFile(Maps, '/proc/self/maps');
  Reset(Maps);
  try
    while not Eof(Maps) do
    begin
      ReadLn(Maps, Line);
      Dash := Pos('-', Line);
      Space := Pos(' ', Line);
      if (Dash = 0) or (Space < Dash) or (Copy(Line, Space + 1, 4) <> 'r-xp') then Continue;
      { start-end perms offset dev inode [path]: an anonymous mapping has no path, not even [vdso] }
      Fields := 0;
      InField := False;
      for I := 1 to Length(Line) do
        if Line[I] = ' ' then InField := False
        else if not InField then
        begin
          InField := True;
          Inc(Fields);
        end;
      if Fields <> 5 then Continue;
      Inc(Result, StrToQWord('$' + Copy(Line, Dash + 1, Space - Dash - 1)) -
        StrToQWord('$' + Copy(Line, 1, Dash - 1)));
    end;
  finally
    CloseFile(Maps);
  end;
end;

function CodeBytesNative(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Res := MkNumber(CodeBytes);
  Result := True;
end;

{ 1 when the code that calls it runs compiled, else 0 }
function CallerCompiledNative(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Res := MkInt(Ord(Frames[FrameTop - 1].Tpl^.JitState = 1));
  Result := True;
end;

{ the address of the calling code's compiled entry, 0 when it has none }
function CallerCodeNative(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Res := MkNumber(PtrUInt(Frames[FrameTop - 1].Tpl^.Jit));
  Result := True;
end;

{ Eval code runs once: its compiled code's mapping is released when the eval returns, and the next code that fits takes
  it, instead of each eval keeping a mapping until the engine ends (#3880). Every other indirect eval's code takes
  several pages, so the spare is replaced by a larger one and then taken by smaller code. The Function constructor's
  wrapper, which only makes the function, runs once too }
procedure CheckEvalCodeReleased;
const
  Evals = 2000;
  Slack = 64 * 4096;   { stubs built on first use }
var
  Engine: TGocciaEngine;
  Profile: TLangProfile;
  RunResult: TGocciaRunResult;
  Value: TValue;
  Before, After, Compiled, First, Second: Double;
begin
  JitSetCompileThreshold(1);
  Engine := TGocciaEngine.Create;
  try
    Profile := Engine.Profile;
    Profile.ForLoop := True;
    Profile.FunctionCtor := True;
    Engine.Profile := Profile;
    Engine.ResultForm := grfString;
    { the realm is set up by the first run. Its host deletes the global eval (ADR 0416); the test, like the test262
      host, works on the engine's units and puts the realm's %eval% back }
    Check(Engine.Run('jit-eval-setup.js', '0').Ok, 'setup run failed');
    Check(IsObject(RealmEvalFn) and SetV(GlobalObj, AtomOf('eval'), RealmEvalFn), 'no %eval% to install');
    DefineNative(GlobalObj, 'codeBytes', CodeBytesNative, 0);
    DefineNative(GlobalObj, 'callerCompiled', CallerCompiledNative, 0);
    DefineNative(GlobalObj, 'callerCode', CallerCodeNative, 0);
    { indirect eval (a Script) and direct eval in a function (an arrow in a stand-in for its caller) }
    RunResult := Engine.Run('jit-eval-release.js',
      'const direct = (i) => eval("callerCompiled() + 0 * " + i);' +
      'globalThis.x = 0; const large = "callerCompiled()" + " + x".repeat(400);' +
      'direct(0); (0, eval)(large); new Function("return 0");' +
      'globalThis.before = codeBytes(); globalThis.compiled = 0;' +
      'for (let i = 0; i < ' + IntToStr(Evals div 2) + '; i++) {' +
      '  compiled += (0, eval)(i % 2 ? "callerCompiled()" : large) + direct(i);' +
      '  new Function("return " + i);' +
      '}' +
      'globalThis.after = codeBytes();' +
      { the second eval's code takes the mapping the first released: without the spare it would be mapped past it }
      'globalThis.first = (0, eval)("callerCode()"); globalThis.second = (0, eval)("callerCode()"); "done";');
    Check(RunResult.Ok and (RunResult.ResultText = 'done'),
      'eval fixture did not finish: ' + RunResult.ResultText + RunResult.ErrorMessage);
    Check(GetV(GlobalObj, AtomOf('compiled'), Value), 'missing compiled'); Compiled := NumOf(Value);
    Check(GetV(GlobalObj, AtomOf('before'), Value), 'missing before'); Before := NumOf(Value);
    Check(GetV(GlobalObj, AtomOf('after'), Value), 'missing after'); After := NumOf(Value);
    Check(Compiled = Evals, FloatToStr(Compiled) + ' of ' + IntToStr(Evals) + ' evals ran compiled');
    Check(After - Before < Slack, IntToStr(Evals) + ' evals kept ' + FloatToStr(After - Before) +
      ' more bytes of code mapped');
    Check(GetV(GlobalObj, AtomOf('first'), Value), 'missing first'); First := NumOf(Value);
    Check(GetV(GlobalObj, AtomOf('second'), Value), 'missing second'); Second := NumOf(Value);
    Check((First <> 0) and (First = Second), 'an eval''s code did not take the mapping the eval before it released: ' +
      FloatToStr(First) + ' then ' + FloatToStr(Second));
  finally
    Engine.Free;
  end;
end;

begin
  CheckEngine;
  CheckEngine;
  CheckThreadCleanup;
  CheckEngine;
  CheckEvalCodeReleased;
  WriteLn('JIT permissions: passed');
end.
