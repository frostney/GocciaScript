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

{ the process's minor page faults so far (/proc/self/stat's tenth field, the eighth after the command's name) }
function MinorFaultsNative(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var
  Stat: TextFile;
  Line: UnicodeString;
  I, Field, Start: Integer;
begin
  AssignFile(Stat, '/proc/self/stat');
  Reset(Stat);
  try
    ReadLn(Stat, Line);
  finally
    CloseFile(Stat);
  end;
  I := Length(Line);
  while (I > 0) and (Line[I] <> ')') do Dec(I);
  Field := 2;
  Start := 0;
  while (I < Length(Line)) and (Field < 10) do
  begin
    Inc(I);
    if Line[I] = ' ' then
    begin
      Inc(Field);
      Start := I + 1;
    end;
  end;
  I := Start;
  while (I <= Length(Line)) and (Line[I] <> ' ') do Inc(I);
  Res := MkNumber(StrToInt64(Copy(Line, Start, I - Start)));
  Result := True;
end;

{ Eval code runs once: its compiled code's mapping is released when the eval returns, and the next code that fits takes
  it, instead of each eval keeping a mapping until the engine ends (#3880). Every other indirect eval's code takes
  several pages, so the spare is replaced by a larger one and then taken by smaller code. The Function constructor's
  wrapper, which only makes the function, runs once too }
procedure CheckEvalCodeReleased;
const
  Evals = 2000;
  FaultEvals = 1000;
  Slack = 64 * 4096;   { stubs built on first use }
var
  Engine: TGocciaEngine;
  Profile: TLangProfile;
  RunResult: TGocciaRunResult;
  Value: TValue;
  Before, After, Compiled, Faults: Double;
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
    DefineNative(GlobalObj, 'minorFaults', MinorFaultsNative, 0);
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
      { each eval's code takes the mapping the one before released: a fresh mapping would fault its page in. The
        evals' own templates, which stay, take less than a page each }
      'globalThis.faults = minorFaults();' +
      'for (let i = 0; i < ' + IntToStr(FaultEvals) + '; i++) (0, eval)("callerCompiled()");' +
      'faults = minorFaults() - faults; "done";');
    Check(RunResult.Ok and (RunResult.ResultText = 'done'),
      'eval fixture did not finish: ' + RunResult.ResultText + RunResult.ErrorMessage);
    Check(GetV(GlobalObj, AtomOf('compiled'), Value), 'missing compiled'); Compiled := NumOf(Value);
    Check(GetV(GlobalObj, AtomOf('before'), Value), 'missing before'); Before := NumOf(Value);
    Check(GetV(GlobalObj, AtomOf('after'), Value), 'missing after'); After := NumOf(Value);
    Check(Compiled = Evals, FloatToStr(Compiled) + ' of ' + IntToStr(Evals) + ' evals ran compiled');
    Check(After - Before < Slack, IntToStr(Evals) + ' evals kept ' + FloatToStr(After - Before) +
      ' more bytes of code mapped');
    Check(GetV(GlobalObj, AtomOf('faults'), Value), 'missing faults'); Faults := NumOf(Value);
    Check(Faults < FaultEvals div 2, IntToStr(FaultEvals) + ' evals took ' + FloatToStr(Faults) +
      ' page faults: their code did not reuse the released mapping');
  finally
    Engine.Free;
  end;
end;

var
  { the templates of the Scripts that called scriptTemplate(), in order }
  ScriptTemplates: array of PFuncTemplate;

{ records the template of the code that calls it, and returns 1 when that code runs compiled, else 0 }
function ScriptTemplateNative(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  SetLength(ScriptTemplates, Length(ScriptTemplates) + 1);
  ScriptTemplates[High(ScriptTemplates)] := Frames[FrameTop - 1].Tpl;
  Res := MkInt(Ord(Frames[FrameTop - 1].Tpl^.JitState = 1));
  Result := True;
end;

{ A Script a host runs (TGocciaEngine.Run: a REPL's input, say) runs its top level once too: its compiled code is
  released when its run ends, and the next Script's code takes the mapping, instead of each run keeping one until the
  engine ends (#3968). A Script whose imports wait runs from RunPending, and its code goes then }
procedure CheckHostScriptCodeReleased;
const
  Runs = 2000;
  WaitingRuns = 50;
  Slack = 64 * 4096;   { stubs built on first use }
var
  Engine: TGocciaEngine;
  RunResult: TGocciaRunResult;
  Value: TValue;
  I: Integer;
  Before, After: QWord;
  Error: UnicodeString;
begin
  JitSetCompileThreshold(1);
  Engine := TGocciaEngine.Create;
  try
    Engine.ResultForm := grfString;
    Check(Engine.Run('jit-host-setup.js', 'globalThis.compiled = 0; 0').Ok, 'setup run failed');
    DefineNative(GlobalObj, 'callerCompiled', CallerCompiledNative, 0);
    Check(Engine.Run('jit-host-warm.js', 'compiled = callerCompiled(); 0').Ok, 'warm-up run failed');
    Before := CodeBytes;
    for I := 1 to Runs do
    begin
      RunResult := Engine.Run('jit-host-script.js', 'compiled += callerCompiled(); ' + IntToStr(I));
      Check(RunResult.Ok and (RunResult.ResultText = IntToStr(I)),
        'host script ' + IntToStr(I) + ' failed: ' + RunResult.ResultText + RunResult.ErrorMessage);
    end;
    After := CodeBytes;
    Check(GetV(GlobalObj, AtomOf('compiled'), Value), 'missing compiled');
    Check(NumOf(Value) = Runs + 1, FloatToStr(NumOf(Value) - 1) + ' of ' + IntToStr(Runs) +
      ' host scripts ran compiled');
    Check(After < Before + Slack, IntToStr(Runs) + ' host scripts kept ' + IntToStr(Int64(After) - Int64(Before)) +
      ' more bytes of code mapped');
    { a Script whose imports wait runs later, from RunPending (RunWaiting), and its code goes after that run. Each
      imports a module of its own, which waits on a timer, so each Script waits; the modules keep their own code }
    Engine.SourceKind := gskScript;
    DefineNative(GlobalObj, 'scriptTemplate', ScriptTemplateNative, 0);
    ScriptTemplates := nil;
    for I := 1 to WaitingRuns do
    begin
      Check(Engine.DefineInlineVirtualModule('slow' + IntToStr(I) + '=await new Promise((r) => setTimeout(r, 1));' +
        ' export const name' + IntToStr(I) + ' = 1;', '', Error), string(Error));
      RunResult := Engine.Start('jit-host-waiting.js', 'import { name' + IntToStr(I) + ' } from "slow' + IntToStr(I) +
        '"; compiled += scriptTemplate() * name' + IntToStr(I) + ';');
      Check(RunResult.Ok and RunResult.Waiting, 'waiting script ' + IntToStr(I) + ' did not wait: ' +
        RunResult.ErrorMessage);
      while RunResult.Ok and RunResult.HasPending do RunResult := Engine.RunPending(-1);
      Check(RunResult.Ok, 'waiting script ' + IntToStr(I) + ' failed: ' + RunResult.ErrorMessage);
    end;
    Check(Length(ScriptTemplates) = WaitingRuns, IntToStr(Length(ScriptTemplates)) + ' of ' + IntToStr(WaitingRuns) +
      ' waiting scripts ran');
    Check(GetV(GlobalObj, AtomOf('compiled'), Value), 'missing compiled');
    Check(NumOf(Value) = Runs + 1 + WaitingRuns, FloatToStr(NumOf(Value) - Runs - 1) + ' of ' +
      IntToStr(WaitingRuns) + ' waiting scripts ran compiled');
    for I := 0 to High(ScriptTemplates) do
      Check(ScriptTemplates[I]^.JitState = 2, 'waiting script ' + IntToStr(I + 1) + ' kept its compiled code');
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
  CheckHostScriptCodeReleased;
  WriteLn('JIT permissions: passed');
end.
