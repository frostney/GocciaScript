program SandboxHostJitTest;

{ TGocciaSandboxHost.CompileRuns (ADR 0276): the hot code of a root run and of its nested runs runs compiled under the
  instruction cap and deadline the host sets, and stops at either in time; root runs at the same time all compile.
  Without the option all are interpreted. The same holds when every engine is a clone of an engine template's image
  (OnEngineTemplate, ADR 0274).
  Prints "Sandbox host JIT: passed". }

{$mode delphiunicode}{$H+}
{$IF defined(CPUX86_64) and defined(LINUX)}{$DEFINE GOCCIA_JIT}{$IFEND}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes,
  SysUtils,

  Goccia.Clone,
  Goccia.Sandbox.Host,
  Goccia.Core,
  Goccia.Embed,
  Goccia.Instructions,
  Goccia.Sandbox,
  Goccia.Sandbox.Context,
  Goccia.ThreadCleanupRegistry,
  Goccia.VM;

type
  TFixture = class
    Template: TGocciaEngineTemplate;
    Engines, Clones: Integer;
    procedure Configure(const ARun: TGocciaSandboxRun);
    function TemplateFor(const ARun: TGocciaSandboxRun): TGocciaEngineTemplate;
  end;

var
  Failures: Integer = 0;

procedure Fail(const AWhat: string);
begin
  WriteLn(ErrOutput, 'FAIL: ', AWhat);
  Inc(Failures);
end;

{ jitState(f): "compiled" when f's template has compiled code, else "interpreted" (Args[0] is this) }
function JitStateNative(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var T: PFuncTemplate;
begin
  Res := StrFromUnicode('interpreted');
  if (Argc > 0) and IsObject(Args[1]) and (ObjOf(Args[1])^.OKind = okFunction) then
  begin
    T := PFuncTemplate(ObjOf(Args[1])^.Native);
    if (T^.JitState = 1) and (T^.Jit <> nil) then Res := StrFromUnicode('compiled');
  end;
  Result := True;
end;

function TFixture.TemplateFor(const ARun: TGocciaSandboxRun): TGocciaEngineTemplate;
begin
  Result := Template;
end;

{ the profile every run's engine has: a template's engine has it from the template }
function TestProfile: TLangProfile;
begin
  Result := RecommendedProfile;
  Result.ForLoop := True;
end;

procedure TFixture.Configure(const ARun: TGocciaSandboxRun);
var Err: UnicodeString;
begin
  if Template = nil then ARun.Engine.Profile := TestProfile;
  if not ARun.Engine.PrepareHost(Err) then Fail('PrepareHost: ' + string(Err));
  Inc(Engines);
  if ARun.Engine.Cloned then Inc(Clones);
  PushRoot(NewNativeFunction(@JitStateNative, 'jitState', 1));
  try
    if not InjectGlobalBinding('jitState', RootAt(TempTop - 1)) then Fail('inject jitState');
  finally
    PopRoots(1);
  end;
end;

const
  HOT = 'const hot = (n) => n + 3; let s = 0; for (let i = 0; i < 5000; i++) s += hot(i);' + LineEnding;
  TIGHT = 'let i = 0; for (;;) { i = (i + 1) | 0; }';

var
  { the template every run's engine comes from, or nil for built engines }
  Template: TGocciaEngineTemplate = nil;

function RunCase(ACompile: Boolean; const AMain: string; ATimeoutMs: Integer; AMaxInstructions: Int64;
  out ATook: QWord): TGocciaSandboxRunResult;
var Host: TGocciaSandboxHost; Fixture: TFixture; T0: QWord;
begin
  Fixture := TFixture.Create;
  Fixture.Template := Template;
  Host := TGocciaSandboxHost.Create(DEFAULT_SANDBOX_BYTE_QUOTA, DEFAULT_SANDBOX_NODE_QUOTA);
  try
    Host.Context.Fs.WriteAllText('/main.js', AMain);
    Host.Context.Fs.WriteAllText('/child.js', HOT + 'console.log("child " + jitState(hot) + " " + s);');
    Host.Context.Fs.WriteAllText('/tight.js', TIGHT);
    Host.TimeoutMilliseconds := ATimeoutMs;
    Host.MaxInstructions := AMaxInstructions;
    Host.CompileRuns := ACompile;
    Host.OnConfigureEngine := Fixture.Configure;
    if Template <> nil then Host.OnEngineTemplate := Fixture.TemplateFor;
    T0 := GetTickCount64;
    Result := Host.Run('/main.js');
    ATook := GetTickCount64 - T0;
    if (Template <> nil) and Template.Available and (Fixture.Clones <> Fixture.Engines) then
      Fail(Format('%d of %d engines were clones', [Fixture.Clones, Fixture.Engines]));
  finally
    Host.Free;
    Fixture.Free;
  end;
end;

const
  MAIN = 'import { runScript } from "goccia";' + LineEnding + HOT +
    'console.log("root " + jitState(hot) + " " + s);' + LineEnding +
    'const child = runScript("/child.js");' + LineEnding +
    'console.log(child.stdout.trim());' + LineEnding;
  { nested runs that start and end inside a loop that runs compiled already }
  NEST_IN_LOOP = 'import { runScript } from "goccia"; const hot = (n) => n + 3; let s = 0;' + LineEnding +
    'for (let i = 0; i < 200; i++) {' + LineEnding +
    '  s += hot(i);' + LineEnding +
    '  if (i % 50 === 49) s += runScript("/child.js").stdout.trim().endsWith(" 12512500") ? 1 : 1000000;' + LineEnding +
    '}' + LineEnding +
    'console.log("root " + jitState(hot) + " " + s);';
  NEST_TIGHT = 'import { runScript } from "goccia"; console.log(runScript("/tight.js").failureKind);';

procedure Expect(const AWhat: string; const R: TGocciaSandboxRunResult; const AOutput: string);
begin
  if not R.Ok or (Trim(R.Output) <> AOutput) then
    Fail(Format('%s: ok=%s output %s, expected %s (%s)', [AWhat, BoolToStr(R.Ok, True), Trim(R.Output), AOutput,
      R.ErrorMessage]));
end;

type
  TSideRun = class(TThread)
  protected
    procedure Execute; override;
  public
    Outcome: TGocciaSandboxRunResult;
  end;

procedure TSideRun.Execute;
var Took: QWord;
begin
  Outcome := RunCase(True, MAIN, 10000, 1000000000, Took);
  { a thread of a host's own gives back what the engine's units keep for it }
  RunThreadvarCleanups;
end;

{ every case, on the engines RunCase gives (Template's clones, or built) }
procedure RunCases(const AEngines: string);
var R: TGocciaSandboxRunResult; Took: QWord; Compiled: string; Sides: array[1..4] of TSideRun; I: Integer;
begin
  {$IFDEF GOCCIA_JIT}Compiled := 'compiled';{$ELSE}Compiled := 'interpreted';{$ENDIF}
  if GetEnvironmentVariable('GOCCIA_JIT') = '0' then Compiled := 'interpreted';
  { the root run and its child compile under the host's limits }
  R := RunCase(True, MAIN, 10000, 1000000000, Took);
  Expect(AEngines + ', CompileRuns', R, 'root ' + Compiled + ' 12512500' + LineEnding +
    'child ' + Compiled + ' 12512500');
  { the caller's compiled code goes on after its nested runs have compiled and freed theirs }
  R := RunCase(True, NEST_IN_LOOP, 10000, 1000000000, Took);
  Expect(AEngines + ', nested runs in a compiled loop', R, 'root ' + Compiled + ' 20504');
  { without the option, nothing compiles }
  R := RunCase(False, MAIN, 10000, 1000000000, Took);
  Expect(AEngines + ', no CompileRuns', R, 'root interpreted 12512500' + LineEnding +
    'child interpreted 12512500');
  { root runs side by side: each compiles }
  for I := Low(Sides) to High(Sides) do Sides[I] := TSideRun.Create(False);
  for I := Low(Sides) to High(Sides) do
  begin
    Sides[I].WaitFor;
    Expect(Format('%s, side by side %d', [AEngines, I]), Sides[I].Outcome, 'root ' + Compiled + ' 12512500' +
      LineEnding + 'child ' + Compiled + ' 12512500');
    Sides[I].Free;
  end;
  { a compiled loop that allocates nothing stops at the deadline, and at the cap }
  R := RunCase(True, TIGHT, 300, 1000000000000, Took);
  if R.FailureKind <> sfkTimeout then
    Fail(AEngines + ', deadline: ' + SandboxFailureKindName(R.FailureKind) + ' ' + R.ErrorMessage)
  else if (Took < 290) or (Took > 1500) then Fail(Format('%s, deadline: the run took %d ms', [AEngines, Took]));
  R := RunCase(True, NEST_TIGHT, 300, 1000000000000, Took);
  if (R.FailureKind <> sfkTimeout) and (Trim(R.Output) <> 'timeout') then
    Fail(AEngines + ', nested deadline: ' + R.Output + R.ErrorMessage)
  { the nested run gets four fifths of the time (ADR 0400) }
  else if (Took < 230) or (Took > 1500) then Fail(Format('%s, nested deadline: the run took %d ms', [AEngines, Took]));
  R := RunCase(True, TIGHT, 10000, 20000000, Took);
  if Pos('instruction limit', R.ErrorMessage) = 0 then
    Fail(AEngines + ', cap: ' + SandboxFailureKindName(R.FailureKind) + ' ' + R.ErrorMessage);
end;

var
  Settings: TGocciaHostSettings;
begin
  RunCases('built engines');
  { the settings a sandbox run's engine gets (Goccia.Sandbox.Host): timers hidden, a sandbox; the test's profile }
  Settings := DefaultHostSettings;
  Settings.Profile := TestProfile;
  Settings.ExposeTimers := False;
  Settings.Sandbox := True;
  Template := TGocciaEngineTemplate.Create(Settings);
  try
    if EngineCloningSupported and not Template.Available then Fail('template refused: ' + string(Template.Reason));
    RunCases('cloned engines');
  finally
    FreeAndNil(Template);
  end;
  { the thread holds on to its last clone's arena until its next engine, or its end }
  RunThreadvarCleanups;
  if EngineCloneArenasHeld <> 0 then Fail(Format('%d arena(s) still held', [EngineCloneArenasHeld]));
  if Failures > 0 then
  begin
    WriteLn('Sandbox host JIT: ', Failures, ' failures');
    Halt(1);
  end;
  WriteLn('Sandbox host JIT: passed');
end.
