program SandboxHostJitTest;

{ TGocciaSandboxHost.CompileRootRuns (ADR 0221): the root run's thread claims the JIT, so its hot code runs compiled
  under the instruction cap and deadline the host sets, and stops at either in time; a runScript child, on a thread
  of its own, stays interpreted; the claim is free again once the run ends. Without the option the root run is
  interpreted. Prints "Sandbox host JIT: passed". }

{$mode delphiunicode}{$H+}
{$IF defined(CPUX86_64) and defined(LINUX)}{$DEFINE GOCCIA_JIT}{$IFEND}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes,
  SysUtils,

  Goccia.CLI.SandboxHost,
  Goccia.Core,
  Goccia.Embed,
  Goccia.Instructions,
  Goccia.Sandbox,
  Goccia.Sandbox.Context,
  Goccia.VM;

type
  TFixture = class
    procedure Configure(const ARun: TGocciaSandboxRun);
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

procedure TFixture.Configure(const ARun: TGocciaSandboxRun);
var Err: UnicodeString; P: TLangProfile;
begin
  P := ARun.Engine.Profile;
  P.ForLoop := True;
  ARun.Engine.Profile := P;
  if not ARun.Engine.PrepareHost(Err) then Fail('PrepareHost: ' + string(Err));
  PushRoot(NewNativeFunction(@JitStateNative, 'jitState', 1));
  try
    if not InjectGlobalBinding('jitState', RootAt(TempTop - 1)) then Fail('inject jitState');
  finally
    PopRoots(1);
  end;
end;

const
  HOT = 'const hot = (n) => n + 3; let s = 0; for (let i = 0; i < 5000; i++) s += hot(i);' + LineEnding;

function RunCase(ACompile: Boolean; const AMain: string; ATimeoutMs: Integer; AMaxInstructions: Int64;
  out ATook: QWord): TGocciaSandboxRunResult;
var Host: TGocciaSandboxHost; Fixture: TFixture; T0: QWord;
begin
  Fixture := TFixture.Create;
  Host := TGocciaSandboxHost.Create(DEFAULT_SANDBOX_BYTE_QUOTA, DEFAULT_SANDBOX_NODE_QUOTA);
  try
    Host.Context.Fs.WriteAllText('/main.js', AMain);
    Host.Context.Fs.WriteAllText('/child.js', HOT + 'console.log("child " + jitState(hot) + " " + s);');
    Host.TimeoutMilliseconds := ATimeoutMs;
    Host.MaxInstructions := AMaxInstructions;
    Host.CompileRootRuns := ACompile;
    Host.OnConfigureEngine := Fixture.Configure;
    T0 := GetTickCount64;
    Result := Host.Run('/main.js');
    ATook := GetTickCount64 - T0;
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
  TIGHT = 'let i = 0; for (;;) { i = (i + 1) | 0; }';

procedure Expect(const AWhat: string; const R: TGocciaSandboxRunResult; const AOutput: string);
begin
  if not R.Ok or (Trim(R.Output) <> AOutput) then
    Fail(Format('%s: ok=%s output %s, expected %s (%s)', [AWhat, BoolToStr(R.Ok, True), Trim(R.Output), AOutput,
      R.ErrorMessage]));
end;

var
  R: TGocciaSandboxRunResult;
  Took: QWord;
  Compiled: string;
begin
  {$IFDEF GOCCIA_JIT}Compiled := 'compiled';{$ELSE}Compiled := 'interpreted';{$ENDIF}
  if GetEnvironmentVariable('GOCCIA_JIT') = '0' then Compiled := 'interpreted';
  { the root run compiles under the host's limits; its child does not }
  R := RunCase(True, MAIN, 10000, 1000000000, Took);
  Expect('CompileRootRuns', R, 'root ' + Compiled + ' 12512500' + LineEnding + 'child interpreted 12512500');
  { without the option, nothing compiles }
  R := RunCase(False, MAIN, 10000, 1000000000, Took);
  Expect('no CompileRootRuns', R, 'root interpreted 12512500' + LineEnding + 'child interpreted 12512500');
  { the claim went back after each run }
  {$IFDEF GOCCIA_JIT}
  if not JitClaimThread then Fail('the root run kept the JIT claim')
  else JitReleaseThread;
  {$ENDIF}
  { a compiled loop that allocates nothing stops at the deadline, and at the cap }
  R := RunCase(True, TIGHT, 300, 1000000000000, Took);
  if R.FailureKind <> sfkTimeout then Fail('deadline: ' + SandboxFailureKindName(R.FailureKind) + ' ' + R.ErrorMessage)
  else if (Took < 290) or (Took > 1500) then Fail(Format('deadline: the run took %d ms', [Took]));
  R := RunCase(True, TIGHT, 10000, 20000000, Took);
  if Pos('instruction limit', R.ErrorMessage) = 0 then
    Fail('cap: ' + SandboxFailureKindName(R.FailureKind) + ' ' + R.ErrorMessage);
  if Failures > 0 then
  begin
    WriteLn('Sandbox host JIT: ', Failures, ' failures');
    Halt(1);
  end;
  WriteLn('Sandbox host JIT: passed');
end.
