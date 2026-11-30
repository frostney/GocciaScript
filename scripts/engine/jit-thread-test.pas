program JitThreadTest;

{ A run on a thread that does not hold the JIT (JitTakeThread) runs in the interpreter and never enters the JIT: a hot
  function is neither compiled nor counted toward compiling. Before this, such a run went to the JIT's entry on
  every call and loop back edge only to be handed back, slower than a run with GOCCIA_JIT=0. The thread that takes
  the JIT compiles the same code, and the thread that gave it up runs in the interpreter from its next run. }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes,
  SysUtils,
  Goccia.Core,
  Goccia.Embed,
  Goccia.Instructions,
  Goccia.VM;

const
  FIXTURE = 'globalThis.hot = (n) => n + 3;' +
    'let sum = 0; for (let i = 0; i < 5000; i++) sum += hot(i); sum;';

procedure Check(ACondition: Boolean; const AMessage: UnicodeString);
begin
  if not ACondition then raise Exception.Create(AMessage);
end;

{ runs the hot loop on a new engine and returns the hot function's JIT state: 'compiled', or 'interpreted, N entries
  counted'; with ', blocked at creation' when JitBlocked was already set once the engine was made, before its first
  run armed any limit (its preludes run then) }
function RunFixture: UnicodeString;
var
  Engine: TGocciaEngine;
  Profile: TLangProfile;
  RunResult: TGocciaRunResult;
  Closure: TValue;
  T: PFuncTemplate;
  Blocked: Boolean;
begin
  Engine := TGocciaEngine.Create;
  try
    Blocked := JitBlocked;
    Profile := Engine.Profile;
    Profile.ForLoop := True;
    Engine.Profile := Profile;
    Engine.ResultForm := grfString;
    RunResult := Engine.Run('jit-thread.js', FIXTURE);
    Check(RunResult.Ok and (RunResult.ResultText = '12512500'),
      'fixture did not finish: ' + RunResult.ResultText + RunResult.ErrorMessage);
    Check(GetV(GlobalObj, AtomOf('hot'), Closure) and IsObject(Closure) and
      (ObjOf(Closure)^.OKind = okFunction), 'missing fixture bytecode closure');
    T := PFuncTemplate(ObjOf(Closure)^.Native);
    if (T^.JitState = 1) and (T^.Jit <> nil) then Result := 'compiled'
    else Result := UnicodeString(Format('interpreted, %d entries counted', [T^.JitCount]));
    if Blocked then Result := Result + ', blocked at creation';
  finally
    Engine.Free;
  end;
end;

type
  { runs the fixture once without the JIT, then takes the JIT if ATake and runs it again }
  TFixtureThread = class(TThread)
  public
    Take: Boolean;
    Before, After, Failure: UnicodeString;
  protected
    procedure Execute; override;
  end;

procedure TFixtureThread.Execute;
begin
  try
    Before := RunFixture;
    if Take then
    begin
      JitTakeThread;
      After := RunFixture;
    end;
  except
    on E: Exception do Failure := UnicodeString(E.Message);
  end;
end;

function RunThread(ATake: Boolean): TFixtureThread;
begin
  Result := TFixtureThread.Create(True);
  Result.Take := ATake;
  Result.Start;
  Result.WaitFor;
  Check(Result.Failure = '', Result.Failure);
end;

var
  Thread: TFixtureThread;
  Outcome: UnicodeString;
begin
  if GetEnvironmentVariable('GOCCIA_JIT') = '0' then
  begin
    WriteLn('JIT thread: skipped (GOCCIA_JIT=0)');
    Exit;
  end;
  Outcome := RunFixture;
  Check(Outcome = 'compiled', 'the thread that loaded Goccia.VM did not compile: ' + Outcome);

  { another thread, which never takes the JIT }
  Thread := RunThread(False);
  try
    Check(Thread.Before = 'interpreted, 0 entries counted, blocked at creation',
      'a thread without the JIT entered it: ' + Thread.Before);
  finally
    Thread.Free;
  end;

  { another thread takes the JIT: its next run compiles, and this thread's next run is interpreted }
  Thread := RunThread(True);
  try
    Check(Thread.Before = 'interpreted, 0 entries counted, blocked at creation',
      'a thread without the JIT entered it: ' + Thread.Before);
    Check(Thread.After = 'compiled', 'the thread that took the JIT did not compile: ' + Thread.After);
  finally
    Thread.Free;
  end;
  Outcome := RunFixture;
  Check(Outcome = 'interpreted, 0 entries counted, blocked at creation',
    'the thread that gave up the JIT entered it: ' + Outcome);

  JitTakeThread;
  Outcome := RunFixture;
  Check(Outcome = 'compiled', 'the thread that took the JIT back did not compile: ' + Outcome);
  WriteLn('JIT thread: passed');
end.
