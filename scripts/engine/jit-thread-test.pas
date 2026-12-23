program JitThreadTest;

{ A run on a thread that does not hold the JIT (JitTakeThread) runs in the interpreter and never enters the JIT: a hot
  function is neither compiled nor counted toward compiling. Before this, such a run went to the JIT's entry on
  every call and loop back edge only to be handed back, slower than a run with GOCCIA_JIT=0. The thread that takes
  the JIT compiles the same code, and the thread that gave it up runs in the interpreter from its next run, on the
  engine it kept and on a new one. Built with heaptrc (-gh), the program shows that an engine's compiled code leaves
  nothing on the heap. }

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

function NewEngine: TGocciaEngine;
var Profile: TLangProfile;
begin
  Result := TGocciaEngine.Create;
  Profile := Result.Profile;
  Profile.ForLoop := True;
  Result.Profile := Profile;
  Result.ResultForm := grfString;
end;

{ runs a hot loop over a new function AName on AEngine and returns that function's JIT state: 'compiled', or
  'interpreted, N entries counted' }
function RunOn(AEngine: TGocciaEngine; const AName: UnicodeString): UnicodeString;
var
  RunResult: TGocciaRunResult;
  Closure: TValue;
  T: PFuncTemplate;
begin
  RunResult := AEngine.Run('jit-thread-' + AName + '.js',
    'globalThis.' + AName + ' = (n) => n + 3;' +
    'let sum_' + AName + ' = 0; for (let i = 0; i < 5000; i++) sum_' + AName + ' += ' + AName + '(i); sum_' +
    AName + ';');
  Check(RunResult.Ok and (RunResult.ResultText = '12512500'),
    'fixture did not finish: ' + RunResult.ResultText + RunResult.ErrorMessage);
  Check(GetV(GlobalObj, AtomOf(AName), Closure) and IsObject(Closure) and
    (ObjOf(Closure)^.OKind = okFunction), 'missing fixture bytecode closure');
  T := PFuncTemplate(ObjOf(Closure)^.Native);
  if (T^.JitState = 1) and (T^.Jit <> nil) then Result := 'compiled'
  else Result := UnicodeString(Format('interpreted, %d entries counted', [T^.JitCount]));
end;

{ RunOn a new engine; with ', blocked at creation' when JitBlocked was already set once the engine was made, before
  its first run armed any limit (its preludes run then) }
function RunFixture: UnicodeString;
var
  Engine: TGocciaEngine;
  Blocked: Boolean;
begin
  Engine := NewEngine;
  try
    Blocked := JitBlocked;
    Result := RunOn(Engine, 'hot');
    if Blocked then Result := Result + ', blocked at creation';
  finally
    Engine.Free;
  end;
end;

{ a call inlined by the optimizing tier: its guard reads a closure cell, which must go with the engine (#3174) }
procedure RunInlined;
var
  Engine: TGocciaEngine;
  RunResult: TGocciaRunResult;
begin
  Engine := NewEngine;
  try
    RunResult := Engine.Run('jit-thread-inlined.js',
      'const add = (a, b) => a + b;' +
      'const run = (n) => { let s = 0; for (let i = 0; i < n; i++) s = add(s, i); return s; };' +
      'let t = 0; for (let k = 0; k < 300; k++) t += run(1000); t;');
    Check(RunResult.Ok and (RunResult.ResultText = '149850000'),
      'the inlined call did not finish: ' + RunResult.ResultText + RunResult.ErrorMessage);
    Check(OptInstalled, 'the optimizing tier compiled nothing');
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
      RunInlined;
    end;
  except
    on E: Exception do Failure := UnicodeString(E.Message);
  end;
  { as a host does at the end of an engine thread }
  RunThreadvarCleanups;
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
  Kept: TGocciaEngine;
  Outcome: UnicodeString;
begin
  if GetEnvironmentVariable('GOCCIA_JIT') = '0' then
  begin
    WriteLn('JIT thread: skipped (GOCCIA_JIT=0)');
    Exit;
  end;
  { an engine this thread keeps across the hand-off below }
  Kept := NewEngine;
  try
    Outcome := RunOn(Kept, 'hotBefore');
    Check(Outcome = 'compiled', 'the thread that loaded Goccia.VM did not compile: ' + Outcome);

    { another thread, which never takes the JIT }
    Thread := RunThread(False);
    try
      Check(Thread.Before = 'interpreted, 0 entries counted, blocked at creation',
        'a thread without the JIT entered it: ' + Thread.Before);
    finally
      Thread.Free;
    end;

    { another thread takes the JIT: its next run compiles, and this thread's next run is interpreted, on the engine
      it kept (its limits armed and disarmed again) and on a new one }
    Thread := RunThread(True);
    try
      Check(Thread.Before = 'interpreted, 0 entries counted, blocked at creation',
        'a thread without the JIT entered it: ' + Thread.Before);
      Check(Thread.After = 'compiled', 'the thread that took the JIT did not compile: ' + Thread.After);
    finally
      Thread.Free;
    end;
    Outcome := RunOn(Kept, 'hotAfter');
    Check(Outcome = 'interpreted, 0 entries counted',
      'the thread that gave up the JIT entered it on the engine it kept: ' + Outcome);
  finally
    Kept.Free;
  end;
  Outcome := RunFixture;
  Check(Outcome = 'interpreted, 0 entries counted, blocked at creation',
    'the thread that gave up the JIT entered it on a new engine: ' + Outcome);

  JitTakeThread;
  Outcome := RunFixture;
  Check(Outcome = 'compiled', 'the thread that took the JIT back did not compile: ' + Outcome);
  RunInlined;
  WriteLn('JIT thread: passed');
end.
