program JitThreadTest;

{ The JIT on several threads (ADR 0399). Every thread that runs an engine compiles what runs hot there, at the same time
  as the others, and one that its host keeps in the interpreter (JitInterpretThread) never enters the JIT: a hot
  function is neither compiled nor counted toward compiling.

  - One thread after another: the thread that loaded Goccia.VM, a new one, one kept in the interpreter and let go again.
  - Side by side: THREADS threads make, run and free engines whose scripts reach both tiers, generators, classes,
    getters, `try` blocks, typed arrays and calls from compiled code into a second engine of the thread and back. Each
    thread has a gs of its own, which every callback has to find as the host set it. Each thread's
    numbers differ, so code that reached another thread's or another engine's variables gives a wrong one. Engines end
    at every moment while the others run compiled code.

  Built with heaptrc (-gh), the program shows that an engine's compiled code and its thread's compiler leave nothing on
  the heap. Prints "JIT thread: passed"; an argument is the number of rounds of the second part. }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes,
  SysCall,
  SysUtils,
  Goccia.Core,
  Goccia.Embed,
  Goccia.Handles,
  Goccia.Instructions,
  Goccia.ThreadCleanupRegistry,
  Goccia.VM;

const
  THREADS = 6;
  ROUNDS = 12;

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

function Run(AEngine: TGocciaEngine; const ASource: UnicodeString): UnicodeString;
var
  RunResult: TGocciaRunResult;
begin
  RunResult := AEngine.Run('jit-thread.js', ASource);
  Check(RunResult.Ok, 'a script failed: ' + RunResult.ErrorMessage);
  Result := RunResult.ResultText;
end;

{ whether the function in the global AName of the thread's current engine runs compiled }
function IsCompiled(const AName: UnicodeString): Boolean;
var
  Closure: TValue;
  T: PFuncTemplate;
begin
  Check(GetV(GlobalObj, AtomOf(AName), Closure) and IsObject(Closure) and
    (ObjOf(Closure)^.OKind = okFunction), 'missing fixture bytecode closure ' + AName);
  T := PFuncTemplate(ObjOf(Closure)^.Native);
  Result := (T^.JitState = 1) and (T^.Jit <> nil);
end;

{ ---- one thread after another ---- }

{ runs a hot loop over a new function AName on AEngine and returns that function's JIT state: 'compiled', or
  'interpreted, N entries counted' }
function RunOn(AEngine: TGocciaEngine; const AName: UnicodeString): UnicodeString;
var
  Closure: TValue;
begin
  Result := Run(AEngine,
    'globalThis.' + AName + ' = (n) => n + 3;' +
    'let sum_' + AName + ' = 0; for (let i = 0; i < 5000; i++) sum_' + AName + ' += ' + AName + '(i); sum_' +
    AName + ';');
  Check(Result = '12512500', 'the hot loop gave ' + Result);
  if IsCompiled(AName) then Exit('compiled');
  Check(GetV(GlobalObj, AtomOf(AName), Closure), 'the function is gone');
  Result := UnicodeString(Format('interpreted, %d entries counted',
    [PFuncTemplate(ObjOf(Closure)^.Native)^.JitCount]));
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
  Got: UnicodeString;
begin
  Engine := NewEngine;
  try
    Got := Run(Engine,
      'const add = (a, b) => a + b;' +
      'const run = (n) => { let s = 0; for (let i = 0; i < n; i++) s = add(s, i); return s; };' +
      'let t = 0; for (let k = 0; k < 300; k++) t += run(1000); t;');
    Check(Got = '149850000', 'the inlined call gave ' + Got);
    Check(OptInstalled, 'the optimizing tier compiled nothing');
  finally
    Engine.Free;
  end;
end;

const
  INTERPRETED = 'interpreted, 0 entries counted, blocked at creation';

{ what holds of every thread, whichever ran before it: its engines compile, on a new one and on one it kept over a time
  in the interpreter }
procedure RunThread;
var
  Kept: TGocciaEngine;
  Outcome: UnicodeString;
begin
  Outcome := RunFixture;
  Check(Outcome = 'compiled', 'a thread did not compile: ' + Outcome);
  Kept := NewEngine;
  try
    Outcome := RunOn(Kept, 'hotBefore');
    Check(Outcome = 'compiled', 'the kept engine did not compile: ' + Outcome);
    JitInterpretThread(True);
    Outcome := RunOn(Kept, 'hotBetween');
    Check(Outcome = 'interpreted, 0 entries counted', 'a thread kept in the interpreter entered the JIT: ' + Outcome);
    Outcome := RunFixture;
    Check(Outcome = INTERPRETED, 'a thread kept in the interpreter entered the JIT on a new engine: ' + Outcome);
    JitInterpretThread(False);
    Outcome := RunOn(Kept, 'hotAfter');
    Check(Outcome = 'compiled', 'a thread let go of the interpreter did not compile: ' + Outcome);
  finally
    Kept.Free;
  end;
  RunInlined;
end;

{ ---- side by side ---- }

type
  { a thread's work; Seed makes its numbers its own }
  TWork = class(TThread)
  private
    FSeed: Integer;
    FInner: TGocciaEngine;
    FHostGs: QWord;   { what the thread's gs points at }
    procedure RunEngines(ARound: Integer);
  protected
    procedure Execute; override;
  public
    Failure: UnicodeString;
    Alone: Boolean;
  end;

var
  Waiting: Integer;
  RoundCount: Integer = ROUNDS;

const
  SYS_ARCH_PRCTL = 158;
  ARCH_SET_GS = $1001;
  ARCH_GET_GS = $1004;

function GsBase: QWord;
begin
  Result := 0;
  Check(Do_SysCall(SYS_ARCH_PRCTL, ARCH_GET_GS, TSysParam(@Result)) = 0, 'arch_prctl(ARCH_GET_GS) failed');
end;

{ the host function `other` of a thread's outer engine: the inner engine's compiled function on the script's number }
procedure Other(const AValues: IGocciaValues; AData: Pointer; const AThis: TGocciaHandle;
  const AArgs: array of TGocciaHandle; var AResult: TGocciaHandle);
var
  Inner: IGocciaValues;
  Scope: TGocciaHandleScope;
  Sum, N: Double;
begin
  Check(GsBase = QWord(@TWork(AData).FHostGs), 'a callback found another gs than the host set');
  N := AValues.ToNumber(AArgs[0]);
  Inner := TWork(AData).FInner.Values;
  Scope := Inner.OpenScope;
  try
    Sum := Inner.ToNumber(Inner.Call(Inner.GetProperty(Inner.GlobalObject, 'step'), Inner.Undefined,
      [Inner.NewNumber(N)]));
  finally
    Inner.CloseScope(Scope);
  end;
  AResult := AValues.NewNumber(Sum);
end;

const
  { both tiers' work, with a result that S decides. `other` is the host's when there is one }
  WORK: UnicodeString =
    'const S = %d;' +
    'class Point { #x; constructor(x) { this.#x = x; this.y = S; } get x() { return this.#x + this.y; } }' +
    'class Moved extends Point { constructor(x) { super(x); this.z = x; } sum() { return this.x + this.z; } }' +
    'const { count } = { *count(n) { for (let i = 0; i < n; i++) yield i * S; } };' +
    'const add = (a, b) => a + b;' +
    'const loop = (n) => { let s = 0; for (let i = 0; i < n; i++) s = add(s, i %% 7); return s; };' +
    'const caught = (n) => { let c = 0; for (let i = 0; i < n; i++) { try { if (i %% 5 === 0) throw i; c += 2; } catch (e) { c += e; } finally { c++; } } return c; };' +
    'const floats = new Float64Array(64);' +
    'let points = 0, steps = 0, sums = 0, throws = 0, text = 0, visits = 0;' +
    'for (let i = 0; i < 400; i++) points += new Moved(i).sum();' +
    'for (let k = 0; k < 40; k++) for (const v of count(25)) steps += v;' +
    'for (let k = 0; k < 60; k++) sums += loop(500);' +
    'for (let k = 0; k < 40; k++) throws += caught(20);' +
    'for (let k = 0; k < 40; k++) for (let i = 0; i < 64; i++) floats[i] += i * 0.5 + S;' +
    'for (let i = 0; i < 300; i++) text += ("k" + S + i).length;' +
    'if (globalThis.other) for (let i = 0; i < 200; i++) visits += other(i) - i;' +
    'globalThis.loop = loop; [S, points, steps, sums, throws, floats[63], text, visits].join();';
  { the inner engine's: a function that is hot, and a count of its calls }
  STEP: UnicodeString =
    'globalThis.S = %d; globalThis.calls = 0; const twice = (n) => { let r = 0; for (let i = 0; i < 2; i++) r += n; return r; };' +
    'globalThis.step = (n) => { calls++; return twice(n) - n + S; }; for (let i = 0; i < 100; i++) step(i); calls;';

{ what WORK gives for S, with AVisits what each call of `other` adds }
function Expected(S, AVisits: Integer): UnicodeString;
var
  I, Points, Steps, Sums, Text: Integer;
begin
  Points := 0; Steps := 0; Sums := 0; Text := 0;
  for I := 0 to 399 do Inc(Points, I + S + I);
  for I := 0 to 24 do Inc(Steps, I * S * 40);
  for I := 0 to 499 do Inc(Sums, (I mod 7) * 60);
  for I := 0 to 299 do Inc(Text, 1 + Length(IntToStr(S)) + Length(IntToStr(I)));
  { caught(20): 20 for each finally, 2 for each of 16, and 0 + 5 + 10 + 15 }
  Result := UnicodeString(Format('%d,%d,%d,%d,%d,%d,%d,%d', [S, Points, Steps, Sums, 40 * 82, 40 * 63 div 2 + 40 * S, Text,
    200 * AVisits]));
end;

procedure TWork.RunEngines(ARound: Integer);
var
  Outer: TGocciaEngine;
  F: TGocciaHandle;
  Got, Want: UnicodeString;
  S, I: Integer;
begin
  S := FSeed * 100 + ARound;
  FInner := NewEngine;
  try
    Got := Run(FInner, UnicodeString(Format(string(STEP), [S + 7])));
    Check(Got = '100', 'the inner engine counted ' + Got);
    Check(IsCompiled('step'), 'the inner engine''s hot function was not compiled');
    { an engine that compiled and ends before the thread's other one: what they share stays }
    Outer := NewEngine;
    try
      Got := Run(Outer, UnicodeString(Format(string(WORK), [S])));
      Want := Expected(S, 0);
      Check(Got = Want, 'gave ' + Got + ', not ' + Want);
      Check(IsCompiled('loop'), 'the hot loop''s function was not compiled');
      Check(OptInstalled, 'the optimizing tier compiled nothing');
    finally
      Outer.Free;
    end;
    { compiled code of one engine that calls the host, which calls compiled code of the other }
    Outer := NewEngine;
    try
      F := Outer.Values.NewFunction('other', 1, Other, Self);
      Outer.Values.DefineGlobal('other', F);
      Outer.Values.Release(F);
      for I := 1 to 2 do
      begin
        Got := Run(Outer, '{' + UnicodeString(Format(string(WORK), [S + I])) + '}');
        Want := Expected(S + I, S + 7);
        Check(Got = Want, 'with calls between engines gave ' + Got + ', not ' + Want);
      end;
      Got := Run(FInner, 'calls');
      Check(Got = '500', 'the inner engine counted ' + Got + ' calls, not 500');
    finally
      Outer.Free;
    end;
    Got := Run(FInner, 'step(1)');
    Check(Got = UnicodeString(IntToStr(S + 8)), 'the inner engine gave ' + Got + ' after the outer one ended');
  finally
    FreeAndNil(FInner);
  end;
end;

procedure TWork.Execute;
var
  I: Integer;
begin
  try
    if Alone then RunThread
    else
    begin
      { all start together: the first compilations of the threads overlap }
      Check(Do_SysCall(SYS_ARCH_PRCTL, ARCH_SET_GS, TSysParam(@FHostGs)) = 0, 'arch_prctl(ARCH_SET_GS) failed');
      InterlockedDecrement(Waiting);
      while InterlockedCompareExchange(Waiting, 0, 0) > 0 do ThreadSwitch;
      for I := 1 to RoundCount do
      begin
        RunEngines(I);
        Check(GsBase = QWord(@FHostGs), 'the engines changed the host''s gs');
      end;
      Do_SysCall(SYS_ARCH_PRCTL, ARCH_SET_GS, 0);
    end;
  except
    on E: Exception do Failure := UnicodeString(E.Message);
  end;
  { as a host does at the end of an engine thread }
  RunThreadvarCleanups;
end;

procedure RunAlone;
var
  Thread: TWork;
begin
  Thread := TWork.Create(True);
  try
    Thread.Alone := True;
    Thread.Start;
    Thread.WaitFor;
    Check(Thread.Failure = '', 'on a new thread: ' + Thread.Failure);
  finally
    Thread.Free;
  end;
end;

procedure RunSideBySide;
var
  Work: array[1..THREADS] of TWork;
  I: Integer;
  Failures: UnicodeString;
begin
  Waiting := THREADS;
  Failures := '';
  for I := 1 to THREADS do
  begin
    Work[I] := TWork.Create(True);
    Work[I].FSeed := I;
  end;
  for I := 1 to THREADS do Work[I].Start;
  for I := 1 to THREADS do
  begin
    Work[I].WaitFor;
    if Work[I].Failure <> '' then
      Failures := Failures + UnicodeString(Format(' thread %d: ', [I])) + Work[I].Failure;
    Work[I].Free;
  end;
  Check(Failures = '', 'side by side:' + Failures);
end;

begin
  if GetEnvironmentVariable('GOCCIA_JIT') = '0' then
  begin
    WriteLn('JIT thread: skipped (GOCCIA_JIT=0)');
    Exit;
  end;
  if ParamCount > 0 then RoundCount := StrToInt(ParamStr(1));
  RunThread;
  RunAlone;
  RunThread;
  RunSideBySide;
  WriteLn('JIT thread: passed');
end.
