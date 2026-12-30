program VirtualTimersTest;

{ TGocciaEngine.VirtualTimers (ADR 0426, GocciaRunner's --virtual-timers): the script's clocks go on by what its timers
  waited, an interval that nothing clears keeps the run going, the time of a nested sandbox run passes for its caller,
  and an engine without it keeps its clocks and ends once only intervals are left. A nested run's time passes for its
  caller however the nested run ended, and also for a caller without it. The engines are deterministic, so
  every expected time is exact, but for those on the system's clocks. Prints "Virtual timers: passed".

  Run it: scripts/engine/unit-fpc.sh engine -obuild/virtual-timers-test scripts/engine/virtual-timers-test.pas &&
    build/virtual-timers-test }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes, SysUtils,
  Goccia.Embed,
  Goccia.HostEnvironment,
  Goccia.Sandbox.Context,
  Goccia.Sandbox.Host;

const
  DAY = 'const day = 86400000; const sleep = (ms) => new Promise((resolve) => setTimeout(resolve, ms)); ';
  READ = 'const read = () => [Date.now(), Temporal.Now.instant().epochMilliseconds, performance.now(), ' +
    'new Event("x").timeStamp].join(); ';

type
  TNested = class
    VirtualTimers, ChildAlone: Boolean;
    procedure Configure(const ARun: TGocciaSandboxRun);
  end;

procedure Check(ACondition: Boolean; const AMessage: UnicodeString);
begin
  if not ACondition then raise Exception.Create(string(AMessage));
end;

function NewEngine(AVirtualTimers: Boolean; ADeterministic: Boolean = True): TGocciaEngine;
begin
  Result := TGocciaEngine.Create;
  Result.SourceKind := gskModule;
  Result.ResultForm := grfString;
  Result.Deterministic := ADeterministic;
  Result.VirtualTimers := AVirtualTimers;
end;

procedure CheckRun(const AWhat: UnicodeString; AEngine: TGocciaEngine; const ASource, AExpected: UnicodeString);
var
  R: TGocciaRunResult;
begin
  R := AEngine.Run('/main.mjs', ASource);
  Check(R.Ok and (R.ResultText = AExpected), AWhat + ': ' + R.ResultText + R.ErrorMessage + ', want ' + AExpected);
end;

procedure CheckClocks;
var
  Engine: TGocciaEngine;
begin
  Engine := NewEngine(True);
  try
    CheckRun('three days', Engine, DAY + READ + 'const before = read(); await sleep(3 * day); `${before} ${read()}`;',
      '0,0,0,0 259200000,259200000,259200000,259200000');
    { the time a run waited has passed for the next one on the engine }
    CheckRun('the next run', Engine, 'await new Promise((resolve) => setTimeout(resolve, 5)); String(Date.now());', '259200005');
    CheckRun('a signal''s deadline', Engine, 'const signal = AbortSignal.timeout(1000);' +
      'await new Promise((resolve) => signal.addEventListener("abort", resolve)); String(Date.now());', '259201005');
    { the mocked clock is the fake timers' own, and the clock under it stands still while they are advanced }
    CheckRun('fake timers', Engine, 'import { advanceTimersByTime, useFakeTimers, useRealTimers } from "goccia:timers";' +
      'const start = Date.now(); useFakeTimers(); setTimeout(() => {}, 10); advanceTimersByTime(20);' +
      'const mocked = Date.now() - start; useRealTimers(); [mocked, Date.now() - start].join();', '20,0');
    { a timer of the host's fires under them, and its time passes }
    CheckRun('a signal''s deadline under fake timers', Engine, 'import { useFakeTimers, useRealTimers } from "goccia:timers";' +
      'const start = Date.now(); useFakeTimers(); const signal = AbortSignal.timeout(1000);' +
      'await new Promise((resolve) => signal.addEventListener("abort", resolve)); useRealTimers();' +
      'String(Date.now() - start);', '1000');
    { past the last instant that the clocks count to they stand still, and the timers still run in order }
    CheckRun('the last instant', Engine, 'for (const _ of Array(6000).keys()) ' +
      'await new Promise((resolve) => setTimeout(resolve, 2 ** 31 - 1)); const last = Date.now();' +
      'await new Promise((resolve) => setTimeout(resolve, 1000)); [last, Date.now() - last].join();', '9223372036854,0');
  finally
    Engine.Free;
  end;
  { the clocks belong to the engine that waited }
  Engine := NewEngine(True);
  try
    CheckRun('a new engine', Engine, 'String(Date.now());', '0');
  finally
    Engine.Free;
  end;
  { on the system's clocks too: at least what was waited, and less than an hour of real time more }
  Engine := NewEngine(True, False);
  try
    CheckRun('the system''s clocks', Engine, DAY +
      'const wall = Date.now(), steady = performance.now(); await sleep(3 * day);' +
      '[Date.now() - wall, performance.now() - steady].map((ms) => ms >= 3 * day && ms < 3 * day + 3600000).join();',
      'true,true');
  finally
    Engine.Free;
  end;
end;

{ a deterministic engine that its host runs in steps: a step's wait moves the clocks }
procedure CheckSteps;
var
  Engine: TGocciaEngine;
  R: TGocciaRunResult;
begin
  Engine := NewEngine(True);
  try
    R := Engine.Start('/main.mjs', 'setTimeout(() => { globalThis.at = Date.now(); }, 5000);');
    while R.Ok and R.HasPending do R := Engine.RunPending(-1);
    Check(R.Ok, 'steps: ' + R.ErrorMessage);
    CheckRun('steps', Engine, '[at, Date.now()].join();', '5000,5000');
  finally
    Engine.Free;
  end;
end;

procedure CheckIntervals;
const
  THREE = 'let ticks = 0; await new Promise((resolve) => { const id = setInterval(() => { if (++ticks === 3) { ' +
    'clearInterval(id); resolve(); } }, 1000); }); [ticks, Date.now()].join();';
var
  Engine: TGocciaEngine;
  R: TGocciaRunResult;
begin
  Engine := NewEngine(True);
  try
    CheckRun('an awaited interval', Engine, THREE, '3,3000');
    CheckRun('an interval alone', Engine, 'globalThis.ticks = 0; const id = setInterval(() => { ' +
      'if (++ticks === 5) clearInterval(id); }, 1000); 0;', '0');
    CheckRun('its ticks', Engine, '[ticks, Date.now()].join();', '5,8000');
    R := Engine.Run('/main.mjs', 'setInterval(() => {}, 1000); 0;');
    Check(not R.Ok and (Pos('Error: Timer limit reached: 10000 timers', R.ErrorMessage) = 1),
      'an endless interval: ' + R.ResultText + R.ErrorMessage);
    CheckRun('a run after it', Engine, 'let ran = false; await new Promise((resolve) => setTimeout(resolve, 1)); "ran";', 'ran');
  finally
    Engine.Free;
  end;
end;

{ what an embedder's engine does that did not ask for it }
procedure CheckWithout;
var
  Engine: TGocciaEngine;
  R: TGocciaRunResult;
begin
  Engine := NewEngine(False);
  try
    CheckRun('a wait without it', Engine, DAY + 'await sleep(3 * day); String(Date.now());', '0');
    CheckRun('an interval without it', Engine, 'globalThis.ticks = 0; setInterval(() => { ticks++; }, 1000); 0;', '0');
    CheckRun('its ticks', Engine, 'String(ticks);', '0');
    R := Engine.Run('/main.mjs', 'await new Promise((resolve) => setInterval(resolve, 1000));');
    Check(not R.Ok and (Pos('await: Promise did not settle', R.ErrorMessage) > 0),
      'an awaited interval without it: ' + R.ResultText + R.ErrorMessage);
  finally
    Engine.Free;
  end;
end;

procedure TNested.Configure(const ARun: TGocciaSandboxRun);
begin
  if ARun.Parent <> nil then
  begin
    if ChildAlone then ARun.Engine.VirtualTimers := True;
    Exit;
  end;
  ARun.Engine.ExposeTimers := True;
  ARun.Engine.VirtualTimers := VirtualTimers;
end;

{ /main.mjs runs /child.mjs, and the console has AExpected }
procedure CheckPrograms(const AWhat: string; ADeterministic, AVirtualTimers, AChildAlone: Boolean; const AMain, AChild,
  AExpected: string);
var
  Host: TGocciaSandboxHost;
  Nested: TNested;
  R: TGocciaSandboxRunResult;

  procedure Write(const APath, AText: string);
  begin
    Host.Context.StoreFile(APath, TEncoding.UTF8.GetBytes(UnicodeString(AText)));
  end;

begin
  Nested := TNested.Create;
  Nested.VirtualTimers := AVirtualTimers;
  Nested.ChildAlone := AChildAlone;
  Host := TGocciaSandboxHost.Create(0, 0, TGocciaSandboxTimersClock.Create(TGocciaHostEnvironment.DeterministicClock));
  try
    Host.Deterministic := ADeterministic;
    Host.OnConfigureEngine := Nested.Configure;
    Write('/child.mjs', AChild);
    Write('/main.mjs', AMain);
    R := Host.Run('/main.mjs');
    Check(R.Ok and (Trim(R.Output) = AExpected),
      UnicodeString(AWhat + ': ' + R.Output + R.ErrorMessage + ', want ' + AExpected));
  finally
    Host.Free;
    Nested.Free;
  end;
end;

{ a nested run starts at its caller's time and its caller goes on at the end of the nested run's; the files' times are
  that clock's }
procedure CheckNested(AVirtualTimers: Boolean; const AExpected: string);
begin
  CheckPrograms('a nested run', True, AVirtualTimers, False,
    'import { runScript } from "goccia"; let ticks = 0;' +
    'const id = setInterval(() => { ticks++; }, 1000);' +
    'await new Promise((resolve) => setTimeout(resolve, 2500)); const before = [Date.now(), ticks].join();' +
    'const child = runScript("/child.mjs").result; const after = Date.now();' +
    'await new Promise((resolve) => setTimeout(resolve, 1500)); clearInterval(id);' +
    'console.log([before, child, after, Date.now(), ticks].join(" "));',
    'import fs from "fs"; const start = Date.now();' +
    'await new Promise((resolve) => setTimeout(resolve, 5000)); fs.writeFileSync("/out.txt", "x");' +
    '[start, Date.now(), fs.statSync("/out.txt").mtimeMs].join();', AExpected);
end;

procedure CheckNestedEnds;
const
  WAIT = 'await new Promise((resolve) => setTimeout(resolve, 5000)); ';
begin
  CheckPrograms('a nested run that fails', True, True, False,
    'import { runScript } from "goccia"; ' + WAIT + 'const { ok } = runScript("/child.mjs");' +
    'console.log(ok, Date.now());', WAIT + 'throw new Error("after its wait");', 'false 10000');
  CheckPrograms('a nested run with it alone', True, False, True,
    'import { runScript } from "goccia"; ' + WAIT + 'const before = Date.now(); runScript("/child.mjs");' +
    'console.log(before, Date.now());', WAIT, '0 5000');
  { performance.now() counts from the nested run's own start, which is after its caller's three days }
  CheckPrograms('a nested run''s time origin', False, True, False,
    'import { runScript } from "goccia"; await new Promise((resolve) => setTimeout(resolve, 259200000));' +
    'console.log(runScript("/child.mjs").result);', 'performance.now() < 259200000;', 'true');
end;

{ an engine of the host's own, in steps in real time: the hour that a nested run waited does not hold up the timer that
  its caller starts next }
procedure CheckNestedInSteps;
var
  Host: TGocciaSandboxHost;
  Engine: TGocciaEngine;
  R: TGocciaRunResult;
  Began: QWord;
begin
  Host := TGocciaSandboxHost.Create(0, 0);
  Engine := NewEngine(True, False);
  try
    Host.Attach(Engine);
    Host.Context.StoreFile('/child.mjs', TEncoding.UTF8.GetBytes(
      UnicodeString('await new Promise((resolve) => setTimeout(resolve, 3600000));')));
    Began := GetTickCount64;
    R := Engine.Start('/main.mjs', 'import { runScript } from "goccia"; globalThis.fired = false;' +
      'setTimeout(() => { runScript("/child.mjs"); setTimeout(() => { fired = true; }, 100); }, 1);');
    while R.Ok and R.HasPending and (GetTickCount64 - Began < 60000) do R := Engine.RunPending(1000);
    Check(R.Ok and not R.HasPending, 'a timer after a nested run in steps is still waiting: ' + R.ErrorMessage);
    CheckRun('a timer after a nested run in steps', Engine, 'String(fired);', 'true');
  finally
    Engine.Free;
    Host.Free;
  end;
end;

begin
  try
    CheckClocks;
    CheckSteps;
    CheckIntervals;
    CheckWithout;
    { the ticks at 1000 and 2000, one for those that fell due in the nested run, and the one a period later }
    CheckNested(True, '2500,2 2500,7500,7500 7500 9000 4');
    CheckNested(False, '0,2 0,0,0 0 0 3');
    CheckNestedEnds;
    CheckNestedInSteps;
    WriteLn('Virtual timers: passed');
  except
    on E: Exception do
    begin
      WriteLn('FAIL: ', E.Message);
      ExitCode := 1;
    end;
  end;
end.
