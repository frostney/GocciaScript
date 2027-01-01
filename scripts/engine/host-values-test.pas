program HostValuesTest;

{ What a host sets up with values of its engine (docs/embedding.md): promises that it settles, pointers it ties to
  objects, modules made of an object, a function that loads the others, one that answers fetch(), and being told of
  unhandled rejections. Each is held by the engine alone while collections move and free what is around it, so CI also
  runs it with a verified heap and a small nursery (GOCCIA_GC_VERIFY, GOCCIA_NURSERY_KB). Prints "Host values: passed". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  SysUtils,
  Goccia.Capabilities,
  Goccia.CapabilityAudit,
  Goccia.Embed,
  Goccia.Handles;

type
  THost = class
  public
    Engine: TGocciaEngine;
    V: IGocciaValues;
    Rejected: string;
    { a rejection or an audit ends the script }
    Stops: Boolean;
    { an audit whose reason starts so ends it }
    StopsAt: string;
    constructor Create;
    destructor Destroy; override;
    { AInSteps: only what is ready runs }
    function Run(const ASource: UnicodeString; AInSteps: Boolean = False): TGocciaRunResult;
    { ASource's value as text, once the promise callbacks that are ready have run }
    function Ask(const ASource: UnicodeString): string;
    function Value(const ASource: UnicodeString): TGocciaHandle;
    procedure Rejection(const AReason: TGocciaHandle);
    procedure Audit(const AEvent: TGocciaCapabilityAuditEvent);
    { the line says what it does }
    procedure Console(const AMethod, ALine: UnicodeString);
  end;

const
  { garbage enough for a collection now and then, and at each use with a small nursery }
  SOME_LITTER = 'for (const i of Array(2000).keys()) globalThis.litter = { a: [i], b: "x" + i }; litter = null; ';
  { and enough to collect the young and the old }
  LITTER = 'for (const i of Array(20000).keys()) globalThis.litter = { a: [i], b: "x" + i }; litter = null; ';
  { until something stops it }
  ENDLESS = 'for (const _ of { [Symbol.iterator]: () => ({ next: () => ({}) }) }) {}';

var
  CleanedUp: Integer;
  { the scripts run so far, for their file names }
  Runs: Integer;

procedure Check(ACondition: Boolean; const AMessage: string);
begin
  if not ACondition then raise Exception.Create(AMessage);
end;

procedure Expect(const AActual, AExpected, AWhat: string);
begin
  Check(AActual = AExpected, AWhat + ': expected "' + AExpected + '", got "' + AActual + '"');
end;

constructor THost.Create;
begin
  inherited Create;
  Engine := TGocciaEngine.Create;
  Engine.ResultForm := grfValue;
  Engine.Capabilities := TGocciaCapabilities.None.Allow(gcNet, 'api.example.com');
  V := Engine.Values;
end;

destructor THost.Destroy;
begin
  Engine.Free;
  inherited Destroy;
end;

function THost.Run(const ASource: UnicodeString; AInSteps: Boolean): TGocciaRunResult;
var Name: string;
begin
  { a module of its own each time: a name stands for one module }
  Inc(Runs);
  Name := Format('host-values-%d.js', [Runs]);
  if AInSteps then Result := Engine.Start(Name, ASource)
  else Result := Engine.Run(Name, ASource);
end;

function THost.Value(const ASource: UnicodeString): TGocciaHandle;
var R: TGocciaRunResult;
begin
  R := Run(ASource, True);
  Check(R.Ok, string(ASource) + ': ' + string(R.ErrorMessage));
  Result := R.Value;
end;

function THost.Ask(const ASource: UnicodeString): string;
var H: TGocciaHandle;
begin
  H := Value(ASource);
  Result := string(V.ToText(H));
  V.Release(H);
end;

procedure THost.Rejection(const AReason: TGocciaHandle);
begin
  Rejected := Rejected + string(V.ToText(AReason)) + ';';
  if Stops then raise EGocciaHostStop.Create('told');
end;

procedure THost.Audit(const AEvent: TGocciaCapabilityAuditEvent);
begin
  if Stops or ((StopsAt <> '') and AEvent.Reason.StartsWith(StopsAt)) then
    raise EGocciaHostStop.Create('no room for the audit');
end;

procedure CountCleanUp(AData: Pointer);
begin
  Inc(CleanedUp, PtrInt(AData));
end;

procedure CheckPromises(AHost: THost);
var Settlers: array[0..9] of TGocciaHandle; List, P, H: TGocciaHandle; I: Integer; State: TGocciaPromiseState;
begin
  List := AHost.Value('globalThis.log = []; globalThis.list = []');
  for I := 0 to High(Settlers) do
  begin
    P := AHost.V.NewPromise(Settlers[I]);
    AHost.V.SetElement(List, I, P);
    AHost.V.Release(P);
  end;
  AHost.V.Release(List);
  Expect(AHost.Ask('list.forEach((p, i) => p.then((x) => log.push(i + "=" + x), (e) => log.push(i + "!" + e))); ' + LITTER +
    'log.length'), '0', 'nothing settled');
  for I := 0 to High(Settlers) do
  begin
    H := AHost.V.NewNumber(I * I);
    AHost.V.SettlePromise(Settlers[I], H, Odd(I));
    { a second time does nothing }
    AHost.V.SettlePromise(Settlers[I], H, not Odd(I));
    AHost.V.Release(H);
    AHost.V.Release(Settlers[I]);
  end;
  Expect(AHost.Ask('log.join()'), '0=0,1!1,2=4,3!9,4=16,5!25,6=36,7!49,8=64,9!81', 'the settled promises');
  P := AHost.Value('Promise.reject(4)');
  H := AHost.V.PromiseResult(P, State);
  Check((State = gpsRejected) and (AHost.V.ToNumber(H) = 4), 'a rejected promise');
  AHost.V.Release(H);
  AHost.V.Release(P);
end;

{ promises made until the memory limit refuses one: that one keeps nothing waiting once the others are let go }
procedure CheckPromisesAtTheLimit;
var Host: THost; Promises, Settlers: array of TGocciaHandle; Count, I, Round: Integer; Refused: Boolean; R: TGocciaRunResult;
begin
  Host := THost.Create;
  try
    Host.Engine.MaxMemory := 16 * 1024 * 1024;
    SetLength(Promises, 20000);
    SetLength(Settlers, Length(Promises));
    for Round := 1 to 5 do
    begin
      Host.Ask('globalThis.fill = []; for (const size of [65536, 4096, 512]) { ' +
        'try { for (const _ of Array(100000).keys()) fill.push(new ArrayBuffer(size)) } catch {} } 0');
      Count := 0;
      Refused := False;
      while not Refused and (Count < Length(Promises)) do
        try
          Promises[Count] := Host.V.NewPromise(Settlers[Count]);
          Inc(Count);
        except
          on E: EGocciaValueError do
          begin
            Check((E.Status = gvsThrown) and (E.ErrorName = 'RangeError'), 'a promise past the limit: ' + string(E.Message));
            Refused := True;
          end;
        end;
      Check(Refused, 'the memory limit should refuse a promise');
      for I := 0 to Count - 1 do
      begin
        Host.V.Release(Promises[I]);
        Host.V.Release(Settlers[I]);
      end;
      Host.Ask('fill = null; 0');
      R := Host.Engine.RunPending(0);
      Check(R.Ok and not R.HasPending and not R.Waiting, 'a promise that was refused is still waited for');
    end;
  finally
    Host.Free;
  end;
end;

procedure CheckPointers(AHost: THost);
var List, H: TGocciaHandle; I: Integer; TagA, TagB: Byte;
const COUNT = 300;
begin
  CleanedUp := 0;
  List := AHost.Value('globalThis.objects = Array.from({ length: 300 }, (_, i) => ({ i }))');
  for I := 1 to COUNT do
  begin
    H := AHost.V.GetElement(List, I - 1);
    AHost.V.Attach(H, @TagA, Pointer(PtrInt(I)), CountCleanUp);
    if Odd(I) then AHost.V.Attach(H, @TagB, Pointer(PtrInt(1000 + I)));
    AHost.V.Release(H);
  end;
  AHost.Ask(LITTER);
  for I := 1 to COUNT do
  begin
    H := AHost.V.GetElement(List, I - 1);
    Check(AHost.V.Attached(H, @TagA) = Pointer(PtrInt(I)), 'object ' + IntToStr(I) + ' lost its pointer');
    if Odd(I) then Check(AHost.V.Attached(H, @TagB) = Pointer(PtrInt(1000 + I)), 'the second pointer')
    else Check(AHost.V.Attached(H, @TagB) = nil, 'a pointer nobody attached');
    AHost.V.Release(H);
  end;
  AHost.V.Release(List);
  Check(CleanedUp = 0, 'a pointer in use was cleaned up');
  { the first half goes with its objects }
  AHost.Ask('objects = objects.slice(150); ' + LITTER + 'for (const i of Array(40).keys()) new ArrayBuffer(8 << 20);');
  AHost.Ask('1');
  Expect(IntToStr(CleanedUp), IntToStr(150 * 151 div 2), 'the pointers of the objects that are gone');
  List := AHost.Value('objects');
  H := AHost.V.GetElement(List, 0);
  AHost.V.Attach(H, @TagA, nil);
  Expect(IntToStr(CleanedUp), IntToStr(150 * 151 div 2 + 151), 'a pointer taken away');
  AHost.V.Release(H);
  AHost.V.Release(List);
end;

procedure CheckModules(AHost: THost);
var H: TGocciaHandle; I: Integer; R: TGocciaRunResult;
begin
  for I := 1 to 20 do
  begin
    H := AHost.Value(UnicodeString(Format('({ name: "m%d", get twice() { return %d }, f: () => %d })', [I, I * 2, I])));
    AHost.Engine.DefineModule(UnicodeString('app:m' + IntToStr(I)), H);
    AHost.V.Release(H);
  end;
  AHost.Ask(LITTER);
  R := AHost.Run('import * as a from "app:m1"; import { name, twice, f } from "app:m20"; ' +
    'globalThis.modules = [Object.keys(a), name, twice, f()].join();');
  Check(R.Ok, 'importing the host''s modules: ' + string(R.ErrorMessage));
  Expect(AHost.Ask('modules'), 'f,name,twice,m20,40,20', 'the modules of objects');
  { a getter that throws fails the import and nothing else }
  H := AHost.Value('({ get bad() { throw new RangeError("not now") } })');
  AHost.Engine.DefineModule('app:bad', H);
  AHost.V.Release(H);
  R := AHost.Run('import("app:bad").catch((e) => { modules = e.name + ": " + e.message })');
  Expect(AHost.Ask('modules'), 'RangeError: not now', 'exports that throw');
  H := AHost.Value('((name) => { if (name.startsWith("app:/later")) return new Promise((_, r) => { globalThis.refuse = r }); ' +
    LITTER + 'if (name === "app:/late.js") return new Promise((r) => { globalThis.give = r }); ' +
    'if (name === "app:/no.js") return Promise.reject(new TypeError("none")); return `export default "${name}"`; })');
  AHost.Engine.SetModuleLoader(H);
  AHost.V.Release(H);
  R := AHost.Run('import a from "app:/a.js"; import b from "app:/late.js"; globalThis.modules = a + b;', True);
  Check(R.Ok and R.Waiting, 'an entry waits for the loader''s promise: ' + string(R.ErrorMessage));
  AHost.Ask(LITTER + 'give("export default 1")');
  R := AHost.Engine.RunPending(-1);
  Check(R.Ok, 'the module that came: ' + string(R.ErrorMessage));
  Expect(AHost.Ask('modules'), 'app:/a.js1', 'a module that came later');
  AHost.Run('import("app:/no.js").catch((e) => { modules = e.name + ": " + e.message })');
  Expect(AHost.Ask('modules'), 'TypeError: none', 'a loader''s promise that is rejected');
  { reasons that are no errors: the text of one with 480 digits, just small enough to start in a nursery of 16 KB,
    collects it now and then, while the import that it is for is still young. Garbage that differs from one import to
    the next moves where in the nursery the text comes }
  AHost.Ask('globalThis.refused = 0; (async () => { for (const i of Array(200).keys()) { globalThis.refuse = null; ' +
    'for (const j of Array(i).keys()) globalThis.litter = [j]; ' +
    'const p = import("app:/later" + i + ".js"), reason = 10n ** 479n + BigInt(i); ' +
    'for (const _ of Array(100).keys()) if (!refuse) await null; refuse?.(reason); ' +
    'await p.catch((e) => { if (e.message === String(reason)) refused++ }) } })(); 0');
  I := 0;
  repeat
    R := AHost.Engine.RunPending(0);
    Check(R.Ok, 'the refused imports: ' + string(R.ErrorMessage));
    Inc(I);
  until not R.HasPending or (I = 2000);
  Expect(AHost.Ask('refused'), '200', 'promises rejected later with numbers');
  AHost.Engine.SetModuleLoader(Default(TGocciaHandle));
end;

procedure CheckFetch(AHost: THost);
var H: TGocciaHandle; R: TGocciaRunResult;
begin
  H := AHost.Value('(async ({ url, headers }) => { ' + SOME_LITTER +
    'await new Promise((r) => setTimeout(r, 1)); return { headers, body: url.slice(-2) }; })');
  AHost.Engine.SetFetchFunction(H);
  AHost.V.Release(H);
  { more than are asked at a time, each answered after a timer }
  R := AHost.Run('globalThis.got = []; for (const i of [...Array(50).keys()].slice(10)) fetch("https://api.example.com/" + i, { headers: { n: i } })' +
    '.then(async (r) => { got.push(r.headers.get("n") + await r.text()) });');
  Check(R.Ok, 'the fetches: ' + string(R.ErrorMessage));
  Expect(AHost.Ask('got.sort(); got.length + got[0] + got[39]'), '4010104949', 'the answers');
  { a request that starts between two waits is answered while the script goes on waiting in short steps }
  H := AHost.Value('(async () => ({ body: "answered" }))');
  AHost.Engine.SetFetchFunction(H);
  AHost.V.Release(H);
  R := AHost.Run('const cell = new Int32Array(new SharedArrayBuffer(4)); globalThis.got = "no answer";' +
    'const wait = (ms) => Atomics.waitAsync(cell, 0, 0, ms).value; await wait(1); let steps = 0;' +
    'fetch("https://api.example.com/").then((r) => r.text()).then((text) => { got = text; });' +
    'for (const _ of Array(1000).keys()) { if (got !== "no answer") break; steps++; await wait(10); }' +
    'got += steps < 1000 ? " in time" : " late";');
  Check(R.Ok, 'a fetch between waits: ' + string(R.ErrorMessage));
  Expect(AHost.Ask('got'), 'answered in time', 'a fetch between waits');
  { and one that starts after the last wait, whether the script waits for it or not }
  R := AHost.Run('globalThis.got = "no answer"; await Atomics.waitAsync(new Int32Array(new SharedArrayBuffer(4)), 0, 0, 1).value;' +
    'got = await (await fetch("https://api.example.com/")).text();');
  Check(R.Ok, 'a fetch after a wait: ' + string(R.ErrorMessage));
  Expect(AHost.Ask('got'), 'answered', 'a fetch after a wait');
  R := AHost.Run('globalThis.got = "no answer"; await Atomics.waitAsync(new Int32Array(new SharedArrayBuffer(4)), 0, 0, 1).value;' +
    'fetch("https://api.example.com/").then((r) => r.text()).then((text) => { got = text; });');
  Check(R.Ok, 'a fetch after a wait that nothing awaits: ' + string(R.ErrorMessage));
  Expect(AHost.Ask('got'), 'answered', 'a fetch after a wait that nothing awaits');
  { requests that follow each other do not hold up the wait that ends them, whether they start before or after one }
  AHost.Engine.TimeoutMs := 60000;
  R := AHost.Run('const cell = new Int32Array(new SharedArrayBuffer(4)); globalThis.got = "";' +
    'const wait = (ms) => Atomics.waitAsync(cell, 0, 0, ms).value; const ask = async (state) => {' +
    'for (const _ of Array(1e9).keys()) { if (state.over) break; await fetch("https://api.example.com/"); } };' +
    'for (const first of [false, true]) { if (first) await wait(1); const state = { over: false };' +
    'const asked = ask(state); await wait(50); state.over = true; await asked; got += "ended "; }');
  AHost.Engine.TimeoutMs := 0;
  Check(R.Ok, 'requests until a wait ends: ' + string(R.ErrorMessage));
  Expect(AHost.Ask('got'), 'ended ended ', 'requests until a wait ends');
  { a function that waits and then sets a timer has the timer run once the wait is over: the fastest of twenty answers, as
    one alone may be late on a busy machine }
  H := AHost.Value('(async () => { await Atomics.waitAsync(new Int32Array(new SharedArrayBuffer(4)), 0, 0, 1).value;' +
    'await new Promise((r) => setTimeout(r, 1)); return { body: "answered" }; })');
  AHost.Engine.SetFetchFunction(H);
  AHost.V.Release(H);
  R := AHost.Run('globalThis.got = 1000; for (const _ of Array(20).keys()) { const start = performance.now();' +
    'await fetch("https://api.example.com/"); got = Math.min(got, performance.now() - start); }');
  Check(R.Ok, 'a function that waits: ' + string(R.ErrorMessage));
  Expect(AHost.Ask('got < 30 ? "at once" : got'), 'at once', 'the time a function that waits takes');
end;

{ a handler that never answers: what its signal is told, and when }
procedure CheckFetchSignals(AHost: THost);
var H: TGocciaHandle; R: TGocciaRunResult;
begin
  H := AHost.Value('(({ signal }) => { globalThis.asked = signal; globalThis.signals?.push(signal); return new Promise(() => {}); })');
  AHost.Engine.SetFetchFunction(H);
  AHost.V.Release(H);
  { a run that fails drops its requests, and the next one tells the handler }
  R := AHost.Run('fetch("https://api.example.com/1").catch(() => {}); setTimeout(() => { throw new RangeError("over") }, 1);');
  Expect(string(R.ErrorName), 'RangeError', 'a timer''s error ends the run');
  R := AHost.Run('0');
  Check(R.Ok, 'the run after it: ' + string(R.ErrorMessage));
  Expect(AHost.Ask('String(asked.aborted)'), 'true', 'the signal of a request that a failed run dropped');
  { a script that is stopped in a listener of one signal leaves the others to the run after it }
  R := AHost.Run('globalThis.signals = []; for (const i of [4, 5]) fetch("https://api.example.com/" + i).catch(() => {}); ' +
    'setTimeout(() => { signals[0].addEventListener("abort", () => { ' + ENDLESS + ' }); throw new RangeError("over") }, 1);');
  Expect(string(R.ErrorName), 'RangeError', 'a timer''s error ends the run of two requests');
  AHost.Engine.TimeoutMs := 100;
  R := AHost.Run('0');
  AHost.Engine.TimeoutMs := 0;
  Check(R.Aborted = gaTimeout, 'a listener that never ends is stopped: ' + string(R.ErrorMessage));
  R := AHost.Run('0');
  Check(R.Ok, 'the run after a listener was stopped: ' + string(R.ErrorMessage));
  Expect(AHost.Ask('signals.map((s) => s.aborted).join()'), 'true,true', 'the signals of two requests');
  { a wait with a timeout does not hold up the time of a request's signal }
  R := AHost.Run('globalThis.cell = new Int32Array(new SharedArrayBuffer(4)); globalThis.order = [];' +
    'Atomics.waitAsync(cell, 0, 0, 1500).value.then(() => { order.push("wait") });' +
    'fetch("https://api.example.com/2", { signal: AbortSignal.timeout(50) }).catch((e) => { order.push(e.name) });' +
    'globalThis.start = performance.now(); globalThis.took = 0;' +
    'asked = null; fetch("https://api.example.com/3", { signal: AbortSignal.timeout(100) }).catch(() => { took = performance.now() - start });');
  Check(R.Ok, 'a wait beside the requests: ' + string(R.ErrorMessage));
  Expect(AHost.Ask('order.join() + " " + (took > 0 && took < 1000)'), 'TimeoutError,wait true', 'the order of what ended');
end;

procedure THost.Console(const AMethod, ALine: UnicodeString);
begin
  if ALine = 'throw' then V.ThrowError('TypeError', 'no such stream');
  if ALine = 'charge' then Engine.ChargeHostMemory(High(Int64));
  if ALine = 'endless' then V.Call(V.GetProperty(V.GlobalObject, 'endless'), V.Undefined, []);
  if ALine = 'property' then V.GetProperty(V.Undefined, 'x');
  if ALine = 'mistake' then V.Throw(Default(TGocciaHandle));
end;

{ an error of the script's that leaves OnConsole is thrown on, as one that leaves a host's function }
procedure CheckConsole(AHost: THost);
var Ended: TGocciaValueStatus; R: TGocciaRunResult;
begin
  AHost.Engine.OnConsole := AHost.Console;
  Expect(AHost.Ask('globalThis.said = (line) => { try { console.log(line); return "went" } catch (e) { return e.name + ": " + e.message } }; said("fine")'),
    'went', 'a line that is taken');
  Expect(AHost.Ask('said("throw")'), 'TypeError: no such stream', 'an error of the console''s');
  Expect(AHost.Ask('said("charge").split(":")[0]'), 'RangeError', 'a charge past the limit');
  Expect(AHost.Ask('said("property").split(":")[0]'), 'TypeError', 'an error that the script''s own value threw');
  Ended := gvsThrown;
  try
    AHost.Run('said("mistake")');
  except on E: EGocciaValueError do Ended := E.Status end;
  Check(Ended < gvsThrown, 'a mistake with a handle did not end the script');
  { a limit spent in the console's own call ends the script as one spent in the script }
  AHost.Engine.TimeoutMs := 100;
  R := AHost.Run('globalThis.endless = () => { ' + ENDLESS + ' }; said("endless")');
  AHost.Engine.TimeoutMs := 0;
  Check(R.Aborted = gaTimeout, 'a time limit spent in the console: ' + string(R.ErrorMessage));
  AHost.Engine.OnConsole := nil;
end;

{ what a run that fails left rejected is told, unless the host holds it }
procedure CheckRejectionsOfFailedRuns(AHost: THost);

  procedure ExpectTold(const AWanted, AWhat: string);
  begin
    Expect(AHost.Rejected, AWanted, AWhat);
    AHost.Rejected := '';
  end;

var R: TGocciaRunResult; Kept: TGocciaHandle; I: Integer;
const
  FAILED: array[0..1] of UnicodeString = ('', 'export {}; ');
begin
  AHost.Rejected := '';
  { the host never gets the result of a run that a timer fails }
  for I := 0 to High(FAILED) do
  begin
    R := AHost.Run(FAILED[I] + 'setTimeout(() => { throw new Error("timer") }, 0); Promise.reject("lost")');
    Check(not R.Ok and (Pos('timer', string(R.ErrorMessage)) > 0), 'a timer that throws: ' + string(R.ErrorMessage));
    ExpectTold('lost;', 'the result of a run that a timer failed');
    AHost.V.Release(R.Thrown);
  end;
  { one that the host holds already stays its own }
  Kept := AHost.Value('globalThis.kept = Promise.reject("kept"); kept');
  R := AHost.Run('setTimeout(() => { throw new Error("timer") }, 0); kept');
  Check(not R.Ok, 'a timer that throws beside a promise that the host holds');
  AHost.V.Release(R.Thrown);
  ExpectTold('', 'a promise that the host holds');
  { let go of, it is told after a run that throws, and after one that does not compile }
  AHost.V.Release(Kept);
  R := AHost.Run('throw 1');
  AHost.V.Release(R.Thrown);
  R := AHost.Run('let = ;');
  Check(not R.Compiled, 'a run that does not compile');
  AHost.Engine.RunPending(0);
  ExpectTold('kept;', 'a promise let go of before runs that failed');
  { what a run throws is the host's to ask about }
  R := AHost.Run('throw Promise.reject("thrown")');
  AHost.Engine.RunPending(0);
  ExpectTold('', 'a promise that a run threw');
  AHost.V.Release(R.Thrown);
  AHost.Engine.RunPending(0);
  ExpectTold('thrown;', 'a promise that a run threw, let go of');
  { the same as its result }
  R := AHost.Run('const same = Promise.reject("same"); setTimeout(() => { throw same }, 0); same');
  Check(not R.Ok, 'a run whose timer throws its result');
  ExpectTold('', 'a promise that a run both threw and had as its result');
  AHost.V.Release(R.Thrown);
  AHost.Engine.RunPending(0);
  ExpectTold('same;', 'that promise, let go of');
  { ResultIgnored is for one entry }
  AHost.Engine.ResultIgnored := True;
  for I := 0 to 1 do
  begin
    R := AHost.Run('Promise.reject("ignored")', True);
    if I = 0 then ExpectTold('ignored;', 'a result that the host does not take')
    else ExpectTold('', 'the result after one that the host does not take');
    AHost.V.Release(R.Value);
  end;
  AHost.Engine.RunPending(0);
  ExpectTold('ignored;', 'the second result, let go of');
  AHost.Rejected := 'a;';
end;

procedure CheckWhatEndsAScript(AHost: THost);
var R: TGocciaRunResult; Reason: TGocciaHandle; State: TGocciaPromiseState; Ended: string;
begin
  AHost.Engine.OnUnhandledRejection := AHost.Rejection;
  R := AHost.Run('Promise.reject("a"); const p = Promise.reject("b"); Promise.resolve().then(() => p.catch(() => {}));');
  Check(R.Ok, 'a rejection that the host is told of: ' + string(R.ErrorMessage));
  Expect(AHost.Rejected, 'a;', 'the rejections');
  { a promise that the host holds as the result is the host's to ask about }
  R := AHost.Run('Promise.reject("asked")');
  Reason := AHost.V.PromiseResult(R.Value, State);
  Check(State = gpsRejected, 'a rejected promise as the result');
  AHost.V.Release(Reason);
  AHost.V.Release(R.Value);
  AHost.Run('0');
  Expect(AHost.Rejected, 'a;', 'the rejections once the host asked about one');
  CheckRejectionsOfFailedRuns(AHost);
  AHost.Stops := True;
  Ended := '';
  try
    AHost.Run('Promise.reject("c"); 0');
  except on E: EGocciaHostStop do Ended := string(E.Message) end;
  Expect(Ended, 'told', 'a host that ends the script over a rejection');
  Ended := '';
  try
    AHost.Run('fetch("https://elsewhere.example/").catch(() => { globalThis.caught = 1 })');
  except on E: EGocciaHostStop do Ended := string(E.Message) end;
  Expect(Ended, 'no room for the audit', 'an audit that fails');
  AHost.Stops := False;
  Expect(AHost.Ask('typeof caught'), 'undefined', 'past every catch');
  { the audit of what a stop drops is not what stopped the script }
  AHost.StopsAt := 'abandoned';
  AHost.Engine.TimeoutMs := 100;
  R := AHost.Run('fetch("https://api.example.com/"); ' + ENDLESS);
  AHost.Engine.TimeoutMs := 0;
  AHost.StopsAt := '';
  Check(R.Aborted = gaTimeout, 'an audit that fails after the time limit took its place: ' + string(R.ErrorMessage));
end;

{ ResultIgnored is for the next entry, also when that ends before its script }
procedure CheckResultIgnoredByAFailedEntry;
var Host: THost; R: TGocciaRunResult; Reason: TGocciaHandle; State: TGocciaPromiseState;
begin
  Host := THost.Create;
  try
    Host.Engine.OnUnhandledRejection := Host.Rejection;
    Host.Engine.HostEnvironment := 'no-such-environment.js';
    Host.Engine.ResultIgnored := True;
    R := Host.Run('0');
    Check(not R.Ok, 'a host environment that is not there');
    Host.V.Release(R.Thrown);
    Host.Engine.HostEnvironment := '';
    R := Host.Run('Promise.reject("kept")');
    Check(R.Ok, 'a run after one whose host environment failed: ' + string(R.ErrorMessage));
    Expect(Host.Rejected, '', 'the result after an entry that failed before its script');
    Reason := Host.V.PromiseResult(R.Value, State);
    Check(State = gpsRejected, 'that result');
    Host.V.Release(Reason);
    Host.V.Release(R.Value);
  finally
    Host.Free;
  end;
end;

type
  { holds promises, and asks about one or lets go of one when it is told of another }
  THolder = class
  public
    Host: THost;
    Held: array of TGocciaHandle;
    procedure Told(const AReason: TGocciaHandle);
  end;

procedure THolder.Told(const AReason: TGocciaHandle);
var I: Integer; State: TGocciaPromiseState;
begin
  I := Round(Host.V.ToNumber(AReason));
  Host.Rejection(AReason);
  case I of
    1, 4:
      begin
        { one that the walk has passed: the first of the list, and the one after it }
        Host.V.Release(Host.V.PromiseResult(Held[I - 1], State));
        Host.V.Release(Held[I - 1]);
      end;
    7: Host.V.Release(Held[6]);
    { one still to come }
    10: Host.V.Release(Host.V.PromiseResult(Held[11], State));
  end;
end;

{ more rejections than two segments of the engine's list hold, every third held, while the host's callback takes some out
  of the list }
procedure CheckRejectionsTakenWhileTold;
const PROMISES = 1500;
var Host: THost; Holder: THolder; Settlers: array of TGocciaHandle; I: Integer; H: TGocciaHandle; Wanted: string;
begin
  Host := THost.Create;
  Holder := THolder.Create;
  try
    Holder.Host := Host;
    Host.Engine.OnUnhandledRejection := Holder.Told;
    SetLength(Holder.Held, PROMISES);
    SetLength(Settlers, PROMISES);
    for I := 0 to PROMISES - 1 do Holder.Held[I] := Host.V.NewPromise(Settlers[I]);
    for I := 0 to PROMISES - 1 do
    begin
      H := Host.V.NewNumber(I);
      Host.V.SettlePromise(Settlers[I], H, True);
      Host.V.Release(H);
      Host.V.Release(Settlers[I]);
    end;
    Host.Engine.RunPending(0);
    Expect(Host.Rejected, '', 'all are held');
    Wanted := '';
    for I := 0 to PROMISES - 1 do
      if I mod 3 <> 0 then
      begin
        if I <> 11 then
        begin
          Host.V.Release(Holder.Held[I]);
          Wanted := Wanted + IntToStr(I) + ';';
        end;
      end;
    Host.Engine.RunPending(0);
    { 6 was let go of behind the walk, so another one finds it }
    Expect(Host.Rejected, Wanted + '6;', 'what the host let go of');
    Host.Rejected := '';
    Wanted := '';
    Host.V.Release(Holder.Held[11]);
    I := 9;
    while I < PROMISES do
    begin
      Host.V.Release(Holder.Held[I]);
      Wanted := Wanted + IntToStr(I) + ';';
      Inc(I, 3);
    end;
    Host.Engine.RunPending(0);
    Expect(Host.Rejected, Wanted, 'the others');
    Host.Rejected := '';
    Host.Engine.RunPending(0);
    Expect(Host.Rejected, '', 'nothing is left');
  finally
    Host.Free;
    Holder.Free;
  end;
end;

type
  { calls a script function when it is told of "x" }
  TCaller = class
  public
    Host: THost;
    Fn: TGocciaHandle;
    procedure Told(const AReason: TGocciaHandle);
  end;

procedure TCaller.Told(const AReason: TGocciaHandle);
var First: Boolean;
begin
  First := string(Host.V.ToText(AReason)) = 'x';
  Host.Rejection(AReason);
  if First then Host.V.Release(Host.V.Call(Fn, Host.V.Undefined, []));
end;

{ the host's callback for "x" calls a script function that runs a whole event loop, runTests()'s, which goes through the
  tracked rejections itself, and then does AEnd. AHeld: there are two more, one
  that the inner loop tells of, and one, rejected with "b", that the host holds meanwhile }
procedure CheckEventLoopWhileTold(const AEnd: UnicodeString; AHeld: Boolean; const AWanted, AWhat: string);
var Host: THost; Caller: TCaller; B: TGocciaHandle;
begin
  Host := THost.Create;
  Caller := TCaller.Create;
  try
    Caller.Host := Host;
    Host.Engine.OnUnhandledRejection := Caller.Told;
    Host.V.Release(Host.Value('import { test, runTests } from "goccia:test"; ' +
      'test("one", async () => { await null; }); ' +
      'globalThis.inner = () => { if (runTests({ showTestResults: false }).passed !== 1) throw 0; ' + AEnd + ' }; 0'));
    Caller.Fn := Host.Value('inner');
    if AHeld then B := Host.Value('Promise.reject("x"); Promise.reject("y"); Promise.reject("b")')
    else B := Host.Value('Promise.reject("x"); 0');
    Host.Engine.RunPending(0);
    Expect(Host.Rejected, AWanted, AWhat);
    Host.Rejected := '';
    Host.V.Release(B);
    Host.Engine.RunPending(0);
    if AHeld then Expect(Host.Rejected, 'b;', AWhat + ', and what the host held')
    else Expect(Host.Rejected, '', AWhat + ', and nothing twice');
    Host.V.Release(Caller.Fn);
  finally
    Host.Free;
    Caller.Free;
  end;
end;

var Host: THost;
begin
  try
    Host := THost.Create;
    try
      Host.Engine.AuditSink := Host.Audit;
      CheckPromises(Host);
      CheckPointers(Host);
      CheckModules(Host);
      CheckWhatEndsAScript(Host);
      CheckConsole(Host);
    finally
      Host.Free;
    end;
    CheckPromisesAtTheLimit;
    CheckResultIgnoredByAFailedEntry;
    CheckRejectionsTakenWhileTold;
    CheckEventLoopWhileTold('Promise.reject("late");', False, 'x;late;', 'a rejection after an event loop in the callback');
    CheckEventLoopWhileTold('', True, 'x;y;', 'an event loop in the callback');
    CheckEventLoopWhileTold('Promise.reject("late");', True, 'x;y;late;', 'both');
    { the handler is set before the first run }
    Host := THost.Create;
    try
      CheckFetch(Host);
    finally
      Host.Free;
    end;
    Host := THost.Create;
    try
      CheckFetchSignals(Host);
    finally
      Host.Free;
    end;
    WriteLn('Host values: passed');
  except
    on E: Exception do
    begin
      WriteLn(StdErr, 'Host values: FAILED: ', E.ClassName, ': ', E.Message);
      Halt(1);
    end;
  end;
end.
