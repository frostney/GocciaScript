program RunNoMemoryTest;

{ Refused memory ends a run and leaves the engine whole. In each case the test's memory manager refuses the first
  allocation after the script's arm(), then in an engine of its own the second, and so on until nothing is refused. The
  run gives the right result or ends as out of memory. The same script then runs again in the same engine, with memory:
  it meets the shapes, tables and caches that the refused run left, and gives the right result.

  Six more cases have a host's side to them. Entries that wait for a module in steps: one allocation of their steps is
  refused, and none of them runs twice. Waits on shared memory, and agents: no lock stays held that another thread needs.
  Requests that end with their run, and shared buffers: nothing stays charged for them. And a native call whose callback
  is another engine's: memory refused to either engine ends the run of the one that called, and both go on.

  A case's name as the argument runs it alone, and a second argument starts with that allocation.
  GOCCIA_GC_VERIFY=1 checks the heap in each collection, of which there are two after each refused run. Prints "runs without memory: ok". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes,
  SysUtils,

  Goccia.Agent,
  Goccia.Core,
  Goccia.Embed,
  Goccia.Shared,
  RefusedMemory;

type
  TCase = record
    Name: UnicodeString;
    { the body of a function that returns a string. What its promises leave in the global array late counts too }
    Source: UnicodeString;
  end;

const
  { connecting fails at once. Windows tries a closed port of 127.0.0.1 again for two seconds }
  NO_SERVER = 'http://0.0.0.0:9/';
  { the C library and its size_t, for a native function that calls back }
  LIBC = {$IFDEF MSWINDOWS}'msvcrt.dll'{$ELSE}{$IFDEF DARWIN}'/usr/lib/libSystem.B.dylib'{$ELSE}'libc.so.6'{$ENDIF}{$ENDIF};
  SIZE_T = {$IFDEF CPU64}'u64'{$ELSE}'u32'{$ENDIF};

  CASES: array[0..16] of TCase = (
    (Name: 'properties added and deleted';
     Source: 'let r = ""; for (let n = 0; n < 3; n++) { const o = {}; for (let i = 0; i < 12; i++) o["p" + i] = i * 10; ' +
       'delete o.p4; o.q = 1; o.p4 = 2; r += JSON.stringify(o); for (const k in o) r += k + o[k]; } return r;'),
    (Name: 'many properties after one shape';
     Source: 'let r = ""; const all = []; for (let i = 0; i < 40; i++) { const o = { base: i }; o["e" + i] = i; o.last = -i; ' +
       'all.push(o); } for (let i = 0; i < 40; i++) { const o = { base: 1 }; o["e" + i] = 7; r += Object.keys(o).join() + ' +
       'o.base + o["e" + i] + all[i].last + all[i]["e" + i] + all[i].base; } return r;'),
    (Name: 'dictionary';
     Source: 'const o = {}; for (let i = 0; i < 150; i++) o["d" + i] = i; for (let i = 0; i < 150; i += 3) delete o["d" + i]; ' +
       'for (let i = 0; i < 30; i++) o["f" + i] = -i; let s = 0; for (const k of Object.keys(o)) s = (s * 31 + o[k]) | 0; ' +
       'return s + " " + Object.keys(o).length + ("d3" in o) + o.d4 + o.f29;'),
    (Name: 'prototypes';
     Source: 'let s = 0; const ps = []; for (let i = 0; i < 300; i++) { const p = { v: i }; ps.push(p); const c = Object.create(p); ' +
       'c.own = i; const n = Object.create(null); n.z = i; s += c.v + c.own + n.z; } ' +
       'for (const p of ps) { const c = Object.create(p); c.own = 1; s += c.v + c.own; } return String(s);'),
    (Name: 'accessors and attributes';
     Source: 'let r = ""; for (let n = 0; n < 4; n++) { const o = { a: 1, get b() { return this.a + n; }, set b(v) { this.a = v; } }; ' +
       'Object.defineProperty(o, "c", { value: 3, enumerable: false }); Object.defineProperty(o, "d" + n, { get() { return 5; }, ' +
       'configurable: true }); o.b = 9; const f = Object.freeze({ ...o, x: n }); r += o.b + JSON.stringify(f) + o.c + o["d" + n] + ' +
       'Object.isFrozen(f) + JSON.stringify(Object.getOwnPropertyDescriptors(o)); } return r;'),
    (Name: 'arrays';
     Source: 'const a = []; for (let i = 0; i < 600; i++) a.push((i * 7919) % 601); a.sort((x, y) => x - y); a.splice(100, 200, 1, 2, 3); ' +
       'a.length = 350; a[400] = 5; a.named = 1; const b = a.concat(a.map((x) => x * 2)).filter((x) => x % 3 === 0); ' +
       'return b.length + ":" + b.slice(0, 20).join() + a.lastIndexOf(5) + a.named + [..."abc"].reverse();'),
    (Name: 'strings and computed names';
     Source: 'let s = "", t = 0; const o = {}; for (let i = 0; i < 500; i++) { const k = "name" + i; o[k] = i; s += k; } ' +
       'for (let i = 0; i < 500; i++) t += o["na" + "me" + i]; return t + s.slice(100, 140) + s.length + s.toUpperCase().indexOf("ME499") + ' +
       's.split("name").length + s.replaceAll("name", "n").length;'),
    (Name: 'maps, sets and symbols';
     Source: 'const m = new Map(), s = new Set(), w = new WeakMap(), ks = []; for (let i = 0; i < 200; i++) { const k = { i }; ks.push(k); ' +
       'm.set(k, i); m.set("s" + i, i); s.add(i % 50); w.set(k, i); Symbol.for("sym" + i); } for (let i = 0; i < 100; i++) m.delete(ks[i]); ' +
       'let t = 0; for (const [k, v] of m) t += v; for (const k of ks) t += w.get(k); ' +
       'return t + " " + m.size + s.size + String(Symbol.keyFor(Symbol.for("sym7")));'),
    (Name: 'classes';
     Source: 'let r = ""; for (let n = 0; n < 3; n++) { class A { #x = n; static s = 1; constructor(y) { this.y = y; } get x() { return this.#x; } ' +
       'inc() { this.#x++; return this; } } class B extends A { z = 3; constructor() { super(4); this["w" + n] = 5; } toString() { ' +
       'return "B" + this.inc().x + this.y + this.z + this["w" + n]; } } r += new B() + new A(1).inc().inc().x + B.s; } return r;'),
    (Name: 'generators and promises';
     Source: 'const g = function* (n) { for (let i = 0; i < n; i++) { try { yield i; } finally { log.push(i); } } }; const log = globalThis.late = []; ' +
       'let s = 0; for (const v of g(30)) s += v; const it = g(5); it.next(); it.return(); ' +
       'const f = async (x) => { await null; log.push(x); return x + 1; }; Promise.all([f(1), f(2)]).then((v) => log.push(...v)); ' +
       'return s + log.join();'),
    (Name: 'regular expressions';
     Source: 'let r = ""; for (let i = 0; i < 6; i++) { const x = new RegExp("(?<k>[a-f" + i + "]+)-(\\d{1," + (i + 1) + "})", "giu"); ' +
       'r += ("abc-123 ff-9 d" + i + "-77").replace(x, "[$2$<k>]"); r += JSON.stringify("abc-123 ff-9".match(x)); ' +
       'x.lastIndex = 0; const m = x.exec("xx abc-123"); r += m.index + m.groups.k; } return r;'),
    (Name: 'typed arrays and buffers';
     Source: 'let r = ""; for (let n = 1; n < 5; n++) { const b = new ArrayBuffer(n * 64, { maxByteLength: 1024 }); const u = new Uint8Array(b), ' +
       'f = new Float64Array(b); for (let i = 0; i < u.length; i++) u[i] = i; b.resize(n * 128); r += u.length + "," + f.length + ' +
       'u.slice(3, 6).join() + new DataView(b).getUint32(4); } return r;'),
    (Name: 'JSON, spread and destructuring';
     Source: 'const o = JSON.parse("{\"a\":[1,2,{\"b\":\"\\u00e4\"}],\"c\":{\"d\":null,\"e\":1.5}}"); const { a: [x, ...y], c: { d = 4, ...z } } = o; ' +
       'const t = { ...o, ...z, n: [...y, x] }; return JSON.stringify(t, null, 2) + JSON.stringify(structuredClone(t));'),
    (Name: 'objects changed after they were made';
     Source: 'let r = ""; class E extends Error {}; const f = () => 1; for (let n = 0; n < 3; n++) { ' +
       'const os = [1, 2, 3, 4, 5].map((v) => ({ a: v, b: n })); const [o, p, q, t, u] = os; ' +
       'Object.setPrototypeOf(o, { inherited: n }); Object.seal(p); p.a = 7; delete p.b; Object.preventExtensions(q); q.c = 1; ' +
       'Object.defineProperty(t, "a", { get() { return this.b + 100; }, enumerable: true, configurable: true }); u.c = n; ' +
       'f["on" + n] = n; const e = new E("m" + n); e.code = n; e["at" + n] = t; ' +
       'r += os.map((x) => JSON.stringify(x) + Object.isSealed(x) + Object.isExtensible(x) + x.inherited).join() + Object.keys(f) + ' +
       'e + JSON.stringify(e) + delete t.a + JSON.stringify(t); } return r;'),
    (Name: 'closures, BigInt, Date, Proxy';
     Source: 'const fs = []; for (let i = 0; i < 40; i++) { let c = i; fs.push(() => c++); } let s = 0n; for (const f of fs) { f(); ' +
       's = s * 3n + BigInt(f()); } const p = new Proxy({ q: 1 }, { get: (t, k) => k in t ? t[k] : k, ownKeys: () => ["q", "r"], ' +
       'getOwnPropertyDescriptor: () => ({ value: 1, enumerable: true, configurable: true }) }); ' +
       'return String(s) + p.q + p.zz + Object.keys(p) + new Date(86400000).toISOString() + `t${s}`;'),
    (Name: 'the first request';
     Source: 'const log = globalThis.late = []; fetch("' + NO_SERVER + '").catch((e) => log.push(e.name)); return "sent";'),
    { late counts the native places for callbacks, all of which each run gives back }
    (Name: 'callbacks of native calls';
     Source: 'const order = FFI.callback({ args: ["pointer", "pointer"], returns: "i32" }); const c = FFI.open("' + LIBC + '"); ' +
       'const sort = c.bind("qsort", { args: ["pointer", "' + SIZE_T + '", "' + SIZE_T + '", order], returns: "void" }); ' +
       'globalThis.late = { join() { const open = []; try { for (;;) open.push(order.create(() => 0)); } catch (e) { ' +
       'open.forEach((c) => c.close()); return open.length + e.name; } } }; ' +
       'let calls = 0; for (let i = 0; i < 3; i++) { sort(new Int32Array(4), 4, 4, () => { calls++; return 0; }); ' +
       'order.create(() => 0).close(); } const pair = FFI.struct({ a: "i32", b: FFI.array("u8", 4) }).create({ a: 7 }); ' +
       'pair.b[1] = 9; const abs = FFI.callback({ args: ["i32"], returns: "i32" }).at(c.symbol("abs")); ' +
       'return [calls > 0, pair.a, pair.b[1], abs(-3)].join();')
  );
  { a script in a loop that does not end is a failure. A right one takes a fraction of a second }
  TIMEOUT_MS = 60 * 1000;
  FAILURES_MAX = 5;
  OUT_OF_MEMORY = '<out of memory>';

{ work()'s result and what its promises left }
function WorkOf(const AEngine: TGocciaEngine; const ASource: UnicodeString): UnicodeString;
begin
  Result := RunOf(AEngine, ASource);
  if (Result <> '') and (Result[1] <> '<') then
    Result := Result + ' ' + RunOf(AEngine, 'typeof late === "undefined" ? "" : late.join();');
end;

type
  { runs the case once with the allocation refused; the expected result is the one that RefuseAt 0 gives. Whether one
    was refused }
  TRefusedOnce = function(var AExpected: UnicodeString): Boolean;

var
  Current: TCase;

{ the case with the refused allocation, then twice without }
function ScriptOnce(var AExpected: UnicodeString): Boolean;
var
  Engine: TGocciaEngine;
  Got: UnicodeString;
  I: Integer;
begin
  Engine := NewTestEngine;
  try
    Engine.TimeoutMs := TIMEOUT_MS;
    Got := 'globalThis.work = () => { ' + Current.Source + ' };';
    if RefuseAt > 0 then Got := Got + ' arm();';
    Got := WorkOf(Engine, Got + ' work();');
    if RefuseAt = 0 then AExpected := Got
    else if (Got <> AExpected) and not (Refused and (Got = OUT_OF_MEMORY)) then Fail(Turn + Got);
    CollectMinor;
    CollectMajor;
    for I := 1 to 2 do
    begin
      Got := WorkOf(Engine, 'work();');
      if Got <> AExpected then
      begin
        Fail(Turn + 'then ' + Got);
        Break;
      end;
    end;
  finally
    Engine.Free;
  end;
  Result := Refused;
end;

{ AFile's first step, or without a name the steps that are due. True when memory was refused }
function StepRefused(const AEngine: TGocciaEngine; const AFile: string; const ASource: UnicodeString): Boolean;
var
  R: TGocciaRunResult;
begin
  Result := False;
  try
    if AFile <> '' then
    begin
      if AFile[Length(AFile) - 2] = 'm' then AEngine.SourceKind := gskModule else AEngine.SourceKind := gskScript;
      R := AEngine.Start(AFile, ASource);
    end
    else
      repeat
        R := AEngine.RunPending(0);
      until not R.Ok or not R.HasPending;
    if not R.Ok then Fail(Turn + UnicodeString(AFile) + ' ' + R.ErrorMessage);
  except
    on EOutOfMemory do Result := True;
  end;
end;

{ three Scripts and two modules wait for one module, which then comes. They are started again after that, with memory }
function WaitingOnce(var AExpected: UnicodeString): Boolean;
const
  ENTRIES: array[0..4] of string = ('/a.js', '/b.mjs', '/c.js', '/d.mjs', '/e.js');
var
  Engine: TGocciaEngine;
  Error, Round, Comes, Ran: UnicodeString;
  Sources: array[0..High(ENTRIES)] of UnicodeString;
  Entry: string;
  I, J: Integer;
  Cut: Boolean;
begin
  Engine := NewTestEngine;
  try
    Engine.TimeoutMs := TIMEOUT_MS;
    RunOf(Engine, 'globalThis.ran = []; ""');
    for I := 1 to 2 do
    begin
      Round := IntToStr(I);
      if not Engine.DefineInlineVirtualModule('m' + Round + '=await new Promise((r) => { globalThis.come = r; });', '',
        Error) then Fail(Error);
      Comes := 'globalThis.come?.();';
      for J := 0 to High(ENTRIES) do
        Sources[J] := 'import "m' + Round + '"; ran.push("' + UnicodeString(ENTRIES[J]) + '");';
      Cut := False;
      if (I = 1) and (RefuseAt > 0) then Arm(RefuseAt);
      for J := 0 to High(ENTRIES) do Cut := StepRefused(Engine, ENTRIES[J], Sources[J]) or Cut;
      Cut := StepRefused(Engine, '/comes.js', Comes) or Cut;
      Cut := StepRefused(Engine, '', '') or Cut;
      Disarm;
      { what the refusal left }
      if Cut and (StepRefused(Engine, '/comes.js', Comes) or StepRefused(Engine, '', '')) then
        Fail(Turn + 'out of memory again');
      Ran := RunOf(Engine, 'ran.splice(0).join();');
      if RefuseAt = 0 then AExpected := Ran;
      if Cut then
      begin
        for Entry in ENTRIES do
          if Pos(UnicodeString(Entry), Ran) <> Ran.LastIndexOf(UnicodeString(Entry)) + 1 then
            Fail(Turn + UnicodeString(Entry) + ' ran twice: ' + Ran);
      end
      else if Ran <> AExpected then Fail(Turn + 'round ' + Round + ': ' + Ran);
      CollectMinor;
      CollectMajor;
    end;
  finally
    Engine.Free;
  end;
  Result := Refused;
end;

type
  { another agent's notify, which takes the lock of all waits }
  TNotifier = class(TThread)
  public
    Notified: PRTLEvent;
    procedure Execute; override;
  end;

procedure TNotifier.Execute;
begin
  SharedNotify(nil, 0, -1);
  RTLEventSetEvent(Notified);
end;

function SharedWaitsOnce(var AExpected: UnicodeString): Boolean;
const
  LOCK_WAIT_MS = 10 * 1000;
var
  Notifier: TNotifier;
  Notified: PRTLEvent;
  Start: QWord;
begin
  { a buffer whose own bytes are refused is a RangeError, which the script can catch }
  Current.Source := 'const log = globalThis.late = []; let b; try { b = new SharedArrayBuffer(64); } ' +
    'catch { b = new SharedArrayBuffer(64); } const s = new Int32Array(b); ' +
    'for (let i = 0; i < 12; i++) Atomics.waitAsync(s, i % 4, 0).value.then((v) => log.push(v + i)); ' +
    'return [0, 1, 2, 3].map((i) => Atomics.notify(s, i)).join();';
  Result := ScriptOnce(AExpected);
  Notified := RTLEventCreate;
  Notifier := TNotifier.Create(True);
  Notifier.Notified := Notified;
  Start := GetTickCount64;
  Notifier.Start;
  RTLEventWaitFor(Notified, LOCK_WAIT_MS);
  if GetTickCount64 - Start >= LOCK_WAIT_MS then
  begin
    Fail(Turn + 'another thread waits for the lock');
    { the program could not end either }
    Halt(1);
  end;
  Notifier.Free;
  RTLEventDestroy(Notified);
end;

{ agents, each of which gives a report. Its thread waits for the lock that a refused start would keep }
function AgentsOnce(var AExpected: UnicodeString): Boolean;
var
  Engine: TGocciaEngine;
  Got: UnicodeString;
  I: Integer;
begin
  Engine := NewTestEngine;
  try
    Engine.TimeoutMs := TIMEOUT_MS;
    InitAgentHost;
    RunOf(Engine, 'globalThis.work = () => { let r = ""; $262agent.start("$262.agent.report(\"from an agent\");"); ' +
      'for (;;) { const s = $262agent.getReport(); if (s !== null) return s; $262agent.sleep(1); } };');
    for I := 1 to 3 do
    begin
      if (I = 1) and (RefuseAt > 0) then Got := RunOf(Engine, 'arm(); work();') else Got := RunOf(Engine, 'work();');
      if (RefuseAt = 0) and (I = 1) then AExpected := Got;
      if (Got <> AExpected) and not ((I = 1) and Refused and (Got = OUT_OF_MEMORY)) then Fail(Turn + IntToStr(I) + ': ' + Got);
    end;
  finally
    Engine.Free;
  end;
  Result := Refused;
end;

{ more shared buffers than the engine's list of them has room for at first. A collection gives back the bytes of each,
  and what is charged for them, also of the one that the list had no memory for }
function SharedBuffersOnce(var AExpected: UnicodeString): Boolean;
const
  BUFFERS = 20;
  BUFFER_BYTES = 1000 * 1000;
  NO_BYTES = '<RangeError: Array buffer allocation failed>';
var
  Engine: TGocciaEngine;
  Got: UnicodeString;
  Charged, Used: Int64;
  At, I: Integer;
begin
  Engine := NewTestEngine;
  try
    Engine.TimeoutMs := TIMEOUT_MS;
    RunOf(Engine, 'globalThis.work = () => { if (armed) arm(); let n = 0; const all = []; while (all.length < count) { ' +
      'all.push(new SharedArrayBuffer(' + IntToStr(BUFFER_BYTES) + ')); n += all.at(-1).byteLength; } return n; }; ' +
      'globalThis.armed = true; globalThis.count = 1;');
    { what the engine makes once, for arm() and for an error that ends a run too, with nothing refused }
    RunOf(Engine, 'throw new RangeError("");');
    At := RefuseAt;
    RefuseAt := High(Integer);
    for I := 1 to 3 do RunOf(Engine, 'work();');
    RefuseAt := At;
    for I := 1 to 2 do
    begin
      RunOf(Engine, 'armed = ' + BoolToStr((I = 1) and (RefuseAt > 0), 'true', 'false') + '; count = ' + IntToStr(BUFFERS) + ';');
      CollectMinor;
      CollectMajor;
      Charged := HeapChargedExternalBytes;
      Used := GetFPCHeapStatus.CurrHeapUsed;
      Got := RunOf(Engine, 'work();');
      if (RefuseAt = 0) and (I = 1) then AExpected := Got;
      if (Got <> AExpected) and not ((I = 1) and Refused and ((Got = OUT_OF_MEMORY) or (Got = NO_BYTES))) then
        Fail(Turn + IntToStr(I) + ': ' + Got);
      CollectMinor;
      CollectMajor;
      if HeapChargedExternalBytes <> Charged then
        Fail(Turn + IntToStr(I) + ': ' + IntToStr(HeapChargedExternalBytes - Charged) + ' bytes still charged');
      if Int64(GetFPCHeapStatus.CurrHeapUsed) - Used >= BUFFER_BYTES then
        Fail(Turn + IntToStr(I) + ': ' + IntToStr(Int64(GetFPCHeapStatus.CurrHeapUsed) - Used) + ' bytes still taken');
    end;
  finally
    Engine.Free;
  end;
  Result := Refused;
end;

{ requests with a body, to a port that nobody listens on: what the run has charged for them against the memory limit is
  given back }
function RequestsOnce(var AExpected: UnicodeString): Boolean;
const
  BODY_BYTES = 1000 * 1000;
  { one that an ended run has cancelled leaves the list once its worker is done and another request is waited for }
  WAITS_MAX = 100;
  WAITS = 'fetch("' + NO_SERVER + '").catch(() => 0); 1;';
var
  Engine: TGocciaEngine;
  Got: UnicodeString;
  Before, Kept: Int64;
  I, Waited: Integer;

  function Charged: Int64;
  begin
    CollectMinor;
    CollectMajor;
    Result := HeapChargedExternalBytes;
  end;

begin
  Engine := NewTestEngine;
  try
    Engine.TimeoutMs := TIMEOUT_MS;
    RunOf(Engine, 'globalThis.body = new Uint8Array(' + IntToStr(BODY_BYTES) + '); globalThis.late = []; ' +
      'globalThis.work = () => { for (let i = 0; i < 2; i++) ' +
      'fetch("' + NO_SERVER + '", { method: "POST", body }).catch((e) => late.push(e.name)); return "sent"; }; work();');
    for I := 1 to 2 do
    begin
      Before := Charged;
      if (I = 1) and (RefuseAt > 0) then Got := WorkOf(Engine, 'late.length = 0; arm(); work();')
      else Got := WorkOf(Engine, 'late.length = 0; work();');
      if (RefuseAt = 0) and (I = 1) then AExpected := Got;
      if (Got <> AExpected) and not ((I = 1) and Refused and (Got = OUT_OF_MEMORY)) then Fail(Turn + IntToStr(I) + ': ' + Got);
      Waited := 0;
      repeat
        Kept := Charged - Before;
        if Kept < BODY_BYTES then Break;
        RunOf(Engine, WAITS);
        Inc(Waited);
      until Waited > WAITS_MAX;
      if Kept >= BODY_BYTES then Fail(Turn + IntToStr(I) + ': ' + IntToStr(Kept) + ' bytes still charged');
    end;
  finally
    Engine.Free;
  end;
  Result := Refused;
end;

{ one callback gives a value and one throws }
function OtherEngineOnce(var AExpected: UnicodeString): Boolean;
var
  Engine, Other: TGocciaEngine;
  Got: UnicodeString;
  I: Integer;
begin
  Other := nil;
  Engine := NewTestEngine;
  try
    Other := NewTestEngine;
    Engine.TimeoutMs := TIMEOUT_MS;
    Got := RunOf(Other, 'globalThis.calls = 0; const order = FFI.callback({ args: ["pointer", "pointer"], returns: "i32" }); ' +
      'globalThis.counts = order.create(() => { calls += [1, 2].map((v) => v * 2).length; return 0; }); ' +
      'globalThis.throws = order.create(() => { throw new RangeError("after " + (calls > 0)); }); ' +
      'counts.address + ", " + throws.address;');
    Got := 'const sort = FFI.open("' + LIBC + '").bind("qsort", { args: ["pointer", "' + SIZE_T + '", "' + SIZE_T + '", "' +
      SIZE_T + '"], returns: "void" }); ' +
      'globalThis.work = () => [' + Got + '].map((f) => { try { sort(new Int32Array(4), 4, 4, f); return "sorted"; } ' +
      'catch (e) { return e.name + " " + e.message; } }).join();';
    RunOf(Engine, Got);
    for I := 1 to 3 do
    begin
      if (I = 1) and (RefuseAt > 0) then Got := RunOf(Engine, 'arm(); work();') else Got := RunOf(Engine, 'work();');
      if (RefuseAt = 0) and (I = 1) then AExpected := Got;
      if (Got <> AExpected) and not ((I = 1) and Refused and (Got = OUT_OF_MEMORY)) then Fail(Turn + IntToStr(I) + ': ' + Got);
      Got := RunOf(Other, 'typeof calls + [3, 4].map((v) => v * 2);');
      if Got <> 'number6,8' then Fail(Turn + 'the other engine: ' + Got);
    end;
  finally
    Engine.Free;
    Other.Free;
  end;
  Result := Refused;
end;

procedure CheckCase(const AName: UnicodeString; AOnce: TRefusedOnce);
var
  Expected: UnicodeString;
  Refusals, Before: Integer;

  function Once: Boolean;
  begin
    Turn := AName + ', allocation ' + IntToStr(RefuseAt) + ' refused: ';
    Refused := False;
    try
      Result := AOnce(Expected);
    except
      on E: Exception do
      begin
        Disarm;
        Fail(Turn + UnicodeString(E.ClassName) + ' ' + UnicodeString(E.Message));
        Result := Refused;
      end;
    end;
  end;

begin
  Before := Failures;
  RefuseAt := 0;
  Once;
  if (Expected = '') or (Expected[1] = '<') then Fail(AName + ': ' + Expected);
  RefuseAt := StrToIntDef(ParamStr(2), 1);
  Refusals := 0;
  while (Failures - Before <= FAILURES_MAX) and Once do
  begin
    Inc(Refusals);
    Inc(RefuseAt);
  end;
  if Refusals = 0 then Fail(AName + ': nothing was refused');
  WriteLn(AName, ': ', Refusals, ' refusals, ', Failures - Before, ' failed checks');
end;

var
  I: Integer;
begin
  RefuseMemory;
  for I := Low(CASES) to High(CASES) do
    if Wanted(CASES[I].Name) then
    begin
      Current := CASES[I];
      CheckCase(Current.Name, ScriptOnce);
    end;
  if Wanted('waiting entries') then CheckCase('waiting entries', WaitingOnce);
  if Wanted('waits on shared memory') then CheckCase('waits on shared memory', SharedWaitsOnce);
  if Wanted('shared buffers') then CheckCase('shared buffers', SharedBuffersOnce);
  if Wanted('agents') then CheckCase('agents', AgentsOnce);
  if Wanted('requests') then CheckCase('requests', RequestsOnce);
  if Wanted('a callback of another engine') then CheckCase('a callback of another engine', OtherEngineOnce);
  Finish('runs without memory: ok');
end.
