program RunNoMemoryTest;

{ Refused memory ends a run and leaves the engine whole. In each case the test's memory manager refuses the first
  allocation after the script's arm(), then in an engine of its own the second, and so on until nothing is refused. The
  run gives the right result or ends as out of memory. The same script then runs again in the same engine, with memory:
  it meets the shapes, tables and caches that the refused run left, and gives the right result.

  A number as the argument runs that case alone, and a second one starts with that allocation. Prints "runs without memory: ok". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  SysUtils,

  Goccia.Core,
  Goccia.Embed,
  Goccia.HostAPI,
  Goccia.VM;

type
  TCase = record
    Name: UnicodeString;
    { the body of a function that returns a string }
    Source: UnicodeString;
  end;

const
  CASES: array[0..13] of TCase = (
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
     Source: 'const g = function* (n) { for (let i = 0; i < n; i++) { try { yield i; } finally { log.push(i); } } }; const log = []; ' +
       'let s = 0; for (const v of g(30)) s += v; const it = g(5); it.next(); it.return(); ' +
       'const f = async (x) => { await null; log.push(x); return x + 1; }; Promise.all([f(1), f(2)]).then((v) => log.push(...v)); ' +
       'return s + log.join();'),
    (Name: 'regular expressions';
     Source: 'let r = ""; for (let i = 0; i < 6; i++) { const x = new RegExp("(?<k>[a-f" + i + "]+)-(\\d{1," + (i + 1) + "})", "giu"); ' +
       'r += "abc-123 ff-9 d" + i + "-77".replace(x, "<$2$<k>>"); r += JSON.stringify("abc-123 ff-9".match(x)); ' +
       'x.lastIndex = 0; const m = x.exec("xx abc-123"); r += m.index + m.groups.k; } return r;'),
    (Name: 'typed arrays and buffers';
     Source: 'let r = ""; for (let n = 1; n < 5; n++) { const b = new ArrayBuffer(n * 64, { maxByteLength: 1024 }); const u = new Uint8Array(b), ' +
       'f = new Float64Array(b); for (let i = 0; i < u.length; i++) u[i] = i; b.resize(n * 128); r += u.length + "," + f.length + ' +
       'u.slice(3, 6).join() + new DataView(b).getUint32(4); } return r;'),
    (Name: 'JSON, spread and destructuring';
     Source: 'const o = JSON.parse("{\"a\":[1,2,{\"b\":\"\\u00e4\"}],\"c\":{\"d\":null,\"e\":1.5}}"); const { a: [x, ...y], c: { d = 4, ...z } } = o; ' +
       'const t = { ...o, ...z, n: [...y, x] }; return JSON.stringify(t, null, 2) + JSON.stringify(structuredClone(t));'),
    (Name: 'closures, BigInt, Date, Proxy';
     Source: 'const fs = []; for (let i = 0; i < 40; i++) { let c = i; fs.push(() => c++); } let s = 0n; for (const f of fs) { f(); ' +
       's = s * 3n + BigInt(f()); } const p = new Proxy({ q: 1 }, { get: (t, k) => k in t ? t[k] : k, ownKeys: () => ["q", "r"], ' +
       'getOwnPropertyDescriptor: () => ({ value: 1, enumerable: true, configurable: true }) }); ' +
       'return String(s) + p.q + p.zz + Object.keys(p) + new Date(86400000).toISOString() + `t${s}`;')
  );
  { which allocations are refused in turn: each of the first ones, then ever fewer, so that a case with many ends }
  EACH_OF_THE_FIRST = 300;
  STEP_DIVISOR = 100;

var
  Armed, Refused: Boolean;
  { the thread whose allocations count: an engine's timer thread allocates too }
  TestThread: TThreadID;
  Remaining, RefuseAt, Failures: Integer;
  OldManager, NewManager: TMemoryManager;

procedure Fail(const AMessage: UnicodeString);
begin
  Inc(Failures);
  WriteLn(ErrOutput, 'FAIL ', Copy(AMessage, 1, 300));
end;

{ an allocation of any kind: refused when its turn has come }
procedure MeetAllocation;
begin
  if not Armed or (GetCurrentThreadId <> TestThread) then Exit;
  Dec(Remaining);
  if Remaining > 0 then Exit;
  Armed := False;
  Refused := True;
  raise EOutOfMemory.Create('refused by the test');
end;

function RefusingGetMem(ASize: PtrUInt): Pointer;
begin
  MeetAllocation;
  Result := OldManager.GetMem(ASize);
end;

function RefusingAllocMem(ASize: PtrUInt): Pointer;
begin
  MeetAllocation;
  Result := OldManager.AllocMem(ASize);
end;

function RefusingReallocMem(var AMemory: Pointer; ASize: PtrUInt): Pointer;
begin
  if ASize > 0 then MeetAllocation;
  Result := OldManager.ReallocMem(AMemory, ASize);
end;

function ArmNative(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Remaining := RefuseAt;
  Armed := RefuseAt > 0;
  Res := VUndefined;
  Result := True;
end;

{ what the script gives, '<out of memory>' when the run ended so, or the error it threw }
function RunOf(const AEngine: TGocciaEngine; const ASource: UnicodeString): UnicodeString;
var
  R: TGocciaRunResult;
begin
  try
    R := AEngine.Run('/case.js', ASource);
    if R.Ok then Result := R.ResultText
    else Result := '<' + R.ErrorMessage + '>';
  except
    on E: EOutOfMemory do Result := '<out of memory>';
    on E: Exception do Result := '<' + UnicodeString(E.ClassName) + ' ' + UnicodeString(E.Message) + '>';
  end;
  Armed := False;
end;

{ the case with the refused allocation, then twice without. The expected result: RefuseAt 0's }
function RefusedOnce(const ACase: TCase; var AExpected: UnicodeString): Boolean;
var
  Engine: TGocciaEngine;
  Got, Turn: UnicodeString;
  I: Integer;
begin
  Turn := ACase.Name + ', allocation ' + IntToStr(RefuseAt) + ' refused: ';
  Refused := False;
  Engine := TGocciaEngine.Create;
  try
    Engine.ResultForm := grfString;
    Engine.SourceKind := gskScript;
    { the whole language }
    Engine.Profile := Default(TLangProfile);
    if not Engine.PrepareHost(Got) then raise Exception.Create('prepare: ' + string(Got));
    DefineNative(GlobalObj, 'arm', @ArmNative, 0);
    Got := RunOf(Engine, 'globalThis.work = () => { ' + ACase.Source + ' }; arm(); work();');
    if RefuseAt = 0 then AExpected := Got
    else if (Got <> AExpected) and not (Refused and (Got = '<out of memory>')) then Fail(Turn + Got);
    for I := 1 to 2 do
    begin
      Got := RunOf(Engine, 'work();');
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

procedure CheckCase(const ACase: TCase);
var
  Expected: UnicodeString;
  Refusals, Before: Integer;
begin
  Before := Failures;
  RefuseAt := 0;
  RefusedOnce(ACase, Expected);
  if (Expected = '') or (Expected[1] = '<') then Fail(ACase.Name + ': ' + Expected);
  RefuseAt := StrToIntDef(ParamStr(2), 1);
  Refusals := 0;
  while RefusedOnce(ACase, Expected) do
  begin
    Inc(Refusals);
    if RefuseAt < EACH_OF_THE_FIRST then Inc(RefuseAt) else Inc(RefuseAt, RefuseAt div STEP_DIVISOR);
  end;
  WriteLn(ACase.Name, ': ', Refusals, ' refusals, ', Failures - Before, ' failed checks');
end;

var
  I: Integer;
begin
  TestThread := GetCurrentThreadId;
  GetMemoryManager(OldManager);
  NewManager := OldManager;
  NewManager.GetMem := @RefusingGetMem;
  NewManager.AllocMem := @RefusingAllocMem;
  NewManager.ReallocMem := @RefusingReallocMem;
  SetMemoryManager(NewManager);
  for I := Low(CASES) to High(CASES) do
    if (ParamStr(1) = '') or (IntToStr(I) = ParamStr(1)) then CheckCase(CASES[I]);
  if Failures > 0 then
  begin
    WriteLn(Failures, ' checks failed');
    Halt(1);
  end;
  WriteLn('runs without memory: ok');
end.
