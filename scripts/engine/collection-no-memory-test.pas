program CollectionNoMemoryTest;

{ A collection that the system refuses memory leaves every value a program can still reach as it was (#4029). In each
  case the test's memory manager refuses the first allocation after the script's arm(), then in an engine of its own
  the second, and so on until nothing is refused, so that every place where a collection asks for memory is refused
  once: a page to move young cells to, and the lists of what is still to be marked, of old cells that point to young
  ones and of what waits for a weak collection's key. The run ends as out of memory or as if nothing had been refused,
  and its values are right then, and after two further collections. So are the host's: handles, and pointers attached
  to objects, whose clean-up runs once and only for the objects that are gone. Then the same with a shortage that lasts:
  all that is asked for from the refused allocation to the end of the run is refused, and so is all that a collection
  of the next run asks for. The raise of EOutOfMemory is refused its memory too then, and raises it all the same
  (#4103). Every other refusal of the first kind has such a next run too. Then a case compiles and runs one script
  (COMPILED) again and again, each time with the next allocation refused, once for either kind of shortage. The last
  case has two engines under one memory limit: the inner one collects the outer one, which waits.

  GOCCIA_NURSERY_KB=64 makes the collections many and the test short; GOCCIA_GC_VERIFY=1 checks the heap after each.
  A number as the argument runs that case alone.
  Prints "collections without memory: ok". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  SysUtils,

  Goccia.Core,
  Goccia.Embed,
  Goccia.Handles,
  Goccia.HostAPI,
  Goccia.VM;

type
  TCase = record
    Name: UnicodeString;
    { runs with nothing refused }
    First: UnicodeString;
    { calls arm() before what is refused memory }
    Source: UnicodeString;
    { true when every value is right, however far Source came }
    Check: UnicodeString;
  end;

const
  CASES: array[0..8] of TCase = (
    { a page of old space for each few of them }
    (Name: 'objects and strings'; First: 'globalThis.keep = [];';
     Source: 'arm(); for (let i = 0; i < 12000; i++) keep.push({ i, s: "x" + i });';
     Check: 'keep.every((o, j) => o.i === j && o.s === "x" + j)'),
    { strings too long for a page }
    (Name: 'large strings'; First: 'globalThis.keep = [];';
     Source: 'arm(); for (let i = 0; i < 40; i++) keep.push(`${i},`.repeat(3000));';
     Check: 'keep.every((s, i) => s === `${i},`.repeat(3000))'),
    { young objects that only old ones name, more than the list of those has room for at first }
    (Name: 'old objects that point to young ones';
     First: 'globalThis.olds = Array.from({ length: 70000 }, (_, i) => ({ i, v: null })); collect(true);';
     Source: 'arm(); for (const o of olds) o.v = { n: o.i }; collect(false); collect(true);';
     Check: 'olds.every((o, i) => o.i === i && (o.v === null || o.v.n === i))'),
    { a value is the next entry's key, so each step of the marking finds one entry more }
    (Name: 'weak collections';
     First: 'globalThis.chains = Array.from({ length: 30 }, (_, i) => ({ i })); globalThis.map = new WeakMap(); ' +
       'globalThis.set = new WeakSet(); globalThis.refs = []; globalThis.sets = 0; ' +
       'globalThis.dies = (() => { const o = {}; map.set(o, { o }); return new WeakRef(o); })();';
     Source: 'arm(); for (const head of chains) { let k = head; for (let n = 1; n < 60; n++) { ' +
       'const next = { i: head.i + n }; map.set(k, next); sets++; set.add(next); map.set({}, [next]); refs.push(new WeakRef(next)); k = next; } }' +
       'collect(false); collect(true);';
     { every entry that was set is there, and none answers for an object that is no key }
     Check: '(() => { let found = 0; return chains.every((head) => { let k = head, n = 0; for (let next = map.get(k); next; next = map.get(k)) { ' +
       'n += 1; if (next.i !== head.i + n || ended && !set.has(next)) return false; k = next; } found += n; return true; }) && found === sets; })() && ' +
       'Array.from({ length: 3000 }, () => ({})).every((o) => !map.has(o)) && ' +
       'refs.every((r, j) => r.deref()?.i === Math.floor(j / 59) + j % 59 + 1)'),
    { more than one list of cells to be marked holds, and shapes of prototypes that are gone }
    (Name: 'a major collection';
     First: 'globalThis.wide = Array.from({ length: 90000 }, (_, i) => [i]); ' +
       'for (let i = 0; i < 300; i++) Object.create({ i }).own = i;';
     Source: 'arm(); collect(true); collect(true);';
     Check: 'wide.every((a, i) => a[0] === i)'),
    { finalizers and regular expressions, whose own lists a collection keeps }
    (Name: 'finalizers';
     First: 'globalThis.told = []; globalThis.registry = new FinalizationRegistry((n) => told.push(n)); ' +
       'globalThis.kept = Array.from({ length: 200 }, (_, i) => ({ i })); kept.forEach((o) => registry.register(o, -1)); ' +
       'for (let i = 0; i < 200; i++) { registry.register({}, i); new RegExp("a" + i).test("a"); }';
     Source: 'arm(); collect(false); collect(true); for (let i = 0; i < 2000; i++) kept.push({ i: i + 200 }); collect(true);';
     Check: 'kept.every((o, i) => o.i === i) && !told.includes(-1) && new Set(told).size === told.length'),
    { what the JIT knows of shapes that are gone; each check leaves new objects in old ones }
    (Name: 'doubles in properties';
     First: 'globalThis.olds = Array.from({ length: 2000 }, (_, i) => ({ x: i + 0.5, y: 0.25, v: { n: i } })); ' +
       'let sum = 0; for (let r = 0; r < 100; r++) for (const o of olds) { o.x = o.x + o.y * 0.5; sum += o.x; } ' +
       'for (let i = 0; i < 300; i++) Object.create({ i }).own = i + 0.5; collect(false);';
     Source: 'arm(); collect(true); collect(true);';
     Check: 'olds.every((o, i) => { const right = o.v.n === i && o.x === i + 0.5 + 12.5; o.v = { n: i }; return right; })'),
    { a frame below the top one, with a register that nothing reads again }
    (Name: 'a caller with a dead register';
     First: 'globalThis.inner = () => { arm(); collect(false); collect(false); return 1; }; ' +
       'globalThis.outer = () => { const dead = { a: 1 }; if (dead.a !== 1) return 0; const r = inner(); return r + 0; };';
     Source: 'outer();';
     Check: 'true'),
    { set from the inside out, so that each step finds 200 keys: more in the second than their list has room for }
    (Name: 'weak collections in several steps';
     First: 'globalThis.heads = Array.from({ length: 200 }, (_, i) => ({ i })); globalThis.map = new WeakMap(); ' +
       'globalThis.fill = () => { const [x, y, z] = [1, 2, 3].map(() => heads.map((h) => ({ i: h.i }))); ' +
       'y.forEach((o, i) => map.set(o, z[i])); x.forEach((o, i) => map.set(o, y[i])); heads.forEach((h, i) => map.set(h, x[i])); };';
     Source: 'fill(); arm(); collect(false); collect(true);';
     Check: 'heads.every((h) => map.get(map.get(map.get(h)))?.i === h.i)')
  );

  { a little of everything the parser and the compiler read, which ask for memory in far more places than a collection.
    Its TypeScript makes the engine compile the whole script at once: scripts/engine/setup-no-memory-test.pas has functions
    that are compiled at their first call }
  COMPILED: UnicodeString =
    '(function () {'#10 +
    'const o = { a: 1, "b": 2, 3: 4, [`c${1}`]: 5, get d() { return 6; }, set d(v) { this.a = v; }, e(x = 1, ...r) { return x + r.length; },'#10 +
    '  async *f() { yield 1; }, g: null, ...{ h: 1 }, get ["i" + 1]() { return 1; } };'#10 +
    'class A<T> { static #p = 1; #q: number = 2; x; static s = 1; [Symbol.iterator]() { return null; } get y() { return this.#q; }'#10 +
    '  set y(v) { this.#q = v; } static { A.z = A.#p; } static get w() { return 1; } constructor(a, b = 2) { this.a = a; this.b = b; }'#10 +
    '  #m() { return 1; } n() { return this.#m(); } static async t() { await 1; } }'#10 +
    'class B extends A { constructor() { super(...[1]); } n() { return super.n() + super["n"](); } }'#10 +
    'const { a, b: [c, ...d], e: { f = 3 } = {}, ...rest } = { a: 1, b: [2, 3], g: 4 };'#10 +
    'let n = 0, m; [n, m = 5] = [1]; ({ a: n, ...m } = { a: 2, q: 1 });'#10 +
    'outer: for (let i = 0; i < 3; i++) { for (const v of [1, 2]) { if (v === 2) continue outer; else n += v; } }'#10 +
    'for (const k in { a: 1 }) n += k.length; var w = 0; while (w < 2) w++; do { w--; } while (w > 0);'#10 +
    'switch (n) { case 1: n = 0; break; case 5: { n++; } default: n += 1; }'#10 +
    'try { throw new Error(`t${n}u${w}`); } catch ({ message }) { n += message.length; } finally { n ||= 1; }'#10 +
    'const tag = (s, ...v) => s.raw.length + v.length; n += tag`x${1}y${2}`; n = (1, n); n ??= 3; n **= 1;'#10 +
    'function* gen(x) { const r = yield x; yield* [r, 2]; } const g = [...gen(1)];'#10 +
    'const h = async (x) => { await x; for await (const y of [1]) n += y; }; h?.(1); o.e?.<number>(1, ...[2]); o?.["a"]?.b; new.target?.a;'#10 +
    'const re = /a(b)|[c-d]+/giu, big = 12n * 3n; delete o.a; void 0; typeof n === "number" && !(n in o) || -n + +n - ~n;'#10 +
    'function typed<T>(x: T, y?: number): T { return x as T; } typed<number>(1); new A<string>(1);'#10 +
    'enum E { P, Q = 5 } namespace N { export const z = 1; } type U = string | number; interface I { a: number }'#10 +
    'function sloppy(a, b) { arguments[0] = 2; return a + b; } if (sloppy(1, 2) === 4) debugger; label: { break label; }'#10 +
    'return [n, new B().n() + E.Q].join(); })()';

  OBJECTS = 60;
  SHARED_LIMIT = 64 * 1024 * 1024;

  { which allocations are refused in turn: each of the first ones, then ever fewer, so that a case with many ends }
  EACH_OF_THE_FIRST = 150;
  STEP_DIVISOR = 60;
  { with a shortage that lasts }
  LASTING_EACH_OF_THE_FIRST = 40;
  LASTING_STEP_DIVISOR = 8;

var
  { the allocations still let through before one is refused (Armed), and whether one was }
  Armed, Refused: Boolean;
  { every allocation after that one is refused too, and with it what raising the exception asks for }
  Lasting: Boolean;
  { heap verification, as the environment asks for it }
  Verify: Boolean;
  { the thread whose allocations count: an engine's timer thread allocates too }
  TestThread: TThreadID;
  Remaining, RefuseAt: Integer;
  OldManager, NewManager: TMemoryManager;
  Failures: Integer;
  { refusals in minor and in major collections, and whether collect() runs a major one }
  Collections, Majors: Integer;
  InMajor: Boolean;
  { the share of the engine that waits, which is current while it is collected, and the refusals then }
  WaitingShare: THeapShare;
  InWaiting: Integer;
  { how often each attached pointer was cleaned up }
  CleanedUp: array[0..OBJECTS - 1] of Integer;
  Tag: Byte;

procedure Fail(const AMessage: UnicodeString);
begin
  Inc(Failures);
  WriteLn(ErrOutput, 'FAIL ', AMessage);
end;

{ (the check of the heap needs memory itself, which is not what is refused here) }
procedure Disarm;
begin
  if Armed then GCVerify := Verify;
  Armed := False;
end;

{ an allocation of any kind: refused when its turn has come }
procedure MeetAllocation;
begin
  if not Armed or (GetCurrentThreadId <> TestThread) then Exit;
  Dec(Remaining);
  if Remaining > 0 then Exit;
  if not Lasting then Disarm;
  Refused := True;
  if GCInMinor then Inc(Collections);
  if InMajor then Inc(Majors);
  if (WaitingShare <> nil) and (HeapShare = WaitingShare) then Inc(InWaiting);
  { as System and SysUtils do when memory runs out: the exception is an object they made at the start }
  OutOfMemoryError;
end;

function CountedGetMem(ASize: PtrUInt): Pointer;
begin
  MeetAllocation;
  Result := OldManager.GetMem(ASize);
end;

function CountedAllocMem(ASize: PtrUInt): Pointer;
begin
  MeetAllocation;
  Result := OldManager.AllocMem(ASize);
end;

function CountedReallocMem(var AMemory: Pointer; ASize: PtrUInt): Pointer;
begin
  if ASize > 0 then MeetAllocation;
  Result := OldManager.ReallocMem(AMemory, ASize);
end;

procedure Arm;
begin
  Remaining := RefuseAt;
  Armed := True;
  GCVerify := False;
end;

function ArmNative(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Arm;
  Res := VUndefined;
  Result := True;
end;

{ collect(major) }
function CollectNative(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var
  Major: Boolean;
begin
  Res := VUndefined;
  Major := (Argc > 0) and (Args[1] = VTrue);
  CollectMinor;
  { (only ever right after a minor one) }
  if Major then
  begin
    InMajor := True;
    try
      CollectMajor;
    finally
      InMajor := False;
    end;
  end;
  Result := True;
end;

procedure CleanUp(AData: Pointer);
begin
  Inc(CleanedUp[PtrInt(AData)]);
end;

{ what Source gives, '<out of memory>' when the run ended so, or the error it threw }
function RunOf(const AEngine: TGocciaEngine; const ASource: UnicodeString; const AFileName: UnicodeString = '/case.js'): UnicodeString;
var
  R: TGocciaRunResult;
begin
  try
    R := AEngine.Run(AFileName, ASource);
    Disarm;
    if R.Ok then Result := R.ResultText
    else Result := '<' + R.ErrorMessage + '>';
  except
    on E: EOutOfMemory do Result := '<out of memory>';
  end;
  Disarm;
end;

{ the next allocation to refuse }
procedure NextTurn;
var
  First, Divisor: Integer;
begin
  if Lasting then First := LASTING_EACH_OF_THE_FIRST else First := EACH_OF_THE_FIRST;
  if Lasting then Divisor := LASTING_STEP_DIVISOR else Divisor := STEP_DIVISOR;
  if RefuseAt < First then Inc(RefuseAt) else Inc(RefuseAt, RefuseAt div Divisor);
end;

function NewEngine: TGocciaEngine;
var
  Error: UnicodeString;
begin
  Result := TGocciaEngine.Create;
  Result.ResultForm := grfString;
  Result.SourceKind := gskScript;
  { the whole language }
  Result.Profile := Default(TLangProfile);
  if not Result.PrepareHost(Error) then raise Exception.Create('prepare: ' + string(Error));
end;

procedure CheckCase(const ACase: TCase);
var
  Engine: TGocciaEngine;
  Held: array[0..OBJECTS - 1] of TGocciaHandle;
  H: TGocciaHandle;
  Got, Turn: UnicodeString;
  I, Round, Refusals, InMinor, InMajors, At: Integer;
  { the run with Source was refused memory }
  Met, WasLasting: Boolean;
begin
  RefuseAt := 1;
  Refusals := 0;
  InMinor := Collections;
  InMajors := Majors;
  repeat
    Turn := ACase.Name + ', allocation ' + IntToStr(RefuseAt) + ' refused: ';
    if Lasting then Turn := ACase.Name + ', allocations from ' + IntToStr(RefuseAt) + ' on refused: ';
    Refused := False;
    FillChar(CleanedUp, SizeOf(CleanedUp), 0);
    Engine := NewEngine;
    try
      DefineNative(GlobalObj, 'arm', @ArmNative, 0);
      DefineNative(GlobalObj, 'collect', @CollectNative, 1);
      GCVerify := False;
      Got := RunOf(Engine, 'globalThis.ended = false; ' + ACase.First + ' 1;');
      GCVerify := Verify;
      if Got <> '1' then Fail(ACase.Name + ': its first script: ' + Got);
      { the host holds the even ones on, and lets go of the others }
      for I := 0 to High(Held) do
      begin
        Held[I] := Engine.Values.ParseJSON('{"i":[' + IntToStr(I) + ']}');
        Engine.Values.Attach(Held[I], @Tag, Pointer(PtrInt(I)), CleanUp);
      end;
      for I := 0 to High(Held) do
        if Odd(I) then Engine.Values.Release(Held[I]);

      Got := RunOf(Engine, ACase.Source + ' ended = true; 1;');
      if (Got <> '1') and not (Refused and (Got = '<out of memory>')) then Fail(Turn + Got);
      Met := Refused;
      if Lasting or Odd(RefuseAt) then
      begin
        { (compiled before it is armed) a collection that is refused all it asks for }
        At := RefuseAt;
        WasLasting := Lasting;
        RefuseAt := 1;
        Lasting := True;
        Got := RunOf(Engine, 'arm(); collect(false); 1;');
        if (Got <> '1') and (Got <> '<out of memory>') then Fail(Turn + 'the next run: ' + Got);
        RefuseAt := At;
        Lasting := WasLasting;
      end;

      for Round := 0 to 2 do
      begin
        Got := RunOf(Engine, ACase.Check);
        if Got <> 'true' then Fail(Turn + 'its values, after ' + IntToStr(Round) + ' further collections: ' + Got);
        for I := 0 to High(Held) do
          if not Odd(I) then
          begin
            H := Engine.Values.GetProperty(Held[I], 'i');
            if (Engine.Values.ToJSON(H) <> '[' + IntToStr(I) + ']') or (Engine.Values.Attached(Held[I], @Tag) <> Pointer(PtrInt(I))) or
               (CleanedUp[I] <> 0) then
              Fail(Turn + 'the host''s object ' + IntToStr(I));
            Engine.Values.Release(H);
          end;
        if Failures > 5 then Exit;
        if Round < 2 then RunOf(Engine, 'for (let i = 0; i < 3000; i++) globalThis.litter = [i]; collect(' +
          LowerCase(BoolToStr(Round = 1, True)) + ');');
      end;
      { nothing uses these any more, and by now a collection had the memory to see it }
      for I := 0 to High(Held) do
        if CleanedUp[I] <> Ord(Odd(I)) then
          Fail(Turn + 'the pointer of object ' + IntToStr(I) + ' was cleaned up ' + IntToStr(CleanedUp[I]) + ' times');
      if RunOf(Engine, 'typeof dies === "undefined" || dies.deref() === undefined') <> 'true' then
        Fail(Turn + 'a weak collection kept what nothing uses');
    finally
      Engine.Free;
    end;
    if not Met then Break;
    Inc(Refusals);
    NextTurn;
  until False;
  if Refusals = 0 then Fail(ACase.Name + ': nothing was refused');
  Write(ACase.Name);
  if Lasting then Write(', a shortage that lasts');
  WriteLn(': ', Refusals, ' refusals, ', Collections - InMinor, ' allocations in minor collections and ', Majors - InMajors,
    ' in major ones');
end;

{ refuses each allocation of a compile and its run in turn, in an engine that ran the script before: what the parser and
  the compiler had built by then is not freed twice, and the same engine compiles the same script right after }
procedure CheckCompile;
const
  TURNS_OF_ONE_ENGINE = 50;
  EXPECTED = '16,7';
var
  Engine: TGocciaEngine;
  Got, Turn: UnicodeString;
  Turns: Integer;
begin
  RefuseAt := 1;
  Turns := 0;
  Engine := nil;
  try
    repeat
      Turn := 'a script being compiled, allocation ' + IntToStr(RefuseAt) + ' refused: ';
      if Lasting then Turn := 'a script being compiled, allocations from ' + IntToStr(RefuseAt) + ' on refused: ';
      if Turns mod TURNS_OF_ONE_ENGINE = 0 then
      begin
        FreeAndNil(Engine);
        Engine := NewEngine;
        Got := RunOf(Engine, COMPILED, '/case.ts');
        if Got <> EXPECTED then Fail('a script being compiled: ' + Got);
      end;
      Refused := False;
      Arm;
      Got := RunOf(Engine, COMPILED, '/case.ts');
      if (Got <> EXPECTED) and not (Refused and (Got = '<out of memory>')) then Fail(Turn + Got);
      if not Refused then Break;
      Inc(Turns);
      Got := RunOf(Engine, COMPILED, '/case.ts');
      if Got <> EXPECTED then Fail(Turn + 'the next run: ' + Got);
      if Failures > 5 then Exit;
      Inc(RefuseAt);
    until False;
  finally
    Engine.Free;
  end;
  if Turns = 0 then Fail('a script being compiled: nothing was refused');
  Write('a script being compiled');
  if Lasting then Write(', a shortage that lasts');
  WriteLn(': ', Turns, ' refusals');
end;

procedure ArmHost(const AValues: IGocciaValues; AData: Pointer; const AThis: TGocciaHandle;
  const AArgs: array of TGocciaHandle; var ARes: TGocciaHandle);
begin
  Arm;
end;

{ inner(): an engine within the caller's memory limit, as a sandbox's nested run makes one. It asks for more than there
  is, so its own heap is collected and then the caller's }
procedure InnerHost(const AValues: IGocciaValues; AData: Pointer; const AThis: TGocciaHandle;
  const AArgs: array of TGocciaHandle; var ARes: TGocciaHandle);
var
  Outer, Own: THeapShare;
  Inner: TGocciaEngine;
  Got: UnicodeString;
begin
  Outer := THeapShare.Create(nil);
  SetHeapShare(Outer);
  Own := THeapShare.Create(HeapShare);
  Inner := NewEngine;
  WaitingShare := Outer;
  try
    Inner.MaxMemory := SHARED_LIMIT;
    Inner.LimitWithin(0, nil, Own);
    Inner.Values.SetProperty(Inner.Values.GlobalObject, 'arm', Inner.Values.NewFunction('arm', 0, ArmHost));
    Got := RunOf(Inner, 'arm(); let met; try { new ArrayBuffer(' + IntToStr(SHARED_LIMIT) + '); } catch (e) { met = e.name; } met;');
    if (Got <> 'RangeError') and not (Refused and (Got = '<out of memory>')) then
      Fail('allocation ' + IntToStr(RefuseAt) + ' refused, the inner engine: ' + Got);
  finally
    WaitingShare := nil;
    Inner.Free;
    Own.Free;
    HeapReturns;
    SetHeapShare(nil);
    Outer.Free;
  end;
end;

{ an engine that waits is collected for another one under the same limit }
procedure CheckWaitingEngine;
const
  VALUES_RIGHT = 'olds.every((o, i) => o.i === i && o.v.n === i) && young.every((o, i) => o.length === 60 * i + 1 && o.every((v) => v.n === i))';
var
  Engine: TGocciaEngine;
  Got, Turn: UnicodeString;
  Refusals, Round: Integer;
begin
  RefuseAt := 1;
  Refusals := 0;
  repeat
    Turn := 'an engine that waits, allocation ' + IntToStr(RefuseAt) + ' refused: ';
    Refused := False;
    Engine := NewEngine;
    try
      Engine.MaxMemory := SHARED_LIMIT;
      DefineNative(GlobalObj, 'collect', @CollectNative, 1);
      Engine.Values.SetProperty(Engine.Values.GlobalObject, 'inner', Engine.Values.NewFunction('inner', 0, InnerHost));
      Got := RunOf(Engine, 'globalThis.olds = Array.from({ length: 500 }, (_, i) => ({ i, v: null })); collect(true); ' +
        { arrays of sizes that no page holds cells of yet }
        'for (const o of olds) o.v = { n: o.i }; globalThis.young = Array.from({ length: 8 }, (_, i) => Array(60 * i + 1).fill({ n: i })); ' +
        'inner(); ' + VALUES_RIGHT);
      if Got <> 'true' then Fail(Turn + 'its values: ' + Got);
      for Round := 1 to 2 do
      begin
        RunOf(Engine, 'for (let i = 0; i < 3000; i++) globalThis.litter = [i]; collect(' + LowerCase(BoolToStr(Round = 2, True)) + ');');
        Got := RunOf(Engine, VALUES_RIGHT);
        if Got <> 'true' then Fail(Turn + 'its values, after ' + IntToStr(Round) + ' further collections: ' + Got);
      end;
      if Failures > 5 then Exit;
    finally
      Engine.Free;
    end;
    if not Refused then Break;
    Inc(Refusals);
    NextTurn;
  until False;
  if InWaiting = 0 then Fail('an engine that waits: nothing was refused while it was collected');
  WriteLn('an engine that waits: ', Refusals, ' refusals, ', InWaiting, ' of them while it was collected');
end;

var
  I: Integer;
  Mode: Boolean;
begin
  TestThread := GetCurrentThreadId;
  Verify := GetEnvironmentVariable('GOCCIA_GC_VERIFY') <> '';
  GetMemoryManager(OldManager);
  NewManager := OldManager;
  NewManager.GetMem := @CountedGetMem;
  NewManager.AllocMem := @CountedAllocMem;
  NewManager.ReallocMem := @CountedReallocMem;
  SetMemoryManager(NewManager);
  for Mode := False to True do
  begin
    Lasting := Mode;
    for I := Low(CASES) to High(CASES) do
      if (ParamStr(1) = '') or (IntToStr(I) = ParamStr(1)) then CheckCase(CASES[I]);
    if (ParamStr(1) = '') or (ParamStr(1) = IntToStr(Length(CASES))) then CheckCompile;
  end;
  Lasting := False;
  if (ParamStr(1) = '') or (ParamStr(1) = IntToStr(Length(CASES) + 1)) then CheckWaitingEngine;
  if (Collections = 0) and (ParamStr(1) <> IntToStr(Length(CASES))) then Fail('no collection was refused memory');
  if Failures > 0 then
  begin
    WriteLn(Failures, ' checks failed');
    Halt(1);
  end;
  WriteLn('collections without memory: ok');
end.
