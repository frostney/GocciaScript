program CollectionNoMemoryTest;

{ A collection that the system refuses memory leaves every value a program can still reach as it was (#4029). In each
  case the test's memory manager refuses the first allocation after the script's arm(), then in an engine of its own
  the second, and so on until nothing is refused, so that every place where a collection asks for memory is refused
  once: a page to move young cells to, and the lists of what is still to be marked, of old cells that point to young
  ones and of what waits for a weak collection's key. The run ends as out of memory or as if nothing had been refused,
  and its values are right then, and after two further collections. So are the host's: handles, and pointers attached
  to objects, whose clean-up runs once and only for the objects that are gone.

  GOCCIA_NURSERY_KB=64 makes the collections many and the test short; GOCCIA_GC_VERIFY=1 checks the heap after each.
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
  CASES: array[0..5] of TCase = (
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
       'globalThis.set = new WeakSet(); globalThis.refs = []; ' +
       'globalThis.dies = (() => { const o = {}; map.set(o, { o }); return new WeakRef(o); })();';
     Source: 'arm(); for (const head of chains) { let k = head; for (let n = 1; n < 60; n++) { ' +
       'const next = { i: head.i + n }; map.set(k, next); set.add(next); map.set({}, [next]); refs.push(new WeakRef(next)); k = next; } }' +
       'collect(false); collect(true);';
     Check: 'chains.every((head) => { let k = head, n = 0; for (let next = map.get(k); next; next = map.get(k)) { ' +
       'n += 1; if (next.i !== head.i + n || ended && !set.has(next)) return false; k = next; } return ended ? n === 59 : true; }) && ' +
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
     Check: 'kept.every((o, i) => o.i === i) && !told.includes(-1) && new Set(told).size === told.length')
  );

  OBJECTS = 60;

  { which allocations are refused in turn: each of the first ones, then ever fewer, so that a case with many ends }
  EACH_OF_THE_FIRST = 150;
  STEP_DIVISOR = 60;

var
  { the allocations still let through before one is refused (Armed), and whether one was }
  Armed, Refused: Boolean;
  { heap verification, as the environment asks for it }
  Verify: Boolean;
  { the thread whose allocations count: an engine's timer thread allocates too }
  TestThread: TThreadID;
  Remaining, RefuseAt: Integer;
  OldManager, NewManager: TMemoryManager;
  Failures, Collections: Integer;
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
  Disarm;
  Refused := True;
  if GCInMinor then Inc(Collections);
  raise EOutOfMemory.Create('refused by the test');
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

function ArmNative(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Remaining := RefuseAt;
  Armed := True;
  GCVerify := False;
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
  if Major then CollectMajor;
  Result := True;
end;

procedure CleanUp(AData: Pointer);
begin
  Inc(CleanedUp[PtrInt(AData)]);
end;

{ what Source gives, '<out of memory>' when the run ended so, or the error it threw }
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
  end;
  Disarm;
end;

procedure CheckCase(const ACase: TCase);
var
  Engine: TGocciaEngine;
  Held: array[0..OBJECTS - 1] of TGocciaHandle;
  H: TGocciaHandle;
  Got, Turn: UnicodeString;
  I, Round, Refusals, InMinor: Integer;
begin
  RefuseAt := 1;
  Refusals := 0;
  InMinor := Collections;
  repeat
    Turn := ACase.Name + ', allocation ' + IntToStr(RefuseAt) + ' refused: ';
    Refused := False;
    FillChar(CleanedUp, SizeOf(CleanedUp), 0);
    Engine := TGocciaEngine.Create;
    try
      Engine.ResultForm := grfString;
      Engine.SourceKind := gskScript;
      { the whole language }
      Engine.Profile := Default(TLangProfile);
      if not Engine.PrepareHost(Got) then raise Exception.Create('prepare: ' + string(Got));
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
    if not Refused then Break;
    Inc(Refusals);
    if RefuseAt < EACH_OF_THE_FIRST then Inc(RefuseAt) else Inc(RefuseAt, RefuseAt div STEP_DIVISOR);
  until False;
  if Refusals = 0 then Fail(ACase.Name + ': nothing was refused');
  WriteLn(ACase.Name, ': ', Refusals, ' refusals, ', Collections - InMinor, ' of them in a minor collection');
end;

var
  I: Integer;
begin
  TestThread := GetCurrentThreadId;
  Verify := GetEnvironmentVariable('GOCCIA_GC_VERIFY') <> '';
  GetMemoryManager(OldManager);
  NewManager := OldManager;
  NewManager.GetMem := @CountedGetMem;
  NewManager.AllocMem := @CountedAllocMem;
  NewManager.ReallocMem := @CountedReallocMem;
  SetMemoryManager(NewManager);
  for I := Low(CASES) to High(CASES) do
    if (ParamStr(1) = '') or (IntToStr(I) = ParamStr(1)) then CheckCase(CASES[I]);
  if Collections = 0 then Fail('no collection was refused memory');
  if Failures > 0 then
  begin
    WriteLn(Failures, ' checks failed');
    Halt(1);
  end;
  WriteLn('collections without memory: ok');
end.
