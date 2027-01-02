program GcVerifyStaleTest;

{ Heap verification (`--gc-verify`, `GCVerify`) reports a pointer to a nursery cell that a minor collection moved,
  instead of letting it through (#2830). A native that keeps a young value in a Pascal local across an allocation
  holds the cell's old address once that allocation collects; stored or rooted afterwards, the address leads into
  the emptied nursery, past its used part, or, once the nursery has refilled, into the middle of a new cell.

  This program plants such a pointer itself, with no engine defect behind it: it keeps a young object's address,
  has a minor collection move the object, and uses the address afterwards, in the place its argument names:

    slot     an old object's slot, after the nursery refilled past the address
    element  an old array's element, likewise
    temp     a temporary root (PushRoot), likewise
    barrier  an old object's slot, stored through the write barrier right after the collection, while the nursery
             is empty
    copied   a young object's slot, which the next collection copies
    dead     a temporary root with the address of an object that died in a collection which the system refused memory
             (ADR 0439): the nursery keeps what lived there, and the address is in its used part, where a cell was
    unlisted an old object's slot with such an address, before the collection that looks at every old cell because
             the one before was refused memory
    script   a store a script makes right after the collection, with no collection after it. The second argument
             names the store (SCRIPT_STORES). The same store runs 5,000 times before, so where the target has the JIT
             the machine code of the baseline compiler makes it, and of the optimizing tier for the hot- stores;
             GOCCIA_OPT=0 turns that tier off and GOCCIA_JIT=0 leaves every store to the interpreter
    control  each store above with a live value instead: the run ends normally

  A last argument, cut, has a memory limit lower the nursery's bound below the address first, as a heap near its limit
  does: the address then lies outside the part of the nursery that allocations use (temp, barrier, copied, script).

  The verifier ends the process with exit status 70 and its report; scripts/engine/gc-verify-stale-test.sh runs
  each case and checks the status and the report. Without the check a case either goes on with the stale value or
  stops inside the collector with an access violation (exit status 217), and the program reports that. }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  SysUtils,
  Goccia.Core,
  Goccia.Embed,
  Goccia.VM;

var
  { a registered root (AddRoot): what keeps a moved object alive }
  MovedKeep: TValue;
  Cut: Boolean;   { the nursery's bound is lowered below the address (LowerBound) }

{ the emptied nursery's bound lowered below the address V, by a limit that leaves the heap half a mebibyte }
procedure LowerBound(V: TValue);
begin
  HeapCeiling := HeapUsedBytes + HeapChargedExternalBytes + 512 * 1024;
  NurseryFitDown;
  if (PByte(PtrOf(V)) < NurseryLimit) or (PByte(PtrOf(V)) >= NurseryEnd) then
    raise Exception.Create('the address is not past the nursery''s bound');
end;

{ an old plain object with one property, its value undefined }
function OldObject: PObj;
var O: PObj;
begin
  O := NewPlainObject(VNull, 4);
  AddProperty(O, AtomOf('a'), VUndefined, pfDefault);
  PushRoot(MkPtr(O));
  CollectMinor;
  Result := PObj(PtrOf(RootAt(TempTop - 1)));
  PopRoots(1);
  if (Result^.Hdr.Flags and cfOld) = 0 then raise Exception.Create('the object did not become old');
end;

{ an old array of two holes, its elements old too }
function OldArray: PObj;
begin
  PushRoot(MkPtr(NewArray(2, 2)));
  CollectMinor;
  Result := PObj(PtrOf(RootAt(TempTop - 1)));
  PopRoots(1);
  if ((Result^.Hdr.Flags and cfOld) = 0) or ((Result^.Elements^.Hdr.Flags and cfOld) = 0) then
    raise Exception.Create('the array did not become old');
end;

{ the address a young object had before a minor collection moved it; the object is kept alive by a root, as the
  value a native copied into a local is kept alive by whatever else holds it. With Refill, the nursery is then
  filled past the address by one cell that starts before it, so the address lies inside that cell }
function MovedAddress(Refill: Boolean): TValue;
var Y: PObj; Gap: PtrUInt; I: Integer;
begin
  CollectMinor;
  NewValueArray(4);   { the object is not the nursery's first cell }
  if Cut then
    for I := 1 to 100 do NewValueArray(400);   { and past the bound LowerBound sets }
  Y := NewPlainObject(VNull, 4);
  Result := MkPtr(Y);
  MovedKeep := Result;
  CollectMinor;
  if PtrOf(MovedKeep) = PtrOf(Result) then raise Exception.Create('the collection did not move the object');
  if Cut then LowerBound(Result)
  else if Refill then
  begin
    Gap := PtrUInt(PByte(PtrOf(Result)) - NurseryStart);
    NewValueArray(Integer(Gap div SizeOf(TValue)) + 8);
    if PByte(PtrOf(Result)) >= NurseryTop then raise Exception.Create('the nursery did not refill past the address');
  end;
end;

const
  WARM_STORES = 5000;   { past the baseline compiler's and the optimizing tier's thresholds }

var
  StaleRun: Boolean;    { whether the script's last store gets a stale value; a live one otherwise }
  LastReached: Boolean;   { next returned the last store's value }

{ the natives of the script case. next(i) returns the value of the script's store i: a new object, and for the last
  store a stale or a live one right after a collection that left the container old and the nursery empty }
function NextValue(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  if Args[1] = MkInt(WARM_STORES) then   { (Args[0] is the receiver) }
  begin
    LastReached := True;
    if StaleRun then
    begin
      Res := MovedAddress(False);
      Exit(True);
    end
    else
    begin
      CollectMinor;
      CollectMinor;
    end;
  end;
  Res := MkPtr(NewPlainObject(VNull, 0));
  Result := True;
end;

{ stored() ends a run that stored a stale value, so no later collection finds it }
function Stored(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  if StaleRun and LastReached then
  begin
    WriteLn(ErrOutput, 'FAIL script: the write barrier let the stale pointer through');
    Halt(1);
  end;
  Result := True;
end;

type
  TScriptStore = record
    Name: string;
    Make, Store: UnicodeString;   { the container (box), and the function that makes store i into it }
  end;

const
  SCRIPT_STORES: array[0..11] of TScriptStore = (
    (Name: 'property'; Make: '({ a: null })'; Store: '(box, i) => { box.a = next(i); }'),
    (Name: 'overflow';
     Make: '{ const o = {}; for (const k of Array.from({ length: 40 }, (_, n) => n)) o["p" + k] = null; return o; }';
     Store: '(box, i) => { box.p39 = next(i); }'),
    (Name: 'element'; Make: '[null, null]'; Store: '(box, i) => { box[0] = next(i); }'),
    (Name: 'hole'; Make: 'new Array(5001)'; Store: '(box, i) => { box[i] = next(i); }'),
    (Name: 'captured'; Make: '{ let kept = null; return { set: (i) => { kept = next(i); }, get: () => kept }; }';
     Store: '(box, i) => { box.set(i); }'),
    (Name: 'push'; Make: '[]'; Store: '(box, i) => { box.push(next(i)); }'),
    { the container of these three is made before next collects }
    (Name: 'field'; Make: 'class { a = next(this.constructor.i); }';
     Store: '(box, i) => { box.i = i; return new box(); }'),
    (Name: 'object-literal'; Make: 'null'; Store: '(box, i) => ({ a: 1, b: next(i) })'),
    (Name: 'array-literal'; Make: '[0]'; Store: '(box, i) => [...box, next(i)]'),
    { functions whose arithmetic makes the optimizing tier compile them, their store included }
    (Name: 'hot-property'; Make: '({ to: { a: null }, put: (to, k, v) => { to.a = v; return k * 2 + 1; } })';
     Store: '(box, i) => box.put(box.to, i % 2, next(i))'),
    (Name: 'hot-element'; Make: '({ to: [null, null], put: (to, k, v) => { to[k] = v; return k * 2 + 1; } })';
     Store: '(box, i) => box.put(box.to, i % 2, next(i))'),
    (Name: 'hot-captured';
     Make: '{ let kept = null; return { put: (k, v) => { kept = v; return k * 2 + 1; }, get: () => kept }; }';
     Store: '(box, i) => box.put(i % 2, next(i))')
  );

{ runs the named script store WARM_STORES times with a new object and once more with a value from right after a
  collection }
procedure RunScript(Engine: TGocciaEngine; const Which: string; Stale: Boolean);
var I: Integer; R: TGocciaRunResult;
begin
  StaleRun := Stale;
  LastReached := False;
  for I := Low(SCRIPT_STORES) to High(SCRIPT_STORES) do
    if SCRIPT_STORES[I].Name = Which then
    begin
      R := Engine.Run('/' + UnicodeString(Which) + '.js',
        '{ const make = () => ' + SCRIPT_STORES[I].Make + ';' + #10 +
        'const store = ' + SCRIPT_STORES[I].Store + ';' + #10 +
        'const run = (box) => {' + #10 +
        '  for (const i of Array.from({ length: ' + IntToStr(WARM_STORES) + ' }, (_, n) => n)) store(box, i);' + #10 +
        '  store(box, ' + IntToStr(WARM_STORES) + ');' + #10 +
        '  stored();' + #10 +
        '};' + #10 +
        'run(make()); }' + #10);
      if not R.Ok then raise Exception.Create('the script failed: ' + string(R.ErrorMessage));
      if not LastReached then raise Exception.Create('the script did not make its last store');
      Exit;
    end;
  raise Exception.Create('unknown script store ' + Which);
end;

const
  LARGE_ARRAY = 5000;      { values of an array whose cell is in no page, so moving it asks for its memory }
  LARGE_BYTES = 32768;     { fewer bytes than that array or a page takes }

var
  Refusing: Boolean;       { what asks for LARGE_BYTES or more gets no memory }
  OldManager: TMemoryManager;

function RefusingGetMem(ASize: PtrUInt): Pointer;
begin
  if Refusing and (ASize >= LARGE_BYTES) then raise EOutOfMemory.Create('refused by the test');
  Result := OldManager.GetMem(ASize);
end;

{ a minor collection that gets no memory to move a large array, so that the array stays in the nursery. Returns an
  object's value after it: of one that a root holds, or of one that nothing holds, whose cell is gone }
function AfterRefusal(Live: Boolean): TValue;
var Manager: TMemoryManager; Ended: Boolean;
begin
  CollectMinor;
  Result := MkPtr(NewPlainObject(VNull, 0));
  if Live then PushRoot(Result) else PushRoot(VUndefined);
  PushRoot(MkPtr(NewValueArray(LARGE_ARRAY)));
  GetMemoryManager(OldManager);
  Manager := OldManager;
  Manager.GetMem := @RefusingGetMem;
  SetMemoryManager(Manager);
  Ended := False;
  Refusing := True;
  try
    CollectMinor;
  except
    on EOutOfMemory do Ended := True;
  end;
  Refusing := False;
  SetMemoryManager(OldManager);
  if not Ended or (PByte(PtrOf(RootAt(TempTop - 1))) < NurseryStart) or
     (PByte(PtrOf(RootAt(TempTop - 1))) >= NurseryTop) then
    raise Exception.Create('the large array did not stay in the nursery');
  if Live then Result := RootAt(TempTop - 2)
  else if PByte(PtrOf(Result)) >= NurseryTop then raise Exception.Create('the address is not in the used part');
  PopRoots(2);
end;

procedure Plant(const Which: string; Stale: Boolean);
var O, A, Z: PObj; V: TValue;
begin
  O := OldObject;
  PushRoot(MkPtr(O));
  if Which = 'slot' then
  begin
    if Stale then V := MovedAddress(True) else V := MkPtr(NewPlainObject(VNull, 0));
    O := PObj(PtrOf(RootAt(TempTop - 1)));
    SetSlot(O, 0, V);
  end
  else if Which = 'element' then
  begin
    A := OldArray;
    PushRoot(MkPtr(A));
    if Stale then V := MovedAddress(True) else V := MkPtr(NewPlainObject(VNull, 0));
    A := PObj(PtrOf(RootAt(TempTop - 1)));
    ValueArrayStore(A^.Elements, 0, V);
  end
  else if Which = 'temp' then
  begin
    if Stale then V := MovedAddress(True) else V := MkPtr(NewPlainObject(VNull, 0));
    PushRoot(V);
  end
  else if Which = 'barrier' then
  begin
    if Stale then V := MovedAddress(False)
    else
    begin
      CollectMinor;
      V := MkPtr(NewPlainObject(VNull, 0));
    end;
    O := PObj(PtrOf(RootAt(TempTop - 1)));
    SetSlot(O, 0, V);
  end
  else if Which = 'copied' then
  begin
    { no collection between the value and its store }
    if Stale then V := MovedAddress(True) else V := MkPtr(NewPlainObject(VNull, 0));
    Z := NewPlainObject(VNull, 4);
    AddProperty(Z, AtomOf('a'), VUndefined, pfDefault);
    PushRoot(MkPtr(Z));
    if (Z^.Hdr.Flags and cfOld) <> 0 then raise Exception.Create('the object holding the value is not young');
    SetSlot(Z, 0, V);
  end
  else if Which = 'dead' then PushRoot(AfterRefusal(not Stale))
  else if Which = 'unlisted' then
  begin
    V := AfterRefusal(not Stale);
    O := PObj(PtrOf(RootAt(TempTop - 1)));
    O^.Slots[0] := V;   { (no barrier: the cell is not remembered, as when the system had no memory to remember it) }
  end
  else
    raise Exception.Create('unknown case ' + Which);
  { the collection that follows the stored or rooted value }
  CollectMinor;
end;

var
  Engine: TGocciaEngine;
  Which: string;
  Err: UnicodeString;
  I: Integer;
begin
  Cut := (ParamCount > 1) and (ParamStr(ParamCount) = 'cut');
  if (ParamCount < 1) or (ParamCount - Ord(Cut) <> 1 + Ord(ParamStr(1) = 'script')) then
  begin
    WriteLn(ErrOutput, 'usage: gc-verify-stale-test slot|element|temp|barrier|copied|dead|unlisted|script <store>|control [cut]');
    Halt(2);
  end;
  Which := ParamStr(1);
  MovedKeep := VUndefined;
  Engine := TGocciaEngine.Create;
  try
    AddRoot(@MovedKeep);
    GCVerify := True;
    if not Engine.PrepareHost(Err) then raise Exception.Create('the host set-up failed: ' + string(Err));
    DefineNative(GlobalObj, 'next', @NextValue, 1);
    DefineNative(GlobalObj, 'stored', @Stored, 0);
    if Which = 'control' then
    begin
      Plant('slot', False);
      Plant('element', False);
      Plant('temp', False);
      Plant('barrier', False);
      Plant('copied', False);
      Plant('dead', False);
      Plant('unlisted', False);
      for I := Low(SCRIPT_STORES) to High(SCRIPT_STORES) do RunScript(Engine, SCRIPT_STORES[I].Name, False);
      CollectMinor;   { a major collection starts with an empty nursery }
      CollectMajor;
      WriteLn('control: no report');
    end
    else if Which = 'script' then RunScript(Engine, ParamStr(2), True)
    else
    begin
      Plant(Which, True);
      WriteLn(ErrOutput, 'FAIL ', Which, ': the verifier let the stale pointer through');
      Halt(1);
    end;
  finally
    GCVerify := False;
    Dec(ExtraRootCount);
    Engine.Free;
  end;
end.
