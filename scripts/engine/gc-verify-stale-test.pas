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
    control  each store above with a live value instead: the run ends normally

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
var Y: PObj; Gap: PtrUInt;
begin
  CollectMinor;
  NewValueArray(4);   { the object is not the nursery's first cell }
  Y := NewPlainObject(VNull, 4);
  Result := MkPtr(Y);
  MovedKeep := Result;
  CollectMinor;
  if PtrOf(MovedKeep) = PtrOf(Result) then raise Exception.Create('the collection did not move the object');
  if Refill then
  begin
    Gap := PtrUInt(PByte(PtrOf(Result)) - NurseryStart);
    NewValueArray(Integer(Gap div SizeOf(TValue)) + 8);
    if PByte(PtrOf(Result)) >= NurseryTop then raise Exception.Create('the nursery did not refill past the address');
  end;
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
  else
    raise Exception.Create('unknown case ' + Which);
  { the collection that follows the stored or rooted value }
  CollectMinor;
end;

var
  Engine: TGocciaEngine;
  Which: string;
begin
  if ParamCount <> 1 then
  begin
    WriteLn(ErrOutput, 'usage: gc-verify-stale-test slot|element|temp|barrier|copied|control');
    Halt(2);
  end;
  Which := ParamStr(1);
  MovedKeep := VUndefined;
  Engine := TGocciaEngine.Create;
  try
    AddRoot(@MovedKeep);
    GCVerify := True;
    if Which = 'control' then
    begin
      Plant('slot', False);
      Plant('element', False);
      Plant('temp', False);
      Plant('barrier', False);
      Plant('copied', False);
      CollectMajor;
      WriteLn('control: no report');
    end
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
