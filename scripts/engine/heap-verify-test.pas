program HeapVerifyTest;

{ The heap check of --gc-verify (VerifyHeap in Goccia.Core) finds a fault in every kind of field it reads and names
  the cell's field: a pointer into the nursery that no write barrier recorded, one to a freed cell and one that no
  cell starts at. Each fault is planted in an engine's heap by a store that goes past the write barrier. A finding
  ends the process with status 70, so the test runs itself once for each fault and reads what that run printed.
  A heap of almost three hundred pages with no fault in it passes, so no pointer into any of them is called bad. }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes,
  Process,
  SysUtils,
  Goccia.Core,
  Goccia.Embed;

const
  ENGINE_FAULT_STATUS = 70;
  PAGED_ARRAYS = 4500;        { of PAGED_CAP values each: 16 to a page, so 282 pages }
  PAGED_CAP = 2040;
  LARGE_CAP = 4000;           { a cell over 16,384 bytes, which is in no page }

type
  TFault = record
    Name: string;
    Expected: string;         { what the finding says: the collection's phase is before it, the value after it }
    Phase: string;
  end;

const
  FAULTS: array[0..14] of TFault = (
    (Name: 'elements-young'; Expected: 'field elements (nursery) = '; Phase: 'barrier'),
    (Name: 'slot-young'; Expected: 'field slot[1] (nursery) = '; Phase: 'barrier'),
    (Name: 'data-young'; Expected: 'field data[5] (nursery) = '; Phase: 'barrier'),
    (Name: 'large-young'; Expected: 'field data[3000] (nursery) = '; Phase: 'barrier'),
    (Name: 'value-young'; Expected: 'field value (nursery) = '; Phase: 'barrier'),
    (Name: 'getter-young'; Expected: 'field getter (nursery) = '; Phase: 'barrier'),
    (Name: 'setter-young'; Expected: 'field setter (nursery) = '; Phase: 'barrier'),
    (Name: 'strbuf-young'; Expected: 'field strbuf (nursery) = '; Phase: 'barrier'),
    (Name: 'slot-freed'; Expected: 'field slot[0] (freed) = '; Phase: 'minor'),
    (Name: 'overflow-freed'; Expected: 'field overflow (freed) = '; Phase: 'minor'),
    (Name: 'aux1-invalid'; Expected: 'field aux1 (invalid) = '; Phase: 'minor'),
    (Name: 'aux2-unaligned'; Expected: 'field aux2 (invalid) = '; Phase: 'minor'),
    (Name: 'first-page-invalid'; Expected: 'field data[0] (invalid) = '; Phase: 'minor'),
    (Name: 'last-page-invalid'; Expected: 'field data[4499] (invalid) = '; Phase: 'minor'),
    (Name: 'last-page-freed'; Expected: 'field data[4499] (freed) = '; Phase: 'minor')
  );

function Top: Pointer;
begin
  Result := PtrOf(RootAt(TempTop - 1));
end;

{ a young plain object }
function Young: TValue;
begin
  Result := MkPtr(NewPlainObject(VNull, 2));
end;

{ the address a pointer value holds, Bytes further on }
function Off(V: TValue; Bytes: Integer): TValue;
begin
  Result := MkPtr(PByte(PtrOf(V)) + Bytes);
end;

{ roots an old object with two properties, the first of which holds an old object }
function OldObject: PObj;
begin
  PushRoot(Young);
  AddProperty(Top, AtomOf('first'), VNull, pfDefault);
  AddProperty(Top, AtomOf('second'), VNull, pfDefault);
  PushRoot(Young);
  CollectMinor;
  Result := PtrOf(RootAt(TempTop - 2));
  Result^.Slots[0] := RootAt(TempTop - 1);
end;

{ roots an old value array of Cap values }
function OldArray(Cap: Integer): PValueArray;
var I: Integer;
begin
  PushRoot(MkPtr(NewValueArray(Cap)));
  Result := Top;
  for I := 0 to Cap - 1 do Result^.Data[I] := VNull;
  Result^.Len := Cap;
  CollectMinor;
  Result := Top;
end;

{ roots an old array of PAGED_ARRAYS old arrays }
function PagedArrays: PValueArray;
var I, Outer: Integer; A: PValueArray;
begin
  OldArray(PAGED_ARRAYS);
  Outer := TempTop - 1;
  for I := 0 to PAGED_ARRAYS - 1 do
  begin
    A := NewValueArray(PAGED_CAP);
    A^.Len := 0;
    PushRoot(MkPtr(A));
    if (I and 127 = 127) or (I = PAGED_ARRAYS - 1) then CollectMinor;
  end;
  Result := PtrOf(RootAt(Outer));
  for I := 0 to PAGED_ARRAYS - 1 do Result^.Data[I] := RootAt(Outer + 1 + I);
end;

procedure Plant(const Name: string);
var O: PObj; A: PValueArray; U: PUpval; G: PAccessor; S: PStr;
begin
  if Name = 'none' then PagedArrays
  else if Name = 'elements-young' then OldObject^.Elements := PtrOf(Young)
  else if Name = 'slot-young' then
  begin
    O := OldObject;
    O^.Slots[1] := Young;
  end
  else if Name = 'data-young' then
  begin
    A := OldArray(8);
    A^.Data[5] := Young;
  end
  else if Name = 'large-young' then
  begin
    A := OldArray(LARGE_CAP);
    A^.Data[3000] := Young;
  end
  else if Name = 'value-young' then
  begin
    PushRoot(MkPtr(NewUpval));
    U := Top;
    U^.Value := VNull;
    U^.StackIndex := -1;
    CollectMinor;
    U := Top;
    U^.Value := Young;
  end
  else if (Name = 'getter-young') or (Name = 'setter-young') then
  begin
    PushRoot(MkPtr(NewAccessor(VNull, VNull)));
    CollectMinor;
    G := Top;
    if Name = 'getter-young' then G^.Getter := Young else G^.Setter := Young;
  end
  else if Name = 'strbuf-young' then
  begin
    PushRoot(StrFromUnicode(StringOfChar(WideChar('a'), 2000)));
    PushRoot(StrFromUnicode(StringOfChar(WideChar('b'), 2000)));
    PushRoot(ConcatStrings(PtrOf(RootAt(TempTop - 2)), PtrOf(RootAt(TempTop - 1))));
    CollectMinor;
    S := Top;
    if (S^.Hdr.Flags and cfBuffered) = 0 then
    begin
      WriteLn('the concatenation made no buffered string');
      Halt(1);
    end;
    PPointer(@S^.Chars[0])^ := PtrOf(Young);
  end
  else if Name = 'slot-freed' then PCell(PtrOf(OldObject^.Slots[0]))^.Kind := ckFree
  else if Name = 'overflow-freed' then
  begin
    O := OldObject;
    O^.Overflow := PtrOf(O^.Slots[0]);
    O^.Slots[0] := VNull;
    PCell(O^.Overflow)^.Kind := ckFree;
  end
  else if Name = 'aux1-invalid' then
  begin
    O := OldObject;
    O^.Aux1 := Off(O^.Slots[0], 8);
  end
  else if Name = 'aux2-unaligned' then
  begin
    { in no page, where only the alignment tells }
    O := OldObject;
    O^.Aux2 := Off(MkPtr(@Output), 1);
  end
  else if Name = 'first-page-invalid' then
  begin
    A := PagedArrays;
    A^.Data[0] := Off(A^.Data[0], 8);
  end
  else
  begin
    A := PagedArrays;
    if Name = 'last-page-invalid' then A^.Data[PAGED_ARRAYS - 1] := Off(A^.Data[PAGED_ARRAYS - 1], 8)
    else PCell(PtrOf(A^.Data[PAGED_ARRAYS - 1]))^.Kind := ckFree;
  end;
end;

{ the run of one fault: what it plants, then the collection that has to find it }
procedure RunFault(const Name: string);
var Engine: TGocciaEngine; Err: UnicodeString;
begin
  Engine := TGocciaEngine.Create;
  if not Engine.PrepareHost(Err) then
  begin
    WriteLn('host set-up: ', Err);
    Halt(1);
  end;
  GCVerify := True;
  Plant(Name);
  CollectMinor;
  WriteLn('no finding');
end;

{ runs this program for one fault; its exit status, and both outputs in Printed }
function RunSelf(const Name: string; out Printed: string): Integer;
var P: TProcess; Buffer: array[0..1023] of Byte; Count: Integer; Part: RawByteString;
begin
  Printed := '';
  P := TProcess.Create(nil);
  try
    P.Executable := ParamStr(0);
    P.Parameters.Add(Name);
    P.Options := [poUsePipes, poStderrToOutPut];
    P.Execute;
    repeat
      Count := P.Output.Read(Buffer, SizeOf(Buffer));
      SetString(Part, PAnsiChar(@Buffer[0]), Count);
      Printed := Printed + string(Part);
    until Count <= 0;
    P.WaitOnExit;
    Result := P.ExitStatus;
  finally
    P.Free;
  end;
end;

var
  Failed: Boolean;

procedure Check(const Name, Phase, Expected: string; Status: Integer);
var Printed: string; Got: Integer;
begin
  Got := RunSelf(Name, Printed);
  if (Got = Status) and (Pos(Expected, Printed) > 0) and ((Phase = '') or (Pos('heap verify (' + Phase + ' ', Printed) = 1)) then
    WriteLn('ok   ', Name, ': ', Expected)
  else
  begin
    WriteLn('FAIL ', Name, ': expected "', Expected, '" and exit status ', Status, ', got exit status ', Got, ' and: ', Printed);
    Failed := True;
  end;
end;

var
  I: Integer;
begin
  if ParamCount > 0 then
  begin
    RunFault(ParamStr(1));
    Halt(0);
  end;
  Check('none', '', 'no finding', 0);
  for I := 0 to High(FAULTS) do Check(FAULTS[I].Name, FAULTS[I].Phase, FAULTS[I].Expected, ENGINE_FAULT_STATUS);
  if Failed then Halt(1);
  WriteLn('ok');
end.
