unit Goccia.Typed;
{ ArrayBuffer, typed arrays and DataView storage.

  A buffer (okArrayBuffer): Aux1 = the bytes cell (its Len is the capacity: maxByteLength for a resizable one),
  Aux2 = the current byte length; OFlags bfShared (a SharedArrayBuffer: Native = its Goccia.Shared block),
  bfResizable (resizable / growable), bfDetached, bfExternal (an embedder's bytes, NewArrayBufferOverBytes: Aux1
  undefined, Native = their address).
  A typed array (okTypedArray): Aux1 = its buffer, Aux2 = its fixed length or -1 (length-tracking), Pad = its byte
  offset, OFlags = kind shl 4. TALength is the spec's TypedArrayLength of a fresh buffer witness record: 0 when the
  view is out of bounds or the buffer detached; on a fixed-length, attached, unshared buffer it is Aux2 directly. }
{$mode delphiunicode}{$H+}
{$I Goccia.Checks.inc}
{$MINFPCONSTPREC 64}
{$POINTERMATH ON}
{$INLINE ON}
{$Q-}{$R-}

interface

uses
  SysUtils, Math, Goccia.BigInteger, Goccia.Core, Goccia.Shared, Goccia.BigIntV;

const
  ckBytes = 10;
  okTypedArray = 14;
  okArrayBuffer = 15;
  okDataView = 16;

  { a fixed-length ArrayBuffer over bytes an embedder owns (NewArrayBufferOverBytes): Native = their address; the
    buffer holds a reference to the embedder's TBytes until it is collected, detached or its engine ends }
  bfExternal = $04;
  { the most bytes a script's ArrayBuffer allocation and an external buffer (NewArrayBufferOverBytes) take: larger
    ones are a RangeError (CreateByteDataBlock cannot get the memory, and views keep offsets and lengths in 32 bits).
    A SharedArrayBuffer's block has its own ceiling (Goccia.Shared). }
  MAX_BUFFER_BYTES = Int64(1) shl 30;
  bfImmutable = $10;   { an immutable ArrayBuffer (the Immutable ArrayBuffer proposal): its bytes never change }
  bfShared = $20;
  bfResizable = $40;
  bfDetached = $80;
  { the buffers whose bytes are not in the bytes cell at Aux1, or are not to be read there: every fast path that
    reads (bfNoCellRead) or writes (bfNoCellWrite) the cell directly leaves them to the general path }
  bfNoCellRead = bfShared or bfResizable or bfDetached or bfExternal;
  bfNoCellWrite = bfNoCellRead or bfImmutable;

  taInt8 = 0; taUint8 = 1; taUint8C = 2; taInt16 = 3; taUint16 = 4; taInt32 = 5; taUint32 = 6;
  taFloat32 = 7; taFloat64 = 8; taFloat16 = 9; taBigInt64 = 10; taBigUint64 = 11;
  TAKindCount = 12;
  TAElemSize: array[0..TAKindCount - 1] of Integer = (1, 1, 1, 2, 2, 4, 4, 4, 8, 2, 8, 8);
  TANames: array[0..TAKindCount - 1] of UnicodeString = ('Int8Array', 'Uint8Array', 'Uint8ClampedArray',
    'Int16Array', 'Uint16Array', 'Int32Array', 'Uint32Array', 'Float32Array', 'Float64Array', 'Float16Array',
    'BigInt64Array', 'BigUint64Array');

type
  PBytes = ^TBytesCell;
  TBytesCell = packed record
    Hdr: TCellHeader;
    Len: Int64;
    Data: array[0..0] of Byte;
  end;

{ the bytes NewBuffer allocates for a buffer of capacity Cap: its TBytesCell plus its ArrayBuffer object }
function BufferBytes(Cap: Int64): Int64;
function NewArrayBuffer(Len: Int64; Proto: TValue): PObj;
{ a resizable buffer: MaxLen bytes reserved, Len in use }
function NewResizableBuffer(Len, MaxLen: Int64; Proto: TValue): PObj;
{ an ordinary fixed-length ArrayBuffer whose bytes are Bytes' own memory, not a copy: what native code writes there a
  view reads, and the other way round. The buffer holds a reference to Bytes (its reference count), dropped when the
  buffer is collected, detached (transfer copies the bytes into an ordinary buffer first) or its engine ends, so the
  memory lives as long as either side holds it. The bytes count against the memory limit only as the embedder
  charged them. An empty Bytes gives an ordinary empty buffer; past MAX_BUFFER_BYTES the result is nil and nothing is
  kept. The embedder touches the bytes only from the engine's thread, or serialises every access across threads: the
  engine treats them as unshared (subword Atomics on them are plain loads and stores). }
function NewArrayBufferOverBytes(const Bytes: TBytes; Proto: TValue): PObj;
{ the engine ends (EngineDone, before its heap goes): the references its external buffers still hold are dropped }
procedure ExternalBuffersDone;
{ the embedder's bytes an external buffer holds (nil for any other buffer): a caller that lends their address past
  script code (an FFI call) keeps this reference meanwhile, since a detach drops the buffer's own }
function ExternalBufferBytes(Buf: PObj): TBytes;
function BufferData(Buf: PObj): PByte; inline;
{ the current byte length (0 once detached) }
function BufferLen(Buf: PObj): Int64; inline;
function BufferMaxLen(Buf: PObj): Int64;
function BufferDetached(Buf: PObj): Boolean; inline;
{ 25.1.3.5 DetachArrayBuffer: the bytes go, every view sees length 0 }
procedure DetachBuffer(Buf: PObj);
{ IsImmutableBuffer of a typed array's or a DataView's buffer }
function ViewImmutable(V: PObj): Boolean; inline;
function TAKind(O: PObj): Integer; inline;
function TAIsBig(O: PObj): Boolean; inline;
function TALength(O: PObj): Integer; inline;
function TALengthSlow(O: PObj): Integer;
{ 10.4.5.12 IsTypedArrayOutOfBounds (a detached buffer counts as out of bounds) }
function TAOutOfBounds(O: PObj): Boolean;
function TAData(O: PObj): PByte; inline;
function TAGet(O: PObj; Idx: Integer): TValue; inline;
{ number kinds (a BigInt kind ignores these: its stores go through TASetBig) }
procedure TASet(O: PObj; Idx: Integer; D: Double); inline;
procedure TASetInt(O: PObj; Idx: Integer; I: Int32); inline;
{ BigInt64 / BigUint64: the value's low 64 bits }
procedure TASetBig(O: PObj; Idx: Integer; Q: QWord);
function NewTypedArray(Kind: Integer; Buf: TValue; ByteOffset, Len: Integer; Proto: TValue): PObj;

type
  TBytesRead = (brRead,
    { not a buffer or a view of one }
    brNoBytes,
    { a view of a detached buffer, or of one that no longer covers it }
    brOutOfBounds);
{ the bytes V shows: an ArrayBuffer's or a SharedArrayBuffer's whole, or the part a typed array or a DataView covers. P
  points at the first of the Len bytes, nil when there is none, and is right until the next allocation: a reader that
  allocates, collects or runs script code before its last byte asks again, or takes a copy (CopyBytesOf). Len is 0
  unless the result is brRead }
function ReadBytesOf(V: TValue; out P: PByte; out Len: Int64): TBytesRead;
{ ReadBytesOf's bytes, copied: Bytes stay as they were read whatever runs next. They are native memory, which the memory
  limit does not see: a native that keeps them charges them first (Goccia.Core THeapExternalCharge) }
function CopyBytesOf(V: TValue; out Bytes: TBytes): TBytesRead;

{ IEEE 754 binary16 (Float16Array, DataView, Math.f16round): round to nearest, ties to even }
function DoubleToHalf(D: Double): Word;
function HalfToDouble(H: Word): Double;
{ BigInt values of 64-bit integers, and a BigInt's low 64 bits (two's complement) }
function BigFromInt64(I: Int64): TValue;
function BigFromUInt64(Q: QWord): TValue;
function BigToU64(V: TValue): QWord;

implementation

uses
  Goccia.ThreadState;

function NewBuffer(Cap, Len: Int64; Proto: TValue; Flags: Byte): PObj;
var B: PBytes;
begin
  PushRoot(Proto);   { the bytes' allocation can move a young prototype }
  B := PBytes(AllocCell(SizeOf(TBytesCell) - 1 + Max(Cap, 1), ckBytes));
  B^.Len := Cap;
  FillChar(B^.Data[0], Max(Cap, 1), 0);
  PushRoot(MkPtr(B));
  Result := NewObject(RootShapeFor(RootAt(TempTop - 2)), 0, okArrayBuffer);
  Result^.Aux1 := RootAt(TempTop - 1);
  Result^.Aux2 := MkNumber(Len);
  Result^.OFlags := Flags;
  PopRoots(2);
end;

function BufferBytes(Cap: Int64): Int64;
begin
  if Cap < 1 then Cap := 1;
  Result := CellBytes(SizeOf(TBytesCell) - 1 + Cap) + ObjectCellBytes;
end;

function NewArrayBuffer(Len: Int64; Proto: TValue): PObj;
begin
  Result := NewBuffer(Len, Len, Proto, 0);
end;

function NewResizableBuffer(Len, MaxLen: Int64; Proto: TValue): PObj;
begin
  Result := NewBuffer(MaxLen, Len, Proto, bfResizable);
end;

{ ---------------- this engine's external buffers ---------------- }

type
  { an external buffer and its reference to the embedder's bytes, one entry so capacity and ownership move together }
  TExternalEntry = record
    Obj: PObj;
    Bytes: TBytes;
  end;

threadvar
  ExternalEntries: array of TExternalEntry;
  ExternalCount: Integer;

{ after a collection: the buffers that died drop their reference, the rest follow their objects }
procedure ExternalFinalizeHook;
var I, J: Integer; P: Pointer;
begin
  J := 0;
  for I := 0 to ExternalCount - 1 do
  begin
    P := ExternalEntries[I].Obj;
    if GCSurvives(P) then
    begin
      if J <> I then ExternalEntries[J].Bytes := ExternalEntries[I].Bytes;
      ExternalEntries[J].Obj := PObj(P);
      Inc(J);
    end;
  end;
  for I := J to ExternalCount - 1 do ExternalEntries[I].Bytes := nil;
  ExternalCount := J;
end;

function NewArrayBufferOverBytes(const Bytes: TBytes; Proto: TValue): PObj;
begin
  if Length(Bytes) = 0 then Exit(NewArrayBuffer(0, Proto));
  if Length(Bytes) > MAX_BUFFER_BYTES then Exit(nil);
  { room for the entry first: a refused allocation leaves nothing half registered }
  if ExternalCount = Length(ExternalEntries) then SetLength(ExternalEntries, ExternalCount * 2 + 16);
  PushRoot(Proto);
  Result := NewObject(RootShapeFor(RootAt(TempTop - 1)), 0, okArrayBuffer);
  PopRoots(1);
  Result^.Aux1 := VUndefined;
  Result^.Aux2 := MkNumber(Length(Bytes));
  Result^.OFlags := bfExternal;
  Result^.Native := @Bytes[0];
  ExternalEntries[ExternalCount].Obj := Result;
  ExternalEntries[ExternalCount].Bytes := Bytes;
  Inc(ExternalCount);
  AddGCFinalizeHook(@ExternalFinalizeHook);
end;

{ Buf's reference to its embedder's bytes is dropped (a detach) }
procedure ReleaseExternalBuffer(Buf: PObj);
var I: Integer;
begin
  for I := 0 to ExternalCount - 1 do
    if ExternalEntries[I].Obj = Buf then
    begin
      ExternalEntries[I] := ExternalEntries[ExternalCount - 1];
      ExternalEntries[ExternalCount - 1].Bytes := nil;
      Dec(ExternalCount);
      Exit;
    end;
end;

function ExternalBufferBytes(Buf: PObj): TBytes;
var I: Integer;
begin
  Result := nil;
  if (Buf^.OFlags and bfExternal) = 0 then Exit;
  for I := 0 to ExternalCount - 1 do
    if ExternalEntries[I].Obj = Buf then Exit(ExternalEntries[I].Bytes);
end;

procedure ExternalBuffersDone;
begin
  ExternalEntries := nil;
  ExternalCount := 0;
end;

{ a SharedArrayBuffer (bfShared, Goccia.Atomics) keeps its bytes in a Goccia.Shared block outside the heap }
function BufferData(Buf: PObj): PByte; inline;
begin
  if (Buf^.OFlags and bfShared) <> 0 then Exit(PSharedBlock(Buf^.Native)^.Data);
  if (Buf^.OFlags and bfExternal) <> 0 then Exit(PByte(Buf^.Native));
  Result := @PBytes(PtrOf(Buf^.Aux1))^.Data[0];
end;

function BufferLen(Buf: PObj): Int64; inline;
begin
  if (Buf^.OFlags and (bfShared or bfDetached)) = 0 then Exit(Trunc(NumOf(Buf^.Aux2)));
  if (Buf^.OFlags and bfShared) <> 0 then Exit(BlockLength(PSharedBlock(Buf^.Native)));
  Result := 0;
end;

function BufferMaxLen(Buf: PObj): Int64;
begin
  if (Buf^.OFlags and bfShared) <> 0 then
  begin
    if PSharedBlock(Buf^.Native)^.MaxByteLength < 0 then Exit(BlockLength(PSharedBlock(Buf^.Native)));
    Exit(PSharedBlock(Buf^.Native)^.MaxByteLength);
  end;
  if (Buf^.OFlags and bfDetached) <> 0 then Exit(0);
  if (Buf^.OFlags and bfResizable) <> 0 then Exit(PBytes(PtrOf(Buf^.Aux1))^.Len);
  Result := BufferLen(Buf);
end;

function BufferDetached(Buf: PObj): Boolean; inline;
begin
  Result := (Buf^.OFlags and bfDetached) <> 0;
end;

function ViewImmutable(V: PObj): Boolean; inline;
begin
  Result := IsObject(V^.Aux1) and ((ObjOf(V^.Aux1)^.OFlags and bfImmutable) <> 0);
end;

procedure DetachBuffer(Buf: PObj);
begin
  if (Buf^.OFlags and bfExternal) <> 0 then
  begin
    ReleaseExternalBuffer(Buf);
    Buf^.OFlags := Buf^.OFlags and not bfExternal;
    Buf^.Native := nil;
  end;
  Buf^.OFlags := Buf^.OFlags or bfDetached;
  Buf^.Aux1 := VUndefined;
  Buf^.Aux2 := MkInt(0);
end;

function TAKind(O: PObj): Integer; inline;
begin
  Result := O^.OFlags shr 4;
end;

function TAIsBig(O: PObj): Boolean; inline;
begin
  Result := (O^.OFlags shr 4) >= taBigInt64;
end;

function TALengthSlow(O: PObj): Integer;
var B: PObj; BL, Off, L: Int64; ES: Integer;
begin
  B := ObjOf(O^.Aux1);
  if BufferDetached(B) then Exit(0);
  BL := BufferLen(B);
  Off := O^.Pad;
  ES := TAElemSize[TAKind(O)];
  L := IntOf(O^.Aux2);
  if L < 0 then
  begin
    if Off > BL then Exit(0);
    Exit((BL - Off) div ES);
  end;
  if Off + L * ES > BL then Exit(0);
  Result := L;
end;

function TALength(O: PObj): Integer; inline;
begin
  if (ObjOf(O^.Aux1)^.OFlags and (bfShared or bfResizable or bfDetached)) = 0 then Exit(Int32(UInt32(O^.Aux2)));
  Result := TALengthSlow(O);
end;

function TAOutOfBounds(O: PObj): Boolean;
var B: PObj; BL, Off, L: Int64;
begin
  B := ObjOf(O^.Aux1);
  if BufferDetached(B) then Exit(True);
  BL := BufferLen(B);
  Off := O^.Pad;
  L := IntOf(O^.Aux2);
  if L < 0 then Exit(Off > BL);
  Result := Off + L * TAElemSize[TAKind(O)] > BL;
end;

function TAData(O: PObj): PByte; inline;
begin
  Result := BufferData(ObjOf(O^.Aux1)) + O^.Pad;
end;

{ ---- binary16 ---- }

function DoubleToHalf(D: Double): Word;
var Bits, M, Q, Rem, HalfW: QWord; Sign: Word; E, HE, Shift: Integer;
begin
  Bits := PQWord(@D)^;
  Sign := Word((Bits shr 48) and $8000);
  E := (Bits shr 52) and $7FF;
  M := Bits and $FFFFFFFFFFFFF;
  if E = $7FF then
  begin
    if M <> 0 then Exit($7E00);   { NaN }
    Exit(Sign or $7C00);
  end;
  if E = 0 then Exit(Sign);       { zero or a double subnormal: far below half's range }
  M := M or (QWord(1) shl 52);
  HE := E - 1023 + 15;
  if HE >= 31 then Exit(Sign or $7C00);
  if HE >= 1 then Shift := 42 else Shift := 42 + (1 - HE);
  if Shift >= 64 then Exit(Sign);
  Q := M shr Shift;
  Rem := M and ((QWord(1) shl Shift) - 1);
  HalfW := QWord(1) shl (Shift - 1);
  if (Rem > HalfW) or ((Rem = HalfW) and ((Q and 1) = 1)) then Inc(Q);
  if HE >= 1 then
  begin
    if Q = 2048 then begin Inc(HE); Q := 1024; end;
    if HE >= 31 then Exit(Sign or $7C00);
    Result := Sign or Word(HE shl 10) or Word(Q - 1024);
  end
  else Result := Sign or Word(Q);   { a subnormal; 1024 rounds up into the smallest normal }
end;

function HalfToDouble(H: Word): Double;
var E, M: Integer;
begin
  E := (H shr 10) and $1F;
  M := H and $3FF;
  if E = 0 then Result := M * 5.9604644775390625e-8   { 2^-24 }
  else if E = 31 then
  begin
    if M <> 0 then Result := NaN else Result := Infinity;
  end
  else Result := (1024 + M) * Power(2, E - 25);
  if (H and $8000) <> 0 then Result := -Result;
end;

{ ---- 64-bit BigInts ---- }

function BigFromUInt64Sign(Mag: QWord; Neg: Boolean): TValue;
var C: PBigCell; N: Integer;
begin
  if Mag = 0 then Exit(BigToValue(TBigInteger.Zero));
  if (Mag shr 32) <> 0 then N := 2 else N := 1;
  C := PBigCell(AllocCell(SizeOf(TBigCell) - SizeOf(Cardinal) + N * SizeOf(Cardinal), ckBigInt));
  C^.Count := N;
  C^.Negative := Ord(Neg);
  C^.Limbs[0] := Cardinal(Mag);
  if N = 2 then C^.Limbs[1] := Cardinal(Mag shr 32);
  Result := MkPtr(C);
end;

function BigFromInt64(I: Int64): TValue;
begin
  if I < 0 then Result := BigFromUInt64Sign(QWord(-(I + 1)) + 1, True)
  else Result := BigFromUInt64Sign(QWord(I), False);
end;

function BigFromUInt64(Q: QWord): TValue;
begin
  Result := BigFromUInt64Sign(Q, False);
end;

function BigToU64(V: TValue): QWord;
var C: PBigCell;
begin
  C := PBigCell(PtrOf(V));
  Result := 0;
  if C^.Count >= 1 then Result := C^.Limbs[0];
  if C^.Count >= 2 then Result := Result or (QWord(C^.Limbs[1]) shl 32);
  if C^.Negative <> 0 then Result := QWord(-Int64(Result));
end;

{ ---- elements ---- }

function TAGet(O: PObj; Idx: Integer): TValue; inline;
var P: PByte;
begin
  P := TAData(O);
  case TAKind(O) of
    taInt8: Result := MkInt(PShortInt(P)[Idx]);
    taUint8, taUint8C: Result := MkInt(P[Idx]);
    taInt16: Result := MkInt(PSmallInt(P)[Idx]);
    taUint16: Result := MkInt(PWord(P)[Idx]);
    taInt32: Result := MkInt(PLongInt(P)[Idx]);
    taUint32: Result := MkNumber(PLongWord(P)[Idx]);
    taFloat32: Result := MkNumber(PSingle(P)[Idx]);
    taFloat16: Result := MkNumber(HalfToDouble(PWord(P)[Idx]));
    taBigInt64: Result := BigFromInt64(PInt64(P)[Idx]);
    taBigUint64: Result := BigFromUInt64(PQWord(P)[Idx]);
  else Result := MkNumber(PDouble(P)[Idx]);
  end;
end;

function ToInt32Wrap(D: Double): Int32; inline;
begin
  if IsNaN(D) or IsInfinite(D) then Exit(0);
  if (D >= -2147483648.0) and (D <= 2147483647.0) then Exit(Trunc(D));
  Result := Int32(DoubleToUint32Mod(D));
end;

{ 7.1.12 ToUint8Clamp: round half to even }
function Uint8Clamp(D: Double): Byte; inline;
begin
  if IsNaN(D) or (D <= 0) then Exit(0);
  if D >= 255 then Exit(255);
  Result := Round(D);   { FPC's Round: half to even, as ToUint8Clamp }
end;

procedure TASet(O: PObj; Idx: Integer; D: Double); inline;
var P: PByte; I: Int32;
begin
  P := TAData(O);
  case TAKind(O) of
    taFloat32: PSingle(P)[Idx] := D;
    taFloat64: PDouble(P)[Idx] := D;
    taFloat16: PWord(P)[Idx] := DoubleToHalf(D);
    taUint8C: P[Idx] := Uint8Clamp(D);
    taBigInt64, taBigUint64: ;
  else
    begin
      I := ToInt32Wrap(D);
      case TAKind(O) of
        taInt8, taUint8: P[Idx] := Byte(I);
        taInt16, taUint16: PWord(P)[Idx] := Word(I);
      else PLongWord(P)[Idx] := LongWord(I);
      end;
    end;
  end;
end;

procedure TASetInt(O: PObj; Idx: Integer; I: Int32); inline;
var P: PByte;
begin
  P := TAData(O);
  case TAKind(O) of
    taInt8, taUint8: P[Idx] := Byte(I);
    taUint8C: if I < 0 then P[Idx] := 0 else if I > 255 then P[Idx] := 255 else P[Idx] := I;
    taInt16, taUint16: PWord(P)[Idx] := Word(I);
    taInt32, taUint32: PLongWord(P)[Idx] := LongWord(I);
    taFloat32: PSingle(P)[Idx] := I;
    taFloat16: PWord(P)[Idx] := DoubleToHalf(I);
    taBigInt64, taBigUint64: ;
  else PDouble(P)[Idx] := I;
  end;
end;

procedure TASetBig(O: PObj; Idx: Integer; Q: QWord);
begin
  if TAIsBig(O) then PQWord(TAData(O))[Idx] := Q;
end;

function NewTypedArray(Kind: Integer; Buf: TValue; ByteOffset, Len: Integer; Proto: TValue): PObj;
begin
  PushRoot(Buf);
  Result := NewObject(RootShapeFor(Proto), 0, okTypedArray);
  Result^.Aux1 := RootAt(TempTop - 1);
  PopRoots(1);
  Result^.Aux2 := MkInt(Len);
  Result^.Pad := ByteOffset;
  Result^.OFlags := Kind shl 4;
end;

function ReadBytesOf(V: TValue; out P: PByte; out Len: Int64): TBytesRead;
var O, B: PObj;
begin
  P := nil;
  Len := 0;
  Result := brNoBytes;
  if not IsObject(V) then Exit;
  O := ObjOf(V);
  case O^.OKind of
    okArrayBuffer:
      begin
        Len := BufferLen(O);
        if Len > 0 then P := BufferData(O);
      end;
    okTypedArray:
      begin
        if TAOutOfBounds(O) then Exit(brOutOfBounds);
        Len := Int64(TALength(O)) * TAElemSize[TAKind(O)];
        if Len > 0 then P := TAData(O);
      end;
    okDataView:
      begin
        B := ObjOf(O^.Aux1);
        if BufferDetached(B) then Exit(brOutOfBounds);
        if O^.Aux2 = MkInt(-1) then Len := BufferLen(B) - O^.Pad else Len := IntOf(O^.Aux2);
        if (Len < 0) or (O^.Pad + Len > BufferLen(B)) then
        begin
          Len := 0;
          Exit(brOutOfBounds);
        end;
        if Len > 0 then P := BufferData(B) + O^.Pad;
      end;
  else
    Exit;
  end;
  Result := brRead;
end;

function CopyBytesOf(V: TValue; out Bytes: TBytes): TBytesRead;
var P: PByte; Len: Int64;
begin
  Bytes := nil;
  Result := ReadBytesOf(V, P, Len);
  if Len = 0 then Exit;
  SetLength(Bytes, Len);
  Move(P^, Bytes[0], Len);
end;

initialization
  {$I Goccia.Typed.ThreadState.inc}

end.
