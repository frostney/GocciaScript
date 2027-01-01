unit Goccia.TypedArrays;
{ 25.1 ArrayBuffer, 23.2 TypedArray objects (the twelve constructors, %TypedArray% and its prototype) and 25.3
  DataView, following the spec's steps. Storage and the element conversions are Goccia.Typed's; [[Get]] / [[Set]] /
  [[HasProperty]] / [[Delete]] / [[DefineOwnProperty]] of typed arrays are in Goccia.VM and Goccia.ObjModel.

  Rooting. A native's Args live on the value stack: Args[0] holds the receiver and is read again after any call;
  new objects are temp roots at fixed offsets from Base. }
{$mode delphiunicode}{$H+}
{$I Goccia.Checks.inc}
{$MINFPCONSTPREC 64}
{$POINTERMATH ON}
{$Q-}{$R-}

interface

uses
  SysUtils, Goccia.Core;

procedure InitTypedArrays;
{ $262.detachArrayBuffer: False with a TypeError pending for a non-ArrayBuffer or a SharedArrayBuffer }
function DetachArrayBufferV(B: TValue): Boolean;

{ records the realm's typed array prototypes for Goccia.VM's length fast path (Goccia.Core's TAWatched); run once the
  realm's intrinsics are all made }
procedure RecordTypedArrayGuard;

{ the realm's own ArrayBuffer.prototype (the intrinsic, whatever the global ArrayBuffer is now): for a buffer native
  code makes for the running engine's script }
function RealmArrayBufferProto: TValue;

{ an ArrayBuffer of the running realm (its %ArrayBuffer.prototype%) over the embedder's Bytes, without a copy
  (Goccia.Typed NewArrayBufferOverBytes): an embedder's native object shares its bytes with a script through it.
  False with a RangeError pending past Goccia.Typed's MAX_BUFFER_BYTES, as an ordinary buffer's allocation is. }
function ExternalArrayBuffer(const Bytes: TBytes; out V: TValue): Boolean;
{ a new ArrayBuffer, or typed array of Kind (Goccia.Typed taUint8 and the others), of the running realm with a copy of
  the Len bytes at Bytes, which are the elements as the machine stores them. The prototype is the realm's own, whatever
  a script made of the global. The memory is reserved before it is made: False with a RangeError pending when it does
  not fit the memory limit, as `new ArrayBuffer(n)` and `new Uint8Array(n)` throw it. MAX_BUFFER_BYTES is no limit here,
  since a file a script reads can be larger. A typed array of 2 GiB or more, which its length cannot say, is refused, and
  so is a Len that is not a whole number of elements. They can collect: Bytes is memory outside the heap, never a
  pointer into another buffer (CopyBytesOf takes one's bytes out), and the caller's values are rooted }
function NewArrayBufferOf(Bytes: PByte; Len: Int64; out V: TValue): Boolean;
function NewTypedArrayOf(Kind: Integer; Bytes: PByte; Len: Int64; out V: TValue): Boolean;
{ NewTypedArrayOf for the Uint8Array of a host's bytes, which MAX_BUFFER_BYTES does limit }
function NewUint8Array(const Bytes: TBytes; out V: TValue): Boolean;

implementation

uses
  Math, Goccia.BigInteger, Goccia.NativeArguments, Goccia.VM, Goccia.BigIntV, Goccia.Typed, Goccia.ObjModel,
  Goccia.NumberBits, Goccia.ThreadState;

const
  MAX_SAFE = 9007199254740991.0;
  MAX_ALLOC = MAX_BUFFER_BYTES;   { larger buffers are a RangeError (Goccia.Typed) }
  MAX_VIEW_BYTES = High(Int32);   { a view keeps its offset and length in 32 bits }

type
  TArgs = PValue;

threadvar
  ArrayBufferCtor, ArrayBufferProtoV, TypedArrayCtorV, TypedArrayProtoV, DataViewProtoV: TValue;
  TACtors, TAProtosV: array[0..TAKindCount - 1] of TValue;
  TASortFn: TValue;

function ExternalArrayBuffer(const Bytes: TBytes; out V: TValue): Boolean;
var B: PObj;
begin
  V := VUndefined;
  B := NewArrayBufferOverBytes(Bytes, ArrayBufferProtoV);
  if B = nil then Exit(ThrowError('RangeError', 'Array buffer allocation failed'));
  V := MkPtr(B);
  Result := True;
end;

{ 7.1.22 ToIndex }
function ToIndex(V: TValue; var R: Int64): Boolean;
var D: Double;
begin
  if V = VUndefined then begin R := 0; Exit(True); end;
  if IsInt(V) and (IntOf(V) >= 0) then begin R := IntOf(V); Exit(True); end;
  if not ToNumberV(V, D) then Exit(False);
  if IsNaN(D) then D := 0 else D := WholePart(D);
  if (D < 0) or (D > MAX_SAFE) then Exit(ThrowError('RangeError', 'Invalid index'));
  R := Trunc(D);
  Result := True;
end;

{ 7.1.5 ToIntegerOrInfinity }
function ToIntInf(V: TValue; var D: Double): Boolean;
begin
  if IsInt(V) then begin D := IntOf(V); Exit(True); end;
  if not ToNumberV(V, D) then Exit(False);
  if IsNaN(D) then D := 0
  else if not IsInfinite(D) then D := WholePart(D);
  if D = 0 then D := 0;
  Result := True;
end;

function RelIdx(V: TValue; Len, Default: Int64; var R: Int64): Boolean;
var D: Double;
begin
  if V = VUndefined then begin R := Default; Exit(True); end;
  if not ToIntInf(V, D) then Exit(False);
  if D < 0 then
  begin
    D := Len + D;
    if D < 0 then D := 0;
  end
  else if D > Len then D := Len;
  R := Trunc(D);
  Result := True;
end;

function IdxVal(K: Int64): TValue; inline;
begin
  if K <= High(Int32) then Result := MkInt(K) else Result := MkNumber(K);
end;

function IsBuffer(V: TValue): Boolean; inline;
begin
  Result := IsObject(V) and (ObjOf(V)^.OKind = okArrayBuffer);
end;

function IsTA(V: TValue): Boolean; inline;
begin
  Result := IsObject(V) and (ObjOf(V)^.OKind = okTypedArray);
end;

{ 10.1.14 GetPrototypeFromConstructor }
function ProtoFromCtor(C, Default: TValue; var P: TValue): Boolean;
begin
  Result := GetPrototypeFromConstructor(C, Default, P);
end;

{ 7.3.22 SpeciesConstructor }
function SpeciesCtor(O, Default: TValue; var C: TValue): Boolean;
var S: TValue;
begin
  if not GetV(O, AtomConstructor, C) then Exit(False);
  if C = VUndefined then begin C := Default; Exit(True); end;
  if not IsObject(C) then Exit(ThrowTypeError('object.constructor is not an object'));
  if not GetElemV(C, SymSpecies, S) then Exit(False);
  if IsNullish(S) then begin C := Default; Exit(True); end;
  if IsConstructorV(S) then begin C := S; Exit(True); end;
  Result := ThrowTypeError('object.constructor[Symbol.species] is not a constructor');
end;

{ 23.2.4.4 ValidateTypedArray: the receiver's length; a TypeError for a non-typed-array or an out-of-bounds or
  detached one }
function ValidateTA(V: TValue; var Len: Int64): Boolean;
begin
  if not IsTA(V) then Exit(ThrowTypeError('this is not a typed array'));
  if TAOutOfBounds(ObjOf(V)) then Exit(ThrowTypeError('the typed array is detached or out of bounds'));
  Len := TALength(ObjOf(V));
  Result := True;
end;

{ 23.2.4.4 ValidateTypedArray(O, seq-cst, write): an immutable buffer's view takes no writes }
function ValidateTAWrite(V: TValue; var Len: Int64): Boolean;
begin
  if not IsTA(V) then Exit(ThrowTypeError('this is not a typed array'));
  if ViewImmutable(ObjOf(V)) then Exit(ThrowTypeError('the typed array''s buffer is immutable'));
  Result := ValidateTA(V, Len);
end;

function TAGetV(O: TValue; K: Int64): TValue; inline;
begin
  if (K >= 0) and (K < TALength(ObjOf(O))) then Result := TAGet(ObjOf(O), K) else Result := VUndefined;
end;

{ ---------------- ArrayBuffer ---------------- }

{ 25.1.3.1 AllocateArrayBuffer (MaxLen < 0: fixed length); more than Largest bytes are a RangeError }
function AllocBuffer(C: TValue; Len, MaxLen: Int64; var B: TValue; Largest: Int64 = MAX_ALLOC): Boolean;
var P: TValue;
begin
  if (MaxLen >= 0) and (Len > MaxLen) then Exit(ThrowError('RangeError', 'byteLength exceeds maxByteLength'));
  if not ProtoFromCtor(C, ArrayBufferProtoV, P) then Exit(False);
  if (Len > Largest) or (MaxLen > Largest) then Exit(ThrowError('RangeError', 'Array buffer allocation failed'));
  { the bytes count against Goccia.gc.maxBytes (a resizable buffer's up to its maximum, which it holds),
    including the TBytesCell header and ArrayBuffer object cell NewBuffer allocates }
  PushRoot(P);
  RootShapeFor(RootAt(TempTop - 1));
  if not HeapReserve(BufferBytes(Max(Len, MaxLen)), Max(Len, MaxLen)) then
  begin
    PopRoots(1);
    Exit(ThrowMemoryLimit('Array buffer allocation of ' + IntToStr(Max(Len, MaxLen)) +
      ' bytes exceeds the memory limit of ' + IntToStr(HeapCeiling) + ' bytes'));
  end;
  P := RootAt(TempTop - 1);
  PopRoots(1);
  if MaxLen >= 0 then B := MkPtr(NewResizableBuffer(Len, MaxLen, P))
  else B := MkPtr(NewArrayBuffer(Len, P));
  Result := True;
end;

{ 25.1.4.1 ArrayBuffer ( length [ , options ] ) }
function AB_Ctor(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var Len, MaxLen: Int64; NT, M: TValue;
begin
  NT := CurNewTarget;
  if NT = VUndefined then Exit(ThrowTypeError('Constructor ArrayBuffer requires ''new'''));
  PushRoot(NT);
  Result := False;
  MaxLen := -1;
  if ToIndex(Arg(Args, Argc, 1), Len) then
  begin
    { 25.1.3.7 GetArrayBufferMaxByteLengthOption }
    M := VUndefined;
    if IsObject(Arg(Args, Argc, 2)) and not GetV(Args[2], AtomOf('maxByteLength'), M) then begin PopRoots(1); Exit; end;
    if (M = VUndefined) or ToIndex(M, MaxLen) then
      Result := AllocBuffer(RootAt(TempTop - 1), Len, MaxLen, Res);
  end;
  PopRoots(1);
  ConstructProtoTaken := True;
end;

function ThisBuffer(Args: TArgs; const Name: UnicodeString; var B: PObj): Boolean;
begin
  if not IsBuffer(Args[0]) or ((ObjOf(Args[0])^.OFlags and bfShared) <> 0) then
    Exit(ThrowTypeError('ArrayBuffer.prototype.' + Name + ' called on an incompatible receiver'));
  B := ObjOf(Args[0]);
  Result := True;
end;

function AB_ByteLength(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var B: PObj;
begin
  if not ThisBuffer(Args, 'byteLength', B) then Exit(False);
  Res := MkNumber(BufferLen(B));
  Result := True;
end;

function AB_MaxByteLength(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var B: PObj;
begin
  if not ThisBuffer(Args, 'maxByteLength', B) then Exit(False);
  Res := MkNumber(BufferMaxLen(B));
  Result := True;
end;

function AB_Resizable(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var B: PObj;
begin
  if not ThisBuffer(Args, 'resizable', B) then Exit(False);
  Res := MkBool((B^.OFlags and bfResizable) <> 0);
  Result := True;
end;

function AB_Detached(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var B: PObj;
begin
  if not ThisBuffer(Args, 'detached', B) then Exit(False);
  Res := MkBool(BufferDetached(B));
  Result := True;
end;

{ 25.1.6.7 ArrayBuffer.prototype.slice }
function AB_Slice(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var B, NB: PObj; Len, First, Fin, NewLen, Cnt, CurLen: Int64; C, LV, N: TValue;
begin
  if not ThisBuffer(Args, 'slice', B) then Exit(False);
  if BufferDetached(B) then Exit(ThrowTypeError('ArrayBuffer.prototype.slice called on a detached buffer'));
  Len := BufferLen(B);
  if not RelIdx(Arg(Args, Argc, 1), Len, 0, First) then Exit(False);
  if not RelIdx(Arg(Args, Argc, 2), Len, Len, Fin) then Exit(False);
  NewLen := Max(Fin - First, 0);
  if not SpeciesCtor(Args[0], ArrayBufferCtor, C) then Exit(False);
  LV := IdxVal(NewLen);
  if not Construct(C, @LV, 1, C, N) then Exit(False);
  if not IsBuffer(N) or ((ObjOf(N)^.OFlags and bfShared) <> 0) then
    Exit(ThrowTypeError('ArrayBuffer species constructor did not return an ArrayBuffer'));
  NB := ObjOf(N);
  if BufferDetached(NB) then Exit(ThrowTypeError('ArrayBuffer species constructor returned a detached buffer'));
  if (NB^.OFlags and bfImmutable) <> 0 then Exit(ThrowTypeError('ArrayBuffer species constructor returned an immutable buffer'));
  if N = Args[0] then Exit(ThrowTypeError('ArrayBuffer species constructor returned the same buffer'));
  if BufferLen(NB) < NewLen then Exit(ThrowTypeError('ArrayBuffer species constructor returned a too small buffer'));
  B := ObjOf(Args[0]);
  if BufferDetached(B) then Exit(ThrowTypeError('the ArrayBuffer was detached'));
  CurLen := BufferLen(B);
  if First < CurLen then
  begin
    Cnt := Min(NewLen, CurLen - First);
    if Cnt > 0 then Move((BufferData(B) + First)^, BufferData(NB)^, Cnt);
  end;
  Res := N;
  Result := True;
end;

{ 25.1.6.6 ArrayBuffer.prototype.resize }
function AB_Resize(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var B: PObj; NewLen, Old: Int64;
begin
  if not ThisBuffer(Args, 'resize', B) or ((B^.OFlags and bfResizable) = 0) then
    Exit(ThrowTypeError('ArrayBuffer.prototype.resize called on a fixed-length buffer'));
  if not ToIndex(Arg(Args, Argc, 1), NewLen) then Exit(False);
  B := ObjOf(Args[0]);
  if BufferDetached(B) then Exit(ThrowTypeError('ArrayBuffer.prototype.resize called on a detached buffer'));
  if NewLen > BufferMaxLen(B) then Exit(ThrowError('RangeError', 'new length exceeds maxByteLength'));
  Old := BufferLen(B);
  { the bytes past the new length read as zero when the buffer grows again }
  if NewLen < Old then FillChar((BufferData(B) + NewLen)^, Old - NewLen, 0);
  B^.Aux2 := MkNumber(NewLen);
  Res := VUndefined;
  Result := True;
end;

{ 25.1.3.3 ArrayBufferCopyAndDetach: transfer / transferToFixedLength }
{ Immutable: transferToImmutable (the result is an immutable buffer) }
function CopyAndDetach(Args: TArgs; Argc: Integer; var Res: TValue; Preserve: Boolean; const Name: UnicodeString;
  Immutable: Boolean = False): Boolean;
var B: PObj; NewLen, MaxLen: Int64; N: TValue;
begin
  if not ThisBuffer(Args, Name, B) then Exit(False);
  if Arg(Args, Argc, 1) = VUndefined then NewLen := BufferLen(B)
  else if not ToIndex(Args[1], NewLen) then Exit(False);
  B := ObjOf(Args[0]);
  if BufferDetached(B) then Exit(ThrowTypeError('ArrayBuffer.prototype.' + Name + ' called on a detached buffer'));
  if (B^.OFlags and bfImmutable) <> 0 then
    Exit(ThrowTypeError('ArrayBuffer.prototype.' + Name + ' called on an immutable buffer'));
  if Preserve and ((B^.OFlags and bfResizable) <> 0) then MaxLen := BufferMaxLen(B) else MaxLen := -1;
  if not AllocBuffer(ArrayBufferCtor, NewLen, MaxLen, N) then Exit(False);
  B := ObjOf(Args[0]);
  if Min(NewLen, BufferLen(B)) > 0 then Move(BufferData(B)^, BufferData(ObjOf(N))^, Min(NewLen, BufferLen(B)));
  if Immutable then ObjOf(N)^.OFlags := ObjOf(N)^.OFlags or bfImmutable;
  DetachBuffer(B);
  Res := N;
  Result := True;
end;

function AB_Transfer(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
begin Result := CopyAndDetach(Args, Argc, Res, True, 'transfer'); end;
function AB_TransferToFixed(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
begin Result := CopyAndDetach(Args, Argc, Res, False, 'transferToFixedLength'); end;
{ 25.1.6.9 ArrayBuffer.prototype.transferToImmutable ( [ newLength ] ) }
function AB_TransferToImmutable(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
begin Result := CopyAndDetach(Args, Argc, Res, False, 'transferToImmutable', True); end;

{ 25.1.6.1 get ArrayBuffer.prototype.immutable }
function AB_Immutable(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var B: PObj;
begin
  if not ThisBuffer(Args, 'immutable', B) then Exit(False);
  Res := MkBool((B^.OFlags and bfImmutable) <> 0);
  Result := True;
end;

{ 25.1.6.8 ArrayBuffer.prototype.sliceToImmutable ( start , end ): AllocateImmutableArrayBuffer of the range }
function AB_SliceToImmutable(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var B: PObj; Len, First, Fin, NewLen: Int64; N: TValue;
begin
  if not ThisBuffer(Args, 'sliceToImmutable', B) then Exit(False);
  if BufferDetached(B) then Exit(ThrowTypeError('ArrayBuffer.prototype.sliceToImmutable called on a detached buffer'));
  Len := BufferLen(B);
  if not RelIdx(Arg(Args, Argc, 1), Len, 0, First) then Exit(False);
  if not RelIdx(Arg(Args, Argc, 2), Len, Len, Fin) then Exit(False);
  NewLen := Max(Fin - First, 0);
  B := ObjOf(Args[0]);
  if BufferDetached(B) then Exit(ThrowTypeError('the ArrayBuffer was detached'));
  if BufferLen(B) < Fin then Exit(ThrowError('RangeError', 'the ArrayBuffer was resized below the end of the slice'));
  if not AllocBuffer(ArrayBufferCtor, NewLen, -1, N) then Exit(False);
  B := ObjOf(Args[0]);
  if NewLen > 0 then Move((BufferData(B) + First)^, BufferData(ObjOf(N))^, NewLen);
  ObjOf(N)^.OFlags := ObjOf(N)^.OFlags or bfImmutable;
  Res := N;
  Result := True;
end;

{ 25.1.5.1 ArrayBuffer.isView }
function AB_IsView(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
begin
  Res := MkBool(IsObject(Arg(Args, Argc, 1)) and (ObjOf(Args[1])^.OKind in [okTypedArray, okDataView]));
  Result := True;
end;

function Species_Getter(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
begin
  Res := Args[0];
  Result := True;
end;

function DetachArrayBufferV(B: TValue): Boolean;
begin
  if not IsBuffer(B) or ((ObjOf(B)^.OFlags and bfShared) <> 0) then
    Exit(ThrowTypeError('detachArrayBuffer: not an ArrayBuffer'));
  if (ObjOf(B)^.OFlags and bfImmutable) <> 0 then Exit(ThrowTypeError('an immutable ArrayBuffer cannot be detached'));
  DetachBuffer(ObjOf(B));
  Result := True;
end;

{ ---------------- typed array creation ---------------- }

function NewTAOf(Kind: Integer; Len: Int64; Proto: TValue; var T: TValue; Largest: Int64 = MAX_ALLOC): Boolean;
var B: TValue;
begin
  if Len * TAElemSize[Kind] > Largest then Exit(ThrowError('RangeError', 'Invalid typed array length: ' + IntToStr(Len)));
  PushRoot(Proto);
  RootShapeFor(ArrayBufferProtoV);
  RootShapeFor(RootAt(TempTop - 1));
  { AllocateTypedArrayBuffer's AllocateArrayBuffer: the bytes count against the memory limit as AllocBuffer's do,
    including the backing TBytesCell and both wrapper objects }
  if not HeapReserve(BufferBytes(Len * TAElemSize[Kind]) + ObjectCellBytes, Len * TAElemSize[Kind]) then
  begin
    PopRoots(1);
    Exit(ThrowMemoryLimit('Array buffer allocation of ' + IntToStr(Len * TAElemSize[Kind]) +
      ' bytes exceeds the memory limit of ' + IntToStr(HeapCeiling) + ' bytes'));
  end;
  B := MkPtr(NewArrayBuffer(Len * TAElemSize[Kind], ArrayBufferProtoV));
  T := MkPtr(NewTypedArray(Kind, B, 0, Len, RootAt(TempTop - 1)));
  PopRoots(1);
  Result := True;
end;

{ 23.2.5.1.2 InitializeTypedArrayFromTypedArray }
function FromTypedArray(Kind: Integer; Proto, Src: TValue; var T: TValue): Boolean;
var S: PObj; Len: Int64; I: SizeInt; SK: Integer;
begin
  S := ObjOf(Src);
  if TAOutOfBounds(S) then Exit(ThrowTypeError('the source typed array is detached or out of bounds'));
  if TAIsBig(S) <> (Kind >= taBigInt64) then Exit(ThrowTypeError('Content type mismatch: BigInt and Number typed arrays'));
  Len := TALength(S);
  PushRoot(Src);
  if not NewTAOf(Kind, Len, Proto, T) then begin PopRoots(1); Exit(False); end;
  S := ObjOf(RootAt(TempTop - 1));
  PopRoots(1);
  SK := TAKind(S);
  if SK = Kind then
  begin
    if Len > 0 then Move(TAData(S)^, TAData(ObjOf(T))^, Len * TAElemSize[Kind]);
  end
  else if Kind >= taBigInt64 then
    for I := 0 to Len - 1 do
    begin
      if not PollInterrupt then Exit(False);
      PQWord(TAData(ObjOf(T)))[I] := PQWord(TAData(S))[I];
    end
  else
    for I := 0 to Len - 1 do
    begin
      if not PollInterrupt then Exit(False);
      TASet(ObjOf(T), I, NumOf(TAGet(S, I)));
    end;
  Result := True;
end;

{ 23.2.5.1.3 InitializeTypedArrayFromArrayBuffer }
function FromBuffer(Kind: Integer; Proto, Buf, OffV, LenV: TValue; var T: TValue): Boolean;
var Off, NewLen, BL, NewBL: Int64; ES: Integer; B: PObj; Fixed: Boolean;
begin
  ES := TAElemSize[Kind];
  PushRoot(Proto); PushRoot(Buf); PushRoot(LenV);
  Result := False;
  try
    if not ToIndex(OffV, Off) then Exit;
    if Off mod ES <> 0 then Exit(ThrowError('RangeError', 'start offset of ' + TANames[Kind] + ' should be a multiple of ' + IntToStr(ES)));
    NewLen := 0;
    if (RootAt(TempTop - 1) <> VUndefined) and not ToIndex(RootAt(TempTop - 1), NewLen) then Exit;
    B := ObjOf(RootAt(TempTop - 2));
    if BufferDetached(B) then Exit(ThrowTypeError('the ArrayBuffer is detached'));
    BL := BufferLen(B);
    Fixed := (B^.OFlags and bfResizable) = 0;
    if (RootAt(TempTop - 1) = VUndefined) and not Fixed then
    begin
      if Off > BL then Exit(ThrowError('RangeError', 'start offset ' + IntToStr(Off) + ' is outside the bounds of the buffer'));
      T := MkPtr(NewTypedArray(Kind, RootAt(TempTop - 2), Off, -1, RootAt(TempTop - 3)));
      Exit(True);
    end;
    if RootAt(TempTop - 1) = VUndefined then
    begin
      if BL mod ES <> 0 then Exit(ThrowError('RangeError', 'byte length of ' + TANames[Kind] + ' should be a multiple of ' + IntToStr(ES)));
      NewBL := BL - Off;
      if NewBL < 0 then Exit(ThrowError('RangeError', 'start offset ' + IntToStr(Off) + ' is outside the bounds of the buffer'));
    end
    else
    begin
      NewBL := NewLen * ES;
      if Off + NewBL > BL then Exit(ThrowError('RangeError', 'Invalid typed array length: ' + IntToStr(NewLen)));
    end;
    if NewBL div ES > High(Int32) then Exit(ThrowError('RangeError', 'Invalid typed array length'));
    T := MkPtr(NewTypedArray(Kind, RootAt(TempTop - 2), Off, NewBL div ES, RootAt(TempTop - 3)));
    Result := True;
  finally
    PopRoots(3);
  end;
end;

{ 23.2.5.1.4 / .5: from a list (a rooted array of the iterated values) or an array-like; Set(O, k, v, true) each }
function FromValues(Kind: Integer; Proto, Src: TValue; FromList: Boolean; var T: TValue): Boolean;
var Len: Int64; K: SizeInt; V: TValue; Base: Integer;
begin
  Base := TempTop;
  PushRoot(Src); PushRoot(Proto);
  Result := False;
  if FromList then Len := ObjOf(Src)^.Elements^.Len
  else if not LengthOfArrayLike(Src, Len) then begin PopRoots(2); Exit; end;
  if not NewTAOf(Kind, Len, RootAt(Base + 1), T) then begin PopRoots(2); Exit; end;
  PushRoot(T);
  for K := 0 to Len - 1 do
  begin
    if not PollInterrupt then begin PopRoots(3); Exit; end;
    if FromList then
    begin
      V := ObjOf(RootAt(Base))^.Elements^.Data[K];
      if V = VHole then V := VUndefined;
    end
    else if not GetElemV(RootAt(Base), IdxVal(K), V) then begin PopRoots(3); Exit; end;
    if not TAStoreValue(RootAt(Base + 2), K, V) then begin PopRoots(3); Exit; end;
  end;
  T := RootAt(Base + 2);
  PopRoots(3);
  Result := True;
end;

{ 7.4.x IteratorToList(GetIteratorFromMethod(obj, method)) into a new array }
function IterToList(Obj, Method: TValue; var L: TValue): Boolean;
var It, NextM, V: TValue; Done: Boolean; Base: Integer;
begin
  { the list's allocation can move a young Obj or Method }
  PushRoot(Obj); PushRoot(Method);
  L := MkPtr(NewArray(0, 8));
  Method := RootAt(TempTop - 1); Obj := RootAt(TempTop - 2);
  PopRoots(2);
  Base := TempTop;
  PushRoot(L);
  if not CallValue(Method, Obj, nil, 0, It) then begin PopRoots(1); Exit(False); end;
  if not IsObject(It) then begin PopRoots(1); Exit(ThrowTypeError('iterator is not an object')); end;
  PushRoot(It);
  if not GetV(It, AtomNext, NextM) then begin PopRoots(2); Exit(False); end;
  PushRoot(NextM);
  while True do
  begin
    if not PollInterrupt or not IteratorStepRec(RootAt(Base + 1), RootAt(Base + 2), V, Done) then
    begin
      PopRoots(3);
      Exit(False);
    end;
    if Done then Break;
    if not ArrayPushChecked(ObjOf(RootAt(Base)), V) then begin PopRoots(3); Exit(False); end;
  end;
  L := RootAt(Base);
  PopRoots(3);
  Result := True;
end;

{ 23.2.5.1 TypedArray ( ...args ) }
function TACtor(Kind: Integer; Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var NT, Proto, A0, M, L: TValue; N: Int64;
begin
  NT := CurNewTarget;
  if NT = VUndefined then Exit(ThrowTypeError('Constructor ' + TANames[Kind] + ' requires ''new'''));
  ConstructProtoTaken := True;
  A0 := Arg(Args, Argc, 1);
  if not IsObject(A0) then
  begin
    if Argc = 0 then N := 0
    else
    begin
      PushRoot(NT);
      if not ToIndex(A0, N) then begin PopRoots(1); Exit(False); end;
      NT := RootAt(TempTop - 1);
      PopRoots(1);
    end;
    if not ProtoFromCtor(NT, TAProtosV[Kind], Proto) then Exit(False);
    Exit(NewTAOf(Kind, N, Proto, Res));
  end;
  { AllocateTypedArray first reads the prototype from new.target }
  if not ProtoFromCtor(NT, TAProtosV[Kind], Proto) then Exit(False);
  PushRoot(Proto);
  Result := False;
  A0 := Args[1];
  if ObjOf(A0)^.OKind = okTypedArray then Result := FromTypedArray(Kind, RootAt(TempTop - 1), A0, Res)
  else if ObjOf(A0)^.OKind = okArrayBuffer then
    Result := FromBuffer(Kind, RootAt(TempTop - 1), A0, Arg(Args, Argc, 2), Arg(Args, Argc, 3), Res)
  else
  begin
    if not GetElemV(A0, SymIterator, M) then begin PopRoots(1); Exit; end;
    if ((M = VUndefined) or (M = VNull)) then Result := FromValues(Kind, RootAt(TempTop - 1), Args[1], False, Res)
    else if not IsCallable(M) then Result := ThrowNotIterable(Args[1], '')
    else if IterToList(Args[1], M, L) then Result := FromValues(Kind, RootAt(TempTop - 1), L, True, Res);
  end;
  PopRoots(1);
end;

function TA_C0(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := TACtor(0, Args, Argc, Res); end;
function TA_C1(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := TACtor(1, Args, Argc, Res); end;
function TA_C2(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := TACtor(2, Args, Argc, Res); end;
function TA_C3(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := TACtor(3, Args, Argc, Res); end;
function TA_C4(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := TACtor(4, Args, Argc, Res); end;
function TA_C5(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := TACtor(5, Args, Argc, Res); end;
function TA_C6(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := TACtor(6, Args, Argc, Res); end;
function TA_C7(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := TACtor(7, Args, Argc, Res); end;
function TA_C8(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := TACtor(8, Args, Argc, Res); end;
function TA_C9(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := TACtor(9, Args, Argc, Res); end;
function TA_C10(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := TACtor(10, Args, Argc, Res); end;
function TA_C11(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := TACtor(11, Args, Argc, Res); end;

{ 23.2.1.1 %TypedArray% }
function TA_Abstract(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
begin
  Result := ThrowTypeError('Abstract class TypedArray not directly constructable');
end;

{ 23.2.4.2 TypedArrayCreateFromConstructor (ArgLen >= 0: the argument list is that single number) }
function TACreateFromCtor(C: TValue; ArgsP: PValue; NArgs: Integer; ArgLen: Int64; var T: TValue;
  Write: Boolean = True): Boolean;
var Len: Int64;
begin
  if not Construct(C, ArgsP, NArgs, C, T) then Exit(False);
  { the immutable ArrayBuffer proposal: a result that is written must not view an immutable buffer }
  if Write then
  begin
    if not ValidateTAWrite(T, Len) then Exit(False);
  end
  else if not ValidateTA(T, Len) then Exit(False);
  if (ArgLen >= 0) and (Len < ArgLen) then Exit(ThrowTypeError('the species constructor returned a too short typed array'));
  Result := True;
end;

{ 23.2.4.1 TypedArraySpeciesCreate }
function TASpeciesCreate(Exemplar: TValue; ArgsP: PValue; NArgs: Integer; ArgLen: Int64; var T: TValue;
  Write: Boolean = True): Boolean;
var C: TValue; Big: Boolean; Base, I: Integer; P: PValue;
begin
  Big := TAIsBig(ObjOf(Exemplar));
  { SpeciesCtor runs the constructor and @@species lookups, which can collect and move young values in ArgsP
    (subarray passes the viewed buffer): root the argument list across the lookup, and take the pointer to the
    rooted copies only after it, because TempRoots can grow and move on WebAssembly }
  Base := TempTop;
  for I := 0 to NArgs - 1 do PushRoot(ArgsP[I]);
  if not SpeciesCtor(Exemplar, TACtors[TAKind(ObjOf(Exemplar))], C) then
  begin
    PopRoots(NArgs);
    Exit(False);
  end;
  if NArgs > 0 then P := @TempRoots[Base] else P := nil;
  Result := TACreateFromCtor(C, P, NArgs, ArgLen, T, Write);
  PopRoots(NArgs);
  if not Result then Exit(False);
  if TAIsBig(ObjOf(T)) <> Big then Exit(ThrowTypeError('Content type mismatch: BigInt and Number typed arrays'));
  Result := True;
end;

{ 23.2.4.3 TypedArrayCreateSameType }
function TACreateSameType(Exemplar: TValue; Len: Int64; var T: TValue): Boolean;
begin
  Result := NewTAOf(TAKind(ObjOf(Exemplar)), Len, TAProtosV[TAKind(ObjOf(Exemplar))], T);
end;

{$I Goccia.TypedArrays2.inc}

function RealmArrayBufferProto: TValue;
begin
  Result := ArrayBufferProtoV;
end;

procedure RecordTypedArrayGuard;
begin
  RecordTypedArrayIntrinsics(TypedArrayProtoV, TAProtosV);
end;

initialization
  {$I Goccia.TypedArrays.ThreadState.inc}

end.
