unit Goccia.Atomics;
{ SharedArrayBuffer (ES2026 25.2) and Atomics (25.4) on Goccia.Shared's blocks.

  A SharedArrayBuffer is an okArrayBuffer object with OFlags bit ofShared and its TSharedBlock in Native;
  BufferData and BufferLen (Goccia.Typed) read through it, so typed arrays and DataViews over one need nothing
  else. A block reaches another engine through Goccia.Agent, which wraps it in a new object there.

  Every Atomics operation also takes a BigInt64Array or BigUint64Array, with BigInt values; wait and notify take an
  Int32Array or a BigInt64Array. }
{$mode delphiunicode}{$H+}
{$I Goccia.Checks.inc}
{$MINFPCONSTPREC 64}
{$POINTERMATH ON}

interface

uses
  SysUtils, Math, Goccia.Core, Goccia.VM, Goccia.Typed, Goccia.Shared;

const
  ofShared = $20;

procedure InitAtomics;
{ the host's event loop for Atomics.waitAsync: after a script and its jobs, resolves this engine's
  async waits as other threads notify them or their timeouts pass, running the jobs that follow, until none
  is pending. AwaitsNotify: another thread may notify them (test262's agents); without it, the waits that have no
  timeout and were not notified do not hold the run (ADR 0142). False if a job threw. }
type
  THostLoopYield = function: Boolean;
function RunHostLoop(AwaitsNotify: Boolean; ShouldYield: THostLoopYield = nil): Boolean;
var
  { the microtask checkpoint after each turn of RunHostLoop: RunMicrotasks, or the host's own, which also runs the
    tasks the checkpoint queues for the global object's promise rejection events (Goccia.HostAPI Checkpoint,
    ADR 0282); set once, before any engine thread starts }
  HostCheckpoint: function: Boolean = nil;
{ one turn of that loop without blocking (a host timer tick): settles the async waits other threads notified
  and those whose timeouts passed; their reactions run as jobs }
procedure PumpAsyncWaits;
{ whether an async wait is pending, and the tick the earliest of their timeouts falls due (High(QWord): none) }
function AsyncWaitsPending: Boolean;
function NextAsyncDeadline: QWord;
{ whether PumpAsyncWaits would settle one now; Due is NextAsyncDeadline }
function AsyncWaitsReady(out Due: QWord): Boolean;
{ unregisters the aborted run's waits and drops their promises }
procedure DiscardAsyncWaits;
{ a SharedArrayBuffer object of this engine for B; takes a reference to B }
function WrapSharedBlock(B: PSharedBlock): TValue;
function IsSharedBuffer(V: TValue): Boolean;
function SharedBlockOf(V: TValue): PSharedBlock;

threadvar
  { False in an agent that may not block (25.4.3.14 AgentCanSuspend); the main agent and the engine's agents can }
  AgentCannotSuspend: Boolean;

implementation

uses
  Goccia.Builtins2, Goccia.Promise, Goccia.ThreadCleanupRegistry,
  Goccia.NumberBits, Goccia.ThreadState, Goccia.TimingUtils;

threadvar
  SharedBufferProto: TValue;
  SABCtor: TValue;   { %SharedArrayBuffer% }
  AtomicsObj: TValue;
  Scratch: TValue;
  { pending waitAsync promises: AsyncPromises (a rooted array) holds the promise of token T at index T }
  AsyncPromises: TValue;
  AsyncDeadlines: array of QWord;   { High(QWord): no timeout }
  AsyncLive: array of Boolean;
  AsyncCount, AsyncPending: Integer;

type
  TArgs = PValue;

function Arg(Args: TArgs; Argc, I: Integer): TValue; inline;
begin
  if I <= Argc then Result := Args[I] else Result := VUndefined;
end;

function IsSharedBuffer(V: TValue): Boolean;
begin
  Result := IsObject(V) and (ObjOf(V)^.OKind = okArrayBuffer) and ((ObjOf(V)^.OFlags and ofShared) <> 0);
end;

function SharedBlockOf(V: TValue): PSharedBlock;
begin
  Result := PSharedBlock(ObjOf(V)^.Native);
end;

function WrapSharedBlock(B: PSharedBlock): TValue;
var O: PObj;
begin
  { asks for all its memory before the object holds the block: refused it, the block loses no reference }
  ReserveSharedBuffer;
  O := NewObject(RootShapeFor(SharedBufferProto), 0, okArrayBuffer);
  RetainBlock(B);
  O^.OFlags := O^.OFlags or ofShared;
  { a growable one is not fixed length: typed arrays and DataViews over it track its length (bfResizable) }
  if B^.MaxByteLength >= 0 then O^.OFlags := O^.OFlags or bfResizable;
  O^.Native := B;
  O^.Aux1 := VUndefined;
  O^.Aux2 := MkInt(0);
  RegisterSharedBuffer(O, B);
  Result := MkPtr(O);
end;

{ 7.1.22 ToIndex }
function ToIndexV(V: TValue; var R: Int64): Boolean;
var D: Double;
begin
  if V = VUndefined then begin R := 0; Exit(True); end;
  if not ToNumberV(V, D) then Exit(False);
  if IsNaN(D) then D := 0 else D := WholePart(D);
  if (D < 0) or (D > 9007199254740991.0) then Exit(ThrowError('RangeError', 'Invalid index'));
  R := Trunc(D);
  Result := True;
end;

{ 7.1.5 ToIntegerOrInfinity, as a Double }
function ToIntegerOrInf(V: TValue; var D: Double): Boolean;
begin
  if not ToNumberV(V, D) then Exit(False);
  if IsNaN(D) then D := 0 else if not IsInfinite(D) then D := WholePart(D);
  if D = 0 then D := 0;   { -0 -> +0 }
  Result := True;
end;

{ ---------------- SharedArrayBuffer ---------------- }

function SAB_Ctor(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var Len, MaxLen: Int64; Opts, M, P: TValue; B: PSharedBlock;
begin
  if CurNewTarget = VUndefined then Exit(ThrowTypeError('Constructor SharedArrayBuffer requires ''new'''));
  if not ToIndexV(Arg(Args, Argc, 1), Len) then Exit(False);
  MaxLen := -1;
  Opts := Arg(Args, Argc, 2);
  if IsObject(Opts) then
  begin
    if not GetV(Opts, AtomOf('maxByteLength'), M) then Exit(False);
    if M <> VUndefined then
    begin
      if not ToIndexV(M, MaxLen) then Exit(False);
      if Len > MaxLen then Exit(ThrowError('RangeError', 'byteLength exceeds maxByteLength'));
    end;
  end;
  { 25.2.2.1 AllocateSharedArrayBuffer: OrdinaryCreateFromConstructor (new.target's prototype) before
    CreateSharedByteDataBlock }
  if not ProtoFromNewTarget(SharedBufferProto, P) then Exit(False);
  PushRoot(P);
  RootShapeFor(SharedBufferProto);
  RootShapeFor(RootAt(TempTop - 1));
  { the block counts against Goccia.gc.maxBytes, as an ArrayBuffer's bytes do }
  if MaxLen >= 0 then M := MkNumber(MaxLen) else M := MkNumber(Len);
  if not HeapReserve(Trunc(NumOf(M)) + 1 + ObjectCellBytes, Trunc(NumOf(M))) then
  begin
    PopRoots(1);
    Exit(ThrowMemoryLimit('SharedArrayBuffer allocation of ' + IntToStr(Trunc(NumOf(M))) +
      ' bytes exceeds the memory limit of ' + IntToStr(HeapCeiling) + ' bytes'));
  end;
  B := NewSharedBlock(Len, MaxLen);
  if B = nil then begin PopRoots(1); Exit(ThrowError('RangeError', 'Array buffer allocation failed')); end;
  try
    Res := WrapSharedBlock(B);
  finally
    ReleaseBlock(B);   { the object holds the reference }
  end;
  PushRoot(Res);
  if ObjOf(RootAt(TempTop - 1))^.Shape^.Proto <> RootAt(TempTop - 2) then
    SetProto(ObjOf(RootAt(TempTop - 1)), RootAt(TempTop - 2));
  Res := RootAt(TempTop - 1);
  PopRoots(2);
  Result := True;
end;

function ThisShared(Args: TArgs; const Name: UnicodeString; var B: PSharedBlock): Boolean;
begin
  if not IsSharedBuffer(Args[0]) then Exit(ThrowTypeError('SharedArrayBuffer.prototype.' + Name + ' requires a SharedArrayBuffer'));
  B := SharedBlockOf(Args[0]);
  Result := True;
end;

function SAB_ByteLength(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var B: PSharedBlock;
begin
  if not ThisShared(Args, 'byteLength', B) then Exit(False);
  Res := MkNumber(BlockLength(B));
  Result := True;
end;

function SAB_Growable(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var B: PSharedBlock;
begin
  if not ThisShared(Args, 'growable', B) then Exit(False);
  if B^.MaxByteLength >= 0 then Res := VTrue else Res := VFalse;
  Result := True;
end;

function SAB_MaxByteLength(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var B: PSharedBlock;
begin
  if not ThisShared(Args, 'maxByteLength', B) then Exit(False);
  if B^.MaxByteLength >= 0 then Res := MkNumber(B^.MaxByteLength) else Res := MkNumber(BlockLength(B));
  Result := True;
end;

{ 25.2.5.3 SharedArrayBuffer.prototype.grow }
function SAB_Grow(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var B: PSharedBlock; N: Int64;
begin
  if not ThisShared(Args, 'grow', B) then Exit(False);
  if B^.MaxByteLength < 0 then Exit(ThrowTypeError('SharedArrayBuffer is not growable'));
  if not ToIndexV(Arg(Args, Argc, 1), N) then Exit(False);
  if N > B^.MaxByteLength then Exit(ThrowError('RangeError', 'Invalid length for grow'));
  if not GrowBlock(B, N) then Exit(ThrowError('RangeError', 'SharedArrayBuffer cannot shrink'));
  Res := VUndefined;
  Result := True;
end;

{ 25.2.5.7 SharedArrayBuffer.prototype.slice (without species: the result is a plain SharedArrayBuffer) }
{ 25.2.5.6 SharedArrayBuffer.prototype.slice ( start, end ): a buffer from SpeciesConstructor(O,
  %SharedArrayBuffer%), checked, then filled }
function SAB_Slice(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var B, NB: PSharedBlock; Len, S, E, NewLen: Int64; D: Double; C, Sp, LV, N: TValue;
begin
  if not ThisShared(Args, 'slice', B) then Exit(False);
  Len := BlockLength(B);
  if not ToIntegerOrInf(Arg(Args, Argc, 1), D) then Exit(False);
  if D < 0 then S := Trunc(Max(Len + D, 0.0)) else S := Trunc(Min(D, Double(Len)));
  if Arg(Args, Argc, 2) = VUndefined then E := Len
  else
  begin
    if not ToIntegerOrInf(Args[2], D) then Exit(False);
    if D < 0 then E := Trunc(Max(Len + D, 0.0)) else E := Trunc(Min(D, Double(Len)));
  end;
  NewLen := Max(E - S, 0);
  { 7.3.22 SpeciesConstructor }
  if not GetV(Args[0], AtomConstructor, C) then Exit(False);
  if C = VUndefined then C := SABCtor
  else
  begin
    if not IsObject(C) then Exit(ThrowTypeError('object.constructor is not an object'));
    if not GetElemV(C, SymSpecies, Sp) then Exit(False);
    if IsNullish(Sp) then C := SABCtor
    else if IsConstructorV(Sp) then C := Sp
    else Exit(ThrowTypeError('object.constructor[Symbol.species] is not a constructor'));
  end;
  LV := MkNumber(NewLen);
  if not Construct(C, @LV, 1, C, N) then Exit(False);
  if not IsSharedBuffer(N) then Exit(ThrowTypeError('SharedArrayBuffer species constructor did not return a SharedArrayBuffer'));
  NB := SharedBlockOf(N);
  B := SharedBlockOf(Args[0]);
  if NB = B then Exit(ThrowTypeError('SharedArrayBuffer species constructor returned the same buffer'));
  if BlockLength(NB) < NewLen then Exit(ThrowTypeError('SharedArrayBuffer species constructor returned a too small buffer'));
  if NewLen > 0 then Move((B^.Data + S)^, NB^.Data^, NewLen);
  Res := N;
  Result := True;
end;

{ ---------------- Atomics ---------------- }

{ 25.4.3.1 ValidateIntegerTypedArray: an attached, in-bounds integer typed array; Waitable: Int32Array or
  BigInt64Array }
{ Write: the operation stores (ValidateTypedArray's write access: an immutable buffer is a TypeError) }
function ValidateIntTA(V: TValue; Waitable: Boolean; var O: PObj; Write: Boolean = False): Boolean;
begin
  if not IsObject(V) or (ObjOf(V)^.OKind <> okTypedArray) then Exit(ThrowTypeError('Atomics operation on a non-TypedArray'));
  O := ObjOf(V);
  if Write and ViewImmutable(O) then Exit(ThrowTypeError('Atomics operation on a TypedArray with an immutable buffer'));
  if TAOutOfBounds(O) then Exit(ThrowTypeError('Atomics operation on a detached or out-of-bounds TypedArray'));
  if Waitable then
  begin
    if not (TAKind(O) in [taInt32, taBigInt64]) then Exit(ThrowTypeError('Atomics.wait and notify require an Int32Array or a BigInt64Array'));
  end
  else if not (TAKind(O) in [taInt8, taUint8, taInt16, taUint16, taInt32, taUint32, taBigInt64, taBigUint64]) then
    Exit(ThrowTypeError('Atomics operations require an integer TypedArray'));
  Result := True;
end;

{ 25.4.3.2 ValidateAtomicAccess: the element's byte index in the buffer; O is var so the caller gets the pointer
  reloaded after ToIndexV (which may run script code and collect). It returns no address: a caller computes the
  element's address after its last conversion }
function ValidateAccess(var O: PObj; Idx: TValue; var ByteIdx: Int64): Boolean;
var I, Len: Int64;
begin
  { 25.4.3.2 ValidateAtomicAccess: the length is the record's, taken before ToIndex (which may resize or detach) }
  Len := TALength(O);
  PushRoot(MkPtr(O));
  if not ToIndexV(Idx, I) then begin PopRoots(1); Exit(False); end;
  O := ObjOf(RootAt(TempTop - 1));
  PopRoots(1);
  if I >= Len then Exit(ThrowError('RangeError', 'Atomics access index out of range'));
  ByteIdx := Int64(O^.Pad) + I * TAElemSize[TAKind(O)];
  Result := True;
end;

{ 25.4.3.4 RevalidateAtomicAccess: after the value's conversion, which may have detached or shrunk the buffer }
function Revalidate(O: PObj; ByteIdx: Int64): Boolean;
begin
  if TAOutOfBounds(O) then Exit(ThrowTypeError('Atomics operation on a detached or out-of-bounds TypedArray'));
  if ByteIdx - O^.Pad >= TALength(O) * TAElemSize[TAKind(O)] then
    Exit(ThrowError('RangeError', 'Atomics access index out of range'));
  Result := True;
end;

function Bits32(D: Double): QWord; forward;

{ the operand of an operation on O: ToBigInt for a BigInt array (its two's complement bits), else
  ToIntegerOrInfinity; V the converted value (what store returns) }
function OperandBits(O: PObj; X: TValue; var Bits: QWord; var V: TValue): Boolean;
var D: Double;
begin
  if TAKind(O) in [taBigInt64, taBigUint64] then
  begin
    if not ToBigIntV(X, V) then Exit(False);
    Bits := BigToU64(V);
    Exit(True);
  end;
  if not ToIntegerOrInf(X, D) then Exit(False);
  if D = 0 then D := 0;   { -0 stores and returns +0 }
  Bits := Bits32(D);
  V := MkNumber(D);
  Result := True;
end;

{ the element's bits for D (an integer or an infinity), modulo 2^32: NumericToRawBytes through ToInt8..ToUint32 }
function Bits32(D: Double): QWord;
begin
  Result := DoubleToUint32Mod(D);
end;

{ RawBytesToNumeric }
function FromBits(Kind: Integer; B: QWord): TValue;
begin
  case Kind of
    taBigInt64: Result := BigFromInt64(Int64(B));
    taBigUint64: Result := BigFromUInt64(B);
    taInt8: Result := MkInt(ShortInt(Byte(B)));
    taUint8: Result := MkInt(Byte(B));
    taInt16: Result := MkInt(SmallInt(Word(B)));
    taUint16: Result := MkInt(Word(B));
    taInt32: Result := MkInt(LongInt(Cardinal(B)));
  else Result := MkNumber(Cardinal(B));
  end;
end;

{ an external buffer (an embedder's bytes, Goccia.Typed bfExternal) has no padding past its last byte, which the
  word-wide compare-and-swap of a 1- or 2-byte element (Goccia.Shared) can reach; such a buffer is never shared with
  another thread, so its subword updates read and write exactly their own bytes }
function ExactSubword(O: PObj; Width: Integer): Boolean; inline;
begin
  Result := (Width < 4) and IsObject(O^.Aux1) and ((ObjOf(O^.Aux1)^.OFlags and bfExternal) <> 0);
end;

{ ExactSubword's update: Op on the Width-byte element at P (or, IsCAS, a replacement when it holds Expected); the old
  value }
function ExactUpdate(P: PByte; Width: Integer; Op: TAtomicOp; Operand: QWord; IsCAS: Boolean; Expected: QWord): QWord;
var Mask, New_: QWord;
begin
  Mask := (QWord(1) shl (8 * Width)) - 1;
  if Width = 1 then Result := P^ else Result := PWord(P)^;
  if IsCAS then
  begin
    if Result <> (Expected and Mask) then Exit;
    New_ := Operand;
  end
  else
    case Op of
      aoAdd: New_ := Result + Operand;
      aoSub: New_ := Result - Operand;
      aoAnd: New_ := Result and Operand;
      aoOr: New_ := Result or Operand;
      aoXor: New_ := Result xor Operand;
    else New_ := Operand;
    end;
  if Width = 1 then P^ := Byte(New_ and Mask) else PWord(P)^ := Word(New_ and Mask);
end;

function DoRMW(Args: TArgs; Argc: Integer; Op: TAtomicOp; var Res: TValue): Boolean;
var O: PObj; P: PByte; ByteIdx: Int64; Old, Bits: QWord; V: TValue;
begin
  if not ValidateIntTA(Arg(Args, Argc, 1), False, O, True) then Exit(False);
  if not ValidateAccess(O, Arg(Args, Argc, 2), ByteIdx) then Exit(False);
  if not OperandBits(O, Arg(Args, Argc, 3), Bits, V) then Exit(False);
  O := ObjOf(Args[1]);   { a conversion may have run user code and collected garbage }
  if not Revalidate(O, ByteIdx) then Exit(False);
  P := TAData(O) + (ByteIdx - O^.Pad);
  if ExactSubword(O, TAElemSize[TAKind(O)]) then Old := ExactUpdate(P, TAElemSize[TAKind(O)], Op, Bits, False, 0)
  else Old := AtomicRMW(P, TAElemSize[TAKind(O)], Op, Bits);
  Res := FromBits(TAKind(O), Old);
  Result := True;
end;

function Atomics_Add(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := DoRMW(Args, Argc, aoAdd, Res); end;
function Atomics_And(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := DoRMW(Args, Argc, aoAnd, Res); end;
function Atomics_Exchange(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := DoRMW(Args, Argc, aoExchange, Res); end;
function Atomics_Or(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := DoRMW(Args, Argc, aoOr, Res); end;
function Atomics_Sub(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := DoRMW(Args, Argc, aoSub, Res); end;
function Atomics_Xor(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := DoRMW(Args, Argc, aoXor, Res); end;

function Atomics_CompareExchange(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var O: PObj; P: PByte; ByteIdx: Int64; EB, RB, Old, Mask: QWord; W: Integer; V: TValue;
begin
  if not ValidateIntTA(Arg(Args, Argc, 1), False, O, True) then Exit(False);
  if not ValidateAccess(O, Arg(Args, Argc, 2), ByteIdx) then Exit(False);
  if not OperandBits(O, Arg(Args, Argc, 3), EB, V) then Exit(False);
  O := ObjOf(Args[1]);
  if not OperandBits(O, Arg(Args, Argc, 4), RB, V) then Exit(False);
  O := ObjOf(Args[1]);
  if not Revalidate(O, ByteIdx) then Exit(False);
  P := TAData(O) + (ByteIdx - O^.Pad);
  W := TAElemSize[TAKind(O)];
  if W = 8 then Mask := QWord($FFFFFFFFFFFFFFFF)
  else if W = 4 then Mask := $FFFFFFFF else Mask := (QWord(1) shl (8 * W)) - 1;
  if ExactSubword(O, W) then Old := ExactUpdate(P, W, aoExchange, RB and Mask, True, EB and Mask)
  else Old := AtomicCompareExchange(P, W, EB and Mask, RB and Mask);
  Res := FromBits(TAKind(O), Old);
  Result := True;
end;

function Atomics_Load(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var O: PObj; P: PByte; ByteIdx: Int64;
begin
  if not ValidateIntTA(Arg(Args, Argc, 1), False, O) then Exit(False);
  if not ValidateAccess(O, Arg(Args, Argc, 2), ByteIdx) then Exit(False);
  { 25.4.9 step 2 RevalidateAtomicAccess: the index's conversion may have detached or shrunk the buffer }
  if not Revalidate(O, ByteIdx) then Exit(False);
  P := TAData(O) + (ByteIdx - O^.Pad);
  Res := FromBits(TAKind(O), AtomicLoad(P, TAElemSize[TAKind(O)]));
  Result := True;
end;

{ 25.4.11 Atomics.store returns the integer it stored, not the element }
function Atomics_Store(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var O: PObj; P: PByte; ByteIdx: Int64; Bits: QWord; V: TValue;
begin
  if not ValidateIntTA(Arg(Args, Argc, 1), False, O, True) then Exit(False);
  if not ValidateAccess(O, Arg(Args, Argc, 2), ByteIdx) then Exit(False);
  if not OperandBits(O, Arg(Args, Argc, 3), Bits, V) then Exit(False);
  O := ObjOf(Args[1]);
  if not Revalidate(O, ByteIdx) then Exit(False);
  P := TAData(O) + (ByteIdx - O^.Pad);
  if ExactSubword(O, TAElemSize[TAKind(O)]) then ExactUpdate(P, TAElemSize[TAKind(O)], aoExchange, Bits, False, 0)
  else AtomicStore(P, TAElemSize[TAKind(O)], Bits);
  Res := V;
  Result := True;
end;

function Atomics_IsLockFree(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var D: Double;
begin
  if not ToIntegerOrInf(Arg(Args, Argc, 1), D) then Exit(False);
  if (D = 1) or (D = 2) or (D = 4) or (D = 8) then Res := VTrue else Res := VFalse;
  Result := True;
end;

type
  TWaitCell = record
    P: PByte;
    Wide: Boolean;       { a BigInt64Array element }
    Expected: Int64;
  end;
  PWaitCell = ^TWaitCell;

function CellValue(const C: TWaitCell): Int64; inline;
begin
  if C.Wide then Result := PInt64(C.P)^ else Result := PLongInt(C.P)^;
end;

function CellStillHolds(Data: Pointer): Boolean;
begin
  Result := CellValue(PWaitCell(Data)^) = PWaitCell(Data)^.Expected;
end;

{ the value Atomics.wait / waitAsync compare against: ToBigInt64 or ToInt32 }
function WaitExpected(O: PObj; X: TValue; var Cell: TWaitCell): Boolean;
var D: Double; V: TValue;
begin
  Cell.Wide := TAKind(O) = taBigInt64;
  if Cell.Wide then
  begin
    if not ToBigIntV(X, V) then Exit(False);
    Cell.Expected := Int64(BigToU64(V));
  end
  else
  begin
    if not ToNumberV(X, D) then Exit(False);
    Cell.Expected := LongInt(Cardinal(Bits32(D)));
  end;
  Result := True;
end;

{ 25.4.13 Atomics.wait }
function Atomics_Wait(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var O: PObj; ByteIdx: Int64; T: Double; Cell: TWaitCell; R: TWaitResult; Buf: TValue;
  InterruptWord, WaitInterrupt: PLongInt;
begin
  if not ValidateIntTA(Arg(Args, Argc, 1), True, O) then Exit(False);
  Buf := O^.Aux1;
  if not IsSharedBuffer(Buf) then Exit(ThrowTypeError('Atomics.wait requires a shared Int32Array'));
  if not ValidateAccess(O, Arg(Args, Argc, 2), ByteIdx) then Exit(False);
  if not WaitExpected(O, Arg(Args, Argc, 3), Cell) then Exit(False);
  if not ToNumberV(Arg(Args, Argc, 4), T) then Exit(False);
  if IsNaN(T) then T := Infinity else if T < 0 then T := 0;
  if AgentCannotSuspend then Exit(ThrowTypeError('Atomics.wait cannot be called in this agent'));
  O := ObjOf(Args[1]);
  Cell.P := TAData(O) + (ByteIdx - O^.Pad);
  InterruptWord := CurrentInterruptWord;
  if InterruptWord^ <> 0 then Exit(AbortInterrupted);
  WaitInterrupt := nil;
  if (LimitRemainingMs > 0) or RunAbortArmed then WaitInterrupt := InterruptWord;
  {$IFDEF GOCCIA_NO_THREADS}
  { no other agent runs on a host without threads, and no timer sets the interrupt: the wait ends at the run's
    deadline at the latest, which the check below then finds passed }
  if (LimitRemainingMs > 0) and (LimitRemainingMs < T) then T := LimitRemainingMs;
  {$ENDIF}
  { the run's own wait, which the deadline's timer ends as it fires, so the wait is not held to its piece }
  R := SharedWait(SharedBlockOf(O^.Aux1), ByteIdx, @CellStillHolds, @Cell, T, WaitInterrupt, @WaitForRunEvent);
  PollDeadline;
  if InterruptWord^ <> 0 then Exit(AbortInterrupted);
  case R of
    wrOk: Res := StrFromUnicode('ok');
    wrNotEqual: Res := StrFromUnicode('not-equal');
  else Res := StrFromUnicode('timed-out');
  end;
  Result := True;
end;

{ 25.4.15 Atomics.notify }
function Atomics_Notify(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var O: PObj; ByteIdx: Int64; D: Double; C: Int64;
begin
  if not ValidateIntTA(Arg(Args, Argc, 1), True, O) then Exit(False);
  if not ValidateAccess(O, Arg(Args, Argc, 2), ByteIdx) then Exit(False);
  if Arg(Args, Argc, 3) = VUndefined then C := -1
  else
  begin
    if not ToIntegerOrInf(Args[3], D) then Exit(False);
    if D <= 0 then C := 0 else if IsInfinite(D) or (D > 9e18) then C := -1 else C := Trunc(D);
  end;
  O := ObjOf(Args[1]);
  if not IsSharedBuffer(O^.Aux1) then begin Res := MkInt(0); Exit(True); end;
  Res := MkNumber(SharedNotify(SharedBlockOf(O^.Aux1), ByteIdx, C));
  Result := True;
end;

function ResultObject(IsAsync: Boolean; V: TValue): TValue;
var O: TValue;
begin
  PushRoot(V);
  O := MkPtr(NewPlainObject(ObjectProto, 2));
  PushRoot(O);
  DefineOwn(O, AtomOf('async'), MkBool(IsAsync), pfDefault);
  DefineOwn(RootAt(TempTop - 1), AtomOf('value'), RootAt(TempTop - 2), pfDefault);
  Result := RootAt(TempTop - 1);
  PopRoots(2);
end;

{ 25.4.14 Atomics.waitAsync }
function Atomics_WaitAsync(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var O: PObj; ByteIdx: Int64; D, T: Double; Cell: TWaitCell; Token: Integer;
begin
  if not ValidateIntTA(Arg(Args, Argc, 1), True, O) then Exit(False);
  if not IsSharedBuffer(O^.Aux1) then Exit(ThrowTypeError('Atomics.waitAsync requires a shared Int32Array'));
  if not ValidateAccess(O, Arg(Args, Argc, 2), ByteIdx) then Exit(False);
  if not WaitExpected(O, Arg(Args, Argc, 3), Cell) then Exit(False);
  if not ToNumberV(Arg(Args, Argc, 4), T) then Exit(False);
  if IsNaN(T) then T := Infinity else if T < 0 then T := 0;
  O := ObjOf(Args[1]);
  Cell.P := TAData(O) + (ByteIdx - O^.Pad);
  if CellValue(Cell) <> Cell.Expected then begin Res := ResultObject(False, StrFromUnicode('not-equal')); Exit(True); end;
  if T = 0 then begin Res := ResultObject(False, StrFromUnicode('timed-out')); Exit(True); end;
  { the result first: a wait that the script did not get would take a notification from one that it has }
  PushRoot(NewPendingPromise);
  PushRoot(ResultObject(True, RootAt(TempTop - 1)));
  { every earlier wait ended: their tokens are free }
  if AsyncPending = 0 then
  begin
    ArraySetLength(ObjOf(AsyncPromises), 0);
    AsyncCount := 0;
  end;
  Token := AsyncCount;
  { every list has its room before the wait is added, which nothing takes back: a wait the lists do not know would take
    the token of a later one }
  if not EnsureElementsCapChecked(ObjOf(AsyncPromises), Token + 1) then begin PopRoots(2); Exit(False); end;
  if AsyncCount = Length(AsyncDeadlines) then
  begin
    SetLength(AsyncLive, AsyncCount * 2 + 8);
    { last: it is asked for the room }
    SetLength(AsyncDeadlines, AsyncCount * 2 + 8);
  end;
  if SharedWaitAsyncAdd(SharedBlockOf(ObjOf(Args[1])^.Aux1), ByteIdx, @CellStillHolds, @Cell, Token) = wrNotEqual then
  begin
    PopRoots(2);
    Res := ResultObject(False, StrFromUnicode('not-equal'));
    Exit(True);
  end;
  ArrayPush(ObjOf(AsyncPromises), RootAt(TempTop - 2));
  AsyncDeadlines[Token] := WaitDeadline(T);
  AsyncLive[Token] := True;
  Inc(AsyncCount);
  Inc(AsyncPending);
  Res := RootAt(TempTop - 1);
  PopRoots(2);
  Result := True;
end;

procedure SettleAsync(Token: Integer; const Outcome: UnicodeString);
var Pr, V: TValue;
begin
  if not AsyncLive[Token] then Exit;
  V := StrFromUnicode(Outcome);   { allocates: read Pr from the rooted array afterwards }
  Pr := ObjOf(AsyncPromises)^.Elements^.Data[Token];
  { refused memory, the promise is pending still, and so is the wait }
  ResolvePendingPromise(Pr, V);
  AsyncLive[Token] := False;
  Dec(AsyncPending);
  ObjOf(AsyncPromises)^.Elements^.Data[Token] := VUndefined;
end;

{ the promises of the notified waits Done }
procedure SettleNotified(const Done: TBoundArray);
var I: Integer;
begin
  I := 0;
  try
    while I < Length(Done) do
    begin
      SettleAsync(Done[I], 'ok');
      Inc(I);
    end;
  finally
    SharedAsyncTaken(I);
  end;
end;

{ the promises of the waits whose time is over. A wait taken off the agents' list has the deadline 0 until its promise
  is settled: refused memory for that, the next time settles it }
procedure SettleTimedOut;
var I: Integer; Now_: QWord;
begin
  Now_ := GetTickMilliseconds;
  for I := 0 to AsyncCount - 1 do
  begin
    if not AsyncLive[I] or (AsyncDeadlines[I] > Now_) then Continue;
    if AsyncDeadlines[I] > 0 then
    begin
      if not SharedAsyncCancel(I) then Continue;
      AsyncDeadlines[I] := 0;
    end;
    SettleAsync(I, 'timed-out');
  end;
end;

{ lets go of the waits without a timeout whose memory nothing can reach any more: their promises stay pending, and what
  waits for them is garbage unless something else keeps it }
procedure DropUnreachableWaits;
var Tokens: TBoundArray; I, Token: Integer;
begin
  Tokens := SharedAsyncUnreachable;
  for I := 0 to High(Tokens) do
  begin
    Token := Tokens[I];
    if (AsyncDeadlines[Token] < High(QWord)) or not SharedAsyncCancel(Token) then Continue;
    AsyncLive[Token] := False;
    Dec(AsyncPending);
    ObjOf(AsyncPromises)^.Elements^.Data[Token] := VUndefined;
  end;
end;

function RunHostLoop(AwaitsNotify: Boolean; ShouldYield: THostLoopYield): Boolean;
var Done: TBoundArray; Now_, Next: QWord; Wait: Cardinal; Remaining: Int64;
begin
  Result := True;
  while AsyncPending > 0 do
  begin
    DropUnreachableWaits;
    if AsyncPending = 0 then Exit;
    Next := NextAsyncDeadline;
    if not AwaitsNotify and (Next = High(QWord)) and not SharedAsyncNotified then Exit;
    { a host's cancellation before the poll's charge: a budget spent by the entry is not the limit that ended it }
    if (Interrupt <> 0) and RunAbortRequested then Exit(AbortInterrupted);
    if (Interrupt <> 0) and not PollInterrupt then Exit(False);
    Now_ := GetTickMilliseconds;
    if Next <= Now_ then Wait := 0
    else if Next - Now_ > 1000 then Wait := 1000
    else Wait := Next - Now_;
    Remaining := LimitRemainingMs;
    if (Remaining > 0) and (Remaining < Wait) then Wait := Remaining;
    Done := SharedAsyncPoll(Wait, @WaitForRunEvent);
    { a host's cancellation before the poll's charge: a budget spent by the entry is not the limit that ended it }
    if (Interrupt <> 0) and RunAbortRequested then Exit(AbortInterrupted);
    if (Interrupt <> 0) and not PollInterrupt then Exit(False);
    SettleNotified(Done);
    SettleTimedOut;
    if Assigned(HostCheckpoint) then
    begin
      if not HostCheckpoint() then Exit(False);
    end
    else if not RunMicrotasks then Exit(False);
    if Assigned(ShouldYield) and ShouldYield() then Exit(True);
  end;
end;

procedure DiscardAsyncWaits;
begin
  if AsyncCount = 0 then Exit;
  SharedAsyncDiscard;
  ArraySetLength(ObjOf(AsyncPromises), 0);
  AsyncCount := 0;
  AsyncPending := 0;
end;

function AsyncWaitsPending: Boolean;
begin
  Result := AsyncPending > 0;
end;

function NextAsyncDeadline: QWord;
var I: Integer;
begin
  Result := High(QWord);
  for I := 0 to AsyncCount - 1 do
    if AsyncLive[I] and (AsyncDeadlines[I] < Result) then Result := AsyncDeadlines[I];
end;

function AsyncWaitsReady(out Due: QWord): Boolean;
begin
  Due := High(QWord);
  if AsyncPending <= 0 then Exit(False);
  Due := NextAsyncDeadline;
  Result := SharedAsyncNotified or (Due <= GetTickMilliseconds);
end;

procedure PumpAsyncWaits;
var Done: TBoundArray;
begin
  if AsyncPending <= 0 then Exit;
  DropUnreachableWaits;
  Done := SharedAsyncPoll(0, @WaitForRunEvent);
  SettleNotified(Done);
  SettleTimedOut;
end;

{ Atomics.pause: a hint; validates its argument }
function Atomics_Pause(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var V: TValue;
begin
  V := Arg(Args, Argc, 1);
  if (V <> VUndefined) and (not IsNumber(V) or IsNaN(NumOf(V)) or IsInfinite(NumOf(V)) or not IsWhole(NumOf(V))) then
    Exit(ThrowTypeError('Atomics.pause argument must be an integral Number'));
  ReadWriteBarrier;
  Res := VUndefined;
  Result := True;
end;

{ Obj is read again from a root after each allocation (a new realm's prototype is young and moves) }
procedure Getter(Obj: TValue; const Name: UnicodeString; Fn: TNativeFn);
var A: TValue; K: PStr;
begin
  PushRoot(Obj);
  PushRoot(NewNativeFunction(Fn, 'get ' + Name, 0));
  A := MkPtr(NewAccessor(RootAt(TempTop - 1), VUndefined));
  K := AtomOf(Name);
  DefineOwn(RootAt(TempTop - 2), K, A, pfAccessor or pfConfigurable);
  PopRoots(2);
end;

procedure InitAtomics;
var Sym, C, Tag: TValue; TagKey: PStr;
begin
  AddRoot(@SharedBufferProto); AddRoot(@AtomicsObj); AddRoot(@Scratch); AddRoot(@AsyncPromises); AddRoot(@SABCtor);
  RealmVals([@SharedBufferProto, @AtomicsObj, @SABCtor, @Scratch]);
  if not RealmInit then
  begin
    { the agent's Atomics.waitAsync waiters }
    AsyncPromises := MkPtr(NewArray(0, 8));
    AsyncCount := 0; AsyncPending := 0; AsyncDeadlines := nil; AsyncLive := nil;
  end;
  SharedBufferProto := MkPtr(NewPlainObject(ObjectProto, 8));
  C := NewNativeFunction(SAB_Ctor, 'SharedArrayBuffer', 1);
  Scratch := C;
  SABCtor := C;
  DefineOwn(Scratch, AtomPrototype, SharedBufferProto, 0);
  DefineOwn(SharedBufferProto, AtomConstructor, Scratch, pfHidden);
  DefineOwn(GlobalObj, AtomOf('SharedArrayBuffer'), Scratch, pfHidden);
  Getter(SharedBufferProto, 'byteLength', SAB_ByteLength);
  Getter(SharedBufferProto, 'growable', SAB_Growable);
  Getter(SharedBufferProto, 'maxByteLength', SAB_MaxByteLength);
  DefineNative(SharedBufferProto, 'grow', SAB_Grow, 1);
  DefineNative(SharedBufferProto, 'slice', SAB_Slice, 2);

  AtomicsObj := MkPtr(NewPlainObject(ObjectProto, 16));
  DefineNative(AtomicsObj, 'add', Atomics_Add, 3);
  DefineNative(AtomicsObj, 'and', Atomics_And, 3);
  DefineNative(AtomicsObj, 'compareExchange', Atomics_CompareExchange, 4);
  DefineNative(AtomicsObj, 'exchange', Atomics_Exchange, 3);
  DefineNative(AtomicsObj, 'isLockFree', Atomics_IsLockFree, 1);
  DefineNative(AtomicsObj, 'load', Atomics_Load, 2);
  DefineNative(AtomicsObj, 'notify', Atomics_Notify, 3);
  DefineNative(AtomicsObj, 'or', Atomics_Or, 3);
  DefineNative(AtomicsObj, 'pause', Atomics_Pause, 0);
  DefineNative(AtomicsObj, 'store', Atomics_Store, 3);
  DefineNative(AtomicsObj, 'sub', Atomics_Sub, 3);
  DefineNative(AtomicsObj, 'wait', Atomics_Wait, 4);
  DefineNative(AtomicsObj, 'waitAsync', Atomics_WaitAsync, 4);
  DefineNative(AtomicsObj, 'xor', Atomics_Xor, 3);
  DefineOwn(GlobalObj, AtomOf('Atomics'), AtomicsObj, pfHidden);
  { @@toStringTag: Symbol.toStringTag is a symbol key registered by the builtins }
  if GetV(GlobalObj, AtomOf('Symbol'), Sym) and GetV(Sym, AtomOf('toStringTag'), Sym) and IsPtr(Sym) then
  begin
    TagKey := PStr(PPointer(PByte(PtrOf(Sym)) + 16)^);
    { each string is made before its target is read (#2662: i386-win32 reads the target first otherwise) }
    Tag := StrFromUnicode('Atomics');
    DefineOwn(AtomicsObj, TagKey, Tag, pfConfigurable);
    Tag := StrFromUnicode('SharedArrayBuffer');
    DefineOwn(SharedBufferProto, TagKey, Tag, pfConfigurable);
  end;
end;

{ the managed threadvars of this unit, released when the thread ends (Goccia.ThreadCleanupRegistry): FPC does not
  finalize a threadvar, and every engine thread leaves its strings, arrays and objects behind otherwise }
procedure GocciaAtomicsThreadvarCleanup;
begin
  AsyncDeadlines := nil;
  AsyncLive := nil;
end;

initialization
  {$I Goccia.Atomics.ThreadState.inc}
  RegisterThreadvarCleanup(@GocciaAtomicsThreadvarCleanup);
end.
