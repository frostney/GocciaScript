unit Goccia.ArrayProto;
{ 23.1 Array objects: Array.isArray / of / from / @@species and Array.prototype, following the spec's steps.

  Every element step asks FastArr first: a plain array (okArray, prototype Array.prototype) whose indices are
  all elements (no element guard) while Array.prototype and Object.prototype have no index properties. Then a
  hole is an absent property and the step reads or writes the elements directly. Otherwise the step takes the
  spec's path: HasProperty / Get / Set / CreateDataPropertyOrThrow / DeletePropertyOrThrow. The check runs per
  element, so a callback that changes the array mid-way moves the rest of the loop to the spec's path.

  Rooting. A native's Args live on the value stack: Args[0] is replaced by ToObject(this) and read again after
  any call; results and accumulators are temp roots at fixed offsets from Base. }
{$mode delphiunicode}{$H+}
{$I Goccia.Checks.inc}
{$MINFPCONSTPREC 64}
{$POINTERMATH ON}

interface

procedure InitArrayProto;

implementation

uses
  SysUtils, Math, Goccia.Core, Goccia.VM, Goccia.ObjModel, Goccia.BigIntV,
  Goccia.NumberBits, Goccia.ThreadState;

const
  MAX_SAFE = 9007199254740991.0;   { 2^53 - 1 }
  {$IFDEF GOCCIA_HIDDEN_CALL_STACK}
  { a host whose call stack the program cannot see (HostPlatform.inc) has only the host's: with V8's default
    984 KB for WebAssembly, flat(Infinity) of arrays nested 8,000 deep overflowed it, 5,000 did not }
  FLATTEN_NESTING_MAX = 2500;
  {$ENDIF}

type
  TArgs = PValue;

threadvar
  CleanShapeA, CleanShapeO: PShape;
  CleanVerA, CleanVerO: Cardinal;
  ObjProtoToStringFn: TValue;   { %Object.prototype.toString%, for Array.prototype.toString }
  ArrayCtorV, ArraySpeciesFn: TValue;   { %Array% and its @@species getter, for ArraySpeciesCreate's fast case }
  JoinStack: TValue;            { arrays being joined: a cycle joins as the empty string }
  JoinIndex: TValue;            { where they stand in it, once they are many (JoinIndexPush), or undefined }
  {$IFDEF GOCCIA_HIDDEN_CALL_STACK}
  FlattenNesting: Integer;      { FlattenInto's recursion, bounded by FLATTEN_NESTING_MAX }
  {$ENDIF}

function Arg(Args: TArgs; Argc, I: Integer): TValue; inline;
begin
  if I <= Argc then Result := Args[I] else Result := VUndefined;
end;

function ShapeHasIndex(S: PShape): Boolean;
var I: Integer; Idx: Int64;
begin
  for I := 0 to S^.Count - 1 do
    if IndexFromString(S^.Keys[I], Idx) then Exit(True);
  Result := False;
end;

{ Array.prototype and Object.prototype hold no index property, so a hole of a plain array reads as absent }
function ProtosCleanSlow: Boolean;
var A, O: PObj;
begin
  A := ObjOf(ArrayProto); O := ObjOf(ObjectProto);
  if (A^.Elements <> nil) and (A^.Elements^.Len <> 0) then Exit(False);
  if (A^.Shape^.Proto <> ObjectProto) or ShapeHasIndex(A^.Shape) or ShapeHasIndex(O^.Shape) then Exit(False);
  CleanShapeA := A^.Shape; CleanVerA := A^.Shape^.Version;
  CleanShapeO := O^.Shape; CleanVerO := O^.Shape^.Version;
  Result := True;
end;

function ProtosClean: Boolean; inline;
var A, O: PObj;
begin
  A := ObjOf(ArrayProto); O := ObjOf(ObjectProto);
  if (A^.Shape = CleanShapeA) and (A^.Shape^.Version = CleanVerA) and (O^.Shape = CleanShapeO) and
     (O^.Shape^.Version = CleanVerO) and ((A^.Elements = nil) or (A^.Elements^.Len = 0)) then Exit(True);
  Result := ProtosCleanSlow;
end;

function FastArr(V: TValue): Boolean; inline;
var O: PObj;
begin
  if not IsObject(V) then Exit(False);
  O := ObjOf(V);
  { an arguments object keeps its length equal to its element count (Goccia.VM DemoteArguments) }
  Result := (((O^.OKind = okArray) and (O^.Shape^.Proto = ArrayProto)) or
             ((O^.OKind = okArguments) and (O^.Shape^.Proto = ObjectProto))) and
    ((O^.OFlags and (ofElemGuard or ofLenReadOnly)) = 0) and (O^.Elements <> nil) and ProtosClean;
end;

{ after a bulk Move into E: an old array remembers itself (its elements may now be young) }
procedure WriteBarrierAll(E: PValueArray); inline;
begin
  if (E^.Hdr.Flags and (cfOld or cfRemembered)) = cfOld then Remember(@E^.Hdr);
end;

function IdxKey(K: Int64): PStr; inline;
begin
  Result := IntAtom(K);
end;

function IdxVal(K: Int64): TValue; inline;
begin
  if K <= High(Int32) then Result := MkInt(K) else Result := MkNumber(K);
end;

{ 7.3.12 HasProperty(O, ToString(K)) }
function HasIdx(O: TValue; K: Int64; var Has: Boolean): Boolean;
var E: PValueArray;
begin
  if not PollInterrupt then Exit(False);
  if FastArr(O) then
  begin
    E := ObjOf(O)^.Elements;
    Has := (K < E^.Len) and (E^.Data[K] <> VHole);
    Exit(True);
  end;
  if IdxAbsent(O, K) then begin Has := False; Exit(True); end;
  Result := HasPropertyV(O, IdxKey(K), Has);
end;

{ 7.3.2 Get(O, ToString(K)) }
function GetIdx(O: TValue; K: Int64; var V: TValue): Boolean;
var E: PValueArray;
begin
  if not PollInterrupt then Exit(False);
  if FastArr(O) then
  begin
    E := ObjOf(O)^.Elements;
    if K < E^.Len then V := E^.Data[K] else V := VHole;
    if V = VHole then V := VUndefined;
    Exit(True);
  end;
  if IdxAbsent(O, K) then begin V := VUndefined; Exit(True); end;
  Result := GetV(O, IdxKey(K), V);
end;

{ 7.3.4 Set(O, ToString(K), V, true) }
function SetIdx(O: TValue; K: Int64; V: TValue): Boolean;
var E: PValueArray;
begin
  if not PollInterrupt then Exit(False);
  if FastArr(O) then
  begin
    E := ObjOf(O)^.Elements;
    if (K < E^.Len) and (E^.Data[K] <> VHole) then
    begin
      ValueArrayStore(E, K, V);
      Exit(True);
    end;
  end;
  Result := SetVS(O, IdxKey(K), V, True);
end;

{ 7.3.7 CreateDataPropertyOrThrow(A, ToString(K), V) }
function CreateIdx(A: TValue; K: Int64; V: TValue): Boolean;
var E: PValueArray; D: TPropDesc;
begin
  if not PollInterrupt then Exit(False);
  if FastArr(A) and ((ObjOf(A)^.OFlags and 8) = 0) then
  begin
    E := ObjOf(A)^.Elements;
    if K < E^.Len then
    begin
      ValueArrayStore(E, K, V);
      Exit(True);
    end;
    if K = E^.Len then Exit(ArrayPushChecked(ObjOf(A), V));
  end;
  DataDesc(D, V, True, True, True);
  Result := DefinePropertyOrThrow(A, IdxKey(K), D);
end;

{ 7.3.10 DeletePropertyOrThrow }
function DeleteKeyOrThrow(O: TValue; Key: PStr): Boolean;
var Ok: Boolean;
begin
  if ObjOf(O)^.OKind = okProxy then
  begin
    if not ProxyDelete(O, Key, Ok) then Exit(False);
  end
  else Ok := DeleteIfConfigurable(ObjOf(O), Key);
  if not Ok then Exit(ThrowTypeError('Cannot delete property ''' + StrToUnicode(Key) + ''''));
  Result := True;
end;

function DelIdx(O: TValue; K: Int64): Boolean;
var E: PValueArray;
begin
  if not PollInterrupt then Exit(False);
  if FastArr(O) then
  begin
    E := ObjOf(O)^.Elements;
    if K < E^.Len then E^.Data[K] := VHole;
    Exit(True);
  end;
  Result := DeleteKeyOrThrow(O, IdxKey(K));
end;

{ Set(O, "length", N, true) }
function SetLen(O: TValue; N: Int64): Boolean;
begin
  if FastArr(O) and (N <= ObjOf(O)^.Elements^.Len) then
  begin
    ArraySetLength(ObjOf(O), N);
    Exit(True);
  end;
  Result := SetVS(O, AtomLength, IdxVal(N), True);
end;

{ 7.1.5 ToIntegerOrInfinity }
function ToIntInf(V: TValue; var D: Double): Boolean;
begin
  if IsInt(V) then begin D := IntOf(V); Exit(True); end;
  if not ToNumberV(V, D) then Exit(False);
  if IsNaN(D) then D := 0
  else if not IsInfinite(D) then D := WholePart(D);
  if D = 0 then D := 0;   { -0 to +0 }
  Result := True;
end;

{ a relative index (start / end arguments): undefined is Default, then clamped to 0 .. Len }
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

function ToObj(Args: TArgs): Boolean; inline;
var O: TValue;
begin
  if IsObject(Args[0]) then Exit(True);
  if not ToObjectV(Args[0], O) then Exit(False);
  Args[0] := O;
  Result := True;
end;

{ 10.4.2.2 ArrayCreate }
function ArrayCreate(Len: Int64; var A: TValue): Boolean;
begin
  if Len > 4294967295 then Exit(ThrowError('RangeError', 'Invalid array length'));
  if Len > ArrayDenseMax then
  begin
    { a length past what elements hold: no elements (ArrayLength) }
    A := MkPtr(NewArray(0, 0));
    ArraySetLengthAny(ObjOf(A), Len);
    Exit(True);
  end;
  { the elements and Array object are allocated at once: refused before they are when they do not fit under the memory limit }
  if not ReserveHeap(ValueArrayBytes(Len) + ObjectCellBytes) then Exit(False);
  A := MkPtr(NewArray(Len, Len));
  Result := True;
end;

{ A copy (toSpliced, toReversed, toSorted, with, Array.from of an array-like) creates an own property at every index
  of its result, before it reads the source: refused at once when even the least those properties cost does not fit.
  Up to ArrayDenseMax they are elements; past it ArrayCreate gives the result no elements, and every index is a
  property of its dictionary shape, charged as it is added (SPARSE_INDEX_BYTES each, without its atom). }
function ReserveArrayCopy(Len: Int64): Boolean;
begin
  if Len > 4294967295 then Exit(ThrowError('RangeError', 'Invalid array length'));
  if Len <= ArrayDenseMax then Result := ReserveHeap(ValueArrayBytes(Len) + ObjectCellBytes)
  else Result := ReserveHeap(Len * SPARSE_INDEX_BYTES);
end;

{ 10.4.2.3 ArraySpeciesCreate (realms not told apart) }
{ O is a plain array whose constructor and @@species are the intrinsic ones: ArraySpeciesCreate is ArrayCreate }
function SpeciesIntact(O: TValue): Boolean;
var P, C: PObj; S: Integer;
begin
  Result := False;
  if not IsObject(O) or (ObjOf(O)^.OKind <> okArray) or (ObjOf(O)^.Shape^.Proto <> ArrayProto) then Exit;
  if ShapeLookup(ObjOf(O)^.Shape, AtomConstructor) >= 0 then Exit;
  P := ObjOf(ArrayProto);
  S := ShapeLookup(P^.Shape, AtomConstructor);
  if (S < 0) or ((P^.Shape^.PFlags[S] and pfAccessor) <> 0) or (GetSlot(P, S) <> ArrayCtorV) then Exit;
  C := ObjOf(ArrayCtorV);
  S := ShapeLookup(C^.Shape, SymKey(SymSpecies));
  if (S < 0) or ((C^.Shape^.PFlags[S] and pfAccessor) = 0) then Exit;
  Result := PAccessor(PtrOf(GetSlot(C, S)))^.Getter = ArraySpeciesFn;
end;

function ArraySpeciesCreate(O: TValue; Len: Int64; var A: TValue): Boolean;
var IsArr: Boolean; C: TValue; LV: TValue; R: Integer;
begin
  if SpeciesIntact(O) then Exit(ArrayCreate(Len, A));
  if not IsArrayV(O, IsArr) then Exit(False);
  if not IsArr then Exit(ArrayCreate(Len, A));
  if not GetV(O, AtomConstructor, C) then Exit(False);
  if MultiRealm and IsConstructorV(C) then
  begin
    { step 4.c: another realm's %Array% makes an array of this realm }
    if not GetFunctionRealm(C, R) then Exit(False);
    if (R <> CurRealm) and (C = MapIntrinsic(ArrayCtorV, CurRealm, R)) then C := VUndefined;
  end;
  if IsObject(C) then
  begin
    if not GetElemV(C, SymSpecies, C) then Exit(False);
    if C = VNull then C := VUndefined;
  end;
  if C = VUndefined then Exit(ArrayCreate(Len, A));
  if not IsConstructorV(C) then Exit(ThrowTypeError('object.constructor[Symbol.species] is not a constructor'));
  if C = ArrayCtorV then Exit(ArrayCreate(Len, A));   { %Array%(len) }
  LV := IdxVal(Len);
  Result := Construct(C, @LV, 1, C, A);
end;

{ ---- the iteration methods ---- }

type
  TIterKind = (ikForEach, ikMap, ikFilter, ikSome, ikEvery);

{ 23.1.3.15 forEach, .21 map, .8 filter, .29 some, .6 every }
function IterateCB(Args: TArgs; Argc: Integer; var Res: TValue; Kind: TIterKind): Boolean;
var Len, K, ToIdx: Int64; Has: Boolean; V, R, A: TValue; CB: array[0..2] of TValue; Base: Integer;
begin
  if not ToObj(Args) then Exit(False);
  if not LengthOfArrayLike(Args[0], Len) then Exit(False);
  if not IsCallable(Arg(Args, Argc, 1)) then Exit(ThrowTypeError('callback is not a function'));
  A := VUndefined;
  if Kind = ikMap then
  begin
    if not ArraySpeciesCreate(Args[0], Len, A) then Exit(False);
  end
  else if Kind = ikFilter then
    if not ArraySpeciesCreate(Args[0], 0, A) then Exit(False);
  Base := TempTop;
  PushRoot(A);
  ToIdx := 0;
  K := 0;
  while K < Len do
  begin
    { a dense array with clean prototypes (checked again each step: the callback may change it): its element,
      or a hole that HasProperty would find nowhere }
    if FastArr(Args[0]) then
    begin
      Has := (K < ObjOf(Args[0])^.Elements^.Len) and (ObjOf(Args[0])^.Elements^.Data[K] <> VHole);
      if Has then V := ObjOf(Args[0])^.Elements^.Data[K];
    end
    else
    begin
      if not HasIdx(Args[0], K, Has) then begin PopRoots(1); Exit(False); end;
      if Has and not GetIdx(Args[0], K, V) then begin PopRoots(1); Exit(False); end;
    end;
    if Has then
    begin
      PushRoot(V);
      CB[0] := V; CB[1] := IdxVal(K); CB[2] := Args[0];
      if not CallValue(Args[1], Arg(Args, Argc, 2), @CB[0], 3, R) then begin PopRoots(2); Exit(False); end;
      V := RootAt(TempTop - 1);
      PopRoots(1);
      case Kind of
        ikMap: if not CreateIdx(RootAt(Base), K, R) then begin PopRoots(1); Exit(False); end;
        ikFilter:
          if ToBool(R) then
          begin
            if not CreateIdx(RootAt(Base), ToIdx, V) then begin PopRoots(1); Exit(False); end;
            Inc(ToIdx);
          end;
        ikSome: if ToBool(R) then begin PopRoots(1); Res := VTrue; Exit(True); end;
        ikEvery: if not ToBool(R) then begin PopRoots(1); Res := VFalse; Exit(True); end;
      end;
    end;
    Inc(K);
  end;
  case Kind of
    ikForEach: Res := VUndefined;
    ikMap, ikFilter: Res := RootAt(Base);
    ikSome: Res := VFalse;
    ikEvery: Res := VTrue;
  end;
  PopRoots(1);
  Result := True;
end;

function AP_ForEach(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := IterateCB(Args, Argc, Res, ikForEach); end;
function AP_Map(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := IterateCB(Args, Argc, Res, ikMap); end;
function AP_Filter(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := IterateCB(Args, Argc, Res, ikFilter); end;
function AP_Some(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := IterateCB(Args, Argc, Res, ikSome); end;
function AP_Every(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := IterateCB(Args, Argc, Res, ikEvery); end;

{ 23.1.3.9 find, .10 findIndex, .11 findLast, .12 findLastIndex (FindViaPredicate: every index is read) }
function FindVia(Args: TArgs; Argc: Integer; var Res: TValue; Last, WantIndex: Boolean): Boolean;
var Len, K: Int64; V, R: TValue; CB: array[0..2] of TValue;
begin
  if not ToObj(Args) then Exit(False);
  if not LengthOfArrayLike(Args[0], Len) then Exit(False);
  if not IsCallable(Arg(Args, Argc, 1)) then Exit(ThrowTypeError('predicate is not a function'));
  if Last then K := Len - 1 else K := 0;
  while (K >= 0) and (K < Len) do
  begin
    if not GetIdx(Args[0], K, V) then Exit(False);
    PushRoot(V);
    CB[0] := V; CB[1] := IdxVal(K); CB[2] := Args[0];
    if not CallValue(Args[1], Arg(Args, Argc, 2), @CB[0], 3, R) then begin PopRoots(1); Exit(False); end;
    V := RootAt(TempTop - 1);
    PopRoots(1);
    if ToBool(R) then
    begin
      if WantIndex then Res := IdxVal(K) else Res := V;
      Exit(True);
    end;
    if Last then Dec(K) else Inc(K);
  end;
  if WantIndex then Res := MkInt(-1) else Res := VUndefined;
  Result := True;
end;

function AP_Find(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := FindVia(Args, Argc, Res, False, False); end;
function AP_FindIndex(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := FindVia(Args, Argc, Res, False, True); end;
function AP_FindLast(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := FindVia(Args, Argc, Res, True, False); end;
function AP_FindLastIndex(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := FindVia(Args, Argc, Res, True, True); end;

{ 23.1.3.24 reduce, .25 reduceRight }
function ReduceVia(Args: TArgs; Argc: Integer; var Res: TValue; Right: Boolean): Boolean;
var Len, K: Int64; Has: Boolean; V, R: TValue; CB: array[0..3] of TValue; Base: Integer;
  function InRange: Boolean; begin if Right then Result := K >= 0 else Result := K < Len; end;
  procedure Step; begin if Right then Dec(K) else Inc(K); end;
begin
  if not ToObj(Args) then Exit(False);
  if not LengthOfArrayLike(Args[0], Len) then Exit(False);
  if not IsCallable(Arg(Args, Argc, 1)) then Exit(ThrowTypeError('callback is not a function'));
  if (Len = 0) and (Argc < 2) then Exit(ThrowTypeError('Reduce of empty array with no initial value'));
  if Right then K := Len - 1 else K := 0;
  Base := TempTop;
  PushRoot(VUndefined);
  if Argc >= 2 then TempRoots[Base] := Args[2]
  else
  begin
    Has := False;
    while not Has and InRange do
    begin
      if not HasIdx(Args[0], K, Has) then begin PopRoots(1); Exit(False); end;
      if Has then
      begin
        if not GetIdx(Args[0], K, V) then begin PopRoots(1); Exit(False); end;
        TempRoots[Base] := V;
      end;
      Step;
    end;
    if not Has then begin PopRoots(1); Exit(ThrowTypeError('Reduce of empty array with no initial value')); end;
  end;
  while InRange do
  begin
    if not HasIdx(Args[0], K, Has) then begin PopRoots(1); Exit(False); end;
    if Has then
    begin
      if not GetIdx(Args[0], K, V) then begin PopRoots(1); Exit(False); end;
      CB[0] := RootAt(Base); CB[1] := V; CB[2] := IdxVal(K); CB[3] := Args[0];
      if not CallValue(Args[1], VUndefined, @CB[0], 4, R) then begin PopRoots(1); Exit(False); end;
      TempRoots[Base] := R;
    end;
    Step;
  end;
  Res := RootAt(Base);
  PopRoots(1);
  Result := True;
end;

function AP_Reduce(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := ReduceVia(Args, Argc, Res, False); end;
function AP_ReduceRight(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := ReduceVia(Args, Argc, Res, True); end;

{ ---- search ---- }

{$IFDEF GOCCIA_JIT}
var
  Avx2State: Integer = -1;   { -1 not yet asked, 0 no AVX2 (or the OS keeps no YMM state), 1 AVX2 }

{ CPUID leaf 7's ebx bit 5 (AVX2), with leaf 1's OSXSAVE and AVX bits and XCR0's XMM and YMM state (the OS
  saves the upper halves): 1 when the 256-bit integer compares can run, else 0 }
function CpuAvx2: Integer; assembler; nostackframe;
asm
  pushq %rbx
  xorl %r8d, %r8d
  movl $1, %eax
  cpuid
  andl $0x18000000, %ecx
  cmpl $0x18000000, %ecx
  jne .Lno
  xorl %ecx, %ecx
  xgetbv
  andl $6, %eax
  cmpl $6, %eax
  jne .Lno
  movl $7, %eax
  xorl %ecx, %ecx
  cpuid
  shrl $5, %ebx
  andl $1, %ebx
  movl %ebx, %r8d
.Lno:
  movl %r8d, %eax
  popq %rbx
end;

{ the index of the first of the N (at least 16) values from P whose bits equal X's, N when none: sixteen values
  a step through four 256-bit compares (FPC's loop takes three instructions a value), then the rest one at a time }
function ScanBitsAvx2(P: PValue; N: NativeInt; X: TValue): NativeInt; assembler; nostackframe;
asm
  vmovq %rdx, %xmm0
  vpbroadcastq %xmm0, %ymm0
  xorl %eax, %eax
  movq %rsi, %rcx
  andq $-16, %rcx
  je .Ltail
.Lsixteen:
  vpcmpeqq (%rdi,%rax,8), %ymm0, %ymm1
  vpcmpeqq 32(%rdi,%rax,8), %ymm0, %ymm2
  vpcmpeqq 64(%rdi,%rax,8), %ymm0, %ymm3
  vpcmpeqq 96(%rdi,%rax,8), %ymm0, %ymm4
  vpor %ymm1, %ymm2, %ymm5
  vpor %ymm3, %ymm4, %ymm1
  vpor %ymm5, %ymm1, %ymm5
  vptest %ymm5, %ymm5
  jne .Lfound
  addq $16, %rax
  cmpq %rcx, %rax
  jb .Lsixteen
.Ltail:
  cmpq %rsi, %rax
  jae .Ldone
.Lone:
  cmpq (%rdi,%rax,8), %rdx
  je .Ldone
  incq %rax
  cmpq %rsi, %rax
  jb .Lone
  jmp .Ldone
.Lfound:
  cmpq (%rdi,%rax,8), %rdx
  je .Ldone
  incq %rax
  jmp .Lfound
.Ldone:
  vzeroupper
end;
{$ENDIF}

{ SearchEqualsStatus for a string. The comparison looks at the limits only inside a text longer than STR_CMP_POLL_UNITS,
  so Units adds up the code units of the texts compared, for a look after each STR_CMP_POLL_UNITS of them }
function SearchStringStatus(Element: TValue; Text: PStr; var Units: Int64): Integer;
var Equal: Boolean;
begin
  if not IsString(Element) or (StrOf(Element)^.Len <> Text^.Len) then Exit(0);
  if not TryStrEquals(StrOf(Element), Text, Equal) then Exit(-1);
  if Equal then Exit(1);
  Inc(Units, Text^.Len);
  if Units >= STR_CMP_POLL_UNITS then
  begin
    Units := 0;
    if InterruptPending then Exit(-1);
  end;
  Result := 0;
end;

{ whether an element equals a search's value (7.2.13 IsStrictlyEqual): 1 it does, 0 it does not, -1 the run is to
  stop. Units is the search's own, 0 at its start }
function SearchEqualsStatus(Element, Value: TValue; var Units: Int64): Integer; inline;
begin
  if IsString(Value) then Exit(SearchStringStatus(Element, StrOf(Value), Units));
  Result := Ord(StrictEquals(Element, Value));
end;

{ 23.1.3.17 indexOf }
function AP_IndexOf(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var Len, K, N, J, Units: Int64; D: Double; Has: Boolean; V, X: TValue; E: PValueArray; P, PEnd: PValue; Same: Integer;
begin
  if not ToObj(Args) then Exit(False);
  if not LengthOfArrayLike(Args[0], Len) then Exit(False);
  Res := MkInt(-1);
  if Len = 0 then Exit(True);
  if not ToIntInf(Arg(Args, Argc, 2), D) then Exit(False);
  if D >= Len then Exit(True);
  if D < 0 then begin D := Len + D; if D < 0 then D := 0; end;
  K := Trunc(D);
  Units := 0;
  while K < Len do
  begin
    if FastArr(Args[0]) then
    begin
      { no getters can run: scan the elements; read X here rather than before the loop because a slow step
        before this may have run a collection and moved a young search value }
      X := Arg(Args, Argc, 1);
      E := ObjOf(Args[0])^.Elements;
      { an object, symbol, boolean, null or undefined is strictly equal only to itself: compare the bits }
      if not (IsNumber(X) or IsString(X) or IsBigInt(X)) then
      begin
        { (one bound and a pointer: the scan is the whole cost of a long search) }
        N := E^.Len;
        if Len < N then N := Len;
        if K < N then
        begin
          P := @E^.Data[K];
          {$IFDEF GOCCIA_JIT}
          if N - K >= 16 then
          begin
            if Avx2State < 0 then Avx2State := CpuAvx2;
            if Avx2State = 1 then
            begin
              J := ScanBitsAvx2(P, N - K, X);
              if J < N - K then Res := IdxVal(K + J);
              Exit(True);
            end;
          end;
          {$ENDIF}
          PEnd := @E^.Data[N];
          { four at a time while four remain (one bound check for each four) }
          while P + 4 <= PEnd do
          begin
            if (P[0] = X) or (P[1] = X) or (P[2] = X) or (P[3] = X) then Break;
            Inc(P, 4);
          end;
          while P < PEnd do
          begin
            if P^ = X then begin Res := IdxVal(K + (P - PValue(@E^.Data[K]))); Exit(True); end;
            Inc(P);
          end;
        end;
        Exit(True);
      end;
      while (K < Len) and (K < E^.Len) do
      begin
        V := E^.Data[K];
        if V <> VHole then
        begin
          Same := SearchEqualsStatus(V, X, Units);
          if Same < 0 then Exit(PollDeadlineLimits);
          if Same > 0 then begin Res := IdxVal(K); Exit(True); end;
        end;
        Inc(K);
      end;
      Exit(True);
    end;
    if not HasIdx(Args[0], K, Has) then Exit(False);
    if Has then
    begin
      if not GetIdx(Args[0], K, V) then Exit(False);
      Same := SearchEqualsStatus(V, Arg(Args, Argc, 1), Units);
      if Same < 0 then Exit(PollDeadlineLimits);
      if Same > 0 then begin Res := IdxVal(K); Exit(True); end;
    end;
    Inc(K);
  end;
  Result := True;
end;

{ 23.1.3.20 lastIndexOf }
function AP_LastIndexOf(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var Len, K, Units: Int64; D: Double; Has: Boolean; V: TValue; E: PValueArray; Same: Integer;
begin
  if not ToObj(Args) then Exit(False);
  if not LengthOfArrayLike(Args[0], Len) then Exit(False);
  Res := MkInt(-1);
  if Len = 0 then Exit(True);
  if Argc >= 2 then
  begin
    if not ToIntInf(Args[2], D) then Exit(False);
  end
  else D := Len - 1;
  if IsInfinite(D) and (D < 0) then Exit(True);
  if D >= 0 then
  begin
    if D > Len - 1 then D := Len - 1;
  end
  else D := Len + D;
  K := Trunc(D);
  Units := 0;
  if FastArr(Args[0]) then
  begin
    { no getters can run: scan the elements }
    E := ObjOf(Args[0])^.Elements;
    if K >= E^.Len then K := E^.Len - 1;
    while K >= 0 do
    begin
      if E^.Data[K] <> VHole then
      begin
        Same := SearchEqualsStatus(E^.Data[K], Arg(Args, Argc, 1), Units);
        if Same < 0 then Exit(PollDeadlineLimits);
        if Same > 0 then begin Res := IdxVal(K); Exit(True); end;
      end;
      Dec(K);
    end;
    Exit(True);
  end;
  while K >= 0 do
  begin
    if not HasIdx(Args[0], K, Has) then Exit(False);
    if Has then
    begin
      if not GetIdx(Args[0], K, V) then Exit(False);
      Same := SearchEqualsStatus(V, Arg(Args, Argc, 1), Units);
      if Same < 0 then Exit(PollDeadlineLimits);
      if Same > 0 then begin Res := IdxVal(K); Exit(True); end;
    end;
    Dec(K);
  end;
  Result := True;
end;

{ as SearchEqualsStatus, with NaN equal to NaN (7.2.10 SameValueZero) }
function SearchSameValueZeroStatus(Element, Value: TValue; var Units: Int64): Integer; inline;
begin
  if IsNumber(Element) and IsNumber(Value) then
    Exit(Ord((NumOf(Element) = NumOf(Value)) or (IsNaN(NumOf(Element)) and IsNaN(NumOf(Value)))));
  Result := SearchEqualsStatus(Element, Value, Units);
end;

{ 23.1.3.16 includes }
function AP_Includes(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var Len, K, Units: Int64; D: Double; V: TValue; E: PValueArray; Same: Integer;
begin
  if not ToObj(Args) then Exit(False);
  if not LengthOfArrayLike(Args[0], Len) then Exit(False);
  Res := VFalse;
  if Len = 0 then Exit(True);
  if not ToIntInf(Arg(Args, Argc, 2), D) then Exit(False);
  if D >= Len then Exit(True);
  if D < 0 then begin D := Len + D; if D < 0 then D := 0; end;
  K := Trunc(D);
  Units := 0;
  if FastArr(Args[0]) then
  begin
    { no getters can run; a hole reads as undefined }
    E := ObjOf(Args[0])^.Elements;
    while K < Len do
    begin
      if K < E^.Len then V := E^.Data[K] else V := VHole;
      if V = VHole then V := VUndefined;
      Same := SearchSameValueZeroStatus(V, Arg(Args, Argc, 1), Units);
      if Same < 0 then Exit(PollDeadlineLimits);
      if Same > 0 then begin Res := VTrue; Exit(True); end;
      Inc(K);
    end;
    Exit(True);
  end;
  while K < Len do
  begin
    if not GetIdx(Args[0], K, V) then Exit(False);
    Same := SearchSameValueZeroStatus(V, Arg(Args, Argc, 1), Units);
    if Same < 0 then Exit(PollDeadlineLimits);
    if Same > 0 then begin Res := VTrue; Exit(True); end;
    Inc(K);
  end;
  Result := True;
end;

{ 23.1.3.1 at }
function AP_At(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var Len: Int64; D: Double;
begin
  if not ToObj(Args) then Exit(False);
  if not LengthOfArrayLike(Args[0], Len) then Exit(False);
  if not ToIntInf(Arg(Args, Argc, 1), D) then Exit(False);
  if D < 0 then D := Len + D;
  if (D < 0) or (D >= Len) then begin Res := VUndefined; Exit(True); end;
  Result := GetIdx(Args[0], Trunc(D), Res);
end;

{ ---- mutators ---- }

{ 23.1.3.23 push }
{ push's TypeError past 2^53 - 1, out of AP_Push (its strings would give it an exception frame) }
function XPushTooLong(Argc: Integer; Len: Int64): Boolean; noinline;
begin
  Result := ThrowTypeError('Pushing ' + IntToStr(Argc) + ' elements on an array-like of length ' + IntToStr(Len) + ' is disallowed');
end;

function AP_Push(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var Len: Int64; I: Integer;
begin
  if FastArr(Args[0]) and ((ObjOf(Args[0])^.OFlags and 8) = 0) then
  begin
    { the growth reserved before it is made (#3655): for several values all of it at once, so a refusal leaves the
      array as it was }
    if (Argc > 1) and not EnsureElementsCapChecked(ObjOf(Args[0]), ArrayLen(ObjOf(Args[0])) + Argc) then Exit(False);
    for I := 1 to Argc do
      if not ArrayPushChecked(ObjOf(Args[0]), Args[I]) then Exit(False);
    Res := MkInt(ObjOf(Args[0])^.Elements^.Len);
    Exit(True);
  end;
  if not ToObj(Args) then Exit(False);
  if not LengthOfArrayLike(Args[0], Len) then Exit(False);
  if Len + Argc > MAX_SAFE then Exit(XPushTooLong(Argc, Len));
  for I := 1 to Argc do
  begin
    if not SetVS(Args[0], IdxKey(Len), Args[I], True) then Exit(False);
    Inc(Len);
  end;
  if not SetVS(Args[0], AtomLength, IdxVal(Len), True) then Exit(False);
  Res := IdxVal(Len);
  Result := True;
end;

{ 23.1.3.22 pop }
function AP_Pop(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var Len: Int64; E: PValueArray;
begin
  if FastArr(Args[0]) then
  begin
    E := ObjOf(Args[0])^.Elements;
    if E^.Len = 0 then begin Res := VUndefined; Exit(True); end;
    Res := E^.Data[E^.Len - 1];
    if Res = VHole then Res := VUndefined;
    ArraySetLength(ObjOf(Args[0]), E^.Len - 1);
    Exit(True);
  end;
  if not ToObj(Args) then Exit(False);
  if not LengthOfArrayLike(Args[0], Len) then Exit(False);
  if Len = 0 then
  begin
    if not SetVS(Args[0], AtomLength, MkInt(0), True) then Exit(False);
    Res := VUndefined;
    Exit(True);
  end;
  if not GetIdx(Args[0], Len - 1, Res) then Exit(False);
  PushRoot(Res);
  if not DelIdx(Args[0], Len - 1) or not SetVS(Args[0], AtomLength, IdxVal(Len - 1), True) then
  begin PopRoots(1); Exit(False); end;
  Res := RootAt(TempTop - 1);
  PopRoots(1);
  Result := True;
end;

{ moves Count properties From.. to To.. one at a time (Dir 1 ascending, -1 descending), the shared loop of shift,
  unshift, splice and copyWithin: HasProperty, then Set or DeletePropertyOrThrow. O is the caller's rooted slot
  (Args[0]): a getter or setter may collect, and a minor collection moves a young object }
function SparseMoveRange(var O: TValue; From, To_, Count: Int64; Dir: Integer; var Ok: Boolean): Boolean; forward;

function MoveRange(var O: TValue; From, To_, Count: Int64; Dir: Integer): Boolean;
var Has: Boolean; V: TValue;
begin
  if (Count > 4096) and SparseMoveRange(O, From, To_, Count, Dir, Result) then Exit;
  while Count > 0 do
  begin
    if not HasIdx(O, From, Has) then Exit(False);
    if Has then
    begin
      if not GetIdx(O, From, V) then Exit(False);
      if not SetIdx(O, To_, V) then Exit(False);
    end
    else if not DelIdx(O, To_) then Exit(False);
    Inc(From, Dir); Inc(To_, Dir);
    Dec(Count);
  end;
  Result := True;
end;

type
  TInt64Array = array of Int64;

{ S is the canonical string of an integer from 0 to 2^53 - 1, a key an array-like's moves may reach (an array
  index stops at 2^32 - 2, and HasIndexKeys covers only those) }
function IntKeyFromString(S: PStr; out Idx: Int64): Boolean;
var I, C: Integer;
begin
  Result := False;
  if (S = nil) or (S^.Len = 0) or (S^.Len > 16) or (S^.Hdr.Extra <> 0) then Exit;
  if (StrChars(S)[0] = '0') and (S^.Len > 1) then Exit;
  Idx := 0;
  for I := 0 to S^.Len - 1 do
  begin
    C := Ord(StrChars(S)[I]) - 48;
    if (C < 0) or (C > 9) then Exit;
    Idx := Idx * 10 + C;
  end;
  Result := Idx <= 9007199254740991;
end;

{ some key of S is such an integer now (HasIndexKeys stays set once one is deleted, and misses those past 2^32 - 2) }
function ShapeHasIndexKey(S: PShape): Boolean;
var I: Integer; Idx: Int64;
begin
  for I := 0 to S^.Count - 1 do
    if IntKeyFromString(S^.Keys[I], Idx) then Exit(True);
  Result := False;
end;

{ an object MoveRange may visit sparsely: a plain object or array whose prototypes are plain kinds without index
  keys or elements, so a step whose source and destination are both absent on it does nothing }
function SparseQualifies(P: PObj): Boolean;
var Q: TValue; QO: PObj; K: SizeInt;
begin
  Result := False;
  if not (P^.OKind in [okPlain, okArray]) then Exit;
  Q := P^.Shape^.Proto;
  while IsObject(Q) do
  begin
    QO := ObjOf(Q);
    if not (QO^.OKind in [okPlain, okArray, okFunction, okNative]) or ShapeHasIndexKey(QO^.Shape) then Exit;
    if QO^.Elements <> nil then
      for K := 0 to Int64(QO^.Elements^.Len) - 1 do
        if QO^.Elements^.Data[K] <> VHole then Exit;
    Q := QO^.Shape^.Proto;
  end;
  Result := True;
end;

{ the steps from MinStep on whose source or destination is an own index of P now, ascending (repeats adjacent) }
procedure CollectMoveSteps(P: PObj; From, To_, Count, MinStep: Int64; Dir: Integer; var Steps: TInt64Array;
  var N: Integer);
var E: PValueArray; S: PShape; I, J, Gap: Integer; Idx, T: Int64; K: SizeInt;

  procedure AddStep(Pos: Int64);
  var St: Int64;
  begin
    St := (Pos - From) * Dir;
    if (St >= MinStep) and (St < Count) then
    begin
      if N >= Length(Steps) then SetLength(Steps, N * 2 + 16);
      Steps[N] := St;
      Inc(N);
    end;
    St := (Pos - To_) * Dir;
    if (St >= MinStep) and (St < Count) then
    begin
      if N >= Length(Steps) then SetLength(Steps, N * 2 + 16);
      Steps[N] := St;
      Inc(N);
    end;
  end;

begin
  N := 0;
  E := P^.Elements;
  if E <> nil then
    for K := 0 to Int64(E^.Len) - 1 do
      if E^.Data[K] <> VHole then AddStep(K);
  S := P^.Shape;
  for I := 0 to S^.Count - 1 do
    if IntKeyFromString(S^.Keys[I], Idx) then AddStep(Idx);
  { ascending (a shell sort) }
  Gap := N div 2;
  while Gap > 0 do
  begin
    for I := Gap to N - 1 do
    begin
      T := Steps[I];
      J := I;
      while (J >= Gap) and (Steps[J - Gap] > T) do
      begin
        Steps[J] := Steps[J - Gap];
        Dec(J, Gap);
      end;
      Steps[J] := T;
    end;
    Gap := Gap div 2;
  end;
end;

{ index K of P is an own accessor property (its [[Get]] or [[Set]] runs user code) }
function OwnIndexIsAccessor(P: PObj; K: Int64): Boolean;
var Slot: Integer;
begin
  if not P^.Shape^.HasAccessors then Exit(False);
  if (P^.Elements <> nil) and (K < P^.Elements^.Len) and (P^.Elements^.Data[K] <> VHole) then Exit(False);
  Slot := ShapeLookup(P^.Shape, IdxKey(K));
  Result := (Slot >= 0) and ((P^.Shape^.PFlags[Slot] and pfAccessor) <> 0);
end;

{ MoveRange on an object that qualifies (SparseQualifies): only the steps whose source or destination is present
  run, in the same order. Before a step, its source or destination is present exactly when it was before the
  earlier steps: they write and delete only their own destinations, never a later step's source or destination.
  A step through an own accessor may run user code that changes the object or its prototypes, so after one the
  steps are collected again, or the rest run one at a time when the object no longer qualifies. False when O
  does not qualify; Ok then MoveRange's result }
function SparseMoveRange(var O: TValue; From, To_, Count: Int64; Dir: Integer; var Ok: Boolean): Boolean;
var Steps: TInt64Array; N, I: Integer; St, K: Int64; V: TValue; Has, Acc: Boolean;
begin
  Result := False;
  if not IsObject(O) or not SparseQualifies(ObjOf(O)) then Exit;
  Result := True;
  Ok := False;
  CollectMoveSteps(ObjOf(O), From, To_, Count, 0, Dir, Steps, N);
  I := 0;
  while I < N do
  begin
    if (I > 0) and (Steps[I] = Steps[I - 1]) then begin Inc(I); Continue; end;
    St := Steps[I];
    K := St * Dir;
    Acc := OwnIndexIsAccessor(ObjOf(O), From + K) or OwnIndexIsAccessor(ObjOf(O), To_ + K);
    if not HasIdx(O, From + K, Has) then Exit;
    if Has then
    begin
      if not GetIdx(O, From + K, V) then Exit;
      if not SetIdx(O, To_ + K, V) then Exit;
    end
    else if not DelIdx(O, To_ + K) then Exit;
    if Acc then
    begin
      if not SparseQualifies(ObjOf(O)) then
      begin
        Ok := MoveRange(O, From + K + Dir, To_ + K + Dir, Count - St - 1, Dir);
        Exit;
      end;
      CollectMoveSteps(ObjOf(O), From, To_, Count, St + 1, Dir, Steps, N);
      I := 0;
      Continue;
    end;
    Inc(I);
  end;
  Ok := True;
end;

{ 23.1.3.27 shift }
function AP_Shift(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var Len: Int64; E: PValueArray;
begin
  if FastArr(Args[0]) then
  begin
    E := ObjOf(Args[0])^.Elements;
    if E^.Len = 0 then begin Res := VUndefined; Exit(True); end;
    Res := E^.Data[0];
    if Res = VHole then Res := VUndefined;
    Move(E^.Data[1], E^.Data[0], (E^.Len - 1) * SizeOf(TValue));
    ArraySetLength(ObjOf(Args[0]), E^.Len - 1);
    Exit(True);
  end;
  if not ToObj(Args) then Exit(False);
  if not LengthOfArrayLike(Args[0], Len) then Exit(False);
  if Len = 0 then
  begin
    if not SetVS(Args[0], AtomLength, MkInt(0), True) then Exit(False);
    Res := VUndefined;
    Exit(True);
  end;
  if not GetIdx(Args[0], 0, Res) then Exit(False);
  PushRoot(Res);
  if not MoveRange(Args[0], 1, 0, Len - 1, 1) or not DelIdx(Args[0], Len - 1) or
     not SetVS(Args[0], AtomLength, IdxVal(Len - 1), True) then begin PopRoots(1); Exit(False); end;
  Res := RootAt(TempTop - 1);
  PopRoots(1);
  Result := True;
end;

{ 23.1.3.34 unshift }
function AP_Unshift(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var Len: Int64; I: Integer; E: PValueArray;
begin
  if FastArr(Args[0]) and ((ObjOf(Args[0])^.OFlags and 8) = 0) then
  begin
    Len := ObjOf(Args[0])^.Elements^.Len;
    if Len + Argc > 64 * 1024 * 1024 then
      Exit(ThrowError('RangeError', 'Array length beyond the engine''s dense arrays (no sparse arrays yet)'));
    if Argc > 0 then
    begin
      if not EnsureElementsCapChecked(ObjOf(Args[0]), Len + Argc) then Exit(False);
      E := ObjOf(Args[0])^.Elements;
      Move(E^.Data[0], E^.Data[Argc], Len * SizeOf(TValue));
      for I := 0 to Argc - 1 do E^.Data[I] := VHole;
      E^.Len := Len + Argc;
      for I := 0 to Argc - 1 do ValueArrayStore(E, I, Args[I + 1]);
    end;
    Res := IdxVal(Len + Argc);
    Exit(True);
  end;
  if not ToObj(Args) then Exit(False);
  if not LengthOfArrayLike(Args[0], Len) then Exit(False);
  if Argc > 0 then
  begin
    if Len + Argc > MAX_SAFE then Exit(ThrowTypeError('Unshift of ' + IntToStr(Argc) + ' elements on an array-like of length ' + IntToStr(Len) + ' is disallowed'));
    if not MoveRange(Args[0], Len - 1, Len + Argc - 1, Len, -1) then Exit(False);
    for I := 0 to Argc - 1 do
      if not SetIdx(Args[0], I, Args[I + 1]) then Exit(False);
  end;
  if not SetVS(Args[0], AtomLength, IdxVal(Len + Argc), True) then Exit(False);
  Res := IdxVal(Len + Argc);
  Result := True;
end;

{ 23.1.3.28 slice }
function AP_Slice(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var Len, K, Fin, N: Int64; Has: Boolean; V, A: TValue; Base: Integer;
begin
  if not ToObj(Args) then Exit(False);
  if not LengthOfArrayLike(Args[0], Len) then Exit(False);
  if not RelIdx(Arg(Args, Argc, 1), Len, 0, K) then Exit(False);
  if not RelIdx(Arg(Args, Argc, 2), Len, Len, Fin) then Exit(False);
  if not ArraySpeciesCreate(Args[0], Max(Fin - K, 0), A) then Exit(False);
  { no user code runs from here: a plain array into a fresh one is a copy of the elements (holes stay holes) }
  if FastArr(Args[0]) and FastArr(A) and (ObjOf(A)^.Elements^.Len = Max(Fin - K, 0)) and
     (Fin <= ObjOf(Args[0])^.Elements^.Len) then
  begin
    if Fin > K then
    begin
      Move(ObjOf(Args[0])^.Elements^.Data[K], ObjOf(A)^.Elements^.Data[0], (Fin - K) * SizeOf(TValue));
      WriteBarrierAll(ObjOf(A)^.Elements);
    end;
    Res := A;
    Exit(True);
  end;
  Base := TempTop;
  PushRoot(A);
  N := 0;
  while K < Fin do
  begin
    if not HasIdx(Args[0], K, Has) then begin PopRoots(1); Exit(False); end;
    if Has then
    begin
      if not GetIdx(Args[0], K, V) then begin PopRoots(1); Exit(False); end;
      if not CreateIdx(RootAt(Base), N, V) then begin PopRoots(1); Exit(False); end;
    end;
    Inc(K); Inc(N);
  end;
  if not SetLen(RootAt(Base), N) then begin PopRoots(1); Exit(False); end;
  Res := RootAt(Base);
  PopRoots(1);
  Result := True;
end;

{ 23.1.3.31 splice }
function AP_Splice(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var Len, Start, Skip, ItemCount: Int64; K: Int64; KI: SizeInt; D: Double; Has: Boolean; V, A: TValue; Base, I: Integer; E: PValueArray;
begin
  if not ToObj(Args) then Exit(False);
  if not LengthOfArrayLike(Args[0], Len) then Exit(False);
  if not RelIdx(Arg(Args, Argc, 1), Len, 0, Start) then Exit(False);
  ItemCount := Max(Argc - 2, 0);
  if Argc = 0 then Skip := 0
  else if Argc = 1 then Skip := Len - Start
  else
  begin
    if not ToIntInf(Args[2], D) then Exit(False);
    D := Min(Max(D, 0.0), Double(Len - Start));
    Skip := Trunc(D);
  end;
  if Len + ItemCount - Skip > MAX_SAFE then Exit(ThrowTypeError('Splice result exceeds the maximum array-like length'));
  if not ArraySpeciesCreate(Args[0], Skip, A) then Exit(False);
  { a plain array spliced into a fresh result: moves of the elements (no user code can run) }
  if FastArr(Args[0]) and ((ObjOf(Args[0])^.OFlags and 8) = 0) and FastArr(A) and
     (ObjOf(A)^.Elements^.Len = Skip) and (Len = ObjOf(Args[0])^.Elements^.Len) and
     (Len - Skip + ItemCount <= 64 * 1024 * 1024) then
  begin
    PushRoot(A);
    if Skip > 0 then
    begin
      Move(ObjOf(Args[0])^.Elements^.Data[Start], ObjOf(RootAt(TempTop - 1))^.Elements^.Data[0], Skip * SizeOf(TValue));
      WriteBarrierAll(ObjOf(RootAt(TempTop - 1))^.Elements);
    end;
    { the target's growth refused before it is made, with the target as it was (#3655) }
    if (ItemCount > Skip) and not EnsureElementsCapChecked(ObjOf(Args[0]), Len - Skip + ItemCount) then
    begin
      PopRoots(1);
      Exit(False);
    end;
    E := ObjOf(Args[0])^.Elements;
    if (ItemCount <> Skip) and (Len - Start - Skip > 0) then
      Move(E^.Data[Start + Skip], E^.Data[Start + ItemCount], (Len - Start - Skip) * SizeOf(TValue));
    E^.Len := Len - Skip + ItemCount;
    for I := 0 to ItemCount - 1 do ValueArrayStore(E, Start + I, Args[3 + I]);
    for KI := E^.Len to Len - 1 do E^.Data[KI] := VUndefined;   { the vacated tail: no stale references }
    Res := RootAt(TempTop - 1);
    PopRoots(1);
    Exit(True);
  end;
  Base := TempTop;
  PushRoot(A);
  { (a while loop: K counts to Skip, an Int64 a 32-bit target's for counter cannot hold) }
  K := 0;
  while K < Skip do
  begin
    if not HasIdx(Args[0], Start + K, Has) then begin PopRoots(1); Exit(False); end;
    if Has then
    begin
      if not GetIdx(Args[0], Start + K, V) then begin PopRoots(1); Exit(False); end;
      if not CreateIdx(RootAt(Base), K, V) then begin PopRoots(1); Exit(False); end;
    end;
    Inc(K);
  end;
  if not SetLen(RootAt(Base), Skip) then begin PopRoots(1); Exit(False); end;
  if ItemCount < Skip then
  begin
    if not MoveRange(Args[0], Start + Skip, Start + ItemCount, Len - Skip - Start, 1) then begin PopRoots(1); Exit(False); end;
    K := Len;
    while K > Len - Skip + ItemCount do
    begin
      if not DelIdx(Args[0], K - 1) then begin PopRoots(1); Exit(False); end;
      Dec(K);
    end;
  end
  else if ItemCount > Skip then
  begin
    if not MoveRange(Args[0], Len - 1, Len - 1 - Skip + ItemCount, Len - Skip - Start, -1) then begin PopRoots(1); Exit(False); end;
  end;
  for I := 0 to ItemCount - 1 do
    if not SetIdx(Args[0], Start + I, Args[3 + I]) then begin PopRoots(1); Exit(False); end;
  if not SetVS(Args[0], AtomLength, IdxVal(Len - Skip + ItemCount), True) then begin PopRoots(1); Exit(False); end;
  Res := RootAt(Base);
  PopRoots(1);
  Result := True;
end;

{ 23.1.3.26 reverse }
function AP_Reverse(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var Len, Lower, Upper: Int64; LE, UE: Boolean; LV, UV: TValue; Base: Integer;
begin
  if not ToObj(Args) then Exit(False);
  if not LengthOfArrayLike(Args[0], Len) then Exit(False);
  Base := TempTop;
  PushRoot(VUndefined); PushRoot(VUndefined);
  Lower := 0;
  while Lower <> Len div 2 do
  begin
    Upper := Len - Lower - 1;
    if not HasIdx(Args[0], Lower, LE) then begin PopRoots(2); Exit(False); end;
    if LE then
    begin
      if not GetIdx(Args[0], Lower, LV) then begin PopRoots(2); Exit(False); end;
      TempRoots[Base] := LV;
    end;
    if not HasIdx(Args[0], Upper, UE) then begin PopRoots(2); Exit(False); end;
    if UE then
    begin
      if not GetIdx(Args[0], Upper, UV) then begin PopRoots(2); Exit(False); end;
      TempRoots[Base + 1] := UV;
    end;
    if LE and UE then
    begin
      if not SetIdx(Args[0], Lower, RootAt(Base + 1)) or not SetIdx(Args[0], Upper, RootAt(Base)) then begin PopRoots(2); Exit(False); end;
    end
    else if UE then
    begin
      if not SetIdx(Args[0], Lower, RootAt(Base + 1)) or not DelIdx(Args[0], Upper) then begin PopRoots(2); Exit(False); end;
    end
    else if LE then
    begin
      if not DelIdx(Args[0], Lower) or not SetIdx(Args[0], Upper, RootAt(Base)) then begin PopRoots(2); Exit(False); end;
    end;
    Inc(Lower);
  end;
  PopRoots(2);
  Res := Args[0];
  Result := True;
end;

{ 23.1.3.7 fill }
function AP_Fill(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var Len, K, Fin: Int64;
begin
  if not ToObj(Args) then Exit(False);
  if not LengthOfArrayLike(Args[0], Len) then Exit(False);
  if not RelIdx(Arg(Args, Argc, 2), Len, 0, K) then Exit(False);
  if not RelIdx(Arg(Args, Argc, 3), Len, Len, Fin) then Exit(False);
  while K < Fin do
  begin
    { a length up to 2^53 - 1: each index is a step a deadline or an instruction limit ends }
    if not PollInterrupt then Exit(False);
    if FastArr(Args[0]) and (K < ObjOf(Args[0])^.Elements^.Len) then
      ValueArrayStore(ObjOf(Args[0])^.Elements, K, Arg(Args, Argc, 1))
    else if not SetIdx(Args[0], K, Arg(Args, Argc, 1)) then Exit(False);
    Inc(K);
  end;
  Res := Args[0];
  Result := True;
end;

{ 23.1.3.4 copyWithin }
function AP_CopyWithin(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var Len, To_, From, Fin, Count: Int64;
begin
  if not ToObj(Args) then Exit(False);
  if not LengthOfArrayLike(Args[0], Len) then Exit(False);
  if not RelIdx(Arg(Args, Argc, 1), Len, 0, To_) then Exit(False);
  if not RelIdx(Arg(Args, Argc, 2), Len, 0, From) then Exit(False);
  if not RelIdx(Arg(Args, Argc, 3), Len, Len, Fin) then Exit(False);
  Count := Min(Fin - From, Len - To_);
  if Count > 0 then
  begin
    if (From < To_) and (To_ < From + Count) then
    begin
      if not MoveRange(Args[0], From + Count - 1, To_ + Count - 1, Count, -1) then Exit(False);
    end
    else if not MoveRange(Args[0], From, To_, Count, 1) then Exit(False);
  end;
  Res := Args[0];
  Result := True;
end;

{ ---- concat, flat ---- }

{ 23.1.3.2.1 IsConcatSpreadable }
function IsConcatSpreadable(V: TValue; var R: Boolean): Boolean;
var S: TValue;
begin
  R := False;
  if not IsObject(V) then Exit(True);
  PushRoot(V);
  if not GetElemV(V, SymIsConcatSpreadable, S) then begin PopRoots(1); Exit(False); end;
  V := RootAt(TempTop - 1);
  PopRoots(1);
  if S <> VUndefined then begin R := ToBool(S); Exit(True); end;
  Result := IsArrayV(V, R);
end;

{ 23.1.3.2 concat }
function AP_Concat(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var A, V: TValue; N, Len, K: Int64; I, Base: Integer; Spread, Has: Boolean;
begin
  if not ToObj(Args) then Exit(False);
  if not ArraySpeciesCreate(Args[0], 0, A) then Exit(False);
  Base := TempTop;
  PushRoot(A);
  N := 0;
  for I := 0 to Argc do
  begin
    if not IsConcatSpreadable(Args[I], Spread) then begin PopRoots(1); Exit(False); end;
    if Spread then
    begin
      if not LengthOfArrayLike(Args[I], Len) then begin PopRoots(1); Exit(False); end;
      if N + Len > MAX_SAFE then begin PopRoots(1); Exit(ThrowTypeError('Concat result exceeds the maximum array-like length')); end;
      { a plain array onto the end of a plain result: append its elements (holes stay holes). The result grows by
        as much as the arguments hold with no safe point between them, so each growth is reserved first }
      if FastArr(Args[I]) and FastArr(RootAt(Base)) and (ObjOf(RootAt(Base))^.Elements^.Len = N) and
         (N + Len <= 64 * 1024 * 1024) then
      begin
        if not EnsureElementsCapReserved(ObjOf(RootAt(Base)), N + Len) then
        begin
          PopRoots(1);
          Exit(ThrowMemoryLimit);
        end;
        if Len > 0 then
          Move(ObjOf(Args[I])^.Elements^.Data[0], ObjOf(RootAt(Base))^.Elements^.Data[N], Len * SizeOf(TValue));
        ObjOf(RootAt(Base))^.Elements^.Len := N + Len;
        WriteBarrierAll(ObjOf(RootAt(Base))^.Elements);
        Inc(N, Len);
        Continue;
      end;
      K := 0;
      while K < Len do
      begin
        if not HasIdx(Args[I], K, Has) then begin PopRoots(1); Exit(False); end;
        if Has then
        begin
          if not GetIdx(Args[I], K, V) then begin PopRoots(1); Exit(False); end;
          if not CreateIdx(RootAt(Base), N, V) then begin PopRoots(1); Exit(False); end;
        end;
        Inc(N); Inc(K);
      end;
    end
    else
    begin
      if N >= MAX_SAFE then begin PopRoots(1); Exit(ThrowTypeError('Concat result exceeds the maximum array-like length')); end;
      if not CreateIdx(RootAt(Base), N, Args[I]) then begin PopRoots(1); Exit(False); end;
      Inc(N);
    end;
  end;
  if not SetLen(RootAt(Base), N) then begin PopRoots(1); Exit(False); end;
  Res := RootAt(Base);
  PopRoots(1);
  Result := True;
end;

{ 23.1.3.13.1 FlattenIntoArray: the array rooted at SourceRoot into F's target, from F.TargetIdx on. Each level roots
  its array right above the one it is in, so SourceRoot says how deep the level is; what every level shares is in F,
  which keeps a level's stack frame small }
type
  TFlatten = record
    Target: Integer;       { the root index of the target array }
    FirstSource: Integer;  { the root index of the array flattened at level 0 }
    Mapper: Integer;       { the root index of flatMap's mapper, its this value one below; -1 for flat }
    Depth: Double;
    TargetIdx: Int64;
    CallArgs: array[0..2] of TValue;
  end;

function FlattenInto(var F: TFlatten; SourceRoot: Integer; SourceLen: Int64): Boolean;
var SI, ELen: Int64; Has, IsArr: Boolean; V: TValue;
  LevelRoot: Integer;
  {$IFDEF GOCCIA_HIDDEN_CALL_STACK}SavedNesting: Integer; Ok: Boolean;{$ENDIF}
begin
  SI := 0;
  while SI < SourceLen do
  begin
    if not HasIdx(RootAt(SourceRoot), SI, Has) then Exit(False);
    if Has then
    begin
      if not GetIdx(RootAt(SourceRoot), SI, V) then Exit(False);
      if (F.Mapper >= 0) and (SourceRoot = F.FirstSource) then
      begin
        F.CallArgs[0] := V; F.CallArgs[1] := IdxVal(SI); F.CallArgs[2] := RootAt(SourceRoot);
        if not CallValue(RootAt(F.Mapper), RootAt(F.Mapper - 1), @F.CallArgs[0], 3, V) then Exit(False);
      end;
      IsArr := False;
      if SourceRoot - F.FirstSource < F.Depth then
        if not IsArrayV(V, IsArr) then Exit(False);
      if IsArr then
      begin
        { check the native stack every 16 levels (~2 KiB against the 512 KiB margin), keeping shallow flat() free of
          the noinline NativeStackLow call while catching deep or cyclic arrays well before the stack ends }
        if ((SourceRoot - F.FirstSource) and 15 = 15) and (NativeStackLow or (TempTop >= TEMP_ROOTS_MAX - 64)) then
          Exit(ThrowError('RangeError', 'Maximum call stack size exceeded'));
        {$IFDEF GOCCIA_HIDDEN_CALL_STACK}
        SavedNesting := FlattenNesting;
        if SavedNesting >= FLATTEN_NESTING_MAX then
          Exit(ThrowError('RangeError', 'Maximum call stack size exceeded'));
        LevelRoot := TempTop;
        PushRoot(V);
        FlattenNesting := SavedNesting + 1;
        Ok := LengthOfArrayLike(V, ELen) and FlattenInto(F, LevelRoot, ELen);
        FlattenNesting := SavedNesting;
        PopRoots(1);
        if not Ok then Exit(False);
        {$ELSE}
        LevelRoot := TempTop;
        PushRoot(V);
        if not LengthOfArrayLike(V, ELen) or not FlattenInto(F, LevelRoot, ELen) then
        begin
          PopRoots(1);
          Exit(False);
        end;
        PopRoots(1);
        {$ENDIF}
      end
      else
      begin
        if F.TargetIdx >= MAX_SAFE then Exit(ThrowTypeError('Flattened array exceeds the maximum array-like length'));
        if not CreateIdx(RootAt(F.Target), F.TargetIdx, V) then Exit(False);
        Inc(F.TargetIdx);
      end;
    end;
    Inc(SI);
  end;
  Result := True;
end;

{ 23.1.3.13 flat }
function AP_Flat(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var Len: Int64; D: Double; A: TValue; F: TFlatten;
begin
  if not ToObj(Args) then Exit(False);
  if not LengthOfArrayLike(Args[0], Len) then Exit(False);
  D := 1;
  if Arg(Args, Argc, 1) <> VUndefined then
  begin
    if not ToIntInf(Args[1], D) then Exit(False);
    if D < 0 then D := 0;
  end;
  if not ArraySpeciesCreate(Args[0], 0, A) then Exit(False);
  F.Target := TempTop; F.FirstSource := TempTop + 1; F.Mapper := -1; F.Depth := D; F.TargetIdx := 0;
  PushRoot(A); PushRoot(Args[0]);
  if not FlattenInto(F, F.FirstSource, Len) then begin PopRoots(2); Exit(False); end;
  Res := RootAt(F.Target);
  PopRoots(2);
  Result := True;
end;

{ 23.1.3.14 flatMap }
function AP_FlatMap(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var Len: Int64; A: TValue; F: TFlatten;
begin
  if not ToObj(Args) then Exit(False);
  if not LengthOfArrayLike(Args[0], Len) then Exit(False);
  if not IsCallable(Arg(Args, Argc, 1)) then Exit(ThrowTypeError('flatMap mapper is not a function'));
  if not ArraySpeciesCreate(Args[0], 0, A) then Exit(False);
  F.Mapper := TempTop + 1; F.Target := TempTop + 2; F.FirstSource := TempTop + 3; F.Depth := 1; F.TargetIdx := 0;
  PushRoot(Arg(Args, Argc, 2)); PushRoot(Args[1]); PushRoot(A); PushRoot(Args[0]);
  if not FlattenInto(F, F.FirstSource, Len) then begin PopRoots(4); Exit(False); end;
  Res := RootAt(F.Target);
  PopRoots(4);
  Result := True;
end;

{ ---- join, toString, toLocaleString ---- }

{ JoinStack's search. Up to JOIN_SCAN_DEPTH arrays are compared one by one; a deeper nest has JoinIndex, which stays
  until the nest is back at JOIN_KEEP_DEPTH, so many arrays side by side at the limit do not build it each. It is an array
  of ints: the minor collection count it was built at, its slot count - 1, then slots that hold a position in
  JoinStack + 1, or 0, open addressing by the array's address. Only a minor collection moves an array: it leaves the
  index stale, the search then compares again, and the next push builds the index anew. The arrays leave in the
  opposite order they came in, so a slot is simply cleared: no later one was placed past it }
const
  JOIN_SCAN_DEPTH = 16;
  JOIN_KEEP_DEPTH = 8;
  JIX_EPOCH = 0; JIX_MASK = 1; JIX_SLOTS = 2;

{ noinline: GCMinorCount is another unit's threadvar }
function JoinIndexCurrent: Boolean; noinline;
begin
  Result := (JoinIndex <> VUndefined) and
    (PValueArray(PtrOf(JoinIndex))^.Data[JIX_EPOCH] = MkInt(Int32(GCMinorCount)));
end;

{ the slot that holds O's position, or the free one where it goes }
function JoinIndexSlot(Ix, E: PValueArray; O: TValue): Integer;
var Mask: UInt32; S: Integer;
begin
  Mask := UInt32(IntOf(Ix^.Data[JIX_MASK]));
  Result := Integer(UInt32((QWord(PtrUInt(PtrOf(O))) shr 3) * QWord($9E3779B97F4A7C15) shr 32) and Mask);
  while True do
  begin
    S := IntOf(Ix^.Data[JIX_SLOTS + Result]);
    if (S = 0) or (E^.Data[S - 1] = O) then Break;
    Result := Integer(UInt32(Result + 1) and Mask);
  end;
  Inc(Result, JIX_SLOTS);
end;

function JoinIndexHolds(E: PValueArray; O: TValue): Boolean; noinline;
var Ix: PValueArray;
begin
  Ix := PValueArray(PtrOf(JoinIndex));
  Result := Ix^.Data[JoinIndexSlot(Ix, E, O)] <> MkInt(0);
end;

function OnJoinStack(O: TValue): Boolean;
var I: Integer; E: PValueArray;
begin
  E := ObjOf(JoinStack)^.Elements;
  if (E^.Len > JOIN_SCAN_DEPTH) and JoinIndexCurrent then Exit(JoinIndexHolds(E, O));
  for I := 0 to E^.Len - 1 do
    if E^.Data[I] = O then Exit(True);
  Result := False;
end;

{ the array just pushed on a JoinStack deeper than JOIN_KEEP_DEPTH enters the index, which is built beyond
  JOIN_SCAN_DEPTH when it is missing, stale or half full, and dropped before when it is stale. Collects }
procedure JoinIndexPush; noinline;
var E, Ix: PValueArray; I, First, Slots: Integer;
begin
  E := ObjOf(JoinStack)^.Elements;
  First := E^.Len - 1;
  if (First < JOIN_SCAN_DEPTH) and not JoinIndexCurrent then
  begin
    JoinIndex := VUndefined;
    Exit;
  end;
  if not JoinIndexCurrent or (E^.Len * 2 > IntOf(PValueArray(PtrOf(JoinIndex))^.Data[JIX_MASK])) then
  begin
    First := 0;
    Slots := JOIN_SCAN_DEPTH * 8;
    if JoinIndex <> VUndefined then Slots := IntOf(PValueArray(PtrOf(JoinIndex))^.Data[JIX_MASK]) + 1;
    if (JoinIndex = VUndefined) or (E^.Len * 2 >= Slots) then
    begin
      while Slots < E^.Len * 4 do Slots := Slots * 2;
      Ix := NewValueArray(JIX_SLOTS + Slots);
      Ix^.Len := JIX_SLOTS + Slots;
      JoinIndex := MkPtr(Ix);
      E := ObjOf(JoinStack)^.Elements;
    end;
    Ix := PValueArray(PtrOf(JoinIndex));
    Ix^.Data[JIX_EPOCH] := MkInt(Int32(GCMinorCount));
    Ix^.Data[JIX_MASK] := MkInt(Slots - 1);
    for I := JIX_SLOTS to JIX_SLOTS + Slots - 1 do Ix^.Data[I] := MkInt(0);
  end;
  Ix := PValueArray(PtrOf(JoinIndex));
  for I := First to E^.Len - 1 do Ix^.Data[JoinIndexSlot(Ix, E, E^.Data[I])] := MkInt(I + 1);
end;

{ the innermost array leaves the index before it leaves JoinStack; the index goes at JOIN_KEEP_DEPTH }
procedure JoinIndexPop(E: PValueArray); noinline;
var Ix: PValueArray;
begin
  if E^.Len = JOIN_KEEP_DEPTH + 1 then JoinIndex := VUndefined
  else if JoinIndexCurrent then
  begin
    Ix := PValueArray(PtrOf(JoinIndex));
    Ix^.Data[JoinIndexSlot(Ix, E, E^.Data[E^.Len - 1])] := MkInt(0);
  end;
end;

procedure JoinStackPop;
var E: PValueArray;
begin
  E := ObjOf(JoinStack)^.Elements;
  if E^.Len = 0 then Exit;
  if E^.Len > JOIN_KEEP_DEPTH then JoinIndexPop(E);
  Dec(E^.Len);
  E^.Data[E^.Len] := VUndefined;
end;

{ 23.1.3.18 join and 23.1.3.32 toLocaleString (Locale: each element's toLocaleString(locales, options), ECMA-402
  19.5.1), with a cycle joined as the empty string }
function JoinVia(Args: TArgs; Argc: Integer; var Res: TValue; Locale: Boolean): Boolean;
var Len, K: Int64; Sep, SV, V, F: TValue; B: UnicodeString; Used: Integer; LA: array[0..1] of TValue; Base: Integer;
  Charge: THeapExternalCharge;
  function Add(S: PStr): Boolean;
  var NewLen, Need: Integer; Ok: Boolean;
  begin
    if Int64(Used) + S^.Len > MAX_STRING_LENGTH then Exit(ThrowError('RangeError', 'Invalid string length'));
    Result := True;
    if Used + S^.Len > Length(B) then
    begin
      { B is outside the heap: its growth is charged against the memory limit, after a collection when twice B does
        not fit (S rooted meanwhile); then half the growth, and half again, down to what this string needs, so B
        still grows by a good part of the room left and the next strings do not all collect }
      Need := Used + S^.Len + 16;
      NewLen := Max(Length(B) * 2, Need);
      PushRoot(MkPtr(S));
      Ok := Charge.TryGrow(Int64(NewLen - Length(B)) * SizeOf(WideChar));
      while not Ok and (NewLen > Need) do
      begin
        NewLen := Max(Length(B) + (NewLen - Length(B)) div 2, Need);
        Ok := Charge.TryGrow(Int64(NewLen - Length(B)) * SizeOf(WideChar), False);
      end;
      S := StrOf(RootAt(TempTop - 1));
      PopRoots(1);
      if not Ok then
      begin
        B := '';
        Charge.Clear;
        Exit(ThrowMemoryLimit);
      end;
      SetLength(B, NewLen);
    end;
    if S^.Len > 0 then Move(StrChars(S)[0], B[Used + 1], S^.Len * SizeOf(WideChar));
    Inc(Used, S^.Len);
  end;
begin
  if not ToObj(Args) then Exit(False);
  if not LengthOfArrayLike(Args[0], Len) then Exit(False);
  Base := TempTop;
  if Locale then Sep := StrFromUnicode(',')
  else if Arg(Args, Argc, 1) = VUndefined then Sep := StrFromUnicode(',')
  else if not ToStringV(Args[1], Sep) then Exit(False);
  if OnJoinStack(Args[0]) then begin Res := StrFromUnicode(''); Exit(True); end;
  PushRoot(Sep);
  ArrayPush(ObjOf(JoinStack), Args[0]);
  if ObjOf(JoinStack)^.Elements^.Len > JOIN_KEEP_DEPTH then JoinIndexPush;
  B := '';
  Used := 0;
  Charge := Default(THeapExternalCharge);
  K := 0;
  Result := False;
  while K < Len do
  begin
    if (K > 0) and not Add(StrOf(RootAt(Base))) then Break;
    if not GetIdx(Args[0], K, V) then Break;
    if not IsNullish(V) then
    begin
      if Locale then
      begin
        PushRoot(V);
        if not GetV(V, AtomOf('toLocaleString'), F) then begin PopRoots(1); Break; end;
        V := RootAt(TempTop - 1);
        PopRoots(1);
        if not IsCallable(F) then begin ThrowTypeError('toLocaleString is not a function'); Break; end;
        { ECMA-402 19.5.1: locales and options pass through to each element }
        LA[0] := Arg(Args, Argc, 1); LA[1] := Arg(Args, Argc, 2);
        if not CallValue(F, V, @LA[0], 2, V) then Break;
      end;
      if not ToStringV(V, SV) then Break;
      if not Add(StrOf(SV)) then Break;
    end;
    Inc(K);
  end;
  if K >= Len then Result := True;
  JoinStackPop;
  PopRoots(1);
  if Result then
  begin
    SetLength(B, Used);
    { the result is a heap string as long as B: refused before it is made when it does not fit }
    if HeapReserve(StringBytes(Used)) then Res := StrFromUnicode(B)
    else
    begin
      B := '';
      Charge.Clear;
      Result := ThrowMemoryLimit;
    end;
  end;
  Charge.Clear;
end;

function AP_Join(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := JoinVia(Args, Argc, Res, False); end;
function AP_ToLocaleString(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := JoinVia(Args, Argc, Res, True); end;

{ 23.1.3.36 toString }
function AP_ToString(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var F: TValue;
begin
  if not ToObj(Args) then Exit(False);
  if not GetV(Args[0], AtomOf('join'), F) then Exit(False);
  if not IsCallable(F) then F := ObjProtoToStringFn;
  Result := CallValue(F, Args[0], nil, 0, Res);
end;

{ ---- sort ---- }

threadvar
  SortFn: TValue;

{ 23.1.3.30.2 SortCompare: Less when x sorts before y (a stable sort keeps equal ones in order) }
function SortLessThan(X, Y: TValue; var Less: Boolean): Boolean;
var CB: array[0..1] of TValue; R, SX, SY: TValue; D: Double; Cmp: Integer;
begin
  Less := False;
  if X = VUndefined then Exit(True);
  if Y = VUndefined then begin Less := True; Exit(True); end;
  if SortFn <> VUndefined then
  begin
    CB[0] := X; CB[1] := Y;
    if not CallValue(SortFn, VUndefined, @CB[0], 2, R) then Exit(False);
    if IsInt(R) then Less := IntOf(R) < 0
    else
    begin
      if not ToNumberV(R, D) then Exit(False);
      Less := D < 0;
    end;
    Exit(True);
  end;
  if IsInt(X) and IsInt(Y) and (IntOf(X) >= 0) and (IntOf(Y) >= 0) and
     ((IntOf(X) < 10) = (IntOf(Y) < 10)) and (IntOf(X) < 10) then
  begin
    Less := IntOf(X) < IntOf(Y);
    Exit(True);
  end;
  PushRoot(Y);
  if not ToStringV(X, SX) then begin PopRoots(1); Exit(False); end;
  PushRoot(SX);
  if not ToStringV(RootAt(TempTop - 2), SY) then begin PopRoots(2); Exit(False); end;
  SX := RootAt(TempTop - 1);
  PopRoots(2);
  if not TryStrCompare(StrOf(SX), StrOf(SY), Cmp) then Exit(PollDeadlineLimits);
  Less := Cmp < 0;
  Result := True;
end;

{ 23.1.3.30.1 SortIndexedProperties: the values (holes skipped when SkipHoles) into a new array at root Base,
  sorted by a stable bottom-up merge sort through a scratch array }
function SortIndexed(O: TValue; Len: Int64; SkipHoles: Boolean; Base: Integer): Boolean;
var K: Int64; N, W, I, L, M, LEnd, MEnd, J: Integer; Has, Less: Boolean; V: TValue; Src, Dst: PValueArray; T: TValue;
begin
  PushRoot(O);
  TempRoots[Base] := MkPtr(NewArray(0, Min(Len, 1024)));
  K := 0;
  while K < Len do
  begin
    Has := True;
    if SkipHoles then
      if not HasIdx(RootAt(TempTop - 1), K, Has) then begin PopRoots(1); Exit(False); end;
    if Has then
    begin
      if not GetIdx(RootAt(TempTop - 1), K, V) then begin PopRoots(1); Exit(False); end;
      if not ArrayPushChecked(ObjOf(RootAt(Base)), V) then begin PopRoots(1); Exit(False); end;
    end;
    Inc(K);
  end;
  PopRoots(1);
  N := ObjOf(RootAt(Base))^.Elements^.Len;
  if not ReserveArrayCopy(N) then Exit(False);
  TempRoots[Base + 1] := MkPtr(NewArray(N, N));
  W := 1;
  while W < N do
  begin
    I := 0;
    while I < N do
    begin
      { the runs [L, LEnd) and [M, MEnd) into Dst from J }
      L := I;
      LEnd := Min(Int64(I) + W, N);
      M := LEnd;
      MEnd := Min(Int64(M) + W, N);
      J := I;
      while (L < LEnd) and (M < MEnd) do
      begin
        Src := ObjOf(RootAt(Base))^.Elements;
        if not SortLessThan(Src^.Data[M], Src^.Data[L], Less) then Exit(False);
        Src := ObjOf(RootAt(Base))^.Elements;   { the comparison may have collected }
        if Less then begin V := Src^.Data[M]; Inc(M); end
        else begin V := Src^.Data[L]; Inc(L); end;
        ValueArrayStore(ObjOf(RootAt(Base + 1))^.Elements, J, V);
        Inc(J);
      end;
      Src := ObjOf(RootAt(Base))^.Elements;
      Dst := ObjOf(RootAt(Base + 1))^.Elements;
      while L < LEnd do begin ValueArrayStore(Dst, J, Src^.Data[L]); Inc(L); Inc(J); end;
      while M < MEnd do begin ValueArrayStore(Dst, J, Src^.Data[M]); Inc(M); Inc(J); end;
      I := MEnd;
    end;
    T := TempRoots[Base]; TempRoots[Base] := TempRoots[Base + 1]; TempRoots[Base + 1] := T;
    if W >= N - W then Break;
    W := W * 2;
  end;
  Result := True;
end;

function SortSetup(Args: TArgs; Argc: Integer; var Saved: TValue): Boolean;
begin
  if (Arg(Args, Argc, 1) <> VUndefined) and not IsCallable(Args[1]) then
    Exit(ThrowTypeError('The comparison function must be either a function or undefined'));
  Saved := SortFn;
  SortFn := Arg(Args, Argc, 1);
  Result := True;
end;

{ 23.1.3.30 sort }
function AP_Sort(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var Len, J, N: Int64; Saved: TValue; Base: Integer; E: PValueArray;
begin
  if not SortSetup(Args, Argc, Saved) then Exit(False);
  Result := False;
  Base := TempTop;
  PushRoot(Saved); PushRoot(VUndefined); PushRoot(VUndefined);
  if not (ToObj(Args) and LengthOfArrayLike(Args[0], Len)) then
    { the abrupt completion propagates }
  else if Len <= 1 then
    { step 4: at most one element is already sorted, so none is read or written }
    Result := True
  else if SortIndexed(Args[0], Len, True, Base + 1) then
  begin
    N := ObjOf(RootAt(Base + 1))^.Elements^.Len;
    J := 0;
    Result := True;
    while Result and (J < N) do
    begin
      E := ObjOf(RootAt(Base + 1))^.Elements;
      Result := SetIdx(Args[0], J, E^.Data[J]);
      Inc(J);
    end;
    while Result and (J < Len) do
    begin
      Result := DelIdx(Args[0], J);
      Inc(J);
    end;
  end;
  SortFn := RootAt(Base);
  PopRoots(3);
  if Result then Res := Args[0];
end;

{ 23.1.3.35 toSorted }
function AP_ToSorted(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var Len: Int64; Saved: TValue; Base: Integer;
begin
  if not SortSetup(Args, Argc, Saved) then Exit(False);
  Result := False;
  Base := TempTop;
  PushRoot(Saved); PushRoot(VUndefined); PushRoot(VUndefined);
  if ToObj(Args) and LengthOfArrayLike(Args[0], Len) and
     ReserveArrayCopy(Len) then
    { ArrayCreate(len) filled from the sorted list, which has len values (holes read as undefined): the list
      itself is that array }
    if SortIndexed(Args[0], Len, False, Base + 1) then
    begin
      Res := RootAt(Base + 1);
      Result := True;
    end;
  SortFn := RootAt(Base);
  PopRoots(3);
end;

{ ---- copying methods ---- }

{ 23.1.3.33 toReversed }
function AP_ToReversed(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var Len: Int64; K: SizeInt; A, V: TValue; Base: Integer;
begin
  if not ToObj(Args) then Exit(False);
  if not LengthOfArrayLike(Args[0], Len) then Exit(False);
  if not ReserveArrayCopy(Len) then Exit(False);
  if not ArrayCreate(Len, A) then Exit(False);
  Base := TempTop;
  PushRoot(A);
  for K := 0 to Len - 1 do
  begin
    if not GetIdx(Args[0], Len - K - 1, V) then begin PopRoots(1); Exit(False); end;
    if not CreateIdx(RootAt(Base), K, V) then begin PopRoots(1); Exit(False); end;
  end;
  Res := RootAt(Base);
  PopRoots(1);
  Result := True;
end;

{ 23.1.3.35 toSpliced }
function AP_ToSpliced(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var Len, Start, Skip, Ins, NewLen, I, R_: Int64; D: Double; A, V: TValue; Base, J: Integer;
begin
  if not ToObj(Args) then Exit(False);
  if not LengthOfArrayLike(Args[0], Len) then Exit(False);
  if not RelIdx(Arg(Args, Argc, 1), Len, 0, Start) then Exit(False);
  Ins := Max(Argc - 2, 0);
  if Argc = 0 then Skip := 0
  else if Argc = 1 then Skip := Len - Start
  else
  begin
    if not ToIntInf(Args[2], D) then Exit(False);
    Skip := Trunc(Min(Max(D, 0.0), Double(Len - Start)));
  end;
  NewLen := Len + Ins - Skip;
  if NewLen > MAX_SAFE then Exit(ThrowTypeError('toSpliced result exceeds the maximum array-like length'));
  if not ReserveArrayCopy(NewLen) then Exit(False);
  if not ArrayCreate(NewLen, A) then Exit(False);
  Base := TempTop;
  PushRoot(A);
  I := 0;
  R_ := Start + Skip;
  while I < Start do
  begin
    if not GetIdx(Args[0], I, V) or not CreateIdx(RootAt(Base), I, V) then begin PopRoots(1); Exit(False); end;
    Inc(I);
  end;
  for J := 0 to Ins - 1 do
  begin
    if not CreateIdx(RootAt(Base), I, Args[3 + J]) then begin PopRoots(1); Exit(False); end;
    Inc(I);
  end;
  while I < NewLen do
  begin
    if not GetIdx(Args[0], R_, V) or not CreateIdx(RootAt(Base), I, V) then begin PopRoots(1); Exit(False); end;
    Inc(I); Inc(R_);
  end;
  Res := RootAt(Base);
  PopRoots(1);
  Result := True;
end;

{ 23.1.3.39 with }
function AP_With(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var Len, Idx: Int64; K: SizeInt; D: Double; A, V: TValue; Base: Integer;
begin
  if not ToObj(Args) then Exit(False);
  if not LengthOfArrayLike(Args[0], Len) then Exit(False);
  if not ToIntInf(Arg(Args, Argc, 1), D) then Exit(False);
  if D < 0 then D := Len + D;
  if (D >= Len) or (D < 0) then Exit(ThrowError('RangeError', 'Invalid index'));
  Idx := Trunc(D);
  if not ReserveArrayCopy(Len) then Exit(False);
  if not ArrayCreate(Len, A) then Exit(False);
  Base := TempTop;
  PushRoot(A);
  for K := 0 to Len - 1 do
  begin
    if K = Idx then V := Arg(Args, Argc, 2)
    else if not GetIdx(Args[0], K, V) then begin PopRoots(1); Exit(False); end;
    if not CreateIdx(RootAt(Base), K, V) then begin PopRoots(1); Exit(False); end;
  end;
  Res := RootAt(Base);
  PopRoots(1);
  Result := True;
end;

{ ---- iterators ---- }

{ 23.1.3.5 entries, .19 keys, .38 values: CreateArrayIterator(ToObject(this), kind) }
function AP_Entries(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
begin
  if not ToObj(Args) then Exit(False);
  Res := NewArrayIterator(Args[0], 3);
  Result := True;
end;

function AP_Keys(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
begin
  if not ToObj(Args) then Exit(False);
  Res := NewArrayIterator(Args[0], 2);
  Result := True;
end;

function AP_Values(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
begin
  if not ToObj(Args) then Exit(False);
  Res := NewArrayIterator(Args[0], 0);
  Result := True;
end;

{ ---- the constructor's functions ---- }

{ 23.1.2.2 Array.isArray }
function Array_IsArray2(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var R: Boolean;
begin
  if not IsArrayV(Arg(Args, Argc, 1), R) then Exit(False);
  Res := MkBool(R);
  Result := True;
end;

{ IsConstructor(C) ? Construct(C, « Len » or « ») : ArrayCreate(Len) }
function CreateFromThis(C: TValue; Len: Int64; WithLen: Boolean; var A: TValue): Boolean;
var LV: TValue;
begin
  if IsConstructorV(C) then
  begin
    LV := IdxVal(Len);
    if WithLen then Result := Construct(C, @LV, 1, C, A)
    else Result := Construct(C, nil, 0, C, A);
    Exit;
  end;
  if WithLen then Result := ArrayCreate(Len, A) else Result := ArrayCreate(0, A);
end;

{ 23.1.2.3 Array.of }
function Array_Of2(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var A: TValue; K, Base: Integer;
begin
  if not CreateFromThis(Args[0], Argc, True, A) then Exit(False);
  Base := TempTop;
  PushRoot(A);
  for K := 0 to Argc - 1 do
    if not CreateIdx(RootAt(Base), K, Args[K + 1]) then begin PopRoots(1); Exit(False); end;
  if not SetVS(RootAt(Base), AtomLength, MkInt(Argc), True) then begin PopRoots(1); Exit(False); end;
  Res := RootAt(Base);
  PopRoots(1);
  Result := True;
end;

{ 23.1.2.1 Array.from }
function Array_From2(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var Mapping, Done: Boolean; UsingIt, A, It, NextM, V, AL: TValue; K, Len: Int64; CB: array[0..1] of TValue;
  Base: Integer;
begin
  Mapping := Arg(Args, Argc, 2) <> VUndefined;
  if Mapping and not IsCallable(Args[2]) then Exit(ThrowTypeError('Array.from: the mapper is not a function'));
  { 7.3.11 GetMethod(items, @@iterator): a nullish items throws in GetV, as one that is not iterable }
  if IsNullish(Arg(Args, Argc, 1)) then Exit(ThrowNotIterable(Arg(Args, Argc, 1), ''));
  if not GetElemV(Arg(Args, Argc, 1), SymIterator, UsingIt) then Exit(False);
  if IsNullish(UsingIt) then UsingIt := VUndefined
  else if not IsCallable(UsingIt) then Exit(ThrowNotIterable(Args[1], ''));
  Base := TempTop;
  if UsingIt <> VUndefined then
  begin
    PushRoot(UsingIt);
    if not CreateFromThis(Args[0], 0, False, A) then begin PopRoots(1); Exit(False); end;
    { the method from its root: CreateFromThis allocates, and a collection moves a young function }
    UsingIt := RootAt(Base);
    TempRoots[Base] := A;
    { 7.4.4 GetIteratorFromMethod }
    if not CallValue(UsingIt, Args[1], nil, 0, It) then begin PopRoots(1); Exit(False); end;
    if not IsObject(It) then begin PopRoots(1); Exit(ThrowTypeError('Array.from: the iterator is not an object')); end;
    PushRoot(It);
    if not GetV(It, AtomNext, NextM) then begin PopRoots(2); Exit(False); end;
    PushRoot(NextM);
    K := 0;
    while True do
    begin
      if not IteratorStepRec(RootAt(Base + 1), RootAt(Base + 2), V, Done) then begin PopRoots(3); Exit(False); end;
      if Done then
      begin
        if not SetVS(RootAt(Base), AtomLength, IdxVal(K), True) then begin PopRoots(3); Exit(False); end;
        Res := RootAt(Base);
        PopRoots(3);
        Exit(True);
      end;
      if Mapping then
      begin
        CB[0] := V; CB[1] := IdxVal(K);
        if not CallValue(Args[2], Arg(Args, Argc, 3), @CB[0], 2, V) then
        begin
          IteratorCloseV(RootAt(Base + 1), True);
          PopRoots(3);
          Exit(False);
        end;
      end;
      if not CreateIdx(RootAt(Base), K, V) then
      begin
        IteratorCloseV(RootAt(Base + 1), True);
        PopRoots(3);
        Exit(False);
      end;
      Inc(K);
    end;
  end;
  { an array-like }
  if not ToObjectV(Args[1], AL) then Exit(False);
  PushRoot(AL);
  if not LengthOfArrayLike(RootAt(Base), Len) or
     (((Args[0] = ArrayCtorV) or not IsConstructorV(Args[0])) and not ReserveArrayCopy(Len)) or
     not CreateFromThis(Args[0], Len, True, A) then begin PopRoots(1); Exit(False); end;
  PushRoot(A);
  K := 0;
  while K < Len do
  begin
    if not GetIdx(RootAt(Base), K, V) then begin PopRoots(2); Exit(False); end;
    if Mapping then
    begin
      CB[0] := V; CB[1] := IdxVal(K);
      if not CallValue(Args[2], Arg(Args, Argc, 3), @CB[0], 2, V) then begin PopRoots(2); Exit(False); end;
    end;
    if not CreateIdx(RootAt(Base + 1), K, V) then begin PopRoots(2); Exit(False); end;
    Inc(K);
  end;
  if not SetVS(RootAt(Base + 1), AtomLength, IdxVal(Len), True) then begin PopRoots(2); Exit(False); end;
  Res := RootAt(Base + 1);
  PopRoots(2);
  Result := True;
end;

{ 23.1.2.5 get Array [ @@species ] }
function Array_Species(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
begin
  Res := Args[0];
  Result := True;
end;

const
  SpeciesCtors: array[0..4] of UnicodeString = ('Map', 'Set', 'RegExp', 'ArrayBuffer', 'SharedArrayBuffer');

procedure InitArrayProto;
var Ctor, U: TValue; Key: PStr; I: Integer;
  procedure Def(Target: TValue; const Name: UnicodeString; Fn: TNativeFn; Len: Integer);
  var Fun: TValue;
  begin
    PushRoot(Target);
    Fun := NewNativeFunction(Fn, Name, Len);
    DefineOwn(RootAt(TempTop - 1), AtomOf(Name), Fun, pfHidden);
    PopRoots(1);
  end;
  procedure Unscop(const Name: UnicodeString);
  begin
    DefineOwn(RootAt(TempTop - 1), AtomOf(Name), VTrue, pfDefault);
  end;
begin
  {$IFDEF GOCCIA_HIDDEN_CALL_STACK}
  { the engine's first realm only: a realm made later shares the engine's nesting }
  if not RealmInit then FlattenNesting := 0;
  {$ENDIF}
  AddRoot(@ObjProtoToStringFn); AddRoot(@JoinStack); AddRoot(@JoinIndex); AddRoot(@SortFn);
  RealmVals([@ObjProtoToStringFn, @JoinStack, @JoinIndex, @SortFn, @ArrayCtorV, @ArraySpeciesFn]);
  RealmPtrs([@CleanShapeA, @CleanShapeO]);
  RealmInts([@CleanVerA, @CleanVerO]);
  CleanShapeA := nil; CleanShapeO := nil;
  SortFn := VUndefined;
  JoinStack := MkPtr(NewArray(0, 8));
  JoinIndex := VUndefined;
  GetV(ObjectProto, AtomToString, ObjProtoToStringFn);
  GetV(ArrayProto, AtomConstructor, Ctor);
  PushRoot(Ctor);
  Def(RootAt(TempTop - 1), 'isArray', Array_IsArray2, 1);
  Def(RootAt(TempTop - 1), 'of', Array_Of2, 0);
  Def(RootAt(TempTop - 1), 'from', Array_From2, 1);
  DefineNativeGetterKey(RootAt(TempTop - 1), SymKey(SymSpecies), 'get [Symbol.species]', Array_Species);
  PopRoots(1);
  AddRoot(@ArrayCtorV); AddRoot(@ArraySpeciesFn);
  GetV(ArrayProto, AtomConstructor, ArrayCtorV);
  I := ShapeLookup(ObjOf(ArrayCtorV)^.Shape, SymKey(SymSpecies));
  ArraySpeciesFn := PAccessor(PtrOf(GetSlot(ObjOf(ArrayCtorV), I)))^.Getter;
  { the other constructors with a @@species getter returning this (Promise and %TypedArray% have their own) }
  for I := 0 to High(SpeciesCtors) do
    if GetV(GlobalObj, AtomOf(SpeciesCtors[I]), Ctor) and IsObject(Ctor) and
       (ShapeLookup(ObjOf(Ctor)^.Shape, SymKey(SymSpecies)) < 0) then
    begin
      PushRoot(Ctor);
      DefineNativeGetterKey(RootAt(TempTop - 1), SymKey(SymSpecies), 'get [Symbol.species]', Array_Species);
      PopRoots(1);
    end;
  Def(ArrayProto, 'at', AP_At, 1);
  Def(ArrayProto, 'concat', AP_Concat, 1);
  Def(ArrayProto, 'copyWithin', AP_CopyWithin, 2);
  Def(ArrayProto, 'entries', AP_Entries, 0);
  Def(ArrayProto, 'every', AP_Every, 1);
  Def(ArrayProto, 'fill', AP_Fill, 1);
  Def(ArrayProto, 'filter', AP_Filter, 1);
  Def(ArrayProto, 'find', AP_Find, 1);
  Def(ArrayProto, 'findIndex', AP_FindIndex, 1);
  Def(ArrayProto, 'findLast', AP_FindLast, 1);
  Def(ArrayProto, 'findLastIndex', AP_FindLastIndex, 1);
  Def(ArrayProto, 'flat', AP_Flat, 0);
  Def(ArrayProto, 'flatMap', AP_FlatMap, 1);
  Def(ArrayProto, 'forEach', AP_ForEach, 1);
  Def(ArrayProto, 'includes', AP_Includes, 1);
  Def(ArrayProto, 'indexOf', AP_IndexOf, 1);
  Def(ArrayProto, 'join', AP_Join, 1);
  Def(ArrayProto, 'keys', AP_Keys, 0);
  Def(ArrayProto, 'lastIndexOf', AP_LastIndexOf, 1);
  Def(ArrayProto, 'map', AP_Map, 1);
  Def(ArrayProto, 'pop', AP_Pop, 0);
  JitArrPopFn := @AP_Pop;
  Def(ArrayProto, 'push', AP_Push, 1);
  JitArrPushFn := @AP_Push;
  Def(ArrayProto, 'reduce', AP_Reduce, 1);
  Def(ArrayProto, 'reduceRight', AP_ReduceRight, 1);
  Def(ArrayProto, 'reverse', AP_Reverse, 0);
  Def(ArrayProto, 'shift', AP_Shift, 0);
  Def(ArrayProto, 'slice', AP_Slice, 2);
  Def(ArrayProto, 'some', AP_Some, 1);
  Def(ArrayProto, 'sort', AP_Sort, 1);
  Def(ArrayProto, 'splice', AP_Splice, 2);
  Def(ArrayProto, 'toLocaleString', AP_ToLocaleString, 0);
  Def(ArrayProto, 'toReversed', AP_ToReversed, 0);
  Def(ArrayProto, 'toSorted', AP_ToSorted, 1);
  Def(ArrayProto, 'toSpliced', AP_ToSpliced, 2);
  Def(ArrayProto, 'toString', AP_ToString, 0);
  Def(ArrayProto, 'unshift', AP_Unshift, 1);
  Def(ArrayProto, 'with', AP_With, 2);
  { values keeps its function object (ArrayValuesFnPublic is Array.prototype[@@iterator] and the arguments
    objects' @@iterator, and fast paths compare against it): only its behaviour becomes 23.1.3.38 }
  ObjOf(ArrayValuesFnPublic)^.Native := Pointer(@AP_Values);
  { 23.1.3.41 Array.prototype [ @@unscopables ] }
  U := MkPtr(NewPlainObject(VNull, 16));
  PushRoot(U);
  Unscop('at'); Unscop('copyWithin'); Unscop('entries'); Unscop('fill'); Unscop('find'); Unscop('findIndex');
  Unscop('findLast'); Unscop('findLastIndex'); Unscop('flat'); Unscop('flatMap'); Unscop('includes');
  Unscop('keys'); Unscop('toReversed'); Unscop('toSorted'); Unscop('toSpliced'); Unscop('values');
  Key := SymKey(SymUnscopables);
  DefineOwn(ArrayProto, Key, RootAt(TempTop - 1), pfConfigurable);
  PopRoots(1);
end;

initialization
  {$I Goccia.ArrayProto.ThreadState.inc}

end.
