unit Goccia.FFI;
{ The FFI global (docs/built-ins-ffi.md): FFI.open, FFILibrary (bind, symbol, close, path, closed), FFIPointer
  (address, isNull, and the memory behind it), FFI.nullptr and FFI.suffix. The native calls go through Goccia's
  engine-independent FFI units: the descriptors and their layout (Goccia.FFI.Types), the compiled call plans
  (Goccia.FFI.ABI, Goccia.FFI.Call) and the library guard (Goccia.FFI.LibraryGuard). This unit is their JS face, as
  Goccia.Builtins.GlobalFFI and Goccia.Values.FFILibrary / FFIPointer are GocciaScript's.

  FFI objects are ordinary objects with internal slots holding ids into this thread's tables (libraries, bound
  functions). Nothing here is finalized by the collector: the tables and the bound functions' plans are released when
  the engine is torn down (FFIDone). The libraries a script used stay loaded (TGocciaFFILibraryGuard). }
{$mode delphiunicode}{$H+}
{$I Goccia.Checks.inc}
{$MINFPCONSTPREC 64}
{$POINTERMATH ON}

interface

uses
  Goccia.Capabilities;

{ installs the FFI global (a const binding of the global scope, as GocciaScript's runtime extension makes it) for the
  engine's realm, FFI.open judging every library by Caps' ffi scopes; False with Err when it could not }
function InstallFFI(const Caps: TGocciaCapabilities; var Err: UnicodeString): Boolean;
{ releases this thread's bound functions, callbacks and records of its libraries (engine teardown) }
procedure FFIDone;

implementation

uses
  {$IFDEF LINUX}BaseUnix, Goccia.DynamicLibraries, Goccia.FFI.NeededLibraries, Goccia.NativeLimits,{$ENDIF}
  SysUtils, Math,
  Goccia.CapabilityAudit, Goccia.DiagnosticPaths, Goccia.Error.Messages, Goccia.Error.Suggestions, Goccia.FFI.ABI, Goccia.FFI.Call, Goccia.FFI.LibraryGuard,
  Goccia.FFI.CallbackSlots, Goccia.FFI.Types, Goccia.FFI.UTF8String, Goccia.URI,
  Goccia.Core, Goccia.BigIntV, Goccia.Instructions, Goccia.VM, Goccia.Eval, Goccia.Typed, Goccia.ThreadCleanupRegistry,
  Goccia.FileUtils, Goccia.ModuleResolver, Goccia.Modules.Resolver, Goccia.HostAPI, Goccia.EngineFault,
  Goccia.EngineSwitch, Goccia.NumberBits, Goccia.ThreadState, Goccia.Thrown;

const
  MAX_SAFE_INTEGER = 9007199254740991;
  { the tie of a pointer to the code of a callback this engine does not have open: it can never be called }
  TIE_NO_CALLBACK = Low(Integer);
  {$IFDEF DARWIN}
  SHARED_LIBRARY_SUFFIX = '.dylib';
  {$ELSE}
  {$IFDEF MSWINDOWS}
  SHARED_LIBRARY_SUFFIX = '.dll';
  {$ELSE}
  SHARED_LIBRARY_SUFFIX = '.so';
  {$ENDIF}
  {$ENDIF}

type
  { a native function a script calls: one library.bind bound (Desc -1), or a function pointer of callback type Desc
    (its Sig is the type's, DescSigs), whose Lib is a tie: -1 for none, -2 - id for callback id, or
    TIE_NO_CALLBACK }
  TBound = record
    Symbol: Pointer;
    Sig: TGocciaFFICompiledSignature;
    Lib: Integer;
    Name: UnicodeString;
    Variadic: Boolean;
    Desc: Integer;
    { the next function pointer in its chain of PtrHeads, -1 at the end }
    Next: Integer;
  end;
  TFFITypeArray = array of TGocciaFFITypeDescriptor;
  TTypePosition = (tpBoundArgument, tpBoundReturn, tpStorage, tpCallbackArgument, tpCallbackReturn);
  { an aggregate field accessor's data: the aggregate's descriptor and the field (or element) }
  TFieldRef = record
    Desc: TGocciaFFITypeDescriptor;
    Index: Integer;
  end;
  { the pointers in Size bytes of an aggregate at Off (from the root's start) came from library Lib (or are callback
    -2 - Lib's code, or TIE_NO_CALLBACK): they are refused once that is closed, until something else is written over
    them. No two of a root's overlap }
  TTie = record
    Off, Size, Lib: Integer;
  end;
  { where a number a script gave goes, for the error that refuses it: argument Index of function Bound, field (or
    element) Index of Desc, a callback's result, or FFIPointer.write's value }
  TPlaceKind = (pkArgument, pkField, pkCallbackResult, pkMemory);
  TPlace = record
    Kind: TPlaceKind;
    Bound, Index: Integer;
    Desc: TGocciaFFITypeDescriptor;
  end;
  { whether a value fits a number type: it is another type of value, or a number the type cannot hold }
  TNumberFit = (nfFits, nfWrongType, nfOutOfRange);

threadvar
  Caps: TGocciaCapabilities;
  Libs: array of TGocciaFFILibraryGuard;
  Bounds: array of TBound;
  { the functions made of function pointers (PtrFns, an array by their index in Bounds), found again by address, type
    and tie: a table of chains whose length is a power of two, and how many it holds }
  PtrHeads: array of Integer;
  PtrCount: Integer;
  PtrFns, PtrFnProto: TValue;
  { the realm's FFI object, its prototypes and FFI.nullptr (rooted once per engine) }
  FFIObj, LibProto, PtrProto, NullPtr: TValue;
  RootedGen: Integer;
  { internal slots: a library's id; a pointer's address and its tie: its library (-1 none), -2 - id for callback id's
    code, or TIE_NO_CALLBACK }
  KLib, KPtr, KPtrLib: PStr;
  { descriptors by id (each referenced until FFIDone), the aggregate accessors' data, the pointer ties of each
    root aggregate }
  Descs: array of TGocciaFFITypeDescriptor;
  FieldRefs: array of TFieldRef;
  Ties: array of array of TTie;
  { per descriptor id, a callback type's compiled signature once a function pointer of it was made }
  DescSigs: array of TGocciaFFICompiledSignature;
  { per tie row, the root aggregate's buffer (every view of it holds that buffer): once a collection finds the
    buffer dead, the row is emptied and its index reused (FFIFinalizeHook) }
  RootBufs: array of Pointer;
  FreeRoots: array of Integer;   { as long as RootBufs, so that a collection needs no memory to list an index }
  FreeRootCount: Integer;
  { FFIType's and FFIAggregate's shared prototypes, ArrayBuffer.prototype, and per descriptor id the array of its
    fields' getters and setters (getter 2i, setter 2i + 1) }
  TypeProto, AggProto, ABProto, AccFns: TValue;
  { internal slots: a descriptor's id; an aggregate's descriptor id, buffer, byte offset and root id. A view of native
    memory (FFIType.at) has the FFIPointer to it as its buffer, and root -1: every pointer read from it has that
    pointer's tie }
  KType, KAgg, KBuf, KOff, KRoot: PStr;

type
  { what a slot's native code calls back: another engine can have the thread by then }
  TCbTarget = record
    Engine: TEngineState;
    Id: Integer;
  end;
  PCbTarget = ^TCbTarget;
  TCb = record
    Desc: TGocciaFFITypeDescriptor;
    { nil once it is closed and no call of it is under way (Running) }
    Sig: TGocciaFFICompiledSignature;
    Running: Integer;
    { -1 once released, and Target with it }
    Slot: Integer;
    Target: PCbTarget;
    Code: Pointer;
    Closed: Boolean;
    { a function pointer is tied to it, so its id is not given to another callback }
    Kept: Boolean;
  end;

threadvar
  { callback handles by id (each slot released when closed or at FFIDone), the open ones' callables (CbFns, an array by
    slot: one by id would grow with each callback made, and every call that passes one collects, which scans the array),
    FFICallback's prototype and its internal slot }
  Cbs: array of TCb;
  { ids of call-scoped callbacks a call closed (no script value names them): NewCallback takes one before it grows
    Cbs }
  FreeCbs: array of Integer;
  { thread-owned: the callbacks that its engines have open: native code can call any of them during any call }
  OpenCbs: Integer;
  CbFns, CbProto, CbCloseFn: TValue;
  KCb: PStr;
  { the bound calls running now, innermost last: whether a callback of each failed, and its exception (CallPending,
    an array by depth) }
  CallFailed: array of Boolean;
  CallDepth: Integer;
  CallPending: TValue;
  { the library of the innermost of them (-1 for none): what native code passes a callback comes from it }
  CallLib: Integer;
  { FFI.varargs markers: their types by id (each referenced), FFIVarArgs's prototype and the internal slots }
  VATypes: array of array of TGocciaFFITypeDescriptor;
  VAProto: TValue;
  KVA, KVAVals: PStr;

{ ---------------- helpers ---------------- }

function InternalOf(V: TValue; Key: PStr; out Slot: TValue): Boolean;
var I: Integer;
begin
  Result := False;
  if not IsObject(V) or (ObjOf(V)^.OKind <> okPlain) then Exit;
  I := GetOwnSlot(ObjOf(V), Key);
  if I < 0 then Exit;
  Slot := GetSlot(ObjOf(V), I);
  Result := True;
end;

function LibOf(V: TValue; out Id: Integer): Boolean;
var S: TValue;
begin
  Result := InternalOf(V, KLib, S);
  if Result then Id := Trunc(NumOf(S));
end;

function ArgOf(Args: PValue; Argc, I: Integer): TValue; inline;
begin
  if I <= Argc then Result := Args[I] else Result := VUndefined;
end;

procedure DefineGetterFn(O: TValue; const Name: UnicodeString; Fn: TNativeFn);
var F: TValue;
begin
  PushRoot(O);
  F := NewNativeFunction(Fn, 'get ' + Name, 0);
  F := MkPtr(NewAccessor(F, VUndefined));
  DefineOwn(RootAt(TempTop - 1), AtomOf(Name), F, pfConfigurable or pfAccessor);
  PopRoots(1);
end;

{ the PermissionDenied a capability check throws: "ffi: <scope>", with the host's suggestion of the grant to ask
  for }
function ThrowPermissionDenied(const Scope, Suggestion: UnicodeString): Boolean;
var E: TValue;
begin
  if NewPermissionDenied('ffi', Scope, Suggestion, E) then Pending := E;
  Result := False;
end;

{ a string argument's text (ToString) }
function TextOf(V: TValue; out Text: UnicodeString): Boolean;
var S: TValue;
begin
  Result := ToStringV(V, S);
  if Result then Text := StrToUnicode(StrOf(S));
end;

{ (the address as a Number where one holds it exactly, else as a BigInt: (void*)-1 is a pointer too) }
function NewPointer(Address: Pointer; Lib: Integer): TValue;
var O: PObj; A: TValue;
begin
  O := NewPlainObject(PtrProto, 2);
  PushRoot(MkPtr(O));
  if QWord(PtrUInt(Address)) <= MAX_SAFE_INTEGER then A := MkNumber(Double(PtrUInt(Address)))
  else A := BigFromUInt64(PtrUInt(Address));
  DefineOwn(RootAt(TempTop - 1), KPtr, A, pfHidden);
  DefineOwn(RootAt(TempTop - 1), KPtrLib, MkInt(Lib), pfHidden);
  Result := RootAt(TempTop - 1);
  PopRoots(1);
end;

{ False with a TypeError once the library or the callback of tie Lib is closed }
function TieOpen(Lib: Integer): Boolean;
begin
  if (Lib >= 0) and Libs[Lib].IsClosed then Exit(ThrowTypeError(SErrorFFIPointerLibraryClosed));
  if Lib = TIE_NO_CALLBACK then Exit(ThrowTypeError(SErrorFFICallbackNotOpen));
  if (Lib <= -2) and Cbs[-2 - Lib].Closed then Exit(ThrowTypeError(SErrorFFICallbackClosed));
  Result := True;
end;

{ the tie of a pointer to Address that came with tie Lib. The code of a callback belongs to the callback, not to who
  passed it on: once that closes, the next callback of any type can have the same code, so this is asked when the
  pointer is taken, not when it is used. A tie to a callback that Address is not the code of is out of date: C, or a
  script through the bytes, wrote another pointer over the one it was for }
function CallbackTie(Address: Pointer; Lib: Integer): Integer;
var Context: Pointer; IsSlot: Boolean;
begin
  IsSlot := FFICallbackSlotAt(Address, Context);
  if Lib = TIE_NO_CALLBACK then
  begin
    if IsSlot then Exit(Lib);
    Lib := -1;
  end
  else if Lib <= -2 then
  begin
    if Cbs[-2 - Lib].Code = Address then Exit(Lib);
    Lib := -1;
  end;
  if not IsSlot then Exit(Lib);
  if (Context = nil) or (PCbTarget(Context)^.Engine <> CurrentEngine) then Exit(TIE_NO_CALLBACK);
  Result := PCbTarget(Context)^.Id;
  Cbs[Result].Kept := True;
  Result := -2 - Result;
end;

{ the tie of pointer V }
function PointerTie(V: TValue): Integer;
var L: TValue;
begin
  InternalOf(V, KPtrLib, L);
  Result := Trunc(NumOf(L));
end;

{ a pointer's address, False with a TypeError once its library (or callback) is closed. The code of a callback this
  engine does not have open is an address like any other, which C can be given back: only calling it is refused }
function PointerAddress(V: TValue; out Address: Pointer): Boolean;
var A: TValue; Tie: Integer;
begin
  Result := InternalOf(V, KPtr, A);
  if not Result then Exit;
  Tie := PointerTie(V);
  if (Tie <> TIE_NO_CALLBACK) and not TieOpen(Tie) then Exit(False);
  if IsBigInt(A) then Address := Pointer(PtrUInt(BigToU64(A)))
  else Address := Pointer(PtrUInt(Trunc(NumOf(A))));
end;

{ ---------------- FFIPointer ---------------- }

function Ptr_Address(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var P: Pointer; A: TValue;
begin
  if not InternalOf(Args[0], KPtr, A) then
    Exit(ThrowTypeError(Format(SErrorFFIPointerRequiresFFIPointer, ['FFIPointer.address'])));
  if not PointerAddress(Args[0], P) then Exit(False);
  Res := MkNumber(Double(PtrUInt(P)));
  Result := True;
end;

function Ptr_IsNull(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var P: Pointer; A: TValue;
begin
  if not InternalOf(Args[0], KPtr, A) then
    Exit(ThrowTypeError(Format(SErrorFFIPointerRequiresFFIPointer, ['FFIPointer.isNull'])));
  if not PointerAddress(Args[0], P) then Exit(False);
  Res := MkBool(P = nil);
  Result := True;
end;

{ ---------------- descriptors and aggregates ---------------- }

function PointerArg(V: TValue; const Place: TPlace; out Address: Pointer): Boolean; forward;
function ExternalBacked(V: TValue): Boolean; forward;
function MarshalScalar(AType: TGocciaFFITypeDescriptor; V: TValue; const Place: TPlace; Dest: PByte;
  var Str: TBytes): Boolean; forward;
function FunctionPointer(Address: Pointer; T: TGocciaFFITypeDescriptor; Lib: Integer; var Res: TValue): Boolean;
  forward;
function IsFunctionPointer(V: TValue; T: TGocciaFFITypeDescriptor; out Id: Integer): Boolean; forward;
function UnmarshalScalar(AType: TGocciaFFITypeDescriptor; Data: PByte; Lib: Integer; var Res: TValue): Boolean;
  forward;
function CbOf(V: TValue; out Id: Integer): Boolean; forward;
function ParseType(V: TValue; Position: TTypePosition; out AType: TGocciaFFITypeDescriptor): Boolean; forward;

const
  KindNames: array[TGocciaFFITypeKind] of UnicodeString = ('scalar', 'struct', 'union', 'array', 'callback',
    'nullable');

{ ---------------- what the records cost ----------------
  The records below live outside the heap: bound functions, descriptors, callbacks, pointer ties. Each counts against
  the memory limit as atoms and shapes do (HeapNativeCharge) }

{ room for a record of Bytes, counted from here on; False with the limit's RangeError, before anything of it is made.
  Permanent: it lives as long as the engine. Collects }
function CountRecord(Bytes: Int64; Permanent: Boolean): Boolean;
begin
  Result := ReserveHeap(Bytes);
  if Result then HeapNativeCharge(Bytes, Permanent);
end;

{ a type that a signature, field or element names: a number type's descriptor is made for it, any other is the script's
  own, counted when that was made }
function NamedTypeBytes(T: TGocciaFFITypeDescriptor): Int64;
begin
  if T.Kind = ftkScalar then Result := T.InstanceSize + NATIVE_BLOCK_OVERHEAD else Result := 0;
end;

function DescriptorBytes(D: TGocciaFFITypeDescriptor): Int64;
var I: Integer;
begin
  Result := D.InstanceSize + NATIVE_BLOCK_OVERHEAD;
  case D.Kind of
    ftkStruct, ftkUnion:
    begin
      Inc(Result, DynBytes(D.FieldCount, SizeOf(TGocciaFFIFieldDescriptor)));
      for I := 0 to D.FieldCount - 1 do
        Inc(Result, NamedTypeBytes(D.FieldTypeAt(I)) + DynBytes(Length(D.FieldAt(I).Name), SizeOf(WideChar)));
    end;
    ftkArray, ftkNullable: Inc(Result, NamedTypeBytes(D.ElementType));
    ftkCallback:
    begin
      Inc(Result, DynBytes(D.CallbackArgumentCount, SizeOf(Pointer)) + NamedTypeBytes(D.CallbackReturn));
      for I := 0 to D.CallbackArgumentCount - 1 do Inc(Result, NamedTypeBytes(D.CallbackArgumentAt(I)));
    end;
  end;
end;

{ a compiled signature, without the types it names }
function SignatureBytes(Sig: TGocciaFFICompiledSignature): Int64;
var I: Integer;
begin
  Result := Sig.InstanceSize + NATIVE_BLOCK_OVERHEAD + DynBytes(Sig.ArgumentCount, SizeOf(TGocciaFFIArgumentPlan)) +
    DynBytes(Sig.ArgumentCount, SizeOf(Integer)) +
    DynBytes(Length(Sig.ReturnPlanPointer^.Placements), SizeOf(TGocciaFFIPlacement));
  for I := 0 to Sig.ArgumentCount - 1 do
    Inc(Result, DynBytes(Length(Sig.ArgumentPlanAt(I)^.Placements), SizeOf(TGocciaFFIPlacement)));
end;

function DescIdOf(D: TGocciaFFITypeDescriptor): Integer;
var I: Integer;
begin
  for I := 0 to High(Descs) do
    if Descs[I] = D then Exit(I);
  Result := -1;
end;

{ a descriptor object's descriptor }
function TypeOf(V: TValue; out D: TGocciaFFITypeDescriptor): Boolean;
var S: TValue;
begin
  Result := InternalOf(V, KType, S);
  if Result then D := Descs[Trunc(NumOf(S))];
end;

{ an aggregate value's parts }
function AggOf(V: TValue; out Id: Integer; out Buf: TValue; out Off, Root: Integer): Boolean;
var S: TValue;
begin
  Result := InternalOf(V, KAgg, S);
  if not Result then Exit;
  Id := Trunc(NumOf(S));
  InternalOf(V, KBuf, Buf);
  InternalOf(V, KOff, S);
  Off := Trunc(NumOf(S));
  InternalOf(V, KRoot, S);
  Root := Trunc(NumOf(S));
end;

{ the Size bytes at Off of Buf: an ArrayBuffer's, or the native memory Off bytes after an FFIPointer. False with a
  TypeError once the buffer is detached or shrunk past them, or the pointer's library is closed }
function AggData(Buf: TValue; Off: Int64; Size: Integer; out P: PByte): Boolean;
var B: PObj; Address: Pointer;
begin
  B := ObjOf(Buf);
  if B^.OKind <> okArrayBuffer then
  begin
    Result := PointerAddress(Buf, Address);
    P := PByte(PtrUInt(Address) + PtrUInt(Off));
    Exit;
  end;
  if BufferDetached(B) or (Off + Size > BufferLen(B)) then Exit(ThrowTypeError(SErrorFFIAggregateBackingStore));
  P := BufferData(B) + Off;
  Result := True;
end;

{ an aggregate's data, False with a TypeError once its backing store is gone }
function AggValueData(V: TValue; out D: TGocciaFFITypeDescriptor; out P: PByte): Boolean;
var Id, Off, Root: Integer; Buf: TValue;
begin
  if not AggOf(V, Id, Buf, Off, Root) then Exit(False);
  D := Descs[Id];
  Result := AggData(Buf, Off, D.Size, P);
end;

{ makes the row of root aggregate Root Count ties long }
procedure SetTieCount(Root, Count: Integer);
var Was: Integer;
begin
  Was := Length(Ties[Root]);
  if Count = Was then Exit;
  SetLength(Ties[Root], Count);
  { (a write has no way to refuse here: past the limit, the next allocation or loop does) }
  HeapNativeCharge(DynBytes(Count, SizeOf(TTie)) - DynBytes(Was, SizeOf(TTie)), False);
end;

{ the ties of a root aggregate: those of [Off, Off + Size) dropped (a tie that reaches past it keeps the rest, where a
  pointer still fits), one added for it, one found. Native memory (Root -1) keeps none }
procedure DropTies(Root, Off, Size: Integer);
var I, J: Integer; T, Rest: TTie;
begin
  if Root < 0 then Exit;
  J := 0;
  { (ties do not overlap, so at most one reaches past the end) }
  Rest.Size := 0;
  for I := 0 to High(Ties[Root]) do
  begin
    T := Ties[Root][I];
    if (T.Off < Off + Size) and (T.Off + T.Size > Off) then
    begin
      if T.Off + T.Size > Off + Size then
      begin
        Rest.Off := Off + Size;
        Rest.Size := T.Off + T.Size - Rest.Off;
        Rest.Lib := T.Lib;
      end;
      T.Size := Off - T.Off;
      if T.Size < SizeOf(Pointer) then Continue;
    end;
    Ties[Root][J] := T;
    Inc(J);
  end;
  if Rest.Size < SizeOf(Pointer) then SetTieCount(Root, J)
  else
  begin
    SetTieCount(Root, J + 1);
    Ties[Root][J] := Rest;
  end;
end;

procedure AddTie(Root, Off, Size, Lib: Integer);
var N: Integer;
begin
  if Root < 0 then Exit;
  DropTies(Root, Off, Size);
  if Lib = -1 then Exit;
  N := Length(Ties[Root]);
  SetTieCount(Root, N + 1);
  Ties[Root][N].Off := Off;
  Ties[Root][N].Size := Size;
  Ties[Root][N].Lib := Lib;
end;

{ the tie of the pointer at Off of Buf }
function TieAt(Buf: TValue; Root: Integer; Off: Int64): Integer;
var I: Integer;
begin
  if Root < 0 then Exit(PointerTie(Buf));
  for I := 0 to High(Ties[Root]) do
    if (Ties[Root][I].Off <= Off) and (Off + SizeOf(Pointer) <= Ties[Root][I].Off + Ties[Root][I].Size) then
      Exit(Ties[Root][I].Lib);
  Result := -1;
end;

{ ties a T at Off of a root aggregate, which was copied from native memory of tie Lib and is now at Data: each word that
  is a callback's code to that callback, every other to Lib. (Whether a word is a pointer field is not asked: only a
  pointer read there looks for a tie, and a union can hold the same bytes as a number and as a pointer.) A word with
  padding in it is not looked at: C leaves that unset }
procedure TieAll(T: TGocciaFFITypeDescriptor; Root, Off: Integer; Data: PByte; Lib: Integer);
var I, Start, Count, Tie, Next: Integer; Padded: array of Boolean;

  procedure MarkPadding(Part: TGocciaFFITypeDescriptor; At: Integer);
  var K, Last: Integer;

    procedure Gap(First, Stop: Integer);
    var W: Integer;
    begin
      if First < Stop then
        for W := First div SizeOf(Pointer) to Min((Stop - 1) div SizeOf(Pointer), Count - 1) do Padded[W] := True;
    end;

  begin
    if not Part.HasPadding then Exit;
    if Part.Kind = ftkArray then
    begin
      for K := 0 to Part.ElementCount - 1 do MarkPadding(Part.ElementType, At + K * Part.ElementType.Size);
      Exit;
    end;
    Last := At;
    for K := 0 to Part.FieldCount - 1 do
    begin
      Gap(Last, At + Part.FieldOffsetAt(K));
      MarkPadding(Part.FieldTypeAt(K), At + Part.FieldOffsetAt(K));
      Last := At + Part.FieldOffsetAt(K) + Part.FieldTypeAt(K).Size;
    end;
    Gap(Last, At + Part.Size);
  end;

  function WordTie(Word: Integer): Integer;
  var P: Pointer;
  begin
    { (what CallbackTie answers for a word that is no callback's code) }
    if Padded[Word] then Exit(Max(Lib, -1));
    Move(Data[Word * SizeOf(Pointer)], P, SizeOf(Pointer));
    Result := CallbackTie(P, Lib);
  end;

begin
  if Root < 0 then Exit;
  DropTies(Root, Off, T.Size);
  Count := T.Size div SizeOf(Pointer);
  if Count = 0 then Exit;
  SetLength(Padded, Count);
  MarkPadding(T, 0);
  Start := 0;
  Tie := WordTie(0);
  Next := Tie;
  for I := 1 to Count do
  begin
    if I < Count then
    begin
      Next := WordTie(I);
      if Next = Tie then Continue;
    end;
    AddTie(Root, Off + Start * SizeOf(Pointer), (I - Start) * SizeOf(Pointer), Tie);
    Start := I;
    Tie := Next;
  end;
end;

function NewRoot: Integer;
begin
  if FreeRootCount > 0 then
  begin
    Dec(FreeRootCount);
    Exit(FreeRoots[FreeRootCount]);
  end;
  Result := Length(RootBufs);
  SetLength(FreeRoots, Result + 1);
  SetLength(Ties, Result + 1);
  SetLength(RootBufs, Result + 1);
  { the row's entries here and, once it is free, in FreeRoots }
  HeapNativeCharge(2 * SizeOf(Pointer) + SizeOf(Integer), True);
end;

{ after a collection: the tie rows of root aggregates whose buffer died are emptied and their indexes reused }
procedure FFIFinalizeHook;
var I: Integer; P: Pointer;
begin
  for I := 0 to High(RootBufs) do
  begin
    P := RootBufs[I];
    if P = nil then Continue;
    if GCSurvives(P) then RootBufs[I] := P
    else
    begin
      RootBufs[I] := nil;
      { (to 0 it only gives memory back, as a collection has to) }
      SetTieCount(I, 0);
      FreeRoots[FreeRootCount] := I;
      Inc(FreeRootCount);
    end;
  end;
end;

function FieldName(D: TGocciaFFITypeDescriptor; I: Integer): UnicodeString;
begin
  if D.Kind = ftkArray then Result := IntToStr(I) else Result := D.FieldAt(I).Name;
end;

function FieldCountOf(D: TGocciaFFITypeDescriptor): Integer;
begin
  if D.Kind = ftkArray then Result := D.ElementCount else Result := D.FieldCount;
end;

const
  { the cells of an array type's or value's fields, up to 65,536 of them and made with no safe point between, are
    reserved for this many at a time }
  FIELDS_AT_ONCE = 64;

{ an aggregate value of descriptor Id over Buf at Off: its fields as accessors, then buffer (null for a view of native
  memory), byteOffset, size and (an array's) length where no field has the name. False with a RangeError when it does
  not fit in the memory limit }
function NewAggregate(Id: Integer; Buf: TValue; Off, Root: Integer; var Res: TValue): Boolean;
var D: TGocciaFFITypeDescriptor; I, N: Integer; Arr, G, S: TValue; Ok: Boolean;
  procedure Meta(const Name: UnicodeString; V: TValue);
  begin
    if not Ok or ((D.Kind <> ftkArray) and (D.FieldIndex(Name) >= 0)) then Exit;
    Ok := DefineOwnChecked(RootAt(TempTop - 1), AtomOf(Name), V, 0);
  end;
begin
  D := Descs[Id];
  PushRoot(Buf);
  PushRoot(MkPtr(NewPlainObject(AggProto, 8)));
  DefineOwn(RootAt(TempTop - 1), KAgg, MkInt(Id), pfHidden);
  DefineOwn(RootAt(TempTop - 1), KBuf, RootAt(TempTop - 2), pfHidden);
  DefineOwn(RootAt(TempTop - 1), KOff, MkInt(Off), pfHidden);
  DefineOwn(RootAt(TempTop - 1), KRoot, MkInt(Root), pfHidden);
  GetElemV(AccFns, MkInt(Id), Arr);
  PushRoot(Arr);
  N := FieldCountOf(D);
  Ok := True;
  for I := 0 to N - 1 do
  begin
    if (N >= FIELDS_AT_ONCE) and (I mod FIELDS_AT_ONCE = 0) then
      Ok := ReserveHeap(FIELDS_AT_ONCE * CellBytes(SizeOf(TAccessor)));
    if not Ok then Break;
    GetElemV(RootAt(TempTop - 1), MkInt(2 * I), G);
    PushRoot(G);
    GetElemV(RootAt(TempTop - 2), MkInt(2 * I + 1), S);
    PushRoot(S);
    G := MkPtr(NewAccessor(RootAt(TempTop - 2), RootAt(TempTop - 1)));
    Ok := DefineOwnChecked(RootAt(TempTop - 4), AtomOf(FieldName(D, I)), G, pfEnumerable or pfAccessor);
    PopRoots(2);
  end;
  PopRoots(1);
  if Root < 0 then Meta('buffer', VNull) else Meta('buffer', RootAt(TempTop - 2));
  Meta('byteOffset', MkInt(Off));
  Meta('size', MkInt(D.Size));
  if D.Kind = ftkArray then Meta('length', MkInt(D.ElementCount));
  Res := RootAt(TempTop - 1);
  PopRoots(2);
  Result := Ok;
end;

{ a new root aggregate of descriptor Id, its bytes zeroed (Data nil) or copied from Data. False as NewAggregate }
function NewRootAggregate(Id: Integer; Data: PByte; var Res: TValue): Boolean;
var D: TGocciaFFITypeDescriptor; B: PObj; Root: Integer;
begin
  D := Descs[Id];
  if (D.Size >= FIELDS_AT_ONCE) and not ReserveHeap(BufferBytes(D.Size)) then Exit(False);
  B := NewArrayBuffer(D.Size, ABProto);
  if (Data <> nil) and (D.Size > 0) then Move(Data^, BufferData(B)^, D.Size);
  Root := NewRoot;
  PushRoot(MkPtr(B));
  Result := NewAggregate(Id, RootAt(TempTop - 1), 0, Root, Res);
  { the buffer as the aggregate holds it (NewAggregate allocates, which can move it) }
  RootBufs[Root] := ObjOf(RootAt(TempTop - 1));
  PopRoots(1);
  AddGCFinalizeHook(@FFIFinalizeHook);
end;

{ a new root aggregate of type T holding a copy of the native bytes at Data, its pointers of tie Lib. False as
  NewAggregate }
function CopyNativeAggregate(T: TGocciaFFITypeDescriptor; Data: PByte; Lib: Integer; var Res: TValue): Boolean;
var S: TValue;
begin
  Result := NewRootAggregate(DescIdOf(T), Data, Res);
  if not Result then Exit;
  InternalOf(Res, KRoot, S);
  TieAll(T, Trunc(NumOf(S)), 0, Data, Lib);
end;

{ reads the value of type T at Off of Buf (root aggregate Root, or native memory) }
function ReadPlace(T: TGocciaFFITypeDescriptor; Buf: TValue; Off: Int64; Root: Integer; var Res: TValue): Boolean;
var P: PByte; Q: Pointer;
begin
  if not AggData(Buf, Off, T.Size, P) then Exit(False);
  if T.IsAggregate then Exit(NewAggregate(DescIdOf(T), Buf, Off, Root, Res));
  if (T.Kind = ftkCallback) or ((T.Kind = ftkScalar) and (T.ScalarType = fftPointer)) then
  begin
    Move(P^, Q, SizeOf(Pointer));
    if T.Kind = ftkCallback then Exit(FunctionPointer(Q, T, TieAt(Buf, Root, Off), Res));
    Res := NewPointer(Q, CallbackTie(Q, TieAt(Buf, Root, Off)));
    Exit(True);
  end;
  if (T.Kind = ftkScalar) and (T.ScalarType = fftUTF8String) then Exit(ThrowTypeError(SErrorFFITypeDescriptorExpected));
  Result := UnmarshalScalar(T, P, -1, Res);
end;

{ writes V as a T at Off of Buf (root aggregate Root, or native memory): an aggregate takes an aggregate value of
  exactly T (its bytes copied, its pointer ties with them), a callback a handle or function pointer of exactly T or
  null, a pointer whatever a pointer argument takes (tied to the library it came from), a number a value that fits it, a
  boolean V's truthiness. Place names it in an error }
function WritePlace(T: TGocciaFFITypeDescriptor; V, Buf: TValue; Off: Int64; Root: Integer; const Place: TPlace): Boolean;
var SId, SOff, SRoot, I, Lib, N, First: Integer; SBuf: TValue; P, Src: PByte; Q: Pointer;
  Str: TBytes; Scratch: array[0..15] of Byte; Copied: array of TTie; O: PObj;
begin
  if T.IsAggregate then
  begin
    if not AggOf(V, SId, SBuf, SOff, SRoot) then Exit(ThrowTypeError(SErrorFFIAggregateFieldValue));
    if Descs[SId] <> T then Exit(ThrowTypeError(SErrorFFIAggregateFieldType));
    if not AggData(SBuf, SOff, T.Size, Src) or not AggData(Buf, Off, T.Size, P) then Exit(False);
    { the source's ties first: the source can be the field itself (o.a = o.a), whose ties DropTies removes }
    N := 0;
    if SRoot >= 0 then
    begin
      SetLength(Copied, Length(Ties[SRoot]));
      for I := 0 to High(Ties[SRoot]) do
      begin
        { (the part of it inside the source) }
        First := Max(Ties[SRoot][I].Off, SOff);
        Copied[N].Off := First - SOff;
        Copied[N].Size := Min(Ties[SRoot][I].Off + Ties[SRoot][I].Size, SOff + T.Size) - First;
        Copied[N].Lib := Ties[SRoot][I].Lib;
        if Copied[N].Size >= SizeOf(Pointer) then Inc(N);
      end;
    end;
    Move(Src^, P^, T.Size);
    if SRoot < 0 then TieAll(T, Root, Off, P, PointerTie(SBuf)) else DropTies(Root, Off, T.Size);
    for I := 0 to N - 1 do AddTie(Root, Off + Copied[I].Off, Copied[I].Size, Copied[I].Lib);
    Exit(True);
  end;
  if T.Kind = ftkCallback then
  begin
    Q := nil;
    Lib := -1;
    if IsFunctionPointer(V, T, I) then
    begin
      if not TieOpen(Bounds[I].Lib) then Exit(False);
      Q := Bounds[I].Symbol;
      Lib := Bounds[I].Lib;
    end
    else if V <> VNull then
    begin
      if not CbOf(V, I) then Exit(ThrowTypeError(SErrorFFICallbackFieldHandle));
      if Cbs[I].Desc <> T then Exit(ThrowTypeError(SErrorFFICallbackFieldType));
      if Cbs[I].Closed then Exit(ThrowTypeError(SErrorFFICallbackClosed));
      Q := Cbs[I].Code;
      Lib := -2 - I;
    end;
    if not AggData(Buf, Off, SizeOf(Pointer), P) then Exit(False);
    Move(Q, P^, SizeOf(Pointer));
    AddTie(Root, Off, SizeOf(Pointer), Lib);
    Exit(True);
  end;
  if (T.Kind = ftkScalar) and (T.ScalarType = fftPointer) then
  begin
    { an embedder's bytes are kept alive only for the call they are passed to (Bound_Call): a field outlives the call,
      so their address is refused here rather than left to dangle once the buffer is detached }
    if ExternalBacked(V) then Exit(ThrowTypeError(SErrorFFIExternalPointerField));
    { a buffer's or an aggregate's address outlives this call in the field, so its bytes must not move: a minor
      collection first puts them in the old space, which never moves (as Bound_Call does for a call that can call
      back), and the struct's own backing is found again after it }
    if IsObject(V) then
    begin
      O := ObjOf(V);
      if (O^.OKind in [okArrayBuffer, okTypedArray]) or ((O^.OKind = okPlain) and (GetOwnSlot(O, KAgg) >= 0)) then
      begin
        PushRoot(V);
        PushRoot(Buf);
        CollectMinor;
        V := RootAt(TempTop - 2);
        Buf := RootAt(TempTop - 1);
        PopRoots(2);
      end;
    end;
    if not PointerArg(V, Place, Q) then Exit(False);
    Lib := -1;
    if IsObject(V) and (ObjOf(V)^.OKind = okPlain) and (GetOwnSlot(ObjOf(V), KPtrLib) >= 0) then Lib := PointerTie(V)
    else if CbOf(V, I) then Lib := -2 - I
    else if IsFunctionPointer(V, nil, I) then Lib := Bounds[I].Lib
    else if AggOf(V, SId, SBuf, SOff, SRoot) and (SRoot < 0) then Lib := PointerTie(SBuf);
    if not AggData(Buf, Off, SizeOf(Pointer), P) then Exit(False);
    Move(Q, P^, SizeOf(Pointer));
    AddTie(Root, Off, SizeOf(Pointer), Lib);
    Exit(True);
  end;
  if (T.Kind <> ftkScalar) or (T.ScalarType = fftUTF8String) then Exit(ThrowTypeError(SErrorFFITypeDescriptorExpected));
  FillChar(Scratch, SizeOf(Scratch), 0);
  if not MarshalScalar(T, V, Place, @Scratch[0], Str) then Exit(False);
  if not AggData(Buf, Off, T.Size, P) then Exit(False);
  Move(Scratch[0], P^, T.Size);
  DropTies(Root, Off, T.Size);
  Result := True;
end;

{ the type and the offset (from the aggregate's start) of field or element I of D }
procedure FieldPlace(D: TGocciaFFITypeDescriptor; I: Integer; out T: TGocciaFFITypeDescriptor; out FOff: Integer);
begin
  if D.Kind = ftkArray then
  begin
    T := D.ElementType;
    FOff := I * T.Size;
  end
  else
  begin
    T := D.FieldTypeAt(I);
    FOff := D.FieldOffsetAt(I);
  end;
end;

{ writes V as field or element I of aggregate Agg }
function WriteField(Agg: TValue; I: Integer; V: TValue): Boolean;
var Id, Off, Root, FOff: Integer; Buf: TValue; T: TGocciaFFITypeDescriptor; Place: TPlace;
begin
  AggOf(Agg, Id, Buf, Off, Root);
  FieldPlace(Descs[Id], I, T, FOff);
  Place.Kind := pkField;
  Place.Bound := -1;
  Place.Index := I;
  Place.Desc := Descs[Id];
  Result := WritePlace(T, V, Buf, Off + FOff, Root, Place);
end;

function Agg_Get(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var F: TFieldRef; Id, Off, Root, FOff: Integer; Buf: TValue; T: TGocciaFFITypeDescriptor;
begin
  F := FieldRefs[NativeData];
  if not AggOf(Args[0], Id, Buf, Off, Root) or (Descs[Id] <> F.Desc) then
    Exit(ThrowTypeError(SErrorFFIMetadataRequiresAggregate));
  FieldPlace(F.Desc, F.Index, T, FOff);
  Result := ReadPlace(T, Buf, Off + FOff, Root, Res);
end;

function Agg_Set(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var F: TFieldRef; Id, Off, Root: Integer; Buf: TValue;
begin
  F := FieldRefs[NativeData];
  if not AggOf(Args[0], Id, Buf, Off, Root) or (Descs[Id] <> F.Desc) then
    Exit(ThrowTypeError(SErrorFFIMetadataRequiresAggregate));
  Result := WriteField(Args[0], F.Index, ArgOf(Args, Argc, 1));
  Res := VUndefined;
end;

{ a descriptor object for D (referenced from here on): kind, size, alignment and (an array's) length; an
  aggregate's field accessors are made with it. False, D released, once the accessors' native data has no number left
  for its fields, or when it or the accessors do not fit in the memory limit }
function NewTypeObject(D: TGocciaFFITypeDescriptor; var Res: TValue): Boolean;
var Id, I, N, F: Integer; Bytes: Int64; Name: UnicodeString; Fun: TValue;
begin
  if D.IsAggregate and (Length(FieldRefs) + FieldCountOf(D) > MAX_NATIVE_DATA + 1) then
  begin
    D.ReleaseReference;
    Exit(ThrowError('RangeError', Format(SErrorFFIAggregateFieldLimit, [MAX_NATIVE_DATA + 1])));
  end;
  if D.IsAggregate then
  begin
    N := FieldCountOf(D);
    if (N >= FIELDS_AT_ONCE) and not ReserveHeap(ValueArrayBytes(2 * N)) then
    begin
      D.ReleaseReference;
      Exit(False);
    end;
    PushRoot(MkPtr(NewArray(0, 2 * N)));
    for I := 0 to N - 1 do
    begin
      if (N >= FIELDS_AT_ONCE) and (I mod FIELDS_AT_ONCE = 0) and
         not ReserveHeap(2 * FIELDS_AT_ONCE * ObjectCellBytes(3)) then
      begin
        { nothing names the fields made so far }
        SetLength(FieldRefs, Length(FieldRefs) - I);
        PopRoots(1);
        D.ReleaseReference;
        Exit(False);
      end;
      F := Length(FieldRefs);
      SetLength(FieldRefs, F + 1);
      FieldRefs[F].Desc := D;
      FieldRefs[F].Index := I;
      Name := FieldName(D, I);
      Fun := NewNativeFunctionData(Agg_Get, 'get ' + Name, 0, F);
      DefineElemRaw(RootAt(TempTop - 1), 2 * I, Fun);
      Fun := NewNativeFunctionData(Agg_Set, 'set ' + Name, 1, F);
      DefineElemRaw(RootAt(TempTop - 1), 2 * I + 1, Fun);
    end;
  end;
  { with its entries in Descs, DescSigs and FieldRefs }
  Bytes := DescriptorBytes(D) + 2 * SizeOf(Pointer);
  if D.IsAggregate then Inc(Bytes, Int64(N) * SizeOf(TFieldRef));
  if not ReserveHeap(Bytes) then
  begin
    if D.IsAggregate then
    begin
      SetLength(FieldRefs, Length(FieldRefs) - N);
      PopRoots(1);
    end;
    D.ReleaseReference;
    Exit(False);
  end;
  Id := Length(Descs);
  SetLength(Descs, Id + 1);
  HeapNativeCharge(Bytes, True);
  Descs[Id] := D;
  if D.IsAggregate then
  begin
    DefineElemRaw(AccFns, Id, RootAt(TempTop - 1));
    PopRoots(1);
  end;
  PushRoot(MkPtr(NewPlainObject(TypeProto, 6)));
  DefineOwn(RootAt(TempTop - 1), KType, MkInt(Id), pfHidden);
  PushRoot(StrFromUnicode(KindNames[D.Kind]));
  DefineOwn(RootAt(TempTop - 2), AtomOf('kind'), RootAt(TempTop - 1), pfEnumerable);
  PopRoots(1);
  DefineOwn(RootAt(TempTop - 1), AtomOf('size'), MkInt(D.Size), pfEnumerable);
  DefineOwn(RootAt(TempTop - 1), AtomOf('alignment'), MkInt(D.Alignment), pfEnumerable);
  if D.Kind = ftkArray then DefineOwn(RootAt(TempTop - 1), AtomOf('length'), MkInt(D.ElementCount), pfEnumerable);
  Res := RootAt(TempTop - 1);
  PopRoots(1);
  Result := True;
end;

{ ---------------- marshalling ---------------- }

{ writes V at Dest as number type AType when it fits: an integer type takes an integral Number in its range (a 64-bit
  one a safe integer, or a BigInt in its range), a float type any Number. Runs no script and throws nothing }
function FitNumber(AType: TGocciaFFIType; V: TValue; Dest: PByte): TNumberFit;
var D, Lo, Hi: Double; Q: QWord; N: Int64; I: Integer; C: PBigCell;
begin
  if IsBigInt(V) then
  begin
    if not (AType in [fftI64, fftU64]) then Exit(nfWrongType);
    C := PBigCell(PtrOf(V));
    for I := 2 to C^.Count - 1 do
      if C^.Limbs[I] <> 0 then Exit(nfOutOfRange);
    Q := BigToU64(V);
    if Q <> 0 then
    begin
      { the sign the 64 bits have as AType is the value's own only when it fits }
      if AType = fftU64 then begin if C^.Negative <> 0 then Exit(nfOutOfRange); end
      else if (Int64(Q) < 0) <> (C^.Negative <> 0) then Exit(nfOutOfRange);
    end;
    PQWord(Dest)^ := Q;
    Exit(nfFits);
  end;
  if not IsNumber(V) then Exit(nfWrongType);
  D := NumOf(V);
  case AType of
    fftF32: begin PSingle(Dest)^ := D; Exit(nfFits); end;
    fftF64: begin PDouble(Dest)^ := D; Exit(nfFits); end;
  end;
  if IsNaN(D) or IsInfinite(D) or (D <> WholePart(D)) then Exit(nfOutOfRange);
  Lo := 0;
  case AType of
    fftI8: begin Lo := Low(ShortInt); Hi := High(ShortInt); end;
    fftI16: begin Lo := Low(SmallInt); Hi := High(SmallInt); end;
    fftI32: begin Lo := Low(LongInt); Hi := High(LongInt); end;
    fftI64: begin Lo := -MAX_SAFE_INTEGER; Hi := MAX_SAFE_INTEGER; end;
    fftU8: Hi := High(Byte);
    fftU16: Hi := High(Word);
    fftU32: Hi := High(LongWord);
  else
    Hi := MAX_SAFE_INTEGER;
  end;
  if (D < Lo) or (D > Hi) then Exit(nfOutOfRange);
  N := Trunc(D);
  case AType of
    fftI8, fftU8: PByte(Dest)^ := Byte(N);
    fftI16, fftU16: PWord(Dest)^ := Word(N);
    fftI32, fftU32: PLongWord(Dest)^ := LongWord(N);
  else
    PInt64(Dest)^ := N;
  end;
  Result := nfFits;
end;

{ what Place names, inside an error }
function PlaceText(const Place: TPlace): UnicodeString;
begin
  case Place.Kind of
    pkArgument: Result := Format(SErrorFFIPlaceArgument, [Bounds[Place.Bound].Name, Place.Index + 1]);
    pkField:
      if Place.Desc.Kind = ftkArray then Result := Format(SErrorFFIPlaceElement, [Place.Index])
      else Result := Format(SErrorFFIPlaceField, [FieldName(Place.Desc, Place.Index)]);
    pkCallbackResult: Result := SErrorFFIPlaceCallbackResult;
  else
    Result := SErrorFFIPlaceMemory;
  end;
end;

{ what was given where a number belongs, inside an error: a number that does not fit as its digits, else its type }
function GivenText(Fit: TNumberFit; V: TValue): UnicodeString;
const
  { a longer BigInt is not written out }
  SHOWN_LIMBS = 8;
begin
  if V = VNull then Exit('null');
  if V = VUndefined then Exit('undefined');
  if IsNumber(V) then Exit(StrToUnicode(StrOf(NumberToStr(NumOf(V)))));
  if IsBigInt(V) then
  begin
    if (Fit = nfOutOfRange) and (PBigCell(PtrOf(V))^.Count <= SHOWN_LIMBS) then Exit(BigToString(V) + 'n');
    Exit('a BigInt');
  end;
  if IsObject(V) and not IsCallable(V) then Exit('an object');
  Result := 'a ' + TypeOfStr(V);
end;

{ refuses a number: a TypeError for another type of value, a RangeError for a number that does not fit }
function RefuseFit(Fit: TNumberFit; const Text: UnicodeString): Boolean;
begin
  if Fit = nfOutOfRange then Result := ThrowError('RangeError', Text) else Result := ThrowTypeError(Text);
end;

{ refuses V as a number of type AType }
function RefuseNumber(Fit: TNumberFit; AType: TGocciaFFIType; V: TValue; const Place: TPlace): Boolean;
var Expected: UnicodeString;
begin
  case AType of
    fftI8: Expected := Format(SErrorFFIExpectedInteger, [Low(ShortInt), High(ShortInt)]);
    fftI16: Expected := Format(SErrorFFIExpectedInteger, [Low(SmallInt), High(SmallInt)]);
    fftI32: Expected := Format(SErrorFFIExpectedInteger, [Low(LongInt), High(LongInt)]);
    fftU8: Expected := Format(SErrorFFIExpectedInteger, [0, High(Byte)]);
    fftU16: Expected := Format(SErrorFFIExpectedInteger, [0, High(Word)]);
    fftU32: Expected := Format(SErrorFFIExpectedInteger, [0, Int64(High(LongWord))]);
    fftI64: Expected := Format(SErrorFFIExpectedBigInt, ['-9223372036854775808', '9223372036854775807']);
    fftU64: Expected := Format(SErrorFFIExpectedBigInt, ['0', '18446744073709551615']);
  else
    Expected := SErrorFFIExpectedNumber;
  end;
  Result := RefuseFit(Fit, Format(SErrorFFINumber, [PlaceText(Place), FFITypeName(AType), Expected, GivenText(Fit, V)]));
end;

type
  { the embedder bytes a call holds while it runs }
  TExternalBytesHeld = array of TBytes;

{ whether V is an external ArrayBuffer (Goccia.Typed bfExternal) or a view of one }
function ExternalBacked(V: TValue): Boolean;
var O: PObj;
begin
  Result := False;
  if not IsObject(V) then Exit;
  O := ObjOf(V);
  if (O^.OKind in [okTypedArray, okDataView]) and IsObject(O^.Aux1) then O := ObjOf(O^.Aux1);
  Result := (O^.OKind = okArrayBuffer) and ((O^.OFlags and bfExternal) <> 0);
end;

{ V's embedder bytes when V is an external ArrayBuffer or a view of one (Goccia.Typed ExternalBufferBytes), appended
  to AHeld }
procedure HoldExternalBytes(V: TValue; var AHeld: TExternalBytesHeld);
var O: PObj; B: TBytes;
begin
  if not IsObject(V) then Exit;
  O := ObjOf(V);
  if (O^.OKind in [okTypedArray, okDataView]) and IsObject(O^.Aux1) then O := ObjOf(O^.Aux1);
  if O^.OKind <> okArrayBuffer then Exit;
  B := ExternalBufferBytes(O);
  if B = nil then Exit;
  SetLength(AHeld, Length(AHeld) + 1);
  AHeld[High(AHeld)] := B;
end;

{ a pointer argument's address: an FFIPointer, an ArrayBuffer or SharedArrayBuffer (its bytes; null when empty), a
  typed array (its first element; null when it has none), an FFI aggregate (its bytes), a callback handle or function
  pointer (its code) or null }
function PointerArg(V: TValue; const Place: TPlace; out Address: Pointer): Boolean;
var O: PObj; AType: TGocciaFFITypeDescriptor; CbId: Integer;
begin
  Address := nil;
  if V = VNull then Exit(True);
  if IsObject(V) then
  begin
    O := ObjOf(V);
    case O^.OKind of
      okArrayBuffer:
        begin
          if BufferLen(O) > 0 then Address := BufferData(O);
          Exit(True);
        end;
      okTypedArray:
        begin
          if not TAOutOfBounds(O) and (TALength(O) > 0) then Address := TAData(O);
          Exit(True);
        end;
      okPlain:
        begin
          if GetOwnSlot(O, KPtr) >= 0 then Exit(PointerAddress(V, Address));
          if GetOwnSlot(O, KAgg) >= 0 then Exit(AggValueData(V, AType, PByte(Address)));
          if CbOf(V, CbId) then
          begin
            if Cbs[CbId].Closed then Exit(ThrowTypeError(SErrorFFICallbackClosed));
            Address := Cbs[CbId].Code;
            Exit(True);
          end;
        end;
      okNative:
        if IsFunctionPointer(V, nil, CbId) then
        begin
          Address := Bounds[CbId].Symbol;
          Exit(TieOpen(Bounds[CbId].Lib));
        end;
    end;
  end;
  Result := ThrowTypeError(Format(SErrorFFIMustBePointer, [PlaceText(Place)]));
end;

{ writes V as AType's scalar at Dest (zeroed by the caller); Str keeps a utf8string's bytes for the call. Only a
  utf8string's conversion can run script }
function MarshalScalar(AType: TGocciaFFITypeDescriptor; V: TValue; const Place: TPlace; Dest: PByte;
  var Str: TBytes): Boolean;
var P: Pointer; Text: UnicodeString; Fit: TNumberFit;
begin
  Result := True;
  case AType.ScalarType of
    fftVoid: Exit(ThrowTypeError(SErrorFFIVoidNotValidArg));
    fftBool: if ToBool(V) then Dest^ := 1;
    fftPointer:
      begin
        if not PointerArg(V, Place, P) then Exit(False);
        Move(P, Dest^, SizeOf(Pointer));
      end;
    fftUTF8String:
      begin
        if not TextOf(V, Text) then Exit(False);
        if not TryEncodeFFIUTF8String(Text, Str) then Exit(ThrowTypeError(SErrorFFIUTF8StringArgument));
        P := @Str[0];
        Move(P, Dest^, SizeOf(Pointer));
      end;
  else
    Fit := FitNumber(AType.ScalarType, V, Dest);
    if Fit <> nfFits then Result := RefuseNumber(Fit, AType.ScalarType, V, Place);
  end;
end;

{ a pointer from native code, of library Lib (-1 for none) }
function NativePointer(Data: PByte; Lib: Integer): TValue;
var P: Pointer;
begin
  Move(Data^, P, SizeOf(Pointer));
  Result := NewPointer(P, CallbackTie(P, Lib));
end;

{ the JS value of a native result of AType at Data }
function UnmarshalScalar(AType: TGocciaFFITypeDescriptor; Data: PByte; Lib: Integer; var Res: TValue): Boolean;
var P: Pointer; Text: string;
begin
  Result := True;
  case AType.ScalarType of
    fftVoid: Res := VUndefined;
    fftBool: Res := MkBool(Data^ <> 0);
    fftI8: Res := MkNumber(PShortInt(Data)^);
    fftU8: Res := MkNumber(PByte(Data)^);
    fftI16: Res := MkNumber(PSmallInt(Data)^);
    fftU16: Res := MkNumber(PWord(Data)^);
    fftI32: Res := MkNumber(PLongInt(Data)^);
    fftU32: Res := MkNumber(PLongWord(Data)^);
    fftI64: Res := BigFromInt64(PInt64(Data)^);
    fftU64: Res := BigFromUInt64(PQWord(Data)^);
    fftF32: Res := MkNumber(PSingle(Data)^);
    fftF64: Res := MkNumber(PDouble(Data)^);
    fftPointer:
      begin
        if not TieOpen(Lib) then Exit(False);
        Res := NativePointer(Data, Lib);
      end;
    fftUTF8String:
      begin
        Move(Data^, P, SizeOf(Pointer));
        if P = nil then begin Res := VNull; Exit; end;
        if not TryDecodeFFIUTF8String(PAnsiChar(P), Text) then Exit(ThrowTypeError(SErrorFFIUTF8StringResult));
        Res := StrFromUnicode(Text);
      end;
  end;
end;

{ ---------------- callbacks ---------------- }

function CbOf(V: TValue; out Id: Integer): Boolean;
var S: TValue;
begin
  Result := InternalOf(V, KCb, S);
  if Result then Id := Trunc(NumOf(S));
end;

{ a callback of the running bound call failed with Pending: the first failure is kept for after native code
  returns, and the later callbacks of that call are skipped }
procedure CallbackFailed;
begin
  if (CallDepth > 0) and not CallFailed[CallDepth - 1] then
  begin
    CallFailed[CallDepth - 1] := True;
    DefineElemRaw(CallPending, CallDepth - 1, Pending);
  end;
  Pending := VUndefined;
end;

procedure CopyFromPlacement(const State: TGocciaFFICallbackMachineState; const Pl: TGocciaFFIPlacement;
  Dest: PByte);
begin
  case Pl.Kind of
    {$IFDEF CPU64}
    fpkGPR: Move(State.GPR[Pl.RegisterIndex], Dest^, Pl.Size);
    fpkFPR: Move(State.FPR[Pl.RegisterIndex], Dest^, Pl.Size);
    {$ENDIF}
    fpkStack: Move(PByte(State.StackData)[Pl.StackOffset], Dest^, Pl.Size);
  end;
end;

procedure CopyToPlacement(var State: TGocciaFFICallbackMachineState; const Pl: TGocciaFFIPlacement;
  Src: PByte; T: TGocciaFFITypeDescriptor; ABI: TGocciaFFIABI);
var S32: LongInt;
begin
  case Pl.Kind of
    fpkGPR:
      begin
        {$IFDEF CPU64}
        { Darwin ARM64 returns a signed narrow scalar sign-extended to 32 bits }
        if (ABI = fabiDarwinARM64) and (T.Kind = ftkScalar) and (T.ScalarType in [fftI8, fftI16]) then
        begin
          if T.ScalarType = fftI8 then S32 := PShortInt(Src + Pl.ValueOffset)^
          else S32 := PSmallInt(Src + Pl.ValueOffset)^;
          State.RetGPR[Pl.RegisterIndex] := 0;
          Move(S32, State.RetGPR[Pl.RegisterIndex], SizeOf(S32));
          Exit;
        end;
        {$ENDIF}
        State.RetGPR[Pl.RegisterIndex] := 0;
        Move((Src + Pl.ValueOffset)^, State.RetGPR[Pl.RegisterIndex], Pl.Size);
      end;
    fpkFPR:
      {$IFDEF CPU64}
      Move((Src + Pl.ValueOffset)^, State.RetFPR[Pl.RegisterIndex], Pl.Size);
      {$ELSE}
      Move((Src + Pl.ValueOffset)^, State.RetFPR, Pl.Size);
      {$ENDIF}
  end;
end;

function HiddenResultPointer(ABI: TGocciaFFIABI; const State: TGocciaFFICallbackMachineState): Pointer;
begin
  Result := nil;
  case ABI of
    {$IFDEF CPU64}
    fabiSysVX64, fabiWin64: Result := Pointer(NativeUInt(State.GPR[0]));
    fabiAAPCS64, fabiDarwinARM64, fabiWinARM64: Result := State.HiddenResult;
    {$ENDIF}
    fabiI386Win: if Assigned(State.StackData) then Move(PByte(State.StackData)[0], Result, SizeOf(Pointer));
  end;
end;

{ a callback argument's JS value from its native bytes. Its pointers are of the library whose call runs (CallLib); if a
  callback has closed that by now, they are refused when they are used }
function CallbackArgValue(T: TGocciaFFITypeDescriptor; Data: PByte; var Res: TValue): Boolean;
var P: Pointer;
begin
  if T.IsAggregate then Exit(CopyNativeAggregate(T, Data, CallLib, Res));
  if T.Kind = ftkCallback then
  begin
    Move(Data^, P, SizeOf(Pointer));
    Exit(FunctionPointer(P, T, CallLib, Res));
  end;
  if T.ScalarType = fftPointer then
  begin
    Res := NativePointer(Data, CallLib);
    Exit(True);
  end;
  Result := UnmarshalScalar(T, Data, -1, Res);
end;

{ a callback's result as the bytes its return type takes (Dest, T.Size, zeroed) }
function CallbackResultBytes(T: TGocciaFFITypeDescriptor; V: TValue; Dest: PByte): Boolean;
var AT: TGocciaFFITypeDescriptor; P: PByte; Id, Off, Root: Integer; Q: Pointer; Str: TBytes; S, Buf: TValue;
  Place: TPlace;
begin
  if T.IsAggregate then
  begin
    if not InternalOf(V, KAgg, S) then Exit(ThrowTypeError(SErrorFFICallbackAggregateReturn));
    if not AggValueData(V, AT, P) then Exit(False);
    if AT <> T then Exit(ThrowTypeError(SErrorFFICallbackAggregateReturn));
    Move(P^, Dest^, T.Size);
    Exit(True);
  end;
  if T.Kind = ftkCallback then
  begin
    if IsFunctionPointer(V, T, Id) then
    begin
      if not TieOpen(Bounds[Id].Lib) then Exit(False);
      Move(Bounds[Id].Symbol, Dest^, SizeOf(Pointer));
      Exit(True);
    end;
    if not CbOf(V, Id) then Exit(ThrowTypeError(SErrorFFICallbackHandleReturn));
    if Cbs[Id].Desc <> T then Exit(ThrowTypeError(SErrorFFICallbackReturnType));
    if Cbs[Id].Closed then Exit(ThrowTypeError(SErrorFFICallbackClosed));
    Move(Cbs[Id].Code, Dest^, SizeOf(Pointer));
    Exit(True);
  end;
  case T.ScalarType of
    fftVoid: Exit(True);
    fftUTF8String: Exit(ThrowTypeError(SErrorFFICallbackUTF8StringReturn));
    fftPointer:
      begin
        Q := nil;
        if IsFunctionPointer(V, nil, Id) then
        begin
          if not TieOpen(Bounds[Id].Lib) then Exit(False);
          Q := Bounds[Id].Symbol;
        end
        else if AggOf(V, Id, Buf, Off, Root) and (Root < 0) then
        begin
          { (a buffer's own bytes can move or die once the callback has returned, a view's cannot) }
          if not AggData(Buf, Off, Descs[Id].Size, P) then Exit(False);
          Q := P;
        end
        else if V <> VNull then
        begin
          if not InternalOf(V, KPtr, S) then Exit(ThrowTypeError(SErrorFFICallbackPointerReturn));
          if not PointerAddress(V, Q) then Exit(False);
        end;
        Move(Q, Dest^, SizeOf(Pointer));
        Exit(True);
      end;
  end;
  Place.Kind := pkCallbackResult;
  Place.Bound := -1;
  Place.Index := 0;
  Place.Desc := nil;
  Result := MarshalScalar(T, V, Place, Dest, Str);
end;

{ runs callback Id for native code: the arguments decoded from State, the callable called, its result encoded
  into State (or the hidden result); a closed callback, or one of a call whose callback already failed, returns
  the zero value }
procedure RunCallback(Id: Integer; var State: TGocciaFFICallbackMachineState; MayRun: Boolean);
var Sig: TGocciaFFICompiledSignature; RP: PGocciaFFIReturnPlan; AP: PGocciaFFIArgumentPlan; Hidden, IP: Pointer;
  Data, Ret: TBytes; Base, I, J, N: Integer; Fn, R: TValue;
begin
  Sig := Cbs[Id].Sig;
  RP := Sig.ReturnPlanPointer;
  Hidden := nil;
  if RP^.UsesHiddenPointer then
  begin
    Hidden := HiddenResultPointer(Sig.ABI, State);
    if Hidden = nil then Exit;
    if RP^.TypeDescriptor.Size > 0 then FillChar(Hidden^, RP^.TypeDescriptor.Size, 0);
    if Sig.ABI in [fabiSysVX64, fabiWin64, fabiI386Win] then State.RetGPR[0] := NativeUInt(Hidden);
  end;
  if not MayRun or Cbs[Id].Closed or ((CallDepth > 0) and CallFailed[CallDepth - 1]) then Exit;
  N := Sig.ArgumentCount;
  Base := TempTop;
  try
    for I := 0 to N - 1 do
    begin
      AP := Sig.ArgumentPlanAt(I);
      SetLength(Data, Max(AP^.TypeDescriptor.Size, 1));
      FillChar(Data[0], Length(Data), 0);
      if AP^.Indirect then
      begin
        IP := nil;
        CopyFromPlacement(State, AP^.Placements[0], @IP);
        if Assigned(IP) and (AP^.TypeDescriptor.Size > 0) then Move(IP^, Data[0], AP^.TypeDescriptor.Size);
      end
      else
        for J := 0 to High(AP^.Placements) do
          CopyFromPlacement(State, AP^.Placements[J], @Data[AP^.Placements[J].ValueOffset]);
      if not CallbackArgValue(AP^.TypeDescriptor, @Data[0], R) then
      begin
        CallbackFailed;
        Exit;
      end;
      PushRoot(R);
    end;
    GetElemV(CbFns, MkInt(Cbs[Id].Slot), Fn);
    PushRoot(Fn);
    { the arguments from their root slots, which a collection inside the call updates }
    if not CallValue(RootAt(TempTop - 1), VUndefined, @TempRoots[Base], N, R) then
    begin
      CallbackFailed;
      Exit;
    end;
    SetLength(Ret, Max(RP^.TypeDescriptor.Size, 1) + 16);
    FillChar(Ret[0], Length(Ret), 0);
    if not CallbackResultBytes(RP^.TypeDescriptor, R, @Ret[0]) then
    begin
      CallbackFailed;
      Exit;
    end;
    if RP^.UsesHiddenPointer then
    begin
      if RP^.TypeDescriptor.Size > 0 then Move(Ret[0], Hidden^, RP^.TypeDescriptor.Size);
    end
    else
      for I := 0 to High(RP^.Placements) do
        CopyToPlacement(State, RP^.Placements[I], @Ret[0], RP^.TypeDescriptor, Sig.ABI);
  finally
    PopRoots(TempTop - Base);
  end;
end;

{ frees what a closed callback no longer needs }
procedure ReleaseSignature(var Cb: TCb);
begin
  if (Cb.Sig = nil) or (Cb.Running > 0) then Exit;
  HeapNativeCharge(-SignatureBytes(Cb.Sig), False);
  FreeAndNil(Cb.Sig);
end;

{ no Pascal exception unwinds through the native frame below }
procedure RunCallbackGuarded(Id: Integer; var State: TGocciaFFICallbackMachineState; MayRun: Boolean);
var Kept: TActivation;
begin
  { a closed callback's entry, whose slot was released first: this is a stale call }
  if (Id < 0) or (Id > High(Cbs)) or (Cbs[Id].Sig = nil) then Exit;
  Kept := ActivationNow;
  Inc(Cbs[Id].Running);
  try
    RunCallback(Id, State, MayRun);
  except
    on E: Exception do
    begin
      if IsEngineFault(E) then AbortOnEngineFault('<FFI callback>', E);
      { the calls of the callback that it cut short }
      UnwindActivation(Kept);
      { the system refused memory: the run's end, raised again past the native frame, and nothing a script catches }
      if E is EOutOfMemory then CarryHostException
      else ThrowTypeError(E.Message);
      CallbackFailed;
    end;
  end;
  Dec(Cbs[Id].Running);
  { it closed itself }
  if Cbs[Id].Closed then ReleaseSignature(Cbs[Id]);
end;

type
  { why a callback failed, for a caller in another engine: Raised is an exception of the host's own }
  TCbFailure = record
    Failed: Boolean;
    Text: UnicodeString;
    Raised: TObject;
    RaisedAt: CodePointer;
  end;

{ a callback that another engine's call is waiting for, as a native call of its own: its failure is not one of the call
  that this engine may have under way further up the stack. Refusal, unless empty, is why it does not run }
procedure RunCallbackForAnother(Id: Integer; var State: TGocciaFFICallbackMachineState; const Refusal: UnicodeString;
  out Failure: TCbFailure);
var Outer: Integer;
begin
  Failure := Default(TCbFailure);
  if CallDepth >= Length(CallFailed) then SetLength(CallFailed, CallDepth + 8);
  CallFailed[CallDepth] := Refusal <> '';
  Inc(CallDepth);
  Outer := CallLib;
  CallLib := -1;
  RunCallbackGuarded(Id, State, Refusal = '');
  CallLib := Outer;
  Dec(CallDepth);
  { (an async function that failed answers with its promise, so what the host raised in it is all that tells) }
  Failure.Failed := CallFailed[CallDepth] or HostExceptionHeld;
  if not Failure.Failed then Exit;
  Failure.Raised := TakeHostException(Failure.RaisedAt);
  { (the entry further up the stack has a limit's end or a stop to report itself) }
  if Refusal <> '' then Failure.Text := Refusal
  else if AbortKind <> 0 then Failure.Text := AbortErrorName + ': ' + AbortErrorMessage
  else if Failure.Raised = nil then
  begin
    GetElemV(CallPending, MkInt(CallDepth), Pending);
    PushRoot(Pending);
    Pending := VUndefined;
    Failure.Text := ThrownText(RootAt(TempTop - 1));
    PopRoots(1);
  end;
  DefineElemRaw(CallPending, CallDepth, VUndefined);
end;

{ the slots' dispatch hook }
procedure CallbackDispatch(const AContext: Pointer; var AState: TGocciaFFICallbackMachineState);
var Engine: TEngineState; Id: Integer; Use: TEngineUse; Failure: TCbFailure; Refusal: UnicodeString;
begin
  { read first: the callback can close itself }
  Engine := PCbTarget(AContext)^.Engine;
  Id := PCbTarget(AContext)^.Id;
  if Engine = nil then
  begin
    RunCallbackGuarded(Id, AState, True);
    Exit;
  end;
  Engine.BeginUseAnywhere(Use);
  Refusal := '';
  if Use.WithoutEnd then Refusal := StackWithoutEndText;
  if not Use.Nested then
  begin
    if Refusal <> '' then
    begin
      ThrowError('Error', Refusal);
      CallbackFailed;
    end;
    RunCallbackGuarded(Id, AState, Refusal = '');
    Engine.EndUse(Use);
    Exit;
  end;
  RunCallbackForAnother(Id, AState, Refusal, Failure);
  Engine.EndUse(Use);
  { the failure is the caller's now: a host's exception goes on, and a script's error is one of its own }
  if not Failure.Failed then Exit;
  if Failure.Raised <> nil then HoldHostException(Failure.Raised, Failure.RaisedAt)
  else ThrowError('Error', Failure.Text);
  CallbackFailed;
end;

{ callback type D's signature compiled for this platform; False with a RangeError for a layout past its limit }
function CompileCallbackType(D: TGocciaFFITypeDescriptor; out Sig: TGocciaFFICompiledSignature): Boolean;
var Types: array of TGocciaFFITypeDescriptor; I: Integer;
begin
  Sig := nil;
  SetLength(Types, D.CallbackArgumentCount);
  for I := 0 to High(Types) do Types[I] := D.CallbackArgumentAt(I);
  try
    Sig := TGocciaFFICompiledSignature.Create(CurrentFFIABI, Types, D.CallbackReturn);
  except
    on E: EArgumentOutOfRangeException do Exit(ThrowError('RangeError', SErrorFFICallLayoutLimit));
    on E: EArgumentException do Exit(ThrowTypeError(SErrorFFIInvalidCompiledSignature));
  end;
  Result := True;
end;

{ a callback of descriptor D calling Fn: its signature compiled and a native slot taken; False with a RangeError
  for a layout or the slots past their limits }
function NewCallback(D: TGocciaFFITypeDescriptor; Fn: TValue; out Id: Integer): Boolean;
const
  { an entry stays: in Cbs and, once it is free, in FreeCbs }
  ENTRY_BYTES = SizeOf(TCb) + SizeOf(Integer);
var Sig: TGocciaFFICompiledSignature;
  Loc: TGocciaFFIHiddenResultLocation; HSize: NativeUInt; FSize, ArgBytes: LongWord; Code: Pointer; Slot: Integer; Target: PCbTarget;
begin
  PushRoot(Fn);
  try
    if not CompileCallbackType(D, Sig) then Exit(False);
    if not ReserveHeap(SignatureBytes(Sig) + ENTRY_BYTES) then
    begin
      Sig.Free;
      Exit(False);
    end;
    Loc := fhrNone;
    HSize := 0;
    FSize := 0;
    ArgBytes := 0;
    if Sig.ReturnPlanPointer^.UsesHiddenPointer then
    begin
      HSize := Sig.ReturnPlanPointer^.TypeDescriptor.Size;
      case Sig.ABI of
        fabiSysVX64, fabiWin64: Loc := fhrGPR0;
        fabiAAPCS64, fabiDarwinARM64, fabiWinARM64: Loc := fhrDedicated;
        fabiI386Win: Loc := fhrStack0;
      end;
    end;
    {$IF not defined(CPU64)}
    if (Length(Sig.ReturnPlanPointer^.Placements) > 0) and (Sig.ReturnPlanPointer^.Placements[0].Kind = fpkFPR) then
      FSize := Sig.ReturnPlanPointer^.Placements[0].Size;
    if D.CallbackStdcall and (Sig.ABI = fabiI386Win) then ArgBytes := Sig.StackSize;
    {$IFEND}
    if Length(FreeCbs) > 0 then Id := FreeCbs[High(FreeCbs)] else Id := Length(Cbs);
    New(Target);
    Target^.Engine := CurrentEngine;
    Target^.Id := Id;
    try
      Slot := AllocateFFICallbackSlot(Target, Loc, HSize, FSize, ArgBytes, Code);
    except
      on E: EOutOfMemory do
      begin
        Dispose(Target);
        Sig.Free;
        Exit(ThrowError('RangeError', Format(SErrorFFICallbackSlotLimit, [MAX_FFI_CALLBACK_SLOTS])));
      end;
    end;
    if Id < Length(Cbs) then SetLength(FreeCbs, Length(FreeCbs) - 1)
    else
    begin
      SetLength(Cbs, Id + 1);
      HeapNativeCharge(ENTRY_BYTES, True);
    end;
    HeapNativeCharge(SignatureBytes(Sig), False);
    D.AddReference;
    Cbs[Id].Desc := D;
    Cbs[Id].Sig := Sig;
    Cbs[Id].Slot := Slot;
    Cbs[Id].Target := Target;
    Cbs[Id].Code := Code;
    Cbs[Id].Closed := False;
    Cbs[Id].Kept := False;
    Cbs[Id].Running := 0;
    Inc(OpenCbs);
    DefineElemRaw(CbFns, Slot, RootAt(TempTop - 1));
    Result := True;
  finally
    PopRoots(1);
  end;
end;

procedure ReleaseSlot(var Cb: TCb);
begin
  if Cb.Slot < 0 then Exit;
  ReleaseFFICallbackSlot(Cb.Slot);
  Cb.Slot := -1;
  Dec(OpenCbs);
  Dispose(Cb.Target);
  Cb.Target := nil;
end;

{ whether another thread called one of this engine's callbacks since the last look }
function CalledFromForeignThread: Boolean;
var I: Integer;
begin
  Result := False;
  if not FFICallbackThreadViolationPending then Exit;
  for I := 0 to High(Cbs) do
    if (Cbs[I].Slot >= 0) and ConsumeFFICallbackThreadViolation(Cbs[I].Slot) then Result := True;
end;

procedure CloseCallback(Id: Integer);
begin
  if Cbs[Id].Closed then Exit;
  Cbs[Id].Closed := True;
  if Cbs[Id].Slot >= 0 then
  begin
    ConsumeFFICallbackThreadViolation(Cbs[Id].Slot);
    DefineElemRaw(CbFns, Cbs[Id].Slot, VUndefined);
    ReleaseSlot(Cbs[Id]);
  end;
  ReleaseSignature(Cbs[Id]);
end;

function NewCallbackObject(Id: Integer): TValue;
begin
  PushRoot(MkPtr(NewPlainObject(CbProto, 2)));
  DefineOwn(RootAt(TempTop - 1), KCb, MkInt(Id), pfHidden);
  { close is the handle's own, as GocciaScript's: it works whatever its prototype becomes }
  DefineOwn(RootAt(TempTop - 1), AtomOf('close'), CbCloseFn, pfHidden);
  Result := RootAt(TempTop - 1);
  PopRoots(1);
end;

function Cb_Address(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Id: Integer;
begin
  if not CbOf(Args[0], Id) then Exit(ThrowTypeError(SErrorFFICallbackCloseReceiver));
  if Cbs[Id].Closed then Exit(ThrowTypeError(SErrorFFICallbackClosed));
  Res := MkNumber(Double(PtrUInt(Cbs[Id].Code)));
  Result := True;
end;

function Cb_Closed(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Id: Integer;
begin
  if not CbOf(Args[0], Id) then Exit(ThrowTypeError(SErrorFFICallbackCloseReceiver));
  Res := MkBool(Cbs[Id].Closed);
  Result := True;
end;

function Cb_Close(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Id: Integer; Violation: Boolean;
begin
  if not CbOf(Args[0], Id) then Exit(ThrowTypeError(SErrorFFICallbackCloseReceiver));
  Violation := (Cbs[Id].Slot >= 0) and ConsumeFFICallbackThreadViolation(Cbs[Id].Slot);
  CloseCallback(Id);
  Res := VUndefined;
  if Violation then Exit(ThrowTypeError(SErrorFFICallbackForeignThread));
  Result := True;
end;

{ ---------------- FFI.varargs ---------------- }

{ whether A and B are one type: each name of a number type makes a descriptor of its own }
function SameType(A, B: TGocciaFFITypeDescriptor): Boolean; inline;
begin
  Result := (A = B) or ((A.Kind = ftkScalar) and (B.Kind = ftkScalar) and (A.ScalarType = B.ScalarType));
end;

{ the VATypes entry with exactly these types, -1 for none }
function SameVATypes(const Types: array of TGocciaFFITypeDescriptor): Integer;
var I, K: Integer; Same: Boolean;
begin
  for I := 0 to High(VATypes) do
    if Length(VATypes[I]) = Length(Types) then
    begin
      Same := True;
      for K := 0 to High(Types) do
        if not SameType(VATypes[I][K], Types[K]) then begin Same := False; Break; end;
      if Same then Exit(I);
    end;
  Result := -1;
end;

function FFI_VarArgs(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var TL, VL, Bytes: Int64; I, Id: Integer; E: TValue; Types: array of TGocciaFFITypeDescriptor;
begin
  if Argc < 2 then Exit(ThrowTypeError(SErrorFFIVarArgsRequiresArrays));
  if not IsObject(Args[1]) or (ObjOf(Args[1])^.OKind <> okArray) or not IsObject(Args[2]) or
     (ObjOf(Args[2])^.OKind <> okArray) then Exit(ThrowTypeError(SErrorFFIVarArgsArrays));
  TL := ArrayLength(ObjOf(Args[1]));
  VL := ArrayLength(ObjOf(Args[2]));
  if TL <> VL then Exit(ThrowTypeError(SErrorFFIVarArgsLength));
  if TL > MAX_FFI_ARGS then Exit(ThrowError('RangeError', Format(SErrorFFIVarArgsLimit, [MAX_FFI_ARGS])));
  SetLength(Types, TL);
  Result := False;
  try
    for I := 0 to TL - 1 do
    begin
      if not GetElemV(Args[1], MkInt(I), E) then Exit;
      if not ParseType(E, tpBoundArgument, Types[I]) then Exit;
    end;
    { the values as they are now }
    PushRoot(MkPtr(NewArray(0, VL)));
    try
      for I := 0 to VL - 1 do
      begin
        if not GetElemV(Args[2], MkInt(I), E) then Exit;
        DefineElemRaw(RootAt(TempTop - 1), I, E);
      end;
      { the same type list as an earlier varargs() is that entry (a call in a loop makes no new one each time) }
      Id := SameVATypes(Types);
      if Id < 0 then
      begin
        Bytes := SizeOf(Pointer) + DynBytes(TL, SizeOf(Pointer));
        for I := 0 to TL - 1 do Inc(Bytes, NamedTypeBytes(Types[I]));
        if not ReserveHeap(Bytes) then Exit;
        Id := Length(VATypes);
        SetLength(VATypes, Id + 1);
        HeapNativeCharge(Bytes, True);
        VATypes[Id] := Types;
        Types := nil;
      end;
      PushRoot(MkPtr(NewPlainObject(VAProto, 2)));
      DefineOwn(RootAt(TempTop - 1), KVA, MkInt(Id), pfHidden);
      DefineOwn(RootAt(TempTop - 1), KVAVals, RootAt(TempTop - 2), pfHidden);
      Res := RootAt(TempTop - 1);
      PopRoots(1);
      Result := True;
    finally
      PopRoots(1);
    end;
  finally
    for I := 0 to High(Types) do
      if Assigned(Types[I]) then Types[I].ReleaseReference;
  end;
end;

{ ---------------- bound functions ---------------- }

function PromoteVariadic(T: TGocciaFFITypeDescriptor): TGocciaFFITypeDescriptor;
begin
  if T.Kind = ftkScalar then
    case T.ScalarType of
      fftBool, fftI8, fftI16, fftU8, fftU16: Exit(TGocciaFFITypeDescriptor.CreateScalar(fftI32));
      fftF32: Exit(TGocciaFFITypeDescriptor.CreateScalar(fftF64));
    end;
  T.AddReference;
  Result := T;
end;

function IsPointerType(T: TGocciaFFITypeDescriptor): Boolean; inline;
begin
  Result := (T.Kind = ftkScalar) and (T.ScalarType = fftPointer);
end;

{ a variadic value written at Data as T, widened there as C promotes it (PromoteVariadic) }
procedure WidenVariadic(T: TGocciaFFITypeDescriptor; Data: PByte);
begin
  if T.Kind <> ftkScalar then Exit;
  case T.ScalarType of
    fftBool, fftU8: PLongInt(Data)^ := PByte(Data)^;
    fftI8: PLongInt(Data)^ := PShortInt(Data)^;
    fftI16: PLongInt(Data)^ := PSmallInt(Data)^;
    fftU16: PLongInt(Data)^ := PWord(Data)^;
    fftF32: PDouble(Data)^ := PSingle(Data)^;
  end;
end;

{ the call of a bound native function or a function pointer. The arguments marshal in two passes: first the numbers and
  what can run script (a string's conversion) or allocate (a callback), then the addresses and bytes of buffers and
  aggregates, which no script runs between, so no collection can move a buffer whose address was taken. A call that can
  call back into script (a callback passed, or any open) runs a minor collection first, so the buffers it passes are in
  the old space, which never moves. }
function Bound_Call(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Id, I, N, Fixed, Lib, ResultLib, OuterLib, CbId, VAId: Integer; B: ^TBound; Sig, CallSig: TGocciaFFICompiledSignature;
  ArgData, ResultStorage: TBytes; Strs: array of TBytes; TempCbs: array of Integer; T, AT: TGocciaFFITypeDescriptor;
  S, V, Tail: TValue; P: PByte; Q: Pointer; Combined: array of TGocciaFFITypeDescriptor; Name: UnicodeString;
  HasCallbacks, Failed: Boolean; TailRoot: Integer; PassedCbs, PassedFns: array of Integer; Held: TExternalBytesHeld;
  Place: TPlace; Data: PByte;

  { the variadic tail is read from its root slot: a collection (CollectMinor before pass 2, or one a conversion
    runs) moves the array and updates the slot, not the local Tail }
  function ArgValue(I: Integer): TValue;
  begin
    if I < Fixed then Result := Args[I + 1] else GetElemV(RootAt(TailRoot), MkInt(I - Fixed), Result);
  end;

  function CanCall: Boolean;
  begin
    if (Lib >= 0) and Libs[Lib].IsClosed then
      Exit(ThrowTypeError(Format(SErrorFFICallLibraryClosed, [Name])));
    Result := TieOpen(Lib);
  end;

begin
  Id := NativeData;
  B := @Bounds[Id];
  Sig := B^.Sig;
  Lib := B^.Lib;
  Name := B^.Name;
  if not CanCall then Exit(False);
  { what a function pointer without a library returns belongs to none }
  if Lib < 0 then ResultLib := -1 else ResultLib := Lib;
  Fixed := Sig.ArgumentCount;
  if Argc < Fixed then Exit(ThrowTypeError(Format(SErrorFFIFuncArgCount, [Name, Fixed, Argc])));
  CallSig := nil;
  Tail := VUndefined;
  N := Fixed;
  if B^.Variadic then
  begin
    if (Argc <> Fixed + 1) or not InternalOf(Args[Fixed + 1], KVA, S) then
      Exit(ThrowTypeError(Format(SErrorFFIVariadicTailRequired, [Name])));
    VAId := Trunc(NumOf(S));
    InternalOf(Args[Fixed + 1], KVAVals, Tail);
    N := Fixed + Length(VATypes[VAId]);
    if N > MAX_FFI_ARGS then
      Exit(ThrowError('RangeError', Format(SErrorFFIVariadicArgumentLimit, [Name, MAX_FFI_ARGS])));
    SetLength(Combined, N);
    for I := 0 to Fixed - 1 do Combined[I] := Sig.ArgumentTypeAt(I);
    try
      for I := 0 to High(VATypes[VAId]) do Combined[Fixed + I] := PromoteVariadic(VATypes[VAId][I]);
      try
        CallSig := TGocciaFFICompiledSignature.Create(CurrentFFIABI, Combined, Sig.ReturnPlanPointer^.TypeDescriptor,
          Fixed);
      except
        on E: EArgumentOutOfRangeException do Exit(ThrowError('RangeError', SErrorFFICallLayoutLimit));
        on E: EArgumentException do Exit(ThrowTypeError(SErrorFFIInvalidCompiledSignature));
      end;
    finally
      for I := Fixed to High(Combined) do
        if Assigned(Combined[I]) then Combined[I].ReleaseReference;
    end;
    Sig := CallSig;
  end;
  PushRoot(Tail);
  TailRoot := TempTop - 1;
  SetLength(TempCbs, 0);
  SetLength(PassedCbs, 0);
  try
    SetLength(ArgData, Sig.ArgumentDataSize + 1);
    SetLength(ResultStorage, Sig.ReturnPlanPointer^.TypeDescriptor.Size + FFI_BUFFER_ALIGNMENT);
    SetLength(Strs, N);
    HasCallbacks := False;
    Place.Kind := pkArgument;
    Place.Bound := Id;
    Place.Desc := nil;
    { pass 1: the conversions }
    for I := 0 to N - 1 do
    begin
      T := Sig.ArgumentTypeAt(I);
      if T.IsAggregate or IsPointerType(T) then Continue;
      V := ArgValue(I);
      if T.Kind = ftkCallback then
      begin
        { C's own function, as its address: calling it enters no script }
        if IsFunctionPointer(V, T, CbId) then
        begin
          if not TieOpen(Bounds[CbId].Lib) then Exit(False);
          SetLength(PassedFns, Length(PassedFns) + 1);
          PassedFns[High(PassedFns)] := CbId;
          Move(Bounds[CbId].Symbol, ArgData[Sig.ArgumentDataOffset(I)], SizeOf(Pointer));
          Continue;
        end;
        HasCallbacks := True;
        if CbOf(V, CbId) then
        begin
          if Cbs[CbId].Desc <> T then Exit(ThrowTypeError(SErrorFFICallbackArgumentType));
          if Cbs[CbId].Closed then Exit(ThrowTypeError(SErrorFFICallbackClosed));
        end
        else if IsCallable(V) then
        begin
          { call-scoped: closed when the call returns }
          if not NewCallback(T, V, CbId) then Exit(False);
          SetLength(TempCbs, Length(TempCbs) + 1);
          TempCbs[High(TempCbs)] := CbId;
        end
        else
          Exit(ThrowTypeError(SErrorFFICallbackArgumentValue));
        SetLength(PassedCbs, Length(PassedCbs) + 1);
        PassedCbs[High(PassedCbs)] := CbId;
        Move(Cbs[CbId].Code, ArgData[Sig.ArgumentDataOffset(I)], SizeOf(Pointer));
        Continue;
      end;
      if T.Kind = ftkNullable then
      begin
        Q := nil;
        if V <> VNull then
        begin
          if not IsString(V) or not TryEncodeFFIUTF8String(StrToUnicode(StrOf(V)), Strs[I]) then
            Exit(ThrowTypeError(SErrorFFINullableUTF8StringArgument));
          Q := @Strs[I][0];
        end;
        Move(Q, ArgData[Sig.ArgumentDataOffset(I)], SizeOf(Pointer));
        Continue;
      end;
      { a variadic value is checked as the type the script gave, then widened to the one C receives }
      if I >= Fixed then T := VATypes[VAId][I - Fixed];
      Place.Index := I;
      Data := @ArgData[Sig.ArgumentDataOffset(I)];
      if not MarshalScalar(T, V, Place, Data, Strs[I]) then Exit(False);
      if I >= Fixed then WidenVariadic(T, Data);
    end;
    { a conversion may have run script, which can close the library or a callback }
    if not CanCall then Exit(False);
    for I := 0 to High(PassedCbs) do
      if Cbs[PassedCbs[I]].Closed then Exit(ThrowTypeError(SErrorFFICallbackClosed));
    for I := 0 to High(PassedFns) do
      if not TieOpen(Bounds[PassedFns[I]].Lib) then Exit(False);
    { native code can enter script through a callback this call passes or one that was open before it, also one of another
      engine's, whose script can call this engine through the host }
    if HasCallbacks or (OpenCbs > 0) then CollectMinor;
    { pass 2: the addresses and the aggregates' bytes }
    for I := 0 to N - 1 do
    begin
      T := Sig.ArgumentTypeAt(I);
      if T.IsAggregate then
      begin
        V := ArgValue(I);
        if not InternalOf(V, KAgg, S) then Exit(ThrowTypeError(SErrorFFIAggregateArgumentValue));
        if not AggValueData(V, AT, P) then Exit(False);
        if AT <> T then Exit(ThrowTypeError(SErrorFFIAggregateArgumentType));
        Move(P^, ArgData[Sig.ArgumentDataOffset(I)], T.Size);
      end
      else if IsPointerType(T) then
      begin
        Place.Index := I;
        if not PointerArg(ArgValue(I), Place, Q) then Exit(False);
        Move(Q, ArgData[Sig.ArgumentDataOffset(I)], SizeOf(Pointer));
        { an embedder's bytes stay alive for the call, whatever a callback does to the buffer (a detach drops the
          buffer's own reference) }
        HoldExternalBytes(ArgValue(I), Held);
      end;
    end;
    { the call, its callbacks' first failure rethrown after it returns }
    if CallDepth >= Length(CallFailed) then SetLength(CallFailed, CallDepth + 8);
    CallFailed[CallDepth] := False;
    Inc(CallDepth);
    OuterLib := CallLib;
    CallLib := ResultLib;
    try
      FFIInvokeCompiled(Bounds[Id].Symbol, Sig, @ArgData[0], FFIAlignBuffer(@ResultStorage[0]));
    finally
      CallLib := OuterLib;
      Dec(CallDepth);
    end;
    Failed := CallFailed[CallDepth];
    if Failed then
    begin
      GetElemV(CallPending, MkInt(CallDepth), Pending);
      DefineElemRaw(CallPending, CallDepth, VUndefined);
      Exit(False);
    end;
    if CalledFromForeignThread then Exit(ThrowTypeError(SErrorFFICallbackForeignThread));
    T := Sig.ReturnPlanPointer^.TypeDescriptor;
    { a new root aggregate holding the bytes, its pointer fields tied to the library }
    if T.IsAggregate then Exit(CopyNativeAggregate(T, FFIAlignBuffer(@ResultStorage[0]), ResultLib, Res));
    if T.Kind = ftkCallback then
    begin
      Move(FFIAlignBuffer(@ResultStorage[0])^, Q, SizeOf(Pointer));
      if not TieOpen(ResultLib) then Exit(False);
      Exit(FunctionPointer(Q, T, ResultLib, Res));
    end;
    Result := UnmarshalScalar(T, FFIAlignBuffer(@ResultStorage[0]), ResultLib, Res);
  finally
    PopRoots(1);
    for I := 0 to High(TempCbs) do
    begin
      CloseCallback(TempCbs[I]);
      { a call-scoped callback has no handle a script holds: its entry is reused (NewCallback), unless a function
        pointer leads to it }
      Cbs[TempCbs[I]].Desc.ReleaseReference;
      Cbs[TempCbs[I]].Desc := nil;
      if Cbs[TempCbs[I]].Kept then Continue;
      SetLength(FreeCbs, Length(FreeCbs) + 1);
      FreeCbs[High(FreeCbs)] := TempCbs[I];
    end;
    CallSig.Free;
  end;
end;

{ ---------------- function pointers ---------------- }

{ whether V is a function pointer of callback type T (nil: of any), Id its index in Bounds }
function IsFunctionPointer(V: TValue; T: TGocciaFFITypeDescriptor; out Id: Integer): Boolean;
var O: PObj;
begin
  if not IsObject(V) then Exit(False);
  O := ObjOf(V);
  if (O^.OKind <> okNative) or (O^.Native <> Pointer(@Bound_Call)) then Exit(False);
  Id := O^.Pad and MAX_NATIVE_DATA;
  Result := (Bounds[Id].Desc >= 0) and ((T = nil) or (Descs[Bounds[Id].Desc] = T));
end;

{ the chain of PtrHeads a function pointer is in }
function PtrChain(Address: Pointer; Desc, Lib: Integer): Integer;
var H: QWord;
begin
  H := (QWord(PtrUInt(Address)) shr 2) xor (QWord(LongWord(Desc)) shl 20) xor (QWord(LongWord(Lib)) shl 40);
  H := H xor (H shr 29) xor (H shr 13);
  Result := H and QWord(High(PtrHeads));
end;

{ the function that calls the native code at Address as callback type T, null for a null pointer. The same address,
  type and tie give the same function, so reading a field again makes nothing new }
function FunctionPointer(Address: Pointer; T: TGocciaFFITypeDescriptor; Lib: Integer; var Res: TValue): Boolean;
const
  { (PtrHeads holds up to two chains for each) }
  ENTRY_BYTES = SizeOf(TBound) + 2 * SizeOf(Integer);
var B, Desc, I, C: Integer; F: TValue;
begin
  if Address = nil then
  begin
    Res := VNull;
    Exit(True);
  end;
  Lib := CallbackTie(Address, Lib);
  { a callback is called as the type it was made with, never as another: C can have kept the code of one that closed }
  if (Lib <= -2) and (Lib <> TIE_NO_CALLBACK) and (Cbs[-2 - Lib].Desc <> T) then Lib := TIE_NO_CALLBACK;
  Desc := DescIdOf(T);
  if PtrHeads = nil then
  begin
    SetLength(PtrHeads, 16);
    for I := 0 to High(PtrHeads) do PtrHeads[I] := -1;
  end;
  B := PtrHeads[PtrChain(Address, Desc, Lib)];
  while B >= 0 do
  begin
    if (Bounds[B].Symbol = Address) and (Bounds[B].Desc = Desc) and (Bounds[B].Lib = Lib) then
    begin
      GetElemV(PtrFns, MkInt(B), Res);
      Exit(True);
    end;
    B := Bounds[B].Next;
  end;
  B := Length(Bounds);
  if B > MAX_NATIVE_DATA then Exit(ThrowError('RangeError', Format(SErrorFFIBindingLimit, [MAX_NATIVE_DATA + 1])));
  if Desc > High(DescSigs) then SetLength(DescSigs, Length(Descs));
  if DescSigs[Desc] = nil then
  begin
    if not CompileCallbackType(T, DescSigs[Desc]) then Exit(False);
    if not CountRecord(SignatureBytes(DescSigs[Desc]), True) then
    begin
      FreeAndNil(DescSigs[Desc]);
      Exit(False);
    end;
  end;
  if not ReserveHeap(ENTRY_BYTES) then Exit(False);
  SetLength(Bounds, B + 1);
  HeapNativeCharge(ENTRY_BYTES, True);
  Bounds[B].Sig := DescSigs[Desc];
  Bounds[B].Lib := Lib;
  Bounds[B].Name := 'pointer';
  Bounds[B].Variadic := False;
  Bounds[B].Desc := Desc;
  { without its address, which it gets once it is whole, the entry is never found: the memory for the rest may be refused }
  F := NewNativeFunctionData(Bound_Call, '', Bounds[B].Sig.ArgumentCount, B);
  PushRoot(F);
  SetProto(ObjOf(RootAt(TempTop - 1)), PtrFnProto);
  DefineElemRaw(PtrFns, B, RootAt(TempTop - 1));
  if PtrCount >= Length(PtrHeads) then
  begin
    SetLength(PtrHeads, 2 * Length(PtrHeads));
    for I := 0 to High(PtrHeads) do PtrHeads[I] := -1;
    for I := 0 to B - 1 do
      if Bounds[I].Desc >= 0 then
      begin
        C := PtrChain(Bounds[I].Symbol, Bounds[I].Desc, Bounds[I].Lib);
        Bounds[I].Next := PtrHeads[C];
        PtrHeads[C] := I;
      end;
  end;
  C := PtrChain(Address, Desc, Lib);
  Bounds[B].Next := PtrHeads[C];
  PtrHeads[C] := B;
  Bounds[B].Symbol := Address;
  Inc(PtrCount);
  Res := RootAt(TempTop - 1);
  PopRoots(1);
  Result := True;
end;

{ the address getter every function pointer inherits }
function Fn_Address(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Id: Integer;
begin
  if not IsFunctionPointer(Args[0], nil, Id) then Exit(ThrowTypeError(SErrorFFIFunctionPointerReceiver));
  if not TieOpen(Bounds[Id].Lib) then Exit(False);
  Res := MkNumber(Double(PtrUInt(Bounds[Id].Symbol)));
  Result := True;
end;

{ ---------------- signatures ---------------- }

{ a type of a signature or an aggregate: a scalar type's name or a descriptor object (referenced for the caller) }
function ParseType(V: TValue; Position: TTypePosition; out AType: TGocciaFFITypeDescriptor): Boolean;
var Name: UnicodeString; Scalar: TGocciaFFIType; D: TGocciaFFITypeDescriptor;
begin
  AType := nil;
  if TypeOf(V, D) then
  begin
    if (D.Kind = ftkNullable) and (Position <> tpBoundArgument) then Exit(ThrowTypeError(SErrorFFINullableArgumentOnly));
    D.AddReference;
    AType := D;
    Exit(True);
  end;
  if not IsString(V) then Exit(ThrowTypeError(SErrorFFITypeDescriptorExpected));
  Name := StrToUnicode(StrOf(V));
  Scalar := ParseFFIType(Name);
  if (Scalar = fftVoid) and (Name <> FFI_TYPE_VOID) then Exit(ThrowTypeError(Format(SErrorFFIUnknownType, [Name])));
  {$IF not defined(CPU64)}
  if Scalar in [fftI64, fftU64] then Exit(ThrowTypeError(SErrorFFI64BitType32Bit));
  {$ENDIF}
  if (Scalar = fftVoid) and not (Position in [tpBoundReturn, tpCallbackReturn]) then
    Exit(ThrowTypeError(SErrorFFIVoidReturnOnly));
  AType := TGocciaFFITypeDescriptor.CreateScalar(Scalar);
  Result := True;
end;

{ a signature's args (an array, or absent) and returns (absent: void) parsed for Positions; Variadic its variadic
  flag (a boolean, or absent) }
function ParseArgsAndReturn(SigV: TValue; ArgPos, RetPos: TTypePosition; MaxArgs: Integer;
  const MaxMessage, ArgsMessage: UnicodeString; out Types: TFFITypeArray; out Ret: TGocciaFFITypeDescriptor;
  out Variadic: Boolean): Boolean;
var ArgsV, RetV, E: TValue; N, I: Integer; Len: Int64;
begin
  Ret := nil;
  Variadic := False;
  SetLength(Types, 0);
  Result := False;
  PushRoot(SigV);
  try
    if not GetV(RootAt(TempTop - 1), AtomOf('args'), ArgsV) then Exit;
    if IsObject(ArgsV) and (ObjOf(ArgsV)^.OKind = okArray) then
    begin
      PushRoot(ArgsV);
      try
        Len := ArrayLength(ObjOf(RootAt(TempTop - 1)));
        if Len > MaxArgs then Exit(ThrowTypeError(Format(MaxMessage, [MaxArgs])));
        N := Len;
        SetLength(Types, N);
        for I := 0 to N - 1 do
        begin
          if not GetElemV(RootAt(TempTop - 1), MkInt(I), E) then Exit;
          if not ParseType(E, ArgPos, Types[I]) then Exit;
        end;
      finally
        PopRoots(1);
      end;
    end
    else if ArgsV <> VUndefined then
      Exit(ThrowTypeError(ArgsMessage));
    if not GetV(RootAt(TempTop - 1), AtomOf('returns'), RetV) then Exit;
    if RetV = VUndefined then Ret := TGocciaFFITypeDescriptor.CreateScalar(fftVoid)
    else if not ParseType(RetV, RetPos, Ret) then Exit;
    if not GetV(RootAt(TempTop - 1), AtomOf('variadic'), E) then Exit;
    if E <> VUndefined then
    begin
      if (E <> VTrue) and (E <> VFalse) then Exit(ThrowTypeError(SErrorFFIVariadicFlagBoolean));
      Variadic := E = VTrue;
    end;
    Result := True;
  finally
    PopRoots(1);
  end;
end;

procedure ReleaseTypes(const Types: TFFITypeArray; Ret: TGocciaFFITypeDescriptor);
var I: Integer;
begin
  if Assigned(Ret) then Ret.ReleaseReference;
  for I := 0 to High(Types) do
    if Assigned(Types[I]) then Types[I].ReleaseReference;
end;

{ bind's signature (an object with args, returns and variadic) compiled for this platform }
function ParseSignature(SigV: TValue; out Sig: TGocciaFFICompiledSignature; out Variadic: Boolean): Boolean;
var Types: TFFITypeArray; Ret: TGocciaFFITypeDescriptor;
begin
  Sig := nil;
  if not IsObject(SigV) then Exit(ThrowTypeError(SErrorFFIBindSigObject));
  Result := False;
  try
    if not ParseArgsAndReturn(SigV, tpBoundArgument, tpBoundReturn, MAX_FFI_ARGS, SErrorFFIMaxArguments,
       SErrorFFISigArgsMustBeArray, Types, Ret, Variadic) then Exit;
    try
      Sig := TGocciaFFICompiledSignature.Create(CurrentFFIABI, Types, Ret);
    except
      on E: EArgumentOutOfRangeException do Exit(ThrowError('RangeError', SErrorFFICallLayoutLimit));
      on E: EArgumentException do Exit(ThrowTypeError(SErrorFFIInvalidCompiledSignature));
    end;
    Result := True;
  finally
    ReleaseTypes(Types, Ret);
  end;
end;

{ FFI.callback(signature): a callback descriptor. Its stdcall (a boolean, or absent) matters on 32-bit Windows only }
function FFI_Callback(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Types: TFFITypeArray; Ret, D: TGocciaFFITypeDescriptor; Variadic: Boolean; Std: TValue;
begin
  if Argc < 1 then Exit(ThrowTypeError(SErrorFFICallbackRequiresDefinition));
  if not IsObject(Args[1]) or (ObjOf(Args[1])^.OKind = okArray) then
    Exit(ThrowTypeError(SErrorFFICallbackDefinitionObject));
  Result := False;
  try
    if not ParseArgsAndReturn(Args[1], tpCallbackArgument, tpCallbackReturn, MAX_FFI_ARGS,
       SErrorFFIMaxCallbackArguments, SErrorFFICallbackArgsArray, Types, Ret, Variadic) then Exit;
    if Variadic then Exit(ThrowTypeError(SErrorFFICallbackVariadicUnsupported));
    if not GetV(Args[1], AtomOf('stdcall'), Std) then Exit;
    if (Std <> VUndefined) and (Std <> VTrue) and (Std <> VFalse) then
      Exit(ThrowTypeError(SErrorFFICallbackStdcallBoolean));
    try
      D := TGocciaFFITypeDescriptor.CreateCallback(Types, Ret, Std = VTrue);
    except
      on E: Exception do
      begin
        if IsEngineFault(E) then raise;
        Exit(ThrowTypeError(E.Message));
      end;
    end;
    Result := NewTypeObject(D, Res);
  finally
    ReleaseTypes(Types, Ret);
  end;
end;

{ FFI.nullable("utf8string") }
function FFI_Nullable(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var E, D: TGocciaFFITypeDescriptor;
begin
  if Argc < 1 then Exit(ThrowTypeError(SErrorFFINullableRequiresType));
  if not ParseType(Args[1], tpBoundArgument, E) then Exit(False);
  try
    if (E.Kind <> ftkScalar) or (E.ScalarType <> fftUTF8String) then Exit(ThrowTypeError(SErrorFFINullableUTF8StringOnly));
    try
      D := TGocciaFFITypeDescriptor.CreateNullable(E);
    except
      on Ex: Exception do
      begin
        if IsEngineFault(Ex) then raise;
        Exit(ThrowTypeError(Ex.Message));
      end;
    end;
  finally
    E.ReleaseReference;
  end;
  Result := NewTypeObject(D, Res);
end;

{ ---------------- FFILibrary ---------------- }

function Lib_Bind(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Id, B, I: Integer; Bytes: Int64; Name: UnicodeString; Sig: TGocciaFFICompiledSignature; Sym: Pointer;
  Variadic: Boolean;
begin
  if not LibOf(Args[0], Id) then Exit(ThrowTypeError(SErrorFFIBindRequiresLibrary));
  if Libs[Id].IsClosed then Exit(ThrowTypeError(SErrorFFIBindLibraryClosed));
  if not TextOf(ArgOf(Args, Argc, 1), Name) then Exit(False);
  if Argc < 2 then Exit(ThrowTypeError(SErrorFFIBindRequiresNameAndSig));
  if not ParseSignature(Args[2], Sig, Variadic) then Exit(False);
  try
    Sym := Libs[Id].FindSymbol(Name);
  except
    on E: Exception do
    begin
      if IsEngineFault(E) then raise;
      Sig.Free;
      Exit(ThrowTypeError(E.Message));
    end;
  end;
  B := Length(Bounds);
  { a bound function finds its binding through its native data }
  if B > MAX_NATIVE_DATA then
  begin
    Sig.Free;
    Exit(ThrowError('RangeError', Format(SErrorFFIBindingLimit, [MAX_NATIVE_DATA + 1])));
  end;
  Bytes := SizeOf(TBound) + DynBytes(Length(Name), SizeOf(WideChar)) + SignatureBytes(Sig) +
    NamedTypeBytes(Sig.ReturnPlanPointer^.TypeDescriptor);
  for I := 0 to Sig.ArgumentCount - 1 do Inc(Bytes, NamedTypeBytes(Sig.ArgumentTypeAt(I)));
  if not ReserveHeap(Bytes) then
  begin
    Sig.Free;
    Exit(False);
  end;
  SetLength(Bounds, B + 1);
  HeapNativeCharge(Bytes, True);
  Bounds[B].Symbol := Sym;
  Bounds[B].Sig := Sig;
  Bounds[B].Lib := Id;
  Bounds[B].Name := Name;
  Bounds[B].Variadic := Variadic;
  Bounds[B].Desc := -1;
  Bounds[B].Next := -1;
  Res := NewNativeFunctionData(Bound_Call, Name, Sig.ArgumentCount, B);
  Result := True;
end;

function Lib_Symbol(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Id: Integer; Name: UnicodeString; Sym: Pointer;
begin
  if not LibOf(Args[0], Id) then Exit(ThrowTypeError(SErrorFFISymbolRequiresLibrary));
  if Libs[Id].IsClosed then Exit(ThrowTypeError(SErrorFFISymbolLibraryClosed));
  if Argc < 1 then Exit(ThrowTypeError(SErrorFFISymbolRequiresName));
  if not TextOf(Args[1], Name) then Exit(False);
  try
    Sym := Libs[Id].FindSymbol(Name);
  except
    on E: Exception do
    begin
      if IsEngineFault(E) then raise;
      Exit(ThrowTypeError(E.Message));
    end;
  end;
  Res := NewPointer(Sym, Id);
  Result := True;
end;

function Lib_Close(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Id: Integer;
begin
  if not LibOf(Args[0], Id) then Exit(ThrowTypeError(SErrorFFICloseRequiresLibrary));
  Libs[Id].Close;
  Res := VUndefined;
  Result := True;
end;

function Lib_Path(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Id: Integer;
begin
  if not LibOf(Args[0], Id) then Exit(ThrowTypeError(SErrorFFIPathRequiresLibrary));
  Res := StrFromUnicode(Libs[Id].Path);
  Result := True;
end;

function Lib_Closed(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Id: Integer;
begin
  if not LibOf(Args[0], Id) then Exit(ThrowTypeError(SErrorFFIClosedRequiresLibrary));
  Res := MkBool(Libs[Id].IsClosed);
  Result := True;
end;

{ ---------------- FFI.open ---------------- }

{ True when Path names a library without any directory part }
function IsBareLibraryName(const Path: UnicodeString): Boolean;
begin
  Result := (Pos('/', Path) = 0) {$IFDEF MSWINDOWS} and (Pos('\', Path) = 0) and (Pos(':', Path) = 0){$ENDIF};
end;

function AuditOpen(Allow: Boolean; const Subject, Reason: UnicodeString): Boolean;
begin
  Result := AuditDecision(akFFIOpen, Allow, Subject, Reason);
end;

{$IFDEF LINUX}
{ Name: the name by which the loader opens the file of descriptor Fd; False when the file cannot be asked for its
  identity. glibc keeps a library's name while it is loaded and answers a later load of that name with it, without
  opening the file. /proc/self/fd/N alone would therefore give the next library to get descriptor N the first one's
  code. So the name also carries the file's device and inode number, by which glibc itself tells files apart: one step
  for each bit, "/." for a 1 and "/" for a 0, neither of which leads anywhere else }
function LoaderNameOf(Fd: LongInt; out Name: UnicodeString): Boolean;
var Info: TStat; Id: array[0..1] of QWord; I, Bit: Integer;
begin
  if FpFStat(Fd, Info) <> 0 then Exit(False);
  Id[0] := QWord(Info.st_dev);
  Id[1] := QWord(Info.st_ino);
  Name := '/proc/self';
  for I := 0 to 1 do
    for Bit := 0 to 63 do
      if (Id[I] shr Bit) and 1 <> 0 then Name := Name + '/.' else Name := Name + '/';
  Name := Name + '/fd/' + IntToStr(Fd);
  Result := True;
end;
{$ENDIF}

{ FFI.open judges the library's canonical path, then loads it. On Linux the file is opened first and the kernel's
  path for that descriptor judged, and the loader maps the descriptor itself (LoaderNameOf), so what is loaded
  is what was judged; elsewhere the path is judged again after the load (GocciaScript's FFIOpen). }
function FFI_Open(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
const
  NOT_COVERED_REASON = 'the ffi capability does not cover this library';
  CHANGED_REASON = 'the library changed between the ffi check and the load';
  UNRESOLVED_REASON = 'the library''s real path ' + HOST_REAL_PATH_UNKNOWN_CLAUSE + ', so no ffi scope describes it';
  {$IFDEF LINUX}
  PATH_NOT_UTF8_REASON = 'the opened library''s own path is not UTF-8, so no ffi scope describes it';
  { also how deep LoadNeeded goes; what is left out, the loader looks for }
  MAX_NEEDED_LIBRARIES = 512;
type
  { a library that LoadNeeded met; Handle stays NilHandle for the one that is opened and for one that does not load }
  TNeededLibrary = record
    Path: UnicodeString;
    Handle: TLibHandle;
  end;
  {$ENDIF}
var LibPath, ShownLib, RawLoadPath, LoadPath, URLPath, PinnedLoadPath, PinnedPath, Reported, Detail: UnicodeString;
  PathRefusal: UnicodeString;
  Allowed, IsBare: Boolean; Bytes: Int64;
  Guard: TGocciaFFILibraryGuard; Id: Integer; O: PObj; Resolver: TModuleResolver; IsProvider: Boolean;
  LibBytes: TBytes; ReadErr, WinPinned: string;
  {$IFDEF LINUX}Fd: LongInt; PinnedBytes: RawByteString; Needed: array of TNeededLibrary; NeededError: UnicodeString;{$ENDIF}
  {$IFDEF MSWINDOWS}Pin: THandle; HoldingPin: Boolean;{$ENDIF}

  function Deny(const Suggestion, Reason: UnicodeString): Boolean;
  begin
    if not AuditOpen(False, LibPath, Reason) then Exit(False);
    Result := ThrowPermissionDenied(ShownLib, Suggestion);
  end;

  { ADR 0122: a library inside a provider package must be the bytes its lockfile pins (read through the pinned
    descriptor or handle where the platform has one; that fixes which file loads, not its contents) }
  function VerifyProvider(const Path: UnicodeString; BytesRead: Boolean): Boolean;
  begin
    if not BytesRead then Exit(ThrowTypeError('Failed to load library: ' + ShownLib));
    try
      TGocciaModuleResolver(Resolver).VerifyProviderContent(UTF8Encode(Path), LibBytes);
    except
      on E: Exception do
      begin
        if IsEngineFault(E) then raise;
        if not AuditOpen(False, LibPath, UTF8Decode(E.Message)) then Exit(False);
        Exit(ThrowTypeError(UTF8Decode(E.Message)));
      end;
    end;
    Result := True;
  end;

  {$IFDEF LINUX}
  { notes the file open as AFd in Needed; False for one that is there already, as in a circle, or past the limit }
  function NoteNeeded(AFd: LongInt): Boolean;
  var Path: UnicodeString; Index: Integer;
  begin
    if Length(Needed) >= MAX_NEEDED_LIBRARIES then Exit(False);
    Path := HostPathFromUTF8Bytes(fpReadLink(RawByteString('/proc/self/fd/' + IntToStr(AFd))));
    for Index := 0 to High(Needed) do
      if Needed[Index].Path = Path then Exit(False);
    SetLength(Needed, Length(Needed) + 1);
    Needed[High(Needed)].Path := Path;
    Result := True;
  end;

  { loads what the library open as AFd, from Directory, needs from its run path (Goccia.FFI.NeededLibraries), each after
    what it needs itself. One inside a provider package is checked against its pin before what it says is used, and is
    checked, read and loaded through one descriptor, as the library itself. One that does not load is left out; when
    the library does not load either, NeededError says why: the loader would only name the one that is missing to it }
  function LoadNeeded(AFd: LongInt; const Directory: UnicodeString; const ChainPaths: TArray<UnicodeString>): Boolean;
  var Name, Path: UnicodeString; NeededFile: THandle; Needs: TLibraryNeeds; Pinned: Boolean; Index: Integer;
  begin
    if not NoteNeeded(AFd) or not ReadNeeds(THandle(AFd), Directory, Needs) then Exit(True);
    for Name in Needs.Names do
    begin
      if not OpenNeeded(Name, Needs, ChainPaths, Path, NeededFile) then Continue;
      try
        Pinned := IsProvider and TGocciaModuleResolver(Resolver).IsProviderPackagePath(UTF8Encode(Path));
        if Pinned and not VerifyProvider(Path, ReadHostHandleBytes(NeededFile, LibBytes, ReadErr)) then Exit(False);
        Index := Length(Needed);
        if not LoadNeeded(LongInt(NeededFile), ExtractFileDir(Path), Concat(Needs.RPaths, ChainPaths)) then Exit(False);
        if (Index = Length(Needed)) or (Pinned and not LoaderNameOf(LongInt(NeededFile), Path)) then Continue;
        Needed[Index].Handle := LoadLibrary(Path);
        if (Needed[Index].Handle = NilHandle) and (NeededError = '') then NeededError := ShownLoadError(Path);
      finally
        FpClose(NeededFile);
      end;
    end;
    Result := True;
  end;

  { the library holds what it needs from now on }
  procedure ReleaseNeeded;
  var Index: Integer;
  begin
    for Index := 0 to High(Needed) do
      if Needed[Index].Handle <> NilHandle then UnloadLibrary(Needed[Index].Handle);
    Needed := nil;
  end;
  {$ENDIF}

begin
  if Argc < 1 then Exit(ThrowTypeError(SErrorFFIOpenRequiresPath));
  if not TextOf(Args[1], LibPath) then Exit(False);
  { an absolute path in a message as diagnostics show it (--hide-paths, Goccia.DiagnosticPaths); the audit keeps it }
  if IsAbsoluteFilePath(LibPath) then ShownLib := StackSourceForDisplay(LibPath) else ShownLib := LibPath;
  { a file: URL (a URL object or its string) is judged as the host path it names }
  LoadPath := LibPath;
  if IsFileURL(LibPath) then
  begin
    if not TryFileURLToHostPath(LibPath, URLPath) then Exit(ThrowTypeError(Format(SErrorFFIOpenFileURL, [LibPath])));
    LoadPath := URLPath;
  end;
  RawLoadPath := LoadPath;
  IsBare := IsBareLibraryName(LoadPath);
  { a bare name is found on the loader's search path, which no scope describes: only an unscoped grant covers it }
  if IsBare then
  begin
    Allowed := Caps.AllowsUnscoped(gcFFI);
    if Caps.HasDeny(gcFFI) then Detail := SSuggestFFIBareNameDenyScope else Detail := SSuggestFFIBareName;
  end
  else
  begin
    LoadPath := CanonicalCapabilityPath(LoadPath);
    { a real path that is unknown is refused before any scope is asked (CanonicalCapabilityPath) }
    if LoadPath = '' then Exit(Deny(UNRESOLVED_REASON, UNRESOLVED_REASON));
    Allowed := Caps.AllowsPath(gcFFI, LoadPath);
    { the paths as diagnostics show them (--hide-paths, Goccia.DiagnosticPaths) }
    if Caps.DeniesPath(gcFFI, LoadPath) then Detail := Format(SSuggestFFIDenied, [ShownHostPath(UTF8Encode(LoadPath))])
    else Detail := Format(SSuggestFFINotGranted, [ShownHostPath(UTF8Encode(LoadPath)),
      ShownHostPath(UTF8Encode(ExtractFileDir(LoadPath)))]);
  end;
  if not Allowed then Exit(Deny(Detail, NOT_COVERED_REASON));
  if not AuditOpen(True, LibPath, 'the ffi capability covers this library') then Exit(False);
  { Refuse a path as written that is not well-formed (embedded NUL or unpaired surrogate) or a resolved path whose
    conversion to the locale's code page is not byte for byte the UTF-8 that was judged above
    (HostPathSurvivesEncoding), so the loader never opens a different file than the one judged. The error says
    which (HostPathRefusal): the name it shows may be that of a file that exists. }
  PathRefusal := HostPathRefusal(RawLoadPath, LoadPath);
  if PathRefusal <> '' then
    Exit(ThrowTypeError('Failed to load library: ' + ShownLib + ' (' + PathRefusal + ')'));
  Resolver := CurrentResolver;
  IsProvider := not IsBare and (Resolver is TGocciaModuleResolver) and
    TGocciaModuleResolver(Resolver).IsProviderPackagePath(UTF8Encode(LoadPath));
  PinnedLoadPath := LoadPath;
  {$IFDEF LINUX}
  { the file opened first, its descriptor's path judged verbatim, and the loader given the descriptor itself; that
    path is read as UTF-8, as every scope is resolved, whatever the locale: one that is not UTF-8 cannot be compared
    with a scope and is refused }
  Fd := -1;
  if not IsBare then
  begin
    Fd := FpOpen(RawByteString(UTF8Encode(LoadPath)), O_RDONLY);
    if Fd < 0 then
      Exit(ThrowTypeError('Failed to load library: ' + ShownLib + ' (' + UTF8Decode(SysErrorMessage(fpGetErrno)) + ')'));
    if not LoaderNameOf(Fd, PinnedLoadPath) then
    begin
      FpClose(Fd);
      Exit(ThrowTypeError('Failed to load library: ' + ShownLib));
    end;
    PinnedBytes := fpReadLink(RawByteString(PinnedLoadPath));
    PinnedPath := HostPathFromUTF8Bytes(PinnedBytes);
    if (PinnedBytes <> '') and (PinnedPath = '') then
    begin
      FpClose(Fd);
      Exit(Deny(PATH_NOT_UTF8_REASON, PATH_NOT_UTF8_REASON));
    end;
    if (PinnedPath = '') or not Caps.AllowsCanonicalPath(gcFFI, PinnedPath) then
    begin
      FpClose(Fd);
      Exit(Deny(Format('the ffi capability does not cover %s', [ShownHostPath(UTF8Encode(PinnedPath))]),
        CHANGED_REASON));
    end;
    if IsProvider and not VerifyProvider(LoadPath, ReadHostHandleBytes(THandle(Fd), LibBytes, ReadErr)) then
    begin
      FpClose(Fd);
      Exit(False);
    end;
  end;
  {$ENDIF}
  {$IFDEF MSWINDOWS}
  { the file opened first without write or delete sharing, so neither it nor a directory on its path can be renamed
    or replaced while the handle is held; its final path judged verbatim and loaded by that same path }
  HoldingPin := False;
  Pin := 0;
  if not IsBare then
  begin
    if not OpenPinnedHostFile(UTF8Encode(LoadPath), Pin, WinPinned) then
      Exit(ThrowTypeError('Failed to load library: ' + ShownLib));
    HoldingPin := True;
    PinnedPath := UTF8Decode(WinPinned);
    if not Caps.AllowsCanonicalPath(gcFFI, PinnedPath) then
    begin
      ClosePinnedHostFile(Pin);
      Exit(Deny(Format('the ffi capability does not cover %s', [ShownHostPath(UTF8Encode(PinnedPath))]),
        CHANGED_REASON));
    end;
    if IsProvider and not VerifyProvider(LoadPath, ReadHostHandleBytes(Pin, LibBytes, ReadErr)) then
    begin
      ClosePinnedHostFile(Pin);
      Exit(False);
    end;
    PinnedLoadPath := PinnedPath;
  end;
  {$ENDIF}
  {$IF not defined(LINUX) and not defined(MSWINDOWS)}
  { no descriptor the loader can take: the path's bytes hashed just before the load (the post-load path check
    below leaves the window docs/permissions.md describes) }
  if IsProvider then
  begin
    try
      LibBytes := ReadFileBytes(UTF8Encode(LoadPath));
    except
      on E: Exception do
      begin
        if IsEngineFault(E) then raise;
        Exit(VerifyProvider(LoadPath, False));
      end;
    end;
    if not VerifyProvider(LoadPath, True) then Exit(False);
  end;
  {$IFEND}
  { its record, with the path the script gave }
  Bytes := SizeOf(TGocciaFFILibraryGuard) + TGocciaFFILibraryGuard.InstanceSize + NATIVE_BLOCK_OVERHEAD +
    DynBytes(Length(LibPath), SizeOf(Char));
  try
    if not ReserveHeap(Bytes) then Exit(False);
    {$IFDEF LINUX}
    try
      if not IsBare and not LoadNeeded(Fd, ExtractFileDir(PinnedPath), nil) then Exit(False);
    except
      on ENativeWorkStopped do Exit(False);
    end;
    {$ENDIF}
    try
      { on Windows nothing checks a provider package library's neighbours against their pins, so its directory is not searched }
      Guard := TGocciaFFILibraryGuard.Create(LibPath, PinnedLoadPath, not IsBare and not IsProvider);
    except
      on E: Exception do
      begin
        if IsEngineFault(E) then raise;
        {$IFDEF LINUX}
        if NeededError <> '' then Exit(ThrowTypeError('Failed to load library: ' + ShownLib + NeededError));
        {$ENDIF}
        Exit(ThrowTypeError(E.Message));
      end;
    end;
  finally
    {$IFDEF LINUX}
    ReleaseNeeded;
    if Fd >= 0 then FpClose(Fd);
    {$ENDIF}
    {$IFDEF MSWINDOWS}
    if HoldingPin then ClosePinnedHostFile(Pin);
    {$ENDIF}
  end;
  {$IF not defined(LINUX)}
  if not IsBare then
  begin
    {$IFDEF MSWINDOWS}
    Reported := Guard.LoadedPath;
    if (Reported = '') or not Caps.AllowsPath(gcFFI, Reported) then
    {$ELSE}
    Reported := CanonicalCapabilityPath(PinnedLoadPath);
    if Reported <> LoadPath then
    {$ENDIF}
    begin
      Guard.Close;
      Guard.Free;
      Exit(Deny(CHANGED_REASON, CHANGED_REASON));
    end;
  end;
  {$IFEND}
  Id := Length(Libs);
  SetLength(Libs, Id + 1);
  Libs[Id] := Guard;
  HeapNativeCharge(Bytes, True);
  O := NewPlainObject(LibProto, 1);
  PushRoot(MkPtr(O));
  DefineOwn(RootAt(TempTop - 1), KLib, MkInt(Id), pfHidden);
  Res := RootAt(TempTop - 1);
  PopRoots(1);
  Result := True;
end;

{ FFI.struct and FFI.union (NativeData 1: union): the definition's own enumerable fields in order }
function FFI_Aggregate(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Def, Keys, K, FV: TValue; Fields: array of TGocciaFFIFieldDescriptor; N, I: Integer; Len: Int64;
  D: TGocciaFFITypeDescriptor; IsUnion: Boolean;
begin
  { read first: a getter of the definition runs other natives, which leave their own data in NativeData }
  IsUnion := NativeData = 1;
  if Argc < 1 then
  begin
    if IsUnion then Exit(ThrowTypeError(SErrorFFIUnionRequiresDefinition));
    Exit(ThrowTypeError(SErrorFFIStructRequiresDefinition));
  end;
  Def := Args[1];
  if not IsObject(Def) or (ObjOf(Def)^.OKind = okArray) or IsCallable(Def) then
    Exit(ThrowTypeError(SErrorFFIAggregateDefinitionObject));
  PushRoot(Def);
  if not OwnKeys(ObjOf(Def), True, Keys) then begin PopRoots(1); Exit(False); end;
  PushRoot(Keys);
  Len := ArrayLength(ObjOf(Keys));
  N := Len;
  SetLength(Fields, N);
  Result := False;
  try
    if N = 0 then Exit(ThrowTypeError(SErrorFFIAggregateDefinitionEmpty));
    for I := 0 to N - 1 do
    begin
      if not GetElemV(RootAt(TempTop - 1), MkInt(I), K) then Exit;
      Fields[I].Name := StrToUnicode(StrOf(K));
      if not GetV(RootAt(TempTop - 2), StrOf(K), FV) then Exit;
      if not ParseType(FV, tpStorage, Fields[I].TypeDescriptor) then Exit;
    end;
    try
      if IsUnion then D := TGocciaFFITypeDescriptor.CreateUnion(Fields)
      else D := TGocciaFFITypeDescriptor.CreateStruct(Fields);
    except
      on E: Exception do
      begin
        if IsEngineFault(E) then raise;
        Exit(ThrowTypeError(E.Message));
      end;
    end;
    Result := NewTypeObject(D, Res);
  finally
    PopRoots(2);
    for I := 0 to High(Fields) do
      if Assigned(Fields[I].TypeDescriptor) then Fields[I].TypeDescriptor.ReleaseReference;
  end;
end;

function FFI_Array(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var L: Double; E, D: TGocciaFFITypeDescriptor;
begin
  if Argc < 2 then Exit(ThrowTypeError(SErrorFFIArrayRequiresTypeAndLength));
  PushRoot(Args[1]);
  try
    if not ToNumberV(Args[2], L) then Exit(False);
    if IsNaN(L) or IsInfinite(L) or (L < 1) or (L > MAX_FFI_AGGREGATE_SIZE) or (L <> WholePart(L)) then
      Exit(ThrowTypeError(SErrorFFIArrayLengthPositive));
    if not ParseType(RootAt(TempTop - 1), tpStorage, E) then Exit(False);
  finally
    PopRoots(1);
  end;
  try
    try
      D := TGocciaFFITypeDescriptor.CreateArray(E, Trunc(L));
    except
      on Ex: Exception do
      begin
        if IsEngineFault(Ex) then raise;
        Exit(ThrowTypeError(Ex.Message));
      end;
    end;
  finally
    E.ReleaseReference;
  end;
  Result := NewTypeObject(D, Res);
end;

{ FFI.metadata(value): an aggregate's buffer (null for a view of native memory), byteOffset, size and (an array's)
  length }
function FFI_Metadata(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Id, Off, Root: Integer; Buf: TValue; D: TGocciaFFITypeDescriptor; P: PByte;
begin
  if (Argc < 1) or not AggOf(Args[1], Id, Buf, Off, Root) then Exit(ThrowTypeError(SErrorFFIMetadataRequiresAggregate));
  D := Descs[Id];
  if not AggData(Buf, Off, D.Size, P) then Exit(False);
  if Root < 0 then Buf := VNull;
  PushRoot(Buf);
  PushRoot(MkPtr(NewPlainObject(ObjectProto, 4)));
  DefineOwn(RootAt(TempTop - 1), AtomOf('buffer'), RootAt(TempTop - 2), pfDefault);
  DefineOwn(RootAt(TempTop - 1), AtomOf('byteOffset'), MkInt(Off), pfDefault);
  DefineOwn(RootAt(TempTop - 1), AtomOf('size'), MkInt(D.Size), pfDefault);
  if D.Kind = ftkArray then DefineOwn(RootAt(TempTop - 1), AtomOf('length'), MkInt(D.ElementCount), pfDefault);
  Res := RootAt(TempTop - 1);
  PopRoots(2);
  Result := True;
end;

{ an aggregate initializer's fields written in order: those the object has (struct, union) or the indices the
  array-like has (array); its getters run with the new value rooted }
function InitAggregate(Agg, Init: TValue): Boolean;
var Id, Off, Root, I, N: Integer; Buf, V: TValue; D: TGocciaFFITypeDescriptor; Key: PStr; Found: Boolean;
begin
  AggOf(Agg, Id, Buf, Off, Root);
  D := Descs[Id];
  PushRoot(Agg);
  PushRoot(Init);
  Result := False;
  try
    N := FieldCountOf(D);
    for I := 0 to N - 1 do
    begin
      Key := AtomOf(FieldName(D, I));
      if not HasPropertyV(RootAt(TempTop - 1), Key, Found) then Exit;
      if not Found then Continue;
      if not GetV(RootAt(TempTop - 1), Key, V) then Exit;
      if not WriteField(RootAt(TempTop - 2), I, V) then Exit;
    end;
    Result := True;
  finally
    PopRoots(2);
  end;
end;

{ FFIType.prototype.create(initializer): an aggregate type's zeroed value with the initializer's fields }
function Type_Create(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var D: TGocciaFFITypeDescriptor; Init: TValue; Id: Integer;
begin
  if not TypeOf(Args[0], D) then Exit(ThrowTypeError(SErrorFFITypeCannotCreateValue));
  if D.Kind = ftkCallback then
  begin
    { a persistent handle, open until closed }
    if not IsCallable(ArgOf(Args, Argc, 1)) then Exit(ThrowTypeError(SErrorFFICallbackCreateCallable));
    if not NewCallback(D, Args[1], Id) then Exit(False);
    Res := NewCallbackObject(Id);
    Exit(True);
  end;
  if not D.IsAggregate then Exit(ThrowTypeError(SErrorFFITypeCannotCreateValue));
  Init := ArgOf(Args, Argc, 1);
  if (Init <> VUndefined) and not IsObject(Init) then Exit(ThrowTypeError(SErrorFFIAggregateInitializer));
  PushRoot(Init);
  if not NewRootAggregate(DescIdOf(D), nil, Res) then begin PopRoots(1); Exit(False); end;
  PushRoot(Res);
  Result := (RootAt(TempTop - 2) = VUndefined) or InitAggregate(RootAt(TempTop - 1), RootAt(TempTop - 2));
  Res := RootAt(TempTop - 1);
  PopRoots(2);
end;

{ ---------------- native memory ---------------- }

{ the address of pointer V, to be read or written: False with a TypeError for another value, a null pointer or one
  whose library is closed }
function MemoryAddress(V: TValue; const Method: UnicodeString; out Address: Pointer): Boolean;
var A: TValue;
begin
  if not InternalOf(V, KPtr, A) then Exit(ThrowTypeError(Format(SErrorFFIPointerRequiresFFIPointer, [Method])));
  if not PointerAddress(V, Address) then Exit(False);
  if Address = nil then Exit(ThrowTypeError(Format(SErrorFFINullPointerAccess, [Method])));
  Result := True;
end;

{ Off := Index (absent: 0) times Size, bytes from Address that must stay inside the address space. Method and Name, its
  parameter, are for the error }
function MemoryOffset(Index: TValue; Size: Integer; Address: Pointer; const Method, Name: UnicodeString;
  out Off: Int64): Boolean;
var Fit: TNumberFit; N: Int64; Base: QWord;
begin
  Off := 0;
  if Index = VUndefined then Exit(True);
  Fit := FitNumber(fftI64, Index, @N);
  if Fit <> nfFits then Exit(RefuseFit(Fit, Format(SErrorFFIOffset, [Method, Name, GivenText(Fit, Index)])));
  { (the product stays inside an Int64) }
  Result := (N <= High(Int64) div Size) and (N >= -(High(Int64) div Size));
  if Result then
  begin
    Off := N * Size;
    Base := PtrUInt(Address);
    if Off < 0 then Result := QWord(-Off) <= Base else Result := QWord(Off) <= QWord(High(PtrUInt)) - Base;
  end;
  if not Result then Result := ThrowError('RangeError', Format(SErrorFFIOffsetOutsideMemory, [Method, Name]));
end;

{ whether an index a method cannot use was left out, or is the 0 it stands for }
function NoIndex(Index: TValue): Boolean;
begin
  Result := (Index = VUndefined) or (IsNumber(Index) and (NumOf(Index) = 0));
end;

{ FFIPointer.prototype.read(type, index): the value of type stored index elements after the pointer; an aggregate is
  copied, a utf8string is the text at the pointer itself }
function Ptr_Read(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var P: Pointer; T: TGocciaFFITypeDescriptor; Off: Int64; Text: string;
begin
  if not MemoryAddress(Args[0], 'FFIPointer.read', P) then Exit(False);
  if not ParseType(ArgOf(Args, Argc, 1), tpStorage, T) then Exit(False);
  try
    if (T.Kind = ftkScalar) and (T.ScalarType = fftUTF8String) then
    begin
      if not NoIndex(ArgOf(Args, Argc, 2)) then Exit(ThrowTypeError(SErrorFFIReadStringIndex));
      if not TryDecodeFFIUTF8String(PAnsiChar(P), Text) then Exit(ThrowTypeError(SErrorFFIUTF8StringResult));
      Res := StrFromUnicode(Text);
      Exit(True);
    end;
    if not MemoryOffset(ArgOf(Args, Argc, 2), T.Size, P, 'FFIPointer.read', 'index', Off) then Exit(False);
    if not T.IsAggregate then Exit(ReadPlace(T, Args[0], Off, -1, Res));
    Result := CopyNativeAggregate(T, PByte(PtrUInt(P) + PtrUInt(Off)), PointerTie(Args[0]), Res);
  finally
    T.ReleaseReference;
  end;
end;

{ FFIPointer.prototype.write(type, value, index) }
function Ptr_Write(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var P: Pointer; T: TGocciaFFITypeDescriptor; Off: Int64; Place: TPlace;
begin
  if not MemoryAddress(Args[0], 'FFIPointer.write', P) then Exit(False);
  if not ParseType(ArgOf(Args, Argc, 1), tpStorage, T) then Exit(False);
  try
    if (T.Kind = ftkScalar) and (T.ScalarType = fftUTF8String) then Exit(ThrowTypeError(SErrorFFIWriteString));
    if not MemoryOffset(ArgOf(Args, Argc, 3), T.Size, P, 'FFIPointer.write', 'index', Off) then Exit(False);
    Place := Default(TPlace);
    Place.Kind := pkMemory;
    Res := VUndefined;
    Result := WritePlace(T, ArgOf(Args, Argc, 2), Args[0], Off, -1, Place);
  finally
    T.ReleaseReference;
  end;
end;

{ FFIPointer.prototype.offset(bytes): the pointer that many bytes on, of the same library }
function Ptr_Offset(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var P: Pointer; Off: Int64;
begin
  if not MemoryAddress(Args[0], 'FFIPointer.offset', P) then Exit(False);
  if not MemoryOffset(ArgOf(Args, Argc, 1), 1, P, 'FFIPointer.offset', 'bytes', Off) then Exit(False);
  Res := NewPointer(Pointer(PtrUInt(P) + PtrUInt(Off)), PointerTie(Args[0]));
  Result := True;
end;

{ the bytes of an ArrayBuffer, SharedArrayBuffer, typed array, DataView or FFI aggregate }
function BytesOf(V: TValue; ForWriting: Boolean; const Method: UnicodeString; out P: PByte; out Size: Int64): Boolean;
var B: PObj; D: TGocciaFFITypeDescriptor; Read: TBytesRead;
begin
  if IsObject(V) and (ObjOf(V)^.OKind = okPlain) and (GetOwnSlot(ObjOf(V), KAgg) >= 0) then
  begin
    Result := AggValueData(V, D, P);
    if Result then Size := D.Size;
    Exit;
  end;
  Read := ReadBytesOf(V, P, Size);
  if Read = brNoBytes then Exit(ThrowTypeError(Format(SErrorFFICopyBytes, [Method])));
  B := ObjOf(V);
  if B^.OKind <> okArrayBuffer then B := ObjOf(B^.Aux1);
  if (Read = brOutOfBounds) or BufferDetached(B) then
    Exit(ThrowTypeError(Format(SErrorFFICopyDetached, [Method])));
  if ForWriting and ((B^.OFlags and bfImmutable) <> 0) then
    Exit(ThrowTypeError(Format(SErrorFFICopyImmutable, [Method])));
  Result := True;
end;

{ FFIPointer.prototype.copyTo(destination) and (NativeData 1) copyFrom(source): as many bytes as the buffer has }
function Ptr_Copy(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var P: Pointer; Bytes: PByte; Size: Int64; FromBuffer: Boolean; Method: UnicodeString; Id, Off, Root: Integer;
  Buf: TValue;
begin
  FromBuffer := NativeData = 1;
  if FromBuffer then Method := 'FFIPointer.copyFrom' else Method := 'FFIPointer.copyTo';
  if not MemoryAddress(Args[0], Method, P) then Exit(False);
  if not BytesOf(ArgOf(Args, Argc, 1), not FromBuffer, Method, Bytes, Size) then Exit(False);
  if Size > 0 then
    if FromBuffer then Move(Bytes^, P^, Size) else Move(P^, Bytes^, Size);
  { (an aggregate's pointers are this pointer's now, as after a read) }
  if not FromBuffer and AggOf(Args[1], Id, Buf, Off, Root) then
    TieAll(Descs[Id], Root, Off, Bytes, PointerTie(Args[0]));
  Res := VUndefined;
  Result := True;
end;

{ FFIType.prototype.at(pointer, index): an aggregate type's view of the native memory index elements after the
  pointer, or a callback type's function for the code the pointer points at }
function Type_At(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var D: TGocciaFFITypeDescriptor; P: Pointer; Off: Int64; View: TValue;
begin
  if not TypeOf(Args[0], D) or not (D.IsAggregate or (D.Kind = ftkCallback)) then
    Exit(ThrowTypeError(SErrorFFITypeCannotView));
  if not MemoryAddress(ArgOf(Args, Argc, 1), 'FFIType.at', P) then Exit(False);
  if D.Kind = ftkCallback then
  begin
    if not NoIndex(ArgOf(Args, Argc, 2)) then Exit(ThrowTypeError(SErrorFFICallbackAtIndex));
    Exit(FunctionPointer(P, D, PointerTie(Args[1]), Res));
  end;
  if not MemoryOffset(ArgOf(Args, Argc, 2), D.Size, P, 'FFIType.at', 'index', Off) then Exit(False);
  View := Args[1];
  if Off <> 0 then View := NewPointer(Pointer(PtrUInt(P) + PtrUInt(Off)), PointerTie(Args[1]));
  Result := NewAggregate(DescIdOf(D), View, 0, -1, Res);
end;

function FFI_Nullptr(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Res := NullPtr;
  Result := True;
end;

function FFI_Suffix(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Res := StrFromUnicode(SHARED_LIBRARY_SUFFIX);
  Result := True;
end;

{ ---------------- install / teardown ---------------- }

procedure DefineTag(O: TValue; const Tag: UnicodeString);
var S: TValue;
begin
  PushRoot(O);
  { the string first: the object is read from its root after the allocation, whatever order the arguments take }
  S := StrFromUnicode(Tag);
  DefineOwn(RootAt(TempTop - 1), SymKey(SymToStringTagW), S, pfConfigurable);
  PopRoots(1);
end;

function InstallFFI(const Caps: TGocciaCapabilities; var Err: UnicodeString): Boolean;
var T: PFuncTemplate; Fun: TValue; I: Integer;
begin
  Goccia.FFI.Caps := Caps;
  RootInEngine(RootedGen, [@FFIObj, @LibProto, @PtrProto, @NullPtr, @TypeProto, @AggProto, @ABProto, @AccFns, @PtrFns,
    @PtrFnProto, @CbFns, @CallPending, @CbProto, @VAProto, @CbCloseFn]);
  KLib := NewKeyAtom('%ffiLibrary', kfInternal or kfBuiltinSlot);
  KPtr := NewKeyAtom('%ffiPointer', kfInternal or kfBuiltinSlot);
  KPtrLib := NewKeyAtom('%ffiPointerLibrary', kfInternal);
  KType := NewKeyAtom('%ffiType', kfInternal or kfBuiltinSlot);
  KAgg := NewKeyAtom('%ffiAggregate', kfInternal or kfBuiltinSlot);
  KBuf := NewKeyAtom('%ffiBuffer', kfInternal);
  KOff := NewKeyAtom('%ffiOffset', kfInternal);
  KRoot := NewKeyAtom('%ffiRoot', kfInternal);
  if not GetV(GlobalObj, AtomOf('ArrayBuffer'), ABProto) or not GetV(ABProto, AtomPrototype, ABProto) then
  begin
    Err := 'FFI: ArrayBuffer.prototype is missing';
    Exit(False);
  end;
  AccFns := MkPtr(NewArray(0, 16));
  CallLib := -1;
  TypeProto := MkPtr(NewPlainObject(ObjectProto, 4));
  DefineNative(TypeProto, 'create', Type_Create, 1);
  DefineNative(TypeProto, 'at', Type_At, 1);
  DefineTag(TypeProto, 'FFIType');
  AggProto := MkPtr(NewPlainObject(ObjectProto, 2));
  DefineTag(AggProto, 'FFIAggregate');
  KCb := NewKeyAtom('%ffiCallback', kfInternal or kfBuiltinSlot);
  KVA := NewKeyAtom('%ffiVarArgs', kfInternal or kfBuiltinSlot);
  KVAVals := NewKeyAtom('%ffiVarArgsValues', kfInternal);
  PtrFns := MkPtr(NewArray(0, 8));
  PtrFnProto := MkPtr(NewPlainObject(FunctionProto, 2));
  DefineGetterFn(PtrFnProto, 'address', Fn_Address);
  CbFns := MkPtr(NewArray(0, MAX_FFI_CALLBACK_SLOTS));
  for I := 0 to MAX_FFI_CALLBACK_SLOTS - 1 do DefineElemRaw(CbFns, I, VUndefined);
  CallPending := MkPtr(NewArray(0, 8));
  CbProto := MkPtr(NewPlainObject(ObjectProto, 4));
  DefineGetterFn(CbProto, 'address', Cb_Address);
  DefineGetterFn(CbProto, 'closed', Cb_Closed);
  CbCloseFn := NewNativeFunction(Cb_Close, 'close', 0);
  DefineTag(CbProto, 'FFICallback');
  VAProto := MkPtr(NewPlainObject(ObjectProto, 2));
  DefineTag(VAProto, 'FFIVarArgs');
  SetFFICallbackDispatchHook(CallbackDispatch);

  LibProto := MkPtr(NewPlainObject(ObjectProto, 8));
  DefineNative(LibProto, 'bind', Lib_Bind, 2);
  DefineNative(LibProto, 'symbol', Lib_Symbol, 1);
  DefineNative(LibProto, 'close', Lib_Close, 0);
  DefineGetterFn(LibProto, 'path', Lib_Path);
  DefineGetterFn(LibProto, 'closed', Lib_Closed);
  DefineTag(LibProto, 'FFILibrary');

  PtrProto := MkPtr(NewPlainObject(ObjectProto, 4));
  DefineGetterFn(PtrProto, 'address', Ptr_Address);
  DefineGetterFn(PtrProto, 'isNull', Ptr_IsNull);
  DefineNative(PtrProto, 'read', Ptr_Read, 1);
  DefineNative(PtrProto, 'write', Ptr_Write, 2);
  DefineNative(PtrProto, 'offset', Ptr_Offset, 1);
  { (made before PtrProto is read, as FFIObj's functions are below) }
  Fun := NewNativeFunctionData(Ptr_Copy, 'copyTo', 1, 0);
  DefineOwn(PtrProto, AtomOf('copyTo'), Fun, pfHidden);
  Fun := NewNativeFunctionData(Ptr_Copy, 'copyFrom', 1, 1);
  DefineOwn(PtrProto, AtomOf('copyFrom'), Fun, pfHidden);
  DefineTag(PtrProto, 'FFIPointer');
  NullPtr := NewPointer(nil, -1);

  FFIObj := MkPtr(NewPlainObject(ObjectProto, 16));
  DefineNative(FFIObj, 'open', FFI_Open, 1);
  { each function is made before FFIObj is read: an argument list that read it first would keep its old cell when
    the allocation moves it (i386-win32 reads arguments in that order, #2662) }
  Fun := NewNativeFunctionData(FFI_Aggregate, 'struct', 1, 0);
  DefineOwn(FFIObj, AtomOf('struct'), Fun, pfHidden);
  Fun := NewNativeFunctionData(FFI_Aggregate, 'union', 1, 1);
  DefineOwn(FFIObj, AtomOf('union'), Fun, pfHidden);
  DefineNative(FFIObj, 'array', FFI_Array, 2);
  DefineNative(FFIObj, 'metadata', FFI_Metadata, 1);
  DefineNative(FFIObj, 'callback', FFI_Callback, 1);
  DefineNative(FFIObj, 'nullable', FFI_Nullable, 1);
  DefineNative(FFIObj, 'varargs', FFI_VarArgs, 2);
  DefineGetterFn(FFIObj, 'nullptr', FFI_Nullptr);
  DefineGetterFn(FFIObj, 'suffix', FFI_Suffix);

  { FFI: a const binding of the global scope, mirrored on the global object, as Goccia is }
  DefineOwn(GlobalObj, AtomOf('FFI'), FFIObj, pfHidden);
  Result := ParseAndCompile('const FFI = globalThis.FFI;', '<goccia:ffi>', False, T, Err, 1) and RunScript(T);
  if not Result and (Err = '') then Err := 'FFI binding failed';
end;

procedure FFIDone;
var I, K: Integer;
begin
  for I := 0 to High(Bounds) do
    if Bounds[I].Desc < 0 then Bounds[I].Sig.Free;
  Bounds := nil;
  for I := 0 to High(DescSigs) do DescSigs[I].Free;
  DescSigs := nil;
  PtrHeads := nil;
  PtrCount := 0;
  for I := 0 to High(Cbs) do
  begin
    ReleaseSlot(Cbs[I]);
    Cbs[I].Sig.Free;
    if Cbs[I].Desc <> nil then Cbs[I].Desc.ReleaseReference;
  end;
  Cbs := nil;
  FreeCbs := nil;
  for I := 0 to High(VATypes) do
    for K := 0 to High(VATypes[I]) do VATypes[I][K].ReleaseReference;
  VATypes := nil;
  CallFailed := nil;
  CallDepth := 0;
  CallLib := -1;
  for I := 0 to High(Descs) do Descs[I].ReleaseReference;
  Descs := nil;
  FieldRefs := nil;
  Ties := nil;
  RootBufs := nil;
  FreeRoots := nil;
  FreeRootCount := 0;
  { the libraries themselves stay loaded (TGocciaFFILibraryGuard) }
  for I := 0 to High(Libs) do Libs[I].Free;
  Libs := nil;
  FFIObj := VUndefined; LibProto := VUndefined; PtrProto := VUndefined; NullPtr := VUndefined;
  TypeProto := VUndefined; AggProto := VUndefined; ABProto := VUndefined; AccFns := VUndefined;
  PtrFns := VUndefined; PtrFnProto := VUndefined;
  CbFns := VUndefined; CallPending := VUndefined; CbProto := VUndefined; VAProto := VUndefined;
  CbCloseFn := VUndefined;
end;

{ the managed threadvars of this unit, released when the thread ends (Goccia.ThreadCleanupRegistry): FPC does not
  finalize a threadvar, and every engine thread leaves its strings, arrays and objects behind otherwise }
procedure GocciaFFIThreadvarCleanup;
begin
  Caps := Default(TGocciaCapabilities);
  Libs := nil;
  Bounds := nil;
  PtrHeads := nil;
  Descs := nil;
  DescSigs := nil;
  FieldRefs := nil;
  Ties := nil;
  RootBufs := nil;
  FreeRoots := nil;
  FreeRootCount := 0;
  Cbs := nil;
  FreeCbs := nil;
  CallFailed := nil;
  VATypes := nil;
end;

initialization
  {$I Goccia.FFI.ThreadState.inc}
  RegisterThreadvarCleanup(@GocciaFFIThreadvarCleanup);
end.
