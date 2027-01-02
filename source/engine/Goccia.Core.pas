unit Goccia.Core;
{ Values, heap cells, generational GC, strings, atoms, shapes and objects of the spike engine. }
{$mode delphiunicode}{$H+}
{$I Goccia.Checks.inc}
{$MINFPCONSTPREC 64}
{$POINTERMATH ON}
{$INLINE ON}
{$Q-}{$R-}

interface

uses
  SysUtils, Math, Goccia.NativeStackBounds;

type
  TValue = QWord;
  PValue = ^TValue;

const
  { the kinds of typed array (Goccia.Typed's TAKindCount; Goccia.VM checks they agree) }
  TA_WATCHED_KINDS = 12;
  { the temp root stack's capacity (TempRoots): 32 MB of address space, used as it fills }
  TEMP_ROOTS_MAX = 4 * 1024 * 1024;
  TAG_INT     = QWord($FFF9000000000000);
  TAG_SPECIAL = QWord($FFFA000000000000);
  TAG_PTR     = QWord($FFFB000000000000);
  TAG_MASK    = QWord($FFFF000000000000);
  { the tags' top 16 bits: V shr 48 against these is a shift and a compare (V and TAG_MASK against a tag loads two
    64-bit immediates) }
  TAG_INT_HI     = $FFF9;
  TAG_SPECIAL_HI = $FFFA;
  TAG_PTR_HI     = $FFFB;
  PTR_MASK    = QWord($0000FFFFFFFFFFFF);
  DOUBLE_LIMIT = QWord($FFF9000000000000);
  CANON_NAN   = QWord($7FF8000000000000);

  VUndefined = TAG_SPECIAL or 0;
  VNull      = TAG_SPECIAL or 1;
  VFalse     = TAG_SPECIAL or 2;
  VTrue      = TAG_SPECIAL or 3;
  VHole      = TAG_SPECIAL or 4;

  { the longest string the engine makes (V8's String::kMaxLength): a builder or a concatenation that would make a longer
    one throws RangeError 'Invalid string length'. Goccia.TextEncoding's MAX_TEXT_LENGTH, the longest source, is the
    same }
  MAX_STRING_LENGTH = 536870888;

  { cell kinds }
  ckFree = 0;
  ckForward = 1;
  ckString = 2;
  ckValueArray = 3;
  ckUpval = 4;
  ckAccessor = 5;
  ckObject = 6;
  ckSymbol = 7;

  { object kinds (TObj.OKind) }
  okPlain = 0;
  { the least inline capacity of a plain object (NewObject raises a smaller one): optimized code reads slots below it
    of an object it checked to be plain with no capacity check }
  PLAIN_MIN_CAP = 4;
  okArray = 1;      { OFlags ofBigLen: Aux2 holds the length (a Number), past the elements }
  okFunction = 2;   { bytecode closure: Native = PFuncTemplate, Aux2 = upvalue array }
  okNative = 3;     { native function: Native = TNativeFn, Aux1 = data }
  okBound = 4;      { Aux1 = target, Aux2 = value array [this, args...] }
  okError = 5;      { OFlags ofNoFailure: thrown to end something, and no failure where nothing catches it }
  okBoolean = 6; okNumber = 7; okStringObj = 8;  { Aux1 = primitive }
  okArguments = 9;
  okModuleNS = 24;       { a module namespace (10.4.6): Aux1 = [key, cell, ...] sorted by key; Goccia.Modules }
  { a module's cell table (Goccia.Modules; opModGet's and opMakeModCell's): Aux1 = a value array of its slots, each a
    cell or no cell yet. Only those instructions and the module loader read or write them; to JavaScript, which code
    from a bytecode file can hand one to, it is an empty object with a null prototype that cannot be extended }
  okModCells = 30;
  okSymbolObj = 23;      { a Symbol wrapper (ToObject of a symbol): Aux1 = the symbol }
  okArgumentsOrd = 22;   { an arguments object turned ordinary: length and indices are shape properties. A mapped
                           one's Aux1 is its parameter map (a value array of the parameters' upvalue cells, a
                           non-pointer for an unmapped index); Aux2, when a string, holds one strict type code per
                           index (opMapArgTypes, #0 untyped) that a store through a mapped index is checked against }
  okMap = 10; okSet = 11;   { Aux1 = backing table cell }
  { an array, string, typed array, Map or Set iterator: its kind in OFlags (KindFlags) }
  okIterator = 12;
  { a generator: its state in OFlags (KindFlags) }
  okGenerator = 13;
  { a Proxy's Native = the atom of the built-in function name it prints as (Host_NameProxy), or nil. An atom is
    permanent, so the collector neither traces nor moves it: never store a heap string there, which a minor
    collection would leave dangling }
  okProxy = 21;     { Aux1 = target, Aux2 = handler (not an object once revoked); OFlags 16 = callable }
  { Goccia.RegExpV: Native = its compiled pattern (nil until RegExpInitialize), whose first field, an Integer, a major
    collection sets to GCMajorCount when it finds the RegExp alive: the patterns it leaves unset are freed }
  okRegExp = 17;
  { 29: Goccia.RegExpV's RegExp String Iterator (okRegExpStrIter) }
  ofNoFailure = 4;  { an error the host does not report when nothing catches it (IsNoFailure) }
  { a memory refusal's error: how many of the next marks leave it out (HeapHeldMark), counted down there }
  ofRefusal = 3;
  ofBigLen = 32;    { an array whose length is past its dense elements (see ArrayLength) }
  { the OFlags bits the object model sets whatever an object's kind: not extensible (8), which [[PreventExtensions]]
    sets, and ofElemGuard (64, Goccia.ObjModel), which an object with elements gets (only arrays and arguments objects
    have any; a typed array keeps its kind there). An object kind that keeps a code of its
    own in OFlags (an iterator's kind, a generator's state) uses the other bits: it writes the code with these kept
    (SetKindFlags) and reads it with these masked (KindFlags). A fast path may compare OFlags with a code itself: an
    object with either bit set then takes the slow path }
  ofObjectBits = 8 or 64;
  { an iterator's kind (KindFlags): 0 array values, 1 string code points, 2 array keys, 3 array entries, 4 typed
    array values; a Map's keys 5, values 6, entries 7; a Set's values and entries }
  ikSetValues = 16; ikSetEntries = 17;
  ArrayDenseMax = 64 * 1024 * 1024;   { the longest an array's elements grow }

  { cell flags }
  cfMark = 1;
  cfOld = 2;
  cfRemembered = 4;
  cfPermanent = 8;
  cfBuffered = 16;   { a ckString whose characters live in a ckStrBuf: the pointer sits where Chars starts }
  cfEmulatesUndefined = 32;   { B.3.6 [[IsHTMLDDA]]: typeof "undefined", ToBoolean false, == undefined and null }
  cfEphKey = 128;    { a cell some ephemeron (WeakMap entry, table owner) waits on during a collection: marking or
                       evacuating it notes it (GCEphKeyCount) }
  cfSlice = 64;      { with cfBuffered: a ckString whose characters are a flat string's or a concatenation buffer's
                       (TStrBuf), at an Int32 offset after the pointer (a long substring shares its parent's
                       characters instead of copying them; a concatenation's result that starts past a buffer's
                       first character reads them in place) }
  ckStrBuf = 11;

  { property flags }
  pfWritable = 1;
  pfEnumerable = 2;
  pfConfigurable = 4;
  pfAccessor = 8;
  pfDefault = pfWritable or pfEnumerable or pfConfigurable;
  pfHidden = pfWritable or pfConfigurable;   { methods, builtins }

type
  PCell = ^TCellHeader;
  TCellHeader = packed record
    Size: UInt32;     { bytes, multiple of 8 }
    Kind: Byte;
    Flags: Byte;
    Extra: Word;      { kind-specific small data }
  end;

  PStr = ^TStr;
  TStr = packed record
    Hdr: TCellHeader;
    Len: Int32;
    Hash: UInt32;     { 0 = not computed }
    Atom: Pointer;    { interned atom for this text, if known (atoms point to themselves) }
    Chars: array[0..0] of WideChar;
  end;

  { a concatenation's growable buffer: its text is Chars[Start .. Used - 1], with free room before Start and after
    Used up to the cell's end (StrBufCap: the capacity is the cell's, which a size class can make larger than the one
    asked for). Nothing in [Start, Used) is ever rewritten, so every view of it keeps its text: a view that ends at
    Used may have more appended in place, one that starts at Start may have more prepended in place. A view from
    Chars[0] is a buffered string (cfBuffered); one from further in is a slice of the buffer (cfBuffered or cfSlice)
    whose offset counts from where a flat string's characters start (STRBUF_SLICE_SHIFT fewer), so it reads the buffer
    as a slice reads a flat string (StrChars, the JIT's character read). Hdr.Extra holds sbPrepended and sbAppended }
  PStrBuf = ^TStrBuf;
  TStrBuf = packed record
    Hdr: TCellHeader;
    Start: Int32;     { the start of the text: 0, or at least STRBUF_SLICE_SHIFT, so a slice's offset is not negative }
    Used: Int32;      { the end of the text }
    Chars: array[0..0] of WideChar;
  end;

  PValueArray = ^TValueArray;
  TValueArray = packed record
    Hdr: TCellHeader;
    Cap: UInt32;
    Len: UInt32;
    Data: array[0..0] of TValue;
  end;

  PUpval = ^TUpval;
  TUpval = packed record
    Hdr: TCellHeader;
    Value: TValue;
    StackIndex: Int64;   { >= 0 while open: lives at VStack[StackIndex] }
    NextOpen: PUpval;    { open list, sorted by StackIndex descending (non-GC link, updated on move) }
  end;

  PAccessor = ^TAccessor;
  TAccessor = packed record
    Hdr: TCellHeader;
    Getter: TValue;
    Setter: TValue;
  end;

  PShape = ^TShape;

  PObj = ^TObj;
  TObj = packed record
    Hdr: TCellHeader;
    Shape: PShape;
    Elements: PValueArray;   { dense indexed storage (arrays, arguments) }
    Overflow: PValueArray;   { slots beyond InlineCap }
    Native: Pointer;         { non-GC: function template / native code }
    Aux1: TValue;
    Aux2: TValue;
    InlineCap: Word;
    OKind: Byte;
    OFlags: Byte;            { 1 = class constructor, 2 = derived, 4 = arrow, 8 = not extensible }
    Pad: UInt32;
    Slots: array[0..0] of TValue;
  end;

  TShapeEdge = record
    Key: PStr;
    Flags: Byte;
    Child: PShape;
  end;

  TShape = record
    Proto: TValue;          { object or null }
    Parent: PShape;
    Count: Integer;
    Keys: array of PStr;    { atoms, by slot }
    PFlags: array of Byte;
    Edges: array of TShapeEdge;
    EdgeCount: Integer;
    EdgeHash: array of Integer;   { past 8 edges: open addressing over Key^.Hash and Flags, entries index + 1 }
    EdgeMask: Integer;
    { lookup: linear for small, hash for large }
    HashKeys: array of PStr;
    HashSlots: array of Integer;
    HashMask: Integer;
    HasAccessors: Boolean;
    HasIndexKeys: Boolean;  { some key is an array index: element writes into holes consult it }
    IsDict: Boolean;        { unique to one object, mutated in place }
    { a child shape extends this shape's Keys and PFlags in place (shared arrays: a shape reads only its first
      Count entries, and only a dictionary's are written below its Count); the next child copies them }
    KeysLent: Boolean;
    { baked into machine code (Goccia.Jit.inc JitPin): once retired, its record is kept (its prototype reads
      VRetiredProto there), not freed }
    Pinned: Boolean;
    { how many deletes in an object's line made new shapes for it (DeleteProperty): the shapes a delete made have its
      object's count plus one, and a shape's children have its count. Beside the flags, in what was their padding }
    DeleteDepth: Byte;
    { a dictionary's in-place adds: an inline cache that passed it records this. Every shape and every in-place
      add takes a version no shape of this engine has had (ShapeVersionNext), so a cache that holds a shape's
      address and version never matches a later shape at the same address }
    Version: Cardinal;
    ProtoChild: array of record P: TValue; S: PShape; end;  { root shapes per prototype }
    { the bytes this shape is charged against HeapCeiling for (ShapeRecharge): its record and the arrays it owns }
    Charged: Int64;
    { Keys and PFlags are its parent's, lent (KeysLent there): charged to the parent until a growth copies them }
    KeysShared: Boolean;
    { a dictionary's: the last major collection that found an object with it; a dictionary no object has is
      retired (RetireDeadShapes), but for the one made last (FreshDict), which its object may not hold yet }
    LiveMajor: Integer;
  end;

  { native function: Args points at the this slot (Args[0] = this, Args[1..Argc] = arguments).
    Writes Result; returns False when an exception is pending (VM.Pending). }
  TNativeFn = function(Args: PValue; Argc: Integer; var Result: TValue): Boolean;

  TRootScanner = procedure(Visit: Pointer);

{ ---- value helpers ---- }
function IsDouble(V: TValue): Boolean; inline;
function IsInt(V: TValue): Boolean; inline;
function IsNumber(V: TValue): Boolean; inline;
function IsPtr(V: TValue): Boolean; inline;
function PtrOf(V: TValue): Pointer; inline;
function MkPtr(P: Pointer): TValue; inline;
function MkInt(I: Int32): TValue; inline;
{ 7.1.6 / 7.1.7: the integer part of D modulo 2^32, exactly (NaN and the infinities give 0); ToInt32 is its Int32 }
function DoubleToUint32Mod(D: Double): UInt32;
function IntOf(V: TValue): Int32; inline;
function MkDouble(D: Double): TValue; inline;
{ the result of + - * / on two Numbers: every boxed NaN is canonical, so a NaN result is either one of them
  (propagated) or the x86 default NaN, the only one to fix }
function MkArith(D: Double): TValue; inline;
function DoubleOf(V: TValue): Double; inline;
function MkNumber(D: Double): TValue; inline;
{ ToInt32 of an integer, or of a double below 2^53 in magnitude, else False (the general case) }
function QuickInt32(V: TValue; out I: Int32): Boolean; inline;
{ floor / ceil / Math.round on doubles over their whole range (FPC's Floor and Ceil return a 32-bit Integer);
  -0 is kept where the spec keeps it }
{ D's integer part, a zero signed as D (Int's zero is +0 on some targets: Win64's RTL); NaN and infinities as
  they are }
function DTrunc(D: Double): Double;
function DFloor(D: Double): Double;
function DCeil(D: Double): Double;
function DRound(D: Double): Double;
function NumOf(V: TValue): Double; inline;
function MkBool(B: Boolean): TValue; inline;
function IsString(V: TValue): Boolean; inline;
function IsObject(V: TValue): Boolean; inline;
function ObjOf(V: TValue): PObj; inline;
function StrOf(V: TValue): PStr; inline;
function IsNullish(V: TValue): Boolean; inline;
function IsCallable(V: TValue): Boolean; inline;

{ ---- heap ---- }
var
  GCStress: Boolean = False;
  { with GCStress: 0, a minor collection at every nursery allocation; N > 0, a single minor collection at the Nth
    nursery allocation from when it is set, after which GCStress goes off, and no major collection forced meanwhile.
    Collecting at every allocation tenures each object at the allocation after its own, so an object a normal run
    still has young when code copies it into a local, with an allocation between its making and that copy, is
    already old under GCStress alone, and the collection inside the window does not move it; a sweep over N puts
    the one collection at each point of a run while everything made before it is still young. One thread's engine at
    a time (a global, as GCStress is); N counts the nursery allocations through AllocCell that did not collect
    anyway, so code the JIT or the optimizing tier compiled before GCStress was set, which allocates inline, is not
    counted }
  GCStressAt: Integer = 0;
  GCDescribeNative: function(P: Pointer): string = nil;   { names a function template in GC diagnostics }
  GCVerify: Boolean = False;
threadvar
  { execution limits (Goccia.VM LimitsArm): Interrupt is set once a limit is spent or the host's abort handle asks:
    by the timeout thread, by the engine thread where it reads the clock (FireLimitTimerIfDue: a compile's look at
    its limits, and the poll a host without threads makes), by the instruction count, by a memory refusal or by
    that handle; from then on every back edge and call aborts, Aborting is set and no handler runs (catch or
    finally) until the run is over. AbortKind: 0 none, 1 timeout, 2 instruction limit,
    3 memory limit (GCLimitHook), 4 the host's cancellation. }
  Interrupt: LongInt;
  Aborting: Boolean;
  AbortKind: Integer;
  { NurseryLimit is the bound the allocations keep to, which a memory limit lowers (NurseryFitCeiling); NurseryEnd is
    the end of the nursery's memory, whatever the bound is. No cell is between the two, but the address of a cell a
    collection moved can be }
  NurseryStart, NurseryTop, NurseryLimit, NurseryEnd: PByte;
  GCRootScanner: procedure;   { VM visits its roots with GCVisit }
  GCMinorCount, GCMajorCount: Integer;
  GCEpoch: Integer;   { collections of either kind (GCEpochNow) }
  { Goccia.VM's typed array length fast path: [0] %TypedArray%.prototype, [1 + kind] each kind's prototype (per realm);
    the kinds' entries are cleared (undefined) once the length property or the prototype of any of them changes }
  TAWatched: array[0..TA_WATCHED_KINDS] of TValue;
  GCPromotedBytes, GCOldBytes, GCOldBytesAtMajor: Int64;
  { the bytes allocated before the nursery's used part (HeapAllocatedBytes), and the most the heap held at a
    collection or a direct old-space allocation (HeapPeakBytes) }
  GCAllocatedBytes, GCPeakBytes: Int64;
  { the objects NewObject made on this thread while CountObjects is set (the profiler's allocations) }
  ObjectsMade: Int64;

{ the calling thread has an engine }
function ThreadHasEngine: Boolean; noinline;
function CurrentInterruptWord: PLongInt; noinline;
procedure HeapInit(NurseryBytes: SizeInt);
{ an engine cloned into this thread (Goccia.Clone, ADR 0274): what HeapInit makes for the thread rather than for the
  engine (the temp root stack, the native stack guard) made again; HeapAttachedVars lists the threadvars it and
  TimeOriginInit set, which an engine image leaves out }
procedure HeapAttachClone;
function HeapAttachedVars: TArray<Pointer>;
{ The engines a thread has had: once-per-engine set-up (registering a root) keeps the generation it ran for, so a
  thread's next engine (after EngineDone) runs it again. FirstInEngine: whether Gen is not this engine's yet (and
  makes it so); SameEngine: whether it is. Not inline (a threadvar read across units, tlsscan.py). }
function FirstInEngine(var Gen: Integer): Boolean; noinline;
function SameEngine(Gen: Integer): Boolean; noinline;
{ frees this thread's heap: every cell, atom and shape; nothing of the heap may be used after it }
procedure HeapDone;
function AllocCell(Size: SizeInt; Kind: Byte): PCell;
function AllocOld(Size: SizeInt; Kind: Byte): PCell;
procedure GCVisit(var V: TValue); inline;
procedure GCVisitPtr(var P: Pointer);
procedure CollectMinor;
procedure CollectMajor;
{ the nursery's bound under HeapCeiling: no more than what old space can take of it under the ceiling, a cell taking up
  to twice its bytes there and one more cell waiting (PromotedAtMost), and at least NURSERY_MIN_ROOM, so that the
  collection that tests the limit runs before the heap can pass it. Never below the cells allocated already (IsYoung tests against the bound); a minor
  collection applies it to the emptied nursery }
procedure NurseryFitCeiling;
{ NurseryFitCeiling's bound after old space or the charged bytes grew without a minor collection (a cell born old, a
  charge): lowered to what fits into the room they leave, with the same floor, never raised and never below the cells allocated
  already, so the nursery's cells do not take the heap past HeapCeiling before the next collection tests it }
procedure NurseryFitDown;
const
  NURSERY_MIN_ROOM = 64 * 1024;
threadvar
  { Goccia.gc.maxBytes (--max-memory, goccia.json max-memory): an allocation charged against it (HeapReserve) that
    would take the heap past it collects, tests again and is refused; 0 none. Each thread's engine its own: a
    runner's workers run files with different limits side by side (an agent's thread takes its starter's) }
  HeapCeiling: Int64;
type
  { one engine's part in a memory limit that holds for several: for an engine and all that run inside its calls, at
    every depth. Of such engines one at a time runs. What the others hold is noted when the thread leaves them
    (HeapLeaves) and taken off the limit of the next one when it gets the thread (HeapReturns), so each may take what
    is free at the time, and an engine that a callback of an inner one calls may too. An engine that waits is collected
    before one of the others is refused memory (HeapMakeRoom). Inner shares are freed before outer ones, each after its
    engine }
  THeapShare = class
  private
    FOuter: THeapShare;
    { the engine's own limit, 0 while it has none; what it holds; and what it and the shares inside it hold }
    FLimit, FHeld, FWhole: Int64;
    { the outermost share, and the shares of its engines from its FNewest on, each FOlder made before }
    FFirst, FNewest, FOlder: THeapShare;
    { for HeapCollectWaiting while the engine waits: the engine as Goccia.EngineSwitch knows it, nil once it has been
      collected, and when it waits where it cannot be (HeapRestsAt) }
    FWaiting: TObject;
    procedure Hold(Bytes: Int64);
    function Room: Int64;
  public
    { inside AOuter's engine; nil: no engine's }
    constructor Create(AOuter: THeapShare);
    destructor Destroy; override;
  end;

{ the engine's memory limit from here on: HeapCeiling, within what the engine's share leaves it, and the nursery's bound
  under that }
procedure HeapLimitTo(Limit: Int64);
{ the ceiling that Limit would give the engine }
function HeapLimitWithin(Limit: Int64): Int64;
{ the engine's share, nil for none }
function HeapShare: THeapShare;
procedure SetHeapShare(Share: THeapShare);
{ for Goccia.EngineSwitch: the thread leaves the engine, AEngine, for another one, and gets back to it }
procedure HeapLeaves(AEngine: TObject);
procedure HeapReturns;
{ collects the engine, which only has the thread for that, whatever it holds }
procedure HeapCollect;
{ whether Bytes more fit under HeapCeiling, after collections of the engines that wait under the same limit, one after
  another until they do: their garbage is no reason to refuse this one, whose own values stay where they are }
function HeapMakeRoom(Bytes: Int64): Boolean;
threadvar
  { TempTop + 1 in a native whose values are all rooted, so that the engine can be collected while another one has the
    thread; 0 for nowhere. Only such a native sets it, for its own call. The thread is at that place, and in no call
    further in, while TempTop is what it was: a call that a host makes from there roots the async context first
    (Goccia.Handles' StartUse). One that opens an entry roots nothing, but then no native runs, and this is 0 }
  HeapRestsAt: Integer;
var
  { HeapCollect in an engine that waits (FWaiting), from Goccia.EngineSwitch }
  HeapCollectWaiting: procedure(AEngine: TObject) = nil;
{ whether what the engine holds is within HeapCeiling, after a full collection when it is not yet: the caller's values
  stay rooted }
function HeapWithinCeiling: Boolean;
{ the old generation and the nursery's used part (Goccia.gc.bytesAllocated) }
function HeapUsedBytes: Int64;
{ every byte the heap has allocated since HeapInit, garbage included (a CLI report's allocatedDuringRunBytes) }
function HeapAllocatedBytes: Int64;
{ the most the heap has held since HeapInit, garbage included until a collection frees it (peakLiveBytes) }
function HeapPeakBytes: Int64;
{ whether Bytes more fit under HeapCeiling, after a collection when they do not yet (a full one, unless the minor one
  makes room for bytes that only the rounding of the nursery's cells kept out): the charge of an allocation a
  RangeError refuses (an ArrayBuffer's bytes). Collects: the caller's values stay rooted. ReportBytes is the requested
  size recorded when refused (defaults to Bytes) }
function HeapReserve(Bytes: Int64; ReportBytes: Int64 = -1): Boolean;
{ after a refusal's full collection, which can end a few bytes within the limit: a shape or an atom that the script's
  catch block makes would take the heap past it, and the next allocation would refuse again (HeapNativeCharge). So
  charges ask for a collection only NURSERY_MIN_ROOM past what that one left. Every full collection sets the bound anew:
  called after HeapReserve's, and after the one that measures what the script holds (Goccia.VM's SettleMemoryRefusal) }
procedure HeapSpareCharges;
{ the reservation a heap cell of Size bytes needs before it is made (ADR 0202): none for one that starts in the
  nursery (AllocCell: at most a sixteenth of the nursery's bound), which the nursery's bound holds (NurseryFitCeiling
  and NurseryFitDown keep it within the room HeapCeiling leaves, at least NURSERY_MIN_ROOM). One that starts in old
  space is HeapReserve of the bytes old space charges for it, which counts the nursery's used part as AllocCell's
  limit test does. Collects only when that does not fit: the caller's values stay rooted }
function HeapReserveCell(Size: Int64): Boolean;
{ HeapReserveCell for a flat string of Len code units (NewString) }
function HeapReserveString(Len: Int64): Boolean;
{ NewString(Len) after HeapReserveString(Len), in one call: False when the string does not fit under HeapCeiling after
  a full collection, with nothing made, S nil and the refusal recorded for the caller's RangeError (Goccia.VM's
  NewStringChecked throws it). Collects }
function NewStringReserved(Len: Integer; out S: PStr): Boolean;
{ Native storage owned by one engine. Charge growth before allocating and release it when the owner frees it.
  A match holding an unrooted heap pointer can ask for a check that never collects. }
type
  THeapExternalCharge = record
  private
    FBytes: Int64;
  public
    function TryGrow(const ABytes: Int64; const ACanCollect: Boolean = True): Boolean;
    procedure Release(const ABytes: Int64);
    procedure Clear;
  end;
  PHeapExternalCharge = ^THeapExternalCharge;
  { a refused reservation, as it counts toward the run's end (ReserveRefusedBytes, ReserveRefusedLack), and the heap
    that refused it. Bytes 0: none that counts }
  THeapRefusal = record
    Bytes, Lack: Int64;
    Heap: Pointer;
  end;
  EHeapExternalMemoryLimit = class(Exception)
  public
    { what was refused, for the script that gets the error (Goccia.VM's ThrowHostRefusal, CountHostRefusal): other
      reservations that the host makes before then do not touch it }
    Refusal: THeapRefusal;
    { for the reservation that was refused just now. One of Create's carries none: what a native of the engine raised it
      for is still on record for this thread }
    constructor CreateRefused(const AMessage: string);
  end;
{ the last refused reservation, which is on record no more: one that its host handles itself counts nothing }
function HeapTakeRefusal: THeapRefusal;
{ ARefusal on record again, none if another engine's heap refused it }
procedure HeapPutRefusal(const ARefusal: THeapRefusal);
{ counts ABytes more that the host keeps because of the script, until the engine ends; False: past the memory limit }
function HeapKeepForHost(ABytes: Int64): Boolean;
{ ABytes of it were not kept after all }
procedure HeapDropForHost(ABytes: Int64);
function HeapChargedExternalBytes: Int64;
const
  { what the native allocator adds to each block it hands out (FPC's heap manager: its size word, rounded up) }
  NATIVE_BLOCK_OVERHEAD = 16;
  { the least an array index stored past ArrayDenseMax costs, charged as it is added: its slot in the object's
    overflow array (8), its key and flags in the dictionary shape (9) and its entry in the shape's hash at half
    load (24); the index's atom comes on top the first time the index is used anywhere }
  SPARSE_INDEX_BYTES = 41;
{ The engine's native memory for property keys and object layouts, held outside the heap and charged against
  HeapCeiling with the external bytes: atoms, key atoms and symbols, which live as long as the engine
  (HeapPermanentBytes), and shapes with the key, flag and hash arrays they own, freed with their prototype or, for a
  dictionary shape, its object. Delta is what was allocated (negative: freed). A charge that takes the heap over
  HeapCeiling asks for a collection: the next nursery allocation runs it; a permanent charge that alone passes the
  ceiling, which no collection of the engine can undo, marks the refusal at once (GCLimitHook), once the engines that
  wait under the same limit have made what room they can. Never collects the engine or allocates }
procedure HeapNativeCharge(Delta: Int64; Permanent: Boolean);
function HeapNativeBytes: Int64;
function HeapPermanentBytes: Int64;
{ the collection a charge over HeapCeiling asked for, run now (CollectMinor, then CollectMajor when the heap stays over
  the ceiling), for a native loop that charges without allocating a cell (an object's attributes changed one by one):
  called where the loop's values are rooted, as for an allocation }
procedure HeapChargeCollect;
{ the bytes AllocOld charges for a cell of Size bytes: 8-byte alignment and, up to LARGE_LIMIT, its size class }
function CellBytes(Size: Int64): Int64;
{ the bytes of an object cell with InlineCap inline slots, as AllocOld charges it }
function ObjectCellBytes(InlineCap: Int64 = 0): Int64;
{ the bytes of a value array of Len slots (an array's elements), and of a string of Len code units, as the heap
  allocates them }
function ValueArrayBytes(Len: Int64): Int64;
function StringBytes(Len: Int64): Int64;
var
  { the bytes held outside the heap that count against HeapCeiling (SharedArrayBuffer blocks), for every thread }
  HeapExternalBytes: Int64 = 0;
  { some thread profiles its allocations: NewObject counts ObjectsMade }
  CountObjects: Boolean = False;
procedure HeapExternalAdd(Delta: Int64);
var
  { a full collection that leaves the heap and charged external bytes over HeapCeiling calls it (Goccia.VM: the run ends at
    its next back edge or call, past every handler); it must not allocate }
  GCLimitHook: procedure = nil;
  { a full collection that leaves them within HeapCeiling calls it (Goccia.VM: the script freed what a refusal asked it
    to); it must not allocate. A reservation's collection calls it only when the reservation then fits }
  GCLimitClearHook: procedure = nil;
threadvar
  { the last reservation HeapReserve refused after a full collection that ended within HeapCeiling, no larger than
    HeapCeiling itself (0: none since a reservation fitted), and how many bytes too few that collection left for it:
    Goccia.VM's ThrowMemoryLimit counts it toward the run's end when the refusal reaches the script (ADR 0210) }
  ReserveRefusedBytes, ReserveRefusedLack: Int64;
  { what the script let go of since HeapHeldMark, in bytes: cells that were live at the two marks before it too (Long),
    and cells that were not, with the shared blocks a collection released, whose age is not known (Short) }
  HeapHeldGoneLong, HeapHeldGoneShort: Int64;
  { the reservations HeapReserve refused on this thread so far, after its collection (Goccia.VM's MemoryRefusalCount
    adds them: a refused charge's native raises its own exception, as a regular expression's compile does). A refusal
    the native recovers from, retrying smaller, still counts }
  HeapRefusals: Int64;
  { the bytes of the last reservation HeapReserve refused after its collection, of any size (0: none since Goccia.VM's
    LimitsArm or LimitsDisarm): the memory limit's message when a refusal no script could catch ends a set-up step
    (Goccia.VM EndOnMemoryRefusal) }
  HeapRefusedBytes: Int64;
{ The cells old space holds are marked as held, right after a full collection, so that the sweeps that follow count
  those that die (HeapHeldGoneLong, HeapHeldGoneShort, 0 again here). Goccia.VM marks them at each memory refusal, which
  tells what a script dropped of what it had kept from what each of its rounds makes and drops, whatever their sizes
  (ADR 0423): the marks count to three, since a promise of one round can live into the next. They lie beside the pages,
  two bits for a cell (at most 4 KiB for a page of 256 KiB), and are not there before the first refusal.
  A refusal's own error (ofRefusal) is not marked the first three times, nor its slots or a string of theirs that no
  earlier mark found: each refusal makes one, as long as its stack is deep, and a script that keeps only the last lets
  go of nothing }
procedure HeapHeldMark;
{ counts from 0 again, with the marks as they are }
procedure HeapHeldCountAgain;
{ the marks are dropped (the run is over) }
procedure HeapHeldForget;
{ weak references: GCWeakHook runs after marking/evacuation in every collection, before old space is swept.
  In it, GCSurvives says whether a cell lives on and updates P when the cell moved. The hook must not allocate. }
var GCWeakHook: procedure = nil;
{ like GCWeakHook, run right after it: Goccia.Weak's boxes (WeakRef, FinalizationRegistry) }
var GCWeakRefHook: procedure = nil;
{ ephemerons (Goccia.Weak's WeakMap tables): after marking drains, called again and again while it returns True (it
  visited more values, which were drained in between); then GCWeakRefHook. It may flag cells cfEphKey: the cells of
  those that marking reaches afterwards are listed (GCEphKeyCount / GCEphKeyAt, the original address of an evacuated
  cell) until GCEphKeysClear }
var GCEphemeronHook: function: Boolean = nil;
function GCEphKeyCount: Integer;
function GCEphKeyAt(I: Integer): Pointer;
procedure GCEphKeysClear;
{ the list is not whole: the system had no memory for it since the last GCEphKeysClear }
function GCEphKeysMissing: Boolean;
{ this minor collection found no memory to move every live young cell to old space. Those stay where they are, and what
  names young cells for the next minor collection goes on naming them. The collection raises EOutOfMemory at its end }
function GCYoungKept: Boolean;
{ P lies in the nursery (outside Goccia.Core: each threadvar read in a statement of its own) }
function GCIsYoung(P: Pointer): Boolean;
{ GCVisit for other units (not inlined: its threadvar reads stay in this unit) }
procedure GCVisitValue(var V: TValue);
{ like GCWeakHook, for releasing what dead cells held outside the heap (Goccia.Shared's buffer references,
  Goccia.FFI's tie rows): each hook added runs after every collection, in the order added }
type
  TGCFinalizeHook = procedure;
procedure AddGCFinalizeHook(Hook: TGCFinalizeHook);
function GCSurvives(var P: Pointer): Boolean;
function GCInMinor: Boolean;
procedure WriteBarrier(Container: PCell; V: TValue); inline;
procedure Remember(Container: PCell);
{ WriteBarrier's: Remember for Container, an old cell, which gets V, a pointer into the nursery. Under --gc-verify a
  V at or past the nursery's top leads to no cell: a cell a collection moved, kept across it by native code (#2830) }
procedure RememberStored(Container: PCell; V: TValue);

{ temp roots for native code: push values that must survive allocation }
threadvar
  { the values natives keep rooted while they allocate, as a stack: a mapping of TEMP_ROOTS_MAX values whose pages
    are committed as they are touched, so a native recursion that roots values at every level (a Proxy chain) has
    room long after the native stack guard (NativeStackLow) has stopped it. Windows commits no page by itself, and
    WebAssembly's linear memory has no lazy virtual mappings: there only the first values can be used,
    and PushRoot has more made usable, up to TEMP_ROOTS_MAX: on WebAssembly in a larger block, their number in
    TempCap, and on Windows in place, how many it may fill in the word before the first (TRootsHead). }
  TempRoots: PValue;
  {$IFNDEF GOCCIA_COMMIT_STEPS}
  TempTop: Integer;
  {$ENDIF}
  {$IFDEF CPUWASM}
  TempCap: Integer;
  {$ENDIF}
{$IFDEF GOCCIA_COMMIT_STEPS}
type
  { the word before the first temp root: how many PushRoot may fill, and how many there are. A native that uses the
    roots looks up one thread variable for them instead of two, which is a function call each on Windows }
  TRootsHead = record Cap, Top: Integer; end;
  PRootsHead = ^TRootsHead;
function TempTop: Integer; inline;
{$ENDIF}
{$IF DEFINED(CPUWASM) OR DEFINED(GOCCIA_COMMIT_STEPS)}
procedure GrowTempRoots;
{$ENDIF}
{$IFDEF GOCCIA_COMMIT_STEPS}
{ makes N more temp roots usable, or as many as TEMP_ROOTS_MAX leaves }
procedure ReserveTempRoots(N: Integer);
{$ENDIF}
procedure PushRoot(V: TValue); inline;
{ PushRoot into the one place that it always leaves free (GOCCIA_COMMIT_STEPS), without a check that could call: for
  FastLoop, and popped before anything else uses it }
procedure PushSpareRoot(V: TValue); inline;
function RootAt(I: Integer): TValue; inline;
procedure PopRoots(N: Integer); inline;

{ ---- strings and atoms ---- }
function StrBufOf(S: PStr): PStrBuf; inline;
function StrChars(S: PStr): PWideChar; inline;
function NewString(Len: Integer): PStr;
function StrFromUnicode(const S: UnicodeString): TValue;
function StrToUnicode(S: PStr): UnicodeString;
function StrHash(S: PStr): UInt32;
const
  { the Try functions on strings and atoms look at the deadline and a host's abort after this many code units }
  STR_CMP_POLL_UNITS = 65536;
{ makes S's hash ahead of StrHash, which cannot stop. False: the run is to stop, and S has no hash }
function TryStrHash(S: PStr): Boolean;
function StrEquals(A, B: PStr): Boolean;
{ False: the run is to stop, and Eq is not the answer }
function TryStrEquals(A, B: PStr; out Eq: Boolean): Boolean;
function Atomize(S: PStr): PStr;
function AtomOf(const S: UnicodeString): PStr;
{ Atomize and AtomOf, which look at the limits as they hash, compare and copy the text. False: the run is to stop, and
  no atom was made }
function TryAtomize(S: PStr; out Atom: PStr): Boolean;
{ the atom of S's text, or nil when there is none: none is made (a read of a key no object holds, #3634). A found atom
  is kept in S as Atomize keeps it }
function FindAtom(S: PStr): PStr;
{ FindAtom, which looks at the limits as it hashes and compares a long text. False: the run is to stop, and Atom is not
  the answer }
function TryFindAtom(S: PStr; out Atom: PStr): Boolean;
function TryAtomOf(const S: UnicodeString; out Atom: PStr): Boolean;
{ the atom for Len characters at P (interned on first sight): the scanner's identifiers, straight from the source }
function AtomOfChars(P: PWideChar; Len: Integer): PStr;
{ AtomOfChars with H the characters' hash before its finish: Goccia.StringHash's StringHashStart, then each
  character's step with StringHashUnit and STRING_HASH_PRIME }
function AtomOfCharsHashed(P: PWideChar; Len: Integer; H: UInt32): PStr;
{ the atom of an integer's decimal text (ToString of an integral Number), without an RTL string }
function IntAtom(I: Int64): PStr;
{ IntAtom's atom when the text is interned already, else nil (no atom is made: no shape can hold the key) }
function IntAtomIfExists(I: Int64): PStr;
{ Key atoms no source text can name: kept out of the atom table, told apart by Hdr.Extra (kfSymbol: a
  Symbol's key, its Symbol in the payload; kfPrivate: a class's private name; kfInternal: an engine slot).
  Text is only a description. Ordinary keys (atoms) have Extra 0. }
const
  kfSymbol = 1; kfPrivate = 2; kfInternal = 4;
  { stands for a built-in's internal slot, so an object holding one is an instance of that built-in
    (HasBuiltinSlot), which structuredClone refuses unless a branch for a cloneable type (DOMException, Blob, File)
    takes it first. With kfPrivate: a private name of a class that a prelude defining built-ins makes (Goccia.VM's
    XPrivateKeyAt, Goccia.Instructions' pkBuiltins). With kfInternal: the key that brands an object native code made
    (ShadowRealm, the FFI's objects, module sources; ADR 0297), which the engine reads only on the object itself }
  kfBuiltinSlot = 16;
  { a flat ckString owned exclusively by cfSlice views that grow backward from the end (PrependChars);
    never exposed to JavaScript directly. Its Hash field holds UsedStart (0..Len): characters at indices
    >= UsedStart are immutable forever, and indices < UsedStart are free prefix space. }
  kfPrependBuf = 8;
  { a concatenation buffer's Hdr.Extra: sbPrepended once a prepend made the buffer or wrote into it, sbAppended once
    an append wrote into it in place or copied a buffered string into it, sbPrependedInPlace once a prepend wrote into
    it in place; a new buffer carries the marks of the buffer it copies. Only a prepend whose carried marks show an
    earlier one gives a new buffer room at the front: all of it once prepends have written in place and no append has
    (a run of prepends), else half, so that a wrap of a once-prefixed string still appends in place. A one-off
    "<" + s + ">" copies s once, and an append makes no room before the text }
  sbPrepended = 1;
  sbAppended = 2;
  sbPrependedInPlace = 4;
  { the code units between where a concatenation buffer's characters start and where a flat string's do (4 on 64-bit
    targets, 2 on 32-bit): a slice of a buffer from its code unit K holds the offset K - STRBUF_SLICE_SHIFT }
  STRBUF_SLICE_SHIFT = (SizeOf(TStr) - SizeOf(TStrBuf)) div SizeOf(WideChar);
  { PrependChars status codes }
  PREPEND_OK = 0;
  PREPEND_TOO_LONG = 1;
  PREPEND_NO_MEMORY = 2;
function NewKeyAtom(const Text: UnicodeString; Flags: Word): PStr;
{ NewKeyAtom of an atom's text, with the atom's hash }
function NewKeyAtomOf(Atom: PStr; Flags: Word): PStr;
{ NewKeyAtomOf, which looks at the limits as it copies the text. False: the run is to stop, and no key was made }
function TryNewKeyAtomOf(Atom: PStr; Flags: Word; out Key: PStr): Boolean;
{ a permanent cell allocated outside the atom tables (a Symbol, a BigInt a snapshot holds): HeapDone frees it with
  the engine's heap }
procedure AddPermanentCell(P: Pointer);
{ the internal keys under which the global object holds the using-declaration helpers (Goccia.Disposal), for the
  compiler: 0 AddDisposableResource, 1 DisposeResources, 2 its async form }
function UsingKey(I: Integer): PStr;
function KeyPayload(K: PStr): PValue; inline;
{ A followed by B. A result of 256 or more code units is a view of a growable buffer (TStrBuf): B appended in place
  when A ends where its buffer's text ends and room follows, A prepended in place when B starts where its buffer's
  text starts and room precedes, else both written into a new buffer: 1,024 code units for a result of 512 or fewer,
  made at once as a short string is; a larger one is reserved first (ADR 0202, ConcatBufferCap): twice the result
  when that fits, else the result and half the room left beside it. The room goes after the text, or, for a prepend to a
  string a prepend made, half before it, or all before it once prepends have written in place (the sb marks). VHole, which no concatenation is, when the result would be
  longer than MAX_STRING_LENGTH, tested before anything else, so nothing is reserved, collected or allocated (the
  caller throws RangeError 'Invalid string length'); VUndefined, which no concatenation is either, when not even the
  result fits under HeapCeiling after a full collection, with nothing allocated and the refusal recorded for the
  caller's RangeError (Goccia.VM's ConcatStringsValue and ConcatRefused throw both); a TValue rather than a Boolean and
  an out parameter, so that the result of the common case comes back in a register. Collects }
function ConcatStrings(A, B: PStr): TValue;
{ Prepends Prefix[0..PrefixLen-1] (static, non-GC memory) to string S, sharing a growable prepend backing
  buffer via cfSlice views so repeated prepends stay O(n) in memory and time. }
function PrependChars(Prefix: PWideChar; PrefixLen: Integer; S: PStr; MaxLen: Integer; out Res: TValue): Integer;
{ the Len code units of S from Start. A result of SLICE_MIN or more code units of a flat string or a slice shares its
  characters (a cfSlice view); one of a buffered string (a concatenation's growable buffer) is copied, and the copy is
  reserved first (ADR 0202): False when it does not fit under HeapCeiling after a full collection, with nothing
  allocated, Res undefined and the refusal recorded for the caller's RangeError (Goccia.VM's SubStringValue throws
  it). Collects }
function SubString(S: PStr; Start, Len: Integer; out Res: TValue): Boolean;
{ a substring shorter than SLICE_MIN code units (a code unit or a code point): S itself when it is the whole of S,
  else a one-code-unit atom or a copy, never refused (a small cell, which the nursery's bound refuses at the next
  safe point as any other). Collects }
function ShortSubString(S: PStr; Start, Len: Integer): TValue;
function StrCompare(A, B: PStr): Integer;
function TryStrCompare(A, B: PStr; out Cmp: Integer): Boolean;

{ ---- shapes ---- }
function RootShapeFor(Proto: TValue): PShape;
function NewDictShape(Proto: TValue): PShape;
{ a fresh shape with S's properties and no transitions: an object that takes it misses every inline cache
  that recorded S (the global object, when a global lexical binding starts to shadow one of its properties). A
  dictionary is its object's alone, so the fresh one takes its arrays and S holds nothing any more: the object has to
  take the fresh one }
function ShapeFork(S: PShape): PShape;
function ShapeLookup(S: PShape; Key: PStr): Integer;
{ O holds a key marked kfBuiltinSlot (a prelude built-in's private element, or the internal key that brands an object
  native code made): an instance of a built-in, whatever its prototype is now }
function HasBuiltinSlot(O: PObj): Boolean;
const
  { an object that gets a property beside this many has a shape of its own (a dictionary), which grows in place }
  WIDE_SHAPE_KEYS = 64;
{ the shape of S's keys and Key. A dictionary when S is one or is wide, or when there is no room to record a transition
  from S (#4161): one object's alone, so a caller that keeps the shape for further objects looks at IsDict first }
function ShapeAdd(S: PShape; Key: PStr; Flags: Byte): PShape;
procedure ScanShapesForGC;
{ S was retired by a major collection: its prototype died, so no object has it or can get it again }
function ShapeRetired(S: PShape): Boolean;
var
  { a major collection that retired shapes calls it before their records are freed, whose addresses a new shape
    can then take: everything that still names one forgets it (Goccia.VM: the templates' inline caches and constructor
    caches, the megamorphic cache, the compiled code's define and private-member caches, the optimizing tier's
    double shapes). Machine code's own shapes are pinned (TShape.Pinned) and never freed. The shapes the realms'
    intrinsics have (FunctionShape, EmptyShapeForArray, RegExpShape and the like) never retire: the realms keep
    their intrinsics. It must not allocate. }
  GCShapeSweepHook: procedure = nil;
function NurseryCellOK(V: TValue): Boolean;
procedure CheckRoot(const V: TValue; const Where: string; I: Integer);

{ ---- objects ---- }
var
  { bumped when an object used as a prototype (one with a root shape: Hdr.Extra) gains an accessor or a
    read-only property, or a new prototype: a cached add transition (Goccia.VM opSetProp) holds the epoch it was
    made in, as its proof that no setter or read-only property on the chain applies. Shared by the agents'
    threads (a global loads cheaper than a threadvar): another agent's bump only costs a cache miss. }
  ProtoEpoch: Integer;
  { Goccia.VM's: forgets the cached add transitions of this agent's code (those CacheAddTransition listed) }
  ProtoChangeHook: procedure = nil;
threadvar
  { Goccia.VM's megamorphic get cache: (shape, key) entries for sites whose inline cache is full (nil until one is) }
  MegaICTab: Pointer;
  { no add transition is cached while a proxy is some object's prototype (its [[Set]] is the handler's) }
  AddICUnsafe: Boolean;
  ObjectProto, FunctionProto, ArrayProto, StringProto, NumberProto, BooleanProto,
  ErrorProto, IteratorProto, ArrayIteratorProto, GeneratorProto, MapProto, SetProtoObj, SymbolProto: TValue;
  EmptyShapeForArray: PShape;

function NewObject(Shape: PShape; InlineCap: Integer; OKind: Byte): PObj;
{ NewObject's object made with no collection, for code whose registers a collection cannot yet see (an optimized
  region's exit making the objects it never allocated): in the nursery while it has room, else in old space }
function NewObjectNoGC(Shape: PShape; InlineCap: Integer; OKind: Byte): PObj;
function NewPlainObject(Proto: TValue; InlineCap: Integer): PObj;
function NewValueArray(Cap: Integer): PValueArray;
function NewClosurePair(Shape: PShape; NP: Integer; out Ups: PValueArray): PObj;
function NewGeneratorPair(Shape: PShape; Cap, Fill: Integer): PValueArray;
function NewArray(Len: Integer; Cap: Integer): PObj;
{ a module's cell table (okModCells) of N slots, each with no cell yet }
function NewModCells(N: Integer): PObj;
{ its slots }
function ModCellsOf(O: PObj): PValueArray; inline;
function NewUpval: PUpval;
function NewAccessor(Getter, Setter: TValue): PAccessor;
function KindFlags(O: PObj): Byte; inline;
procedure SetKindFlags(O: PObj; Code: Byte); inline;
function IsNoFailure(V: TValue): Boolean;
function GetSlot(O: PObj; I: Integer): TValue; inline;
procedure SetSlot(O: PObj; I: Integer; V: TValue); inline;
{ whether there is room for what the next property, Key, of O makes grow, an object that PropertyGrows is true of: its
  overflow slots, and the names, flags and hash of a wide shape, each of which doubles (#3748). Reserved as HeapReserve
  reserves, so False, with O unchanged and the refusal recorded for the caller's RangeError (Goccia.VM's ReserveProperty
  throws it), when it does not fit after a full collection. Collects: O, and the value the property is to get, stay
  rooted }
function WidePropertyReserved(O: PObj; Key: PStr): Boolean;
{ whether one more property makes an array of O's grow that WidePropertyReserved reserves: mostly not, and then nothing
  has to be rooted for it. Not for an object that is not wide: what grows there is a small cell, which the nursery's
  bound refuses at the next safe point }
function PropertyGrows(O: PObj): Boolean; inline;
function WidePropertyGrowth(O: PObj): Int64;
{ the bytes that the wide shape of an object with Count properties added one after the other holds, its hash included }
function WideShapeBytes(Count: Integer): Int64;
{ the bytes that the names of the indexes 0 to Count - 1 still take, those that have none yet }
function IndexNameBytes(Count: Integer): Int64;
function AddProperty(O: PObj; Key: PStr; V: TValue; Flags: Byte): Integer;
{ AddProperty's store once its new shape is known (NewShape: O's shape plus the property in its last slot, an
  add transition an inline cache recorded): the overflow slots grown as needed; can collect }
function AddPropertyTo(O: PObj; NewShape: PShape; V: TValue): Integer;
function GetOwnSlot(O: PObj; Key: PStr): Integer; inline;
procedure DeleteProperty(O: PObj; Key: PStr);
procedure ChangeFlags(O: PObj; Key: PStr; Flags: Byte);
function ProtoOf(O: PObj): TValue; inline;
procedure SetProto(O: PObj; P: TValue);
procedure ProtoChanged;
procedure ArraySetLength(A: PObj; NewLen: Integer);
procedure ArrayPush(A: PObj; V: TValue);
{ ArrayPush with the growth of A's elements reserved before it is made (HeapReserveCell, ADR 0202), for a native loop
  that pushes as many values as the script's input decides and reaches no safe point at which an unreserved growth
  would be refused: False, with A unchanged and the refusal recorded for the caller's RangeError (Goccia.VM's
  ArrayPushChecked throws it), when the grown elements do not fit after a full collection. Collects: A and V stay
  rooted }
function ArrayPushReserved(A: PObj; V: TValue): Boolean;
function ArrayLen(A: PObj): Integer; inline;
{ an array's length: past its elements' when ofBigLen is set (the indices past them are shape properties) }
function ArrayLength(A: PObj): Int64; inline;
{ sets an array's length to any valid one (at most 2^32-1); the caller removed what lies at or past it }
procedure ArraySetLengthAny(A: PObj; NewLen: Int64);
{ an array's length past its elements, which stay as they are (NewLen at least their count) }
procedure ArraySetLengthSparse(A: PObj; NewLen: Int64);
{ deletes an array's shape index properties at or past NewLen from the last; Result the length left }
function ArrayDropShapeIndices(P: PObj; NewLen: Int64): Int64;
procedure EnsureElementsCap(A: PObj; Need: Integer);
{ EnsureElementsCap with the grown elements reserved before they are made (HeapReserveCell, ADR 0202), for a native
  loop that grows one array by as much as the script's input decides and reaches no safe point at which an unreserved
  growth would be refused: False, with A unchanged and the refusal recorded for the caller's RangeError, when they do
  not fit after a full collection. Collects: A stays rooted }
function EnsureElementsCapReserved(A: PObj; Need: Integer): Boolean;
procedure ValueArrayStore(VA: PValueArray; I: Integer; V: TValue); inline;

{ ---- conversions without calling JS ---- }
function IntToStrValue(I: Int32): TValue;
function NumberToStr(D: Double): TValue;
function PrimitiveToNumber(V: TValue): Double;
function ToBool(V: TValue): Boolean; inline;
function TypeOfStr(V: TValue): UnicodeString;
function IndexFromValue(V: TValue; out Idx: Int64): Boolean; inline;
function IndexFromString(S: PStr; out Idx: Int64): Boolean;

{ ---- the language profile ---- }
type
  { GocciaScript's recommended profile with the compatibility flags and unsafe options a host turned on. The
    zero value (Restricted False) is the whole language, as the conformance host and the preludes run it; a
    restricted profile turns on only the forms its flags name (docs/language.md, Compatibility Flags). Code
    compiles under the profile active when its source was parsed: a lazy source keeps its own. }
  TLangProfile = record
    Restricted: Boolean;
    Asi, VarDecl, FuncDecl, ForLoop, WhileLoop, LooseEq, NonStrict, ArgumentsObject, Labels, ForIn,
      { the Annex B surfaces the recommended profile leaves out: the globals escape and unescape (ADR 0177), read
        when the host is installed, and B.1.1 HTML-like comments in Script code (ADR 0222), which only this switch
        turns on, in an unrestricted profile too }
      AnnexB,
      WarningUnsupported, FunctionCtor, ShadowRealm, StrictTypes: Boolean;
  end;

{ the profile new code compiles under, through noinline routines (an inline threadvar access in another unit
  can get FPC 3.3.1's absolute relocation, tlsscan.py) }
function ActiveProfile: TLangProfile; noinline;
procedure SetActiveProfile(const P: TLangProfile); noinline;
{ the profile's switches, all on for an unrestricted one }
function ProfileNonStrict: Boolean; noinline;
function ProfileArgumentsObject: Boolean; noinline;
function ProfileFunctionCtor: Boolean; noinline;
{ ES2026 B.1.1 HTML-like comments in Script code (a Script, eval code, a Function's parameters and body): only under
  compat-annex-b, whether the profile is restricted or not (ADR 0222). Module code never has them. }
function ProfileHTMLComments: Boolean; noinline;
{ types-as-comments annotations checked at run time (strict-types; off for an unrestricted profile) }
function ProfileStrictTypes: Boolean; noinline;
{ errors carry a stack trace (GocciaScript's hosts; not the conformance host) }
function ProfileStackTraces: Boolean; noinline;
{ the collections so far (minor and major): unchanged across a call, nothing moved or was freed meanwhile. Not
  inline: fpc-toolchain 3.3.1+4 can fold a second threadvar read of an expression into an absolute address }
function GCEpochNow: Integer; noinline;
{ O, an object other objects have as prototype, had its length property or prototype changed: when it is one of
  TAWatched, the typed array length fast path is off in this realm }
procedure TAWatchedChanged(O: PObj);

{$IFNDEF CPU64}
{ the RTL's 64-bit exchanges a 32-bit target lacks, by the compiler's 64-bit compare-and-swap (cmpxchg8b) }
function InterlockedCompareExchange64(var Target: Int64; NewValue, Comperand: Int64): Int64;
function InterLockedExchangeAdd64(var Target: Int64; Source: Int64): Int64;
function InterLockedExchange64(var Target: Int64; Source: Int64): Int64;
{$ENDIF}

{ ---- file paths ---- }
{ S names a file from the root: a leading /, on Windows a leading \, and there and on WASI a drive (C:\ or C:/), since
  a WASI host on Windows can preopen a directory under such a name }
function IsAbsoluteFilePath(const S: UnicodeString): Boolean;

{ ---- memory from the system ---- }
{ Size bytes of zeroed memory whose pages the system supplies on first touch (nil when it has none) }
function OSAllocZeroed(Size: PtrUInt): Pointer;
{ Size bytes of reserved memory whose pages the system supplies on first touch: on WebAssembly a recycled block from
  an earlier engine in the same instance is reused without re-zeroing (fresh memory.grow pages are already zeroed).
  Under GOCCIA_COMMIT_STEPS only the first Usable bytes are, and OSCommit has to make the others so (nil when the
  system has not even those) }
function OSAllocReserved(Size, Usable: PtrUInt): Pointer;
{$IFDEF GOCCIA_COMMIT_STEPS}
{ makes Size bytes from P, inside a block of OSAllocReserved's, usable (zeroed; what already was keeps its content), or
  raises EOutOfMemory when the system has no more memory to commit }
procedure OSCommit(P: Pointer; Size: PtrUInt);
{$ENDIF}
procedure OSFree(P: Pointer; Size: PtrUInt);

{ ---- the deadline on a host without threads ---- }
{$IFDEF GOCCIA_NO_THREADS}
var
  { Goccia.VM's PollDeadline, on a host without threads (HostPlatform.inc): the run's own look at its deadline, which
    sets Interrupt once it passed, as the timer thread does elsewhere; the same routine for every engine }
  DeadlinePollHook: procedure = nil;
{$ENDIF}
{ Interrupt is set: for a native loop that reads it between steps. On a host without threads the deadline is looked
  at first, as no timer thread sets Interrupt there }
function InterruptPending: Boolean; inline;

{ ---- the native stack ---- }
{ records how far the native stack that the thread runs on may grow (its bounds from the system, a margin kept for the
  error path); call it on that stack, before deep recursion is possible }
procedure StackGuardInit;
{ the guard again with Bytes more of the stack kept free above its margin, for the native code a host lets a script
  call (Goccia.VM SetNativeStackReserve): at most half the stack, and always RESERVE_LEAVES left, so nothing on a stack
  of that size or less; nothing either where the bounds are unknown }
procedure StackGuardReserve(Bytes: PtrUInt);
{ the guard for the bounds that Goccia.NativeStackBounds has now, whichever stack the caller is on, with the reserve that
  the engine was given last }
procedure StackGuardFollow;
type
  { the guard, and the limits that the shared code has with it, for an engine that runs on another stack for a while }
  TStackGuard = record
    Limit, Margin, Reserve: PtrUInt;
    Shared: TNativeStackLimits;
  end;
function StackGuardNow: TStackGuard;
{ False when it is not as it was, because the host set another reserve meanwhile, which is the engine's on every stack }
function StackGuardRestore(const Guard: TStackGuard): Boolean;
{ True once less than the margin of the native stack is left: a native recursion (a Proxy without traps around a
  prototype cycle, a chain of bound functions) then throws a RangeError instead of overflowing the stack }
function NativeStackLow: Boolean; noinline;
{ whether a program that starts now, in an engine of its own, can use Bytes of the native stack before the first of the
  guards refuses it (the nesting checks, the highest: StackGuardReserve); where the stack's bounds are not known, by the
  calls that a nested use of the thread takes (NATIVE_DEPTH_LOAN) }
function NativeStackHolds(Bytes: PtrUInt): Boolean; noinline;
{ the address below which NativeStackLow is True (0: unguarded) }
function NativeGuardLimit: PtrUInt;
{$IFDEF GOCCIA_HIDDEN_CALL_STACK}
const
  { a host whose call stack the program cannot see (HostPlatform.inc): what a guarded entry (Goccia.VM's CallValue,
    Construct and GeneratorResume) counts in NativeDepth. A native that recurses by itself counts less for each of
    its levels, as its frames are smaller, and puts NativeDepth back when it ends }
  NATIVE_DEPTH_ENTRY = 16;
  { what a level of a value counts where JSON walks it or Goccia.ValueCopy copies it: a getter, a toJSON or a reviver
    can start another walk, whose levels come on top }
  NATIVE_DEPTH_LEVEL = 4;
  { how deep that nesting may be before NativeStackLow is True. With the 984 KB stack V8 gives WebAssembly by
    default, the deepest entries (a construct or a proxy trap recursing through the interpreter) overflowed it past
    450; this limit with the loan, the re-entry headroom and the backstop stays at 400 }
  NATIVE_DEPTH_MAX = 300 * NATIVE_DEPTH_ENTRY;
  { what a realm's set-up borrows of that depth (the depth counterpart of Goccia.VM's REALM_STACK_LOAN) }
  NATIVE_DEPTH_LOAN = 50 * NATIVE_DEPTH_ENTRY;
threadvar
  { the nesting of the guarded entries and of natives that recurse, and the depth lent beyond NATIVE_DEPTH_MAX
    (NativeDepthLend). Other units read and write NativeDepth directly, without the noinline accessor
    docs/core-patterns.md asks for: that rule keeps x86 native TLS from an absolute relocation, and only WebAssembly
    (and Lakon) define GOCCIA_HIDDEN_CALL_STACK, where threadvars are not x86 TLS (on wasm32-wasip1 they are plain
    globals) }
  NativeDepth, NativeDepthLent: Integer;
{ NATIVE_DEPTH_LOAN more depth lent (a realm's set-up, as NativeGuardLend lends it stack); the depth lent before, for
  NativeDepthRestore, which puts it back as it was however often it is called }
function NativeDepthLend: Integer; noinline;
procedure NativeDepthRestore(Old: Integer); noinline;
{ the nesting at which NativeStackLow is True }
function NativeDepthLimit: Integer; noinline;
{$ENDIF}
{ the guard moved Bytes further down the margin (a realm's set-up, which runs to a fixed depth); the old guard,
  for NativeGuardRestore }
function NativeGuardLend(Bytes: PtrUInt): PtrUInt; noinline;
procedure NativeGuardRestore(Old: PtrUInt); noinline;
{ Bytes, a distance measured against the guard's margin, as it is on this thread's stack: less on a small one, whose
  margin is smaller in the same proportion }
function NativeStackShare(Bytes: PtrUInt): PtrUInt; noinline;

{ ---- a host's environment: time zone, locale and randomness ---- }
type
  { Math.random's next value in realm Realm (a host's seeded stream or provider); False with the provider's
    exception pending }
  THostRandomFn = function(Realm: Integer; out D: Double): Boolean of object;
  { a host's clocks (a provider module): Kind 0 the epoch time, 1 the monotonic time, in nanoseconds; False with
    the provider's exception pending }
  THostClockFn = function(Kind: Integer; out Ns: Int64): Boolean of object;
threadvar
  { the zone Date, Intl and Temporal.Now take in place of TZ and the system's ('' for none) }
  TimeZoneOverride: UnicodeString;
  { the default locale Intl and the toLocale methods take in place of the system's ('' for none) }
  LocaleOverride: UnicodeString;
  { a host's Math.random (nil: the engine's own) }
  HostRandom: THostRandomFn;
  { a host's clocks (nil: the system's) }
  HostClock: THostClockFn;
  { how far the script's clocks are ahead of those, in nanoseconds: what its virtual timers waited (PassScriptTime) }
  ClockAheadNs: Int64;
  { performance.timeOrigin (epoch milliseconds) and the monotonic time performance.now() counts from
    (TimeOriginInit) }
  TimeOriginMs: Double;
  TimeOriginMonoNs: Int64;

{ ---- the host clock ---- }
{ a host's mocked clocks (fake timers): the epoch time in milliseconds Date, Temporal.Now and the like read, and
  the monotonic time performance.now reads; NaN puts back the one under the mock (HostEpochNs, HostMonoNs) }
procedure SetClockOverride(EpochMs, MonoMs: Double); noinline;
{ True with Ms the mocked epoch time }
function EpochOverride(out Ms: Double): Boolean; noinline;
{ True with Ms the mocked monotonic time }
function MonoOverride(out Ms: Double): Boolean; noinline;
{ the epoch and monotonic times in nanoseconds a script reads under the mock: a host's clock, else the system's, and
  ClockAheadNs on top; False with the host clock's exception pending }
function HostEpochNs(out Ns: Int64): Boolean; noinline;
function HostMonoNs(out Ns: Int64): Boolean; noinline;
{ the script's clocks go on by Ms milliseconds that no real time took. They stop at the last instant their count of
  nanoseconds holds }
procedure PassScriptTime(Ms: Double);
{ Ns with what the script's clocks are ahead, at most the last instant }
function AheadOf(Ns: Int64): Int64;
{ HostEpochNs in whole milliseconds, the ones before the instant (floor, for an instant before the epoch) }
function HostEpochMs(out Ms: Double): Boolean;
{ performance.now(): the milliseconds since the time origin, or the mock's monotonic time as it is; False with the
  host clock's exception pending }
function PerformanceNowMs(out Ms: Double): Boolean;
{ performance's time origin, taken as GocciaScript takes it: the monotonic time, the epoch time (the origin), the
  monotonic time again (performance.now() counts from the middle of the two); each read through the mock when
  there is one; False with the host clock's exception pending }
function TimeOriginInit: Boolean;

implementation

uses
  {$IFDEF UNIX}BaseUnix,{$ENDIF} Goccia.NumericText, Goccia.TimingUtils, Goccia.ThreadCleanupRegistry,
  Goccia.EngineFault, Goccia.StringHash,
  Goccia.NumberBits, Goccia.ThreadState;

{ FPC 3.3.1 writes a call of a procedural threadvar as a direct call of the variable in its GNU assembler output
  (`call U_$...`, for the AFL build, -Aas): called through a local copy, it is called through a register }
procedure CallGCRootScanner;
var H: procedure;
begin
  H := GCRootScanner;
  H;
end;


{$IFDEF MSWINDOWS}
{ (declared here: the Windows unit's names would hide SysUtils' in this unit) }
const
  MEM_COMMIT = $1000;
  MEM_RESERVE = $2000;
  MEM_RELEASE = $8000;
  PAGE_READWRITE = 4;
function VirtualAlloc(Address: Pointer; Size: PtrUInt; AllocationType, Protect: LongWord): Pointer; stdcall;
  external 'kernel32' name 'VirtualAlloc';
function VirtualFree(Address: Pointer; Size: PtrUInt; FreeType: LongWord): LongBool; stdcall;
  external 'kernel32' name 'VirtualFree';
{$ENDIF}

{$IFNDEF CPU64}
function InterlockedCompareExchange64(var Target: Int64; NewValue, Comperand: Int64): Int64;
begin
  Result := AtomicCmpExchange(Target, NewValue, Comperand);
end;

function InterLockedExchangeAdd64(var Target: Int64; Source: Int64): Int64;
begin
  repeat
    Result := Target;
  until InterlockedCompareExchange64(Target, Result + Source, Result) = Result;
end;

function InterLockedExchange64(var Target: Int64; Source: Int64): Int64;
begin
  repeat
    Result := Target;
  until InterlockedCompareExchange64(Target, Source, Result) = Result;
end;
{$ENDIF}

function IsAbsoluteFilePath(const S: UnicodeString): Boolean;
begin
  if S = '' then Exit(False);
  Result := S[1] = '/';
  {$IFDEF MSWINDOWS}
  Result := Result or (S[1] = '\');
  {$ENDIF}
  {$IF DEFINED(MSWINDOWS) OR DEFINED(WASI)}
  if not Result then
    Result := (Length(S) >= 3) and (S[2] = ':') and (S[3] in ['\', '/']) and
      (((S[1] >= 'A') and (S[1] <= 'Z')) or ((S[1] >= 'a') and (S[1] <= 'z')));
  {$ENDIF}
end;

{$IF DEFINED(CPUWASM) OR DEFINED(GOCCIA_COMMIT_STEPS)}
const
  { the temp roots that can be used from the start; GrowTempRoots doubles them }
  TEMP_ROOTS_INIT = {$IFDEF CPUWASM}512{$ELSE}32768{$ENDIF};
{$ENDIF}

function OSAllocZeroed(Size: PtrUInt): Pointer;
begin
  {$IFDEF UNIX}
  Result := fpmmap(nil, Size, PROT_READ or PROT_WRITE, MAP_PRIVATE or MAP_ANONYMOUS, -1, 0);
  if Result = MAP_FAILED then Result := nil;
  {$ELSEIF DEFINED(MSWINDOWS)}
  Result := VirtualAlloc(nil, Size, MEM_RESERVE or MEM_COMMIT, PAGE_READWRITE);
  {$ELSE}
  Result := AllocMem(Size);
  {$ENDIF}
end;

function OSAllocReserved(Size, Usable: PtrUInt): Pointer;
begin
  {$IFDEF CPUWASM}
  { FPC's wasm32 SysOSAlloc grows linear memory via memory.grow (already zeroed by the WebAssembly spec) and owns
    its linear brk pointer, so calling GetMem avoids both overlapping SysOSAlloc and AllocMem's FillChar pass }
  if Size = 0 then Exit(nil);
  Result := GetMem(Size);
  {$ELSEIF DEFINED(GOCCIA_COMMIT_STEPS)}
  Result := VirtualAlloc(nil, Size, MEM_RESERVE, PAGE_READWRITE);
  if (Result <> nil) and (VirtualAlloc(Result, Usable, MEM_COMMIT, PAGE_READWRITE) = nil) then
  begin
    OSFree(Result, Size);
    Result := nil;
  end;
  {$ELSE}
  Result := OSAllocZeroed(Size);
  {$ENDIF}
end;

{$IFDEF GOCCIA_COMMIT_STEPS}
procedure OSCommit(P: Pointer; Size: PtrUInt);
begin
  if VirtualAlloc(P, Size, MEM_COMMIT, PAGE_READWRITE) = nil then
    raise EOutOfMemory.Create('cannot commit more of an engine stack');
end;
{$ENDIF}

procedure OSFree(P: Pointer; Size: PtrUInt);
begin
  if P = nil then Exit;
  {$IFDEF UNIX}
  fpmunmap(P, Size);
  {$ELSEIF DEFINED(MSWINDOWS)}
  VirtualFree(P, 0, MEM_RELEASE);
  {$ELSE}
  FreeMem(P);
  {$ENDIF}
end;

const
  { what the native stack keeps for the error path and the runtime once the guard trips }
  NATIVE_STACK_MARGIN = 512 * 1024;
  { what it keeps where the shared nesting checks refuse: above the guard by Goccia.VM's REENTRY_HEADROOM (128 KiB) and
    64 KiB more for the frames between a parse and the re-entry that runs it }
  NESTING_CHECK_MARGIN = NATIVE_STACK_MARGIN + 192 * 1024;
  { a small stack keeps a part of itself instead (MarginOf), in 64ths: a quarter for the guard, and little more for the
    nesting checks, so that the 172 levels of the deepest real code (Goccia.NestingLimit) fit a stack of 1 MiB }
  SMALL_STACK = 1024 * 1024;
  NATIVE_STACK_PART = 16;
  NESTING_CHECK_PART = 17;
  { what a host's reserve (StackGuardReserve) never takes: the floors above, the JIT's a little higher, and as much
    again for the script and the host's preludes }
  RESERVE_LEAVES = 2 * 1024 * 1024;

threadvar
  NativeStackLimit: PtrUInt;   { 0: unguarded }
  NativeStackMargin: PtrUInt;  { the margin of a stack too small for NATIVE_STACK_MARGIN, else 0 }
  NativeStackReserved: PtrUInt;  { StackGuardReserve's Bytes }
  CurProfile: TLangProfile;
  { the mocked clocks, each held as its value + 1 so the zero a new thread starts with means none }
  EpochOverrideP1, MonoOverrideP1: Double;
  EpochOverridden, MonoOverridden: Boolean;

{ what a stack of Size bytes keeps free: APart 64ths of one of SMALL_STACK or less. A larger one keeps all past what
  SMALL_STACK leaves to use, up to AMost, so that no stack leaves a script less than a smaller one does }
function MarginOf(Size: NativeUInt; APart: Integer; AMost: NativeUInt): NativeUInt;
begin
  Result := Size div 64 * NativeUInt(APart);
  if Size > SMALL_STACK then Result := Size - SMALL_STACK div 64 * NativeUInt(64 - APart);
  if Result > AMost then Result := AMost;
end;

procedure StackGuardInit;
begin
  StackGuardReserve(0);
end;

procedure StackGuardReserve(Bytes: PtrUInt);
begin
  NativeStackReserved := Bytes;
  RefreshNativeStack;
  StackGuardFollow;
end;

procedure StackGuardFollow;
var Low, Size: NativeUInt; Bytes: PtrUInt; Bounds: TNativeStackLimits;
begin
  Bytes := NativeStackReserved;
  NativeStackLimit := 0;
  NativeStackMargin := 0;
  { not asked for again: the limits can be for the stack that the thread goes back to, and not for the one it is on }
  Bounds := NativeStackLimitsNow;
  Low := Bounds.Bottom;
  Size := Bounds.Size;
  if Size <> 0 then
  begin
    { what is left of a stack that is not the thread's own can be less than any stack has: the margins stay as wide as
      the smallest one's, and a script finds that little room is left }
    if Size < SMALLEST_NATIVE_STACK then Size := SMALLEST_NATIVE_STACK;
    NativeStackMargin := MarginOf(Size, NATIVE_STACK_PART, NATIVE_STACK_MARGIN);
    if NativeStackMargin = NATIVE_STACK_MARGIN then NativeStackMargin := 0;
    if Size <= RESERVE_LEAVES then Bytes := 0
    else if Bytes > Size - RESERVE_LEAVES then Bytes := Size - RESERVE_LEAVES;
    if Bytes > Size div 2 then Bytes := Size div 2;
    Low := Low + Bytes;
    NativeStackLimit := Low + NativeStackShare(NATIVE_STACK_MARGIN);
    { the shared parser's and pattern compiler's nesting checks (Goccia.NestingLimit): on a stack that is not small above
      Goccia.VM's re-entry floor (REENTRY_HEADROOM above this guard), with room to run what they produce, so code nested
      too deep for the stack left is a SyntaxError where it is parsed, not a RangeError when it runs }
    SetNativeStackLimit(Low + MarginOf(Size, NESTING_CHECK_PART, NESTING_CHECK_MARGIN), NativeStackMargin <> 0);
  end;
end;

function StackGuardNow: TStackGuard;
begin
  Result.Limit := NativeStackLimit;
  Result.Margin := NativeStackMargin;
  Result.Reserve := NativeStackReserved;
  Result.Shared := NativeStackLimitsNow;
end;

function StackGuardRestore(const Guard: TStackGuard): Boolean;
begin
  RestoreNativeStackLimits(Guard.Shared);
  Result := Guard.Reserve = NativeStackReserved;
  if Result then
  begin
    NativeStackLimit := Guard.Limit;
    NativeStackMargin := Guard.Margin;
  end
  else StackGuardFollow;
end;

function NativeStackShare(Bytes: PtrUInt): PtrUInt;
begin
  Result := Bytes;
  if NativeStackMargin <> 0 then Result := Bytes div 1024 * NativeStackMargin div (NATIVE_STACK_MARGIN div 1024);
end;

function NativeGuardLend(Bytes: PtrUInt): PtrUInt;
begin
  Result := NativeStackLimit;
  if NativeStackLimit > Bytes then NativeStackLimit := NativeStackLimit - Bytes;
end;

procedure NativeGuardRestore(Old: PtrUInt);
begin
  NativeStackLimit := Old;
end;

{$IFDEF GOCCIA_HIDDEN_CALL_STACK}
function NativeDepthLend: Integer;
var Lent: Integer;
begin
  Lent := NativeDepthLent;
  Result := Lent;
  NativeDepthLent := Lent + NATIVE_DEPTH_LOAN;
end;

procedure NativeDepthRestore(Old: Integer);
begin
  NativeDepthLent := Old;
end;

function NativeDepthLimit: Integer;
var Lent: Integer;
begin
  Lent := NativeDepthLent;
  Result := NATIVE_DEPTH_MAX + Lent;
end;
{$ENDIF}

function NativeGuardLimit: PtrUInt;
begin
  Result := NativeStackLimit;
end;

function InterruptPending: Boolean;
var Hook: procedure;
begin
  {$IFDEF GOCCIA_NO_THREADS}
  Hook := DeadlinePollHook;
  if Assigned(Hook) then Hook;
  {$ENDIF}
  Result := Interrupt <> 0;
end;

function NativeStackHolds(Bytes: PtrUInt): Boolean;
var Here: Byte; Limit: PtrUInt; {$IFDEF GOCCIA_HIDDEN_CALL_STACK}Depth: Integer;{$ENDIF}
begin
  Limit := NativeStackLimit;
  Result := (Limit = 0) or
    (PtrUInt(@Here) >= Limit + NativeStackShare(NESTING_CHECK_MARGIN - NATIVE_STACK_MARGIN) + Bytes);
  {$IFDEF GOCCIA_HIDDEN_CALL_STACK}
  Depth := NativeDepth;
  if Depth + NATIVE_DEPTH_LOAN >= NativeDepthLimit then Result := False;
  {$ENDIF}
end;

function NativeStackLow: Boolean;
var Here: Byte; {$IFDEF GOCCIA_HIDDEN_CALL_STACK}Depth: Integer;{$ENDIF}
begin
  Result := PtrUInt(@Here) < NativeStackLimit;
  {$IFDEF GOCCIA_HIDDEN_CALL_STACK}
  Depth := NativeDepth;
  if Depth >= NativeDepthLimit then Result := True;
  {$ENDIF}
end;

procedure SetClockOverride(EpochMs, MonoMs: Double);
begin
  EpochOverridden := not IsNan(EpochMs);
  if EpochOverridden then EpochOverrideP1 := EpochMs + 1;
  MonoOverridden := not IsNan(MonoMs);
  if MonoOverridden then MonoOverrideP1 := MonoMs + 1;
end;

function EpochOverride(out Ms: Double): Boolean;
begin
  Result := EpochOverridden;
  if Result then Ms := EpochOverrideP1 - 1 else Ms := 0;
end;

function MonoOverride(out Ms: Double): Boolean;
begin
  Result := MonoOverridden;
  if Result then Ms := MonoOverrideP1 - 1 else Ms := 0;
end;

function AheadOf(Ns: Int64): Int64;
var Ahead: Int64;
begin
  Ahead := ClockAheadNs;
  if Ns > High(Int64) - Ahead then Result := High(Int64) else Result := Ns + Ahead;
end;

procedure PassScriptTime(Ms: Double);
const LONGEST_MS = High(Int64) div 1000000;
begin
  if not (Ms > 0) then Exit;
  if Ms >= LONGEST_MS then ClockAheadNs := High(Int64)
  else ClockAheadNs := AheadOf(Trunc(Ms) * 1000000 + Round(Frac(Ms) * 1000000));
end;

function HostEpochNs(out Ns: Int64): Boolean;
var F: THostClockFn;
begin
  F := HostClock;
  Result := True;
  if Assigned(F) then Result := F(0, Ns) else Ns := GetEpochNanoseconds;
  if Result then Ns := AheadOf(Ns);
end;

function HostMonoNs(out Ns: Int64): Boolean;
var F: THostClockFn;
begin
  F := HostClock;
  Result := True;
  if Assigned(F) then Result := F(1, Ns) else Ns := GetNanoseconds;
  if Result then Ns := AheadOf(Ns);
end;

function HostEpochMs(out Ms: Double): Boolean;
var Ns: Int64;
begin
  Result := HostEpochNs(Ns);
  if not Result then Ms := 0
  else if Ns >= 0 then Ms := Ns div 1000000
  else Ms := -((-(Ns + 1)) div 1000000) - 1;
end;

function PerformanceNowMs(out Ms: Double): Boolean;
var Ns: Int64;
begin
  if MonoOverride(Ms) then Exit(True);
  Result := HostMonoNs(Ns);
  if Result then Ms := (Ns - TimeOriginMonoNs) / 1e6 else Ms := 0;
end;

function TimeOriginInit: Boolean;
var M0, E, M1: Int64; Ms: Double;
begin
  Result := False;
  if MonoOverride(Ms) then M0 := Trunc(Ms * 1000000) else if not HostMonoNs(M0) then Exit;
  if EpochOverride(Ms) then E := Trunc(Ms * 1000000) else if not HostEpochNs(E) then Exit;
  if MonoOverride(Ms) then M1 := Trunc(Ms * 1000000) else if not HostMonoNs(M1) then Exit;
  TimeOriginMs := E / 1000000;
  TimeOriginMonoNs := M0 + (M1 - M0) div 2;
  Result := True;
end;

function ActiveProfile: TLangProfile;
begin
  Result := CurProfile;
end;

procedure SetActiveProfile(const P: TLangProfile);
begin
  CurProfile := P;
end;

function ProfileNonStrict: Boolean;
begin
  Result := not CurProfile.Restricted or CurProfile.NonStrict;
end;

function ProfileHTMLComments: Boolean;
begin
  Result := CurProfile.AnnexB;
end;

function ProfileArgumentsObject: Boolean;
begin
  Result := not CurProfile.Restricted or CurProfile.ArgumentsObject;
end;

function ProfileFunctionCtor: Boolean;
begin
  Result := not CurProfile.Restricted or CurProfile.FunctionCtor;
end;

function ProfileStrictTypes: Boolean;
begin
  Result := CurProfile.Restricted and CurProfile.StrictTypes;
end;

function GCEpochNow: Integer;
begin
  Result := GCEpoch;
end;

procedure TAWatchedChanged(O: PObj);
var I, J: Integer;
begin
  for I := 0 to TA_WATCHED_KINDS do
    if IsObject(TAWatched[I]) and (ObjOf(TAWatched[I]) = O) then
    begin
      for J := 1 to TA_WATCHED_KINDS do TAWatched[J] := VUndefined;
      Exit;
    end;
end;

function ProfileStackTraces: Boolean;
begin
  Result := CurProfile.Restricted;
end;


{ ---------------- values ---------------- }

function IsDouble(V: TValue): Boolean; inline; begin Result := V < DOUBLE_LIMIT; end;
function IsInt(V: TValue): Boolean; inline; begin Result := (V shr 48) = TAG_INT_HI; end;
function IsNumber(V: TValue): Boolean; inline; begin Result := (V < DOUBLE_LIMIT) or ((V shr 48) = TAG_INT_HI); end;
function IsPtr(V: TValue): Boolean; inline; begin Result := (V shr 48) = TAG_PTR_HI; end;
function PtrOf(V: TValue): Pointer; inline; begin Result := Pointer(PtrUInt(V and PTR_MASK)); end;
function MkPtr(P: Pointer): TValue; inline; begin Result := TAG_PTR or QWord(PtrUInt(P)); end;
function MkInt(I: Int32): TValue; inline; begin Result := TAG_INT or QWord(UInt32(I)); end;
function IntOf(V: TValue): Int32; inline; begin Result := Int32(UInt32(V)); end;

function DoubleToUint32Mod(D: Double): UInt32;
var Bits, M: QWord; E: Integer;
begin
  Bits := PQWord(@D)^;
  E := Integer((Bits shr 52) and $7FF);
  if (E = $7FF) or (E = 0) then Exit(0);   { NaN, an infinity; zero or below 1 }
  M := (Bits and $FFFFFFFFFFFFF) or (QWord(1) shl 52);
  E := E - 1075;   { D = M * 2^E }
  if E >= 32 then Result := 0
  else if E >= 0 then Result := UInt32(M shl E)
  else if E > -53 then Result := UInt32(M shr (-E))
  else Result := 0;
  if (Bits shr 63) <> 0 then Result := UInt32(-Int64(Result));
end;
function MkArith(D: Double): TValue; inline;
begin
  Result := PQWord(@D)^;
  if Result = QWord($FFF8000000000000) then Result := CANON_NAN;
end;

function MkDouble(D: Double): TValue; inline;
begin
  Result := PQWord(@D)^;
  if Result >= DOUBLE_LIMIT then Result := CANON_NAN;   { negative NaNs }
  if (Result and $7FF0000000000000) = $7FF0000000000000 then
    if (Result and $000FFFFFFFFFFFFF) <> 0 then Result := CANON_NAN;
end;
function DoubleOf(V: TValue): Double; inline; begin Result := PDouble(@V)^; end;
function DTrunc(D: Double): Double;
begin
  Result := WholePart(D);
end;

function DFloor(D: Double): Double;
begin
  if IsNan(D) or IsInfinite(D) then Exit(D);
  Result := DTrunc(D);
  if Result > D then Result := Result - 1;
end;

function DCeil(D: Double): Double;
begin
  if IsNan(D) or IsInfinite(D) then Exit(D);
  Result := DTrunc(D);
  if Result < D then
  begin
    Result := Result + 1;
    if Result = 0 then PQWord(@Result)^ := QWord($8000000000000000);   { ceil(-0.5) is -0 }
  end;
end;

{ 21.3.2.28 Math.round: ties toward +Infinity, -0 for -0.5 <= x < 0 }
function DRound(D: Double): Double;
begin
  if IsNan(D) or IsInfinite(D) or (WholePart(D) = D) then Exit(D);
  if (D < 0) and (D >= -0.5) then Exit(-0.0);
  Result := DFloor(D);
  if D - Result >= 0.5 then Result := Result + 1;
end;

function QuickInt32(V: TValue; out I: Int32): Boolean; inline;
var D: Double;
begin
  if (V shr 48) = TAG_INT_HI then begin I := Int32(UInt32(V)); Exit(True); end;
  if V >= DOUBLE_LIMIT then Exit(False);
  D := PDouble(@V)^;
  { below 2^53 the truncation is exact in an Int64, and ToInt32 is its low 32 bits (NaN fails both tests) }
  if (D > -9007199254740992.0) and (D < 9007199254740992.0) then
  begin
    I := Int32(UInt32(QWord(Int64(Trunc(D))) and $FFFFFFFF));
    Exit(True);
  end;
  Result := False;
end;

function MkNumber(D: Double): TValue; inline;
var I: Int32;
begin
  if (D >= -2147483648.0) and (D <= 2147483647.0) then
  begin
    I := Trunc(D);
    if (I = D) and not ((I = 0) and (PQWord(@D)^ <> 0)) then Exit(MkInt(I));
  end;
  Result := MkDouble(D);
end;
function NumOf(V: TValue): Double; inline;
begin if V < DOUBLE_LIMIT then Result := PDouble(@V)^ else Result := Int32(UInt32(V)); end;
function MkBool(B: Boolean): TValue; inline; begin if B then Result := VTrue else Result := VFalse; end;
function IsString(V: TValue): Boolean; inline;
begin Result := ((V shr 48) = TAG_PTR_HI) and (PCell(PtrUInt(V and PTR_MASK))^.Kind = ckString); end;
function IsObject(V: TValue): Boolean; inline;
begin Result := ((V shr 48) = TAG_PTR_HI) and (PCell(PtrUInt(V and PTR_MASK))^.Kind = ckObject); end;
function ObjOf(V: TValue): PObj; inline; begin Result := PObj(PtrUInt(V and PTR_MASK)); end;
function StrOf(V: TValue): PStr; inline; begin Result := PStr(PtrUInt(V and PTR_MASK)); end;
function IsNullish(V: TValue): Boolean; inline; begin Result := (V = VUndefined) or (V = VNull); end;
function IsCallable(V: TValue): Boolean; inline;
var O: PObj;
begin
  Result := False;
  if not IsObject(V) then Exit;
  O := ObjOf(V);
  Result := (O^.OKind in [okFunction, okNative, okBound]) or ((O^.OKind = okProxy) and ((O^.OFlags and 16) <> 0));
end;

{ ---------------- heap ---------------- }

const
  PAGE_SIZE = 256 * 1024;
  LARGE_LIMIT = 16384;
  { the marks at which a cell counts as held for long (HeapHeldMark) }
  HELD_LONG = 3;
  NUM_CLASSES = 22;
  ClassSizes: array[0..NUM_CLASSES - 1] of Integer =
    (16, 24, 32, 40, 48, 64, 80, 96, 112, 128, 160, 192, 256, 320, 384, 512, 768, 1024, 2048, 4096, 8192, 16384);

{ the most bytes of old space the nursery's Used bytes take when all its cells survive, with the cell whose allocation
  finds the nursery full: AllocOld gives each its size class, which is less than twice a cell's size (the widest step,
  8,200 bytes into 16,384), and the waiting cell, made after the collection has tested the limit without it, is at most
  a sixteenth of the nursery's bound (StartsYoung) }
function PromotedAtMost(Used: Int64): Int64; inline;
begin
  Result := Used * 2 + Used div 8;
end;

{ the bytes the nursery may hold so that they fit into Room bytes of old space (PromotedAtMost's inverse, or up to 7
  bytes less). The division comes first: an embedder can set High(Int64) as the limit, and eight times that much room
  does not fit an Int64 }
function NurseryRoomFor(Room: Int64): Int64; inline;
begin
  Result := Room div 17 * 8;
  if Result < NURSERY_MIN_ROOM then Result := NURSERY_MIN_ROOM;
end;

type
  PFreeCell = ^TFreeCell;
  TFreeCell = packed record
    Hdr: TCellHeader;
    Next: PFreeCell;
  end;
  PPage = ^TPage;
  TPage = record
    Base: PByte;
    CellSize: Integer;
    Bump: PByte;     { cells below Bump have been handed out at least once }
    Limit: PByte;
    { HeapHeldMark's count of the marks each cell was live at, in a row, up to HELD_LONG: a bit for each cell with its
      1, then as many with its 2 (nil: no marks) }
    Held: PByte;
  end;
  PLarge = ^TLarge;
  TLarge = record
    Cell: PCell;
    Next: PLarge;
    Held: Byte;   { the marks it was live at, in a row, up to HELD_LONG }
  end;

threadvar
  ClassOf: array[0..LARGE_LIMIT div 8] of Byte;
  FreeLists: array[0..NUM_CLASSES - 1] of PFreeCell;
  CurPage: array[0..NUM_CLASSES - 1] of PPage;
  Pages: array of PPage;
  PageCount: Integer;
  LargeList: PLarge;
  NurserySize: SizeInt;
  GrayStack: array of Pointer;
  GrayTop: Integer;
  EphKeys: array of Pointer;   { cells flagged cfEphKey that marking reached in this collection }
  EphKeyTop: Integer;
  RememberedList: array of PCell;
  RememberedTop: Integer;
  InMinor: Boolean;
  { --gc-verify, during a minor collection: a bit for each 8 bytes of the nursery's used part, set where a cell starts
    (MarkNurseryStarts), and whether it describes the collection running now }
  NurseryStarts: array of Byte;
  NurseryStartsMapped: Boolean;
  { when the system refuses a collection memory (ADR 0439): a cell reached was not listed in GrayStack or EphKeys, so
    marking looks at every cell that lives; cells stayed in the nursery; and the next minor collection looks at every
    old cell, since not each that points into the nursery is on RememberedList }
  GrayLost, EphKeysLost, YoungKept, ScanOldNext: Boolean;
  { HeapNativeCharge's: every structure's bytes, the permanent ones among them; ChargeCheckAt the heap and charged
    bytes past which a charge asks for a collection (ChargePending), set by each major collection and raised
    after a refusal's (HeapSpareCharges) }
  StructBytes, PermBytes, ChargeCheckAt: Int64;
  ChargePending: Boolean;
  { HeapReserve's collection is running (ReserveCollecting), and it ended within the limit (ReserveClearDue): the
    clear of the refusals' count waits for the reservation's outcome }
  ReserveCollecting, ReserveClearDue: Boolean;
  { HeapHeldMark has marked cells; a collection's finalizers are running }
  HeldMarked, GCFinalizing: Boolean;

{ a major collection runs when old space has grown by the larger of this and its size after the last one }
var GCMajorFloor: Int64 = 64 * 1024 * 1024; GCMajorGrowthPct: Int64 = 100;

threadvar
  EngineGen: Integer;

function CurrentInterruptWord: PLongInt;
begin
  Result := @Interrupt;
end;

function ThreadHasEngine: Boolean; noinline;
begin
  Result := NurseryStart <> nil;
end;

function FirstInEngine(var Gen: Integer): Boolean;
var G: Integer;
begin
  G := EngineGen;
  Result := Gen <> G;
  Gen := G;
end;

function SameEngine(Gen: Integer): Boolean;
var G: Integer;
begin
  G := EngineGen;
  Result := Gen = G;
end;

{$IFNDEF CPUWASM}
procedure TempRootsInit;
begin
  {$IFDEF GOCCIA_COMMIT_STEPS}
  TempRoots := OSAllocReserved(TEMP_ROOTS_MAX * SizeOf(TValue), TEMP_ROOTS_INIT * SizeOf(TValue));
  {$ELSE}
  TempRoots := OSAllocZeroed(TEMP_ROOTS_MAX * SizeOf(TValue));
  {$ENDIF}
  if TempRoots = nil then raise EOutOfMemory.Create('cannot reserve the temp root stack');
  {$IFDEF GOCCIA_COMMIT_STEPS}
  { (its Top is 0: the memory is zeroed) }
  Inc(TempRoots);
  PRootsHead(TempRoots - 1)^.Cap := TEMP_ROOTS_INIT - 2;
  {$ELSE}
  TempTop := 0;
  {$ENDIF}
end;
{$ENDIF}

procedure HeapAttachClone;
begin
  {$IFDEF CPUWASM}
  raise Exception.Create('an engine image cannot be cloned on WebAssembly');
  {$ELSE}
  TempRootsInit;
  StackGuardInit;
  {$ENDIF}
end;

function HeapAttachedVars: TArray<Pointer>;
begin
  Result := [@TempRoots, {$IFNDEF GOCCIA_COMMIT_STEPS}@TempTop, {$ENDIF}@NativeStackLimit, @NativeStackMargin,
    @NativeStackReserved, @TimeOriginMs, @TimeOriginMonoNs];
end;

procedure HeapInit(NurseryBytes: SizeInt);
var I, C: Integer;
begin
  Inc(EngineGen);
  if GetEnvironmentVariable('GOCCIA_MAJOR_FLOOR_MB') <> '' then
    GCMajorFloor := Int64(StrToInt(GetEnvironmentVariable('GOCCIA_MAJOR_FLOOR_MB'))) * 1024 * 1024;
  if GetEnvironmentVariable('GOCCIA_MAJOR_GROWTH_PCT') <> '' then
    GCMajorGrowthPct := StrToInt(GetEnvironmentVariable('GOCCIA_MAJOR_GROWTH_PCT'));
  NurserySize := NurseryBytes;
  NurseryStart := GetMem(NurseryBytes);
  NurseryTop := NurseryStart;
  NurseryLimit := NurseryStart + NurseryBytes;
  NurseryEnd := NurseryLimit;
  C := 0;
  for I := 0 to High(ClassOf) do
  begin
    while (C < NUM_CLASSES - 1) and (ClassSizes[C] < I * 8) do Inc(C);
    ClassOf[I] := C;
  end;
  {$IFDEF CPUWASM}
  SetLength(GrayStack, 4096);
  SetLength(RememberedList, 4096);
  TempCap := TEMP_ROOTS_INIT;
  TempRoots := GetMem(PtrUInt(TempCap) * SizeOf(TValue));
  if TempRoots = nil then raise EOutOfMemory.Create('cannot reserve the temp root stack');
  TempTop := 0;
  {$ELSE}
  SetLength(GrayStack, 65536);
  SetLength(RememberedList, 65536);
  TempRootsInit;
  {$ENDIF}
  { a limit set before the heap (goccia's --max-memory, an agent's, a test262 case's) bounds the set-up's nursery too }
  NurseryFitDown;
end;


{ a page for cells of the class; nil when the system has no memory for one }
function NewPage(Cls: Integer): PPage; noinline;
var P: PPage;
begin
  Result := nil;
  { a collection that was refused once does not ask again for each cell }
  if YoungKept then Exit;
  P := nil;
  try
    if PageCount >= Length(Pages) then SetLength(Pages, PageCount * 2 + 16);
    New(P);
    P^.Base := GetMem(PAGE_SIZE);
  except
    on EOutOfMemory do
    begin
      if P <> nil then Dispose(P);
      Exit;
    end;
  end;
  P^.CellSize := ClassSizes[Cls];
  P^.Bump := P^.Base;
  P^.Held := nil;
  P^.Limit := P^.Base + (PAGE_SIZE div ClassSizes[Cls]) * ClassSizes[Cls];
  Pages[PageCount] := P;
  Inc(PageCount);
  Result := P;
end;

{ a cell in no page, of Size bytes; nil when the system has no memory for it }
function NewLargeCell(Size: SizeInt): PCell; noinline;
var L: PLarge;
begin
  Result := nil;
  if YoungKept then Exit;
  L := nil;
  try
    New(L);
    L^.Cell := GetMem(Size);
  except
    on EOutOfMemory do
    begin
      if L <> nil then Dispose(L);
      Exit;
    end;
  end;
  L^.Next := LargeList; L^.Held := 0; LargeList := L;
  Result := L^.Cell;
  Result^.Size := Size;
end;

{ AllocOld, or nil when the system has no memory for the cell }
function TryAllocOld(Size: SizeInt; Kind: Byte): PCell;
var Cls: Integer; F: PFreeCell; P: PPage;
begin
  Size := (Size + 7) and not 7;
  if Size < 16 then Size := 16;
  if Size > LARGE_LIMIT then
  begin
    Result := NewLargeCell(Size);
    if Result = nil then Exit;
  end
  else
  begin
    Cls := ClassOf[Size shr 3];
    F := FreeLists[Cls];
    if F <> nil then
    begin
      FreeLists[Cls] := F^.Next;
      Result := PCell(F);
    end
    else
    begin
      P := CurPage[Cls];
      if (P = nil) or (P^.Bump >= P^.Limit) then
      begin
        P := NewPage(Cls);
        if P = nil then Exit(nil);
        CurPage[Cls] := P;
      end;
      Result := PCell(P^.Bump);
      Inc(P^.Bump, P^.CellSize);
    end;
    Result^.Size := ClassSizes[Cls];
  end;
  Result^.Kind := Kind;
  Result^.Flags := cfOld;
  Result^.Extra := 0;
  Inc(GCOldBytes, Result^.Size);
end;

procedure RaiseNoMemory; noinline;
begin
  raise EOutOfMemory.Create('Out of memory');
end;

function AllocOld(Size: SizeInt; Kind: Byte): PCell;
begin
  Result := TryAllocOld(Size, Kind);
  if Result = nil then RaiseNoMemory;
end;

function OverCeiling(Size: SizeInt): Boolean; forward;
function ShapesDueMajor: Boolean; forward;

{ GCStress's collection is due at this allocation (GCStressAt counts down to its single one) }
function GCStressDue: Boolean;
begin
  if GCStressAt <= 0 then Exit(True);
  Dec(GCStressAt);
  Result := GCStressAt = 0;
  if Result then GCStress := False;
end;

{ whether a cell of Size bytes starts in the nursery: AllocCell's test, on the size it rounds to (the reservations below
  ask it before a cell is made) }
function StartsYoung(Size: Int64): Boolean; inline;
begin
  Result := (Size + 7) and not 7 <= (NurseryLimit - NurseryStart) div 16;
end;

{ a cell of OldSize bytes born old would pass the major trigger, or take old space, what the nursery's used part can
  take there (the cell joins old space while those cells are still held) and the charged bytes past the limit }
function OldCellCollects(OldSize: SizeInt): Boolean; inline;
begin
  Result := (GCOldBytes + OldSize - GCOldBytesAtMajor > Max(GCMajorFloor, GCOldBytesAtMajor * GCMajorGrowthPct div 100))
    or OverCeiling(OldSize + PromotedAtMost(NurseryTop - NurseryStart));
end;

function AllocCell(Size: SizeInt; Kind: Byte): PCell;
var OldSize: SizeInt;
begin
  Size := (Size + 7) and not 7;
  if Size < 16 then Size := 16;
  { up to 1/16 of the nursery a cell starts young: big temporaries (string concatenation results)
    then die in a minor collection instead of filling old space }
  if Size > (NurseryLimit - NurseryStart) div 16 then
  begin
    { a structure charge cut the nursery's bound to its top (HeapNativeCharge), so any cell can look like more than
      1/16 of it. The collection the charge asked for runs here and refits the bound, then the cell is measured again:
      a small cell is never born old, where a kind that is not remembered (an accessor, an upvalue) would keep young
      values no collection updates }
    if ChargePending then
    begin
      HeapChargeCollect;
      Exit(AllocCell(Size, Kind));
    end;
    { direct old-space allocation still counts toward the major trigger, with the bytes AllocOld charges for it: a
      small cell's size class (2,064 bytes take 4,096), so that a cell the test let through does not find the heap
      over the limit once it is made, and refuse with no collection before it. The limit's test counts the nursery's
      used part as well (OldCellCollects). When the nursery's garbage alone took the heap past the limit, the minor
      collection is enough; the major one, which tests the limit, runs when the test still holds after it }
    OldSize := Size;
    if OldSize <= LARGE_LIMIT then OldSize := ClassSizes[ClassOf[OldSize shr 3]];
    if OldCellCollects(OldSize) then
    begin
      CollectMinor;
      if OldCellCollects(OldSize) then CollectMajor;
      if OverCeiling(OldSize) then HeapMakeRoom(OldSize);
    end;
    Result := AllocOld(Size, Kind);
    { the room the nursery's bound was fitted to is smaller by the cell }
    NurseryFitDown;
    { born old: the stores that fill it (a rest parameter's or an arguments array's elements, copied without a
      write barrier as into a young cell) may put young values in it, so it starts remembered }
    if (Kind = ckValueArray) or (Kind = ckObject) then Remember(Result);
    Inc(GCAllocatedBytes, Result^.Size);
    if HeapUsedBytes > GCPeakBytes then GCPeakBytes := HeapUsedBytes;
    { a cell the full collection could not make room for: the limit is spent (the run ends at its next back edge
      or call), as when a collection leaves the heap over it }
    if (HeapCeiling > 0) and Assigned(GCLimitHook) and (AbortKind <> 3) and
       (GCOldBytes + HeapChargedExternalBytes > HeapCeiling) then
      GCLimitHook;
    Exit;
  end;
  if (NurseryTop + Size > NurseryLimit) or (GCStress and GCStressDue) then
  begin
    CollectMinor;
    if (GCOldBytes - GCOldBytesAtMajor > Max(GCMajorFloor, GCOldBytesAtMajor * GCMajorGrowthPct div 100)) or
       (GCStress and (GCStressAt = 0) and (GCMinorCount mod 8 = 0)) or OverCeiling(0) or ShapesDueMajor then
      CollectMajor;
  end;
  Result := PCell(NurseryTop);
  Inc(NurseryTop, Size);
  Result^.Size := Size;
  Result^.Kind := Kind;
  Result^.Flags := 0;
  Result^.Extra := 0;
end;

function IsYoung(P: Pointer): Boolean; inline;
begin
  Result := (PByte(P) >= NurseryStart) and (PByte(P) < NurseryLimit);
end;

{ P is in the nursery's memory, below its bound or past it (NurseryEnd): where the barrier and --gc-verify look, so that
  a moved cell's address is not taken for old space once the bound is below it }
function InNursery(P: Pointer): Boolean; inline;
begin
  Result := (PByte(P) >= NurseryStart) and (PByte(P) < NurseryEnd);
end;

function GCIsYoung(P: Pointer): Boolean; noinline;
var Lo, Hi: PByte;
begin
  Lo := NurseryStart;
  Hi := NurseryLimit;
  Result := (PByte(P) >= Lo) and (PByte(P) < Hi);
end;

procedure GCVisitValue(var V: TValue); noinline;
begin
  GCVisit(V);
end;

{ room for one more; without memory for it the next minor collection looks at every old cell instead }
function GrowRemembered: Boolean; noinline;
begin
  Result := False;
  if ScanOldNext then Exit;
  try
    SetLength(RememberedList, RememberedTop * 2);
    Result := True;
  except
    on EOutOfMemory do ScanOldNext := True;
  end;
end;

procedure RememberCell(Container: PCell); inline;
begin
  Container^.Flags := Container^.Flags or cfRemembered;
  if (RememberedTop >= Length(RememberedList)) and not GrowRemembered then Exit;
  RememberedList[RememberedTop] := Container;
  Inc(RememberedTop);
end;

procedure Remember(Container: PCell);
begin
  RememberCell(Container);
end;

{ cold: a value stored through the write barrier that points into the nursery past its used part }
procedure ReportStaleStore(Container: PCell; V: TValue); noinline;
begin
  {$PUSH}{$I-}   { the finding is written with I/O checks off: a failed write cannot raise }
  BeginEngineCheckReport;
  Write(ErrOutput, 'write barrier (minor ', GCMinorCount, '): cell ', IntToHex(PtrUInt(Container), 16), ' kind ',
    Container^.Kind, ' flags ', Container^.Flags);
  if Container^.Kind = ckObject then Write(ErrOutput, ' okind ', PObj(Container)^.OKind);
  WriteLn(ErrOutput, ' gets ', IntToHex(V, 16), ', a stale nursery pointer: the nursery''s used part ends at ',
    IntToHex(PtrUInt(NurseryTop), 16));
  StopOnEngineCheck('write barrier');
  {$POP}
end;

procedure RememberStored(Container: PCell; V: TValue);
begin
  if GCVerify and (PByte(PtrUInt(V and PTR_MASK)) >= NurseryTop) then ReportStaleStore(Container, V);
  RememberCell(Container);
end;

procedure WriteBarrier(Container: PCell; V: TValue); inline;
begin
  if ((Container^.Flags and (cfOld or cfRemembered)) = cfOld) and ((V shr 48) = TAG_PTR_HI) and
     InNursery(Pointer(PtrUInt(V and PTR_MASK))) then
    RememberStored(Container, V);
end;

procedure NoteEphKey(P: Pointer); noinline;
var N: Integer;
begin
  N := EphKeyTop;
  if N >= Length(EphKeys) then
    try
      SetLength(EphKeys, N * 2 + 256);
    except
      on EOutOfMemory do
      begin
        EphKeysLost := True;
        Exit;
      end;
    end;
  EphKeys[N] := P;
  EphKeyTop := N + 1;
end;

function GCEphKeyCount: Integer;
begin
  Result := EphKeyTop;
end;

function GCEphKeyAt(I: Integer): Pointer;
begin
  Result := EphKeys[I];
end;

procedure GCEphKeysClear;
begin
  EphKeyTop := 0;
  EphKeysLost := False;
end;

function GCEphKeysMissing: Boolean;
begin
  Result := EphKeysLost;
end;

function GCYoungKept: Boolean;
begin
  Result := YoungKept;
end;

{ room for one more; without memory for it DrainGray finds the cell by looking at every one that lives }
function GrowGray: Boolean; noinline;
begin
  Result := False;
  if GrayLost then Exit;
  try
    SetLength(GrayStack, GrayTop * 2);
    Result := True;
  except
    on EOutOfMemory do GrayLost := True;
  end;
end;

procedure PushGray(P: Pointer); inline;
begin
  if (GrayTop < Length(GrayStack)) or GrowGray then
  begin
    GrayStack[GrayTop] := P;
    Inc(GrayTop);
  end;
end;

{ minor: a live young cell with a mark: True when it stays in the nursery. A weak collection's key is noted as reached }
function MarkedStays(C: PCell): Boolean; noinline;
begin
  Result := (C^.Flags and cfMark) <> 0;
  if Result then Exit;
  C^.Flags := C^.Flags and not cfEphKey;
  NoteEphKey(C);
end;

{ minor: the system has no memory to move the live young cell C, so it stays where it is, marked until the collection
  ends }
procedure KeepYoung(C: PCell); noinline;
begin
  YoungKept := True;
  C^.Flags := C^.Flags or cfMark;
  PushGray(C);
end;

{ minor: copy a young cell to old space, leave a forwarding pointer }
function Evacuate(C: PCell): PCell;
var Size: UInt32;
begin
  { a single exit: with an early Exit, FPC 3.3.1 at -O2 and above moved the result register copy into the
    inlined PushGray below and jumped past it }
  if C^.Kind = ckForward then
    Result := PPointer(PByte(C) + 8)^
  else if ((C^.Flags and (cfMark or cfEphKey)) <> 0) and MarkedStays(C) then
    Result := C
  else
  begin
    Size := C^.Size;
    Result := TryAllocOld(Size, C^.Kind);
    if Result = nil then
    begin
      KeepYoung(C);
      Result := C;
    end
    else
    begin
      Inc(GCPromotedBytes, Size);
      Move((PByte(C) + 4)^, (PByte(Result) + 4)^, Size - 4);   { keep Result^.Size from TryAllocOld's class }
      Result^.Kind := C^.Kind;
      Result^.Flags := cfOld or (C^.Flags and (cfBuffered or cfEmulatesUndefined or cfSlice));
      C^.Kind := ckForward;
      PPointer(PByte(C) + 8)^ := Result;
      PushGray(Result);
    end;
  end;
end;

{ major: mark }
procedure MarkCell(C: PCell); inline;
begin
  if (C^.Flags and (cfMark or cfPermanent)) = 0 then
  begin
    if (C^.Flags and cfEphKey) <> 0 then
    begin
      C^.Flags := C^.Flags and not cfEphKey;
      NoteEphKey(C);
    end;
    C^.Flags := C^.Flags or cfMark;
    PushGray(C);
  end;
end;

procedure GCVisitPtr(var P: Pointer);
begin
  if P = nil then Exit;
  if InMinor then
  begin
    if IsYoung(P) then P := Evacuate(PCell(P));
  end
  else
    MarkCell(PCell(P));
end;

procedure GCVisit(var V: TValue); inline;
var P: Pointer;
begin
  if (V shr 48) = TAG_PTR_HI then
  begin
    P := Pointer(PtrUInt(V and PTR_MASK));
    if InMinor then
    begin
      if IsYoung(P) then V := TAG_PTR or QWord(PtrUInt(Evacuate(PCell(P))));
    end
    else
      MarkCell(PCell(P));
  end;
end;

{ a young pointer must land on a cell start (debug check: walks the nursery) }
function NurseryCellOK(V: TValue): Boolean;
var P, Q: PByte;
begin
  Result := True;
  if (V shr 48) <> TAG_PTR_HI then Exit;
  P := PByte(PtrUInt(V and PTR_MASK));
  if (P < NurseryStart) or (P >= NurseryLimit) then Exit;
  if P >= NurseryTop then Exit(False);
  Q := NurseryStart;
  while Q < P do
  begin
    if PCell(Q)^.Size = 0 then Exit(False);
    Inc(Q, PCell(Q)^.Size);
  end;
  Result := Q = P;
end;

{ --gc-verify: whether P, a pointer into the nursery, is where a cell starts in its used part. A minor collection
  copies cells to old space, so the starts that MarkNurseryStarts mapped hold until it ends. Without a map (a major
  collection, which finds the nursery empty but for what a collection left there for lack of memory; no memory for the
  map) only the used part's end is known }
function NurseryStartAt(P: PByte): Boolean;
var N: PtrUInt;
begin
  if (P < NurseryStart) or (P >= NurseryTop) or ((PtrUInt(P - NurseryStart) and 7) <> 0) then Exit(False);
  if not NurseryStartsMapped then Exit(True);
  N := PtrUInt(P - NurseryStart) shr 3;
  Result := (NurseryStarts[N shr 3] and (1 shl (N and 7))) <> 0;
end;

{ cold (its strings would give the checks an exception frame): a nursery pointer the collection was about to follow
  that leads to no cell; Field is the field's name and Index its index (-1: none) }
procedure ReportStaleField(C: PCell; const Field: string; Index: Integer; V: QWord; const Where: string); noinline;
begin
  {$PUSH}{$I-}   { the finding is written with I/O checks off: a failed write cannot raise }
  BeginEngineCheckReport;
  Write(ErrOutput, 'scan (', Where, ', minor ', GCMinorCount, '): cell ', IntToHex(PtrUInt(C), 16), ' kind ', C^.Kind,
    ' flags ', C^.Flags);
  if C^.Kind = ckObject then
  begin
    Write(ErrOutput, ' okind ', PObj(C)^.OKind, ' oflags ', PObj(C)^.OFlags);
    if (PObj(C)^.OKind = 2) and Assigned(GCDescribeNative) then Write(ErrOutput, ' fn ', GCDescribeNative(PObj(C)^.Native));
  end;
  Write(ErrOutput, ' field ', Field);
  if Index >= 0 then Write(ErrOutput, '[', Index, ']');
  WriteLn(ErrOutput, ' = ', IntToHex(V, 16), ', a stale nursery pointer: no cell starts there');
  StopOnEngineCheck('collector scan');
  {$POP}
end;

{ --gc-verify: every nursery pointer ScanCell is about to follow in C leads to the start of a cell in the nursery's
  used part. Without the test, the copy of a moved cell's address reads a header no cell has (the emptied nursery
  is filled with $DB) and faults, or moves whatever cell starts there now (#2830) }
procedure CheckScanFields(C: PCell; const Where: string);
var I: Integer; O: PObj; VA: PValueArray; S: PStr;
  procedure TestP(P: Pointer; const Field: string; Index: Integer);
  begin
    if InNursery(P) and not NurseryStartAt(P) then ReportStaleField(C, Field, Index, PtrUInt(P), Where);
  end;
  procedure TestV(V: TValue; const Field: string; Index: Integer);
  begin
    if (V shr 48) = TAG_PTR_HI then TestP(Pointer(PtrUInt(V and PTR_MASK)), Field, Index);
  end;
begin
  { the fields ScanCell visits in a minor collection, kind by kind }
  case C^.Kind of
    ckString:
      begin
        S := PStr(C);
        if (S^.Atom <> nil) and (S^.Atom <> Pointer(S)) then TestP(S^.Atom, 'atom', -1);
        if (S^.Hdr.Flags and cfBuffered) <> 0 then TestP(PPointer(@S^.Chars[0])^, 'strbuf', -1);
      end;
    ckValueArray:
      begin
        VA := PValueArray(C);
        for I := 0 to Integer(VA^.Len) - 1 do TestV(VA^.Data[I], 'data', I);
      end;
    ckUpval: TestV(PUpval(C)^.Value, 'value', -1);
    ckAccessor:
      begin
        TestV(PAccessor(C)^.Getter, 'getter', -1);
        TestV(PAccessor(C)^.Setter, 'setter', -1);
      end;
    ckSymbol: TestV(PValue(PByte(C) + 8)^, 'description', -1);
    ckObject:
      begin
        O := PObj(C);
        TestP(O^.Elements, 'elements', -1);
        TestP(O^.Overflow, 'overflow', -1);
        TestV(O^.Aux1, 'aux1', -1);
        TestV(O^.Aux2, 'aux2', -1);
        for I := 0 to Min(O^.InlineCap, O^.Shape^.Count) - 1 do TestV(O^.Slots[I], 'slot', I);
      end;
  end;
end;

{ cold: a cell in the nursery whose header no cell has }
procedure ReportBadNurseryCell(C: PCell); noinline;
begin
  {$PUSH}{$I-}   { the finding is written with I/O checks off: a failed write cannot raise }
  BeginEngineCheckReport;
  WriteLn(ErrOutput, 'nursery (minor ', GCMinorCount, '): cell ', IntToHex(PtrUInt(C), 16), ' at offset ',
    PtrUInt(PByte(C) - NurseryStart), ' of ', PtrUInt(NurseryTop - NurseryStart), ' has size ', C^.Size, ' kind ',
    C^.Kind);
  StopOnEngineCheck('nursery walk');
  {$POP}
end;

const
  { the highest cell kind (ckStrBuf) }
  MAX_CELL_KIND = 11;

{ --gc-verify, as a minor collection starts: walks the nursery's used part cell by cell, testing each header, and
  sets NurseryStarts where each cell starts, but for what a collection that was refused memory left of a dead or moved
  cell (KeptYoungEnds: kind ckFree, or ckForward when that collection ran without --gc-verify). Refused memory itself,
  it leaves the collection without the map }
procedure MarkNurseryStarts;
var Q, Top: PByte; C: PCell; N, Bytes: PtrUInt;
begin
  Top := NurseryTop;
  Bytes := (PtrUInt(Top - NurseryStart) shr 3 + 7) shr 3;
  if PtrUInt(Length(NurseryStarts)) < Bytes then
    try
      SetLength(NurseryStarts, Bytes);
    except
      on EOutOfMemory do Exit;
    end;
  if Bytes > 0 then FillChar(NurseryStarts[0], Bytes, 0);
  Q := NurseryStart;
  while Q < Top do
  begin
    C := PCell(Q);
    if (C^.Size < 16) or ((C^.Size and 7) <> 0) or (PtrUInt(C^.Size) > PtrUInt(Top - Q)) or (C^.Kind > MAX_CELL_KIND) then
    begin
      ReportBadNurseryCell(C);
      Exit;
    end;
    if C^.Kind >= ckString then
    begin
      N := PtrUInt(Q - NurseryStart) shr 3;
      NurseryStarts[N shr 3] := NurseryStarts[N shr 3] or (1 shl (N and 7));
    end;
    Inc(Q, C^.Size);
  end;
  NurseryStartsMapped := True;
end;

procedure ScanCell(C: PCell);
var I: Integer; O: PObj; VA: PValueArray; U: PUpval; A: PAccessor; S: PStr;
begin
  case C^.Kind of
    ckString:
      begin
        S := PStr(C);
        if (S^.Atom <> nil) and (S^.Atom <> Pointer(S)) then GCVisitPtr(S^.Atom);
        if (S^.Hdr.Flags and cfBuffered) <> 0 then GCVisitPtr(PPointer(@S^.Chars[0])^);
      end;
    ckValueArray:
      begin
        VA := PValueArray(C);
        for I := 0 to Integer(VA^.Len) - 1 do GCVisit(VA^.Data[I]);
      end;
    ckUpval:
      begin
        U := PUpval(C);
        GCVisit(U^.Value);
      end;
    ckAccessor:
      begin
        A := PAccessor(C);
        GCVisit(A^.Getter); GCVisit(A^.Setter);
      end;
    ckSymbol:
      GCVisit(PValue(PByte(C) + 8)^);
    ckObject:
      begin
        O := PObj(C);
        GCVisitPtr(Pointer(O^.Elements));
        GCVisitPtr(Pointer(O^.Overflow));
        GCVisit(O^.Aux1);
        GCVisit(O^.Aux2);
        for I := 0 to Min(O^.InlineCap, O^.Shape^.Count) - 1 do GCVisit(O^.Slots[I]);
        if not InMinor then
        begin
          GCVisit(O^.Shape^.Proto);
          { a dictionary lives while its object does (RetireDeadShapes) }
          if O^.Shape^.IsDict then O^.Shape^.LiveMajor := GCMajorCount;
          { and a compiled pattern while a RegExp uses it (Goccia.RegExpV) }
          if (O^.OKind = okRegExp) and (O^.Native <> nil) then PInteger(O^.Native)^ := GCMajorCount;
        end;
      end;
  end;
end;

{ DrainListed in a minor collection under --gc-verify: each cell's nursery pointers tested before ScanCell follows
  them }
procedure DrainChecked; noinline;
var C: PCell;
begin
  while GrayTop > 0 do
  begin
    Dec(GrayTop);
    C := PCell(GrayStack[GrayTop]);
    CheckScanFields(C, 'copied cell');
    ScanCell(C);
  end;
end;

procedure DrainListed; inline;
var C: PCell;
begin
  if GCVerify and InMinor then DrainChecked;
  while GrayTop > 0 do
  begin
    Dec(GrayTop);
    C := PCell(GrayStack[GrayTop]);
    ScanCell(C);
  end;
end;

{ cells were reached that GrayStack does not list (the system had no memory for the list), or old cells point into the
  nursery that RememberedList does not name: every cell that may be one of them is scanned, until no more goes missing.
  In a minor collection these are the old cells and those that stay in the nursery, in a major one the marked cells }
procedure ScanUnlisted; noinline;
  procedure Scan(C: PCell);
  begin
    if InMinor then C^.Flags := C^.Flags and not cfRemembered
    else if (C^.Flags and cfMark) = 0 then Exit;
    { (under --gc-verify its pointers are tested first, as DrainChecked tests those of a cell the collection copied) }
    if GCVerify and InMinor then CheckScanFields(C, 'old or kept cell');
    ScanCell(C);
    DrainListed;
  end;
var I: Integer; P: PPage; Q: PByte; L: PLarge;
begin
  repeat
    GrayLost := False;
    { the pages that a scan adds hold cells that it lists }
    for I := 0 to PageCount - 1 do
    begin
      P := Pages[I];
      Q := P^.Base;
      while Q < P^.Bump do
      begin
        if PCell(Q)^.Kind <> ckFree then Scan(PCell(Q));
        Inc(Q, P^.CellSize);
      end;
    end;
    L := LargeList;
    while L <> nil do
    begin
      Scan(L^.Cell);
      L := L^.Next;
    end;
    if YoungKept then
    begin
      Q := NurseryStart;
      while Q < NurseryTop do
      begin
        if (PCell(Q)^.Kind <> ckForward) and ((PCell(Q)^.Flags and cfMark) <> 0) then Scan(PCell(Q));
        Inc(Q, PCell(Q)^.Size);
      end;
    end;
  until not GrayLost;
end;

procedure DrainGray;
begin
  DrainListed;
  if GrayLost then ScanUnlisted;
end;

procedure FixOpenUpvalLinks; forward;
procedure VerifyShapesAfterMinor; forward;
procedure RetireDeadShapes; forward;
procedure ShapesNoteMajor; forward;
procedure VerifyHeap(const Phase: string); forward;

function GCInMinor: Boolean;
begin
  Result := InMinor;
end;

const
  MAX_GC_FINALIZE_HOOKS = 8;
var
  { process-wide (each hook is a procedure over its own threadvars): a slot is written once, before the count that
    publishes it, so a collection reads them without the lock }
  GCFinalizeHooks: array[0..MAX_GC_FINALIZE_HOOKS - 1] of TGCFinalizeHook;
  GCFinalizeHookCount: Integer;
  GCFinalizeHooksLock: TRTLCriticalSection;

procedure AddGCFinalizeHook(Hook: TGCFinalizeHook);
var I: Integer;
begin
  EnterCriticalSection(GCFinalizeHooksLock);
  try
    for I := 0 to GCFinalizeHookCount - 1 do
      if @GCFinalizeHooks[I] = @Hook then Exit;
    if GCFinalizeHookCount = MAX_GC_FINALIZE_HOOKS then raise Exception.Create('too many GC finalize hooks');
    GCFinalizeHooks[GCFinalizeHookCount] := Hook;
    System.WriteBarrier;
    Inc(GCFinalizeHookCount);
  finally
    LeaveCriticalSection(GCFinalizeHooksLock);
  end;
end;

procedure RunGCFinalizeHooks;
var I, N: Integer;
begin
  N := GCFinalizeHookCount;
  System.ReadBarrier;
  GCFinalizing := True;
  for I := 0 to N - 1 do GCFinalizeHooks[I]();
  GCFinalizing := False;
end;

function GCSurvives(var P: Pointer): Boolean;
begin
  if P = nil then Exit(False);
  if InMinor then
  begin
    if not IsYoung(P) then Exit(True);
    if PCell(P)^.Kind = ckForward then
    begin
      P := PPointer(PByte(P) + 8)^;
      Exit(True);
    end;
    Exit((PCell(P)^.Flags and cfMark) <> 0);   { it stays in the nursery }
  end;
  Result := (PCell(P)^.Flags and (cfMark or cfPermanent)) <> 0;
end;

procedure NurseryFitCeiling;
var Room, Size: Int64; Lim, Top: PByte;
begin
  Size := NurserySize;
  Room := Size;
  if HeapCeiling > 0 then
  begin
    Room := HeapCeiling - GCOldBytes;
    Room := NurseryRoomFor(Room - HeapChargedExternalBytes);
    if Room > Size then Room := Size;
  end;
  Lim := NurseryStart + Room;
  Top := NurseryTop;
  if Lim < Top then Lim := Top;
  NurseryLimit := Lim;
end;

threadvar
  { HeapLimitTo's limit }
  HeapLimit: Int64;
  SharedLimit: THeapShare;

{ what the engine holds of its limit while another one has the thread, without the shared blocks: they count in every
  engine, and once for all of them. The nursery's used part counts as in HeapRoom, as what its cells can take in old
  space: a collection while the engine waits (HeapMakeRoom), or once it goes on, moves them there, and the other engine
  must not have taken those bytes by then }
function HeapHeldBytes: Int64;
var Top, Start: PByte;
begin
  Result := GCOldBytes;
  Top := NurseryTop;
  Start := NurseryStart;
  Result := Result + PromotedAtMost(Top - Start);
  Result := Result + HeapChargedExternalBytes - HeapExternalBytes;
end;

constructor THeapShare.Create(AOuter: THeapShare);
begin
  inherited Create;
  FOuter := AOuter;
  if AOuter = nil then FFirst := Self else FFirst := AOuter.FFirst;
  FOlder := FFirst.FNewest;
  FFirst.FNewest := Self;
end;

destructor THeapShare.Destroy;
begin
  Hold(0);
  FFirst.FNewest := FOlder;
  inherited Destroy;
end;

procedure THeapShare.Hold(Bytes: Int64);
var Share: THeapShare; More: Int64;
begin
  More := Bytes - FHeld;
  FHeld := Bytes;
  Share := Self;
  while Share <> nil do
  begin
    Inc(Share.FWhole, More);
    Share := Share.FOuter;
  end;
end;

{ the most that the engine may hold: what the others leave of each limit that it is under }
function THeapShare.Room: Int64;
var Share: THeapShare;
begin
  Result := High(Int64);
  Share := Self;
  while Share <> nil do
  begin
    if (Share.FLimit > 0) and (Share.FLimit - Share.FWhole + FHeld < Result) then
      Result := Share.FLimit - Share.FWhole + FHeld;
    Share := Share.FOuter;
  end;
  { never 0, which is no limit }
  Result := Max(1, Result);
end;

function HeapShare: THeapShare;
begin
  Result := SharedLimit;
end;

function HeapLimitWithin(Limit: Int64): Int64;
var Share: THeapShare;
begin
  Result := Limit;
  Share := SharedLimit;
  if Share = nil then Exit;
  Share.FLimit := Limit;
  Result := Share.Room;
end;

procedure HeapCeilingTo(Ceiling: Int64);
begin
  HeapCeiling := Ceiling;
  { the last major collection tested a ceiling that may have been higher }
  if ChargeCheckAt > Ceiling then ChargeCheckAt := Ceiling;
end;

procedure HeapLimitTo(Limit: Int64);
begin
  HeapLimit := Limit;
  HeapCeilingTo(HeapLimitWithin(Limit));
  NurseryFitCeiling;
end;

procedure HeapLeaves(AEngine: TObject);
var Share: THeapShare;
begin
  Share := SharedLimit;
  if Share = nil then Exit;
  Share.Hold(HeapHeldBytes);
  { (0 for an engine that ends too, whose temp roots are gone) }
  if (HeapRestsAt <> 0) and (HeapRestsAt = TempTop + 1) then Share.FWaiting := AEngine;
end;

procedure SetHeapShare(Share: THeapShare);
var Limit: Int64;
begin
  SharedLimit := Share;
  { an engine that no step has begun in has no limit yet }
  Limit := HeapLimit;
  if Limit <= 0 then Exit;
  HeapCeilingTo(HeapLimitWithin(Limit));
  { a charge that waits for its collection has cut the nursery's bound to its top (HeapNativeCharge) }
  if not ChargePending then NurseryFitCeiling;
end;

procedure HeapReturns;
var Share: THeapShare;
begin
  Share := SharedLimit;
  if Share = nil then Exit;
  Share.FWaiting := nil;
  SetHeapShare(Share);
end;

procedure HeapCollect;
begin
  { no refusal here: the ceiling is set again when the engine gets the thread (HeapReturns) }
  HeapCeiling := 0;
  CollectMinor;
  CollectMajor;
end;

procedure NurseryFitDown;
var Room: Int64; Lim, Top: PByte;
begin
  if (HeapCeiling <= 0) or InMinor then Exit;
  Room := HeapCeiling - GCOldBytes;
  Room := NurseryRoomFor(Room - HeapChargedExternalBytes);
  if Room >= NurseryLimit - NurseryStart then Exit;
  Lim := NurseryStart + Room;
  Top := NurseryTop;
  if Lim < Top then Lim := Top;
  NurseryLimit := Lim;
end;

{ a minor collection starts under --gc-verify: every old cell pointing into the nursery is remembered (VerifyHeap
  'barrier'), unless the system refused memory to remember it, and the nursery's cells are walked (MarkNurseryStarts).
  Then each nursery pointer is tested before the collection follows it: the remembered cells' fields here, the roots as
  they are visited (Goccia.VM ScanRoots, the shapes: CheckRoot), the fields of each cell the collection copies
  (DrainChecked), and those of every old cell when it looks at them all (ScanUnlisted). The entries of weak
  collections, weak references and finalization registries that their hooks visit are not tested (#2830) }
procedure CheckMinorStart; noinline;
var I: Integer;
begin
  if not ScanOldNext then VerifyHeap('barrier');
  MarkNurseryStarts;
  for I := 0 to RememberedTop - 1 do CheckScanFields(RememberedList[I], 'remembered cell');
end;

{ the end of a minor collection that the system refused memory: the cells that stayed in the nursery are ordinary young
  ones again, and nothing takes the place of the others until a collection moves all that live. Old cells may point to
  them }
procedure KeptYoungEnds; noinline;
var Q: PByte; C: PCell; Size: UInt32;
begin
  Q := NurseryStart;
  while Q < NurseryTop do
  begin
    C := PCell(Q);
    Size := C^.Size;
    if (C^.Kind <> ckForward) and ((C^.Flags and cfMark) <> 0) then C^.Flags := C^.Flags and not cfMark
    else if GCVerify then
    begin
      { nothing may lead to a cell that moved or died }
      FillChar(Q^, Size, $DB);
      C^.Size := Size;
      C^.Kind := ckFree;
      C^.Flags := 0;
    end;
    Inc(Q, Size);
  end;
  ScanOldNext := True;
  if GCVerify then VerifyHeap('kept');
end;

procedure CollectMinor;
var I: Integer; C: PCell; Used: Int64;
begin
  Used := NurseryTop - NurseryStart;
  Inc(GCAllocatedBytes, Used);
  if GCOldBytes + Used > GCPeakBytes then GCPeakBytes := GCOldBytes + Used;
  { the collection a structure charge asked for: the major one it needs follows when the heap stays over the
    ceiling (OverCeiling) }
  ChargePending := False;
  Inc(GCMinorCount);
  Inc(GCEpoch);
  if GCVerify then CheckMinorStart;
  InMinor := True;
  GrayTop := 0;
  { (DrainGray looks at every old cell then) }
  GrayLost := ScanOldNext;
  ScanOldNext := False;
  if Assigned(GCRootScanner) then CallGCRootScanner;
  for I := 0 to TempTop - 1 do GCVisit(TempRoots[I]);
  ScanShapesForGC;
  { old cells that point into the nursery }
  for I := 0 to RememberedTop - 1 do
  begin
    C := RememberedList[I];
    C^.Flags := C^.Flags and not cfRemembered;
    ScanCell(C);
  end;
  RememberedTop := 0;
  DrainGray;
  if Assigned(GCEphemeronHook) then
    while GCEphemeronHook() do DrainGray;
  FixOpenUpvalLinks;
  if Assigned(GCWeakHook) then GCWeakHook;
  if Assigned(GCWeakRefHook) then GCWeakRefHook;
  RunGCFinalizeHooks;
  InMinor := False;
  NurseryStartsMapped := False;
  { the survivors, in their size classes, can take more than the nursery held }
  if GCOldBytes > GCPeakBytes then GCPeakBytes := GCOldBytes;
  if YoungKept then
  begin
    YoungKept := False;
    Dec(GCAllocatedBytes, Used);
    KeptYoungEnds;
    NurseryFitCeiling;
    RaiseNoMemory;
  end;
  if GCVerify then
  begin
    VerifyShapesAfterMinor;
    VerifyHeap('minor');
    { every live cell left the nursery: poisoned, so a pointer that still leads into it (a root the collection
      did not scan) meets a header no cell has at the next one }
    FillChar(NurseryStart^, NurseryLimit - NurseryStart, $DB);
  end;
  NurseryTop := NurseryStart;
  NurseryFitCeiling;
  {$IFDEF GOCCIA_NO_THREADS}
  { a collection under a deep stack scans every frame, so the instructions between two looks at the deadline can take
    hundreds of milliseconds when each allocates: look here too }
  if Assigned(DeadlinePollHook) then DeadlinePollHook;
  {$ENDIF}
end;

function HeldHalf(P: PPage): Integer; inline;
begin
  Result := (PAGE_SIZE div P^.CellSize + 7) shr 3;
end;

{ cell Index of page P died: counted when it was marked, and its marks are gone before another cell takes its place }
procedure HeldDied(P: PPage; Index: Integer);
var Ones, Twos: PByte; Bit: Byte;
begin
  Ones := P^.Held + Index shr 3;
  Twos := Ones + HeldHalf(P);
  Bit := 1 shl (Index and 7);
  if (Ones^ or Twos^) and Bit = 0 then Exit;
  if Ones^ and Twos^ and Bit <> 0 then Inc(HeapHeldGoneLong, P^.CellSize) else Inc(HeapHeldGoneShort, P^.CellSize);
  Ones^ := Ones^ and not Bit;
  Twos^ := Twos^ and not Bit;
end;

procedure HeapHeldCountAgain;
begin
  HeapHeldGoneLong := 0;
  HeapHeldGoneShort := 0;
end;

{ takes back the mark a cell just got, if it is its first: a constant of the program's or a cell in no page has none }
procedure HeldTakeBack(ACell: Pointer);
var I, Index: Integer; P: PPage; Ones: PByte; Bit: Byte; L: PLarge;
begin
  if PCell(ACell)^.Size > LARGE_LIMIT then
  begin
    L := LargeList;
    while (L <> nil) and (Pointer(L^.Cell) <> ACell) do L := L^.Next;
    if (L <> nil) and (L^.Held = 1) then L^.Held := 0;
    Exit;
  end;
  for I := 0 to PageCount - 1 do
  begin
    P := Pages[I];
    if (PByte(ACell) < P^.Base) or (PByte(ACell) >= P^.Bump) then Continue;
    Index := (PByte(ACell) - P^.Base) div P^.CellSize;
    Ones := P^.Held + Index shr 3;
    Bit := 1 shl (Index and 7);
    if (Ones + HeldHalf(P))^ and Bit = 0 then Ones^ := Ones^ and not Bit;
    Exit;
  end;
end;

{ takes back the marks of what a refusal's error O holds itself: its slots and their strings }
procedure HeldSkipRefusal(O: PObj);
var S: Integer; V: TValue;
begin
  if O^.Overflow <> nil then HeldTakeBack(O^.Overflow);
  for S := 0 to O^.Shape^.Count - 1 do
  begin
    V := GetSlot(O, S);
    if IsString(V) then HeldTakeBack(StrOf(V));
  end;
  Dec(O^.OFlags);
end;

procedure HeapHeldMark;
var I, K, Half, Count: Integer; P: PPage; Q, Ones, Twos: PByte; Bit: Byte; L: PLarge; Refusals: array of PObj;
begin
  HeldMarked := True;
  HeapHeldCountAgain;
  Refusals := nil;
  Count := 0;
  for I := 0 to PageCount - 1 do
  begin
    P := Pages[I];
    Half := HeldHalf(P);
    if P^.Held = nil then P^.Held := AllocMem(Half * 2);
    Q := P^.Base;
    K := 0;
    while Q < P^.Bump do
    begin
      if PCell(Q)^.Kind <> ckFree then
      begin
        Ones := P^.Held + K shr 3;
        Twos := Ones + Half;
        Bit := 1 shl (K and 7);
        { a recent refusal's error keeps its bits at 0 }
        if (PCell(Q)^.Kind = ckObject) and (PObj(Q)^.OKind = okError) and (PObj(Q)^.OFlags and ofRefusal <> 0) then
        begin
          if Count = Length(Refusals) then SetLength(Refusals, Count * 2 + 8);
          Refusals[Count] := PObj(Q);
          Inc(Count);
        end
        { one more, up to 3 }
        else if Ones^ and Bit = 0 then Ones^ := Ones^ or Bit
        else if Twos^ and Bit = 0 then
        begin
          Ones^ := Ones^ and not Bit;
          Twos^ := Twos^ or Bit;
        end;
      end;
      Inc(Q, P^.CellSize);
      Inc(K);
    end;
  end;
  L := LargeList;
  while L <> nil do
  begin
    if L^.Held < HELD_LONG then Inc(L^.Held);
    L := L^.Next;
  end;
  for I := 0 to Count - 1 do HeldSkipRefusal(Refusals[I]);
end;

procedure HeapHeldForget;
var I: Integer; L: PLarge;
begin
  if not HeldMarked then Exit;
  HeldMarked := False;
  HeapHeldCountAgain;
  for I := 0 to PageCount - 1 do
  begin
    FreeMem(Pages[I]^.Held);
    Pages[I]^.Held := nil;
  end;
  L := LargeList;
  while L <> nil do
  begin
    L^.Held := 0;
    L := L^.Next;
  end;
end;

procedure SweepPages;
var I: Integer; P: PPage; Q: PByte; C: PCell; F: PFreeCell; Cls, K: Integer; L, Prev, Nx: PLarge;
begin
  for K := 0 to NUM_CLASSES - 1 do FreeLists[K] := nil;
  GCOldBytes := 0;
  for I := 0 to PageCount - 1 do
  begin
    P := Pages[I];
    Cls := ClassOf[P^.CellSize shr 3];
    Q := P^.Base;
    while Q < P^.Bump do
    begin
      C := PCell(Q);
      if C^.Kind <> ckFree then
      begin
        if (C^.Flags and (cfMark or cfPermanent)) <> 0 then
        begin
          C^.Flags := C^.Flags and not cfMark;
          Inc(GCOldBytes, P^.CellSize);
        end
        else
        begin
          C^.Kind := ckFree;
          if P^.Held <> nil then HeldDied(P, (Q - P^.Base) div P^.CellSize);
        end;
      end;
      if C^.Kind = ckFree then
      begin
        F := PFreeCell(C);
        F^.Hdr.Size := P^.CellSize;
        F^.Next := FreeLists[Cls];
        FreeLists[Cls] := F;
      end;
      Inc(Q, P^.CellSize);
    end;
  end;
  Prev := nil; L := LargeList;
  while L <> nil do
  begin
    Nx := L^.Next;
    if (L^.Cell^.Flags and cfMark) <> 0 then
    begin
      L^.Cell^.Flags := L^.Cell^.Flags and not cfMark;
      Inc(GCOldBytes, L^.Cell^.Size);
      Prev := L;
    end
    else
    begin
      if L^.Held = HELD_LONG then Inc(HeapHeldGoneLong, L^.Cell^.Size)
      else if L^.Held > 0 then Inc(HeapHeldGoneShort, L^.Cell^.Size);
      FreeMem(L^.Cell);
      if Prev = nil then LargeList := Nx else Prev^.Next := Nx;
      Dispose(L);
    end;
    L := Nx;
  end;
end;

{ each threadvar read in a statement of its own: FPC 3.3.1 can drop the %fs prefix of a second one in an
  expression }
function HeapUsedBytes: Int64; noinline;
var Old: Int64; Top, Start: PByte;
begin
  Old := GCOldBytes;
  Top := NurseryTop;
  Start := NurseryStart;
  Result := Old + (Top - Start);
end;

function HeapAllocatedBytes: Int64; noinline;
var Top, Start: PByte;
begin
  Top := NurseryTop;
  Start := NurseryStart;
  Result := GCAllocatedBytes + (Top - Start);
end;

function HeapPeakBytes: Int64; noinline;
begin
  Result := Max(GCPeakBytes, HeapUsedBytes);
end;

threadvar
  EngineExternalBytes: Int64;
  KeptForHost: THeapExternalCharge;

function HeapChargedExternalBytes: Int64; noinline;
var EngineBytes, Struct: Int64;
begin
  EngineBytes := EngineExternalBytes;
  Struct := StructBytes;
  Result := EngineBytes + Struct + HeapExternalBytes;
end;

function CellBytes(Size: Int64): Int64;
begin
  if Size > High(Int64) - 7 then Exit(Size);
  Result := (Size + 7) and not 7;
  if Result < 16 then Result := 16;
  if Result <= LARGE_LIMIT then Result := ClassSizes[ClassOf[Result shr 3]];
end;

function ObjectCellBytes(InlineCap: Int64 = 0): Int64;
begin
  Result := CellBytes(SizeOf(TObj) - SizeOf(TValue) + InlineCap * SizeOf(TValue));
end;

function ValueArrayBytes(Len: Int64): Int64;
begin
  if Len < 1 then Len := 1;
  Result := CellBytes(SizeOf(TValueArray) - SizeOf(TValue) + Len * SizeOf(TValue));
end;

function StringBytes(Len: Int64): Int64;
begin
  Result := CellBytes(SizeOf(TStr) - SizeOf(WideChar) + Len * SizeOf(WideChar));
end;

function HeapNativeBytes: Int64;
begin
  Result := StructBytes;
end;

function HeapPermanentBytes: Int64;
begin
  Result := PermBytes;
end;

procedure HeapChargeCollect;
begin
  if not ChargePending then Exit;
  CollectMinor;
  if OverCeiling(0) then CollectMajor;
end;

procedure HeapNativeCharge(Delta: Int64; Permanent: Boolean);
var Ceiling, Now: Int64; Top: PByte;
begin
  Inc(StructBytes, Delta);
  if Permanent then Inc(PermBytes, Delta);
  Ceiling := HeapCeiling;
  if (Delta <= 0) or (Ceiling <= 0) or (AbortKind = 3) then Exit;
  NurseryFitDown;
  Now := HeapUsedBytes + HeapChargedExternalBytes;
  if (Now > Ceiling) and (Now > ChargeCheckAt) and not ChargePending then
  begin
    { the next nursery allocation runs the collection (as one over NurseryFitCeiling's bound would) }
    ChargePending := True;
    Top := NurseryTop;
    NurseryLimit := Top;
  end;
  { what lives as long as the engine already fills the ceiling: no collection of the engine's can make room }
  if Permanent and (PermBytes + HeapExternalBytes > Ceiling) and Assigned(GCLimitHook) then
  begin
    HeapMakeRoom(0);
    if PermBytes + HeapExternalBytes > HeapCeiling then GCLimitHook;
  end;
end;


{ the bytes of old space and of charges that HeapCeiling leaves free, with the nursery's used part counted as what its
  cells can take in old space (PromotedAtMost), where they are once an allocation of any size has collected. Every
  choice of a size and every reservation asks this one rule, so that a size chosen because it fits is not refused, or
  made past the limit, by a test that counts otherwise }
function HeapRoom: Int64;
var Old: Int64; Top, Start: PByte;
begin
  { (each threadvar in a statement of its own, as in HeapUsedBytes) }
  Old := GCOldBytes;
  Top := NurseryTop;
  Start := NurseryStart;
  Result := HeapCeiling - Old;
  Result := Result - PromotedAtMost(Top - Start) - HeapChargedExternalBytes;
end;

function HeapHasRoom(Bytes: Int64): Boolean;
begin
  Result := (HeapCeiling <= 0) or (Bytes <= HeapRoom);
end;

function HeapMakeRoom(Bytes: Int64): Boolean;
var Own, Share: THeapShare; Waiting: TObject;
begin
  Result := HeapHasRoom(Bytes);
  Own := SharedLimit;
  if Result or (Own = nil) then Exit;
  Share := Own.FFirst.FNewest;
  while (Share <> nil) and not Result do
  begin
    Waiting := Share.FWaiting;
    if (Waiting <> nil) and (Share <> Own) then
    begin
      HeapCollectWaiting(Waiting);
      { until it had the thread again there is nothing more to collect }
      Share.FWaiting := nil;
      Result := HeapHasRoom(Bytes);
    end;
    Share := Share.FOlder;
  end;
end;

procedure HeapSpareCharges;
begin
  ChargeCheckAt := Max(ChargeCheckAt, GCOldBytes + HeapChargedExternalBytes + NURSERY_MIN_ROOM);
end;

function HeapReserve(Bytes: Int64; ReportBytes: Int64 = -1): Boolean;
var Fits, Rounding: Boolean;
begin
  Fits := HeapHasRoom(Bytes);
  if not Fits then
  begin
    { bytes that fit beside the heap as it stands, and not beside what the nursery's cells can take in old space, may
      fit once the survivors are there. Any others take the full collection }
    Rounding := Bytes <= HeapCeiling - HeapUsedBytes - HeapChargedExternalBytes;
    CollectMinor;
    Fits := Rounding and HeapHasRoom(Bytes);
  end;
  if Fits then
  begin
    ReserveRefusedBytes := 0;
    Exit(True);
  end;
  { a collection also releases the blocks of SharedArrayBuffers nothing reaches }
  ReserveCollecting := True;
  ReserveClearDue := False;
  try
    CollectMajor;
  finally
    ReserveCollecting := False;
  end;
  Result := HeapMakeRoom(Bytes);
  if not Result then
  begin
    Inc(HeapRefusals);
    if ReportBytes > 0 then HeapRefusedBytes := ReportBytes else HeapRefusedBytes := Bytes;
    HeapSpareCharges;
  end;
  ReserveRefusedBytes := 0;
  { the collection ended within the limit: room made is the clear it would have run; a reservation it could not make
    room for is recorded, so that a refusal the script then gets counts (a request larger than the limit itself never
    does). A native that retries smaller and fits clears the record }
  if ReserveClearDue then
  begin
    ReserveClearDue := False;
    if Result then
    begin
      if Assigned(GCLimitClearHook) then GCLimitClearHook;
    end
    else
    begin
      if ReportBytes <= 0 then ReportBytes := Bytes;
      if ReportBytes <= HeapCeiling then
      begin
        ReserveRefusedBytes := ReportBytes;
        ReserveRefusedLack := GCOldBytes + HeapChargedExternalBytes - (HeapCeiling - Bytes);
      end;
    end;
  end;
end;

function HeapReserveCell(Size: Int64): Boolean;
begin
  if StartsYoung(Size) then Exit(True);
  Result := HeapReserve(CellBytes(Size));
end;

function HeapReserveString(Len: Int64): Boolean;
var Size: Int64;
begin
  { HeapReserveCell written out: a short string's check is one call (the case conversions, fromCharCode) }
  Size := SizeOf(TStr) - SizeOf(WideChar) + Len * SizeOf(WideChar);
  Result := StartsYoung(Size) or HeapReserve(CellBytes(Size));
end;

function THeapExternalCharge.TryGrow(const ABytes: Int64; const ACanCollect: Boolean): Boolean;
begin
  if ACanCollect then Result := HeapReserve(ABytes) else Result := HeapHasRoom(ABytes);
  if not Result then Exit;
  ReserveRefusedBytes := 0;   { (a smaller retry that fits: the native recovered, so no refusal reached the script) }
  Inc(EngineExternalBytes, ABytes);
  Inc(FBytes, ABytes);
  NurseryFitDown;
end;

procedure THeapExternalCharge.Release(const ABytes: Int64);
begin
  Dec(EngineExternalBytes, ABytes);
  Dec(FBytes, ABytes);
end;

procedure THeapExternalCharge.Clear;
begin
  Release(FBytes);
end;

function HeapTakeRefusal: THeapRefusal;
begin
  Result.Bytes := ReserveRefusedBytes;
  Result.Lack := ReserveRefusedLack;
  Result.Heap := NurseryStart;
  ReserveRefusedBytes := 0;
end;

procedure HeapPutRefusal(const ARefusal: THeapRefusal);
begin
  ReserveRefusedBytes := 0;
  if ARefusal.Heap <> NurseryStart then Exit;
  ReserveRefusedLack := ARefusal.Lack;
  ReserveRefusedBytes := ARefusal.Bytes;
end;

constructor EHeapExternalMemoryLimit.CreateRefused(const AMessage: string);
begin
  inherited Create(AMessage);
  Refusal := HeapTakeRefusal;
end;

function HeapKeepForHost(ABytes: Int64): Boolean;
begin
  Result := KeptForHost.TryGrow(ABytes);
end;

procedure HeapDropForHost(ABytes: Int64);
begin
  KeptForHost.Release(ABytes);
end;

procedure HeapExternalAdd(Delta: Int64);
begin
  InterLockedExchangeAdd64(HeapExternalBytes, Delta);
  if Delta > 0 then NurseryFitDown
  else if GCFinalizing then Dec(HeapHeldGoneShort, Delta);
end;

{ whether Size more bytes of old space take the heap past HeapCeiling: then a full collection runs first, and the
  ceiling is enforced after it; not once the limit is spent (AbortKind 3), when the run is already ending }
function OverCeiling(Size: SizeInt): Boolean;
var Old: Int64; Kind: Integer;
begin
  if HeapCeiling <= 0 then Exit(False);
  Kind := AbortKind;
  if Kind = 3 then Exit(False);
  Old := GCOldBytes;
  Result := Old + Size + HeapChargedExternalBytes > HeapCeiling;
end;

function HeapWithinCeiling: Boolean;
var Ceiling: Int64;
begin
  Ceiling := HeapCeiling;
  if (Ceiling <= 0) or HeapHasRoom(0) then Exit(True);
  CollectMinor;
  CollectMajor;
  Result := HeapHasRoom(0);
end;

procedure CollectMajor;
var I: Integer; Left: Int64;
begin
  { called right after a minor collection: the nursery is empty }
  Inc(GCMajorCount);
  Inc(GCEpoch);
  InMinor := False;
  GrayTop := 0;
  GrayLost := False;
  if Assigned(GCRootScanner) then CallGCRootScanner;
  for I := 0 to TempTop - 1 do GCVisit(TempRoots[I]);
  ScanShapesForGC;
  DrainGray;
  if Assigned(GCEphemeronHook) then
    while GCEphemeronHook() do DrainGray;
  if Assigned(GCWeakHook) then GCWeakHook;
  if Assigned(GCWeakRefHook) then GCWeakRefHook;
  RunGCFinalizeHooks;
  RetireDeadShapes;
  ShapesNoteMajor;
  SweepPages;
  RememberedTop := 0;
  GCOldBytesAtMajor := GCOldBytes;
  if GCVerify then VerifyHeap('major');
  { a structure charge asks for the next collection once the heap and the charges pass the ceiling, or, when this
    one leaves them past it, once they have grown by a sixteenth of it more: a charge after each property added
    while a refusal is on its way to a safe point does not collect each time }
  ChargePending := False;
  { nor is one that has little room left kept collecting while others wait with garbage }
  if (HeapCeiling > 0) and (SharedLimit <> nil) then HeapMakeRoom(HeapCeiling div 4);
  Left := GCOldBytesAtMajor + HeapChargedExternalBytes;
  if (HeapCeiling > 0) and (Left > HeapCeiling) then
    ChargeCheckAt := Left + Max(Int64(NURSERY_MIN_ROOM), HeapCeiling div 16)
  else
    ChargeCheckAt := HeapCeiling;
  { what survived does not fit: the run ends (the nursery is empty, so the old space is the heap) }
  if (HeapCeiling > 0) and Assigned(GCLimitHook) and (Left > HeapCeiling) then
    GCLimitHook
  else if ReserveCollecting then
    ReserveClearDue := True   { HeapReserve decides once it knows whether the reservation fits }
  else if Assigned(GCLimitClearHook) then
    GCLimitClearHook;
end;

{$IFDEF CPUWASM}
procedure GrowTempRoots; noinline;
var NewCap: Integer;
begin
  if TempTop >= TEMP_ROOTS_MAX then
    raise EOutOfMemory.Create('temp root stack overflow');
  NewCap := TempCap * 2;
  if (NewCap <= TempCap) or (NewCap > TEMP_ROOTS_MAX) then NewCap := TEMP_ROOTS_MAX;
  ReallocMem(TempRoots, PtrUInt(NewCap) * SizeOf(TValue));
  TempCap := NewCap;
end;
{$ENDIF}

{$IFDEF GOCCIA_COMMIT_STEPS}
function TempTop: Integer; inline;
begin
  Result := PRootsHead(TempRoots - 1)^.Top;
end;

procedure GrowTempRoots; noinline;
var Usable, More: Integer; Roots: PValue;
begin
  Roots := TempRoots;
  { with the word before the first and PushSpareRoot's place }
  Usable := PRootsHead(Roots - 1)^.Cap + 2;
  More := Min(Usable, TEMP_ROOTS_MAX - Usable);
  if More = 0 then raise EOutOfMemory.Create('temp root stack overflow');
  OSCommit(@Roots[Usable - 1], PtrUInt(More) * SizeOf(TValue));
  PRootsHead(Roots - 1)^.Cap := Usable + More - 2;
end;

procedure ReserveTempRoots(N: Integer);
var Top: Integer; Roots: PValue;
begin
  Roots := TempRoots;
  Top := Min(PRootsHead(Roots - 1)^.Top + N, TEMP_ROOTS_MAX - 2);
  while PRootsHead(Roots - 1)^.Cap < Top do GrowTempRoots;
end;
{$ENDIF}

procedure PushRoot(V: TValue); inline;
{$IFDEF GOCCIA_COMMIT_STEPS}
var R: PValue; T: Integer;
begin
  R := TempRoots;
  T := PRootsHead(R - 1)^.Top;
  if T >= PRootsHead(R - 1)^.Cap then GrowTempRoots;
  R[T] := V;
  PRootsHead(R - 1)^.Top := T + 1;
end;
{$ELSE}
begin
  {$IFDEF CPUWASM}
  if TempTop >= TempCap then GrowTempRoots;
  {$ENDIF}
  TempRoots[TempTop] := V;
  Inc(TempTop);
end;
{$ENDIF}
procedure PushSpareRoot(V: TValue); inline;
{$IFDEF GOCCIA_COMMIT_STEPS}
var R: PValue; T: Integer;
begin
  R := TempRoots;
  T := PRootsHead(R - 1)^.Top;
  R[T] := V;
  PRootsHead(R - 1)^.Top := T + 1;
end;
{$ELSE}
begin
  PushRoot(V);
end;
{$ENDIF}
function RootAt(I: Integer): TValue; inline; begin Result := TempRoots[I]; end;
procedure PopRoots(N: Integer); inline;
{$IFDEF GOCCIA_COMMIT_STEPS}
var R: PValue;
{$ENDIF}
begin
  { more pops than pushes: a native's root bookkeeping is off. EInvalidPointer, an engine fault (RunError would halt
    the process from this thread instead, with exit status 204 and no report) }
  {$IFDEF GOCCIA_COMMIT_STEPS}
  R := TempRoots;
  Dec(PRootsHead(R - 1)^.Top, N);
  if PRootsHead(R - 1)^.Top < 0 then RaiseRuntimeError(204);
  {$ELSE}
  Dec(TempTop, N);
  if TempTop < 0 then RaiseRuntimeError(204);
  {$ENDIF}
end;

{ open upvalues are linked through raw pointers; after a minor GC the moved ones are re-linked by the VM }
var
  OpenUpvalFixer: procedure = nil;
procedure FixOpenUpvalLinks;
begin
  if Assigned(OpenUpvalFixer) then OpenUpvalFixer;
end;

{ ---------------- strings and atoms ---------------- }

threadvar
  AtomTable: array of PStr;
  { the atoms of the one-code-unit strings below U+0100, made on first use (a substring of length 1) }
  CharAtoms: array[0..255] of PStr;
  AtomCount: Integer;
  AtomMask: Integer;

function StrBufOf(S: PStr): PStrBuf; inline;
begin
  Result := PStrBuf(PPointer(@S^.Chars[0])^);
end;

function StrChars(S: PStr): PWideChar; inline;
begin
  if (S^.Hdr.Flags and cfBuffered) <> 0 then
  begin
    if (S^.Hdr.Flags and cfSlice) <> 0 then Result := @PStr(PPointer(@S^.Chars[0])^)^.Chars[PInt32(@S^.Chars[4])^]
    else Result := @PStrBuf(PPointer(@S^.Chars[0])^)^.Chars[0];
  end
  else Result := @S^.Chars[0];
end;

function NewString(Len: Integer): PStr;
begin
  Result := PStr(AllocCell(SizeOf(TStr) - SizeOf(WideChar) + Len * SizeOf(WideChar), ckString));
  Result^.Len := Len;
  Result^.Hash := 0;
  Result^.Atom := nil;
end;

function NewStringReserved(Len: Integer; out S: PStr): Boolean;
var Size: Int64;
begin
  Size := SizeOf(TStr) - SizeOf(WideChar) + Int64(Len) * SizeOf(WideChar);
  { (HeapReserveString's test: a string that starts in the nursery is made at once) }
  if not StartsYoung(Size) and not HeapReserve(CellBytes(Size)) then
  begin
    S := nil;
    Exit(False);
  end;
  S := NewString(Len);
  Result := True;
end;

function StrFromUnicode(const S: UnicodeString): TValue;
var P: PStr;
begin
  P := NewString(Length(S));
  if Length(S) > 0 then Move(S[1], StrChars(P)[0], Length(S) * SizeOf(WideChar));
  Result := MkPtr(P);
end;

function StrToUnicode(S: PStr): UnicodeString;
begin
  SetLength(Result, S^.Len);
  if S^.Len > 0 then Move(StrChars(S)[0], Result[1], S^.Len * SizeOf(WideChar));
end;

{ A string's hash is Goccia.StringHash's: seeded for the process, so that a script cannot choose keys or names that
  share the low bits the atom table, shapes and dictionaries index by (#3661). 0 stands for "not hashed yet", so a
  hash of 0 is taken as 1. }

function HashChars(P: PWideChar; Len: Integer): UInt32;
begin
  Result := HashUTF16Units(P, Len);
  if Result = 0 then Result := 1;
end;

function StrHash(S: PStr): UInt32;
begin
  if S^.Hash = 0 then S^.Hash := HashChars(StrChars(S), S^.Len);
  Result := S^.Hash;
end;

{ HashChars, which looks at the limits between pieces (Goccia.StringHash's HashUnitsFrom). False: the run is to
  stop }
function TryHashChars(P: PWideChar; Len: Integer; out H: UInt32): Boolean;
var Done, Run: Integer; Wide: UInt32;
begin
  H := StringHashStart;
  Wide := 0;
  Done := 0;
  while Done < Len do
  begin
    Run := Len - Done;
    if Run > STR_CMP_POLL_UNITS then Run := STR_CMP_POLL_UNITS;
    H := HashUnitsFrom(H, @P[Done], Run, Wide);
    Inc(Done, Run);
    if (Done < Len) and InterruptPending then Exit(False);
  end;
  if Wide > $FF then
  begin
    H := StringHashStart;
    Done := 0;
    while Done < Len do
    begin
      Run := Len - Done;
      if Run > STR_CMP_POLL_UNITS then Run := STR_CMP_POLL_UNITS;
      H := HashFoldedUnitsFrom(H, @P[Done], Run);
      Inc(Done, Run);
      if (Done < Len) and InterruptPending then Exit(False);
    end;
  end;
  H := StringHashFinish(H);
  if H = 0 then H := 1;
  Result := True;
end;

function TryStrHash(S: PStr): Boolean;
var H: UInt32;
begin
  if S^.Hash <> 0 then Exit(True);
  Result := TryHashChars(StrChars(S), S^.Len, H);
  if Result then S^.Hash := H;
end;

{ whether the N code units at PA and at PB are the same, looking at the limits between pieces. False: the run is to
  stop, and Eq is not the answer }
function TryUnitsEqual(PA, PB: PWideChar; N: Integer; out Eq: Boolean): Boolean; noinline;
var Done, Run: Integer;
begin
  Done := 0;
  while Done < N do
  begin
    Run := N - Done;
    if Run > STR_CMP_POLL_UNITS then Run := STR_CMP_POLL_UNITS;
    if CompareByte(PA[Done], PB[Done], Run * SizeOf(WideChar)) <> 0 then
    begin
      Eq := False;
      Exit(True);
    end;
    Inc(Done, Run);
    if (Done < N) and InterruptPending then
    begin
      Eq := False;
      Exit(False);
    end;
  end;
  Eq := True;
  Result := True;
end;

{ copies N code units, looking at the limits between pieces. False: the run is to stop, and the copy is not whole }
function TryCopyUnits(Src, Dst: PWideChar; N: Integer): Boolean;
var Done, Run: Integer;
begin
  Done := 0;
  while Done < N do
  begin
    Run := N - Done;
    if Run > STR_CMP_POLL_UNITS then Run := STR_CMP_POLL_UNITS;
    Move(Src[Done], Dst[Done], Run * SizeOf(WideChar));
    Inc(Done, Run);
    if (Done < N) and InterruptPending then Exit(False);
  end;
  Result := True;
end;

function TryStrEquals(A, B: PStr; out Eq: Boolean): Boolean;
begin
  if A = B then begin Eq := True; Exit(True); end;
  if A^.Len <> B^.Len then begin Eq := False; Exit(True); end;
  if (A^.Atom <> nil) and (A^.Atom = B^.Atom) then begin Eq := True; Exit(True); end;
  if (A^.Hash <> 0) and (B^.Hash <> 0) and (A^.Hash <> B^.Hash) then begin Eq := False; Exit(True); end;
  if A^.Len <= STR_CMP_POLL_UNITS then
  begin
    Eq := CompareByte(StrChars(A)[0], StrChars(B)[0], A^.Len * 2) = 0;
    Exit(True);
  end;
  Result := TryUnitsEqual(StrChars(A), StrChars(B), A^.Len, Eq);
end;

function StrEquals(A, B: PStr): Boolean;
begin
  if A = B then Exit(True);
  if A^.Len <> B^.Len then Exit(False);
  if (A^.Atom <> nil) and (A^.Atom = B^.Atom) then Exit(True);
  if (A^.Hash <> 0) and (B^.Hash <> 0) and (A^.Hash <> B^.Hash) then Exit(False);
  Result := CompareByte(StrChars(A)[0], StrChars(B)[0], A^.Len * 2) = 0;
end;

function TryStrCompareLong(A, B: PStr; out Cmp: Integer): Boolean; noinline;
var Done, Run, I, N: Integer; PA, PB: PWideChar;
begin
  PA := StrChars(A);
  PB := StrChars(B);
  N := Min(A^.Len, B^.Len);
  Done := 0;
  while Done < N do
  begin
    Run := N - Done;
    if Run > STR_CMP_POLL_UNITS then Run := STR_CMP_POLL_UNITS;
    if CompareByte(PA[Done], PB[Done], Run * SizeOf(WideChar)) <> 0 then
    begin
      for I := Done to Done + Run - 1 do
        if PA[I] <> PB[I] then
        begin
          Cmp := Ord(PA[I]) - Ord(PB[I]);
          Exit(True);
        end;
    end;
    Inc(Done, Run);
    if (Done < N) and InterruptPending then
    begin
      Cmp := 0;
      Exit(False);
    end;
  end;
  Cmp := A^.Len - B^.Len;
  Result := True;
end;

function TryStrCompare(A, B: PStr; out Cmp: Integer): Boolean;
var I, N: Integer;
begin
  N := Min(A^.Len, B^.Len);
  if N > STR_CMP_POLL_UNITS then Exit(TryStrCompareLong(A, B, Cmp));
  for I := 0 to N - 1 do
    if StrChars(A)[I] <> StrChars(B)[I] then
    begin
      Cmp := Ord(StrChars(A)[I]) - Ord(StrChars(B)[I]);
      Exit(True);
    end;
  Cmp := A^.Len - B^.Len;
  Result := True;
end;

function StrCompare(A, B: PStr): Integer;
var I, N: Integer;
begin
  N := Min(A^.Len, B^.Len);
  for I := 0 to N - 1 do
    if StrChars(A)[I] <> StrChars(B)[I] then
      Exit(Ord(StrChars(A)[I]) - Ord(StrChars(B)[I]));
  Result := A^.Len - B^.Len;
end;

{ whether a table of atoms that is half full doubles now. Nothing can refuse an atom its place, so a table that does not
  fit under the memory limit beside the old one waits, up to seven eighths full: an atom takes 48 bytes or
  more, so by then the new ones have taken more than the room that was missing, and the script is refused first (#3748) }
function AtomGrowsNow: Boolean; noinline;
var Size: Int64;
begin
  Size := Length(AtomTable);
  Result := (HeapCeiling <= 0) or ((AtomCount + 1) * 8 > Size * 7) or
    (HeapUsedBytes + HeapChargedExternalBytes + Size * 2 * SizeOf(PStr) <= HeapCeiling);
end;

procedure AtomGrow;
var Old, Grown: array of PStr; I, J, Mask: Integer;
begin
  Old := AtomTable;
  { the table in use is replaced only once the new one is whole: the memory for it can be refused }
  Grown := nil;
  if Length(Old) = 0 then SetLength(Grown, 4096) else SetLength(Grown, Length(Old) * 2);   { zeroed }
  Mask := High(Grown);
  for I := 0 to High(Old) do
    if Old[I] <> nil then
    begin
      J := Integer(Old[I]^.Hash) and Mask;
      while Grown[J] <> nil do J := (J + 1) and Mask;
      Grown[J] := Old[I];
    end;
  AtomTable := Grown;
  AtomMask := Mask;
  { the table only grows: its new slots are the atoms' too }
  HeapNativeCharge(Int64(Length(Grown) - Length(Old)) * SizeOf(PStr), True);
end;

function AtomFind(P: PWideChar; Len: Integer; H: UInt32): PStr;
var J: Integer; A: PStr;
begin
  if Length(AtomTable) = 0 then AtomGrow;
  J := Integer(H) and AtomMask;
  while True do
  begin
    A := AtomTable[J];
    if A = nil then Exit(nil);
    if (A^.Hash = H) and (A^.Len = Len) and ((Len = 0) or (CompareByte(StrChars(A)[0], P^, Len * 2) = 0)) then
      Exit(A);
    J := (J + 1) and AtomMask;
  end;
end;

{ AtomFind, which looks at the limits as it compares a text of the same hash. False: the run is to stop }
function TryAtomFind(P: PWideChar; Len: Integer; H: UInt32; out Atom: PStr): Boolean;
var J: Integer; Eq: Boolean;
begin
  if Length(AtomTable) = 0 then AtomGrow;
  J := Integer(H) and AtomMask;
  while True do
  begin
    Atom := AtomTable[J];
    if Atom = nil then Exit(True);
    if (Atom^.Hash = H) and (Atom^.Len = Len) then
    begin
      if not TryUnitsEqual(StrChars(Atom), P, Len, Eq) then Exit(False);
      if Eq then Exit(True);
    end;
    J := (J + 1) and AtomMask;
  end;
end;

{ the permanent string of an atom or a key atom, Size bytes with room for Len characters, which the caller copies in
  before LinkAtom or LinkKeyAtom makes it known and charges it }
function NewAtomBlock(Size: SizeInt; Len: Integer; H: UInt32; Extra: Word): PStr; inline;
begin
  if Size < 16 then Size := 16;
  Result := GetMem(Size);
  Result^.Hdr.Size := Size;
  Result^.Hdr.Kind := ckString;
  Result^.Hdr.Flags := cfPermanent or cfOld;
  Result^.Hdr.Extra := Extra;
  Result^.Len := Len;
  Result^.Hash := H;
  Result^.Atom := Result;
end;

function AtomTextSize(Len: Integer): SizeInt; inline;
begin
  Result := (SizeOf(TStr) - SizeOf(WideChar) + Len * 2 + 7) and not 7;
end;

procedure LinkAtom(A: PStr); inline;
var J: Integer;
begin
  HeapNativeCharge(A^.Hdr.Size + NATIVE_BLOCK_OVERHEAD, True);
  if ((AtomCount + 1) * 2 > Length(AtomTable)) and AtomGrowsNow then AtomGrow;
  J := Integer(A^.Hash) and AtomMask;
  while AtomTable[J] <> nil do J := (J + 1) and AtomMask;
  AtomTable[J] := A;
  Inc(AtomCount);
end;

function AtomInsert(P: PWideChar; Len: Integer; H: UInt32): PStr;
begin
  Result := NewAtomBlock(AtomTextSize(Len), Len, H, 0);
  if Len > 0 then Move(P^, StrChars(Result)[0], Len * 2);
  LinkAtom(Result);
end;

{ the atom of Len characters at P, whose hash is H, made on first sight. False: the run is to stop, and none was made }
function TryAtomOfCharsHashed(P: PWideChar; Len: Integer; H: UInt32; out Atom: PStr): Boolean;
begin
  if not TryAtomFind(P, Len, H, Atom) then Exit(False);
  if Atom <> nil then Exit(True);
  Atom := NewAtomBlock(AtomTextSize(Len), Len, H, 0);
  Result := TryCopyUnits(P, StrChars(Atom), Len);
  if Result then LinkAtom(Atom)
  else FreeMem(Atom);
end;

type
  { the cells HeapDone frees with the engine, the newest block of them first. A script makes as many keys as it likes
    and nothing can refuse one's place here, so the list grows by a block and is never copied (ADR 0403) }
  PFreeLaterBlock = ^TFreeLaterBlock;
  TFreeLaterBlock = record
    Next: PFreeLaterBlock;
    Count: Integer;
    Cells: array[0..125] of Pointer;
  end;

threadvar
  KeyAtoms, PermanentCells: PFreeLaterBlock;

procedure FreeLater(var List: PFreeLaterBlock; P: Pointer);
var B: PFreeLaterBlock;
begin
  B := List;
  if (B = nil) or (B^.Count > High(B^.Cells)) then
  begin
    New(B);
    HeapNativeCharge(SizeOf(B^) + NATIVE_BLOCK_OVERHEAD, True);
    B^.Next := List;
    B^.Count := 0;
    List := B;
  end;
  B^.Cells[B^.Count] := P;
  Inc(B^.Count);
end;

procedure FreeCells(var List: PFreeLaterBlock);
var B, Next: PFreeLaterBlock; I: Integer;
begin
  B := List;
  List := nil;
  while B <> nil do
  begin
    for I := 0 to B^.Count - 1 do FreeMem(B^.Cells[I]);
    Next := B^.Next;
    Dispose(B);
    B := Next;
  end;
end;

procedure AddPermanentCell(P: Pointer);
begin
  FreeLater(PermanentCells, P);
end;

function KeyPayloadOffset(Len: Integer): SizeInt; inline;
begin
  Result := AtomTextSize(Len);
end;

threadvar
  UsingKey0, UsingKey1, UsingKey2: PStr;

function UsingKey(I: Integer): PStr;
begin
  case I of
    0: begin if UsingKey0 = nil then UsingKey0 := NewKeyAtom('%usingAdd', kfInternal); Result := UsingKey0; end;
    1: begin if UsingKey1 = nil then UsingKey1 := NewKeyAtom('%usingDispose', kfInternal); Result := UsingKey1; end;
  else begin if UsingKey2 = nil then UsingKey2 := NewKeyAtom('%usingDisposeAsync', kfInternal); Result := UsingKey2; end;
  end;
end;

procedure LinkKeyAtom(A: PStr);
begin
  HeapNativeCharge(A^.Hdr.Size + NATIVE_BLOCK_OVERHEAD, True);
  PValue(PByte(A) + KeyPayloadOffset(A^.Len))^ := VUndefined;
  FreeLater(KeyAtoms, A);
end;

{ the key atom of Len characters at P, whose hash is Hash }
function NewKeyAtomHashed(P: PWideChar; Len: Integer; Hash: UInt32; Flags: Word): PStr;
begin
  Result := NewAtomBlock(KeyPayloadOffset(Len) + 8, Len, Hash, Flags);
  if Len > 0 then Move(P^, StrChars(Result)[0], Len * SizeOf(WideChar));
  LinkKeyAtom(Result);
end;

function NewKeyAtom(const Text: UnicodeString; Flags: Word): PStr;
var P: PWideChar;
begin
  if Text = '' then P := nil else P := @Text[1];
  Result := NewKeyAtomHashed(P, Length(Text), HashChars(P, Length(Text)), Flags);
end;

function NewKeyAtomOf(Atom: PStr; Flags: Word): PStr;
begin
  Result := NewKeyAtomHashed(StrChars(Atom), Atom^.Len, StrHash(Atom), Flags);
end;

function TryNewKeyAtomOf(Atom: PStr; Flags: Word; out Key: PStr): Boolean;
begin
  { an atom has its hash }
  Key := NewAtomBlock(KeyPayloadOffset(Atom^.Len) + 8, Atom^.Len, StrHash(Atom), Flags);
  Result := TryCopyUnits(StrChars(Atom), StrChars(Key), Atom^.Len);
  if Result then LinkKeyAtom(Key)
  else FreeMem(Key);
end;

function KeyPayload(K: PStr): PValue; inline;
begin
  Result := PValue(PByte(K) + KeyPayloadOffset(K^.Len));
end;

function Atomize(S: PStr): PStr;
var H: UInt32;
begin
  if S^.Atom <> nil then Exit(PStr(S^.Atom));
  H := StrHash(S);
  Result := AtomFind(StrChars(S), S^.Len, H);
  if Result = nil then Result := AtomInsert(StrChars(S), S^.Len, H);
  S^.Atom := Result;
  if (S^.Hdr.Flags and cfOld) <> 0 then ;   { atoms are permanent: no barrier needed }
end;

function TryAtomize(S: PStr; out Atom: PStr): Boolean;
begin
  Atom := PStr(S^.Atom);
  if Atom <> nil then Exit(True);
  Result := TryStrHash(S) and TryAtomOfCharsHashed(StrChars(S), S^.Len, S^.Hash, Atom);
  if Result then S^.Atom := Atom;
end;

function FindAtom(S: PStr): PStr;
begin
  Result := PStr(S^.Atom);
  if Result <> nil then Exit;
  Result := AtomFind(StrChars(S), S^.Len, StrHash(S));
  if Result <> nil then S^.Atom := Result;
end;

function TryFindAtom(S: PStr; out Atom: PStr): Boolean;
begin
  Atom := PStr(S^.Atom);
  if Atom <> nil then Exit(True);
  Result := TryStrHash(S) and TryAtomFind(StrChars(S), S^.Len, S^.Hash, Atom);
  if Result and (Atom <> nil) then S^.Atom := Atom;
end;

function AtomOfCharsHashed(P: PWideChar; Len: Integer; H: UInt32): PStr;
begin
  H := StringHashFinish(H);
  if H = 0 then H := 1;
  Result := AtomFind(P, Len, H);
  if Result = nil then Result := AtomInsert(P, Len, H);
end;

function AtomOfChars(P: PWideChar; Len: Integer): PStr;
var H: UInt32;
begin
  H := HashChars(P, Len);
  Result := AtomFind(P, Len, H);
  if Result = nil then Result := AtomInsert(P, Len, H);
end;

function AtomOf(const S: UnicodeString): PStr;
var H: UInt32; P: PWideChar;
begin
  if S = '' then P := nil else P := @S[1];
  H := HashChars(P, Length(S));
  Result := AtomFind(P, Length(S), H);
  if Result = nil then Result := AtomInsert(P, Length(S), H);
end;

function TryAtomOf(const S: UnicodeString; out Atom: PStr): Boolean;
var H: UInt32; P: PWideChar;
begin
  if S = '' then P := nil else P := @S[1];
  Result := TryHashChars(P, Length(S), H) and TryAtomOfCharsHashed(P, Length(S), H, Atom);
end;

type
  PIntAtoms = ^TIntAtoms;
  TIntAtoms = array[0..1023] of PStr;

threadvar
  SmallIntAtoms: PIntAtoms;   { the atoms of 0..1023, made on first use (atoms are permanent) }

type
  TIntDigits = array[0..23] of WideChar;

{ I in decimal at the end of Buf: the index its text starts at }
function IntDigits(I: Int64; out Buf: TIntDigits): Integer;
var U: QWord;
begin
  Result := Length(Buf);
  if I < 0 then U := QWord(0) - QWord(I) else U := QWord(I);
  repeat
    Dec(Result);
    Buf[Result] := WideChar(48 + U mod 10);
    U := U div 10;
  until U = 0;
  if I < 0 then begin Dec(Result); Buf[Result] := '-'; end;
end;

function IntAtom(I: Int64): PStr;
var Buf: TIntDigits; P, N: Integer; H: UInt32; Small: Boolean;
begin
  Small := (I >= 0) and (I <= High(TIntAtoms));
  if Small then
  begin
    if SmallIntAtoms = nil then
    begin
      New(SmallIntAtoms);
      FillChar(SmallIntAtoms^, SizeOf(TIntAtoms), 0);
      HeapNativeCharge(SizeOf(TIntAtoms) + NATIVE_BLOCK_OVERHEAD, True);
    end;
    Result := SmallIntAtoms^[I];
    if Result <> nil then Exit;
  end;
  P := IntDigits(I, Buf);
  N := Length(Buf) - P;
  H := HashChars(@Buf[P], N);
  Result := AtomFind(@Buf[P], N, H);
  if Result = nil then Result := AtomInsert(@Buf[P], N, H);
  if Small then SmallIntAtoms^[I] := Result;
end;

function IntAtomIfExists(I: Int64): PStr;
var Buf: TIntDigits; P, N: Integer;
begin
  if (I >= 0) and (I <= High(TIntAtoms)) and (SmallIntAtoms <> nil) and (SmallIntAtoms^[I] <> nil) then
    Exit(SmallIntAtoms^[I]);
  P := IntDigits(I, Buf);
  N := Length(Buf) - P;
  Result := AtomFind(@Buf[P], N, HashChars(@Buf[P], N));
end;

{ 6.1.6.1.20 Number::toString of an integer. No RTL string: the conversion runs for every "a" + i }
function IntToStrValue(I: Int32): TValue;
var Buf: TIntDigits; P, N: Integer; S: PStr;
begin
  if (I >= 0) and (I <= High(TIntAtoms)) then Exit(MkPtr(IntAtom(I)));
  P := IntDigits(I, Buf);
  N := Length(Buf) - P;
  S := NewString(N);
  Move(Buf[P], S^.Chars[0], N * SizeOf(WideChar));
  Result := MkPtr(S);
end;

{ the size of a concatenation buffer of Cap code units }
function StrBufCellSize(Cap: Int64): Int64; inline;
begin
  Result := SizeOf(TStrBuf) - SizeOf(WideChar) + Cap * SizeOf(WideChar);
end;

{ the code units a concatenation buffer holds: as many as its cell has room for }
function StrBufCap(B: PStrBuf): Integer; inline;
begin
  { (a buffer's cell is never smaller than its header: a shift, not a signed division) }
  Result := Integer((B^.Hdr.Size - UInt32(SizeOf(TStrBuf) - SizeOf(WideChar))) shr 1);
end;

{ whether a concatenation buffer of Cap code units fits without a collection: one that starts in the nursery always
  (HeapReserveCell), one that starts in old space when its bytes fit under HeapCeiling now }
function StrBufFits(Cap: Int64): Boolean; inline;
var Size: Int64;
begin
  Size := StrBufCellSize(Cap);
  Result := StartsYoung(Size) or HeapHasRoom(CellBytes(Size));
end;

{ the capacity of the new buffer a concatenation of Total code units, more than 512, grows into, reserved before it is
  made (ADR 0202): twice the result when that fits, tested before any collection and again after the one the result's
  own reservation runs when it is needed; else the result and half the room left beside it. Each regrowth copies the
  string, and while the heap is nearly full the reservation that precedes it collects, so a growth by a share of the
  room rather than by what one append needs keeps a run of appends to a few regrowths before the limit refuses one: the
  old buffer and the new one are both alive while the string is copied, so no buffer past half the room can be
  regrown, and half the room left reaches it at once. -1 when not even the result fits after a full collection, with
  the refusal recorded. Collects: the caller's strings stay rooted. Out of ConcatStrings, so that the short
  concatenations it makes keep a small frame }
function ConcatBufferCap(Total: Integer): Integer; noinline;
var Room: Int64;
begin
  Result := Total * 2;
  if StrBufFits(Result) then Exit;
  if not HeapReserveCell(StrBufCellSize(Total)) then Exit(-1);
  if StrBufFits(Result) then Exit;
  { the bytes under HeapCeiling beside the result's own buffer, half of them in code units of two bytes; less than
    the doubled buffer, which did not fit }
  Room := HeapRoom - CellBytes(StrBufCellSize(Total));
  if Room <= 0 then Exit(Total);
  Result := Total + Integer(Min(Int64(Total), Room div 4));
  { a size class can round a small cell past the room: then the result alone, which is reserved }
  if not StrBufFits(Result) then Result := Total;
end;

const
  SLICE_MIN = 32;                { a substring at least this long shares its parent's characters (cfSlice) }
  PREPEND_SLICE_MIN = 64;        { prepends shorter than this stay plain flat strings }
  PREPEND_INIT_HEADROOM = 256;   { initial extra prefix room (WideChars) when entering prepend mode }

function NewSliceFromRoot(RootIdx, Start, Len: Integer): PStr;
var Backing: PStr;
begin
  Result := PStr(AllocCell(SizeOf(TStr) - SizeOf(WideChar) + 6 * SizeOf(WideChar), ckString));
  Backing := PStr(PtrOf(RootAt(RootIdx)));
  Result^.Len := Len;
  Result^.Hash := 0;
  Result^.Atom := nil;
  Result^.Hdr.Flags := Result^.Hdr.Flags or cfBuffered or cfSlice;
  PPointer(@Result^.Chars[0])^ := Backing;
  PInt32(@Result^.Chars[4])^ := Start;
  WriteBarrier(@Result^.Hdr, MkPtr(Backing));
end;

{ the concatenation buffer S's text lives in, and its offset there: nil for a flat string or a slice of one }
function ViewBuf(S: PStr; out Off: Integer): PStrBuf; inline;
var P: PCell;
begin
  Off := 0;
  Result := nil;
  case S^.Hdr.Flags and (cfBuffered or cfSlice) of
    cfBuffered: Result := PStrBuf(PPointer(@S^.Chars[0])^);
    cfBuffered or cfSlice:
      begin
        P := PCell(PPointer(@S^.Chars[0])^);
        if P^.Kind = ckStrBuf then
        begin
          Result := PStrBuf(P);
          Off := PInt32(@S^.Chars[4])^ + STRBUF_SLICE_SHIFT;
        end;
      end;
  end;
end;

{ a view of Len code units of the buffer rooted at RootIdx, from Off (0, or at least STRBUF_SLICE_SHIFT): a buffered
  string from Chars[0], else a slice }
function NewBufView(RootIdx, Off, Len: Integer): PStr;
var Buf: PStrBuf;
begin
  if Off > 0 then Exit(NewSliceFromRoot(RootIdx, Off - STRBUF_SLICE_SHIFT, Len));
  Result := PStr(AllocCell(SizeOf(TStr) - SizeOf(WideChar) + SizeOf(Pointer), ckString));
  Buf := PStrBuf(PtrOf(RootAt(RootIdx)));
  Result^.Len := Len;
  Result^.Hash := 0;
  Result^.Atom := nil;
  Result^.Hdr.Flags := Result^.Hdr.Flags or cfBuffered;
  PPointer(@Result^.Chars[0])^ := Buf;
  { the view may be old (allocated past the nursery limit) while the buffer is young }
  WriteBarrier(@Result^.Hdr, MkPtr(Buf));
end;

{ ConcatStrings' every case but the three it takes itself (a short result, an append in place to a view from its
  buffer's start, a one-off of two flat strings): a prepend in place, an append to a view further in, a new buffer
  for an operand in a buffer. Apart, so that the common cases run with no more locals and saved registers than they
  need }
function ConcatStringsSlow(A, B: PStr; LA, LB, Total: Integer): TValue; noinline;
var
  R: PStr; Cap, OffA, OffB, Front: Integer; BufA, BufB, Buf: PStrBuf;
  AtEnd, AtStart, RoomBefore, Prepend: Boolean; Marks: Word;
begin
  { in place: B after A in A's buffer when A ends where its buffer's text ends, or A before B in B's when B starts
    where its buffer's text starts; where both have room, the one that copies less (room before B is usable when
    the new start is 0 or a slice can start there) }
  BufA := ViewBuf(A, OffA);
  BufB := ViewBuf(B, OffB);
  AtEnd := (BufA <> nil) and (OffA + LA = BufA^.Used);
  AtStart := (BufB <> nil) and (OffB = BufB^.Start);
  RoomBefore := AtStart and (BufB^.Start >= LA) and
    ((BufB^.Start = LA) or (BufB^.Start - LA >= STRBUF_SLICE_SHIFT));
  PushRoot(MkPtr(A)); PushRoot(MkPtr(B));
  if AtEnd and (StrBufCap(BufA) - BufA^.Used >= LB) and not (RoomBefore and (LA < LB)) then
  begin
    PushRoot(MkPtr(BufA));
    R := NewBufView(TempTop - 1, OffA, Total);
    Buf := PStrBuf(PtrOf(RootAt(TempTop - 1)));
    B := StrOf(RootAt(TempTop - 2));
    PopRoots(3);
    Move(StrChars(B)^, Buf^.Chars[Buf^.Used], LB * 2);
    Inc(Buf^.Used, LB);
    Buf^.Hdr.Extra := Buf^.Hdr.Extra or sbAppended;
    Exit(MkPtr(R));
  end;
  if RoomBefore then
  begin
    PushRoot(MkPtr(BufB));
    R := NewBufView(TempTop - 1, OffB - LA, Total);
    Buf := PStrBuf(PtrOf(RootAt(TempTop - 1)));
    A := StrOf(RootAt(TempTop - 3));
    PopRoots(3);
    Dec(Buf^.Start, LA);
    Move(StrChars(A)^, Buf^.Chars[Buf^.Start], LA * 2);
    Buf^.Hdr.Extra := Buf^.Hdr.Extra or (sbPrepended or sbPrependedInPlace);
    Exit(MkPtr(R));
  end;
  { a new buffer. A prepend (A the shorter, B flat or at its buffer's start, so that a prefix made by its own
    concatenation counts) carries B's buffer's marks and adds its own; anything else carries A's buffer's and, when A
    is in one, adds an append's, so that a wrap after a prepend splits the room between both ends. The capacity is an
    append's: one of the least, 1,024 code units, is as bounded as a short string and is made at once; a larger one
    is reserved before it is made (A and B stay rooted across the collection a reservation may run). The room beyond
    the result goes after it, as for appends, unless this is a prepend and the marks carried show an earlier one: then
    all before it when they show prepends in place and no append, else half before and half after }
  Prepend := (LA < LB) and ((BufB = nil) or AtStart);
  Marks := 0;
  if Prepend then
  begin
    if BufB <> nil then Marks := BufB^.Hdr.Extra;
  end
  else if BufA <> nil then Marks := BufA^.Hdr.Extra or sbAppended;
  if Total <= 512 then Cap := 1024
  else
  begin
    Cap := ConcatBufferCap(Total);
    if Cap < 0 then
    begin
      PopRoots(2);
      Exit(VUndefined);
    end;
  end;
  Front := 0;
  if Prepend and ((Marks and sbPrepended) <> 0) then
  begin
    if (Marks and (sbAppended or sbPrependedInPlace)) = sbPrependedInPlace then Front := Cap - Total
    else Front := (Cap - Total) div 2;
    if Front < STRBUF_SLICE_SHIFT then Front := 0;
  end;
  if Prepend then Marks := Marks or sbPrepended;
  Buf := PStrBuf(AllocCell(StrBufCellSize(Cap), ckStrBuf));
  Buf^.Start := Front;
  Buf^.Used := Front + Total;
  Buf^.Hdr.Extra := Marks;
  A := StrOf(RootAt(TempTop - 2));
  B := StrOf(RootAt(TempTop - 1));
  Move(StrChars(A)^, Buf^.Chars[Front], LA * 2);
  Move(StrChars(B)^, Buf^.Chars[Front + LA], LB * 2);
  PushRoot(MkPtr(Buf));
  R := NewBufView(TempTop - 1, Front, Total);
  PopRoots(3);
  Result := MkPtr(R);
end;

{ concatenation of 256+ chars builds a view on a growable buffer with room at either end: appending to a view that
  ends where the buffer's text ends writes in place, and so does prepending to a view that starts where it starts,
  so repeated s += x and s = x + s are amortised linear. Older views keep their text, because nothing between a
  buffer's start and its used length is ever rewritten. }
function ConcatStrings(A, B: PStr): TValue;
var R: PStr; LA, LB, Total, Cap: Integer; Buf: PStrBuf;
begin
  LA := A^.Len; LB := B^.Len;
  if LA = 0 then Exit(MkPtr(B));
  if LB = 0 then Exit(MkPtr(A));
  { each length is at most MAX_STRING_LENGTH, so the sum stays within Integer }
  Total := LA + LB;
  if Total > MAX_STRING_LENGTH then Exit(VHole);
  if Total < 256 then
  begin
    PushRoot(MkPtr(A)); PushRoot(MkPtr(B));
    R := NewString(Total);
    A := StrOf(RootAt(TempTop - 2)); B := StrOf(RootAt(TempTop - 1));
    PopRoots(2);
    Move(StrChars(A)^, StrChars(R)^, LA * 2);
    Move(StrChars(B)^, StrChars(R)[LA], LB * 2);
    Exit(MkPtr(R));
  end;
  { the run of appends: A a view from its buffer's start that ends where the text ends (so the text starts at 0),
    room after it, and B no longer than A (a longer B may prepend in place for less, which ConcatStringsSlow weighs) }
  if ((A^.Hdr.Flags and (cfBuffered or cfSlice)) = cfBuffered) and (LB <= LA) then
  begin
    Buf := StrBufOf(A);
    if (Buf^.Used = LA) and (StrBufCap(Buf) - LA >= LB) then
    begin
      PushRoot(MkPtr(B)); PushRoot(MkPtr(Buf));
      R := PStr(AllocCell(SizeOf(TStr) - SizeOf(WideChar) + SizeOf(Pointer), ckString));
      Buf := PStrBuf(PtrOf(RootAt(TempTop - 1)));
      B := StrOf(RootAt(TempTop - 2));
      PopRoots(2);
      Move(StrChars(B)^, Buf^.Chars[LA], LB * 2);
      Buf^.Used := Total;
      Buf^.Hdr.Extra := Buf^.Hdr.Extra or sbAppended;
      R^.Len := Total;
      R^.Hash := 0;
      R^.Atom := nil;
      R^.Hdr.Flags := R^.Hdr.Flags or cfBuffered;
      PPointer(@R^.Chars[0])^ := Buf;
      { the view may be old (allocated past the nursery limit) while the buffer is young }
      WriteBarrier(@R^.Hdr, MkPtr(Buf));
      Exit(MkPtr(R));
    end;
  end;
  { a one-off: neither operand in a buffer (a flat string, not a slice), so neither end can be written in place. A new
    buffer, as ConcatStringsSlow makes it: an append's capacity and room after the text, and a prepend's mark when A is
    the shorter, so that a second prepend makes room at the front }
  if ((A^.Hdr.Flags or B^.Hdr.Flags) and cfBuffered) = 0 then
  begin
    PushRoot(MkPtr(A)); PushRoot(MkPtr(B));
    if Total <= 512 then Cap := 1024
    else
    begin
      Cap := ConcatBufferCap(Total);
      if Cap < 0 then
      begin
        PopRoots(2);
        Exit(VUndefined);
      end;
    end;
    Buf := PStrBuf(AllocCell(StrBufCellSize(Cap), ckStrBuf));
    Buf^.Start := 0;
    Buf^.Used := Total;
    if LA < LB then Buf^.Hdr.Extra := sbPrepended
    else Buf^.Hdr.Extra := 0;
    A := StrOf(RootAt(TempTop - 2));
    B := StrOf(RootAt(TempTop - 1));
    PopRoots(2);
    Move(StrChars(A)^, Buf^.Chars[0], LA * 2);
    Move(StrChars(B)^, Buf^.Chars[LA], LB * 2);
    PushRoot(MkPtr(Buf));
    R := PStr(AllocCell(SizeOf(TStr) - SizeOf(WideChar) + SizeOf(Pointer), ckString));
    Buf := PStrBuf(PtrOf(RootAt(TempTop - 1)));
    PopRoots(1);
    R^.Len := Total;
    R^.Hash := 0;
    R^.Atom := nil;
    R^.Hdr.Flags := R^.Hdr.Flags or cfBuffered;
    PPointer(@R^.Chars[0])^ := Buf;
    WriteBarrier(@R^.Hdr, MkPtr(Buf));
    Exit(MkPtr(R));
  end;
  Result := ConcatStringsSlow(A, B, LA, LB, Total);
end;

{ the atom of one code unit (out of CopyShortSubString: the UnicodeString temporary would give it an exception
  frame) }
function CharAtom(C: WideChar): PStr; noinline;
begin
  Result := AtomOf(UnicodeString(C));
end;

function PrependChars(Prefix: PWideChar; PrefixLen: Integer; S: PStr; MaxLen: Integer; out Res: TValue): Integer;
var
  Len, Total, Start, UsedStart, NewStart, NewBaseStart: Integer;
  Cap64: Int64;
  Backing, R: PStr;
  FromPrependBuf: Boolean;
begin
  Res := VUndefined;
  if PrefixLen <= 0 then
  begin
    Res := MkPtr(S);
    Exit(PREPEND_OK);
  end;
  Len := S^.Len;
  if Int64(Len) + PrefixLen > MaxLen then Exit(PREPEND_TOO_LONG);
  Total := Len + PrefixLen;

  if Total < PREPEND_SLICE_MIN then
  begin
    PushRoot(MkPtr(S));
    R := NewString(Total);
    S := StrOf(RootAt(TempTop - 1));
    PopRoots(1);
    Move(Prefix^, R^.Chars[0], PrefixLen * SizeOf(WideChar));
    if Len > 0 then Move(StrChars(S)^, R^.Chars[PrefixLen], Len * SizeOf(WideChar));
    Res := MkPtr(R);
    Exit(PREPEND_OK);
  end;

  FromPrependBuf := False;
  if (S^.Hdr.Flags and (cfBuffered or cfSlice)) = (cfBuffered or cfSlice) then
  begin
    Backing := PStr(PPointer(@S^.Chars[0])^);
    { a slice of a flat string, not of a concatenation buffer (whose Hdr.Extra holds other marks) }
    if (Backing^.Hdr.Kind = ckString) and (Backing^.Hdr.Extra = kfPrependBuf) then
    begin
      FromPrependBuf := True;
      Start := PInt32(@S^.Chars[4])^;
      UsedStart := Int32(Backing^.Hash);
      if (Start = UsedStart) and (Start >= PrefixLen) then
      begin
        { Unused prefix space right before S: write Prefix in place while indices >= UsedStart stay immutable. }
        NewStart := Start - PrefixLen;
        Move(Prefix^, Backing^.Chars[NewStart], PrefixLen * SizeOf(WideChar));
        Backing^.Hash := UInt32(NewStart);
        PushRoot(MkPtr(Backing));
        R := NewSliceFromRoot(TempTop - 1, NewStart, Total);
        PopRoots(1);
        Res := MkPtr(R);
        Exit(PREPEND_OK);
      end;
      if (Start >= PrefixLen) and (Start - PrefixLen >= UsedStart) and
         (CompareByte(Backing^.Chars[Start - PrefixLen], Prefix^, PrefixLen * SizeOf(WideChar)) = 0) then
      begin
        { Preceding immutable characters already match Prefix (e.g. repeated sibling binds of the same link). }
        NewStart := Start - PrefixLen;
        PushRoot(MkPtr(Backing));
        R := NewSliceFromRoot(TempTop - 1, NewStart, Total);
        PopRoots(1);
        Res := MkPtr(R);
        Exit(PREPEND_OK);
      end;
    end;
  end;

  if FromPrependBuf or (Total <= PREPEND_INIT_HEADROOM) then
  begin
    Cap64 := Int64(Total) * 2;
    if Cap64 < PREPEND_INIT_HEADROOM then Cap64 := PREPEND_INIT_HEADROOM;
  end
  else
    Cap64 := Int64(Total) + PREPEND_INIT_HEADROOM;
  if Cap64 > MaxLen then Cap64 := Total;

  PushRoot(MkPtr(S));
  if not HeapReserve(StringBytes(Cap64) + StringBytes(6)) then
  begin
    if (Cap64 > Total) and HeapReserve(StringBytes(Total) + StringBytes(6)) then
      Cap64 := Total
    else
    begin
      PopRoots(1);
      Exit(PREPEND_NO_MEMORY);
    end;
  end;

  Backing := NewString(Integer(Cap64));
  Backing^.Hdr.Extra := kfPrependBuf;
  NewBaseStart := Integer(Cap64) - Len;
  NewStart := NewBaseStart - PrefixLen;
  Backing^.Hash := UInt32(NewStart);
  S := StrOf(RootAt(TempTop - 1));
  Move(Prefix^, Backing^.Chars[NewStart], PrefixLen * SizeOf(WideChar));
  if Len > 0 then Move(StrChars(S)^, Backing^.Chars[NewBaseStart], Len * SizeOf(WideChar));

  { If S was a cfSlice into a full prepend backing, redirect S to its identical suffix in the new backing
    so repeated binds of the same link hit the O(1) reuse path instead of reallocating each time. }
  if FromPrependBuf then
  begin
    PPointer(@S^.Chars[0])^ := Backing;
    PInt32(@S^.Chars[4])^ := NewBaseStart;
    WriteBarrier(@S^.Hdr, MkPtr(Backing));
  end;

  PushRoot(MkPtr(Backing));
  R := NewSliceFromRoot(TempTop - 1, NewStart, Total);
  PopRoots(2);
  Res := MkPtr(R);
  Result := PREPEND_OK;
end;

{ ShortSubString's body, inlined into SubString so that a short substring costs it no extra call }
function CopyShortSubString(S: PStr; Start, Len: Integer): TValue; inline;
var R: PStr; C: Integer;
begin
  if Len <= 0 then Exit(MkPtr(AtomOf('')));
  if Len = 1 then
  begin
    C := Ord(StrChars(S)[Start]);
    if C < 256 then
    begin
      if CharAtoms[C] = nil then CharAtoms[C] := CharAtom(WideChar(C));
      Exit(MkPtr(CharAtoms[C]));
    end;
    Exit(MkPtr(CharAtom(StrChars(S)[Start])));
  end;
  PushRoot(MkPtr(S));
  R := NewString(Len);
  S := StrOf(RootAt(TempTop - 1));
  PopRoots(1);
  Move(StrChars(S)[Start], StrChars(R)[0], Len * 2);
  Result := MkPtr(R);
end;

function ShortSubString(S: PStr; Start, Len: Integer): TValue;
begin
  { the whole string (a one-character string read by index, a lone code point iterated): S, as SubString answers }
  if (Start = 0) and (Len = S^.Len) then Exit(MkPtr(S));
  Result := CopyShortSubString(S, Start, Len);
end;

function SubString(S: PStr; Start, Len: Integer; out Res: TValue): Boolean;
var R: PStr;
begin
  Result := True;
  if (Start = 0) and (Len = S^.Len) then
  begin
    Res := MkPtr(S);
    Exit;
  end;
  if Len < SLICE_MIN then
  begin
    Res := CopyShortSubString(S, Start, Len);
    Exit;
  end;
  { a long substring of a flat string or a slice of one: a slice of the flat string (no copy). A slice of a
    concatenation buffer takes the copy below, as a buffered string does, so that a short piece kept does not keep
    the whole buffer alive }
  if ((S^.Hdr.Flags and cfBuffered) = 0) or (((S^.Hdr.Flags and cfSlice) <> 0) and
    (PCell(PPointer(@S^.Chars[0])^)^.Kind <> ckStrBuf)) then
  begin
    if (S^.Hdr.Flags and cfSlice) <> 0 then
    begin
      Inc(Start, PInt32(@S^.Chars[4])^);
      S := PStr(PPointer(@S^.Chars[0])^);
    end;
    PushRoot(MkPtr(S));
    R := NewSliceFromRoot(TempTop - 1, Start, Len);
    PopRoots(1);
    Res := MkPtr(R);
    Exit;
  end;
  { a long substring of a buffered string: a copy as long as the script asked for, reserved before it is made (the
    reservation may collect: S stays rooted) }
  PushRoot(MkPtr(S));
  if not HeapReserve(StringBytes(Len)) then
  begin
    PopRoots(1);
    Res := VUndefined;
    Exit(False);
  end;
  R := NewString(Len);
  S := StrOf(RootAt(TempTop - 1));
  PopRoots(1);
  Move(StrChars(S)[Start], StrChars(R)[0], Len * 2);
  Res := MkPtr(R);
end;

{ ---------------- shapes ---------------- }

type
  PRootShapeEntry = ^TRootShapeEntry;
  TRootShapeEntry = record P: TValue; S: PShape; end;

const
  { a retired shape's prototype (RetireDeadShapes): a special value no script value or prototype equals }
  VRetiredProto = TAG_SPECIAL or $DEAD;
  { a prototype object's Hdr.Extra: its root shape table index + 1 for the first ROOT_DIRECT, ROOT_IN_HASH past them
    (RootHash finds those), 0 for an object that never was a prototype }
  ROOT_DIRECT = 65534;
  ROOT_IN_HASH = 65535;

threadvar
  AllShapes: array of PShape;
  ShapeCount: Integer;
  RootShapes: array of TRootShapeEntry;
  RootShapeCount: Integer;
  { the shapes RetireDeadShapes took out of AllShapes, freed with the heap }
  RetiredShapes: array of PShape;
  RetiredCount: Integer;
  RootHash: array of Integer;
  RootHashMask, RootHashUsed: Integer;
  RootHashStale: Boolean;

threadvar
  { shapes made since HeapInit, and that count and the shapes left at the last major collection }
  ShapesMade, ShapesMadeAtMajor, ShapesLiveAtMajor: Int64;

const
  { shape records and their arrays live outside the collected heap, so old space alone would not start a major
    collection however many dead prototypes' shapes pile up: a minor one also runs a major one once the shapes
    made since the last outnumber those it left, and at least SHAPES_MAJOR_FLOOR (a doubling, as old space's) }
  SHAPES_MAJOR_FLOOR = 65536;

function ShapesDueMajor: Boolean;
var Made, AtMajor, Live: Int64;
begin
  Made := ShapesMade;
  AtMajor := ShapesMadeAtMajor;
  Live := ShapesLiveAtMajor;
  Result := Made - AtMajor > Max(SHAPES_MAJOR_FLOOR, Live);
end;

procedure ShapesNoteMajor;
var N: Integer;
begin
  N := ShapeCount;
  ShapesLiveAtMajor := N;
  ShapesMadeAtMajor := ShapesMade;
end;

threadvar
  { the last version a shape took (TShape.Version) }
  ShapeVersionNext: Cardinal;
  { the dictionary shape made last: its object takes it after an allocation that can collect (a proxy's NewObject,
    AddPropertyTo's overflow growth), so a major collection in between keeps it although no object has it yet }
  FreshDict: PShape;

const
  { a shape record and its entry in AllShapes }
  SHAPE_RECORD_BYTES = SizeOf(TShape) + NATIVE_BLOCK_OVERHEAD + SizeOf(PShape);
  { a dynamic array's header (its reference count and length) and its block }
  DYN_ARRAY_BYTES = 2 * SizeOf(PtrInt) + NATIVE_BLOCK_OVERHEAD;

function DynBytes(Len, ElemSize: SizeInt): Int64; inline;
begin
  if Len = 0 then Result := 0 else Result := Int64(Len) * ElemSize + DYN_ARRAY_BYTES;
end;

{ charges S for what it holds now: its record and the arrays it owns (not Keys and PFlags while its parent lends them) }
procedure ShapeRecharge(S: PShape);
var N: Int64;
begin
  N := SHAPE_RECORD_BYTES + DynBytes(Length(S^.Edges), SizeOf(TShapeEdge)) + DynBytes(Length(S^.EdgeHash), SizeOf(Integer)) +
    DynBytes(Length(S^.HashKeys), SizeOf(PStr)) + DynBytes(Length(S^.HashSlots), SizeOf(Integer)) +
    DynBytes(Length(S^.ProtoChild), SizeOf(TValue) + SizeOf(PShape));
  if not S^.KeysShared then N := N + DynBytes(Length(S^.Keys), SizeOf(PStr)) + DynBytes(Length(S^.PFlags), 1);
  if N <> S^.Charged then
  begin
    HeapNativeCharge(N - S^.Charged, False);
    S^.Charged := N;
  end;
end;

procedure ShapeRecFree(S: PShape); inline;
begin
  HeapNativeCharge(-S^.Charged, False);
  Dispose(S);
end;

function ShapeRetired(S: PShape): Boolean;
begin
  Result := S^.Proto = VRetiredProto;
end;

function NewShape(Parent: PShape; Proto: TValue): PShape;
begin
  if ShapeCount >= Length(AllShapes) then SetLength(AllShapes, ShapeCount * 2 + 1024);
  Inc(ShapesMade);
  New(Result);
  FillChar(Result^, SizeOf(TShape), 0);
  Result^.Proto := Proto;
  Result^.Parent := Parent;
  Result^.HashMask := -1;
  Inc(ShapeVersionNext);
  Result^.Version := ShapeVersionNext;
  AllShapes[ShapeCount] := Result;
  Inc(ShapeCount);
  ShapeRecharge(Result);
end;

{ a dictionary shape: unique to one object and changed in place by adds (see TShape.Version) }
function NewDictShape(Proto: TValue): PShape;
begin
  Result := NewShape(nil, Proto);
  Result^.IsDict := True;
  FreshDict := Result;
end;

function ShapeFork(S: PShape): PShape;
begin
  Result := NewShape(nil, S^.Proto);
  Result^.Count := S^.Count;
  Result^.HasAccessors := S^.HasAccessors;
  Result^.HasIndexKeys := S^.HasIndexKeys;
  if S^.IsDict then
  begin
    { the arrays of an object with many properties are not made twice: a copy could pass the memory limit (#3748). The
      record left behind holds nothing until the next major collection retires it }
    Result^.IsDict := True;
    FreshDict := Result;
    Result^.Keys := S^.Keys;
    Result^.PFlags := S^.PFlags;
    Result^.HashKeys := S^.HashKeys;
    Result^.HashSlots := S^.HashSlots;
    Result^.HashMask := S^.HashMask;
    S^.Keys := nil; S^.PFlags := nil; S^.HashKeys := nil; S^.HashSlots := nil;
    S^.Count := 0; S^.HashMask := -1;
    ShapeRecharge(S);
  end
  else
  begin
    Result^.Keys := Copy(S^.Keys, 0, S^.Count);
    Result^.PFlags := Copy(S^.PFlags, 0, S^.Count);
  end;
  ShapeRecharge(Result);
end;

const
  STRETCH_BITS = 18;   { a stretch of memory is as long as a page (PAGE_SIZE), so parts of two pages at most lie in it }

type
  { the pages with a part in the stretch of memory Number }
  TStretch = record
    Number: PtrUInt;
    Pages: array[0..1] of PPage;
  end;
  PStretch = ^TStretch;

procedure FindStretch(S: PStretch; Number: PtrUInt);
var I, Count: Integer; First: PtrUInt;
begin
  S^.Number := Number;
  S^.Pages[0] := nil;
  S^.Pages[1] := nil;
  Count := 0;
  for I := 0 to PageCount - 1 do
  begin
    First := PtrUInt(Pages[I]^.Base);
    { the stretch the page starts in, or the one it ends in }
    if (First shr STRETCH_BITS = Number) or ((First + PAGE_SIZE - 1) shr STRETCH_BITS = Number) then
    begin
      S^.Pages[Count] := Pages[I];
      Inc(Count);
      if Count = 2 then Exit;
    end;
  end;
end;

function InPage(P: PPage; B: PByte): Boolean; inline;
begin
  Result := (B >= P^.Base) and (B < P^.Bump);
end;

function StartsCell(P: PPage; B: PByte): Boolean; inline;
begin
  Result := (B - P^.Base) mod P^.CellSize = 0;
end;

{ After a collection: no live old cell may point into the nursery or at a freed cell. Phase 'kept' is after a minor
  collection that left cells in the nursery: every old cell and these may point there, but to one of these only.
  GC stress runs this twice for every few kilobytes a program allocates, over every field of every old cell. So a
  field is named by a text only once it is found bad, and the pages around an address are looked up once for all the
  pointers into the same stretch of memory. }
procedure VerifyHeap(const Phase: string);
const
  NO_INDEX = -1;
  STRETCHES = 256;
var I: Integer; P: PPage; Q: PByte; C: PCell; L: PLarge; Barrier, Kept: Boolean;
    Known: array[0..STRETCHES - 1] of TStretch;
  procedure Bad(C: PCell; const Name: string; Index: Integer; const Fault: string; V: QWord);
  var Field: string;
  begin
    Field := Name;
    if Index <> NO_INDEX then Field := Field + '[' + IntToStr(Index) + ']';
    Field := Field + Fault;
    {$PUSH}{$I-}   { the finding is written with I/O checks off: a failed write cannot raise }
    BeginEngineCheckReport;
    Write(ErrOutput, 'heap verify (', Phase, ' minor ', GCMinorCount, ' major ', GCMajorCount, '): cell ',
      IntToHex(PtrUInt(C), 16), ' kind ', C^.Kind, ' flags ', C^.Flags);
    if C^.Kind = ckObject then Write(ErrOutput, ' okind ', PObj(C)^.OKind, ' oflags ', PObj(C)^.OFlags);
    WriteLn(ErrOutput, ' field ', Field, ' = ', IntToHex(V, 16));
    StopOnEngineCheck('heap verification');
    {$POP}
  end;
  { ValidPtr's answer, from the pages in the address's stretch of memory }
  function Valid(B: PByte): Boolean;
  var Number: PtrUInt; S: PStretch; J: Integer;
  begin
    if InNursery(B) then Exit(B < NurseryTop);
    Number := PtrUInt(B) shr STRETCH_BITS;
    S := @Known[Number and (STRETCHES - 1)];
    if S^.Number <> Number then FindStretch(S, Number);
    for J := 0 to High(S^.Pages) do
      if (S^.Pages[J] <> nil) and InPage(S^.Pages[J], B) then Exit(StartsCell(S^.Pages[J], B));
    Result := (PtrUInt(B) and 7) = 0;
  end;
  procedure CheckP(C: PCell; const Name: string; Ptr: Pointer; Index: Integer = NO_INDEX);
  var B: PByte;
  begin
    if Ptr = nil then Exit;
    B := Ptr;
    if InNursery(B) and not Kept then Bad(C, Name, Index, ' (nursery)', PtrUInt(Ptr));
    if Barrier then Exit;
    if not Valid(B) then Bad(C, Name, Index, ' (invalid)', PtrUInt(Ptr));
    if (PCell(Ptr)^.Kind = ckFree) or (PCell(Ptr)^.Kind = ckForward) then Bad(C, Name, Index, ' (freed)', PtrUInt(Ptr));
  end;
  procedure CheckV(C: PCell; const Name: string; V: TValue; Index: Integer = NO_INDEX);
  begin
    if (V shr 48) = TAG_PTR_HI then CheckP(C, Name, Pointer(PtrUInt(V and PTR_MASK)), Index);
  end;
  procedure CheckCell(C: PCell);
  var J: Integer; O: PObj; VA: PValueArray;
  begin
    case C^.Kind of
      ckString:
        if (C^.Flags and cfBuffered) <> 0 then
          CheckP(C, 'strbuf', PPointer(@PStr(C)^.Chars[0])^);
      ckValueArray:
        begin
          VA := PValueArray(C);
          for J := 0 to Integer(VA^.Len) - 1 do CheckV(C, 'data', VA^.Data[J], J);
        end;
      ckUpval: CheckV(C, 'value', PUpval(C)^.Value);
      ckAccessor: begin CheckV(C, 'getter', PAccessor(C)^.Getter); CheckV(C, 'setter', PAccessor(C)^.Setter); end;
      ckObject:
        begin
          O := PObj(C);
          CheckP(C, 'elements', O^.Elements);
          CheckP(C, 'overflow', O^.Overflow);
          CheckV(C, 'aux1', O^.Aux1);
          CheckV(C, 'aux2', O^.Aux2);
          for J := 0 to Min(O^.InlineCap, O^.Shape^.Count) - 1 do CheckV(C, 'slot', O^.Slots[J], J);
        end;
    end;
  end;
begin
  Barrier := Phase = 'barrier';
  Kept := Phase = 'kept';
  for I := 0 to High(Known) do Known[I].Number := High(PtrUInt);   { no address is in that stretch }
  for I := 0 to PageCount - 1 do
  begin
    P := Pages[I];
    Q := P^.Base;
    while Q < P^.Bump do
    begin
      C := PCell(Q);
      if (C^.Kind <> ckFree) and (C^.Kind <> ckForward) and
         (not Barrier or ((C^.Flags and cfRemembered) = 0)) then CheckCell(C);
      Inc(Q, P^.CellSize);
    end;
  end;
  L := LargeList;
  while L <> nil do
  begin
    if not Barrier or ((L^.Cell^.Flags and cfRemembered) = 0) then CheckCell(L^.Cell);
    L := L^.Next;
  end;
  if not Kept then Exit;
  Q := NurseryStart;
  while Q < NurseryTop do
  begin
    if PCell(Q)^.Kind <> ckFree then CheckCell(PCell(Q));
    Inc(Q, PCell(Q)^.Size);
  end;
end;

procedure VerifyShapesAfterMinor;
var I: Integer;
begin

  for I := 0 to ShapeCount - 1 do
    if ((AllShapes[I]^.Proto shr 48) = TAG_PTR_HI) and InNursery(PtrOf(AllShapes[I]^.Proto)) then
    begin
      {$PUSH}{$I-}   { the finding is written with I/O checks off: a failed write cannot raise }
      BeginEngineCheckReport;
      WriteLn(ErrOutput, 'after minor ', GCMinorCount, ': shape ', I, ' still points into the nursery: ', IntToHex(AllShapes[I]^.Proto, 16));
      StopOnEngineCheck('shape verification');
      {$POP}
    end;
end;

function ValidPtr(P: Pointer): Boolean;
var I: Integer; B: PByte;
begin
  B := P;
  if InNursery(B) then Exit(B < NurseryTop);
  for I := 0 to PageCount - 1 do
    if InPage(Pages[I], B) then Exit(StartsCell(Pages[I], B));
  Result := (PtrUInt(P) and 7) = 0;   { permanent or large: at least aligned }
end;

{ a root's pointer: into the nursery, where a cell starts in its used part (NurseryStartAt); elsewhere, ValidPtr's }
procedure CheckRoot(const V: TValue; const Where: string; I: Integer);
var P: PByte; OK: Boolean;
begin
  if (V shr 48) <> TAG_PTR_HI then Exit;
  P := PByte(PtrUInt(V and PTR_MASK));
  if InNursery(P) then OK := NurseryStartAt(P) else OK := ValidPtr(P);
  if not OK then
  begin
    {$PUSH}{$I-}   { the finding is written with I/O checks off: a failed write cannot raise }
    BeginEngineCheckReport;
    Write(ErrOutput, 'bad pointer ', IntToHex(V, 16), ' at ', Where, ' ', I, ' minor ', GCMinorCount, ' major ', GCMajorCount,
      ' nursery ', IntToHex(PtrUInt(NurseryStart), 16));
    if InNursery(P) then Write(ErrOutput, ', a stale nursery pointer: no cell starts there');
    WriteLn(ErrOutput);
    StopOnEngineCheck('root pointer');
    {$POP}
  end;
end;

procedure ScanShapesForGC;
var I, J: Integer; V: TValue;
begin
  for I := 0 to ShapeCount - 1 do
  begin
    if AllShapes[I]^.Proto = TAG_PTR then
    begin
      {$PUSH}{$I-}   { the finding is written with I/O checks off: a failed write cannot raise }
      BeginEngineCheckReport;
      WriteLn(ErrOutput, 'shape ', I, ' of ', ShapeCount, ' has a nil prototype; count ', AllShapes[I]^.Count,
        ' minor ', GCMinorCount, ' inminor ', InMinor);
      StopOnEngineCheck('shape prototype');
      {$POP}
    end;
    if GCVerify then
    begin
      CheckRoot(AllShapes[I]^.Proto, 'shape', I);
      V := AllShapes[I]^.Proto;
      if ((V shr 48) = TAG_PTR_HI) and ((PCell(PtrOf(V))^.Kind > 40) or (PCell(PtrOf(V))^.Size = 0) or
         (PCell(PtrOf(V))^.Size > 1 shl 30)) then
      begin
        {$PUSH}{$I-}   { the finding is written with I/O checks off: a failed write cannot raise }
        BeginEngineCheckReport;
        Write(ErrOutput, 'shape ', I, ' of ', ShapeCount, ' (dict ', AllShapes[I]^.IsDict, ', count ', AllShapes[I]^.Count,
          ') has a bad prototype ', IntToHex(V, 16), ' kind ', PCell(PtrOf(V))^.Kind, ' minor ', GCMinorCount, '; keys:');
        for J := 0 to AllShapes[I]^.Count - 1 do Write(ErrOutput, ' ', StrToUnicode(AllShapes[I]^.Keys[J]));
        WriteLn(ErrOutput);
        StopOnEngineCheck('shape prototype');
        {$POP}
      end;
    end;
    { a minor collection keeps every shape's prototype (it moves the young ones); a major one marks a prototype
      only through the objects whose shapes name it (ScanCell), and RetireDeadShapes lets the rest go }
    if InMinor then GCVisit(AllShapes[I]^.Proto);
  end;
  for I := 0 to RootShapeCount - 1 do
  begin
    V := RootShapes[I].P;
    if GCVerify then CheckRoot(V, 'rootshape', I);
    if InMinor then
    begin
      GCVisit(V);
      if (V <> RootShapes[I].P) and (I >= ROOT_DIRECT) then RootHashStale := True;
    end;
    RootShapes[I].P := V;
  end;
end;

{ room for one more retired shape; False when the system has no memory for it }
function KeepRetiredShape: Boolean; noinline;
begin
  Result := True;
  if RetiredCount < Length(RetiredShapes) then Exit;
  try
    SetLength(RetiredShapes, RetiredCount * 2 + 64);
  except
    on EOutOfMemory do Result := False;
  end;
end;

{ after a major collection's marking: the shapes whose prototype nothing reaches are retired. No live object has
  one (its scan would have marked the prototype) and none can get one again: ShapeAdd keeps a shape's prototype,
  and the caches that make objects of a remembered shape (a constructor template's CtorRootShape) first compare its
  prototype with the one asked for. Its prototype becomes VRetiredProto, which no value equals, so a comparison
  with it fails instead of reading the freed prototype. The root shape table drops the dead prototypes' entries
  and renumbers the survivors' indices (Hdr.Extra). Then GCShapeSweepHook clears what still names the retired
  shapes, and their records are freed, except those machine code compares with (pinned). }
procedure RetireDeadShapes;
var I, N, Dead: Integer; S: PShape; P: TValue; Unsafe: Boolean;
begin
  N := 0;
  for I := 0 to ShapeCount - 1 do
  begin
    S := AllShapes[I];
    P := S^.Proto;
    { its prototype died, or it is a dictionary no live object has: its object died, or moved on to another shape }
    if (((P shr 48) = TAG_PTR_HI) and ((PCell(PtrOf(P))^.Flags and (cfMark or cfPermanent)) = 0)) or
       (S^.IsDict and (S^.LiveMajor < GCMajorCount) and (S <> FreshDict)) or
       { retired before, with no memory to list it }
       (P = VRetiredProto) then
      S^.Proto := VRetiredProto
    else
    begin
      { the retired ones gather behind the live ones, whose order stays }
      AllShapes[I] := AllShapes[N];
      AllShapes[N] := S;
      Inc(N);
    end;
  end;
  Dead := ShapeCount;
  ShapeCount := N;
  N := 0;
  Unsafe := False;
  for I := 0 to RootShapeCount - 1 do
  begin
    P := RootShapes[I].P;
    if RootShapes[I].S^.Proto = VRetiredProto then Continue;
    RootShapes[N] := RootShapes[I];
    if IsObject(P) then
    begin
      if N < ROOT_DIRECT then ObjOf(P)^.Hdr.Extra := N + 1 else ObjOf(P)^.Hdr.Extra := ROOT_IN_HASH;
      if ObjOf(P)^.OKind = okProxy then Unsafe := True;
    end;
    Inc(N);
  end;
  RootShapeCount := N;
  RootHashStale := True;
  { NewRootShape's rule again: a proxy prototype's [[Set]] is its handler's. No add transition was cached while it
    was set; the bump fails one whose fill began before this collection (it compares the epoch it read first) }
  if AddICUnsafe and not Unsafe then
  begin
    AddICUnsafe := False;
    Inc(ProtoEpoch);
  end;
  if Dead = ShapeCount then Exit;
  { what still names the newly retired shapes forgets them; then their records are freed, except those machine code
    holds (pinned), which keep only what their prototype's comparison reads }
  if Assigned(GCShapeSweepHook) then GCShapeSweepHook;
  for I := ShapeCount to Dead - 1 do
  begin
    S := AllShapes[I];
    if S^.Pinned then
    begin
      S^.Count := 0; S^.Keys := nil; S^.PFlags := nil;
      S^.EdgeCount := 0; S^.Edges := nil; S^.EdgeHash := nil;
      S^.HashKeys := nil; S^.HashSlots := nil; S^.HashMask := -1;
      S^.ProtoChild := nil;
      ShapeRecharge(S);
      if KeepRetiredShape then
      begin
        RetiredShapes[RetiredCount] := S;
        Inc(RetiredCount);
      end
      else
      begin
        { it waits for the next major collection among the live ones: I is no smaller than their count }
        AllShapes[ShapeCount] := S;
        Inc(ShapeCount);
      end;
    end
    else
      ShapeRecFree(S);
  end;
end;

{ the root shape table's entries past the first ROOT_DIRECT, and those of primitive prototypes, by prototype: open
  addressing over RootHash (entries' indices + 1, 0 free). A minor collection that moves one of those prototypes,
  and a major one that compacts the table, leave it stale; the next lookup rebuilds it }
function RootHashSlot(P: TValue): Integer; inline;
begin
  Result := Integer(((P xor (P shr 32)) * QWord($9E3779B97F4A7C15)) shr 40) and RootHashMask;
end;

function RootHashed(I: Integer): Boolean; inline;
begin
  Result := (I >= ROOT_DIRECT) or not IsObject(RootShapes[I].P);
end;

procedure RootHashPut(I: Integer);
var J: Integer;
begin
  J := RootHashSlot(RootShapes[I].P);
  while RootHash[J] <> 0 do J := (J + 1) and RootHashMask;
  RootHash[J] := I + 1;
  Inc(RootHashUsed);
end;

procedure RootHashRebuild(Extra: Integer); noinline;
var I, N, Need: Integer;
begin
  Need := Extra;
  for I := 0 to RootShapeCount - 1 do
    if RootHashed(I) then Inc(Need);
  N := 64;
  while N < Need * 2 do N := N * 2;
  RootHash := nil;
  SetLength(RootHash, N);   { zeroed }
  RootHashMask := N - 1;
  RootHashUsed := 0;
  RootHashStale := False;
  for I := 0 to RootShapeCount - 1 do
    if RootHashed(I) then RootHashPut(I);
end;

function RootHashFind(P: TValue): Integer;
var J, K: Integer;
begin
  if RootHashStale or (RootHash = nil) then RootHashRebuild(1);
  J := RootHashSlot(P);
  while True do
  begin
    K := RootHash[J];
    if K = 0 then Exit(-1);
    if RootShapes[K - 1].P = P then Exit(K - 1);
    J := (J + 1) and RootHashMask;
  end;
end;

{ cold: a prototype's first root shape (and the verifier's report) out of RootShapeFor's frame }
function NewRootShape(Proto: TValue): PShape; noinline;
var I: Integer;
begin
  if GCVerify and ((Proto shr 48) = TAG_PTR_HI) and not NurseryCellOK(Proto) then
  begin
    WriteLn(ErrOutput, 'RootShapeFor: a stale prototype ', IntToHex(Proto, 16));
    PInteger(nil)^ := 0;   { stop here under a debugger }
  end;
  if RootShapeCount >= Length(RootShapes) then SetLength(RootShapes, RootShapeCount * 2 + 256);
  Result := NewShape(nil, Proto);
  I := RootShapeCount;
  RootShapes[I].P := Proto;
  RootShapes[I].S := Result;
  Inc(RootShapeCount);
  if IsObject(Proto) then
    if I < ROOT_DIRECT then ObjOf(Proto)^.Hdr.Extra := I + 1 else ObjOf(Proto)^.Hdr.Extra := ROOT_IN_HASH;
  if RootHashed(I) and not RootHashStale and (RootHash <> nil) then
  begin
    if (RootHashUsed + 1) * 2 > Length(RootHash) then RootHashRebuild(0)
    else RootHashPut(I);
  end;
  if IsObject(Proto) and not AddICUnsafe and (ObjOf(Proto)^.OKind = okProxy) then
  begin
    AddICUnsafe := True;
    ProtoChanged;
  end;
end;

threadvar
  LastPrimProto: TValue;
  LastPrimShape: PShape;

function RootShapeFor(Proto: TValue): PShape;
var I: Integer; E: Word; R: PRootShapeEntry;
begin
  { an object's entry is at its Hdr.Extra - 1 (through a raw pointer: see ShapeLookup), or in RootHash; an object
    with Extra 0 was never a prototype }
  R := Pointer(RootShapes);
  if IsObject(Proto) then
  begin
    E := ObjOf(Proto)^.Hdr.Extra;
    if E = 0 then Exit(NewRootShape(Proto));
    if E <> ROOT_IN_HASH then
    begin
      I := E - 1;
      if (I < RootShapeCount) and (R[I].P = Proto) then Exit(R[I].S);
      { not where its index says (never expected): the table itself }
      for I := 0 to RootShapeCount - 1 do
        if R[I].P = Proto then Exit(R[I].S);
      Exit(NewRootShape(Proto));
    end;
  end
  else
  begin
    { null (Object.create(null), a class extending null) and the other primitives: the last one asked for }
    if (Proto = LastPrimProto) and (LastPrimShape <> nil) then Exit(LastPrimShape);
  end;
  I := RootHashFind(Proto);
  if I >= 0 then
  begin
    if not IsObject(Proto) then begin LastPrimProto := Proto; LastPrimShape := RootShapes[I].S; end;
    Exit(RootShapes[I].S);
  end;
  Result := NewRootShape(Proto);
  if not IsObject(Proto) then begin LastPrimProto := Proto; LastPrimShape := Result; end;
end;

{ the names and flags that a full shape of Count keys grows to }
function ShapeKeysCap(Count: Integer): Integer; inline;
begin
  Result := Count * 2 + 4;
end;

{ the hash of a shape of Count keys }
function ShapeHashCap(Count: Integer): Integer;
begin
  Result := 16;
  while Result < Count * 2 do Result := Result * 2;
end;

{ gives S room for the hash of Count keys. S has none until BuildHash fills it, also when the memory is refused }
procedure MakeHashRoom(S: PShape; Count: Integer);
var N: Integer;
begin
  S^.HashMask := -1;
  N := ShapeHashCap(Count);
  { a SetLength to the length it has asks for memory too }
  if Length(S^.HashKeys) <> N then SetLength(S^.HashKeys, N);
  if Length(S^.HashSlots) <> N then SetLength(S^.HashSlots, N);
end;

procedure BuildHash(S: PShape); noinline;   { cold: inlined, its dynamic arrays put an exception frame on every ShapeLookup }
var N, I, J: Integer;
begin
  MakeHashRoom(S, S^.Count);
  N := Length(S^.HashKeys);
  for I := 0 to N - 1 do S^.HashKeys[I] := nil;
  S^.HashMask := N - 1;
  for I := 0 to S^.Count - 1 do
  begin
    J := Integer(S^.Keys[I]^.Hash) and S^.HashMask;
    while S^.HashKeys[J] <> nil do J := (J + 1) and S^.HashMask;
    S^.HashKeys[J] := S^.Keys[I];
    S^.HashSlots[J] := I;
  end;
  ShapeRecharge(S);
end;

function HasBuiltinSlot(O: PObj): Boolean;
var I: Integer; KP: ^PStr;
begin
  { a raw pointer into the keys, as ShapeLookup reads them }
  KP := Pointer(O^.Shape^.Keys);
  for I := 0 to O^.Shape^.Count - 1 do
    if (KP[I]^.Hdr.Extra and kfBuiltinSlot) <> 0 then Exit(True);
  Result := False;
end;

function ShapeLookup(S: PShape; Key: PStr): Integer;
var I, J, M: Integer; KP: ^PStr;
begin
  { raw pointers into the arrays: at -O4 FPC otherwise hoists S^.Keys into a reference-counted temporary, an
    exception frame and two RTL calls per lookup }
  if S^.Count <= 8 then
  begin
    KP := Pointer(S^.Keys);
    for I := S^.Count - 1 downto 0 do
      if KP[I] = Key then Exit(I);
    Exit(-1);
  end;
  if S^.HashMask < 0 then
  begin
    { without a hash, HashMask counts down the lookups: a shape looked up only a few times (a prototype's shapes
      while its methods are defined one by one) is scanned, not hashed }
    if (S^.HashMask > -4) and (S^.Count <= 64) then
    begin
      Dec(S^.HashMask);
      KP := Pointer(S^.Keys);
      for I := S^.Count - 1 downto 0 do
        if KP[I] = Key then Exit(I);
      Exit(-1);
    end;
    BuildHash(S);
  end;
  KP := Pointer(S^.HashKeys);
  M := S^.HashMask;
  J := Integer(Key^.Hash) and M;
  while True do
  begin
    if KP[J] = Key then Exit(PInteger(Pointer(S^.HashSlots))[J]);
    if KP[J] = nil then Exit(-1);
    J := (J + 1) and M;
  end;
end;

function EdgeSlot(Key: PStr; Flags: Byte): Integer; inline;
begin
  Result := Integer(Key^.Hash xor (UInt32(Flags) * 2654435761));
end;

{ the places for edges once Count fill the list of them }
function EdgesCap(Count: Integer): Integer; inline;
begin
  Result := Count * 2 + 2;
end;

{ the places in the hash made for Count edges }
function EdgeHashCap(Count: Integer): Integer;
begin
  Result := 32;
  while Result < Count * 4 do Result := Result * 2;
end;

const
  { below this many edges neither their list nor their hash grows by NURSERY_MIN_ROOM }
  EDGES_ASK = 2048;

{ whether there is room for what one more edge makes S's list of edges and their hash grow by, for a shape of EDGES_ASK
  edges or more. A growth smaller than NURSERY_MIN_ROOM always fits }
function EdgeFits(S: PShape): Boolean; noinline;
var Need: Int64;
begin
  Need := 0;
  if S^.EdgeCount >= Length(S^.Edges) then Need := Int64(EdgesCap(S^.EdgeCount) - S^.EdgeCount) * SizeOf(TShapeEdge);
  if Length(S^.EdgeHash) < (S^.EdgeCount + 1) * 2 then
    Inc(Need, Int64(EdgeHashCap(S^.EdgeCount + 1) - Length(S^.EdgeHash)) * SizeOf(Integer));
  Result := (Need < NURSERY_MIN_ROOM) or HeapHasRoom(Need);
end;

{ index edge E, the one after S's last, in S's edge hash, making the table again when it fills past half. The caller
  counts the edge in only after it: the memory for the table can be refused }
procedure EdgeIndexAdd(S: PShape; E: Integer);
var N, I, J: Integer; Grown: array of Integer;
begin
  if Length(S^.EdgeHash) < (E + 1) * 2 then
  begin
    N := EdgeHashCap(E + 1);
    Grown := nil;
    SetLength(Grown, N);   { zeroed }
    S^.EdgeHash := Grown;
    S^.EdgeMask := N - 1;
    for I := 0 to E do
    begin
      if S^.Edges[I].Key^.Hash = 0 then StrHash(S^.Edges[I].Key);
      J := EdgeSlot(S^.Edges[I].Key, S^.Edges[I].Flags) and S^.EdgeMask;
      while S^.EdgeHash[J] <> 0 do J := (J + 1) and S^.EdgeMask;
      S^.EdgeHash[J] := I + 1;
    end;
    Exit;
  end;
  if S^.Edges[E].Key^.Hash = 0 then StrHash(S^.Edges[E].Key);
  J := EdgeSlot(S^.Edges[E].Key, S^.Edges[E].Flags) and S^.EdgeMask;
  while S^.EdgeHash[J] <> 0 do J := (J + 1) and S^.EdgeMask;
  S^.EdgeHash[J] := E + 1;
end;

{ gives S's arrays, and the hash of a dictionary, room for one more key. S stays as it is when the memory is refused }
procedure MakeKeyRoom(S: PShape);
begin
  if S^.Count >= Length(S^.Keys) then
  begin
    { a lent array is copied by the growth (its parent still holds it): S's own from now on. The flags grow first: the
      length of Keys tells whether both have room }
    SetLength(S^.PFlags, ShapeKeysCap(S^.Count));
    SetLength(S^.Keys, ShapeKeysCap(S^.Count));
    S^.KeysShared := False;
  end;
  if S^.IsDict and ((S^.HashMask < 0) or ((S^.Count + 1) * 2 > S^.HashMask + 1)) then MakeHashRoom(S, S^.Count + 1);
end;

{ a new transition, or a dictionary's in-place add: out of ShapeAdd's frame (its Copy calls need one). Every array grows
  before what it is for changes, and S learns of the new shape last: a refused allocation leaves S as it was }
function ShapeAddSlow(S: PShape; Key: PStr; Flags: Byte): PShape; noinline;
var I, J, E: Integer; N: PShape; MakeDict: Boolean; Idx64: Int64;
begin
  { very wide objects get a private dictionary shape, so they stop minting shared shapes }
  MakeDict := (S^.Count >= WIDE_SHAPE_KEYS) and not S^.IsDict;
  if not S^.IsDict and not MakeDict then
    for I := 0 to S^.EdgeCount - 1 do
      if (S^.Edges[I].Key = Key) and (S^.Edges[I].Flags = Flags) then Exit(S^.Edges[I].Child);
  if S^.IsDict then
  begin
    N := S;
    { a key added in place can shadow a prototype's: caches that passed this object check it }
    Inc(ShapeVersionNext);
    N^.Version := ShapeVersionNext;
  end
  else
  begin
    { Nothing can refuse a property its shape, and an edge is only how the next object with it finds the shape again.
      While the larger list or hash does not fit under the memory limit, the object gets a dictionary, which goes when
      the object does: a shape without an edge would stay as long as its prototype, one for each object (ADR 0454) }
    if (S^.EdgeCount >= EDGES_ASK) and not EdgeFits(S) then MakeDict := True;
    N := NewShape(S, S^.Proto);
    N^.Count := S^.Count;
    if not MakeDict and not S^.KeysLent then
    begin
      N^.Keys := S^.Keys;
      N^.PFlags := S^.PFlags;
      S^.KeysLent := True;
      N^.KeysShared := True;
    end
    else
    begin
      N^.Keys := Copy(S^.Keys, 0, S^.Count);
      N^.PFlags := Copy(S^.PFlags, 0, S^.Count);
    end;
    N^.HasAccessors := S^.HasAccessors;
    N^.HasIndexKeys := S^.HasIndexKeys;
    N^.DeleteDepth := S^.DeleteDepth;
    if MakeDict then
    begin
      N^.IsDict := True;   { unregistered: no other object can reach it }
      FreshDict := N;
    end;
  end;
  MakeKeyRoom(N);
  if (S <> N) and not MakeDict then
  begin
    E := S^.EdgeCount;
    if E >= Length(S^.Edges) then SetLength(S^.Edges, EdgesCap(E));
    S^.Edges[E].Key := Key;
    S^.Edges[E].Flags := Flags;
    S^.Edges[E].Child := N;
    if E >= 8 then EdgeIndexAdd(S, E);
    Inc(S^.EdgeCount);
  end;
  N^.Keys[N^.Count] := Key;
  N^.PFlags[N^.Count] := Flags;
  Inc(N^.Count);
  if (Flags and pfAccessor) <> 0 then N^.HasAccessors := True;
  if (Key^.Hdr.Extra = 0) and IndexFromString(Key, Idx64) then N^.HasIndexKeys := True;
  if N^.IsDict and (N^.HashMask >= 0) then
  begin
    { in-place dictionary: insert into the existing table }
    if Key^.Hash = 0 then StrHash(Key);
    J := Integer(Key^.Hash) and N^.HashMask;
    while N^.HashKeys[J] <> nil do J := (J + 1) and N^.HashMask;
    N^.HashKeys[J] := Key;
    N^.HashSlots[J] := N^.Count - 1;
  end
  { at once, while the room that WidePropertyReserved found is there: a name made before the next look-up can take it }
  else if N^.IsDict then BuildHash(N)
  else N^.HashMask := -1;
  ShapeRecharge(N);
  if S <> N then ShapeRecharge(S);
  Result := N;
end;

function ShapeAdd(S: PShape; Key: PStr; Flags: Byte): PShape;
var I, J: Integer; E: ^TShapeEdge; H: PInteger;
begin
  if not S^.IsDict and (S^.Count < WIDE_SHAPE_KEYS) then
  begin
    E := Pointer(S^.Edges);
    if (S^.EdgeCount > 8) and (Key^.Hash <> 0) then
    begin
      H := Pointer(S^.EdgeHash);
      J := EdgeSlot(Key, Flags) and S^.EdgeMask;
      while H[J] <> 0 do
      begin
        I := H[J] - 1;
        if (E[I].Key = Key) and (E[I].Flags = Flags) then Exit(E[I].Child);
        J := (J + 1) and S^.EdgeMask;
      end;
    end
    else
      for I := 0 to S^.EdgeCount - 1 do
        if (E[I].Key = Key) and (E[I].Flags = Flags) then Exit(E[I].Child);
  end;
  Result := ShapeAddSlow(S, Key, Flags);
end;

{ S's existing transition for Key with Flags, or nil: ShapeAdd's lookup, making nothing }
function ShapeFindEdge(S: PShape; Key: PStr; Flags: Byte): PShape;
var I, J: Integer; E: ^TShapeEdge; H: PInteger;
begin
  Result := nil;
  E := Pointer(S^.Edges);
  if (S^.EdgeCount > 8) and (Key^.Hash <> 0) then
  begin
    H := Pointer(S^.EdgeHash);
    J := EdgeSlot(Key, Flags) and S^.EdgeMask;
    while H[J] <> 0 do
    begin
      I := H[J] - 1;
      if (E[I].Key = Key) and (E[I].Flags = Flags) then Exit(E[I].Child);
      J := (J + 1) and S^.EdgeMask;
    end;
  end
  else
    for I := 0 to S^.EdgeCount - 1 do
      if (E[I].Key = Key) and (E[I].Flags = Flags) then Exit(E[I].Child);
end;

{ ---------------- objects ---------------- }

{ N values from P undefined: four stores a step, then the rest (an indexed loop costs six instructions a value) }
procedure FillUndefined(P: PValue; N: Integer); inline;
var E: PValue;
begin
  E := P + N;
  while P + 4 <= E do
  begin
    P[0] := VUndefined; P[1] := VUndefined; P[2] := VUndefined; P[3] := VUndefined;
    Inc(P, 4);
  end;
  while P < E do
  begin
    P^ := VUndefined;
    Inc(P);
  end;
end;

procedure InitObject(O: PObj; Shape: PShape; InlineCap: Integer; OKind: Byte); inline;
begin
  if CountObjects then Inc(ObjectsMade);
  O^.Shape := Shape;
  O^.Elements := nil;
  O^.Overflow := nil;
  O^.Native := nil;
  O^.Aux1 := VUndefined;
  O^.Aux2 := VUndefined;
  O^.InlineCap := InlineCap;
  O^.OKind := OKind;
  O^.OFlags := 0;
  O^.Pad := 0;
  FillUndefined(@O^.Slots[0], InlineCap);
end;

function NewObject(Shape: PShape; InlineCap: Integer; OKind: Byte): PObj;
begin
  if (OKind = okPlain) and (InlineCap < PLAIN_MIN_CAP) then InlineCap := PLAIN_MIN_CAP;
  Result := PObj(AllocCell(SizeOf(TObj) - SizeOf(TValue) + InlineCap * SizeOf(TValue), ckObject));
  InitObject(Result, Shape, InlineCap, OKind);
end;

function NewObjectNoGC(Shape: PShape; InlineCap: Integer; OKind: Byte): PObj;
var Size: SizeInt; C: PCell;
begin
  if (OKind = okPlain) and (InlineCap < PLAIN_MIN_CAP) then InlineCap := PLAIN_MIN_CAP;
  Size := (SizeOf(TObj) - SizeOf(TValue) + InlineCap * SizeOf(TValue) + 7) and not 7;
  if NurseryTop + Size <= NurseryLimit then
  begin
    C := PCell(NurseryTop);
    Inc(NurseryTop, Size);
    C^.Size := Size;
    C^.Kind := ckObject;
    C^.Flags := 0;
    C^.Extra := 0;
  end
  else
  begin
    { (remembered as AllocCell's old-born cells are: what fills it may be young) }
    C := AllocOld(Size, ckObject);
    Remember(C);
    NurseryFitDown;
    Inc(GCAllocatedBytes, C^.Size);
    if HeapUsedBytes > GCPeakBytes then GCPeakBytes := HeapUsedBytes;
  end;
  Result := PObj(C);
  InitObject(Result, Shape, InlineCap, OKind);
end;

function NewPlainObject(Proto: TValue; InlineCap: Integer): PObj;
begin
  Result := NewObject(RootShapeFor(Proto), InlineCap, okPlain);
end;

function NewValueArray(Cap: Integer): PValueArray;
begin
  if Cap < 1 then Cap := 1;
  Result := PValueArray(AllocCell(SizeOf(TValueArray) - SizeOf(TValue) + Cap * SizeOf(TValue), ckValueArray));
  Result^.Cap := Cap;
  Result^.Len := 0;
  FillUndefined(@Result^.Data[0], Cap);
end;

{ a closure's two cells bumped from the nursery together (nil when they do not fit, or allocation is counted or
  stressed): its upvalue array of NP values (Len NP, the values the caller's to store; none for NP 0) and its
  function object of three inline slots (undefined), as NewValueArray and NewObject make them }
function NewClosurePair(Shape: PShape; NP: Integer; out Ups: PValueArray): PObj;
var SzU, Sz: SizeInt; P: PByte;
begin
  Ups := nil;
  Result := nil;
  if NP > 0 then SzU := (SizeOf(TValueArray) - SizeOf(TValue) + NP * SizeOf(TValue) + 7) and not 7 else SzU := 0;
  Sz := (SizeOf(TObj) - SizeOf(TValue) + 3 * SizeOf(TValue) + 7) and not 7;
  if GCStress or CountObjects or (NurseryTop + SzU + Sz > NurseryLimit) then Exit;
  P := NurseryTop;
  Inc(NurseryTop, SzU + Sz);
  if NP > 0 then
  begin
    Ups := PValueArray(P);
    Ups^.Hdr.Size := SzU;
    Ups^.Hdr.Kind := ckValueArray;
    Ups^.Hdr.Flags := 0;
    Ups^.Hdr.Extra := 0;
    Ups^.Cap := NP;
    Ups^.Len := NP;
    Inc(P, SzU);
  end;
  Result := PObj(P);
  Result^.Hdr.Size := Sz;
  Result^.Hdr.Kind := ckObject;
  Result^.Hdr.Flags := 0;
  Result^.Hdr.Extra := 0;
  Result^.Shape := Shape;
  Result^.Elements := nil;
  Result^.Overflow := nil;
  Result^.Native := nil;
  Result^.Aux1 := VUndefined;
  Result^.Aux2 := VUndefined;
  Result^.InlineCap := 3;
  Result^.OKind := okFunction;
  Result^.OFlags := 0;
  Result^.Pad := 0;
  Result^.Slots[0] := VUndefined;
  Result^.Slots[1] := VUndefined;
  PValue(PByte(@Result^.Slots[0]) + 2 * SizeOf(TValue))^ := VUndefined;
end;

{ a generator's two cells bumped from the nursery together (nil when they do not fit, would start old, or allocation
  is counted or stressed): its state array of Cap values (Len 0), the first Fill undefined and the rest for the
  caller to write before it raises Len past them, then right after it (at its Hdr.Size) its generator object (no
  inline slots, of okGenerator), as NewObject makes one }
function NewGeneratorPair(Shape: PShape; Cap, Fill: Integer): PValueArray;
var SzE, Sz: SizeInt; P: PByte; V, W: PValue; U: TValue; G: PObj;
begin
  Result := nil;
  if Cap < 1 then Cap := 1;
  SzE := (SizeOf(TValueArray) - SizeOf(TValue) + Cap * SizeOf(TValue) + 7) and not 7;
  Sz := (SizeOf(TObj) - SizeOf(TValue) + 7) and not 7;
  if GCStress or CountObjects or (SzE > (NurseryLimit - NurseryStart) div 16) or
     (NurseryTop + SzE + Sz > NurseryLimit) then Exit;
  P := NurseryTop;
  Inc(NurseryTop, SzE + Sz);
  Result := PValueArray(P);
  Result^.Hdr.Size := SzE;
  Result^.Hdr.Kind := ckValueArray;
  Result^.Hdr.Flags := 0;
  Result^.Hdr.Extra := 0;
  Result^.Cap := Cap;
  Result^.Len := 0;
  V := @Result^.Data[0];
  W := V + Fill;
  U := VUndefined;
  while V + 8 <= W do
  begin
    V[0] := U; V[1] := U; V[2] := U; V[3] := U; V[4] := U; V[5] := U; V[6] := U; V[7] := U;
    Inc(V, 8);
  end;
  while V < W do
  begin
    V^ := U;
    Inc(V);
  end;
  G := PObj(P + SzE);
  G^.Hdr.Size := Sz;
  G^.Hdr.Kind := ckObject;
  G^.Hdr.Flags := 0;
  G^.Hdr.Extra := 0;
  G^.Shape := Shape;
  G^.Elements := nil;
  G^.Overflow := nil;
  G^.Native := nil;
  G^.Aux1 := VUndefined;
  G^.Aux2 := VUndefined;
  G^.InlineCap := 0;
  G^.OKind := okGenerator;
  G^.OFlags := 0;
  G^.Pad := 0;
end;

function NewArray(Len: Integer; Cap: Integer): PObj;
var E: PValueArray; I: Integer;
begin
  if Cap < Len then Cap := Len;
  E := NewValueArray(Cap);
  PushRoot(MkPtr(E));
  Result := NewObject(EmptyShapeForArray, 0, okArray);
  E := PValueArray(PtrOf(RootAt(TempTop - 1)));
  PopRoots(1);
  E^.Len := Len;
  for I := 0 to Len - 1 do E^.Data[I] := VHole;
  Result^.Elements := E;
  WriteBarrier(@Result^.Hdr, MkPtr(E));
end;

function NewModCells(N: Integer): PObj;
var E: PValueArray;
begin
  E := NewValueArray(N);
  E^.Len := N;
  PushRoot(MkPtr(E));
  Result := NewObject(RootShapeFor(VNull), 0, okModCells);
  Result^.OFlags := 8;   { not extensible }
  Result^.Aux1 := RootAt(TempTop - 1);
  PopRoots(1);
  WriteBarrier(@Result^.Hdr, Result^.Aux1);
end;

function ModCellsOf(O: PObj): PValueArray;
begin
  Result := PValueArray(PtrOf(O^.Aux1));
end;

function NewUpval: PUpval;
begin
  Result := PUpval(AllocCell(SizeOf(TUpval), ckUpval));
  Result^.Value := VUndefined;
  Result^.StackIndex := -1;
  Result^.NextOpen := nil;
end;

function NewAccessor(Getter, Setter: TValue): PAccessor;
begin
  PushRoot(Getter); PushRoot(Setter);
  Result := PAccessor(AllocCell(SizeOf(TAccessor), ckAccessor));
  Result^.Getter := RootAt(TempTop - 2);
  Result^.Setter := RootAt(TempTop - 1);
  PopRoots(2);
end;

procedure ValueArrayStore(VA: PValueArray; I: Integer; V: TValue); inline;
begin
  VA^.Data[I] := V;
  WriteBarrier(@VA^.Hdr, V);
end;

function KindFlags(O: PObj): Byte; inline;
begin
  Result := O^.OFlags and not ofObjectBits;
end;

procedure SetKindFlags(O: PObj; Code: Byte); inline;
begin
  O^.OFlags := (O^.OFlags and ofObjectBits) or Code;
end;

function IsNoFailure(V: TValue): Boolean;
begin
  Result := IsObject(V) and (ObjOf(V)^.OKind = okError) and (ObjOf(V)^.OFlags and ofNoFailure <> 0);
end;

function GetSlot(O: PObj; I: Integer): TValue; inline;
begin
  if I < O^.InlineCap then Result := O^.Slots[I]
  else Result := O^.Overflow^.Data[I - O^.InlineCap];
end;

procedure SetSlot(O: PObj; I: Integer; V: TValue); inline;
begin
  if I < O^.InlineCap then
  begin
    O^.Slots[I] := V;
    WriteBarrier(@O^.Hdr, V);
  end
  else
    ValueArrayStore(O^.Overflow, I - O^.InlineCap, V);
end;

function GetOwnSlot(O: PObj; Key: PStr): Integer; inline;
begin
  Result := ShapeLookup(O^.Shape, Key);
end;

function GrowValueCap(Cap, Need, Least: Integer): Integer; forward;

{ gives the object rooted at TempTop - 2 an overflow array with room for its value I; may collect }
procedure GrowOverflow(I: Integer); noinline;
var NewCap: Integer; O: PObj; NO: PValueArray;
begin
  O := ObjOf(RootAt(TempTop - 2));
  if O^.Overflow = nil then NewCap := 4 else NewCap := GrowValueCap(O^.Overflow^.Cap, I + 1, 4);
  NO := NewValueArray(NewCap);
  O := ObjOf(RootAt(TempTop - 2));
  if O^.Overflow <> nil then
    Move(O^.Overflow^.Data[0], NO^.Data[0], O^.Overflow^.Len * SizeOf(TValue));
  if O^.Overflow <> nil then NO^.Len := O^.Overflow^.Len else NO^.Len := 0;
  O^.Overflow := NO;
  WriteBarrier(@O^.Hdr, MkPtr(NO));
  if (NO^.Hdr.Flags and cfOld) <> 0 then Remember(@NO^.Hdr);
end;

{ adds a property that is known to be absent; may allocate (overflow growth) }
function AddProperty(O: PObj; Key: PStr; V: TValue; Flags: Byte): Integer;
var I: Integer;
begin
  if ((Flags and (pfAccessor or pfWritable)) <> pfWritable) and (O^.Hdr.Extra <> 0) then ProtoChanged;
  if O^.Shape^.IsDict then
  begin
    { a dictionary takes the key in place: its value has room first, as the memory for the room can be refused }
    I := O^.Shape^.Count - O^.InlineCap;
    if (I >= 0) and ((O^.Overflow = nil) or (I >= Integer(O^.Overflow^.Cap))) then
    begin
      { the shape's room before it: the collection that the value's can start sees all that the property adds }
      MakeKeyRoom(O^.Shape);
      ShapeRecharge(O^.Shape);
      PushRoot(MkPtr(O)); PushRoot(V);
      GrowOverflow(I);
      O := ObjOf(RootAt(TempTop - 2)); V := RootAt(TempTop - 1);
      PopRoots(2);
    end;
  end;
  Result := AddPropertyTo(O, ShapeAdd(O^.Shape, Key, Flags), V);
end;

const
  SHAPE_KEY_BYTES = SizeOf(PStr) + SizeOf(Byte);
  SHAPE_HASH_BYTES = SizeOf(PStr) + SizeOf(Integer);

{ the bytes that one more property of a wide object makes its overflow slots and its shape grow by, 0 mostly }
function WidePropertyGrowth(O: PObj): Int64;
var S: PShape; Need: Int64; I, Cap: Integer;
begin
  S := O^.Shape;
  I := S^.Count - O^.InlineCap;
  if S^.IsDict and (S^.Count < Length(S^.Keys)) and ((S^.Count + 1) * 2 <= Length(S^.HashKeys)) and
     ((I < 0) or (O^.Overflow = nil) or (I < Integer(O^.Overflow^.Cap))) then Exit(0);
  Need := 0;
  if (I >= 0) and (O^.Overflow <> nil) and (I >= Integer(O^.Overflow^.Cap)) then
    Need := ValueArrayBytes(GrowValueCap(O^.Overflow^.Cap, I + 1, 4));
  { the names and flags: a dictionary's in place, a first one's copied }
  if S^.IsDict then Cap := Length(S^.Keys) else Cap := 0;
  if S^.Count >= Cap then Inc(Need, Int64(ShapeKeysCap(S^.Count) - Cap) * SHAPE_KEY_BYTES);
  { the hash, made anew }
  if S^.IsDict then Cap := Length(S^.HashKeys) else Cap := 0;
  if (S^.Count + 1) * 2 > Cap then Inc(Need, Int64(ShapeHashCap(S^.Count + 1) - Cap) * SHAPE_HASH_BYTES);
  Result := Need;
end;

function PropertyGrows(O: PObj): Boolean; inline;
begin
  Result := (O^.Shape^.Count >= WIDE_SHAPE_KEYS) and (WidePropertyGrowth(O) <> 0);
end;

function WidePropertyReserved(O: PObj; Key: PStr): Boolean;
var Need: Int64;
begin
  Need := WidePropertyGrowth(O);
  Result := (Need = 0) or (ShapeLookup(O^.Shape, Key) >= 0) or HeapReserve(Need);
end;

function WideShapeBytes(Count: Integer): Int64;
var Cap: Integer;
begin
  Cap := ShapeKeysCap(WIDE_SHAPE_KEYS);
  while Cap < Count do Cap := ShapeKeysCap(Cap);
  Result := SHAPE_RECORD_BYTES + Int64(Cap) * SHAPE_KEY_BYTES + Int64(ShapeHashCap(Count)) * SHAPE_HASH_BYTES;
end;

function IndexNameBytes(Count: Integer): Int64;
var I: Integer; Digits: TIntDigits;
begin
  Result := 0;
  for I := 0 to Count - 1 do
    if IntAtomIfExists(I) = nil then
      Inc(Result, AtomTextSize(Length(Digits) - IntDigits(I, Digits)) + NATIVE_BLOCK_OVERHEAD);
end;

function AddPropertyTo(O: PObj; NewShape: PShape; V: TValue): Integer;
var Idx, I: Integer;
begin
  Idx := NewShape^.Count - 1;
  if Idx >= O^.InlineCap then
  begin
    I := Idx - O^.InlineCap;
    if (O^.Overflow = nil) or (I >= Integer(O^.Overflow^.Cap)) then
    begin
      PushRoot(MkPtr(O)); PushRoot(V);
      GrowOverflow(I);
      O := ObjOf(RootAt(TempTop - 2)); V := RootAt(TempTop - 1);
      PopRoots(2);
    end;
    if Integer(O^.Overflow^.Len) <= I then O^.Overflow^.Len := I + 1;
  end;
  O^.Shape := NewShape;
  SetSlot(O, Idx, V);
  Result := Idx;
end;

const
  { the deletes in an object's line that may add shapes to its prototype's transition tree (see DeleteProperty) }
  DELETE_REBUILDS_MAX = 4;

{ 10.1.10.1 OrdinaryDelete step 3.a: removes Key's slot, keeping the other keys in their order (10.1.11.1
  OrdinaryOwnPropertyKeys lists string keys in creation order). An extensible object on the transition tree goes to the shape
  without Key there: the keys before Key are its ancestor's, and the keys after it follow that ancestor's
  transitions. Deleting the last key added is its parent, and similar objects that lose the same key share the same
  shape. Transition shapes live as long as their prototype, so only DELETE_REBUILDS_MAX deletes in an object's line
  (DeleteDepth) may add shapes for the keys after the deleted one: rebuilding them on every delete made deletes grow
  memory quadratically, outside the heap (#2297). Otherwise the object becomes a dictionary, or, when it is one
  already, leaves it under a new identity (inline caches holding the old one must miss, its slots having moved) that
  takes over the old one's arrays: one shape record per delete, retired by the next major collection }
procedure DeleteProperty(O: PObj; Key: PStr);
var Idx, I, J, Last: Integer; Old, N, A, P: PShape;
begin
  Idx := ShapeLookup(O^.Shape, Key);
  if Idx < 0 then Exit;
  Old := O^.Shape;
  Last := Old^.Count - 1;
  { a non-extensible object stays off the tree shapes extensible objects share: a cached add transition from one of
    them would extend it }
  if not Old^.IsDict and ((O^.OFlags and 8) = 0) then
  begin
    { the ancestor with the keys before Key: up the parent chain, while each parent is the shape one key shorter }
    A := Old;
    while (A <> nil) and (A^.Count > Idx) do
    begin
      P := A^.Parent;
      if (P = nil) or P^.IsDict or (P^.Count <> A^.Count - 1) or (P^.Proto <> Old^.Proto) then A := nil
      else A := P;
    end;
    if A <> nil then
    begin
      { the keys after Key along existing transitions; from the first one missing, each needs a new shape }
      I := Idx + 1;
      while I <= Last do
      begin
        P := ShapeFindEdge(A, Old^.Keys[I], Old^.PFlags[I]);
        if P = nil then Break;
        A := P;
        Inc(I);
      end;
      if (I > Last) or (Old^.DeleteDepth < DELETE_REBUILDS_MAX) then
      begin
        while I <= Last do
        begin
          A := ShapeAdd(A, Old^.Keys[I], Old^.PFlags[I]);
          A^.DeleteDepth := Old^.DeleteDepth + 1;
          Inc(I);
        end;
        for I := Idx to Last - 1 do SetSlot(O, I, GetSlot(O, I + 1));
        SetSlot(O, Last, VUndefined);
        O^.Shape := A;
        Exit;
      end;
    end;
  end;
  if Old^.IsDict then
  begin
    N := ShapeFork(Old);
    for I := Idx to Last - 1 do
    begin
      N^.Keys[I] := N^.Keys[I + 1];
      N^.PFlags[I] := N^.PFlags[I + 1];
    end;
    N^.Keys[Last] := nil;
  end
  else
  begin
    N := NewDictShape(Old^.Proto);
    N^.HasAccessors := Old^.HasAccessors;
    N^.HasIndexKeys := Old^.HasIndexKeys;
    SetLength(N^.Keys, Last);
    SetLength(N^.PFlags, Last);
    J := 0;
    for I := 0 to Last do
      if I <> Idx then
      begin
        N^.Keys[J] := Old^.Keys[I];
        N^.PFlags[J] := Old^.PFlags[I];
        Inc(J);
      end;
    N^.HashMask := -1;
  end;
  N^.Count := Last;
  if N^.HashMask >= 0 then
  begin
    { the slots after Idx moved down one: the table is filled again in place }
    for I := 0 to N^.HashMask do N^.HashKeys[I] := nil;
    for I := 0 to Last - 1 do
    begin
      J := Integer(N^.Keys[I]^.Hash) and N^.HashMask;
      while N^.HashKeys[J] <> nil do J := (J + 1) and N^.HashMask;
      N^.HashKeys[J] := N^.Keys[I];
      N^.HashSlots[J] := I;
    end;
  end;
  ShapeRecharge(N);
  for I := Idx to Last - 1 do SetSlot(O, I, GetSlot(O, I + 1));
  SetSlot(O, Last, VUndefined);
  O^.Shape := N;
end;

{ same keys in the same order, one key's attributes changed }
procedure ChangeFlags(O: PObj; Key: PStr; Flags: Byte);
var Idx, I: Integer; Old, N: PShape;
begin
  if ((Flags and (pfAccessor or pfWritable)) <> pfWritable) and (O^.Hdr.Extra <> 0) then ProtoChanged;
  Idx := ShapeLookup(O^.Shape, Key);
  if Idx < 0 then Exit;
  Old := O^.Shape;
  if Old^.IsDict then
  begin
    { a new identity, so inline caches holding the old dictionary shape miss }
    N := ShapeFork(Old);
    N^.PFlags[Idx] := Flags;
    N^.HasAccessors := N^.HasAccessors or ((Flags and pfAccessor) <> 0);
    O^.Shape := N;
    Exit;
  end;
  { the same keys in the same slots: the object takes the shape once all of it is there }
  N := RootShapeFor(Old^.Proto);
  for I := 0 to Old^.Count - 1 do
    if I = Idx then N := ShapeAdd(N, Old^.Keys[I], Flags)
    else N := ShapeAdd(N, Old^.Keys[I], Old^.PFlags[I]);
  O^.Shape := N;
end;

procedure ProtoChanged;
begin
  Inc(ProtoEpoch);
  if Assigned(ProtoChangeHook) then ProtoChangeHook;
end;

function ProtoOf(O: PObj): TValue; inline;
begin
  Result := O^.Shape^.Proto;
end;

procedure SetProto(O: PObj; P: TValue);
var Old, N: PShape; I: Integer;
begin
  Old := O^.Shape;
  if Old^.Proto = P then Exit;
  if O^.Hdr.Extra <> 0 then
  begin
    ProtoChanged;
    TAWatchedChanged(O);
  end;
  N := RootShapeFor(P);
  if Old^.IsDict and (Old^.Count >= WIDE_SHAPE_KEYS) then
  begin
    { it stays a dictionary, its arrays not made twice }
    N := ShapeFork(Old);
    N^.Proto := P;
  end
  else for I := 0 to Old^.Count - 1 do N := ShapeAdd(N, Old^.Keys[I], Old^.PFlags[I]);
  O^.Shape := N;
end;

function ArrayLen(A: PObj): Integer; inline;
begin
  Result := A^.Elements^.Len;
end;

function ArrayLength(A: PObj): Int64; inline;
begin
  if (A^.OFlags and ofBigLen) <> 0 then Result := Trunc(DoubleOf(A^.Aux2))
  else Result := A^.Elements^.Len;
end;

{ 10.4.2.4 steps 17-18 for the indices kept in the shape (the elements are configurable): deletes those at or
  past NewLen from the last; Result the length left, one past a non-configurable index that stopped it }
function ArrayDropShapeIndices(P: PObj; NewLen: Int64): Int64;
var Idxs: array of Int64; N, I, J, Gap, S: Integer; Idx, T: Int64;
begin
  Result := NewLen;
  if not P^.Shape^.HasIndexKeys then Exit;
  N := 0;
  SetLength(Idxs, P^.Shape^.Count);
  for I := 0 to P^.Shape^.Count - 1 do
    if (P^.Shape^.Keys[I]^.Hdr.Extra = 0) and IndexFromString(P^.Shape^.Keys[I], Idx) and (Idx >= NewLen) then
    begin
      Idxs[N] := Idx;
      Inc(N);
    end;
  { descending (a shell sort) }
  Gap := N div 2;
  while Gap > 0 do
  begin
    for I := Gap to N - 1 do
    begin
      T := Idxs[I];
      J := I;
      while (J >= Gap) and (Idxs[J - Gap] < T) do
      begin
        Idxs[J] := Idxs[J - Gap];
        Dec(J, Gap);
      end;
      Idxs[J] := T;
    end;
    Gap := Gap div 2;
  end;
  for I := 0 to N - 1 do
  begin
    S := ShapeLookup(P^.Shape, IntAtom(Idxs[I]));
    if S < 0 then Continue;
    if (P^.Shape^.PFlags[S] and pfConfigurable) = 0 then Exit(Idxs[I] + 1);
    DeleteProperty(P, IntAtom(Idxs[I]));
  end;
end;

procedure ArraySetLengthAny(A: PObj; NewLen: Int64);
begin
  if NewLen <= A^.Elements^.Len then
  begin
    ArraySetLength(A, NewLen);
    if (A^.OFlags and ofBigLen) <> 0 then
    begin
      A^.OFlags := A^.OFlags and not ofBigLen;
      A^.Aux2 := VUndefined;
    end;
  end
  else if ((A^.OFlags and ofBigLen) = 0) and (NewLen <= ArrayDenseMax) then
    ArraySetLength(A, NewLen)
  else ArraySetLengthSparse(A, NewLen);
end;

procedure ArraySetLengthSparse(A: PObj; NewLen: Int64);
begin
  { every write to the array takes the checked path (Goccia.ObjModel ofElemGuard) }
  A^.OFlags := A^.OFlags or ofBigLen or 64;
  A^.Aux2 := MkDouble(NewLen);
end;

{ a value array's next capacity past Cap that holds Need: twice Cap, or, when that would not fit under HeapCeiling,
  Need and a sixteenth more, so the last growth before the limit does not allocate twice what is used. Never less:
  growth stays geometric (one that grew by a single slot would copy the whole array, and collect, at every add). The
  growth of an array a script grows by an index, a push, a splice, an unshift, a spread or a longer length is reserved
  before it is made (Goccia.VM's EnsureElementsCapChecked and ArrayPushChecked); a list whose owner cannot fail, such as
  a pending promise's reactions, grows by small segments instead (Goccia.ValueChain) }
function GrowValueCap(Cap, Need, Least: Integer): Integer;
var Snug: Int64;
begin
  Result := Cap * 2;
  if Result < Need then Result := Need;
  if Result < Least then Result := Least;
  if (HeapCeiling <= 0) or HeapHasRoom(ValueArrayBytes(Result)) then Exit;
  Snug := Int64(Need) + Max(Need div 16, Least);
  if Snug < Result then Result := Snug;
end;

{ A's elements moved into a new value array of NewCap slots }
procedure GrowElementsTo(A: PObj; NewCap: Integer);
var E, NE: PValueArray;
begin
  PushRoot(MkPtr(A));
  NE := NewValueArray(NewCap);
  A := ObjOf(RootAt(TempTop - 1));
  PopRoots(1);
  E := A^.Elements;
  Move(E^.Data[0], NE^.Data[0], E^.Len * SizeOf(TValue));
  NE^.Len := E^.Len;
  A^.Elements := NE;
  WriteBarrier(@A^.Hdr, MkPtr(NE));
  if (NE^.Hdr.Flags and cfOld) <> 0 then Remember(@NE^.Hdr);
end;

procedure EnsureElementsCap(A: PObj; Need: Integer);
var E: PValueArray;
begin
  E := A^.Elements;
  if Need <= Integer(E^.Cap) then Exit;
  GrowElementsTo(A, GrowValueCap(Integer(E^.Cap), Need, 8));
end;

function EnsureElementsCapReserved(A: PObj; Need: Integer): Boolean;
var E: PValueArray; NewCap: Integer; Size: Int64;
begin
  E := A^.Elements;
  if Need <= Integer(E^.Cap) then Exit(True);
  NewCap := GrowValueCap(Integer(E^.Cap), Need, 8);
  Size := SizeOf(TValueArray) - SizeOf(TValue) + Int64(NewCap) * SizeOf(TValue);
  if StartsYoung(Size) then
  begin
    { HeapReserveCell's own test, without the call: a small array's growth costs what an unreserved one does }
    GrowElementsTo(A, NewCap);
    Exit(True);
  end;
  PushRoot(MkPtr(A));
  Result := HeapReserveCell(Size);
  if Result then GrowElementsTo(ObjOf(RootAt(TempTop - 1)), NewCap);
  PopRoots(1);
end;

procedure ArraySetLength(A: PObj; NewLen: Integer);
var E: PValueArray; I: Integer;
begin
  if NewLen > Integer(A^.Elements^.Cap) then
  begin
    PushRoot(MkPtr(A));
    EnsureElementsCap(A, NewLen);
    A := ObjOf(RootAt(TempTop - 1));
    PopRoots(1);
  end;
  E := A^.Elements;
  for I := E^.Len to NewLen - 1 do E^.Data[I] := VHole;
  for I := NewLen to Integer(E^.Len) - 1 do E^.Data[I] := VUndefined;
  E^.Len := NewLen;
end;

procedure ArrayPush(A: PObj; V: TValue);
var E: PValueArray;
begin
  E := A^.Elements;
  if E^.Len >= E^.Cap then
  begin
    PushRoot(MkPtr(A)); PushRoot(V);
    EnsureElementsCap(A, E^.Len + 1);
    A := ObjOf(RootAt(TempTop - 2)); V := RootAt(TempTop - 1);
    PopRoots(2);
    E := A^.Elements;
  end;
  E^.Data[E^.Len] := V;
  WriteBarrier(@E^.Hdr, V);
  Inc(E^.Len);
end;

function ArrayPushReserved(A: PObj; V: TValue): Boolean;
var E: PValueArray;
begin
  E := A^.Elements;
  if E^.Len >= E^.Cap then
  begin
    PushRoot(MkPtr(A)); PushRoot(V);
    if not EnsureElementsCapReserved(A, E^.Len + 1) then
    begin
      PopRoots(2);
      Exit(False);
    end;
    A := ObjOf(RootAt(TempTop - 2)); V := RootAt(TempTop - 1);
    PopRoots(2);
    E := A^.Elements;
  end;
  E^.Data[E^.Len] := V;
  WriteBarrier(@E^.Hdr, V);
  Inc(E^.Len);
  Result := True;
end;

{ ---------------- conversions ---------------- }

function NumberToStr(D: Double): TValue;
begin
  Result := StrFromUnicode(Goccia.NumericText.NumberToString(D));
end;

{ cold: the RTL string of the conversion stays out of PrimitiveToNumber's frame }
function StringToNumberV(V: TValue): Double; noinline;
var S: PStr;
begin
  S := StrOf(V);
  if not Goccia.NumericText.TryStringToNumberChars(StrChars(S), S^.Len, @InterruptPending, Result) then
    Result := NaN;
end;

function PrimitiveToNumber(V: TValue): Double;
begin
  if V < DOUBLE_LIMIT then Exit(PDouble(@V)^);
  if (V shr 48) = TAG_INT_HI then Exit(Int32(UInt32(V)));
  case V of
    VUndefined: Result := NaN;
    VNull, VFalse: Result := 0;
    VTrue: Result := 1;
  else
    if IsString(V) then Result := StringToNumberV(V)
    else Result := NaN;
  end;
end;

function ToBool(V: TValue): Boolean; inline;
begin
  if (V shr 48) = TAG_INT_HI then Exit(UInt32(V) <> 0);
  if V < DOUBLE_LIMIT then Exit((PDouble(@V)^ <> 0) and (V <> CANON_NAN));
  if V = VTrue then Exit(True);
  if (V shr 48) = TAG_SPECIAL_HI then Exit(False);
  if IsString(V) then Exit(StrOf(V)^.Len > 0);
  if PCell(PtrOf(V))^.Kind = 9 then Exit(PInt32(PByte(PtrOf(V)) + 8)^ <> 0);
  Result := (PCell(PtrOf(V))^.Flags and cfEmulatesUndefined) = 0;
end;

function TypeOfStr(V: TValue): UnicodeString;
begin
  if IsNumber(V) then Exit('number');
  case V of
    VUndefined, VHole: Exit('undefined');
    VNull: Exit('object');
    VTrue, VFalse: Exit('boolean');
  end;
  case PCell(PtrOf(V))^.Kind of
    ckString: Result := 'string';
    ckSymbol: Result := 'symbol';
    9: Result := 'bigint';
    ckObject:
      if (PCell(PtrOf(V))^.Flags and cfEmulatesUndefined) <> 0 then Result := 'undefined'
      else if IsCallable(V) then Result := 'function' else Result := 'object';
  else Result := 'undefined';
  end;
end;

function IndexFromString(S: PStr; out Idx: Int64): Boolean;
var I: Integer; C: Integer;
begin
  Result := False;
  if (S^.Len = 0) or (S^.Len > 10) then Exit;
  if S^.Hdr.Extra <> 0 then Exit;   { a symbol, private or internal key: its text is only a description }
  if (StrChars(S)[0] = '0') and (S^.Len > 1) then Exit;
  Idx := 0;
  for I := 0 to S^.Len - 1 do
  begin
    C := Ord(StrChars(S)[I]) - 48;
    if (C < 0) or (C > 9) then Exit;
    Idx := Idx * 10 + C;
  end;
  Result := Idx < 4294967295;
end;

function IndexFromValue(V: TValue; out Idx: Int64): Boolean; inline;
var D: Double;
begin
  if (V shr 48) = TAG_INT_HI then
  begin
    Idx := Int32(UInt32(V));
    Exit(Idx >= 0);
  end;
  if V < DOUBLE_LIMIT then
  begin
    D := PDouble(@V)^;
    if (D >= 0) and (D < 4294967295.0) and IsWhole(D) then begin Idx := Trunc(D); Exit(True); end;
    Exit(False);
  end;
  if IsString(V) then Exit(IndexFromString(StrOf(V), Idx));
  Result := False;
end;

procedure HeapDone;
var I: Integer; L, Nx: PLarge; Ints: PIntAtoms;
begin
  for I := 0 to PageCount - 1 do begin FreeMem(Pages[I]^.Held); FreeMem(Pages[I]^.Base); Dispose(Pages[I]); end;
  Pages := nil; PageCount := 0; HeldMarked := False;
  L := LargeList;
  while L <> nil do begin Nx := L^.Next; FreeMem(L^.Cell); Dispose(L); L := Nx; end;
  LargeList := nil;
  for I := 0 to High(CurPage) do CurPage[I] := nil;
  for I := 0 to High(FreeLists) do FreeLists[I] := nil;
  if NurseryStart <> nil then FreeMem(NurseryStart);
  NurseryStart := nil; NurseryTop := nil; NurseryLimit := nil; NurseryEnd := nil;
  for I := 0 to High(AtomTable) do if AtomTable[I] <> nil then FreeMem(AtomTable[I]);
  AtomTable := nil; AtomCount := 0; AtomMask := 0;
  FillChar(CharAtoms, SizeOf(CharAtoms), 0);
  FreeCells(KeyAtoms);
  FreeCells(PermanentCells);
  for I := 0 to ShapeCount - 1 do ShapeRecFree(AllShapes[I]);
  AllShapes := nil; ShapeCount := 0;
  for I := 0 to RetiredCount - 1 do ShapeRecFree(RetiredShapes[I]);
  RetiredShapes := nil; RetiredCount := 0;
  ShapesMade := 0; ShapesMadeAtMajor := 0; ShapesLiveAtMajor := 0;
  if MegaICTab <> nil then FreeMem(MegaICTab);
  MegaICTab := nil;
  RootShapes := nil; RootShapeCount := 0;
  RootHash := nil; RootHashMask := 0; RootHashUsed := 0; RootHashStale := False;
  { RootShapeFor's cache of the last primitive prototype's shape, freed with the others above: the thread's next
    engine would take it for its null prototype's }
  LastPrimProto := 0; LastPrimShape := nil;
  UsingKey0 := nil; UsingKey1 := nil; UsingKey2 := nil;
  { IntAtom's atoms of 0..1023, freed with the atom table above }
  Ints := SmallIntAtoms;
  if Ints <> nil then Dispose(Ints);
  SmallIntAtoms := nil;
  GrayStack := nil; GrayTop := 0; RememberedList := nil; RememberedTop := 0; ScanOldNext := False;
  EphKeys := nil; EphKeyTop := 0; EphKeysLost := False;
  NurseryStarts := nil; NurseryStartsMapped := False;
  {$IFDEF CPUWASM}
  if TempRoots <> nil then FreeMem(TempRoots);
  TempCap := 0;
  {$ELSE}
  {$IFDEF GOCCIA_COMMIT_STEPS}
  if TempRoots <> nil then Dec(TempRoots);
  {$ENDIF}
  OSFree(TempRoots, TEMP_ROOTS_MAX * SizeOf(TValue));
  {$ENDIF}
  TempRoots := nil;
  {$IFNDEF GOCCIA_COMMIT_STEPS}
  TempTop := 0;
  {$ENDIF}
  GCOldBytes := 0; GCOldBytesAtMajor := 0; GCPromotedBytes := 0; GCMinorCount := 0; GCMajorCount := 0;
  GCAllocatedBytes := 0; GCPeakBytes := 0;
  KeptForHost.Clear;
  { the atoms, symbols and shapes charged were freed above }
  StructBytes := 0; PermBytes := 0; ChargeCheckAt := 0; ChargePending := False; FreshDict := nil;
end;


{ the managed threadvars of this unit, released when the thread ends (Goccia.ThreadCleanupRegistry): FPC does not
  finalize a threadvar, and every engine thread leaves its strings, arrays and objects behind otherwise }
procedure GocciaCoreThreadvarCleanup;
begin
  CurProfile := Default(TLangProfile);
  TimeZoneOverride := '';
  LocaleOverride := '';
  Pages := nil;
  GrayStack := nil;
  EphKeys := nil;
  RememberedList := nil;
  NurseryStarts := nil;
  AtomTable := nil;
  AllShapes := nil;
  RootShapes := nil;
  RetiredShapes := nil;
  RootHash := nil;
end;

initialization
  {$I Goccia.Core.ThreadState.inc}
  InitCriticalSection(GCFinalizeHooksLock);
  RegisterThreadvarCleanup(@GocciaCoreThreadvarCleanup);

finalization
  DoneCriticalSection(GCFinalizeHooksLock);
end.
