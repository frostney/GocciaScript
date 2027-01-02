unit Goccia.VM;
{ Interpreter: one dispatch loop without Pascal exception handling, frames on one value stack,
  Lua-style open upvalues, monomorphic inline caches. }
{$mode delphiunicode}{$H+}
{$I Goccia.Checks.inc}
{$MINFPCONSTPREC 64}
{$POINTERMATH ON}
{$GOTO ON}
{$INLINE ON}
{$Q-}{$R-}

interface

uses
  {$IFDEF UNIX}BaseUnix, {$ENDIF}SysUtils, Math, Goccia.BigInteger, Goccia.Core, Goccia.Instructions, Goccia.InstructionBudget, Goccia.BigIntV, Goccia.Typed,
  Goccia.NativeStackBounds, Goccia.TextEncoding;

const
  { the frames a thread holds: 200,000 nested calls below the entry's frame (GocciaScript's deepest --max-stack)
    and the three a run keeps besides them (SetMaxFrames) }
  FRAME_MAX = 200003;
  { the frames past FRAME_MAX that deferred set-up code (RunSetup, Goccia.LazySetup) may take: a script reaches at
    most FRAME_MAX, so a first use at its deepest still finds the room the set-up takes at the engine's start }
  SETUP_FRAMES = 1024;
  FRAME_CAP = FRAME_MAX + SETUP_FRAMES;
  {$IFDEF CPUWASM}
  { on WebAssembly, Frames is a fixed-address chunk table so startup allocates one 1024-frame chunk (~48 KB)
    instead of zero-filling all FRAME_MAX (~9.6 MB), while PFrame pointers never move when chunks are added }
  FRAME_CHUNK_BITS = 10;
  FRAME_CHUNK_SIZE = 1 shl FRAME_CHUNK_BITS;
  FRAME_CHUNK_MASK = FRAME_CHUNK_SIZE - 1;
  FRAME_CHUNK_COUNT = (FRAME_CAP + FRAME_CHUNK_SIZE - 1) div FRAME_CHUNK_SIZE;
  {$ENDIF}
  { the longest list of arguments an array-like makes (apply, Reflect.apply / construct), as GocciaScript's }
  MAX_ARGUMENTS_LIST_LENGTH = 1048576;
  okAsyncGen = 26;  { an async generator: Aux1 closure, Aux2 state, as okGenerator }
  STACK_MAX = 4 * 1024 * 1024;
  { TFrame.Argc: the arguments' number, and the mark GCClearDead sets once a collection cleared the frame's dead
    registers }
  FRAME_ARGC = $3FFFFFFF;
  FRAME_CLEARED = $40000000;
  { the registers past STACK_MAX that deferred set-up code may take (StackLimit), as SETUP_FRAMES }
  SETUP_SLOTS = 65536;
  STACK_CAP = STACK_MAX + SETUP_SLOTS;
  {$IFDEF GOCCIA_COMMIT_STEPS}
  { the registers and the frames that OSCommit makes usable at a time }
  STACK_STEP = 128 * 1024;
  FRAME_STEP = 4096;
  { the registers that can be used past the ones a check has found room for: native code and a frame's fill write a few
    of them without a check of their own }
  STACK_SPARE = SETUP_SLOTS;
  { the registers, frames and temp roots that ReserveSetupStacks makes usable: the engine's own builds and realms take
    at most about 400, 5 and 20, and a script that is not deep has this much room in the first steps }
  SETUP_ROOM_SLOTS = 8192;
  SETUP_ROOM = 1024;
  {$ENDIF}
  INTRINSIC_CLASS = $80000000;   { TObj.Pad of a function: a built-in class (MarkIntrinsicClass) }

const
  sfReadOnly = 0;          { a read-only data property or an exotic key the object refuses }
  sfNotExtensible = 1;     { a new key on a non-extensible object }
  sfGetterOnly = 2;        { an accessor without a setter }
  sfProxyTrap = 3;         { a proxy's trap answered false }
  sfReadOnlyLength = 4;    { a new index past an array's read-only length }
  sfProtoImmutable = 5;    { Object.prototype's prototype }
  sfProtoNotExtensible = 6;
  sfProtoCycle = 7;
  sfProtoProxyTrap = 8;
  sfProxyDefine = 9;       { a proxy receiver's defineProperty trap answered false }
  sfDeleteStopped = 10;    { a length shrink stopped by a non-configurable element (SetFailIndex) }
  sfPrimitiveBase = 11;    { a write to a property of a primitive, which has nowhere to keep it }

type
  PFrame = ^TFrame;
  TFrame = record
    Closure: TValue;
    NewTarget: TValue;
    Tpl: PFuncTemplate;
    Base: Integer;
    PC: Integer;
    RetIdx: Integer;
    { the number of arguments (FRAME_ARGC), and FRAME_CLEARED. Every push writes it whole, which unmarks the slot:
      GCClearDead relies on that }
    Argc: Integer;
    Kind: Byte;          { 0 call, 1 construct (object result or this), 2 discard result }
    { FastLoop's entries counted toward JitHot in this call while its template was not tried, the PC of the last
      entry and the frame's template (JitEntryTpl): never reset, a stale record from an earlier call of the same
      template in the slot is told from this call by its later PC, or costs one count at most }
    JitEntries: Word;
    JitEntryPC: Integer;
    { the optimizing tier's inlined frames in this frame's code while an embedded instruction of theirs runs: their
      descriptor (nil otherwise; InlinedFrameCount) }
    Inl: Pointer;
    JitEntryTpl: PFuncTemplate;
  end;

  THandler = record
    Frame: Integer;
    PC: Integer;
    ExcIdx: Integer;
    Kind: Integer;   { 0 catch; 1 finally or iterator cleanup, which a generator's return completion runs too }
  end;

var
  HostRootScanner: procedure = nil;   { visits host-held roots (the embedding layer's handles) }
  { Goccia.Builtins' Math natives the optimizing tier computes inline: sqrt, floor, ceil, abs, trunc, max, min }
  OptMathFns: array[0..6] of Pointer;
  { Goccia.Builtins' String.prototype.charCodeAt: the baseline JIT's call stub reads a code unit inline for it }
  JitCharCodeAtFn: Pointer = nil;
  { Goccia.Builtins' Math.floor and Goccia.TypedArrays' DataView.prototype.getFloat64 and setFloat64: the call stub
    computes their common cases inline }
  JitFloorFn: Pointer = nil;
  JitDVGetF64Fn: Pointer = nil;
  JitDVSetF64Fn: Pointer = nil;
  { Goccia.TypedArrays' DataView.prototype.byteLength getter: the call stub reads a fixed view's length inline }
  JitDVByteLengthFn: Pointer = nil;
  { Goccia.ArrayProto's Array.prototype.push: the call stub appends one value inline }
  JitArrPushFn: Pointer = nil;
  { Goccia.ArrayProto's Array.prototype.pop: the call stub removes the last element inline }
  JitArrPopFn: Pointer = nil;
  RootCheck: Boolean = False;
  { 10.5.9 Proxy [[Set]] (Goccia.ObjModel): Ok is the [[Set]] result }
  ProxySetHook: function(PV: TValue; Key: PStr; V, Receiver: TValue; var Ok: Boolean): Boolean = nil;
  { Goccia.ObjModel's O.[[Set]](Key, V, Receiver) (super property assignment) }
  SetReceiverHook: function(O: TValue; Key: PStr; V, Receiver: TValue; var Ok: Boolean): Boolean = nil;
  { Goccia.ObjModel's [[DefineOwnProperty]] of an array's length with only a value, 10.4.2.4 ArraySetLength: the one
    rule that an assignment, Reflect.set and Object.defineProperty share; Ok is its result }
  ArraySetLengthHook: function(A, V: TValue; var Ok: Boolean): Boolean = nil;
  { Goccia.ObjModel's 10.5 invariant checks after a trap returned: Kind 0 get (Res the value), 1 has (reported
    absent), 2 deleteProperty (reported deleted), 3 ownKeys (Res the trap result, replaced by the key list),
    4 ownKeys without a trap (Res the target's own keys). Then what the VM asks a proxy for: 5 its own string keys,
    6 the enumerable ones, 7 whether its own property Key is enumerable (undefined when it has none) }
  ProxyCheckHook: function(Kind: Integer; PV: TValue; Key: PStr; var Res: TValue): Boolean = nil;
  { Goccia.Modules: 13.3.10 import(specifier, options) from code of source Referrer (a promise in Res), and
    13.3.12 import.meta of module ModuleId }
  ImportHook: function(const Referrer: UnicodeString; ModuleId: Integer; Spec, Opts: TValue; var Res: TValue): Boolean = nil;
  ImportMetaHook: function(ModuleId: Integer; var Res: TValue): Boolean = nil;
  { the name of the binding a module's cell table (opModGet's) holds at Slot, for its temporal dead zone's error; ''
    when the module loader does not know it }
  ModSlotNameHook: function(Table: TValue; Slot: Integer): UnicodeString = nil;
  { Goccia.ObjModel's 7.3.25 CopyDataProperties for a source the fast path does not take (an exotic object, a symbol
    key, a primitive) }
  CopyDataPropsHook: function(Target, Src: TValue): Boolean = nil;
  { CopyDataProperties with excludedItems (an array of property keys), for an object rest (Goccia.ObjModel) }
  CopyDataPropsExclHook: function(Target, Src, Excl: TValue): Boolean = nil;
threadvar
  { why the last [[Set]] or [[SetPrototypeOf]] returned false (the sf* values), written only on those failing exits
    and read by the strict write's TypeError (ThrowSetFailed, ThrowSetProtoFailed) }
  SetFailReason: Byte;
  { the constructor name the getter-only and non-extensible-prototype texts give the object (#<Name>), copied where
    the reason is recorded, and the index a stopped length shrink names }
  SetFailName: array[0..63] of WideChar;
  SetFailNameLen: Integer;
  SetFailIndex: Int64;
  { opImport: the import call's phase while the hook runs (0 evaluation, 1 source, 2 defer) }
  ImportPhase: Integer;
  { the import() running has a specifier computed at run time, not a string literal: the host's read policy
    gives it no module-graph exemption (taken by the first resolution) }
  ImportComputed: Boolean;
var
  { Goccia.ObjModel's 7.1.18 ToObject }
  ToObjectHook: function(V: TValue; var O: TValue): Boolean = nil;
  { Goccia.ObjModel's [[GetPrototypeOf]] (a proxy's trap with its invariants) }
  GetProtoHook: function(O: TValue; var P: TValue): Boolean = nil;
  { Goccia.ObjModel's [[SetPrototypeOf]]: Ok its result }
  SetProtoHook: function(O, P: TValue; var Ok: Boolean): Boolean = nil;
  { Deferring Module Evaluation (Goccia.Modules): a deferred namespace's module evaluated before a key's use }
  NSDeferHook: function(NS: TValue): Boolean = nil;
  { module types (Goccia.Modules): a JSON module's value parsed by %JSON.parse%'s grammar (Goccia.JSON), a bytes module's
    Uint8Array over an immutable ArrayBuffer (Goccia.TypedArrays) }
  JSONTextHook: function(const S: UnicodeString; var Res: TValue): Boolean = nil;
  BytesHook: function(const B: RawByteString; var Res: TValue): Boolean = nil;
  { CreateDataPropertyOrThrow on an exotic object through its [[DefineOwnProperty]] (Goccia.ObjModel) }
  CreateDataHook: function(O: TValue; Key: PStr; V: TValue): Boolean = nil;
  { an enum member's DefinePropertyOrThrow (value V, not writable, enumerable, not configurable) through the object's
    [[DefineOwnProperty]] and ValidateAndApplyPropertyDescriptor (Goccia.ObjModel) }
  EnumMemberHook: function(O: TValue; Key: PStr; V: TValue): Boolean = nil;
  { the native of %Function.prototype.call% (Goccia.Builtins): Execute calls f.call(t, ...)'s f itself }
  FuncCallNative: Pointer = nil;
  { the native of %ThrowTypeError% (Goccia.ObjModel): compiled code's gets leave it to JH_GetPropAcc, which gives it
    the key (AccessorGetKey) }
  ThrowerNative: Pointer = nil;
  { the native of %Array% (Goccia.Builtins): compiled code's new Array(...) calls it directly (XJitNew) }
  ArrayCtorNative: Pointer = nil;
  { 13.2.8.4 GetTemplateObject: SetIntegrityLevel(frozen) of the raw strings array and of the template (Goccia.ObjModel) }
  TemplateFreezeHook: function(T: TValue): Boolean = nil;
threadvar
  { the frame bound every call checks (FramesFull): FrameLimitBase (FRAME_MAX, or SetMaxFrames'; FrameBound), 0 once a
    limit is spent so that the next call aborts }
  FrameLimit, FrameLimitBase: Integer;
  { the run's instructions are counted, each charged to InstrLeft before it runs: by Execute, which then runs no
    FastLoop, and on a host without threads, where a deadline counts them too, also by FastLoopCounted }
  InstrCounted: Boolean;
  { coverage is on (Goccia.Embed Coverage): Execute runs every instruction through the coverage hook (CovStep, which
    counts the statements, branches and functions the compiler put counters for (opCovStmt, opCovBranch, opCovFn) in
    the thread's Goccia.Coverage tracker), no FastLoop and no compiled
    code; set before the run, kept by LimitsArm and LimitsDisarm }
  CoverageOn: Boolean;
  { the profiler is on (Goccia.Profile): like coverage, every instruction through its hook (ProfStepHook) and every
    frame push to ProfPushHook }
  ProfileOn: Boolean;
  InstrLeft: Int64;
  InstrMax: Int64;
  SharedInstructionBudget: IGocciaInstructionBudget;
  { no compiled code runs on this thread (JitBlockedNow): it is installing intrinsics or the host, has
    requested the interpreter, has coverage or profiling on, or would enter optimized code under a limit it
    does not keep. The baseline's code keeps every limit: while
    InstrCounted it charges each instruction to InstrLeft as the interpreter does, it polls Interrupt at back edges
    and checks FrameLimit at calls }
  JitBlocked: Boolean;
  { the running engine installed an optimizing tier's region (OptCompile; JitEngineDone clears it) }
  OptInstalled: Boolean;
  VStack: PValue;
  StackTop: Integer;          { first value-stack slot not used by any frame }
  { the register bound every call checks: STACK_MAX, and STACK_CAP while deferred set-up code runs (RunSetup) }
  StackLimit: Integer;
  {$IFDEF GOCCIA_COMMIT_STEPS}
  { that bound is StackBound here, and StackLimit and FrameLimit no more than what can be used without another step:
    StackUsable less STACK_SPARE, and FrameCap }
  StackBound, StackUsable, FrameCap: Integer;
  {$ENDIF}
  {$IFDEF CPUWASM}
  FrameChunks: array[0..FRAME_CHUNK_COUNT - 1] of PFrame;
  FrameCap: Integer;
  {$ELSE}
  Frames: PFrame;
  {$ENDIF}
  FrameTop: Integer;          { number of live frames }
  Handlers: array of THandler;
  HandlerTop: Integer;
  { the open upvalues, sorted by stack index ascending: a plain buffer (OpenCap values), not a dynamic array, whose
    every access from a threadvar would copy its reference in a try/finally }
  OpenUpvals: PValue;
  OpenCount, OpenCap: Integer;
  { more open upvalues, sorted too, each below OpenUpvals's last one: those whose place in that list would have moved
    many others (FindOrOpenUpvalAside), until MergeUpvalsAside puts them there }
  AsideUpvals: PValue;
  AsideCount: Integer;
  GlobalObj: TValue;
  Pending: TValue;
  CurNewTarget: TValue;       { set while a native function runs as a constructor }
  ConstructNT: TValue;        { the new.target Construct hands to the native CallValue is about to run }
  NativeData: UInt32;         { the called native's TObj.Pad, set just before a native runs: per-function host data }
  ExtraRoots: array of PValue;
  ExtraRootCount: Integer;
  ThrowTrace: Boolean;
  GenYielded: Boolean;
  RegExpCreateHook: function(Pattern: PStr; FlagsMask: Integer; var Res: TValue): Boolean;
  { Goccia.RegExpV: the early-error check of a regular expression literal ('' when valid). LimitIsError: a size, a
    nesting depth or a memory limit that the literal's compile meets is an error too. Transient: the failure is not
    the literal's, but want of memory or of native stack, and a later check may pass }
  RegExpValidateHook: function(const Pattern, Flags: UnicodeString; LimitIsError: Boolean;
    out Transient: Boolean): UnicodeString;
  { compiles a lazy template (TFuncTemplate.Lazy, Goccia.Lazy) before its first frame; False with an exception pending }
  LazyCompileHook: function(T: PFuncTemplate): Boolean;
  InjectThrow: Boolean;
  TypedArrayValuesFn: TValue;
  AtomLength, AtomPrototype, AtomConstructor, AtomName, AtomBoundPrefix, AtomMessage, AtomNext, AtomReturn, AtomDone, AtomValue,
    AtomToString, AtomValueOf, AtomFieldInit, AtomIterator, AtomStack, AtomCallee,
    AtomByteLength, AtomByteOffset, AtomBuffer: PStr;
  SymIterator: TValue;
  ThrowerAcc: TValue;   { an accessor cell with %ThrowTypeError% as getter and setter (Goccia.ObjModel) }
  SymHasInstance: TValue;
  { global lexical bindings: GLexCells[I] is the upvalue cell of binding I (open while its Script runs),
    VUndefined until its Script's opMakeGLex ran }
  GLexCells: array of TValue;
  GLexNames: array of PStr;
  GLexConst: array of Boolean;
  GLexCount: Integer;
  GLexHash: array of Integer;    { open addressing on the atom: binding index + 1, 0 empty }
  GVarHash: array of PStr;       { the global environment's [[VarNames]] }
  GVarCount: Integer;
  { strict-types: the type code (TYPE_*) of global lexical binding I, 0 untyped; GLexSet checks every store }
  GLexTypes: array of Byte;
  { strict-types: the global objects' typed var properties (a Script's `var x: T`), open addressing on the atom,
    with each one's type code (0 once the property is deleted) and the realm whose global object has it; every
    write of the property's value is checked (GlobalTypeOK). One table for every realm of the thread, so a write
    made while another realm runs is checked too. GTypeCount counts the entries }
  GTypeKeys: array of PStr;
  GTypeCodes: array of Byte;
  GTypeRealms: array of Integer;
  GTypeCount: Integer;
  EvalHintMode, EvalHintFrame, EvalHintPC, EvalHintDesc: Integer;
  EvalDesc: TValue;   { TakeEvalHint: a direct eval's description of its caller's bindings (an atom), else undefined }
  RealmEvalFn: TValue;   { the running realm's %eval%: a call is a direct eval only of this function (13.3.6.1) }
  { the native function object being called: a native reads its data (Aux1) from it before allocating }
  NativeSelf: TValue;
  { the key whose accessor getter a property read is about to call (%ThrowTypeError% tells caller from arguments) }
  AccessorGetKey: PStr;
  { set when a native constructor took its instance's prototype from new.target (ProtoFromNewTarget), at the
    step its algorithm does it; Construct gives the prototype to the instance of a native that did not }
  ConstructProto: TValue;
  ConstructProtoTaken: Boolean;
  { Goccia.Promise: the call of an async function (its frame suspended in G) returns its promise }
  AsyncStartHook: function(G: TValue): TValue;
  { the well-known symbols other than iterator and hasInstance (Goccia.Builtins makes them) }
  SymAsyncIterator, SymSpecies, SymToStringTagW, SymToPrimitive, SymIsConcatSpreadable, SymMatch, SymMatchAll,
    SymReplace, SymSearch, SymSplit, SymUnscopables, SymDispose, SymAsyncDispose: TValue;
  { set by opYield / opAwait: the suspension was an await }
  SuspendedByAwait: Boolean;
  { GeneratorResume's last failure refused to enter the generator's code (the call limit, the native stack): the
    generator is as it was, suspended or not started }
  ResumeRefused: Boolean;
  { the value a generator produced is an inner iterator result of yield*, to be returned as is (27.5.3.7) }
  GenYieldRaw: Boolean;
  { the intrinsic %ArrayIteratorPrototype%.next and %GeneratorPrototype%.next (Goccia.Builtins sets them): an
    iterator record whose next method is one of them steps without a call }
  ArrayIterNextFn, GenNextFn: TValue;
  IterSelfFn: TValue;   { %IteratorPrototype%[@@iterator] (Goccia.Builtins sets it): a generator iterates as itself }
  GenReturnFn: TValue;  { %GeneratorPrototype%.return (Goccia.Builtins2 sets it): a generator's close resumes it directly }
const
  { opIntrinsic's helpers (the builtins5 prelude's internals, by these indices) }
  INTRINSIC_ENUM_FINALIZE = 0;    { (scratch, name, names): the enum (TC39 proposal-enum) its declaration's members make }
  INTRINSIC_MATCH_VALUE = 1;      { (subject, matcher): whether a value pattern matches (pattern matching) }
  INTRINSIC_MATCH_HAS = 2;        { (subject, key): whether an object pattern's key is present }
  INTRINSIC_MATCH_EXTRACT = 3;    { (subject, matcher): an extractor pattern's values, or false }
  INTRINSIC_MATCH_LIST = 4;       { (subject): a list pattern's subject as an array, or undefined when not iterable }
  INTRINSIC_MATCH_REST = 5;       { (subject, keys): an object pattern's rest, without the keys matched }
  INTRINSIC_MATCH_SLICE = 6;      { (array, start): a list pattern's rest }
  INTRINSIC_MATCH_FAIL = 7;       { (): throws the TypeError of a match expression no clause matched }
  { decorators (TC39 proposal-decorators): a decorated class definition's session }
  INTRINSIC_DEC_BEGIN = 8;        { (class, parent, name): the session }
  INTRINSIC_DEC_ELEMENT = 9;      { (session, decorator, index, kind, key, flags, value, private name): the element's
                                    value after the decorator (flags: 1 static, 2 private) }
  INTRINSIC_DEC_CLASS = 10;       { (session, decorator): applies a class decorator }
  INTRINSIC_DEC_FIELD = 11;       { (session, index, receiver, value): a field's initial value after its initializers }
  INTRINSIC_DEC_FIELD_EXTRA = 12; { (session, index, receiver): the initializers a field's decorators added }
  INTRINSIC_DEC_INSTANCE = 13;    { (session, instance): the instance method decorators' added initializers }
  INTRINSIC_DEC_STATIC = 14;      { (session): the static method decorators' added initializers }
  INTRINSIC_DEC_FINISH = 15;      { (session): the decorated class, its Symbol.metadata defined }
  INTRINSIC_DEC_CLASS_INITS = 16; { (session): the class decorators' added initializers }
  INTRINSIC_COUNT = 17;
  { (key, object): a for-in loop's check at a key's turn, native (XIntrinsic): no prelude entry }
  INTRINSIC_FORIN_VISIT = 64;
  { (completion): true when it is a generator's return completion in flight through a handler }
  INTRINSIC_IS_RETCOMP = 65;
threadvar
  Intrinsics: array[0..INTRINSIC_COUNT - 1] of TValue;
  MapIterNextFn, SetIterNextFn: TValue;   { %MapIteratorPrototype%.next, %SetIteratorPrototype%.next }
  { Goccia.Builtins: a Map's or Set's iterator record made directly (as its @@iterator and the iterator's next
    would), when they are the intrinsics; False otherwise, nothing done }
  MapSetIterHook: function(V: TValue; var It, NextM: TValue): Boolean;
  { its iterators' root shapes (0 a Map's, 1 a Set's; nil none), cleared when a major collection retires one }
  MapSetIterShapes: array[0..1] of PShape;
  { (Goccia.Builtins') %MapIteratorPrototype% and %SetIteratorPrototype%, and %Map.prototype%[@@iterator] (entries)
    and %Set.prototype%[@@iterator] (values) }
  MapIterProto, SetIterProto, MapIterFnPublic, SetIterFnPublic: TValue;
  { MapSetIntrinsicIter's cached lookups (0 Map.prototype's @@iterator, 1 %MapIteratorPrototype%'s next, 2 and 3
    the Set's), by shape and its version as ArrayIterationIntact's; compiled code reads the Map's (JitInstr0
    opGetIter) }
  MSIShape: array[0..3] of PShape;
  MSIVer: array[0..3] of Cardinal;
  MSISlot: array[0..3] of Integer;
  { the function and iterator intrinsics of generators and async code (Goccia.Promise makes them) }
  GenFunctionProto, AsyncFunctionProto, AsyncGenFunctionProto, AsyncGeneratorProto, AsyncIteratorProto,
    AsyncFromSyncIterProto: TValue;
  GenFunctionShape, AsyncFunctionShape, AsyncGenFunctionShape: PShape;
  { Goccia.Promise: the call of an async generator function (its frame suspended in G) returns G, set up }
  AsyncGenStartHook: function(G: TValue): TValue;
  { Goccia.Promise: 27.1.6.1 CreateAsyncFromSyncIterator of an iterator record }
  AsyncFromSyncHook: function(It, NextM: TValue; var Res: TValue): Boolean;

var ICHit0, ICHitOther, ICMissN, ICMissFill, ICMissDepthFail: Int64;
  OpCounts: array[0..255] of Int64;
  PairCounts: array[0..65535] of Int64;
  PrevOp: Integer;
  ICWhy: array[0..7] of Int64;   { 0 dict receiver, 1 index key, 2 absent, 3 accessor, 4 virtual, 5 dict/deep proto, 6 proxy, 7 fn prototype }
procedure VMInit;
{ an engine cloned into this thread (Goccia.Clone, ADR 0274): what VMInit makes for the thread rather than for the
  engine (the register and frame stacks, whether the JIT runs here) made again; VMAttachedVars lists those threadvars }
procedure VMAttachClone;
function VMAttachedVars: TArray<Pointer>;
{ Intrinsic and host installation run in the interpreter without counting entries toward compilation.
  Pass the previous block returned by BeginJitSetup to EndJitSetup in a finally block. }
function BeginJitSetup: Boolean;
procedure EndJitSetup(WasBlocked: Boolean);
{ True: this thread's code runs in the interpreter from its next engine or limits on (a host that wants the interpreter
  for a run, as a differential against the JIT, or whose engines end too soon to earn their compiling back); False,
  as every thread starts: the JIT compiles what runs hot there, whatever other threads do. Returns what was set before }
function JitInterpretThread(AOn: Boolean): Boolean;
{ this build has the JIT, it is on, and nothing keeps the calling thread's code out of it now }
function JitRunsHere: Boolean;
{ the entries (calls and loop back edges) a function needs before the baseline JIT compiles it, process-wide: 20 by
  default, at least 1. Intrinsic and host installation do not count. Set it before any engine runs code.
  GOCCIA_JIT_HOT, when set in the environment, wins over it (tests compile at once with 1). A build without the JIT
  ignores it. }
procedure JitSetCompileThreshold(AEntries: Integer);
type
  IGocciaAbortHandle = interface
    { Requests the stop from any thread. A request after this run ends cannot affect a later run. }
    procedure Request;
  end;
  IRunAbortSignal = interface(IGocciaAbortHandle)
    procedure Bind(AInterrupt, AFrameLimit: PLongInt);
    function Unbind: Boolean;
    function Requested: Boolean;
    procedure Restore;
    procedure Wait(AEvent: PRTLEvent; ATimeoutMs: Cardinal);
    { a request for this signal is one for AInner too from now on (nil: for none), one made already included: an
      entry of another engine that runs inside this one's. Returns the one before, which the caller puts back }
    function PassTo(const AInner: IRunAbortSignal): IRunAbortSignal;
  end;

function NewRunAbortSignal: IRunAbortSignal;
procedure BeginRunAbort(const ASignal: IRunAbortSignal);
function EndRunAbort: Boolean;
function RunAbortRequested: Boolean;
{ the signal of the current engine's entry, nil when nobody can request its stop }
function RunAbortSignal: IRunAbortSignal;
{ not inline: a threadvar read across units (docs/core-patterns.md) }
function RunAbortArmed: Boolean; noinline;
procedure WaitForRunEvent(AEvent: PRTLEvent; ATimeoutMs: Cardinal);

const
  SHostRunCancelled = 'Execution was cancelled by the host';
  { the end of a script that an exception of the host's went through }
  SHostCallbackRaised = 'A host callback raised an exception';

{ a run's deadline is kept by a thread that sleeps until it (TLimitTimer), and one whose run has ended waits for the
  next run instead of ending with it. Not on macOS, where each holds a file descriptor (its kqueue) }
{$IF NOT DEFINED(GOCCIA_NO_THREADS) AND NOT DEFINED(DARWIN)}
  {$DEFINE GOCCIA_KEEPS_LIMIT_TIMERS}
{$ENDIF}
threadvar
  { thread-owned: a capture's thread, whose objects live in its image's arena, ends its timers with their runs
    (Goccia.Clone) }
  LimitTimersEnd: Boolean;

{ ends the threads of the timers that wait for a run, which no engine needs: before a library with the engine is
  unloaded, because a thread cannot end while the system unloads it. From any thread }
procedure EndIdleLimitTimers;

{ Execution limits for the next run: a timeout in milliseconds and an instruction budget, each 0 for none. A spent
  limit aborts the run: a pending Error ('Execution timed out after Nms', 'Execution exceeded instruction limit
  of N') that no handler catches, with Aborting set. LimitsDisarm ends them (and clears an abort) but preserves a
  request on the active run's abort handle. The memory limit (HeapCeiling) is always in force: a full collection
  that leaves more live aborts the run the same way, with a RangeError (MemoryLimitMessage) and AbortKind 3. }
procedure LimitsArm(TimeoutMs, MaxInstructions: Int64; MeasureInstructions: Boolean = False;
  const SharedBudget: IGocciaInstructionBudget = nil);
procedure LimitsDisarm;
var
  { tests only: the milliseconds past its deadline every timer thread fires at, as a system that delays a timed wait
    does, so that a test can tell a stop the engine's thread makes by the clock from one that waits for the timer
    thread (scripts/engine/compile-deadline-clock-test.pas). A setting a host fixes before any engine starts: no
    program takes it from its command line or the process environment, so nothing outside a host's own code holds
    a run past its deadline. A host without threads has no timer thread and ignores it }
  LimitTimerHoldBackMs: LongWord = 0;
  { tests only: a timer thread whose deadline has come holds its fire until it is stopped or its deadline moves, and
    goes on to it then. That is the latest a thread can get there, as when the system suspends it between its look
    at the clock and its stores, so a test can put the fire after the code that ends a deadline
    (scripts/engine/test-deadline-end-test.pas). LimitTimerHolding is 1 from when a thread waits there until it
    is past its stores, made or not. Set as LimitTimerHoldBackMs is, by a host's own code before any engine starts;
    a host without threads ignores it }
  LimitTimerHoldsFire: Boolean = False;
  LimitTimerHolding: LongInt = 0;
  { tests only: a timer thread that has the timer's lock and has found its deadline unchanged keeps the lock, before
    its stores, until a move of the deadline waits for it, and at most this many milliseconds: the other place the
    system can suspend it, where a move has to wait for the stores. LimitTimerHolding is 2 from then until the
    stores are made, and LimitTimerMoveWaits counts the moves that found the lock held. Set as LimitTimerHoldsFire
    is }
  LimitTimerKeepsLockMs: LongWord = 0;
  LimitTimerMoveWaits: LongInt = 0;
  { tests only: the engine's thread stays in a move of the deadline, the lock released, until the timer thread has
    fired the deadline it moved to, and at most this many milliseconds: as when the system suspends the engine's
    thread right after a move, so a test can put the new deadline's fire before the code that follows the move.
    LimitTimerMoveSawFire counts the moves that stayed until that fire and LimitTimerMoveGaveUp those whose time
    ran out first. A host's own code sets and clears it around the move it means }
  LimitTimerMoveAwaitsFireMs: LongWord = 0;
  LimitTimerMoveSawFire: LongInt = 0;
  LimitTimerMoveGaveUp: LongInt = 0;
  { tests only: a timer cannot be made, as when the system has no room for one, so a test can see that a deadline
    which cannot start fails its run and leaves no timer behind: 1 its event comes back nil, 2 its lock cannot be
    made, 3 its thread cannot. Set as LimitTimerMoveAwaitsFireMs is }
  LimitTimerFailsStart: LongInt = 0;
  { tests only: every timer thread sleeps in the plain timed wait it uses where the system has no critical timer, as
    on macOS when no kqueue can be made, so a test can show that the critical timer is what stops a run on time
    there (scripts/engine/limit-timer-on-time-test.pas). Set as LimitTimerHoldBackMs is }
  LimitTimerPlainWait: Boolean = False;
  { tests only: how many milliseconds past its deadline the last timer thread to fire woke for it, written as it
    fires; a host's own code sets it to -1 before a run and reads it after, so a test can tell how late the timer
    woke from how late the run ended (scripts/engine/limit-timer-on-time-test.pas) }
  LimitTimerFiredLateMs: Int64 = -1;
type
  { the writes that raise the frame bound after a look at the interrupt: SetMaxFrames', the two of CallRebased
    (before the call and after it) and the one that delivers a memory refusal }
  TFrameBoundWrite = (fbwMaxFrames, fbwCallEntry, fbwCallReturn, fbwMemoryRefusal);
var
  { tests only: called on the engine's thread between its look at the interrupt and the write of the frame bound
    that follows it, with the write it is. The system can suspend the thread there, and a stop another thread
    publishes meanwhile (a host's abort request, the timer's fire) then has its frame bound overwritten. A test
    publishes such a stop from here, so that it lands inside the window every time
    (scripts/engine/frame-bound-stop-test.pas). Set as LimitTimerHoldBackMs is, by a host's own code }
  FrameBoundWindowHook: procedure(Where: TFrameBoundWrite) = nil;
{ The entry counter before disarming, including the step that refused an exhausted cap. }
function ReadInstructionCount(out Count: QWord): Boolean;
procedure StopInstructionMeasurement;
{ the spent limit that aborted the run until LimitsDisarm: 0 none, 1 the timeout, 2 the instruction budget, 3 the
  memory limit, 4 a host abort }
function LimitAbortKind: Integer;
{ the spent memory limit's message: the live bytes the collection left and the limit }
function MemoryLimitMessage: UnicodeString;
type
  { the engine's own set-up (InitIntrinsics: the built-ins and their preludes) refused by the memory limit, which is
    then smaller than the set-up needs; its message is SetupMemoryLimitMessage's }
  EMemoryLimitSetup = class(Exception);
{ the memory limit's refusals on this thread so far (a full collection that left the heap over it, a reservation it
  refused, whether thrown to a script or raised by a native): two counts tell whether a refusal came between them }
function MemoryRefusalCount: Int64;
{ a refusal not yet thrown to a script (it waits for the next back edge or call), or a spent memory limit }
function MemoryRefusalOutstanding: Boolean;
{ a set-up the memory limit refused: 'The engine's set-up does not fit under the memory limit of N bytes' }
function SetupMemoryLimitMessage: UnicodeString;
{ the error the spent limit or host abort throws (LimitAbortKind not 0): its name and its message }
function AbortErrorName: UnicodeString;
function AbortErrorMessage: UnicodeString;
{ a host ends the run as a spent limit does (AbortKind 4), past every handler, with an Error of message Msg;
  False, with that error pending, for the native that asked to return }
function HostAbort(const Msg: UnicodeString; AtCeiling: Boolean = False): Boolean;
{ the host abort's message (AbortKind 4) }
function HostAbortMessage: UnicodeString;
{ whether the entry was ended by a host abort at a ceiling of the sandbox's (Goccia.Sandbox's SandboxCeiling) }
function AbortedAtCeiling: Boolean;
{ in the handler of an exception that a host's callback raised: keeps the exception, and has the script it would leave
  end as a host abort ends it (HostAbort), so that every built-in on the way undoes what it had begun.
  RaiseHostException raises it once they have }
procedure CarryHostException;
{ whether one is on its way: the promises it passes stay pending }
function HostExceptionHeld: Boolean;
{ ends the abort that carried it, and leaves any other limit or stop request in force }
procedure EndHostExceptionAbort;
{ raises the exception when there is one, once HostExceptionLeaves has seen it }
procedure RaiseHostException;
{ the same without raising it, nil when there is none: for one that goes on in another engine, which HoldHostException
  gives it to as CarryHostException would }
function TakeHostException(out AAddr: CodePointer): TObject;
procedure HoldHostException(AException: TObject; AAddr: CodePointer);
{ in the handler of an exception that an entry raised: whether it is the one RaiseHostException raised, a callback's,
  and not one of the engine's own }
function CameFromHost(AException: TObject): Boolean;
{ no exception was raised that way yet: an entry begins. The run-time library raises one and the same object each time
  the process has no memory }
procedure ForgetHostException;
{ frees it, for an engine that ends }
procedure DropHostException;
{ Goccia.Modules': what the exception cut short, while it is still held. It raises nothing itself, or the exception would
  stay and meet a later entry }
var HostExceptionLeaves: procedure = nil;
{ records the host's cancellation (AbortKind 4, SHostRunCancelled) without throwing, unless an abort is recorded: a
  run a request cancelled after its last check discards its work under it, so that what the discard reports (an audit
  the sink refuses, a ceiling) does not become the run's cause. LimitsDisarm clears it }
procedure HoldHostCancellation;
{ a memory refusal no script could catch (the host's own parse of a data file before an entry) ends the armed work as
  the memory limit's end does (AbortKind 3, past every handler), unless an abort is recorded }
procedure EndOnMemoryRefusal;

type
  { the capability decisions an engine reports to its host (Goccia.Embed OnAudit): a Function constructor's, a
    ShadowRealm's, an eval's, an FFI.open's, a fetch's (its destinations and its dispatch) }
  TAuditKind = (akFunctionConstructor, akShadowRealm, akEval, akFFIOpen, akNetFetch, akNetDispatch);
  { False when the host could not record it: the run then ends (HostAbort, with its error pending) }
  TAuditHook = function(Kind: TAuditKind; Allow: Boolean; const Subject, Reason: UnicodeString): Boolean of object;
threadvar
  AuditHook: TAuditHook;
{ a decision to AuditHook when one is set: False when the run ends because the host could not record it }
function AuditDecision(Kind: TAuditKind; Allow: Boolean; const Subject, Reason: UnicodeString): Boolean;
{ the call site AuditDecisions are attributed to until ClearAuditSite, instead of the running code's (a fetch's
  hop decisions, delivered when it settles, belong to its fetch() call) }
procedure SetAuditSite(const Source: UnicodeString; Line, Column: Integer);
procedure ClearAuditSite;
function AuditSiteOverride(out Source: UnicodeString; out Line, Column: Integer): Boolean;
threadvar
  { the realm's PermissionDenied constructor, which the host installs with its globals (host.js's, from
    shared.PermissionDenied); a realm slot, undefined in a realm the host gave none. A permission check constructs
    this one, never what a script left in the global binding }
  PermissionDeniedCtor: TValue;
{ a PermissionDenied of the realm ("<capability>: <scope>", with capability and scope properties) carrying the
  host's suggestion (an Error with that message when the realm has no PermissionDeniedCtor); False with the error
  that stopped it pending }
function NewPermissionDenied(const Capability, Scope, Suggestion: UnicodeString; var E: TValue): Boolean;
{ whether E is one: an object with a capability of its own. Runs no script }
function IsPermissionDenied(E: TValue): Boolean;
{ the milliseconds left before the run's timeout (LimitsArm), at least 1; 0 when the run has none }
function LimitRemainingMs: Int64;
{ the tick (GetTickMilliseconds) the run's deadline falls at, 0 when it has none }
function LimitDeadline: QWord;
{ True once the armed deadline has passed, whether or not the timer thread has fired it yet; spends nothing }
function LimitDeadlinePassed: Boolean;
{ the look at the run's limits from code that reads or compiles a source, where no instruction runs (Goccia.NativeLimits
  CompileLimitHook): True once the run is to stop, with its abort recorded as a back edge records it (RecordAbort: the
  host's cancellation when its abort handle asked, else the timeout, unless an abort was recorded before; Aborting,
  the frame bound dropped) but no error thrown. The run is to stop once its deadline has passed, its host's abort
  handle has asked, or an abort is recorded; a memory refusal alone does not stop a compile. The caller unwinds; the
  error a failed compile throws then passes every handler, and the run reports the abort. Under a deadline it reads
  the clock and fires one that has passed, as the timer thread would, so the stop does not wait for that thread.
  Without ReadClock it then goes on only when the interrupt is set: the poll a compile takes every 1,024 steps. With
  ReadClock it goes on whatever the interrupt says: the look where a compile has failed, where a passed deadline or
  the host's request replaces the compile's error }
function CompileStopDue(ReadClock: Boolean): Boolean;
{ on a host without threads (HostPlatform.inc), the timer's work: Interrupt set and the frame bound dropped once the
  deadline has passed; nothing where a timer thread does it }
procedure PollDeadline;
{ the run's deadline paused while the host waits or runs something of its own: LimitsSuspend returns the milliseconds
  left (0: no deadline), LimitsResume starts that much again. An end that LimitEndsBy set is never moved: it stops the
  run as it resumes, and with AEndHolds, for a wait that takes as long as it likes, it stays in force meanwhile }
function LimitsSuspend(AEndHolds: Boolean = False): Int64;
procedure LimitsResume(Ms: Int64);
{ the instructions left under the instruction limit in force, -1 without one: the shared budget's (LimitBudget), else
  the engine's own }
function LimitInstructionsLeft: Int64;
{ the shared budget in force, nil for none }
function LimitBudget: IGocciaInstructionBudget;
{ what Budget, which the budget in force is or charges, has counted, without the units the engine holds in reserve }
function LimitCountOf(const Budget: IGocciaInstructionBudget): QWord;
{ the run ends at AEndsBy, a tick of GetTickMilliseconds, whatever its deadline becomes until LimitsDisarm
  (LimitsSuspend, LimitsSetDeadline). One that has passed is fired at once }
procedure LimitEndsBy(AEndsBy: QWord);
{ takes Units off the engine's own instruction limit in force, for an engine that runs inside its call, and gives back
  what that one did not use. A limit that has fewer left is spent: the run ends at its next instruction }
procedure LimitSetAside(Units: Int64);
procedure LimitGiveBack(Units: Int64);
{ a test's deadline (GocciaTestRunner's --test-timeout): the run's timer set to fire Ms from now, made when the run
  has none (LimitsDropTimer removes it again), the instruction budget left as it is; ClearTimeoutAbort ends a
  timeout's abort, or a timer that fired before it was seen, so the run goes on. A memory refusal still waiting for
  its back edge or call keeps the interrupt it is delivered through. LimitsRestoreDeadline ends a deadline that
  LimitsSetDeadline moved the run's timer to: the timer back at Ms from now, what is left of the run's own
  deadline, and ClearTimeoutAbort, as one step the timer thread cannot fire into. A fire of the deadline that
  ended is cleared or never made, and a fire of the restored one comes after the clear.
  A timeout's message names the length of the deadline in force ('Execution timed out after Nms'): the run's own
  timeout, or Ms while a deadline that LimitsSetDeadline set is in force. LimitsSetDeadline returns the length
  named until then (the run's own, or that of a deadline around this one), and LimitsRestoreDeadline names it
  again, given as TimeoutMs: its Ms is what is left of that deadline, not its length }
function LimitsSetDeadline(Ms: Int64): Int64;
procedure LimitsRestoreDeadline(Ms, TimeoutMs: Int64);
procedure LimitsDropTimer;
procedure ClearTimeoutAbort;
{ F called as an entry is: the frame bound (SetMaxFrames) counted from the frame F gets, not from the stack's
  bottom (a test function the test runner calls from its own frames) }
function CallRebased(F, This: TValue; Args: PValue; Argc: Integer; var R: TValue): Boolean;
{ where the running script is: the innermost frame of user code (a file, <stdin>, or eval, Function or ShadowRealm
  code), its source and the line and column of the instruction running; False outside any }
function CallSiteNow(out Source: UnicodeString; out Line, Column: Integer): Boolean;
{ the most frames a run may have (0: FRAME_MAX); past it a call throws a RangeError }
procedure SetMaxFrames(N: Integer);
{ how much of this thread's native stack, in bytes, stays free for a host's natives however deep the script that calls
  them is (0: Goccia.Core's NATIVE_STACK_MARGIN alone); a call or a re-entry below it throws a RangeError. Lasts until
  it is set again or the thread starts another engine, which begins without one }
procedure SetNativeStackReserve(Bytes: PtrUInt);
type
  { everything that ends a recursion before the native stack does, for one stack }
  TStackLimits = record
    Guard: TStackGuard;
    ReentryFloor, ReentryBackstop, CompiledFloor: PtrUInt;
    CompiledDepth: Integer;
    HasReentryFloor: Boolean;
  end;
{ the engine's limits are Stack's from now on; RestoreStackLimits puts back those that StackLimitsNow gave }
procedure FollowNativeStack(const Stack: TNativeStack);
function StackLimitsNow: TStackLimits;
procedure RestoreStackLimits(const Limits: TStackLimits);
function FrameAt(I: Integer): PFrame; inline;
{$IFDEF CPUWASM}
procedure GrowFrameChunk;
{$ENDIF}
{ releases this thread's VM state (stacks, roots); HeapDone frees the heap after it }
procedure VMDone;
procedure AddRoot(P: PValue);
{ N consecutive roots from P. For a threadvar array, pass element 0: FPC 3.3.1's native-TLS code generator
  gives `@ThreadvarArray[K]` with a constant K <> 0 an absolute relocation instead of a TLS offset (an
  unrolled `for I := 0 to 8 do AddRoot(@A[I])` registered addresses outside the thread's TLS block). }
procedure AddRootRange(P: PValue; N: Integer);
{ AddRoot for variables an engine roots once, when it first needs them (Gen: FirstInEngine's generation): True when this
  call registered them, which leaves them VUndefined. All of them or, when the system has no memory for the list, none,
  and then the next call tries again }
function RootInEngine(var Gen: Integer; const Slots: array of PValue): Boolean;
{ unregisters every registration of P (AddRoot), for storage freed before the engine ends: the engine's end (VMDone)
  sets every slot still registered to VUndefined }
procedure RemoveRoot(P: PValue);
procedure SetFunctionProto(P: TValue);
{ a function shape: the prototype's root shape with length then name (10.2.9, 10.2.10: configurable only) }
function FnShapeFor(Proto: TValue): PShape;
{ 10.2.9 SetFunctionName from a property key (a symbol's description in brackets), with an optional prefix. False
  with the limit's RangeError when the name, as long as the key, does not fit (StrFromUnicodeChecked). Collects }
function SetFnNameFromKey(F: TValue; Key: PStr; const Prefix: UnicodeString): Boolean;
procedure SetGenNextNative(P: Pointer);
{ the global lexical bindings (let, const and class at the top level of Scripts): index of Key, -1 if none }
function GLexFind(Key: PStr): Integer;
{ a host's global (globals injection): a const global lexical binding Name with value V, which code compiled after
  it sees, and a property of the global object. A name a built-in or a script already binds is refused (False, a TypeError pending: 'Cannot override
  built-in global'); one injected before takes the new value. }
function InjectGlobalBinding(const Name: UnicodeString; V: TValue): Boolean;
{ an explicit Script entry's import (GocciaScript's, docs/language.md): a const global lexical binding Key whose cell
  is Cell, the binding it imports (a module's), so it reads that binding live and throws in its temporal dead zone.
  False with a SyntaxError pending when Key is bound already. }
{ native code that saw Interrupt set (a long scan polling it): the run's abort, as a call or back edge would take it
  (False, the uncatchable error pending) }
function AbortInterrupted: Boolean;
{ a native loop whose trip count the script controls (a length up to 2^53 - 1): the poll of a spent limit, as a back
  edge polls it. True to go on, False with the abort (or the memory refusal) pending. The loop allocates nothing the
  memory limit counts (a UnicodeString, index atoms) or nothing at all, so without it neither the deadline nor the
  memory limit ends the run. Each poll is one step of an instruction limit, as GocciaScript charges a native loop's
  element (docs/core-patterns.md): a budget ends the loop as a deadline does }
function PollInterrupt: Boolean; inline;
{ Charges a bounded amount of native work and checks the run's interrupt. Zero only checks the limits. False leaves the
  limit's abort (or the memory refusal's catchable RangeError) pending: the caller returns False at once and does not
  start the chunk. Goccia.NativeLimits' CheckNativeWork charges through it (NativeWorkHook) }
function PollInstructionUnits(Units: QWord): Boolean;
{ polls the deadline, host abort and any spent instruction/memory limit without charging instruction units }
function PollDeadlineLimits: Boolean; noinline;
{ copies N UTF-16 code units from a non-heap buffer into a new heap string, checking MAX_STRING_LENGTH,
  ReserveHeap and the run's deadline/abort limits on long strings without charging instruction units }
function StrFromWideCharsChecked(P: PWideChar; N: Integer; var Res: TValue): Boolean;
{ StrToUnicode, which looks at the same limits between the pieces of a long string's copy. False with the abort
  pending, and Text is empty }
function StrToUnicodeChecked(S: PStr; var Text: UnicodeString): Boolean;
{ makes S's hash ahead of StrHash, looking at the run's deadline and a host's abort inside a long string. False with
  the abort pending }
function StrHashChecked(S: PStr): Boolean; inline;
{ Atomize, which looks at the same limits as it hashes and copies a long string }
function AtomizeChecked(S: PStr; var Key: PStr): Boolean; inline;
{ AtomOf, with the same look }
function AtomOfChecked(const S: UnicodeString; var Key: PStr): Boolean;
{ NewKeyAtomOf, with the same look }
function NewKeyAtomOfChecked(Atom: PStr; Flags: Word; var Key: PStr): Boolean;
const
  { the iterations of a native loop over a search's matches between two looks at the run's limits (PollMatchLoop) }
  MATCH_LOOP_POLL_STEPS = 1024;
{ the look of a native loop over a search's matches (String.prototype.match and split with a regular expression, replace
  and replaceAll with a regular expression or a string): the loop counts Left down by one or more per iteration (more in
  a split at a pattern of many groups, or for a long replacement) and calls this at or below 0, and counts in Owed the
  matches since the last charge, one instruction unit each, as one part of a split with a string costs. It charges Owed
  and looks at the limits, then sets Left to MATCH_LOOP_POLL_STEPS and Owed to 0. The loop charges what it still owes
  once it ends. True to go on, False with the abort (or the memory refusal) pending, as PollInstructionUnits }
function PollMatchLoop(var Left, Owed: Integer): Boolean; noinline;
{ whether the run counts instructions (InstrCounted), for another unit's inline code: a threadvar another unit reads
  inline goes through a noinline routine of the unit that declares it (docs/core-patterns.md) }
function InstrCountedNow: Boolean; noinline;
{ the poll's charge of a spent instruction limit: the abort pending, False }
function AbortInstructions: Boolean;
const
  { the most bits a BigInt has (V8's BigInt::kMaxLengthBits): more is RangeError 'Maximum BigInt size exceeded' }
  MAX_BIGINT_BITS = 1 shl 30;
function BindGlobalImport(Key: PStr; Cell: TValue): Boolean;
function GLexIsConst(I: Integer): Boolean;
{ 7.2.4 IsConstructor }
function IsConstructorV(V: TValue): Boolean;
{ 7.4.11 IteratorClose: Throwing keeps the pending exception (errors of return() are ignored, False returned) }
function IteratorCloseV(It: TValue; Throwing: Boolean): Boolean;
{ 7.4.2 GetIterator(obj, sync) as an iterator record: the iterator and its next method. A value that is not iterable
  (nullish, or its @@iterator not callable) throws NotIterable, or the catalogue's '%s' is not iterable when that is
  empty (ThrowNotIterable) }
function GetIteratorRec(V: TValue; var It, NextM: TValue; const NotIterable: UnicodeString = ''): Boolean;
{ the TypeError for a value that is not iterable: Text, or when empty the catalogue's '%s' is not iterable naming V's
  type (null for null, a Map's or a Set's class) }
function ThrowNotIterable(V: TValue; const Text: UnicodeString): Boolean;
{ 7.4.8 IteratorStep(record) }
function IteratorStepRec(It, NextM: TValue; var Value: TValue; var Done: Boolean): Boolean;
{ the key of a Symbol value }
function SymKey(Sym: TValue): PStr; inline;
{ the prototype a native constructor gives its instance: ConstructProto when Construct fetched one, else
  new.target's prototype property, else Default }
function ProtoFromNewTarget(Default: TValue; var P: TValue): Boolean;
{ an accessor property with a native getter under Key (a symbol key too) }
procedure DefineNativeGetterKey(O: TValue; Key: PStr; const Name: UnicodeString; Fn: TNativeFn);
{ called by the eval native: the opEvalHint mode (0 or 2) when its caller is a direct eval call, else -1 }
function TakeEvalHint: Integer;
function MakeEvalClosure(T: PFuncTemplate; Desc: TValue; var Clo: TValue): Boolean;
function RunScript(T: PFuncTemplate): Boolean;
function RunScriptRes(T: PFuncTemplate; var Res: TValue): Boolean;   { Res: the completion value }
function MakeScriptClosure(T: PFuncTemplate; var Clo: TValue): Boolean;
{ releases the compiled code of T, eval code or a Script a host runs (compiled or loaded from a bytecode file) whose one
  run is over or never comes, which nothing runs again; T runs in the interpreter if it is ever entered again }
procedure ReleaseScriptCode(T: PFuncTemplate);

{ helpers for natives (all may allocate and run JS) }
function CallValue(F, This: TValue; Args: PValue; Argc: Integer; var Res: TValue): Boolean;
function Construct(F: TValue; Args: PValue; Argc: Integer; NewTarget: TValue; var Res: TValue): Boolean;
function GetV(Obj: TValue; Key: PStr; var Res: TValue): Boolean;
function SetV(Obj: TValue; Key: PStr; V: TValue): Boolean;
function GetElemV(Obj, Key: TValue; var Res: TValue): Boolean;
function SetElemV(Obj, Key, V: TValue): Boolean;
{ strict / throwing [[Set]] (PutValue in strict code; Set(O, P, V, true) of the built-ins) }
function SetVS(Obj: TValue; Key: PStr; V: TValue; Strict: Boolean): Boolean;
function SetVT(Obj: TValue; Key: PStr; V: TValue): Boolean;
function SetElemVS(Obj, Key, V: TValue; Strict: Boolean): Boolean;
function SetElemVT(Obj, Key, V: TValue): Boolean;
function ProxyGetTrap(PV: TValue; const Name: UnicodeString; var Trap: TValue): Boolean;
function ProxyCallTrap(PV, Trap: TValue; Argc: Integer; A1, A2, A3: TValue; var Res: TValue): Boolean;
function ArrayDenseOK(E: PValueArray; Idx: Int64): Boolean; inline;
function ToPropKey(V: TValue; var Key: PStr): Boolean;
{ ToPropKey for a read of Obj, its [[Get]], [[HasProperty]], or with Own its [[GetOwnProperty]] or [[Delete]]: Key nil,
  and no atom made, when V's text has no atom and no object the read asks could see it (KeyHeldNowhere). Every key an
  ordinary object holds is an atom, so the read answers that the property is missing (#3634) }
function ToReadKey(Obj, V: TValue; Own: Boolean; var Key: PStr): Boolean;
{ opToPropKey's value of ToPropertyKey(V): a symbol, an int, the key's atom, or the string itself when its text has no
  atom, which every use of the value converts again (a read that finds nothing makes none) }
function ToKeyValue(V: TValue; var Res: TValue): Boolean;
function ToStringV(V: TValue; var Res: TValue): Boolean;
function ToNumberV(V: TValue; var D: Double): Boolean;
type
  TPrimHint = (phDefault, phNumber, phString);
function ToPrimitiveV(V: TValue; HintString: Boolean; var Res: TValue): Boolean;
{ 7.1.1 ToPrimitive with its preferred type: binary + and == pass phDefault }
function ToPrimitiveHint(V: TValue; Hint: TPrimHint; var Res: TValue): Boolean;
{ 7.1.1.1 OrdinaryToPrimitive }
function OrdinaryToPrimitive(V: TValue; StringFirst: Boolean; var Res: TValue): Boolean;
threadvar
  { the key of Symbol.toPrimitive, set once the builtins created the symbol (nil before) }
  ToPrimitiveKey: PStr;
function ThrowError(const Kind, Msg: UnicodeString): Boolean;
function ThrowTypeError(const Msg: UnicodeString): Boolean;
{ the reservation an error needs before it is made when its message, MsgLen code units, quotes what the script made
  (a property key, a path), or its name, NameLen code units, is one the script gave its prototype, with Extra bytes
  more for properties that repeat that text (ADR 0202): nothing when the two together are 4,096 code units or fewer,
  or while the limit's own error is being made; else the message and the stacks AttachStackWithHeader makes for it
  (one when the profile has stack traces, two under hidden paths), each its name, its message and its frame lines
  counted at 128 code units. False with the limit's RangeError pending when they do not fit. Collects }
function ReserveErrorText(MsgLen: Int64; Extra: Int64 = 0; NameLen: Int64 = 0): Boolean;
function MakeError(Proto: TValue; const Msg: UnicodeString): TValue;
{ the prototype of the engine error Kind names, or Error's: read from the realm's intrinsics, which are roots }
function ErrorProtoOfKind(const Kind: UnicodeString): TValue;
{ gives the error E (just made) its stack property when the profile wants stack traces; otherwise (the
  conformance host) only its provenance, the site it was made at. Reserved, for an error the script makes (its
  constructor), whose stack is as long as the message it gave: the stack's text is reserved first, and when it does
  not fit E gets none and the result is False with the limit's RangeError pending (StrFromUnicodeChecked); True
  otherwise. Collects }
function AttachStack(E: TValue; Reserved: Boolean = False): Boolean;
{ same as AttachStack, with the first line formed directly from Name and Msg rather than read from E's prototypes }
function AttachStackWithHeader(E: TValue; const Name, Msg: UnicodeString; Reserved: Boolean = False): Boolean;
{ the stack an error object was made with (its .stack as the engine wrote it, whatever the script has done to the
  property since), or under a profile without stack traces the line "    at source:line:column" of the site it was
  made at: False for anything else, such as a plain object with a stack of its own }
function ErrorStackProvenance(E: TValue; out Stack: UnicodeString): Boolean;
{ an engine-made error's stack replaced by the engine (an import() failure takes its call's frames): the
  property and the provenance both; E rooted by the caller }
procedure SetEngineErrorStack(E: TValue; const Text: UnicodeString; ExposeToGuest: Boolean = True;
  const Source: UnicodeString = ''; Line: Integer = 0; Column: Integer = 0);
{ the frames running now as an error's stack lists them (the lines after its first), for an error made later on
  their behalf (a dynamic import's failure, made in a job) }
function StackFramesNow: UnicodeString;
{ a host's suggestion for an error it throws (a PermissionDenied's grant to ask for), kept in an internal slot the
  script cannot see or change; E rooted by the caller }
procedure SetErrorHostSuggestion(E: TValue; const Text: UnicodeString);
{ the language switch that would have let the code run (Goccia.Error.OffByDefault), kept like the suggestion }
procedure SetErrorFeature(E: TValue; const Switch: UnicodeString);
{ the name and message an error made by a host prelude (newError) was made with, kept in internal slots the script
  cannot see or change, so a host describes it after the run without running a getter: a DOMException's name and
  message are accessors on its prototype (Web IDL), not data properties; E rooted by the caller. Both are as long as
  the script made them, so each is reserved first: False with the limit's RangeError when one does not fit }
function SetErrorHeader(E: TValue; const Name, Msg: UnicodeString): Boolean;
function ErrorHeader(E: TValue; out Name, Msg: UnicodeString): Boolean;
{ E is a memory refusal's error: it gets the suggestion, and is not counted as memory of the script's for the next
  refusals (HeapHeldMark) }
procedure RefusalError(E: TValue; const Suggestion: UnicodeString);
{ the memory limit's RangeError for an allocation refused before it is made (Msg, the limit's own message when
  empty), with the suggestion a refusal at a safe point carries (Goccia.gc() or a higher --max-memory); False }
function ThrowMemoryLimit(const Msg: UnicodeString = ''): Boolean;
{ a refusal of the reservation Goccia.Core recorded (ReserveRefusedBytes) has reached the script without
  ThrowMemoryLimit (a fetch's body, rejected): counted toward the run's end; True when the run ends, at the next back
  edge or call, as the row is full already }
function NoteReserveRefusal: Boolean;
{ before a job: a refusal that reached no frame of the script's is judged by what the script holds now. True: it ended the
  run, the abort thrown }
function MemoryRefusalBetweenJobs: Boolean;
{ ThrowMemoryLimit for a refusal that a host's callback let out: it counts whatever the callback did in between }
function ThrowHostRefusal(AError: EHeapExternalMemoryLimit): Boolean;
{ ARefusal, which a host kept, is about to reach the script as an error of the host's own, thrown next: counted. True:
  the run ends, and nothing is to be thrown. The exception itself must not leave the callback as well: it would be
  counted again }
function CountHostRefusal(const ARefusal: THeapRefusal): Boolean;
{ HeapReserve(Bytes), else ThrowMemoryLimit: the check before an allocation whose size the script chose (an array's
  elements, a built string). Collects: the caller's values are rooted, as for the allocation itself }
function ReserveHeap(Bytes: Int64): Boolean;
{ ReserveHeap for an array of N elements made at once: a call's argument list, which a script makes as long as a million
  values (MAX_ARGUMENTS_LIST_LENGTH). A short one is not looked at: it starts young, as any small cell does. Collects }
function ReserveElements(N: Int64): Boolean; inline;
{ Goccia.Core's SubString, else ThrowMemoryLimit: a substring a script asked for, whose copy (of a buffered string)
  is refused before it is made when it does not fit, as ReserveHeap refuses. Collects }
function SubStringValue(S: PStr; Start, Len: Integer; out Res: TValue): Boolean; inline;
{ Goccia.Core's ConcatStrings, else its refusal thrown (ConcatRefused): A + B, a RangeError 'Invalid string length'
  when it would be longer than MAX_STRING_LENGTH, and its buffer refused before it is made when not even the result
  fits. Collects }
function ConcatStringsValue(A, B: PStr; out Res: TValue): Boolean; inline;
{ throws ConcatStrings' refusal R: RangeError 'Invalid string length' for VHole (the result past MAX_STRING_LENGTH),
  ThrowMemoryLimit for VUndefined (the memory limit). False }
function ConcatRefused(R: TValue): Boolean;
{ Goccia.Core's ArrayPushReserved, else ThrowMemoryLimit: a push in a native loop that pushes as many values as the
  script's input decides, whose growth is refused before it is made. Collects }
function ArrayPushChecked(A: PObj; V: TValue): Boolean; inline;
{ Goccia.Core's EnsureElementsCapReserved, else ThrowMemoryLimit: the growth of an array's elements that a script
  asks for (push, an index at the end, unshift, splice, spread), refused before it is made, so that the old elements
  and the new ones, live together while they are copied, stay within the memory limit (#3655). Collects: A stays
  rooted, and the caller roots what else it holds }
function EnsureElementsCapChecked(A: PObj; Need: Integer): Boolean; inline;
{ Goccia.Core's WidePropertyReserved where PropertyGrows, else ThrowMemoryLimit: the check before a property whose name
  the script decides, so that an object with many stays within the memory limit (#3748). Collects: what the caller holds
  is rooted }
function ReserveProperty(O: PObj; Key: PStr): Boolean; inline;
{ HeapReserveString(Len), else ThrowMemoryLimit: the check before a heap string of Len code units whose length the
  script chose. Collects }
function ReserveStringHeap(Len: Int64): Boolean; inline;
{ Goccia.Core's NewStringReserved, else ThrowMemoryLimit: a new heap string of Len code units whose length the script
  chose, reserved before it is made. Collects }
function NewStringChecked(Len: Integer; out S: PStr): Boolean; inline;
{ StrFromWideCharsChecked of S: a heap string whose length the script chose, made from a native one }
function StrFromUnicodeChecked(const S: UnicodeString; var Res: TValue): Boolean;
{ an array's length set to any valid one (ArraySetLengthAny, the caller removed what lies at or past it), the
  elements a longer length allocates reserved first (ReserveHeap): False with the RangeError when they do not fit.
  Collects }
function ArraySetLengthReserved(A: TValue; NewLen: Int64): Boolean;
{ ES2026 §10.4.2.4 ArraySetLength(A, Desc) steps 3-5: converts V with ToUint32 then ToNumber (rooting V across the
  first conversion), throws RangeError unless SameValueZero(newLen, numberLen), and returns newLen. Collects }
function ArrayLengthFromValue(V: TValue; var NewLen: Int64): Boolean;
function ErrorHostSuggestion(E: TValue; out Text: UnicodeString): Boolean;
function ErrorFeature(E: TValue; out Switch: UnicodeString): Boolean;
function ErrorSourceLocation(E: TValue; out Source: UnicodeString; out Line, Column: Integer): Boolean;
function ValidErrorStackProvenance(V: TValue): Boolean;
{ a private element's read and write (o.#x, o.#x = v; Key the private name) }
{ throws the TypeError for an iterator result V that is not an object (False) }
function ThrowIterResultNotObject(V: TValue): Boolean;
{ a value as an error message names it (a primitive as its string, an object as [object Object]) }
function ValueDisplayText(V: TValue): UnicodeString;
function ThrowSetProtoFailed: Boolean;
procedure NoteSetFailName(Obj: TValue);
function PrivateGet(Obj: TValue; Key: PStr; var V: TValue): Boolean;
function PrivateSet(Obj: TValue; Key: PStr; V: TValue): Boolean;
{ records the realm's %TypedArray%.prototype and the prototype of each kind of typed array (Goccia.Core's TAWatched) }
procedure RecordTypedArrayIntrinsics(Root: TValue; const KindProtos: array of TValue);
{ the typed array O (without own properties) has its kind's intrinsic prototype, and neither that prototype nor
  %TypedArray%.prototype had its length property or prototype changed: length is its element count }
function TAProtoPristine(O: PObj): Boolean; inline;
function NewNativeFunction(Fn: TNativeFn; const Name: UnicodeString; Length: Integer): TValue;
const
  { the largest Data of NewNativeFunctionData: 24 bits, below the function's realm (REALM_SHIFT) }
  MAX_NATIVE_DATA = $FFFFFF;
{ a native that finds Data in NativeData when it is called, read before it calls anything; a Data past MAX_NATIVE_DATA
  is refused with EArgumentOutOfRangeException }
function NewNativeFunctionData(Fn: TNativeFn; const Name: UnicodeString; Length: Integer; Data: UInt32): TValue;
procedure DefineHidden(O: TValue; const Name: UnicodeString; V: TValue);
procedure DefineNative(O: TValue; const Name: UnicodeString; Fn: TNativeFn; Length: Integer);
{ ---- a script function's closure, for a host (docs/embedding.md, Reading a closure): read only, on the engine's thread
  while F is reachable; nothing here allocates in the engine's heap or changes the function ---- }
{ F's template when F is a script function (a function, arrow, method or class the engine compiled), else nil }
function ScriptFunctionTemplate(F: TValue): PFuncTemplate;
{ the number of bindings script function F captured (its upvalues), -1 when F is not a script function }
function ClosureCaptureCount(F: TValue): Integer;
{ the name of the binding capture I of F is ('' when F is not a script function or I is out of range). A name that
  starts with % is the engine's own (%this: an arrow's this; %modcells: a module's import cells) }
function ClosureCaptureName(F: TValue; I: Integer): UnicodeString;
{ capture I's current value: what the function reads now, VHole for a binding still in its temporal dead zone
  (undefined when F is not a script function or I is out of range). Root it before anything that can collect }
function ClosureCaptureValue(F: TValue; I: Integer): TValue;
{ F's source text as Function.prototype.toString returns it; False when F is not a script function or has no source
  (a prelude built-in) }
function ScriptFunctionSource(F: TValue; out Text: UnicodeString): Boolean;
function StrictEquals(A, B: TValue): Boolean;
{ StrictEquals returning 0 (false), 1 (true), or -1 when a long string comparison hit the deadline/abort limit }
function StrictEqualsStatus(A, B: TValue): Integer;
function LooseEquals(A, B: TValue; var Res: Boolean): Boolean;
function InstanceOf(V, C: TValue; var Res: Boolean): Boolean;
{ 7.3.21 OrdinaryHasInstance(C, V) }
function OrdinaryHasInstance(C, V: TValue; var Res: Boolean): Boolean;
{ 10.1.11.1 OrdinaryOwnPropertyKeys' string keys (OnlyEnumerable: the enumerable ones) as an array of strings; a
  proxy's through its traps. Polls the run's limits for each key: False with the abort, the memory refusal or a
  trap's error pending }
function OwnKeys(O: PObj; OnlyEnumerable: Boolean; var Keys: TValue): Boolean;
function DefineOwn(O: TValue; Key: PStr; V: TValue; Flags: Byte): Boolean;
{ DefineOwn of a property whose name the script decides: what it makes grow is reserved first (ReserveProperty), so
  False, with O unchanged and the RangeError pending, when that does not fit. Collects }
function DefineOwnChecked(O: TValue; Key: PStr; V: TValue; Flags: Byte): Boolean; inline;
{ DefineOwnChecked's, where an array of the object grows with one more property }
function DefineOwnGrowing(O: TValue; Key: PStr; V: TValue; Flags: Byte): Boolean;
function GetIterator(V: TValue; var It: TValue; const NotIterable: UnicodeString = ''): Boolean;
function IteratorStep(It: TValue; var Value: TValue; var Done: Boolean): Boolean;
{ an intrinsic iterator's own step (its next native): never through a replaced next }
function IntrinsicIteratorStep(It: TValue; var Value: TValue; var Done: Boolean): Boolean;

const
  { a Map or Set entry list's Hdr.Extra (Goccia.Builtins: [k0, v0, k1, v1, ...], a deleted entry's key a hole).
    MEL_ITERATED: an iterator not done may hold a position in it, or come to it from a list it replaced, so the
    map replaces it rather than rewriting it when it compacts or grows. MEL_FORWARD: a list the map replaced while
    iterated, kept only for the iterators still in it: Data[0] is the list that took its place and
    Data[1 .. Len - 1] the numbers of the entries it dropped, ascending (MapListFollow) }
  MEL_ITERATED = 1;
  MEL_FORWARD = 2;

{ the list a Map or Set iterator at entry list E, data index I (a key's), continues in: E and I moved through every
  list that replaced E, I less two for each dropped entry before it }
procedure MapListFollow(var E: PValueArray; var I: Integer);
function FunctionPrototypeOf(F: TValue): TValue;
{ for preludes: marks a class as a built-in (its own prototype is its default prototype) }
function MarkIntrinsicClass(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
function DemoteArguments(Obj: TValue): TValue;
{ the same with the room reserved first: False with the memory limit's error pending, and Obj as it was }
function DemoteArgumentsChecked(var Obj: TValue): Boolean;
{ 10.4.6 module namespace: Found when Key (a string) is an export; V its binding's value (False with a
  ReferenceError pending while it is uninitialized, when WantValue) }
function NSLookup(O: PObj; Key: PStr; WantValue: Boolean; var V: TValue; var Found: Boolean): Boolean;
{ a return completion in flight (generator return(), carried as an exception through finally handlers) }
function IsRetCompV(V: TValue): Boolean;
{ 7.1.13 ToBigInt }
function ToBigIntV(V: TValue; var B: TValue): Boolean;
{ 7.1.21 CanonicalNumericIndexString is not undefined for a key that is not an array index ("-0", "1.5", "-1",
  "Infinity", an index past 2^32 - 2): a typed array has no such property }
function CanonicalNumericNonIndex(Key: PStr): Boolean;
{ 10.4.5.16 TypedArraySetElement: ToBigInt or ToNumber of V, then the store if Idx is still a valid index (-1:
  a canonical numeric key that is not an index) }
function TAStoreValue(O: TValue; Idx: Int64; V: TValue): Boolean;
{ [[Get]] with a receiver (proxies through their trap) }
function GetFromObject(O: PObj; Key: PStr; Receiver: TValue; var Res: TValue): Boolean;
{ a mapped arguments object's parameter map (10.4.4): the upvalue of index Key, nil when unmapped }
function ArgsMapCell(O: PObj; Key: PStr; var Idx: Int64): PUpval;
function ArgsMapGet(U: PUpval): TValue;
{ strict-types: a write of V to the property Key of O, checked when O is the global object and Key a typed var's
  (a Script's `var x: T`); False with the TypeError pending when V does not have the type }
function GlobalTypeOK(O: PObj; Key: PStr; V: TValue): Boolean;
{ a store of V into the parameter U that mapped index Idx of O aliases: checked first against the parameter's
  strict type (opMapArgTypes), False with the TypeError pending when it fails and nothing stored }
function ArgsMapStore(O: PObj; U: PUpval; Idx: Int64; V: TValue): Boolean;
procedure ArgsUnmap(O: PObj; Idx: Int64);
{ [[Delete]] on an ordinary object (and the exotic ones the engine models in it): False for a non-configurable property }
function DeleteIfConfigurable(O: PObj; Key: PStr): Boolean;
{ the same with its answer in Ok, for a script's object that can be an arguments object: its length, deleted, makes it an
  ordinary one, which can be refused for memory (DemoteArgumentsChecked). False with the RangeError pending then, and V
  unchanged. Collects }
function DeleteOrdinary(V: TValue; Key: PStr; var Ok: Boolean): Boolean; inline;
function ProxyDelete(PV: TValue; Key: PStr; var Ok: Boolean): Boolean;
function ArrayIterationIntact: Boolean;
{ 7.3.18 LengthOfArrayLike: ToLength(Get(O, "length")) }
function LengthOfArrayLike(O: TValue; var Len: Int64): Boolean;
function OwnVirtual(O: PObj; Key: PStr; var V: TValue; var Flags: Byte): Boolean;
function NewArrayIterator(V: TValue; Kind: Integer): TValue;
procedure RegisterSymbolKey(Key: PStr; Sym: TValue);
function KeyToValue(Key: PStr): TValue;
function ProxyInvoke(PV: TValue; const TrapName: UnicodeString; A1: TValue; Argc: Integer; var Res: TValue;
  var HadTrap: Boolean): Boolean;
function ProxyOwnKeys(PV: TValue; var Res: TValue): Boolean;
function HasPropertyV(Obj: TValue; Key: PStr; var Found: Boolean): Boolean;
function DefineElemRaw(Obj: TValue; Idx: Int64; V: TValue): Boolean;
{ whether Proto is on the object V's prototype chain, through [[GetPrototypeOf]] }
function ProtoChainHas(V, Proto: TValue; var Res: Boolean): Boolean;
{ an arguments object over Argc values at Args (Mapped: a sloppy function's, with its parameter map shape) }
function NewArgumentsObject(Args: PValue; Argc: Integer; Mapped: Boolean): TValue;
function GeneratorResume(Gen: TValue; Arg: TValue; Mode: Integer; var Value: TValue; var Done: Boolean): Boolean;

threadvar
  ArrayValuesFnPublic: TValue;
  StringIterProto: TValue;   { %StringIteratorPrototype% }
  StringIterNextFn: TValue;  { %StringIteratorPrototype%.next }
  StringIterFnPublic: TValue;   { %String.prototype%[@@iterator] }
  FuncHasInstanceFn: TValue; { %Function.prototype%[@@hasInstance]: instanceof skips calling it }
  BigIntProto: TValue;
  ErrorProtoType, TypeErrorProto, RangeErrorProto, SyntaxErrorProto, ReferenceErrorProto: TValue;
  EvalErrorProto, URIErrorProto: TValue;
  ArrayIterNative: TNativeFn;

{ ---- realms (9.3) ----
  A realm's intrinsics and global environment live in threadvars while it runs: SwitchRealm saves the running
  realm's values and loads another's. The Init procedures register the threadvars that hold their realm's state
  (RealmVals, RealmPtrs, RealmInts; ignored while CreateRealm reruns them for a new realm). A function object
  carries its [[Realm]] in Pad bits 24-30: a call to a function of another realm switches to it, and the
  caller's realm comes back when the callee returns. }
const
  REALM_SHIFT = 24;
  REALM_MAX = 127;
threadvar
  CurRealm: Integer;
  { the engine has a second realm, until it ends: calls and returns go through Execute, which switches realms. The
    engine's own, not the process's: a call reads it more than once, and no other thread may set it in between }
  MultiRealm: Boolean;
  RealmInit: Boolean;    { CreateRealm is running the Init procedures for a new realm }
  IntrinsicsInit: Boolean;   { InitIntrinsics is running: a native given a prototype property is a constructor }
  { 13.2.8.4 the realm's [[TemplateMap]]: template objects by tagged-template site (an array, created on first use;
    a realm slot registered by Goccia.ObjModel) }
  TemplateCache: TValue;
var
  { the Init procedures of the intrinsics, which CreateRealm runs for a new realm (nil: no realms) }
  RealmInitProc: procedure = nil;
  { some thread profiles (Goccia.Profile): the frame pushes call ProfPushHook while its ProfileOn is set }
  ProfilingAny: Boolean = False;
  { Goccia.Profile's hooks: a frame pushed at Frames[Index] (Resume: a generator or async function resumed), and an
    instruction about to run }
  ProfPushHook: procedure(Index: Integer; Resume: Boolean) = nil;
  ProfStepHook: procedure(Fr: Pointer; PC: Integer) = nil;
threadvar
  { the host's part of a new realm (a ShadowRealm's), run in it after the intrinsics (nil: none): a CLI host leaves
    out the conformance host's extras there as in its own realm }
  RealmHostInit: procedure;
procedure RealmVals(const P: array of PValue);
procedure RealmValRange(P: PValue; N: Integer);
procedure RealmPtrs(const P: array of Pointer);
procedure RealmInts(const P: array of Pointer);
procedure SwitchRealm(R: Integer);
{ 9.3.1 InitializeHostDefinedRealm for a new realm, left as the running realm's sibling: R its index }
function CreateRealm(var R: Integer): Boolean;
{ the realm made last, NewR, whose set-up could not finish or did not fit: dropped, and Old the running realm.
  Nothing may refer to a function of it any more (Goccia.LazySetup ForgetDroppedRealms) }
procedure AbandonRealm(Old, NewR: Integer);
{ the last private name that realm R took for the prelude instruction I (XPrivateKeyAt) given back }
procedure PreludePrivGiveBack(I, R: Integer);
{ how many realms the engine has, the first one included }
function RealmCount: Integer;
{ deferred set-up code (Goccia.LazySetup, ADR 0266): F called with no arguments as the engine's set-up calls its
  preludes, wherever a script is when it runs. No limit is charged or checked meanwhile: instructions are not counted,
  the deadline waits (the run gets the time back), the memory limit, the frame bound and a host's abort request are
  held, and each is in force again once F returns. Coverage and the profile do not see it, and it has the native
  stack the error path keeps lent to it, as a realm's set-up has. A run that a limit or the host has already ended
  ends here instead (the abort pending), as at its next back edge, and F does not run; a memory refusal waiting for
  the next back edge or call waits through F and is thrown there, as without deferred set-up. F has the frames and
  registers past a script's deepest (SETUP_FRAMES, SETUP_SLOTS) on top of what the stack holds, so a first use at
  a script's deepest call runs it as the engine's start did; no compiled code runs in it. False with
  the exception pending when F did not run (Ran False) or threw. }
function RunSetup(F: TValue; var Res: TValue; var Ran: Boolean; Args: PValue = nil; ArgCount: Integer = 0): Boolean;
{ to call before anything changes for such code, or for a new realm: under GOCCIA_COMMIT_STEPS the room on the engine's
  stacks that it may take can be used from here on, and EOutOfMemory comes here when the system refuses it, not in the
  middle of a build, which cannot run again }
procedure ReserveSetupStacks;
type
  { a part of the set-up in Pascal, given Data. False with its exception pending }
  TSetupWork = function(Data: Pointer; var Res: TValue): Boolean;
{ RunSetup for Work(Data) in place of a function }
function RunSetupWork(Work: TSetupWork; Data: Pointer; var Res: TValue; var Ran: Boolean): Boolean;
type
  { what runs on this thread's engine as a host's entry begins (ActivationNow), for UnwindActivation }
  TActivation = record
    Frames, Handlers, Stack, Roots, Realm, Nesting: Integer;
  end;
function ActivationNow: TActivation;

{ ---- a thread that changes engine (Goccia.EngineSwitch) ---- }
type
  { what is counted where the native stack's bounds do not say how deep the thread is: Goccia.Core's NativeDepth, in
    its own unit (GOCCIA_HIDDEN_CALL_STACK), and activations of compiled code }
  TNesting = record
    Entries, Compiled: Integer;
  end;
function CountNesting: TNesting;
procedure SetNesting(const N: TNesting);
{ the NativeDepth an engine set up on this thread starts from (0 unless that is inside another engine's call); the one
  until now }
function SetNestingFloor(AEntries: Integer): Integer;
{ the two threadvars through which another thread stops this one's engine }
procedure StopWords(out AInterrupt, AFrameLimit: PLongInt);
{ the running engine's threadvars were copied and it is about to leave the thread: its deadline and its abort handle
  stop it at the copies of the two words from now on }
procedure StopsLeaveThread(AInterrupt, AFrameLimit: PLongInt);
{ the reverse, once its threadvars are back; AInterrupt is the copy that they were taken from }
procedure StopsTakeThread(AInterrupt: PLongInt);

{ an exception of the host's (its console, a native function of its) left the engine through the script that called it:
  the calls it cut short end here, as those an uncaught error leaves do, with no handler or finally block run }
procedure UnwindActivation(const Kept: TActivation);
{ whether a function of a script's was called since MarkCalls, by code of the host's }
procedure MarkCalls;
function CallsSinceMark: Boolean;
{ Top past the register bound every call checks (STACK_MAX, more while RunSetup runs F) }
function ValueStackFull(Top: Integer): Boolean; noinline;
{ V appended to the running realm's list of the intrinsics preludes register (MapIntrinsic maps one realm's to
  another's by place); Goccia.LazySetup holds a deferred build's place with its group }
procedure AppendIntrinsicRaw(V: TValue);
function FnRealm(O: PObj): Integer; inline;
{ 7.3.24 GetFunctionRealm }
function GetFunctionRealm(F: TValue; var R: Integer): Boolean;
{ V, an intrinsic of realm FromR, as the same intrinsic of realm ToR (V itself when it is none) }
function MapIntrinsic(V: TValue; FromR, ToR: Integer): TValue;
{ 10.1.14 GetPrototypeFromConstructor: C's prototype property, else Default (an intrinsic of the running realm)
  as the intrinsic of C's realm }
function GetPrototypeFromConstructor(C, Default: TValue; var P: TValue): Boolean;
{ the optimizing tier's inlined frames in frame I while an embedded instruction of theirs runs (a call out of them, a
  getter): their number, and inlined frame J's (0 the outermost) closure, template, value-stack base and argument
  count; the instruction flushed their registers and its non-strict frames' changed parameters to the value stack }
function InlinedFrameCount(I: Integer): Integer;
procedure InlinedFrame(I, J: Integer; out Closure: TValue; out Tpl: PFuncTemplate; out Base, Argc: Integer);

{ calls of this unit's procedural threadvars through a local copy (see the implementation's note) }
function CallLazyCompileHook(T: PFuncTemplate): Boolean;
function CallRegExpValidateHook(const Pattern, Flags: UnicodeString; LimitIsError: Boolean;
  out Transient: Boolean): UnicodeString;

implementation

uses
  {$IFDEF LINUX}Syscall, {$ENDIF}Classes, Goccia.NumericText, Goccia.Coverage, Goccia.Error.Messages,
  Goccia.Error.OffByDefault, Goccia.Error.Suggestions, Goccia.NativeLimits, Goccia.ThreadCleanupRegistry, Goccia.EngineFault, Goccia.DiagnosticPaths,
  Goccia.LazySetup, Goccia.NumberExponentiation, Goccia.NumberRemainder,
  Goccia.NumberBits, Goccia.ThreadState, Goccia.TimingUtils;

const
  SMALL_ELEMENTS = 496;   { with its header, less than a sixteenth of the smallest nursery a limit leaves (64 KiB) }

{ FPC 3.3.1 writes a call of a procedural threadvar as a direct call of the variable in its GNU assembler output
  (`call U_$...`, for the AFL build, -Aas): called through a local copy, it is called through a register }
function CallLazyCompileHook(T: PFuncTemplate): Boolean;
var H: function(T: PFuncTemplate): Boolean;
begin
  H := LazyCompileHook;
  Result := H(T);
end;

function CallRegExpValidateHook(const Pattern, Flags: UnicodeString; LimitIsError: Boolean;
  out Transient: Boolean): UnicodeString;
var
  H: function(const Pattern, Flags: UnicodeString; LimitIsError: Boolean;
    out Transient: Boolean): UnicodeString;
begin
  H := RegExpValidateHook;
  Result := H(Pattern, Flags, LimitIsError, Transient);
end;

function CallRegExpCreateHook(Pattern: PStr; FlagsMask: Integer; var Res: TValue): Boolean;
var H: function(Pattern: PStr; FlagsMask: Integer; var Res: TValue): Boolean;
begin
  H := RegExpCreateHook;
  Result := H(Pattern, FlagsMask, Res);
end;

function CallAsyncStartHook(G: TValue): TValue;
var H: function(G: TValue): TValue;
begin
  H := AsyncStartHook;
  Result := H(G);
end;

function CallAsyncGenStartHook(G: TValue): TValue;
var H: function(G: TValue): TValue;
begin
  H := AsyncGenStartHook;
  Result := H(G);
end;

function CallAsyncFromSyncHook(It, NextM: TValue; var Res: TValue): Boolean;
var H: function(It, NextM: TValue; var Res: TValue): Boolean;
begin
  H := AsyncFromSyncHook;
  Result := H(It, NextM, Res);
end;

procedure CallRealmHostInit;
var H: procedure;
begin
  H := RealmHostInit;
  H;
end;

{ False, nothing done, when no hook is set }
function CallMapSetIterHook(V: TValue; var It, NextM: TValue): Boolean;
var H: function(V: TValue; var It, NextM: TValue): Boolean;
begin
  H := MapSetIterHook;
  Result := Assigned(H) and H(V, It, NextM);
end;


{ ---------------- execution limits ---------------- }

type
  {$IFDEF GOCCIA_NO_THREADS}
  { the deadline, on a host without threads: the run looks at the clock itself (PollLimitTimer, from the instruction
    counter's slow path and the waits' deadline checks) and interrupts itself through Interrupt and FrameLimit as the
    timer thread does }
  TLimitTimer = class
    Deadline: QWord;
    { the run's own deadline, and the end that Deadline is never past, 0 for none (LimitEndsBy) }
    Own, EndsBy: QWord;
    { the deadline it last fired at }
    Fired: QWord;
    PInterrupt: PLongInt;
    PFrameLimit: PInteger;
  end;
  {$ELSE}
  { waits until the deadline, then interrupts the engine thread through its Interrupt and FrameLimit, and wakes the
    wait it is in (RunWait). macOS delays a plain timed wait on purpose (on hosted macOS CI runners up to 150 ms past
    its time, and more in a process at background priority: ADR 0281 has the kernel's rule), so there this thread
    sleeps on a kqueue timer marked critical, which the system barely delays (KQ, ADR 0314). Where the system has
    none, or no kqueue can be made, it sleeps on Wake. The engine thread also fires a passed deadline itself where
    it looks at the clock (FireLimitTimerIfDue). It is a thread of the system unit's (BeginThread) and not a TThread,
    whose WaitFor cannot simply wait for the thread's end on the main thread (EndLimitTimer) }
  TLimitTimer = class
    Thread: TThreadID;
    { set by the engine's thread, which then wakes this one: the thread ends }
    Stopping: Boolean;
    Deadline: QWord;
    { the engine thread's alone: the run's own deadline, and the end that Deadline is never past, 0 for none
      (LimitEndsBy) }
    Own, EndsBy: QWord;
    { the deadline last fired, by this thread or by the engine's: this thread then waits for a new one
      (LimitsSetDeadline) rather than exit }
    Fired: QWord;
    { tests only (LimitTimerHoldBackMs): the milliseconds past its deadline this thread fires at }
    Lag: QWord;
    { held by one thread at a time. This thread holds it while it reads the deadline and writes when it looks next,
      and while it makes its stores, which it makes only for a deadline it finds unchanged with the lock held. The
      engine's thread holds it while it takes a kept timer, moves the deadline or takes it away. So a deadline that
      has been moved is never fired, however late this thread runs (MoveLimitTimer, ADR 0285), and one of an ended
      run is not either (StopLimitTimer, ADR 0327). The engine's thread also holds it while it sets or clears
      RunWait (WaitForRunEvent), and where it reads the interrupt again after raising its frame bound (RestoreStops) }
    Lock: TRTLCriticalSection;
    PInterrupt: PLongInt;
    PFrameLimit: PInteger;
    Wake: PRTLEvent;
    { when this thread looks at the deadline again by itself (High(QWord): it does not), written with the lock held
      before each nap: a deadline moved to a later time wakes nobody }
    LooksAt: QWord;
    {$IFDEF GOCCIA_KEEPS_LIMIT_TIMERS}
    { the next timer that waits for a run (IdleLimitTimers) }
    NextIdle: TLimitTimer;
    {$ENDIF}
    { the event the engine's thread waits on while it waits for something else (WaitForRunEvent), nil when it waits
      for nothing: set with the lock held, and set by this thread's fire, so the wait ends at the fire and not at
      the end of its slice, whose timed wait the system may delay as it delays this thread's }
    RunWait: PRTLEvent;
    {$IFDEF DARWIN}
    { the kqueue this thread sleeps on, with its critical timer and the user event that wakes it; -1 when none could
      be made, and then this thread sleeps on Wake }
    KQ: LongInt;
    {$ENDIF}
    { what the thread runs until Stopping }
    procedure Execute;
    { asleep until woken (WakeUp), or at most Ms milliseconds when Ms is above 0 }
    procedure Nap(Ms: QWord);
    { wakes this thread from its nap, or makes its next nap return at once }
    procedure WakeUp;
  end;
  {$ENDIF}

{$IFDEF GOCCIA_KEEPS_LIMIT_TIMERS}
const
  { the timers kept for the runs to come, in the process: past that many, a timer ends with its run }
  IDLE_LIMIT_TIMERS_MAX = 32;

var
  IdleLimitTimers: TLimitTimer;
  IdleLimitTimerCount: Integer;
  { the process they were kept in: a child made by a plain fork has the list and none of its threads }
  IdleLimitTimersProcess: SizeUInt;
  IdleLimitTimersLock: TRTLCriticalSection;
{$ENDIF}

const
  { the collections one refusal may take to find what the script holds, one for each stretch of script calls it leaves
    uncaught, and the last one in the place of any further ones }
  MEM_SETTLES_MAX = 8;

threadvar
  LimitTimer: TLimitTimer;
  LimitTimeoutMs: Int64;
  {$IFDEF GOCCIA_NO_THREADS}
  { the deadline is polled from the instruction counter's slow path (CountForDeadline), which then runs at least every
    DEADLINE_POLL_UNITS: InstrBank holds the units of the budget not yet in InstrLeft. InstrForDeadline: the counter
    runs only for the deadline, with no instruction limit or measurement to report }
  DeadlinePolled, InstrForDeadline: Boolean;
  InstrBank: Int64;
  {$ENDIF}
  { the heap and external bytes a full collection left over HeapCeiling (the memory limit's message) }
  LimitHeapBytes: Int64;
  { MemoryRefusalCount's }
  MemRefusals: Int64;
  { the reservation whose refusal ended the run (NoteReserveRefusal), 0 when a collection that left the heap over
    HeapCeiling did: the memory limit's message names it instead }
  LimitRefusedBytes: Int64;
  { the host abort's message (AbortKind 4) }
  HostAbortText: UnicodeString;
  HostAbortCeiling: Boolean;
  { the memory limit's catchable refusal (ADR 0185): a full collection left the heap over HeapCeiling, and the next
    back edge or call throws a RangeError the script can catch (MemRefusePending). A reservation that does not fit
    after a collection that ended within the limit counts the same way once its refusal reaches the script
    (NoteReserveRefusal). MemStrikes is how many refusals in a row the script met without letting go of anything in
    between (JudgeMemoryRefusal): at the MEM_STRIKES_MAXth the limit ends the run as a spent one (AbortKind 3). MemLack
    is how many bytes the refused request was short of.
    What the script holds is known where the refusal reaches one of its frames, once the built-ins it was refused in
    have let go of their own memory, or when the next job starts, if it reached none (SettleMemoryRefusal): until then
    MemUnsettled is set. It is judged against the row as it was before (MemStrikesBefore, MemLeast). MemSettles: how
    often it was measured so far, once in each stretch of script calls it left (MemSettledStop: the activation of the
    last one, its bottom frame; MemCrossed: the engine's JavaScript had the error since). MemHeldAt: what the script held
    at each of these, and MemLeast the least of the row's refusals before it, each compared with its own kind, since the
    frames still there differ (0: none). MemMarkHeld and
    MemMarkLack: what the script held and the request lacked at the refusal whose cells HeapHeldMark marked
    (MemMarkLack 0: none); MemLetGo: the script has let go of enough of them since. MemDelivering: the refusal's error
    is being made, or what the script holds is being measured (neither refuses again) }
  MemRefusePending, MemDelivering, MemUnsettled, MemLetGo, MemCrossed: Boolean;
  { what the script held at the last refusals, the newest first, where each was measured first (0: none) }
  MemHeldLast: array[1..3] of Int64;
  MemLack, MemMarkHeld, MemMarkLack: Int64;
  MemHeldAt, MemLeast: array[1..MEM_SETTLES_MAX] of Int64;
  MemStrikes, MemStrikesBefore, MemSettles, MemSettledStop: Integer;
  { the refused reservation's size, for the message if this refusal ends the run (0: a collection's refusal) }
  MemRefusedBytes: Int64;

type
  TRunAbortSignal = class(TInterfacedObject, IRunAbortSignal, IGocciaAbortHandle)
  private
    FLock: TRTLCriticalSection;
    FRequested: LongInt;
    FInterrupt, FFrameLimit: PLongInt;
    FWaitEvent: PRTLEvent;
    { its lock is only ever taken inside this one's }
    FInner: IRunAbortSignal;
    procedure Publish;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Request;
    procedure Bind(AInterrupt, AFrameLimit: PLongInt);
    function Unbind: Boolean;
    function Requested: Boolean;
    procedure Restore;
    procedure Wait(AEvent: PRTLEvent; ATimeoutMs: Cardinal);
    function PassTo(const AInner: IRunAbortSignal): IRunAbortSignal;
  end;

threadvar
  ActiveRunAbort: IRunAbortSignal;

constructor TRunAbortSignal.Create;
begin
  inherited Create;
  InitCriticalSection(FLock);
end;

destructor TRunAbortSignal.Destroy;
begin
  DoneCriticalSection(FLock);
  inherited Destroy;
end;

procedure TRunAbortSignal.Publish;
begin
  if (FInterrupt = nil) or (FRequested = 0) then Exit;
  { Interrupt first, and a barrier before the frame bound: a call that finds the frame bound at 0 reads Interrupt
    next (XFrameOverflow, a read barrier between its two reads) and must find it set, or it throws an ordinary
    RangeError that the script can catch. The exchange alone orders nothing after it on every processor: arm64's is
    a plain swap, or a load and store pair, with no barrier }
  InterlockedExchange(FInterrupt^, 1);
  System.WriteBarrier;
  InterlockedExchange(FFrameLimit^, 0);
  if FWaitEvent <> nil then RTLEventSetEvent(FWaitEvent);
end;

{ without try, though nothing here raises: it writes a thread variable, and a host's thread that only stops engines must
  have none of the runtime's (goccia_stop) }
procedure TRunAbortSignal.Request;
begin
  EnterCriticalSection(FLock);
  InterlockedExchange(FRequested, 1);
  Publish;
  if FInner <> nil then FInner.Request;
  LeaveCriticalSection(FLock);
end;

procedure TRunAbortSignal.Bind(AInterrupt, AFrameLimit: PLongInt);
begin
  EnterCriticalSection(FLock);
  try
    FInterrupt := AInterrupt;
    FFrameLimit := AFrameLimit;
    Publish;
  finally
    LeaveCriticalSection(FLock);
  end;
end;

function TRunAbortSignal.Unbind: Boolean;
begin
  EnterCriticalSection(FLock);
  try
    FInterrupt := nil;
    FFrameLimit := nil;
    Result := FRequested <> 0;
  finally
    LeaveCriticalSection(FLock);
  end;
end;

function TRunAbortSignal.Requested: Boolean;
begin
  Result := InterlockedCompareExchange(FRequested, 0, 0) <> 0;
end;

procedure TRunAbortSignal.Restore;
begin
  EnterCriticalSection(FLock);
  try
    Publish;
  finally
    LeaveCriticalSection(FLock);
  end;
end;

procedure TRunAbortSignal.Wait(AEvent: PRTLEvent; ATimeoutMs: Cardinal);
begin
  EnterCriticalSection(FLock);
  try
    if FRequested <> 0 then Exit;
    FWaitEvent := AEvent;
  finally
    LeaveCriticalSection(FLock);
  end;
  try
    RTLEventWaitFor(AEvent, ATimeoutMs);
  finally
    EnterCriticalSection(FLock);
    try
      FWaitEvent := nil;
    finally
      LeaveCriticalSection(FLock);
    end;
  end;
end;

function TRunAbortSignal.PassTo(const AInner: IRunAbortSignal): IRunAbortSignal;
begin
  EnterCriticalSection(FLock);
  try
    Result := FInner;
    FInner := AInner;
    if (FRequested <> 0) and (AInner <> nil) then AInner.Request;
  finally
    LeaveCriticalSection(FLock);
  end;
end;

{ the wait of the engine's thread for another thread's event, which the timer's fire ends (RunWait): a wait sliced to
  the next look at the interrupt then ends at the fire, not at the end of its slice. Registered with the timer's
  lock held, where the timer thread fires: a fire made before the registration has fired the deadline in force and
  set the interrupt, so there is nothing to wait for, and one made after it sets the event }
{$IFNDEF GOCCIA_NO_THREADS}
function WaitWithTimer(T: TLimitTimer; AEvent: PRTLEvent): Boolean;
begin
  EnterCriticalSection(T.Lock);
  Result := not ((T.Fired = T.Deadline) and (Interrupt <> 0));
  if Result then T.RunWait := AEvent;
  LeaveCriticalSection(T.Lock);
end;
{$ENDIF}

procedure WaitForRunEvent(AEvent: PRTLEvent; ATimeoutMs: Cardinal);
{$IFNDEF GOCCIA_NO_THREADS}
var T: TLimitTimer;
{$ENDIF}
begin
  {$IFDEF GOCCIA_NO_THREADS}
  { no other thread can set the event on a host without threads, and its events do not wait: the time passes asleep
    (the callers' slices end at the run's deadline) }
  Sleep(ATimeoutMs);
  {$ELSE}
  T := LimitTimer;
  if T = nil then
  begin
    { no deadline: the wait as it was before the timer took part }
    if ActiveRunAbort = nil then RTLEventWaitFor(AEvent, ATimeoutMs)
    else ActiveRunAbort.Wait(AEvent, ATimeoutMs);
    Exit;
  end;
  if not WaitWithTimer(T, AEvent) then
  begin
    { the deadline in force has fired, and the caller sees the interrupt at its next look. A caller that waits on
      without looking at it (a provider's download, which only its own deadline or the host's abort ends) waits in
      pieces of a millisecond, so it does not spin }
    if ATimeoutMs > 1 then ATimeoutMs := 1;
    if ActiveRunAbort = nil then RTLEventWaitFor(AEvent, ATimeoutMs)
    else ActiveRunAbort.Wait(AEvent, ATimeoutMs);
    Exit;
  end;
  try
    if ActiveRunAbort = nil then RTLEventWaitFor(AEvent, ATimeoutMs)
    else ActiveRunAbort.Wait(AEvent, ATimeoutMs);
  finally
    EnterCriticalSection(T.Lock);
    T.RunWait := nil;
    LeaveCriticalSection(T.Lock);
  end;
  {$ENDIF}
end;

function NewRunAbortSignal: IRunAbortSignal;
begin
  Result := TRunAbortSignal.Create;
end;

threadvar
  { thread-owned: how deep the engine is that the running one is used inside of (SetNestingFloor) }
  NestingFloor: Integer;
  { thread-owned: attaching a clone must preserve an enclosing setup on the calling thread }
  JitSetupDepth: Integer;
  { thread-owned: a host sets it for the thread (JitInterpretThread), before or between its engines }
  JitInterpretOnly: Boolean;

{ Recheck eligibility whenever the thread, setup state or run restrictions change. }
function JitBlockedNow: Boolean; forward;

function BeginJitSetup: Boolean;
begin
  Result := JitBlocked;
  Inc(JitSetupDepth);
  JitBlocked := True;
end;

procedure EndJitSetup(WasBlocked: Boolean);
begin
  Dec(JitSetupDepth);
  { A limit may have been armed or an interrupt raised inside the install. }
  JitBlocked := WasBlocked or (Interrupt <> 0) or JitBlockedNow;
end;

procedure BeginRunAbort(const ASignal: IRunAbortSignal);
begin
  if ActiveRunAbort <> nil then raise Exception.Create('A run abort handle is already active on this thread');
  ActiveRunAbort := ASignal;
  ActiveRunAbort.Bind(@Interrupt, @FrameLimit);
  JitBlocked := JitBlockedNow;
end;

function EndRunAbort: Boolean;
begin
  Result := ActiveRunAbort.Unbind;
  ActiveRunAbort := nil;
  if Result then LimitsDisarm
  else JitBlocked := JitBlockedNow;
end;

function RunAbortArmed: Boolean;
begin
  Result := ActiveRunAbort <> nil;
end;

function RunAbortRequested: Boolean;
begin
  Result := (ActiveRunAbort <> nil) and ActiveRunAbort.Requested;
end;

function RunAbortSignal: IRunAbortSignal;
begin
  Result := ActiveRunAbort;
end;

procedure RestoreRunAbort; inline;
begin
  if ActiveRunAbort <> nil then ActiveRunAbort.Restore;
end;

{ what another thread stopped the run with, in force again after a write that raised the frame bound. Such a write
  follows a look at the interrupt, and a stop published between the two has its frame bound of 0 overwritten: the
  interrupt is then set over a positive frame bound, which no call notices, and the run goes on to its next back
  edge. A host's abort request is published again by its signal, under the signal's lock. The timer's fire is not a
  request that can be published again, so the interrupt is read again with the timer's lock held, where the timer
  thread makes its stores (ADR 0285): a fire made before the lock was taken is seen here and its frame bound
  dropped again, and one made after it stores after the write. A host without threads has no thread that could
  publish either }
procedure RestoreStops;
{$IFNDEF GOCCIA_NO_THREADS}
var T: TLimitTimer;
{$ENDIF}
begin
  RestoreRunAbort;
  {$IFNDEF GOCCIA_NO_THREADS}
  T := LimitTimer;
  if T = nil then Exit;
  EnterCriticalSection(T.Lock);
  if Interrupt <> 0 then FrameLimit := 0;
  LeaveCriticalSection(T.Lock);
  {$ENDIF}
end;

{ what FrameLimit is while no stop holds it at 0 }
function FrameBound: Integer; inline;
begin
  Result := FrameLimitBase;
  {$IFDEF GOCCIA_COMMIT_STEPS}
  if FrameCap < Result then Result := FrameCap;
  {$ENDIF}
end;

{ the frame bound at its base again, unless a stop holds it at 0; a stop another thread publishes between the look
  at the interrupt and the write is in force again afterwards (RestoreStops), so the frame bound is 0 while the
  interrupt is set }
procedure RaiseFrameBound(Where: TFrameBoundWrite);
begin
  if Interrupt = 0 then
  begin
    { tests only: a stop published from here is inside the window }
    if Assigned(FrameBoundWindowHook) then FrameBoundWindowHook(Where);
    FrameLimit := FrameBound;
  end;
  RestoreStops;
end;

const
  { InstrLeft while nothing counts instructions: compiled code skips its charges then, but the units its exits give
    back still land here, so it sits far from both ends }
  INSTR_UNCOUNTED = High(Int64) div 2;
  MEM_STRIKES_MAX = 8;
  { what each round of a script makes for its call and drops, a closure or a list of arguments, is less than this }
  MEM_ROUND_BYTES = 1024;
  { a refusal at a safe point: how far the heap is over the limit says nothing of how few bytes would have been enough }
  MEM_LACK_UNKNOWN = 1;
  { a refusal met at a call this deep is the call stack's: reported as a stack overflow at the call }
  MEM_STACK_DEPTH = 1024;

procedure RefusalError(E: TValue; const Suggestion: UnicodeString);
begin
  SetErrorHostSuggestion(E, Suggestion);
  if IsObject(E) and (ObjOf(E)^.OKind = okError) then ObjOf(E)^.OFlags := ObjOf(E)^.OFlags or ofRefusal;
end;

{ a pending refusal, thrown now as the catchable RangeError: AtCall at a call, which a deep stack makes a stack
  overflow. False when a deadline has passed meanwhile, the timeout's abort then going first }
function DeliverMemoryRefusal(AtCall: Boolean): Boolean; noinline;
var E: TValue;
begin
  MemRefusePending := False;
  InterLockedExchange(Interrupt, 0);
  RaiseFrameBound(fbwMemoryRefusal);
  if Interrupt <> 0 then Exit(False);
  { the timer's stores: Interrupt is set after the deadline passes, so a deadline past now set it, or is about to }
  if (LimitTimer <> nil) and (GetTickMilliseconds >= LimitTimer.Deadline) then
  begin
    InterLockedExchange(Interrupt, 1);
    FrameLimit := 0;
    Exit(False);
  end;
  MemDelivering := True;
  try
    if AtCall and (FrameTop >= MEM_STACK_DEPTH) then
    begin
      ThrowError('RangeError', 'Maximum call stack size exceeded');
      E := Pending;
      RefusalError(E, SSuggestStackMemoryLimitExceeded);
    end
    else
    begin
      ThrowError('RangeError', SErrorMemoryLimitExceeded);
      E := Pending;
      RefusalError(E, SSuggestMemoryLimitExceeded);
    end;
  finally
    MemDelivering := False;
  end;
  Result := True;
end;

{$IFNDEF GOCCIA_NO_THREADS}
{$IFDEF DARWIN}
type
  { struct kevent of <sys/event.h>, the same on 64-bit arm and x86 }
  TKEvent = record
    Ident: PtrUInt;
    Filter: SmallInt;
    Flags: Word;
    FFlags: LongWord;
    Data: PtrInt;
    UData: Pointer;
  end;
  PKEvent = ^TKEvent;

const
  EVFILT_TIMER = -7;
  EVFILT_USER = -10;
  EV_ADD = $0001;
  EV_ONESHOT = $0010;
  EV_CLEAR = $0020;
  EV_ERROR = $4000;
  NOTE_TRIGGER = $01000000;
  { the timer is coalesced as little as the system can (<sys/event.h>: "minimal timer coalescing"), whatever the
    thread's latency tier, the process's priority or the user idle level: on hosted CI runners it woke a median of
    0.3 ms late where a plain timed wait woke up to 150 ms late, 200 ms at background priority (ADR 0314) }
  NOTE_CRITICAL = $00000020;
  { the identifiers of the timer's two events in its kqueue }
  KQ_WAKE = 1;
  KQ_TIMER = 2;

function kqueue: LongInt; cdecl; external 'c' name 'kqueue';
function kevent(AKQ: LongInt; AChanges: PKEvent; ANChanges: LongInt; AEvents: PKEvent; ANEvents: LongInt;
  ATimeout: Pointer): LongInt; cdecl; external 'c' name 'kevent';

procedure SetKEvent(out E: TKEvent; AIdent: PtrUInt; AFilter: SmallInt; AFlags: Word; AFFlags: LongWord;
  AData: PtrInt);
begin
  E.Ident := AIdent;
  E.Filter := AFilter;
  E.Flags := AFlags;
  E.FFlags := AFFlags;
  E.Data := AData;
  E.UData := nil;
end;

{ the timer's kqueue, with the user event that wakes it registered, closed when the child of an exec starts; -1
  when the system makes none (no file descriptor left), and the timer then naps on its event }
function MakeTimerQueue: LongInt;
var Change: TKEvent;
begin
  if LimitTimerPlainWait then Exit(-1);
  Result := kqueue;
  if Result < 0 then Exit(-1);
  SetKEvent(Change, KQ_WAKE, EVFILT_USER, EV_ADD or EV_CLEAR, 0, 0);
  if (FpFcntl(Result, F_SETFD, FD_CLOEXEC) < 0) or (kevent(Result, @Change, 1, nil, 0, nil) < 0) then
  begin
    FpClose(Result);
    Result := -1;
  end;
end;
{$ENDIF}

const
  { the longest nap: a deadline further off is looked at again a day later. The system refuses a kqueue timer of
    about 2e13 ms (ERANGE), and the plain wait takes a 32-bit timeout }
  NAP_MAX_MS = 86400000;

procedure TLimitTimer.Nap(Ms: QWord);
{$IFDEF DARWIN}
var Change, Got: TKEvent; Got1: LongInt;
{$ENDIF}
begin
  if Ms > NAP_MAX_MS then Ms := NAP_MAX_MS;
  {$IFDEF DARWIN}
  if KQ >= 0 then
  begin
    { until the wake, or the critical timer: one shot, in milliseconds, set again by each nap that has one. A
      timer left from a nap the wake ended can end a later nap early, which the caller's loop takes as a look
      at the clock, and so does a signal (EINTR). A kqueue that refuses the nap leaves it to the plain wait on
      the event, which the wake sets too, so the thread neither spins nor misses a wake }
    if Ms = 0 then Got1 := kevent(KQ, nil, 0, @Got, 1, nil)
    else
    begin
      SetKEvent(Change, KQ_TIMER, EVFILT_TIMER, EV_ADD or EV_ONESHOT, NOTE_CRITICAL, PtrInt(Ms));
      Got1 := kevent(KQ, @Change, 1, @Got, 1, nil);
    end;
    if ((Got1 >= 0) or (fpgeterrno = ESysEINTR)) and ((Got1 <> 1) or (Got.Flags and EV_ERROR = 0)) then Exit;
  end;
  {$ENDIF}
  if Ms = 0 then RTLEventWaitFor(Wake) else RTLEventWaitFor(Wake, Ms);
end;

procedure TLimitTimer.WakeUp;
{$IFDEF DARWIN}
var Change: TKEvent;
{$ENDIF}
begin
  {$IFDEF DARWIN}
  if KQ >= 0 then
  begin
    SetKEvent(Change, KQ_WAKE, EVFILT_USER, 0, NOTE_TRIGGER, 0);
    kevent(KQ, @Change, 1, nil, 0, nil);
  end;
  {$ENDIF}
  { also with a kqueue: a nap the kqueue refused waits on the event (Nap). A set left over ends a later plain nap
    early, which the caller's loop takes as a look at the clock }
  RTLEventSetEvent(Wake);
end;

procedure TLimitTimer.Execute;
var Now, D, Due, Since: QWord; Waits: LongInt;
begin
  while not Stopping do
  begin
    EnterCriticalSection(Lock);
    D := Deadline;
    if D = Fired then Due := High(QWord) else Due := D + Lag;
    LooksAt := Due;
    LeaveCriticalSection(Lock);
    if Due = High(QWord) then
    begin
      { fired, or between two runs: asleep until a later deadline or the stop }
      Nap(0);
      Continue;
    end;
    Now := GetTickMilliseconds;
    if Now >= Due then
    begin
      { tests only (LimitTimerHoldsFire): the fire waits for the stop or for the deadline to move }
      if LimitTimerHoldsFire then
      begin
        InterLockedExchange(LimitTimerHolding, 1);
        while not Stopping and (Deadline = D) do Nap(0);
      end;
      { one of the two threads at a time: the engine's holds the lock while it moves the deadline }
      Waits := LimitTimerMoveWaits;
      EnterCriticalSection(Lock);
      { the deadline is still the one that came due: read with the lock held, where the engine's thread does not
        write it }
      if Deadline = D then
      begin
        { tests only (LimitTimerKeepsLockMs): the stores wait, the lock held, until a move waits for it }
        if LimitTimerKeepsLockMs <> 0 then
        begin
          InterLockedExchange(LimitTimerHolding, 2);
          Since := GetTickMilliseconds;
          while not Stopping and (LimitTimerMoveWaits = Waits) and
            (GetTickMilliseconds - Since < LimitTimerKeepsLockMs) do Sleep(1);
        end;
        { Interrupt first, and a barrier before the frame bound: a call that sees the frame bound at 0 must see
          Interrupt set, or it throws an ordinary RangeError that the script can catch. The exchange alone orders
          nothing after it on every processor (arm64's is a plain swap) }
        InterLockedExchange(PInterrupt^, 1);
        System.WriteBarrier;
        PFrameLimit^ := 0;
        Fired := D;
        LimitTimerFiredLateMs := Int64(Now - D);
        { the engine's thread waits for something else: the wait ends now, and its caller sees the interrupt }
        if RunWait <> nil then RTLEventSetEvent(RunWait);
      end;
      LeaveCriticalSection(Lock);
      { tests only: this thread is past its stores for that deadline, made or not }
      if LimitTimerHoldsFire or (LimitTimerKeepsLockMs <> 0) then InterLockedExchange(LimitTimerHolding, 0);
      Continue;
    end;
    Nap(Due - Now);
  end;
end;

{ the timer thread's body. Nothing it calls raises, and it catches nothing: a fault in it ends the process, where a
  TThread would keep it and leave the run without its deadline }
function RunLimitTimer(Timer: Pointer): PtrInt;
begin
  TLimitTimer(Timer).Execute;
  Result := 0;
end;
{$ENDIF}

{ the timer's firing by the engine's own thread once the deadline has passed by the clock: Interrupt first, then the
  frame bound, in the timer thread's order. A timer thread that wakes later finds the deadline fired and waits for
  the next one }
procedure FireLimitTimerIfDue;
var T: TLimitTimer; D: QWord;
begin
  T := LimitTimer;
  if T = nil then Exit;
  D := T.Deadline;
  if (D = T.Fired) or (GetTickMilliseconds < D) then Exit;
  InterLockedExchange(T.PInterrupt^, 1);
  T.PFrameLimit^ := 0;
  T.Fired := D;
end;

{ where the run checks its own deadline because no timer thread does (GOCCIA_NO_THREADS) }
procedure PollLimitTimer; inline;
begin
  {$IFDEF GOCCIA_NO_THREADS}
  FireLimitTimerIfDue;
  {$ENDIF}
end;

procedure PollDeadline;
begin
  PollLimitTimer;
end;

{$IFDEF GOCCIA_NO_THREADS}
procedure CountForDeadline; forward;
{$ENDIF}

{$IFNDEF GOCCIA_NO_THREADS}
{ frees a timer whose thread has ended or was never made }
procedure FreeLimitTimer(T: TLimitTimer; HasLock: Boolean);
begin
  if T.Wake <> nil then RTLEventDestroy(T.Wake);
  if HasLock then DoneCriticalSection(T.Lock);
  {$IFDEF DARWIN}
  if T.KQ >= 0 then FpClose(T.KQ);
  {$ENDIF}
  T.Free;
end;

{ the engine's thread takes the timer's lock }
procedure LockLimitTimer(T: TLimitTimer);
begin
  if TryEnterCriticalSection(T.Lock) = 0 then
  begin
    { the timer thread is at its stores: counted for the tests (LimitTimerKeepsLockMs) }
    InterLockedIncrement(LimitTimerMoveWaits);
    EnterCriticalSection(T.Lock);
  end;
end;

{ whether the timer thread sleeps past a deadline, which must then wake it: one that looks sooner finds it by itself.
  Read with the timer's lock held }
function SleepsPast(T: TLimitTimer; ADeadline: QWord): Boolean; inline;
begin
  Result := T.LooksAt > ADeadline + T.Lag;
end;
{$ENDIF}

{ the timer given a deadline Ms from now, which ends what this thread's engine runs }
procedure AimLimitTimer(T: TLimitTimer; Ms: Int64);
begin
  T.PInterrupt := @Interrupt;
  T.PFrameLimit := @FrameLimit;
  {$IFNDEF GOCCIA_NO_THREADS}T.Lag := LimitTimerHoldBackMs;{$ENDIF}
  T.EndsBy := 0;
  T.Own := GetTickMilliseconds + QWord(Ms);
  T.Deadline := T.Own;
end;

{$IFDEF GOCCIA_KEEPS_LIMIT_TIMERS}
{ a timer whose run has ended, or nil }
function TakeIdleLimitTimer: TLimitTimer;
begin
  EnterCriticalSection(IdleLimitTimersLock);
  if IdleLimitTimersProcess <> SizeUInt(GetProcessID) then
  begin
    IdleLimitTimersProcess := SizeUInt(GetProcessID);
    IdleLimitTimers := nil;
    IdleLimitTimerCount := 0;
  end;
  Result := IdleLimitTimers;
  if Result <> nil then
  begin
    IdleLimitTimers := Result.NextIdle;
    Result.NextIdle := nil;
    Dec(IdleLimitTimerCount);
  end;
  LeaveCriticalSection(IdleLimitTimersLock);
end;

{ False when enough of them wait already }
function KeepIdleLimitTimer(T: TLimitTimer): Boolean;
begin
  EnterCriticalSection(IdleLimitTimersLock);
  Result := IdleLimitTimerCount < IDLE_LIMIT_TIMERS_MAX;
  if Result then
  begin
    T.NextIdle := IdleLimitTimers;
    IdleLimitTimers := T;
    Inc(IdleLimitTimerCount);
  end;
  LeaveCriticalSection(IdleLimitTimersLock);
end;
{$ENDIF}

{ the timer started for a deadline Ms from now, or on a host without threads its deadline set for the run to poll
  (CountForDeadline). The engine's thread holds the timer only once its event, its lock and its thread are made:
  making any of them can fail, and the end of a timer joins its thread (EndLimitTimer).
  An event that comes back nil was not made: Windows reports it so and raises nothing, and a thread that waits on
  nil does not sleep. On macOS the timer also gets its kqueue; one the system cannot make (no file descriptor left)
  fails nothing: the timer then naps on its event, as late as the system wakes that }
procedure StartLimitTimer(Ms: Int64);
var
  T: TLimitTimer;
  {$IFNDEF GOCCIA_NO_THREADS}
  Made, Locks: Boolean;
  {$ENDIF}
  {$IFDEF GOCCIA_KEEPS_LIMIT_TIMERS}
  Sooner: Boolean;
  {$ENDIF}
begin
  {$IFDEF GOCCIA_KEEPS_LIMIT_TIMERS}
  { a timer whose run has ended has no deadline and makes no store until it is given one }
  if (LimitTimerFailsStart = 0) and not LimitTimersEnd then
  begin
    T := TakeIdleLimitTimer;
    if T <> nil then
    begin
      LockLimitTimer(T);
      AimLimitTimer(T, Ms);
      Sooner := SleepsPast(T, T.Deadline);
      LeaveCriticalSection(T.Lock);
      LimitTimer := T;
      if Sooner then T.WakeUp;
      Exit;
    end;
  end;
  {$ENDIF}
  T := TLimitTimer.Create;
  AimLimitTimer(T, Ms);
  {$IFDEF GOCCIA_NO_THREADS}
  LimitTimer := T;
  CountForDeadline;
  {$ELSE}
  {$IFDEF DARWIN}
  T.KQ := -1;
  {$ENDIF}
  Made := False;
  Locks := False;
  try
    T.Wake := RTLEventCreate;
    { tests only (LimitTimerFailsStart): 1 no event was made, 2 the lock cannot be made, 3 the thread cannot }
    if LimitTimerFailsStart = 1 then
    begin
      RTLEventDestroy(T.Wake);
      T.Wake := nil;
    end;
    if (T.Wake = nil) or (LimitTimerFailsStart = 2) then
      raise EThread.Create('The deadline''s timer could not be started');
    InitCriticalSection(T.Lock);
    Locks := True;
    {$IFDEF DARWIN}
    { a timer with no kqueue still keeps its deadline, as late as the system's plain timed wait wakes }
    T.KQ := MakeTimerQueue;
    {$ENDIF}
    if LimitTimerFailsStart <> 3 then T.Thread := BeginThread(@RunLimitTimer, T);
    if T.Thread = TThreadID(0) then raise EThread.Create('The deadline''s timer could not be started');
    Made := True;
  finally
    if not Made then FreeLimitTimer(T, Locks);
  end;
  LimitTimer := T;
  {$ENDIF}
end;

{ the timer's deadline moved, and with EndsAbort a timeout's abort ended in the same step (ClearTimeoutAbort). The
  timer thread makes its stores only with the lock held and only for a deadline it then finds unchanged. So with
  the lock held here, a fire for the old deadline has either landed, and EndsAbort clears it, or will never be made;
  and a fire for the new deadline, which waits for the lock, comes after the clear and is not lost to it (ADR 0285).
  The timer thread holds the lock only for a few reads and stores. The deadline is the run's own, and the timer's is
  not past the end that the run has (LimitEndsBy), unless PastEnd says so }
procedure MoveLimitTimer(NewDeadline: QWord; EndsAbort: Boolean; PastEnd: Boolean = False);
var EndsBy: QWord; {$IFNDEF GOCCIA_NO_THREADS}Since: QWord; Sooner: Boolean;{$ENDIF}
begin
  LimitTimer.Own := NewDeadline;
  EndsBy := LimitTimer.EndsBy;
  if (EndsBy > 0) and (NewDeadline > EndsBy) and not PastEnd then NewDeadline := EndsBy;
  {$IFNDEF GOCCIA_NO_THREADS}
  LockLimitTimer(LimitTimer);
  {$ENDIF}
  LimitTimer.Deadline := NewDeadline;
  if EndsAbort then ClearTimeoutAbort;
  {$IFNDEF GOCCIA_NO_THREADS}
  { a timer thread a test holds at its fire (LimitTimerHoldsFire) sleeps until it is woken }
  Sooner := SleepsPast(LimitTimer, NewDeadline) or LimitTimerHoldsFire;
  LeaveCriticalSection(LimitTimer.Lock);
  if Sooner then LimitTimer.WakeUp;
  { tests only (LimitTimerMoveAwaitsFireMs): this thread stays here until the timer thread has fired the new
    deadline }
  if LimitTimerMoveAwaitsFireMs <> 0 then
  begin
    Since := GetTickMilliseconds;
    while (LimitTimer.Fired <> NewDeadline) and (GetTickMilliseconds - Since < LimitTimerMoveAwaitsFireMs) do Sleep(1);
    if LimitTimer.Fired = NewDeadline then Inc(LimitTimerMoveSawFire) else Inc(LimitTimerMoveGaveUp);
  end;
  {$ENDIF}
end;

{$IFDEF GOCCIA_COMMIT_STEPS}
{ makes the frames up to Top, and two more, usable (EOutOfMemory when the system refuses them) }
procedure CommitFrames(Top: Integer);
var Cap, Old: Integer; First: PFrame;
begin
  Old := FrameCap;
  Cap := Min((Top + 2) div FRAME_STEP * FRAME_STEP + FRAME_STEP, FRAME_CAP);
  if Cap <= Old then Exit;
  First := Frames;
  OSCommit(@First[Old], PtrUInt(Cap - Old) * SizeOf(TFrame));
  FrameCap := Cap;
end;

{ whether the frame bound is reached or a stop holds FrameLimit at 0; else the next frames can be used. A stop that
  another thread stores meanwhile stays }
function GrowFrames: Boolean; noinline;
var Limit, Base, Top: Integer;
begin
  Limit := FrameLimit;
  Base := FrameLimitBase;
  Top := FrameTop;
  if (Limit = 0) or (Top >= Base - 2) then Exit(True);
  Result := False;
  CommitFrames(Top);
  Base := FrameBound;
  InterLockedCompareExchange(FrameLimit, Base, Limit);
end;
{$ENDIF}

{ whether a frame more needs FramesFull to look: the frame bound is reached or, with GOCCIA_COMMIT_STEPS, the next
  frames cannot be used yet. For FastLoop, which leaves such a call to Execute: a call to GrowFrames in the loop would
  take its variables out of the registers. A helper that it calls can go on to PushBytecodeFrame, which looks }
function FramesShort: Boolean; inline;
var L, T: Integer;
begin
  L := FrameLimit;
  T := FrameTop;
  Result := T >= L - 2;
end;

function FramesFull: Boolean; inline;
var L, T: Integer;
begin
  L := FrameLimit;
  T := FrameTop;
  { one expression, which FPC compiles to a compare and a jump, as without the steps }
  Result := (T >= L - 2) {$IFDEF GOCCIA_COMMIT_STEPS}and GrowFrames{$ENDIF};
end;

{ the register bound every call checks }
procedure SetStackBound(Bound: Integer);
{$IFDEF GOCCIA_COMMIT_STEPS}
var Usable: Integer;
begin
  StackBound := Bound;
  Usable := StackUsable;
  StackLimit := Min(Bound, Usable - STACK_SPARE);
end;
{$ELSE}
begin
  StackLimit := Bound;
end;
{$ENDIF}

{$IFDEF GOCCIA_COMMIT_STEPS}
{ makes the registers up to Top, and STACK_SPARE more, usable (EOutOfMemory when the system refuses them) }
procedure CommitStack(Top: Integer);
var Usable, Old: Integer; First: PValue;
begin
  Old := StackUsable;
  Usable := Min((Top + STACK_SPARE) div STACK_STEP * STACK_STEP + STACK_STEP, STACK_CAP);
  if Usable <= Old then Exit;
  First := VStack;
  OSCommit(@First[Old], PtrUInt(Usable - Old) * SizeOf(TValue));
  StackUsable := Usable;
  Old := StackBound;
  SetStackBound(Old);
end;

{ whether Top is past the register bound; else the registers up to it can be used }
function GrowStack(Top: Integer): Boolean; noinline;
var Bound: Integer;
begin
  Bound := StackBound;
  Result := Top >= Bound;
  if not Result then CommitStack(Top);
end;
{$ENDIF}

{ for the registers up to Top, what FramesShort is for a frame; the limit is read in a statement of its own
  (docs/core-patterns.md) }
function StackShort(Top: Integer): Boolean; inline;
var L: Integer;
begin
  L := StackLimit;
  Result := Top >= L;
end;

{ Top past the register bound (StackLimit) }
function StackOver(Top: Integer): Boolean; inline;
var L: Integer;
begin
  L := StackLimit;
  Result := (Top >= L) {$IFDEF GOCCIA_COMMIT_STEPS}and GrowStack(Top){$ENDIF};
end;

function ValueStackFull(Top: Integer): Boolean;
begin
  Result := StackOver(Top);
end;

function FrameAt(I: Integer): PFrame; inline;
begin
  {$IFDEF CPUWASM}
  Result := @FrameChunks[I shr FRAME_CHUNK_BITS][I and FRAME_CHUNK_MASK];
  {$ELSE}
  Result := @Frames[I];
  {$ENDIF}
end;

{$IFDEF CPUWASM}
procedure GrowFrameChunk; noinline;
var Idx: Integer; P: PFrame;
begin
  Idx := FrameTop shr FRAME_CHUNK_BITS;
  if Idx >= FRAME_CHUNK_COUNT then
    raise EOutOfMemory.Create('call frame stack overflow');
  if FrameChunks[Idx] = nil then
  begin
    P := AllocMem(FRAME_CHUNK_SIZE * SizeOf(TFrame));
    if P = nil then raise EOutOfMemory.Create('cannot grow the call frame stack');
    FrameChunks[Idx] := P;
  end;
  FrameCap := (Idx + 1) * FRAME_CHUNK_SIZE;
end;

procedure FreeFrameChunks;
var I: Integer;
begin
  for I := 0 to FRAME_CHUNK_COUNT - 1 do
    if FrameChunks[I] <> nil then
    begin
      FreeMem(FrameChunks[I]);
      FrameChunks[I] := nil;
    end;
  FrameCap := 0;
end;
{$ENDIF}

procedure EnsureFrameSlot; inline;
begin
  {$IFDEF CPUWASM}
  if FrameTop >= FrameCap then GrowFrameChunk;
  {$ENDIF}
end;

{ a spent limit's abort recorded, sticky until LimitsDisarm, and nothing thrown: what XAbort and the compile's look at
  the limits (CompileStopDue) share. An interrupt (Kind 1) the host's abort handle asked for is the host's
  cancellation, whatever else has passed by then; the first abort recorded stays the run's }
procedure RecordAbort(Kind: Integer);
begin
  if (Kind = 1) and (AbortKind = 0) and RunAbortRequested then
  begin
    Kind := 4;
    HostAbortText := SHostRunCancelled;
    HostAbortCeiling := False;
  end;
  if AbortKind = 0 then AbortKind := Kind;
  Aborting := True;
  Interrupt := 1;
  FrameLimit := 0;
end;

{ a spent limit: the abort, sticky until LimitsDisarm (every later back edge and call aborts again, so that a
  native that catches it, such as a promise job, cannot run on) }
procedure XAbort(Kind: Integer); noinline;
begin
  { a memory refusal is not an abort: the script can catch it }
  if (Kind = 1) and (AbortKind = 0) and not RunAbortRequested and MemRefusePending and DeliverMemoryRefusal(False) then
    Exit;
  RecordAbort(Kind);
  ThrowError(AbortErrorName, AbortErrorMessage);
end;

function LimitAbortKind: Integer;
begin
  Result := AbortKind;
end;

function AbortErrorName: UnicodeString;
begin
  if AbortKind = 3 then Result := 'RangeError' else Result := 'Error';
end;

function AbortErrorMessage: UnicodeString;
begin
  case AbortKind of
    2: Result := 'Execution exceeded instruction limit of ' + IntToStr(InstrMax);
    3: Result := MemoryLimitMessage;
    4: Result := HostAbortText;
  else Result := 'Execution timed out after ' + IntToStr(LimitTimeoutMs) + 'ms';
  end;
end;

function AbortInterrupted: Boolean;
begin
  ReadBarrier;
  XAbort(1);
  Result := False;
end;

function AbortInstructions: Boolean;
begin
  XAbort(2);
  Result := False;
end;

function ReadInstructionCount(out Count: QWord): Boolean;
var Initial, Left: Int64; Shared: IGocciaInstructionBudget; {$IFDEF GOCCIA_NO_THREADS}Bank: Int64;{$ENDIF}
begin
  Count := 0;
  Result := InstrCounted;
  if not Result then Exit;
  {$IFDEF GOCCIA_NO_THREADS}
  { counting only for the deadline: there is no count to report }
  if InstrForDeadline then Exit(False);
  {$ENDIF}
  { each threadvar read in a statement of its own (docs/core-patterns.md) }
  Shared := SharedInstructionBudget;
  if Shared <> nil then
  begin
    { the job's count, without the units this engine holds in reserve (others' are exact once they end) }
    Left := InstrLeft;
    if Left > 0 then Count := Shared.CountWithout(QWord(Left)) else Count := Shared.Count;
    Exit;
  end;
  if InstrMax > 0 then Initial := InstrMax else Initial := High(Int64);
  Left := InstrLeft;
  {$IFDEF GOCCIA_NO_THREADS}
  { the units in the bank are not spent either }
  Bank := InstrBank;
  if Left >= 0 then Left := Left + Bank;
  {$ENDIF}
  if Left >= 0 then Count := QWord(Initial - Left)
  else Count := QWord(Initial) + 1;
end;

const
  { the units an engine takes from a shared budget at a time: its other engines are refused at most this many per
    engine early, and the shared counter is written once per reserve }
  SHARED_BUDGET_RESERVE = 1024;
  {$IFDEF GOCCIA_NO_THREADS}
  { the most instructions between two looks at the deadline where the run polls it (CountForDeadline): about 0.1 ms
    of the interpreter's work }
  DEADLINE_POLL_UNITS = 4096;
  {$ENDIF}

{ Units beyond the local counter: a shared budget's next reserve, or a spent cap. False on the first charge past a
  positive cap. The measurement-only counter saturates. }
function ChargeInstructionsSlow(Units: QWord): Boolean; noinline;
var Need, Got: QWord; {$IFDEF GOCCIA_NO_THREADS}Left, Bank: Int64;{$ENDIF}
begin
  {$IFDEF GOCCIA_NO_THREADS}
  if DeadlinePolled then
  begin
    PollLimitTimer;
    { the next window of the budget: what this charge needs beyond the local units, and DEADLINE_POLL_UNITS more }
    Left := InstrLeft;
    Bank := InstrBank;
    if (Left >= 0) and (Bank > 0) then
    begin
      Need := Units - QWord(Left);
      Got := Need + DEADLINE_POLL_UNITS;
      if Got > QWord(Bank) then Got := QWord(Bank);
      InstrBank := Bank - Int64(Got);
      Left := Left + Int64(Got);
      if Units <= QWord(Left) then
      begin
        InstrLeft := Left - Int64(Units);
        Exit(True);
      end;
      InstrLeft := Left;
    end;
  end;
  {$ENDIF}
  if SharedInstructionBudget <> nil then
  begin
    if InstrLeft < 0 then Exit(False);
    Need := Units - QWord(InstrLeft);
    if Need < SHARED_BUDGET_RESERVE then Got := SHARED_BUDGET_RESERVE else Got := Need;
    Got := SharedInstructionBudget.Reserve(Need, Got);
    if Got = 0 then
    begin
      InstrLeft := -1;
      Exit(False);
    end;
    InstrLeft := Int64(QWord(InstrLeft) + Got - Units);
    Exit(True);
  end;
  if InstrMax <= 0 then
  begin
    InstrLeft := 0;
    Exit(True);
  end;
  InstrLeft := -1;
  Result := False;
end;

function ChargeInstruction: Boolean; inline;
begin
  if InstrLeft > 0 then
  begin
    Dec(InstrLeft);
    Exit(True);
  end;
  Result := ChargeInstructionsSlow(1);
end;

function ChargeInstructions(Units: QWord): Boolean; inline;
begin
  if (InstrLeft >= 0) and (Units <= QWord(InstrLeft)) then
  begin
    Dec(InstrLeft, Int64(Units));
    Exit(True);
  end;
  Result := ChargeInstructionsSlow(Units);
end;

{ a zero charge's look at a shared budget: whether a cap another engine spent ends this run too. Apart, so the
  managed interface reference and its exception frame stay off PollInstructionUnits' positive path }
function SharedCapSpent: Boolean; noinline;
var Shared: IGocciaInstructionBudget;
begin
  Shared := SharedInstructionBudget;
  Result := (Shared <> nil) and not Shared.TryCharge(0);
end;

function PollInstructionUnits(Units: QWord): Boolean;
begin
  if InstrCounted and not ChargeInstructions(Units) then Exit(AbortInstructions);
  { no charge never brings the counter to its slow path, where a run without a timer thread looks at the clock, and
    does not show a shared cap another engine spent: both are asked here }
  if Units = 0 then
  begin
    PollLimitTimer;
    if SharedCapSpent then
    begin
      InstrLeft := -1;
      Exit(AbortInstructions);
    end;
  end;
  Result := (Interrupt = 0) or AbortInterrupted;
end;

function PollDeadlineLimits: Boolean;
begin
  Result := PollInstructionUnits(0);
end;

function StrHashChecked(S: PStr): Boolean; inline;
begin
  Result := (S^.Len <= STR_CMP_POLL_UNITS) or TryStrHash(S) or PollDeadlineLimits;
end;

{ the Try function of a long text answers False for any interrupt; PollDeadlineLimits then tells whether the run is to
  stop, and when it goes on the text is done in one go }
function AtomizeLong(S: PStr; var Key: PStr): Boolean; noinline;
begin
  if TryAtomize(S, Key) then Exit(True);
  Result := PollDeadlineLimits;
  if Result then Key := Atomize(S);
end;

function AtomizeChecked(S: PStr; var Key: PStr): Boolean; inline;
begin
  if S^.Len > STR_CMP_POLL_UNITS then Exit(AtomizeLong(S, Key));
  Key := Atomize(S);
  Result := True;
end;

function AtomOfChecked(const S: UnicodeString; var Key: PStr): Boolean;
begin
  if (Length(S) > STR_CMP_POLL_UNITS) and TryAtomOf(S, Key) then Exit(True);
  Result := (Length(S) <= STR_CMP_POLL_UNITS) or PollDeadlineLimits;
  if Result then Key := AtomOf(S);
end;

function NewKeyAtomOfChecked(Atom: PStr; Flags: Word; var Key: PStr): Boolean;
begin
  if (Atom^.Len > STR_CMP_POLL_UNITS) and TryNewKeyAtomOf(Atom, Flags, Key) then Exit(True);
  Result := (Atom^.Len <= STR_CMP_POLL_UNITS) or PollDeadlineLimits;
  if Result then Key := NewKeyAtomOf(Atom, Flags);
end;

const
  { the code units of a long string copied between two looks at the limits }
  COPY_CHUNK_UNITS = 65536;

function StrFromWideCharsChecked(P: PWideChar; N: Integer; var Res: TValue): Boolean;
var R: PStr; Done, Run: Integer;
begin
  if N <= 0 then begin Res := MkPtr(AtomOf('')); Exit(True); end;
  if N > MAX_STRING_LENGTH then Exit(ThrowError('RangeError', 'Invalid string length'));
  if N <= COPY_CHUNK_UNITS then
  begin
    if not NewStringChecked(N, R) then Exit(False);
    Move(P^, StrChars(R)[0], N * SizeOf(WideChar));
    Res := MkPtr(R);
    Exit(True);
  end;
  if not ReserveHeap(StringBytes(N)) then Exit(False);
  R := NewString(N);
  Done := 0;
  while Done < N do
  begin
    Run := N - Done;
    if Run > COPY_CHUNK_UNITS then Run := COPY_CHUNK_UNITS;
    Move(P[Done], StrChars(R)[Done], Run * SizeOf(WideChar));
    Inc(Done, Run);
    if (Done < N) and not PollDeadlineLimits then Exit(False);
  end;
  Res := MkPtr(R);
  Result := True;
end;

function StrToUnicodeChecked(S: PStr; var Text: UnicodeString): Boolean;
var Done, N, Run: Integer;
begin
  N := S^.Len;
  if N <= COPY_CHUNK_UNITS then
  begin
    Text := StrToUnicode(S);
    Exit(True);
  end;
  SetLength(Text, N);
  Done := 0;
  while Done < N do
  begin
    Run := N - Done;
    if Run > COPY_CHUNK_UNITS then Run := COPY_CHUNK_UNITS;
    Move(StrChars(S)[Done], Text[Done + 1], Run * SizeOf(WideChar));
    Inc(Done, Run);
    if (Done < N) and not PollDeadlineLimits then
    begin
      Text := '';
      Exit(False);
    end;
  end;
  Result := True;
end;

function PollMatchLoop(var Left, Owed: Integer): Boolean;
var Units: Integer;
begin
  Left := MATCH_LOOP_POLL_STEPS;
  Units := Owed;
  Owed := 0;
  { without threads only the run itself sees the deadline pass, and a charge as small as this one seldom brings the
    instruction counter to its slow path, where it looks. No charge (a loop that builds the result) looks by itself }
  if Units > 0 then PollLimitTimer;
  Result := PollInstructionUnits(QWord(Units));
end;

function InstrCountedNow: Boolean;
begin
  Result := InstrCounted;
end;

function PollInterrupt: Boolean;
begin
  if InstrCounted and not ChargeInstruction then Exit(AbortInstructions);
  Result := (Interrupt = 0) or AbortInterrupted;
end;

{ Goccia.NativeLimits' NativeWorkHook while this thread has a VM: native work in the units below the engine (a sandbox
  search, the regex matcher it runs) charged to the run's limits, as PollInstructionUnits charges the engine's own }
function ChargeNativeWork(const AUnits: QWord): Boolean;
begin
  Result := PollInstructionUnits(AUnits);
end;

{ Goccia.NativeLimits' NativeWaitHook while this thread has a VM: a unit below the engine waiting for another thread
  (a provider download's worker) waits as the run's own waits do, so the host's abort wakes it and ends it }
function WaitNativeEvent(const AEvent: PRTLEvent; const ATimeoutMilliseconds: Cardinal): Boolean;
begin
  if RunAbortRequested then Exit(False);
  if (AEvent <> nil) and (ATimeoutMilliseconds > 0) then WaitForRunEvent(AEvent, ATimeoutMilliseconds);
  Result := not RunAbortRequested;
end;

function MemoryRefusalCount: Int64;
begin
  Result := MemRefusals + HeapRefusals;
end;

{ the memory limit ends the run at the next back edge or call, past every handler: a reservation of Bytes refused (0: a
  collection left the heap over the limit). No allocation here }
procedure EndAtMemoryLimit(Bytes: Int64);
begin
  LimitRefusedBytes := Bytes;
  MemRefusePending := False;
  AbortKind := 3;
  JitBlocked := True;
  InterLockedExchange(Interrupt, 1);
  FrameLimit := 0;
end;

procedure EndOnMemoryRefusal;
begin
  if AbortKind <> 0 then Exit;
  { the message names what was refused: a collection's figure over the limit (MemoryLimitHit, since the limits were
    armed); else a reservation's size, which may exceed the limit itself (a data file's one long string); else no
    figure, since what is live now, once the refused work is dropped, may be under the limit }
  if (LimitHeapBytes = 0) and (HeapRefusedBytes > 0) then EndAtMemoryLimit(HeapRefusedBytes) else EndAtMemoryLimit(0);
end;

function MemoryRefusalOutstanding: Boolean;
begin
  Result := MemRefusePending or (AbortKind = 3);
end;

function SetupMemoryLimitMessage: UnicodeString;
begin
  Result := 'The engine''s set-up does not fit under the memory limit of ' + IntToStr(HeapCeiling) + ' bytes';
end;

function MemoryLimitMessage: UnicodeString;
var Bytes: Int64;
begin
  if LimitRefusedBytes > 0 then
    Exit('An allocation of ' + IntToStr(LimitRefusedBytes) + ' bytes does not fit under the memory limit of ' +
      IntToStr(HeapCeiling) + ' bytes');
  Bytes := LimitHeapBytes;
  { (no collection's figure: a refusal that ended a set-up step, EndOnMemoryRefusal) }
  if Bytes <= 0 then Exit('The live heap exceeds the memory limit of ' + IntToStr(HeapCeiling) + ' bytes');
  Result := 'Live heap of ' + IntToStr(Bytes) + ' bytes exceeds the memory limit of ' + IntToStr(HeapCeiling) +
    ' bytes';
end;

{ whether the script has let go of enough since the refusal whose cells are marked, now that it holds Held: at least
  what that request lacked, so that it, or another like it, could have been met. What the script had held for three
  refusals (HELD_LONG) counts whatever its size, such as the oldest entry of a cache. What it made since counts only
  with MEM_ROUND_BYTES or more: a list it was building does, a round's closure and arguments do not. A script that
  holds more than before, past the limit, has let go of nothing: a list that grows drops its old elements }
function MemoryLetGo(Held: Int64): Boolean;
var Gone: Int64;
begin
  Result := False;
  if (MemMarkLack <= 0) or (Held > Max(MemMarkHeld, HeapCeiling)) then Exit;
  Gone := HeapHeldGoneLong;
  if Gone >= MemMarkLack then Exit(True);
  Gone := Gone + HeapHeldGoneShort;
  Result := (Gone >= MemMarkLack) and (Gone >= MEM_ROUND_BYTES);
end;

{ the last refusal is one more of the row unless the script let go of enough since the one before (MemLetGo) or holds
  less (Held) than at every refusal of the row. One measured in more stretches of script calls than those before it has
  nothing to be compared with there, and stays as it was judged }
procedure JudgeMemoryRefusal(Held: Int64);
var Least: Int64;
begin
  Least := MemLeast[MemSettles];
  MemHeldAt[MemSettles] := Held;
  if (MemStrikesBefore = 0) or MemLetGo then MemStrikes := 1
  else if Least > 0 then
  begin
    if Held < Least then MemStrikes := 1 else MemStrikes := MemStrikesBefore + 1;
  end
  else if MemSettles = 1 then MemStrikes := MemStrikesBefore + 1;
end;

{ a refusal the script gets counts toward the run's end (ADR 0185, ADR 0210): Lack is how many bytes too few were left.
  SettleMemoryRefusal judges it, and ends the run at the MEM_STRIKES_MAXth of a row. One before it that a built-in kept
  to itself, such as `new Promise`, which only rejects its promise, was never judged: it is one more. True: the row is
  that long already }
function CountMemoryRefusal(Lack: Int64): Boolean;
var I: Integer; Held, Least: Int64;
begin
  if MemUnsettled and (MemSettles = 0) then Inc(MemStrikes);
  if MemHeldAt[1] > 0 then
  begin
    MemHeldLast[3] := MemHeldLast[2];
    MemHeldLast[2] := MemHeldLast[1];
    MemHeldLast[1] := MemHeldAt[1];
  end;
  for I := 1 to MEM_SETTLES_MAX do
  begin
    Held := MemHeldAt[I];
    MemHeldAt[I] := 0;
    Least := MemLeast[I];
    { the last refusal started the row }
    if MemStrikes <= 1 then Least := 0;
    if (Held > 0) and ((Least = 0) or (Held < Least)) then Least := Held;
    MemLeast[I] := Least;
  end;
  Result := MemStrikes >= MEM_STRIKES_MAX;
  MemStrikesBefore := MemStrikes;
  MemLack := Lack;
  MemLetGo := False;
  MemUnsettled := True;
  MemSettles := 0;
end;

{ a refusal's error is about to leave the instruction of the script's frame on top (MemoryRefusalLeaves), or was kept
  from the script's frames and the next job starts (MemoryRefusalBetweenJobs): the built-ins it was refused in are gone,
  and their buffers and half-built results with them, while the frame still has what the script made itself. A full
  collection here finds what the script holds, and the refusal is judged by that. Caught: one of this activation's
  handlers takes the error; otherwise it may leave another built-in further out, which called this script, and is
  measured again there. True at the MEM_STRIKES_MAXth of a row: the run ends }
function SettleMemoryRefusal(Caught: Boolean): Boolean; noinline;
var Held: Int64;
begin
  Result := False;
  if Caught or (MemSettles < MEM_SETTLES_MAX) then
  begin
    if MemSettles < MEM_SETTLES_MAX then Inc(MemSettles);
    MemDelivering := True;
    try
      CollectMinor;
      CollectMajor;
    finally
      MemDelivering := False;
    end;
    HeapSpareCharges;   { (that collection set the charges' bound anew) }
    Held := GCOldBytes;
    Held := Held + HeapChargedExternalBytes;
    { what was let go of is read once for a refusal: further out it would be the built-ins' }
    if MemSettles = 1 then
    begin
      { a little of what it had held for long, and less in all than at each of the last three refusals, is progress
        too: a queue that gives up an entry each time. The error that the script keeps from a row's first refusals on
        can hide it from the least. (Three, so that texts of two or three lengths in turn are none.) }
      MemLetGo := MemoryLetGo(Held) or ((HeapHeldGoneLong > 0) and (Held < MemHeldLast[1]) and (Held < MemHeldLast[2])
        and (Held < MemHeldLast[3]));
      HeapHeldMark;
    end
    else HeapHeldCountAgain;
    MemMarkHeld := Held;
    MemMarkLack := MemLack;
    JudgeMemoryRefusal(Held);
  end;
  if Caught then MemUnsettled := False;
  if MemStrikes < MEM_STRIKES_MAX then Exit;
  MemUnsettled := False;
  EndAtMemoryLimit(MemRefusedBytes);
  Result := True;
end;

function MemoryRefusalBetweenJobs: Boolean;
begin
  { one still to be thrown waits for the script's next back edge or call }
  if not MemUnsettled or MemRefusePending or Aborting then Exit(False);
  Result := False;
  if (MemSettles = 0) or MemCrossed then Result := SettleMemoryRefusal(True) else MemUnsettled := False;
  MemCrossed := False;
  if Result then XAbort(3);
end;

{ T is the engine's own JavaScript }
function EngineCode(T: PFuncTemplate): Boolean;
begin
  Result := (T <> nil) and (T^.Prelude <> pkNone);
end;

{ Goccia.Core's GCLimitHook: a full collection left more than HeapCeiling live. The next back edge or call throws a
  catchable RangeError (DeliverMemoryRefusal), which ends the run instead, past every handler, once refusals have
  stopped freeing anything (SettleMemoryRefusal). No allocation here (the collector is finishing) }
procedure MemoryLimitHit;
var Old, Ext: Int64;
begin
  if MemDelivering then Exit;
  Inc(MemRefusals);
  if AbortKind = 0 then
  begin
    Old := GCOldBytes;
    Ext := HeapChargedExternalBytes;
    Old := Old + Ext;
    { one refusal at a time: the pending one has not reached a back edge or call yet }
    if MemRefusePending then Exit;
    LimitHeapBytes := Old;
    MemRefusedBytes := 0;
    if CountMemoryRefusal(MEM_LACK_UNKNOWN) then
    begin
      EndAtMemoryLimit(0);
      Exit;
    end;
    MemRefusePending := True;
  end;
  JitBlocked := True;
  InterLockedExchange(Interrupt, 1);
  FrameLimit := 0;
end;

function NoteReserveRefusal: Boolean;
var Bytes: Int64;
begin
  Result := False;
  Bytes := ReserveRefusedBytes;
  if Bytes = 0 then Exit;
  ReserveRefusedBytes := 0;
  if (AbortKind <> 0) or MemRefusePending then Exit;
  MemRefusedBytes := Bytes;
  Result := CountMemoryRefusal(ReserveRefusedLack);
  if Result then EndAtMemoryLimit(Bytes);
end;

{ Goccia.Core's GCLimitClearHook: a full collection ended within the limit. A new row starts when the script has let go of
  enough since the last refusal (MemoryLetGo); a collection the script asks for in its catch, or one a built-in runs
  into on the way to the next refusal, frees nothing of what the script holds. Looked at here and not only at the next
  refusal, when a script that filled up again may hold more than before }
procedure MemoryLimitClear;
var Old: Int64;
begin
  if MemDelivering or (MemStrikes = 0) then Exit;
  Old := GCOldBytes;
  Old := Old + HeapChargedExternalBytes;
  if not MemoryLetGo(Old) then Exit;
  { counted once: the marks may stand for some refusals more, which only reject promises }
  HeapHeldCountAgain;
  MemStrikes := 0;
  MemStrikesBefore := 0;
end;

function HostAbort(const Msg: UnicodeString; AtCeiling: Boolean): Boolean;
begin
  if AbortKind = 0 then
  begin
    HostAbortText := Msg;
    HostAbortCeiling := AtCeiling;
  end;
  JitBlocked := True;
  XAbort(4);
  Result := False;
end;

function HostAbortMessage: UnicodeString;
begin
  Result := HostAbortText;
end;

function AbortedAtCeiling: Boolean;
begin
  Result := (AbortKind = 4) and HostAbortCeiling;
end;

threadvar
  HostException: TObject;
  HostExceptionAddr: CodePointer;
  { the abort is the exception's own, not one that was there before it }
  HostExceptionAborts: Boolean;
  { the one raised last, to compare with: it may be freed }
  HostExceptionRaised: Pointer;

procedure CarryHostException;
begin
  { the first one stays the cause }
  if HostException = nil then HoldHostException(TObject(AcquireExceptionObject), ExceptAddr);
end;

procedure HoldHostException(AException: TObject; AAddr: CodePointer);
var Kept: TActivation;
begin
  if HostException <> nil then
  begin
    AException.Free;
    Exit;
  end;
  HostExceptionAddr := AAddr;
  HostException := AException;
  HostExceptionAborts := AbortKind = 0;
  Kept := ActivationNow;
  try
    HostAbort(SHostCallbackRaised);
  except
    { without the memory for the abort's error, which no script sees: the abort stands, and this exception ends the run.
      The caller may be in native code's way, where none may leave }
    on EOutOfMemory do UnwindActivation(Kept);
  end;
end;

function HostExceptionHeld: Boolean;
begin
  Result := HostException <> nil;
end;

procedure EndHostExceptionAbort;
begin
  if not HostExceptionAborts then Exit;
  HostExceptionAborts := False;
  Aborting := False;
  AbortKind := 0;
  Interrupt := 0;
  FrameLimit := FrameBound;
  ReadWriteBarrier;
  { a stop that came meanwhile is in force again: its stores may be the ones just undone }
  if MemRefusePending or LimitDeadlinePassed then
  begin
    InterLockedExchange(Interrupt, 1);
    FrameLimit := 0;
  end;
  RestoreRunAbort;
  JitBlocked := MemRefusePending or JitBlockedNow;
end;

function TakeHostException(out AAddr: CodePointer): TObject;
begin
  AAddr := nil;
  if HostException = nil then Exit(nil);
  if Assigned(HostExceptionLeaves) then HostExceptionLeaves;
  EndHostExceptionAbort;
  Pending := VUndefined;
  Result := HostException;
  HostException := nil;
  AAddr := HostExceptionAddr;
end;

procedure RaiseHostException;
var E: TObject; Addr: CodePointer;
begin
  E := TakeHostException(Addr);
  if E = nil then Exit;
  HostExceptionRaised := E;
  raise E at Addr;
end;

function CameFromHost(AException: TObject): Boolean;
begin
  Result := Pointer(AException) = HostExceptionRaised;
end;

procedure ForgetHostException;
begin
  HostExceptionRaised := nil;
end;

procedure DropHostException;
begin
  HostExceptionAborts := False;
  FreeAndNil(HostException);
end;

procedure HoldHostCancellation;
begin
  if AbortKind <> 0 then Exit;
  AbortKind := 4;
  HostAbortText := SHostRunCancelled;
  HostAbortCeiling := False;
end;

function AuditDecision(Kind: TAuditKind; Allow: Boolean; const Subject, Reason: UnicodeString): Boolean;
var Hook: TAuditHook;
begin
  Hook := AuditHook;
  Result := not Assigned(Hook) or Hook(Kind, Allow, Subject, Reason);
end;

threadvar
  AuditSiteSet: Boolean;
  AuditSiteSource: UnicodeString;
  AuditSiteLine, AuditSiteColumn: Integer;

procedure SetAuditSite(const Source: UnicodeString; Line, Column: Integer);
begin
  AuditSiteSet := True;
  AuditSiteSource := Source;
  AuditSiteLine := Line;
  AuditSiteColumn := Column;
end;

procedure ClearAuditSite;
begin
  AuditSiteSet := False;
  AuditSiteSource := '';
end;

function AuditSiteOverride(out Source: UnicodeString; out Line, Column: Integer): Boolean;
begin
  Result := AuditSiteSet;
  Source := AuditSiteSource;
  Line := AuditSiteLine;
  Column := AuditSiteColumn;
end;

function NewPermissionDenied(const Capability, Scope, Suggestion: UnicodeString; var E: TValue): Boolean;
var C, M: TValue;
begin
  { the scope is the script's path or host, as long as it made it: the message, its stacks, the scope property and the
    host's suggestion, which quotes the path too, are reserved first }
  if not ReserveErrorText(Length(Capability) + 2 + Length(Scope),
     StringBytes(Length(Scope)) + StringBytes(Length(Suggestion))) then Exit(False);
  C := PermissionDeniedCtor;
  if not IsCallable(C) then
  begin
    E := MakeError(ErrorProto, Capability + ': ' + Scope);
    Exit(True);
  end;
  PushRoot(C);
  M := StrFromUnicode(Capability + ': ' + Scope);
  PushRoot(M);
  C := RootAt(TempTop - 2);
  { the argument from its root slot, which a collection inside the call updates }
  Result := Construct(C, @TempRoots[TempTop - 1], 1, C, E);
  if Result then
  begin
    { its capability and scope, as GocciaScript's PermissionDenied carries them }
    PushRoot(E);
    PushRoot(StrFromUnicode(Capability));
    DefineOwn(RootAt(TempTop - 2), AtomOf('capability'), RootAt(TempTop - 1), pfDefault);
    PopRoots(1);
    PushRoot(StrFromUnicode(Scope));
    DefineOwn(RootAt(TempTop - 2), AtomOf('scope'), RootAt(TempTop - 1), pfDefault);
    PopRoots(1);
    SetErrorHostSuggestion(RootAt(TempTop - 1), Suggestion);
    E := RootAt(TempTop - 1);
    PopRoots(1);
  end;
  PopRoots(2);
end;

function IsPermissionDenied(E: TValue): Boolean;
begin
  Result := IsObject(E) and (GetOwnSlot(ObjOf(E), AtomOf('capability')) >= 0);
end;

function LimitRemainingMs: Int64;
var Now_: QWord;
begin
  if LimitTimer = nil then Exit(0);
  PollLimitTimer;
  Now_ := GetTickMilliseconds;
  if LimitTimer.Deadline <= Now_ then Exit(1);
  Result := LimitTimer.Deadline - Now_;
end;

function LimitDeadline: QWord;
begin
  if LimitTimer = nil then Exit(0);
  Result := LimitTimer.Deadline;
end;

function LimitDeadlinePassed: Boolean;
begin
  PollLimitTimer;
  Result := (LimitTimer <> nil) and (GetTickMilliseconds >= LimitTimer.Deadline);
end;

function CompileStopDue(ReadClock: Boolean): Boolean;
begin
  { the deadline by the clock, fired here on every host: a compile stops at its own look, whenever the timer thread
    wakes (ADR 0281). The host's abort handle and a memory refusal set Interrupt too; a refusal alone leaves the
    compile to finish, for the code that runs next to throw as the catchable RangeError it is }
  FireLimitTimerIfDue;
  if not ReadClock and (Interrupt = 0) then Exit(False);
  ReadBarrier;
  if not Aborting and not RunAbortRequested and not LimitDeadlinePassed then Exit(False);
  { recorded as a back edge records it (XAbort): the host's request first }
  RecordAbort(1);
  Result := True;
end;

{ Goccia.NativeLimits' CompileLimitHook while this thread has a VM }
function CompileLimitSpent: Boolean;
begin
  Result := CompileStopDue(False);
end;

function LimitsSuspend(AEndHolds: Boolean): Int64;
var Now_: QWord;
begin
  Result := 0;
  if LimitTimer = nil then Exit;
  PollLimitTimer;
  Now_ := GetTickMilliseconds;
  { what is left of the run's own deadline, not of a sooner end }
  if LimitTimer.Own > Now_ then Result := LimitTimer.Own - Now_ else Result := 1;
  { a day out: the timer wakes then and waits again }
  MoveLimitTimer(Now_ + 86400000, False, not AEndHolds);
end;

procedure LimitsResume(Ms: Int64);
begin
  if (LimitTimer = nil) or (Ms <= 0) then Exit;
  MoveLimitTimer(GetTickMilliseconds + QWord(Ms), False);
end;

function LimitInstructionsLeft: Int64;
var Count: QWord; Limit: Int64;
begin
  if SharedInstructionBudget <> nil then Exit(InstructionBudgetLeft(SharedInstructionBudget));
  if not InstrCounted then Exit(-1);
  Limit := InstrMax;
  if Limit <= 0 then Exit(-1);
  if not ReadInstructionCount(Count) then Exit(-1);
  if Count >= QWord(Limit) then Exit(0);
  Result := Limit - Int64(Count);
end;

function LimitBudget: IGocciaInstructionBudget;
begin
  Result := SharedInstructionBudget;
end;

function LimitCountOf(const Budget: IGocciaInstructionBudget): QWord;
var Left: Int64;
begin
  Left := 0;
  if SharedInstructionBudget <> nil then Left := InstrLeft;
  if Left > 0 then Result := Budget.CountWithout(QWord(Left)) else Result := Budget.Count;
end;

procedure LimitEndsBy(AEndsBy: QWord);
var T: TLimitTimer;
begin
  T := LimitTimer;
  if T = nil then Exit;
  T.EndsBy := AEndsBy;
  if T.Deadline > AEndsBy then MoveLimitTimer(T.Own, False);
  FireLimitTimerIfDue;
end;

procedure LimitSetAside(Units: Int64);
begin
  if SharedInstructionBudget <> nil then Exit;
  if InstrCounted then ChargeInstructions(QWord(Units));
end;

procedure LimitGiveBack(Units: Int64);
begin
  { a limit that was spent meanwhile stays spent }
  if SharedInstructionBudget <> nil then Exit;
  if not InstrCounted then Exit;
  if InstrLeft < 0 then Exit;
  {$IFDEF GOCCIA_NO_THREADS}
  { the local units stay few, so that the deadline is looked at }
  if DeadlinePolled then
  begin
    Inc(InstrBank, Units);
    Exit;
  end;
  {$ENDIF}
  Inc(InstrLeft, Units);
end;

{ a call that found the frames full: the abort of a spent limit, else PushBytecodeFrame's RangeError }
function XFrameOverflow: Boolean; noinline;
var StackBytes: Int64;
begin
  { the timer's stores in their order: the frame bound read before, Interrupt after }
  ReadBarrier;
  if Interrupt <> 0 then
  begin
    { a memory refusal at a call: a deep stack holds what the limit refused }
    if not RunAbortRequested and MemRefusePending and (AbortKind = 0) and DeliverMemoryRefusal(True) then Exit(False);
    XAbort(1);
    Exit(False);
  end;
  Result := ThrowError('RangeError', 'Maximum call stack size exceeded');
  { the stack the frames hold, beside the heap, past the memory limit: the limit is what the recursion reached (the
    old engine charged its stacks to it, ADR 0130) }
  StackBytes := Int64(StackTop) * SizeOf(TValue) + Int64(FrameTop) * SizeOf(TFrame);
  if (HeapCeiling > 0) and (StackBytes + HeapUsedBytes > HeapCeiling) then
    SetErrorHostSuggestion(Pending, SSuggestStackMemoryLimitExceeded);
end;

{$IFNDEF GOCCIA_NO_THREADS}
{ the timer thread stopped, joined and freed. The join sleeps until the thread has ended and takes no turns of its
  own: TThread.WaitFor on the main thread looks for the end every 100 ms only (it polls CheckSynchronize), and a loop
  of ThreadSwitch until the end gave the processor to the machine's other threads, on a hosted Intel Mac runner for
  more than 30 ms in 89 of 5,030 runs (ADR 0324) }
procedure EndLimitTimer(T: TLimitTimer);
begin
  T.Stopping := True;
  T.WakeUp;
  WaitForThreadTerminate(T.Thread, 0);
  CloseThread(T.Thread);
  FreeLimitTimer(T, True);
end;
{$ENDIF}

{ the run's deadline ends. Its timer waits for the next run where timers are kept, with no deadline, taken from it
  with the lock held, as a move does (MoveLimitTimer): a fire for the ended run has landed, and the caller clears it,
  or is never made, so it cannot reach the engine that takes the timer next. The thread sleeps on, wakes at most
  once for the old deadline and finds none }
procedure StopLimitTimer;
var T: TLimitTimer;
begin
  T := LimitTimer;
  {$IFDEF GOCCIA_KEEPS_LIMIT_TIMERS}
  if not LimitTimersEnd then
  begin
    LockLimitTimer(T);
    { both in one step: a deadline of 0 that has not fired would be due }
    T.Deadline := 0;
    T.Fired := 0;
    T.PInterrupt := nil;
    T.PFrameLimit := nil;
    LeaveCriticalSection(T.Lock);
    { tests only: a timer thread held at its fire sleeps until it is woken }
    if LimitTimerHoldsFire then T.WakeUp;
    LimitTimer := nil;
    if KeepIdleLimitTimer(T) then Exit;
  end;
  {$ENDIF}
  LimitTimer := nil;
  {$IFDEF GOCCIA_NO_THREADS}T.Free;{$ELSE}EndLimitTimer(T);{$ENDIF}
end;

procedure EndIdleLimitTimers;
{$IFDEF GOCCIA_KEEPS_LIMIT_TIMERS}
var T: TLimitTimer;
{$ENDIF}
begin
  {$IFDEF GOCCIA_KEEPS_LIMIT_TIMERS}
  repeat
    T := TakeIdleLimitTimer;
    if T <> nil then EndLimitTimer(T);
  until T = nil;
  {$ENDIF}
end;

{ the reserve this engine did not spend goes back to the job, and the engine lets go of the budget: when its limits
  disarm, and when the VM or its thread ends with them still armed }
procedure ReleaseSharedBudget;
var Shared: IGocciaInstructionBudget; Left: Int64;
begin
  Shared := SharedInstructionBudget;
  if Shared = nil then Exit;
  Left := InstrLeft;
  if Left > 0 then Shared.Refund(QWord(Left));
  InstrLeft := 0;
  SharedInstructionBudget := nil;
end;

procedure LimitsDisarm;
begin
  if LimitTimer <> nil then StopLimitTimer;
  {$IFDEF GOCCIA_NO_THREADS}
  DeadlinePolled := False;
  InstrForDeadline := False;
  InstrBank := 0;
  {$ENDIF}
  Interrupt := 0;
  Aborting := False;
  AbortKind := 0;
  FrameLimit := FrameBound;
  InstrCounted := False;
  ReleaseSharedBudget;
  InstrLeft := INSTR_UNCOUNTED;
  { a refusal the run did not reach a back edge or call for goes with it }
  MemRefusePending := False;
  MemStrikes := 0;
  MemUnsettled := False;
  FillChar(MemHeldLast, SizeOf(MemHeldLast), 0);
  MemMarkLack := 0;
  HeapHeldForget;
  LimitRefusedBytes := 0;
  LimitHeapBytes := 0;
  HeapRefusedBytes := 0;
  ReserveRefusedBytes := 0;
  RestoreRunAbort;
  JitBlocked := JitBlockedNow;
end;

{$IFDEF GOCCIA_NO_THREADS}
{ a deadline on a host without threads: the instruction counter runs (a counter of its own when no limit or
  measurement runs one) and hands out the budget in windows of DEADLINE_POLL_UNITS, so that its slow path looks at
  the deadline that often. The waits look at it through LimitDeadlinePassed and LimitRemainingMs }
procedure CountForDeadline;
var Left: Int64; Shared: IGocciaInstructionBudget;
begin
  if DeadlinePolled then Exit;
  DeadlinePolled := True;
  if not InstrCounted then
  begin
    InstrCounted := True;
    InstrForDeadline := True;
    InstrMax := 0;
    InstrLeft := High(Int64);
  end;
  { a shared budget's reserves already bring the slow path back every SHARED_BUDGET_RESERVE units }
  Shared := SharedInstructionBudget;
  Left := InstrLeft;
  if (Shared = nil) and (Left > DEADLINE_POLL_UNITS) then
  begin
    InstrBank := Left - DEADLINE_POLL_UNITS;
    InstrLeft := DEADLINE_POLL_UNITS;
  end;
end;

{ the deadline's counting stopped: the units in the bank back in the counter, and the counter off when it ran only
  for the deadline }
procedure StopCountingForDeadline;
var Left, Bank: Int64;
begin
  if not DeadlinePolled then Exit;
  DeadlinePolled := False;
  Left := InstrLeft;
  Bank := InstrBank;
  if Left >= 0 then InstrLeft := Left + Bank;
  InstrBank := 0;
  if InstrForDeadline then
  begin
    InstrForDeadline := False;
    InstrCounted := False;
    InstrLeft := 0;
  end;
end;
{$ENDIF}

{ the timer at Ms from now, and Ms the length a timeout's message names (AbortErrorMessage); with EndsAbort a
  timeout's abort ended too, in one step with the move of a running timer (MoveLimitTimer) }
procedure SetDeadline(Ms: Int64; EndsAbort: Boolean);
begin
  if Ms <= 0 then Ms := 1;
  LimitTimeoutMs := Ms;
  if LimitTimer <> nil then
  begin
    MoveLimitTimer(GetTickMilliseconds + QWord(Ms), EndsAbort);
    Exit;
  end;
  { no timer yet: none that could fire into the clear }
  if EndsAbort then ClearTimeoutAbort;
  StartLimitTimer(Ms);
end;

function LimitsSetDeadline(Ms: Int64): Int64;
begin
  Result := LimitTimeoutMs;
  SetDeadline(Ms, False);
end;

procedure LimitsRestoreDeadline(Ms, TimeoutMs: Int64);
begin
  SetDeadline(Ms, True);
  { Ms is what is left of the deadline that is back in force, not its length: a timeout of that deadline reports
    the length it had before LimitsSetDeadline replaced it }
  LimitTimeoutMs := TimeoutMs;
end;

procedure StopInstructionMeasurement;
begin
  if SharedInstructionBudget <> nil then Exit;
  if InstrMax > 0 then Exit;
  if not InstrCounted then Exit;
  {$IFDEF GOCCIA_NO_THREADS}
  { the deadline still needs the counter: it goes on, for the deadline only }
  if DeadlinePolled then
  begin
    InstrForDeadline := True;
    Exit;
  end;
  {$ENDIF}
  InstrCounted := False;
  InstrLeft := INSTR_UNCOUNTED;
  JitBlocked := JitBlockedNow;
end;

procedure LimitsDropTimer;
begin
  if LimitTimer = nil then Exit;
  StopLimitTimer;
  {$IFDEF GOCCIA_NO_THREADS}
  StopCountingForDeadline;
  {$ENDIF}
  LimitTimeoutMs := 0;
  JitBlocked := JitBlockedNow;
end;

procedure ClearTimeoutAbort;
begin
  if (AbortKind <> 0) and (AbortKind <> 1) then Exit;
  Aborting := False;
  AbortKind := 0;
  { a memory refusal that has not reached a back edge or call yet is delivered through the interrupt and the frame
    bound: they stay set for it, and its delivery clears them, a fired timer's stores with them
    (DeliverMemoryRefusal). Cleared here, the refusal would never reach the script, and no later one would be made }
  if MemRefusePending then Exit;
  Interrupt := 0;
  FrameLimit := FrameBound;
  RestoreRunAbort;
end;

function CallRebased(F, This: TValue; Args: PValue; Argc: Integer; var R: TValue): Boolean;
var SavedBase: Integer;
begin
  if FrameLimitBase = FRAME_MAX then Exit(CallValue(F, This, Args, Argc, R));
  SavedBase := FrameLimitBase;
  FrameLimitBase := Min(FrameTop + SavedBase, FRAME_MAX);
  RaiseFrameBound(fbwCallEntry);
  try
    Result := CallValue(F, This, Args, Argc, R);
  finally
    FrameLimitBase := SavedBase;
    RaiseFrameBound(fbwCallReturn);
  end;
end;

procedure LimitsArm(TimeoutMs, MaxInstructions: Int64; MeasureInstructions: Boolean;
  const SharedBudget: IGocciaInstructionBudget);
begin
  LimitsDisarm;
  LimitTimeoutMs := TimeoutMs;
  SharedInstructionBudget := SharedBudget;
  if SharedBudget <> nil then
  begin
    { the first charge takes a reserve }
    InstrMax := InstructionBudgetLimit(SharedBudget);
    InstrCounted := True;
    InstrLeft := 0;
  end
  else
  begin
    InstrMax := MaxInstructions;
    InstrCounted := (MaxInstructions > 0) or MeasureInstructions;
    if MaxInstructions > 0 then InstrLeft := MaxInstructions
    else if MeasureInstructions then InstrLeft := High(Int64);
  end;
  JitBlocked := JitBlockedNow;
  if TimeoutMs > 0 then
  begin
    StartLimitTimer(TimeoutMs);
  end;
end;

procedure SetMaxFrames(N: Integer);
begin
  { N nested calls below the entry's frame: the frame check refuses a push once FrameTop >= FrameLimit - 2, and
    the Nth call is pushed at FrameTop N (the entry's frame and N - 1 calls) }
  if (N <= 0) or (N > FRAME_MAX - 3) then FrameLimitBase := FRAME_MAX else FrameLimitBase := N + 3;
  { a run under a deadline sets its bound with the timer running, and a deadline that passed while the entry compiled
    is taken at the run's first call: through the frame bound, which therefore stays 0 while the interrupt is set }
  RaiseFrameBound(fbwMaxFrames);
  JitBlocked := JitBlockedNow;
end;

{ N registers from P set to undefined: a frame's registers past its arguments. A call clears about ten, which
  FillQWord's set-up costs more than (about 29 instructions in Richards); this loop stores four per step }
procedure FillUndef(P: PValue; N: Integer); noinline;
var V: TValue;
begin
  V := VUndefined;
  while N >= 4 do
  begin
    P[0] := V; P[1] := V; P[2] := V; P[3] := V;
    Inc(P, 4);
    Dec(N, 4);
  end;
  while N > 0 do
  begin
    P^ := V;
    Inc(P);
    Dec(N);
  end;
end;

function SuspendNewGenerator: TValue; forward;
function GeneratorNextIsIntrinsic(Gen: TValue): Boolean; forward;

{ ---------------- roots ---------------- }

procedure AddRoot(P: PValue);
var I: Integer;
begin
  { a new realm's Init procedures root the same threadvars again }
  if RealmInit then
    for I := 0 to ExtraRootCount - 1 do
      if ExtraRoots[I] = P then Exit;
  if ExtraRootCount >= Length(ExtraRoots) then SetLength(ExtraRoots, ExtraRootCount * 2 + 64);
  ExtraRoots[ExtraRootCount] := P;
  Inc(ExtraRootCount);
end;

procedure AddRootRange(P: PValue; N: Integer);
var I: Integer;
begin
  for I := 0 to N - 1 do AddRoot(P + I);
end;

function RootInEngine(var Gen: Integer; const Slots: array of PValue): Boolean;
var I: Integer;
begin
  if SameEngine(Gen) then Exit(False);
  if ExtraRootCount + Length(Slots) > Length(ExtraRoots) then
    SetLength(ExtraRoots, (ExtraRootCount + Length(Slots)) * 2 + 64);
  for I := 0 to High(Slots) do
  begin
    Slots[I]^ := VUndefined;
    ExtraRoots[ExtraRootCount] := Slots[I];
    Inc(ExtraRootCount);
  end;
  Result := FirstInEngine(Gen);
end;

procedure RemoveRoot(P: PValue);
var I, J: Integer; Root: PValue;
begin
  J := 0;
  for I := 0 to ExtraRootCount - 1 do
  begin
    Root := ExtraRoots[I];
    if Root <> P then
    begin
      ExtraRoots[J] := Root;
      Inc(J);
    end;
  end;
  ExtraRootCount := J;
end;

{ ---------------- realms ---------------- }

type
  TRealmRec = record
    Vals: array of TValue;
    Ptrs: array of Pointer;
    Ints: array of Integer;
    GLexCells: array of TValue;
    GLexNames: array of PStr;
    GLexConst: array of Boolean;
    GLexHash: array of Integer;
    GLexCount: Integer;
    GVarHash: array of PStr;
    GVarCount: Integer;
    GLexTypes: array of Byte;
  end;

threadvar
  FunctionShape: PShape;
  { the intrinsics the preludes registered with markIntrinsic, in order (a JS array): every realm runs the same
    preludes, so a realm's K-th entry is the same intrinsic as another realm's K-th (MapIntrinsic) }
  IntrinsicList: TValue;
  IntrinsicListIdx: Integer;   { its index among the realm values }
  { the first RealmTotal count: a place past them is empty, left by a realm that was dropped }
  Realms: array of TRealmRec;
  RealmTotal: Integer;
  RealmValSlots: array of PValue;
  RealmPtrSlots: array of PPointer;
  RealmIntSlots: array of PInteger;

{ every realm slot at its empty value, for a new realm (CreateRealm) and at the engine's end (VMDone) }
procedure ResetRealmSlots;
var I: Integer;
begin
  for I := 0 to High(RealmValSlots) do RealmValSlots[I]^ := VUndefined;
  for I := 0 to High(RealmPtrSlots) do RealmPtrSlots[I]^ := nil;
  for I := 0 to High(RealmIntSlots) do RealmIntSlots[I]^ := 0;
end;

procedure RealmVals(const P: array of PValue);
var I: Integer;
begin
  if RealmInit then Exit;
  for I := 0 to High(P) do
  begin
    SetLength(RealmValSlots, Length(RealmValSlots) + 1);
    RealmValSlots[High(RealmValSlots)] := P[I];
  end;
end;

procedure RealmValRange(P: PValue; N: Integer);
var I: Integer;
begin
  for I := 0 to N - 1 do RealmVals([P + I]);
end;

procedure RealmPtrs(const P: array of Pointer);
var I: Integer;
begin
  if RealmInit then Exit;
  for I := 0 to High(P) do
  begin
    SetLength(RealmPtrSlots, Length(RealmPtrSlots) + 1);
    RealmPtrSlots[High(RealmPtrSlots)] := P[I];
  end;
end;

procedure RealmInts(const P: array of Pointer);
var I: Integer;
begin
  if RealmInit then Exit;
  for I := 0 to High(P) do
  begin
    SetLength(RealmIntSlots, Length(RealmIntSlots) + 1);
    RealmIntSlots[High(RealmIntSlots)] := P[I];
  end;
end;

procedure SaveRealm(R: Integer);
var I: Integer;
begin
  with Realms[R] do
  begin
    { only the first time: SetLength asks the system for the block again when the length stays, and a switch between two
      realms that exist must not be refused memory }
    if Length(Vals) <> Length(RealmValSlots) then SetLength(Vals, Length(RealmValSlots));
    for I := 0 to High(RealmValSlots) do Vals[I] := RealmValSlots[I]^;
    if Length(Ptrs) <> Length(RealmPtrSlots) then SetLength(Ptrs, Length(RealmPtrSlots));
    for I := 0 to High(RealmPtrSlots) do Ptrs[I] := RealmPtrSlots[I]^;
    if Length(Ints) <> Length(RealmIntSlots) then SetLength(Ints, Length(RealmIntSlots));
    for I := 0 to High(RealmIntSlots) do Ints[I] := RealmIntSlots[I]^;
  end;
  Realms[R].GLexCells := GLexCells; Realms[R].GLexNames := GLexNames; Realms[R].GLexConst := GLexConst;
  Realms[R].GLexHash := GLexHash; Realms[R].GLexCount := GLexCount;
  Realms[R].GVarHash := GVarHash; Realms[R].GVarCount := GVarCount;
  Realms[R].GLexTypes := GLexTypes;
end;

procedure LoadRealm(R: Integer);
var I: Integer;
begin
  with Realms[R] do
  begin
    for I := 0 to High(RealmValSlots) do RealmValSlots[I]^ := Vals[I];
    for I := 0 to High(RealmPtrSlots) do RealmPtrSlots[I]^ := Ptrs[I];
    for I := 0 to High(RealmIntSlots) do RealmIntSlots[I]^ := Ints[I];
  end;
  GLexCells := Realms[R].GLexCells; GLexNames := Realms[R].GLexNames; GLexConst := Realms[R].GLexConst;
  GLexHash := Realms[R].GLexHash; GLexCount := Realms[R].GLexCount;
  GVarHash := Realms[R].GVarHash; GVarCount := Realms[R].GVarCount;
  GLexTypes := Realms[R].GLexTypes;
  { the running realm's state is in the threadvars only (a second reference would make SetLength copy) }
  Realms[R].GLexCells := nil; Realms[R].GLexNames := nil; Realms[R].GLexConst := nil;
  Realms[R].GLexHash := nil; Realms[R].GVarHash := nil;
  Realms[R].GLexTypes := nil;
end;

procedure SwitchRealm(R: Integer);
begin
  if R = CurRealm then Exit;
  SaveRealm(CurRealm);
  LoadRealm(R);
  CurRealm := R;
end;

{$IFDEF GOCCIA_JIT}
function ThreadPtr: PByte; assembler; nostackframe;
asm
  movq %fs:0, %rax
end;
{$ELSE}
function ThreadPtr: PByte;
begin
  Result := nil;
end;
{$ENDIF}

type
  { the native stack bounds a realm's set-up borrows from the margin kept for the error path (NativeStackLend) }
  TNativeStackLoan = record
    Limit, Floor, Backstop: PtrUInt;
    FloorSet: Boolean;
    {$IFDEF GOCCIA_HIDDEN_CALL_STACK}
    DepthLent, DepthGrant: Integer;
    {$ENDIF}
  end;

{ Setup: a lazy build's loan (RunSetup), whose re-entries are refused only where a built-in's call is, since a build
  refused part-way is an engine fault rather than an error the script can catch }
procedure NativeStackLend(var L: TNativeStackLoan; Setup: Boolean); forward;
procedure NativeStackReturn(const L: TNativeStackLoan); forward;

type
  { an opNewPrivName instruction of prelude code (XPrivateKeyAt): its place, the private names its evaluations made
    in order (KeyCount of Keys), and per realm how many of them that realm's evaluations have taken }
  TPreludePriv = record
    At: UnicodeString;
    Keys: array of PStr;
    KeyCount: Integer;
    Taken: array of Integer;
  end;

threadvar
  PreludePriv: array of TPreludePriv;
  PreludePrivCount: Integer;

{ realm R is new (or its index is again, after AbandonRealm): its preludes' classes start at their first evaluation }
procedure PreludePrivNewRealm(R: Integer);
var I: Integer;
begin
  for I := 0 to PreludePrivCount - 1 do
    if R < Length(PreludePriv[I].Taken) then PreludePriv[I].Taken[R] := 0;
end;

procedure PreludePrivGiveBack(I, R: Integer);
begin
  Dec(PreludePriv[I].Taken[R]);
end;

function RealmCount: Integer;
begin
  Result := RealmTotal;
  if Result = 0 then Result := 1;   { (the list starts with the second one) }
end;

procedure AbandonRealm(Old, NewR: Integer);
begin
  RealmInit := False;
  { (the running realm's state is in the threadvars alone, not in its saved copy) }
  if CurRealm <> Old then LoadRealm(Old);
  CurRealm := Old;
  { its place stays for the next one: SetLength asks the system for a block to shrink an array too, and this follows a
    request that was refused }
  Realms[NewR] := Default(TRealmRec);
  RealmTotal := NewR;
end;

function CreateRealm(var R: Integer): Boolean;
var Old, NewR, I, TlsSize: Integer; Before, After: array of Byte; Base: PByte; Loan: TNativeStackLoan;
  Caller: TActivation;
begin
  if not Assigned(RealmInitProc) then Exit(ThrowTypeError('this host cannot create realms'));
  ReserveSetupStacks;
  if Realms = nil then
  begin
    SetLength(Realms, 1);
    RealmTotal := 1;
  end;
  if RealmTotal > REALM_MAX then Exit(ThrowError('RangeError', 'too many realms'));
  { GOCCIA_REALMCHECK=<size of the TLS segment>: report the thread-local bytes the new realm's Init procedures changed
    that the switch back did not restore (state a realm needs that no Init procedure registered) }
  {$IFDEF GOCCIA_JIT}
  TlsSize := StrToIntDef(GetEnvironmentVariable('GOCCIA_REALMCHECK'), 0);
  {$ELSE}
  TlsSize := 0;   { (the check reads the TLS block %fs-relative: Linux x86-64 only) }
  {$ENDIF}
  if TlsSize > 0 then
  begin
    Base := ThreadPtr - TlsSize;
    SetLength(Before, TlsSize);
    Move(Base^, Before[0], TlsSize);
  end;
  Old := CurRealm;
  Caller := ActivationNow;
  NewR := RealmTotal;
  SaveRealm(Old);
  if NewR = Length(Realms) then SetLength(Realms, NewR + 1);
  RealmTotal := NewR + 1;
  PreludePrivNewRealm(NewR);
  { from here on what goes wrong has to put the old realm's state back (AbandonRealm) }
  CurRealm := NewR;
  MultiRealm := True;
  RealmInit := True;
  { the realm's preludes run to a fixed depth: they may use part of the margin the error path keeps, so a realm can
    be made from deep in a recursion (the code it then runs meets the guard as usual) }
  NativeStackLend(Loan, False);
  try
    try
      ResetRealmSlots;
      GLexCells := nil; GLexNames := nil; GLexConst := nil; GLexHash := nil; GLexCount := 0;
      GVarHash := nil; GVarCount := 0;
      GLexTypes := nil;
      FunctionShape := RootShapeFor(VNull);   { as VMInit: replaced once Function.prototype exists }
      RealmInitProc;
      RealmInit := False;
      if Assigned(RealmHostInit) then CallRealmHostInit;
      SaveRealm(NewR);
    except
      on E: Exception do
      begin
        if IsEngineFault(E) then raise;
        NativeStackReturn(Loan);
        AbandonRealm(Old, NewR);
        { the calls of the realm's functions that the exception cut short, or the caller would go on in the last one. The
          running realm is the caller's again, so this switches none, which could ask for memory }
        UnwindActivation(Caller);
        { the system had no memory for the realm: the run ends as it does wherever that happens }
        if E is EOutOfMemory then raise;
        { the realm's set-up did not fit under the memory limit: the limit's refusal, not the stack's }
        if E is EMemoryLimitSetup then Exit(ThrowMemoryLimit);
        Exit(ThrowError('RangeError', 'Maximum call stack size exceeded'));
      end;
    end;
  finally
    RealmInit := False;
    NativeStackReturn(Loan);
  end;
  LoadRealm(Old);
  CurRealm := Old;
  if TlsSize > 0 then
  begin
    SetLength(After, TlsSize);
    Move(Base^, After[0], TlsSize);
    I := 0;
    while I < TlsSize do
    begin
      if Before[I] <> After[I] then
      begin
        WriteLn(ErrOutput, 'realmcheck: TLS offset ', I, ' changed');
        I := (I or 7) + 1;
      end
      else Inc(I);
    end;
  end;
  R := NewR;
  Result := True;
end;

threadvar
  { the RunSetup calls running on the thread: a build that forces another runs it inside its own }
  SetupDepth: Integer;

procedure ReserveSetupStacks;
{$IFDEF GOCCIA_COMMIT_STEPS}
var Top: Integer;
begin
  { inside another build, whose room this one shares }
  if SetupDepth > 0 then Exit;
  Top := FrameTop;
  CommitFrames(Top + SETUP_ROOM);
  Top := StackTop;
  CommitStack(Top + SETUP_ROOM_SLOTS);
  ReserveTempRoots(SETUP_ROOM);
end;
{$ELSE}
begin
end;
{$ENDIF}

function RunSetupWork(Work: TSetupWork; Data: Pointer; var Res: TValue; var Ran: Boolean): Boolean;
var SavedCounted, SavedCov, SavedProf, SavedJit: Boolean; SavedCeiling, Paused, SavedObjects: Int64;
  SavedBase, SavedLimit, SavedStack: Integer;
  SavedPending: TValue; Loan: TNativeStackLoan; Signal: IRunAbortSignal; OldDeadline: QWord;
  MemHeld, Stop, Ended: Boolean;
begin
  Ran := False;
  ReserveSetupStacks;
  if SetupDepth > 0 then
  begin
    { inside another build, which holds the limits, the host's abort request and the hooks until it ends: releasing
      them here would let a held cancel stop the outer build }
    SavedPending := Pending;
    PushRoot(SavedPending);
    Ran := True;
    Result := False;
    Inc(SetupDepth);
    try
      Result := Work(Data, Res);
    finally
      Dec(SetupDepth);
      if Result then Pending := RootAt(TempTop - 1);
      PopRoots(1);
    end;
    Exit;
  end;
  { the deadline waits: once it has been moved out, the timer can only have fired for the old one if that has passed
    (the timer reads the clock before the deadline), so a passed deadline ends the run here }
  OldDeadline := 0;
  if LimitTimer <> nil then OldDeadline := LimitTimer.Deadline;
  Paused := LimitsSuspend;
  { a host's abort request waits too: Unbind publishes nothing more, and one published before it is in Interrupt }
  Signal := ActiveRunAbort;
  if Signal <> nil then Signal.Unbind;
  ReadBarrier;
  { a memory refusal waiting for the next back edge or call does not end the run: the build runs, and the refusal
    is still there for that back edge or call, as in an engine set up eagerly (the build's own polls do not meet it).
    Each threadvar read in a statement of its own (docs/core-patterns.md) }
  Stop := Interrupt <> 0;
  Ended := Aborting;
  MemHeld := False;
  if Stop and not Ended then
  begin
    MemHeld := MemRefusePending;
    if MemHeld then MemHeld := AbortKind = 0;
    if MemHeld then MemHeld := not RunAbortRequested;
  end;
  if MemHeld then
  begin
    InterLockedExchange(Interrupt, 0);
    Stop := False;
  end;
  if not Stop and (LimitTimer <> nil) then Stop := GetTickMilliseconds >= OldDeadline;
  if Stop or Ended then
  begin
    if Signal <> nil then Signal.Bind(@Interrupt, @FrameLimit);
    LimitsResume(Paused);
    Stop := Interrupt = 0;
    if Stop and not Ended then
    begin
      InterLockedExchange(Interrupt, 1);
      FrameLimit := 0;
    end;
    Exit(AbortInterrupted);
  end;
  SavedCounted := InstrCounted;
  SavedCov := CoverageOn;
  SavedProf := ProfileOn;
  SavedCeiling := HeapCeiling;
  SavedBase := FrameLimitBase;
  SavedLimit := FrameLimit;
  SavedPending := Pending;
  PushRoot(SavedPending);
  InstrCounted := False;
  CoverageOn := False;
  ProfileOn := False;
  SavedStack := {$IFDEF GOCCIA_COMMIT_STEPS}StackBound{$ELSE}StackLimit{$ENDIF};
  SavedJit := JitBlocked;
  HeapCeiling := 0;
  { the reserve past a script's deepest call; compiled code checks the script's bounds, so it does not run here }
  FrameLimitBase := FRAME_CAP;
  FrameLimit := FrameBound;
  SetStackBound(STACK_CAP);
  JitBlocked := True;
  { the profiler's allocations: the objects the build makes are not the running function's }
  SavedObjects := ObjectsMade;
  Result := False;
  Ran := True;
  Inc(SetupDepth);
  NativeStackLend(Loan, True);
  try
    Result := Work(Data, Res);
  finally
    NativeStackReturn(Loan);
    Dec(SetupDepth);
    ObjectsMade := SavedObjects;
    InstrCounted := SavedCounted;
    CoverageOn := SavedCov;
    ProfileOn := SavedProf;
    HeapCeiling := SavedCeiling;
    NurseryFitCeiling;
    FrameLimitBase := SavedBase;
    {$IFDEF GOCCIA_COMMIT_STEPS}
    { 0 while a stop held it; the build may have made more frames usable }
    if SavedLimit <> 0 then SavedLimit := FrameBound;
    {$ENDIF}
    FrameLimit := SavedLimit;
    SetStackBound(SavedStack);
    JitBlocked := SavedJit;
    if Result then Pending := RootAt(TempTop - 1);
    PopRoots(1);
    if MemHeld then
    begin
      InterLockedExchange(Interrupt, 1);
      FrameLimit := 0;
    end;
    if Signal <> nil then Signal.Bind(@Interrupt, @FrameLimit);
    LimitsResume(Paused);
  end;
end;

type
  { RunSetup's arguments, as RunSetupWork hands them on }
  TSetupCall = record
    Fn: TValue;
    Args: PValue;
    ArgCount: Integer;
  end;
  PSetupCall = ^TSetupCall;

function CallSetupFunction(Data: Pointer; var Res: TValue): Boolean;
var C: PSetupCall;
begin
  C := Data;
  Result := CallValue(C^.Fn, VUndefined, C^.Args, C^.ArgCount, Res);
end;

function RunSetup(F: TValue; var Res: TValue; var Ran: Boolean; Args: PValue; ArgCount: Integer): Boolean;
var C: TSetupCall;
begin
  C.Fn := F;
  C.Args := Args;
  C.ArgCount := ArgCount;
  Result := RunSetupWork(CallSetupFunction, @C, Res, Ran);
end;

function FnRealm(O: PObj): Integer; inline;
begin
  Result := (O^.Pad shr REALM_SHIFT) and REALM_MAX;
end;

function GetFunctionRealm(F: TValue; var R: Integer): Boolean;
var O: PObj;
begin
  R := CurRealm;
  { bound and proxy targets are followed in a loop: a script can chain them deeper than the native stack }
  while IsObject(F) do
  begin
    O := ObjOf(F);
    case O^.OKind of
      okFunction, okNative:
        begin
          R := FnRealm(O);
          Exit(True);
        end;
      okBound: F := O^.Aux1;
      okProxy:
        begin
          if not IsObject(O^.Aux2) then Exit(ThrowTypeError('Cannot get the realm of a revoked proxy'));
          F := O^.Aux1;
        end;
    else
      Exit(True);
    end;
  end;
  Result := True;
end;

function MapIntrinsic(V: TValue; FromR, ToR: Integer): TValue;
var I: Integer; LF, LT: TValue;
begin
  Result := V;
  if (FromR = ToR) or (Length(Realms) = 0) then Exit;
  for I := 0 to High(RealmValSlots) do
    if ((FromR = CurRealm) and (RealmValSlots[I]^ = V)) or ((FromR <> CurRealm) and (Realms[FromR].Vals[I] = V)) then
    begin
      if ToR = CurRealm then Exit(RealmValSlots[I]^);
      Exit(Realms[ToR].Vals[I]);
    end;
  { an intrinsic a prelude registered }
  if FromR = CurRealm then LF := RealmValSlots[IntrinsicListIdx]^ else LF := Realms[FromR].Vals[IntrinsicListIdx];
  if ToR = CurRealm then LT := RealmValSlots[IntrinsicListIdx]^ else LT := Realms[ToR].Vals[IntrinsicListIdx];
  if not IsObject(LF) or not IsObject(LT) then Exit;
  for I := 0 to Min(ArrayLen(ObjOf(LF)), ArrayLen(ObjOf(LT))) - 1 do
  begin
    { a deferred build's place (Goccia.LazySetup): its own list, matched with the other realm's build there }
    if IsInt(ObjOf(LF)^.Elements^.Data[I]) then
    begin
      if IsInt(ObjOf(LT)^.Elements^.Data[I]) and
         LazyMapIntrinsic(IntOf(ObjOf(LF)^.Elements^.Data[I]), IntOf(ObjOf(LT)^.Elements^.Data[I]), V, Result) then Exit;
      Result := V;
      { (the lists may have moved: the other realm's build ran) }
      if FromR = CurRealm then LF := RealmValSlots[IntrinsicListIdx]^ else LF := Realms[FromR].Vals[IntrinsicListIdx];
      if ToR = CurRealm then LT := RealmValSlots[IntrinsicListIdx]^ else LT := Realms[ToR].Vals[IntrinsicListIdx];
      Continue;
    end;
    if ObjOf(LF)^.Elements^.Data[I] = V then Exit(ObjOf(LT)^.Elements^.Data[I]);
  end;
end;

procedure ScanRealms;
var I, J: Integer;
begin
  { the running realm's state, in its threadvars (some are not rooted otherwise: the values a SaveRealm copies must
    be current) }
  for I := 0 to High(RealmValSlots) do GCVisit(RealmValSlots[I]^);
  for J := 0 to High(Realms) do
    if J <> CurRealm then
      with Realms[J] do
      begin
        for I := 0 to High(Vals) do GCVisit(Vals[I]);
        for I := 0 to GLexCount - 1 do GCVisit(GLexCells[I]);
      end;
end;

{ the pointers past StackTop, up to the end of the registers of the frame that reaches furthest (its template's
  MaxRegs, or CoverRegs), undefined: a collection does not scan them, and a return to a larger frame, an unwind or
  ORaiseTop raises StackTop over them again (docs/garbage-collector.md, Collections) }
procedure ClearDeadPastStackTop;
var I, Hi, E: Integer; T: PFuncTemplate;
begin
  Hi := StackTop;
  for I := 0 to FrameTop - 1 do
  begin
    T := FrameAt(I)^.Tpl;
    if T = nil then Continue;
    E := FrameAt(I)^.Base + Max(T^.MaxRegs, T^.CoverRegs);
    if E > Hi then Hi := E;
  end;
  if Hi > STACK_CAP then Hi := STACK_CAP;
  for I := StackTop to Hi - 1 do
    if IsPtr(VStack[I]) then VStack[I] := VUndefined;
end;

{$I Goccia.GCLive.inc}

procedure ScanRoots;
var I, J: Integer;
begin
  ClearDeadPastStackTop;
  GCClearDead;
  if GCVerify then
  begin
    for I := 0 to StackTop - 1 do CheckRoot(VStack[I], 'stack', I);
    for I := 0 to FrameTop - 1 do begin CheckRoot(FrameAt(I)^.Closure, 'frame', I); CheckRoot(FrameAt(I)^.NewTarget, 'newtarget', I); end;
    for I := 0 to OpenCount - 1 do CheckRoot(OpenUpvals[I], 'upval', I);
    for I := 0 to AsideCount - 1 do CheckRoot(AsideUpvals[I], 'upval aside', I);
    for I := 0 to ExtraRootCount - 1 do CheckRoot(ExtraRoots[I]^, 'extra', I);
    for I := 0 to TempTop - 1 do CheckRoot(TempRoots[I], 'temp', I);
    CheckRoot(GlobalObj, 'global', 0);
    for I := 0 to GLexCount - 1 do CheckRoot(GLexCells[I], 'global lexical', I);
    for I := 0 to High(RealmValSlots) do CheckRoot(RealmValSlots[I]^, 'realm slot', I);
    for J := 0 to High(Realms) do
      if J <> CurRealm then
      begin
        for I := 0 to High(Realms[J].Vals) do CheckRoot(Realms[J].Vals[I], 'realm value', I);
        for I := 0 to Realms[J].GLexCount - 1 do CheckRoot(Realms[J].GLexCells[I], 'realm global lexical', I);
      end;
    CheckRoot(Pending, 'pending', 0);
    CheckRoot(CurNewTarget, 'new.target', 0);
    CheckRoot(ConstructNT, 'construct new.target', 0);
  end;
  for I := 0 to StackTop - 1 do GCVisit(VStack[I]);
  for I := 0 to FrameTop - 1 do
  begin
    GCVisit(FrameAt(I)^.Closure);
    GCVisit(FrameAt(I)^.NewTarget);
  end;
  for I := 0 to OpenCount - 1 do GCVisit(OpenUpvals[I]);
  for I := 0 to AsideCount - 1 do GCVisit(AsideUpvals[I]);
  for I := 0 to GLexCount - 1 do GCVisit(GLexCells[I]);
  ScanRealms;
  for I := 0 to ExtraRootCount - 1 do GCVisit(ExtraRoots[I]^);
  GCVisit(GlobalObj);
  GCVisit(Pending);
  GCVisit(CurNewTarget);
  GCVisit(ConstructNT);
  if Assigned(HostRootScanner) then HostRootScanner;
end;

{ ---------------- upvalues ---------------- }

const
  UPVALS_MOVED = 64;     { an upvalue that opening in OpenUpvals would move more others than this goes aside }
  UPVALS_ASIDE = 512;    { the room aside }

{ room for Count more open upvalues. OpenCap changes last: a refused growth leaves the table as it was, for the next
  run. }
procedure GrowOpenUpvals(Count: Integer = 1); noinline;
var NewCap: Integer;
begin
  NewCap := OpenCap;
  while OpenCount + Count > NewCap do NewCap := NewCap * 2 + 64;
  ReallocMem(OpenUpvals, NewCap * SizeOf(TValue));
  OpenCap := NewCap;
end;

{ how many of the first Count upvalues of List, which is sorted by stack index ascending, have one below Idx }
function UpvalsBelow(List: PValue; Count, Idx: Integer): Integer;
var Hi, Mid: Integer;
begin
  Result := 0; Hi := Count;
  while Result < Hi do
  begin
    Mid := (Result + Hi) shr 1;
    if PUpval(PtrOf(List[Mid]))^.StackIndex < Idx then Result := Mid + 1 else Hi := Mid;
  end;
end;

{ the upvalues aside from stack index FromIdx on, into OpenUpvals }
procedure MergeUpvalsAside(FromIdx: Integer); noinline;
var First, I, J, P: Integer;
begin
  First := UpvalsBelow(AsideUpvals, AsideCount, FromIdx);
  I := OpenCount;
  if OpenCount + AsideCount - First > OpenCap then GrowOpenUpvals(AsideCount - First);
  Inc(OpenCount, AsideCount - First);
  { from the last one down: what lies above it in one move, then itself }
  for J := AsideCount - 1 - First downto 0 do
  begin
    P := UpvalsBelow(OpenUpvals, I, PUpval(PtrOf(AsideUpvals[First + J]))^.StackIndex);
    Move(OpenUpvals[P], OpenUpvals[P + J + 1], (I - P) * SizeOf(TValue));
    OpenUpvals[P + J] := AsideUpvals[First + J];
    I := P;
  end;
  AsideCount := First;
end;

{ The upvalue of stack index Idx, which is not in OpenUpvals and would be entry Place there: one that is aside, a new
  one put aside, or undefined when it belongs in OpenUpvals. Put into OpenUpvals one at a time, n upvalues below many
  others took time in n squared: a closure that names two groups of variables in turn, as a class of private methods
  makes, or many closures made from the last variable to the first. So one that would move more than UPVALS_MOVED waits
  in a second, short list. }
function FindOrOpenUpvalAside(Idx, Place: Integer): TValue; noinline;
var I: Integer; U: PUpval;
begin
  I := UpvalsBelow(AsideUpvals, AsideCount, Idx);
  if (I < AsideCount) and (PUpval(PtrOf(AsideUpvals[I]))^.StackIndex = Idx) then Exit(AsideUpvals[I]);
  if OpenCount - Place <= UPVALS_MOVED then Exit(VUndefined);
  if AsideCount = UPVALS_ASIDE then
  begin
    MergeUpvalsAside(0);
    I := 0;
  end;
  U := NewUpval;
  U^.StackIndex := Idx;
  Result := MkPtr(U);
  Move(AsideUpvals[I], AsideUpvals[I + 1], (AsideCount - I) * SizeOf(TValue));
  AsideUpvals[I] := Result;
  Inc(AsideCount);
end;

function FindOrOpenUpval(Idx: Integer): TValue;
var I, J, Lo, Hi, Mid: Integer; U: PUpval; V: TValue;
begin
  { OpenUpvals is sorted by stack index ascending: find the last one at or below Idx (a function that makes many
    closures keeps many open, so a linear scan per capture was quadratic) }
  { the common case: a capture in the frame on top, above every open upvalue (or the newest one again) }
  if OpenCount > 0 then
  begin
    U := PUpval(PtrOf(OpenUpvals[OpenCount - 1]));
    if U^.StackIndex = Idx then Exit(OpenUpvals[OpenCount - 1]);
    if U^.StackIndex < Idx then
    begin
      U := NewUpval;
      U^.StackIndex := Idx;
      V := MkPtr(U);
      if OpenCount >= OpenCap then GrowOpenUpvals;
      OpenUpvals[OpenCount] := V;
      Inc(OpenCount);
      Exit(V);
    end;
  end;
  Lo := 0; Hi := OpenCount - 1; I := -1;
  while Lo <= Hi do
  begin
    Mid := (Lo + Hi) shr 1;
    if PUpval(PtrOf(OpenUpvals[Mid]))^.StackIndex <= Idx then begin I := Mid; Lo := Mid + 1; end
    else Hi := Mid - 1;
  end;
  if (I >= 0) and (PUpval(PtrOf(OpenUpvals[I]))^.StackIndex = Idx) then Exit(OpenUpvals[I]);
  if (AsideCount > 0) or (OpenCount - 1 - I > UPVALS_MOVED) then
  begin
    V := FindOrOpenUpvalAside(Idx, I + 1);
    if V <> VUndefined then Exit(V);
  end;
  U := NewUpval;
  U^.StackIndex := Idx;
  V := MkPtr(U);
  if OpenCount >= OpenCap then GrowOpenUpvals;
  for J := OpenCount - 1 downto I + 1 do OpenUpvals[J + 1] := OpenUpvals[J];
  OpenUpvals[I + 1] := V;
  Inc(OpenCount);
  Result := V;
end;

procedure CloseUpval(U: PUpval); inline;
begin
  U^.Value := VStack[U^.StackIndex];
  WriteBarrier(@U^.Hdr, U^.Value);
  U^.StackIndex := -1;
end;

{ CloseUpvals for the upvalues aside, once OpenUpvals has none left from FromIdx on. One that would lie above
  OpenUpvals's last one then becomes that list's last. }
procedure CloseUpvalsAside(FromIdx: Integer); noinline;
var V: TValue;
begin
  while AsideCount > 0 do
  begin
    V := AsideUpvals[AsideCount - 1];
    if PUpval(PtrOf(V))^.StackIndex >= FromIdx then CloseUpval(PUpval(PtrOf(V)))
    else
    begin
      if (OpenCount > 0) and (PUpval(PtrOf(OpenUpvals[OpenCount - 1]))^.StackIndex > PUpval(PtrOf(V))^.StackIndex) then Exit;
      if OpenCount >= OpenCap then GrowOpenUpvals;
      OpenUpvals[OpenCount] := V;
      Inc(OpenCount);
    end;
    Dec(AsideCount);
  end;
end;

{ closes the open upvalues from stack index FromIdx on }
procedure CloseUpvals(FromIdx: Integer); inline;
var U: PUpval;
begin
  if OpenCount = 0 then Exit;
  U := PUpval(PtrOf(OpenUpvals[OpenCount - 1]));
  if U^.StackIndex < FromIdx then Exit;   { it lies above those aside too }
  repeat
    CloseUpval(U);
    Dec(OpenCount);
    if OpenCount = 0 then Break;
    U := PUpval(PtrOf(OpenUpvals[OpenCount - 1]));
  until U^.StackIndex < FromIdx;
  if AsideCount > 0 then CloseUpvalsAside(FromIdx);
end;

{ ---------------- global declarations ---------------- }

function AtomSlot(Key: PStr; Mask: Integer): Integer; inline;
begin
  Result := Integer((PtrUInt(Key) shr 3) * 2654435761) and Mask;
end;

function GLexFind(Key: PStr): Integer;
var J: Integer;
begin
  if GLexHash = nil then Exit(-1);
  J := AtomSlot(Key, High(GLexHash));
  while GLexHash[J] <> 0 do
  begin
    if GLexNames[GLexHash[J] - 1] = Key then Exit(GLexHash[J] - 1);
    J := (J + 1) and High(GLexHash);
  end;
  Result := -1;
end;

{ opCheckType: V has the strict type Code (types-as-comments; GocciaScript's Goccia.Types.Enforcement) }
function XTypeOK(V: TValue; Code: QWord): Boolean; inline;
begin
  case Code of
    TYPE_NUMBER: Result := IsNumber(V);
    TYPE_BOOLEAN: Result := (V = VTrue) or (V = VFalse);
    TYPE_STRING: Result := IsString(V);
    TYPE_OBJECT: Result := IsObject(V);
  else Result := True;
  end;
end;

{ the TypeError of a value whose typeof is Got stored where strict type Code is required }
function XThrowTypeMismatchOf(const Got: UnicodeString; Code: QWord): Boolean; noinline;
var Want: UnicodeString;
begin
  case Code of
    TYPE_NUMBER: Want := 'number';
    TYPE_BOOLEAN: Want := 'boolean';
    TYPE_STRING: Want := 'string';
  else Want := 'object';
  end;
  Result := ThrowTypeError('Type ''' + Got + ''' is not assignable to type ''' + Want + '''');
end;

function XThrowTypeMismatch(V: TValue; Code: QWord): Boolean; noinline;
begin
  if V = VNull then Result := XThrowTypeMismatchOf('null', Code)
  else Result := XThrowTypeMismatchOf(TypeOfStr(V), Code);
end;

{ strict-types: the type codes of the global objects' typed var properties. One table for the thread, keyed by the
  atom and the realm whose global object has the property (GTypeRealms), so a write is checked whichever realm's
  code makes it }
function RealmGlobal(R: Integer): TValue;
var I: Integer;
begin
  if R = CurRealm then Exit(GlobalObj);
  for I := 0 to High(RealmValSlots) do
    if RealmValSlots[I] = @GlobalObj then Exit(Realms[R].Vals[I]);
  Result := VUndefined;
end;

{ the table slot of Key for realm R, -1 for none }
function GTypeSlot(Key: PStr; R: Integer): Integer;
var J: Integer;
begin
  Result := -1;
  if GTypeCount = 0 then Exit;
  J := AtomSlot(Key, High(GTypeKeys));
  while GTypeKeys[J] <> nil do
  begin
    if (GTypeKeys[J] = Key) and (GTypeRealms[J] = R) then Exit(J);
    J := (J + 1) and High(GTypeKeys);
  end;
end;

{ the type code of the running realm's global var property Key, 0 for none }
function GlobalVarType(Key: PStr): Byte;
var J: Integer;
begin
  J := GTypeSlot(Key, CurRealm);
  if J < 0 then Result := 0 else Result := GTypeCodes[J];
end;

{ the type code of property Key of O when O is a realm's global object, 0 for none }
function GlobalTypeCodeOf(O: PObj; Key: PStr): Byte;
var J: Integer; G: TValue;
begin
  Result := 0;
  if GTypeCount = 0 then Exit;
  J := AtomSlot(Key, High(GTypeKeys));
  while GTypeKeys[J] <> nil do
  begin
    if (GTypeKeys[J] = Key) and (GTypeCodes[J] <> 0) then
    begin
      G := RealmGlobal(GTypeRealms[J]);
      if IsObject(G) and (ObjOf(G) = O) then Exit(GTypeCodes[J]);
    end;
    J := (J + 1) and High(GTypeKeys);
  end;
end;

{ a Script's typed var Key in the running realm (GlobalDeclInst): the first type a name is declared with stays, as
  within one Script, until its property is deleted }
procedure GlobalVarTypeAdd(Key: PStr; Code: Byte);
var I, J, N: Integer; OldKeys: array of PStr; OldCodes: array of Byte; OldRealms: array of Integer;
begin
  J := GTypeSlot(Key, CurRealm);
  if J >= 0 then
  begin
    if GTypeCodes[J] = 0 then GTypeCodes[J] := Code;
    Exit;
  end;
  if (GTypeCount + 1) * 2 > Length(GTypeKeys) then
  begin
    OldKeys := GTypeKeys;
    OldCodes := GTypeCodes;
    OldRealms := GTypeRealms;
    N := 16;
    while N < (GTypeCount + 1) * 4 do N := N * 2;
    GTypeKeys := nil;
    GTypeCodes := nil;
    GTypeRealms := nil;
    SetLength(GTypeKeys, N);
    SetLength(GTypeCodes, N);
    SetLength(GTypeRealms, N);
    for I := 0 to High(OldKeys) do
      if OldKeys[I] <> nil then
      begin
        J := AtomSlot(OldKeys[I], High(GTypeKeys));
        while GTypeKeys[J] <> nil do J := (J + 1) and High(GTypeKeys);
        GTypeKeys[J] := OldKeys[I];
        GTypeCodes[J] := OldCodes[I];
        GTypeRealms[J] := OldRealms[I];
      end;
  end;
  J := AtomSlot(Key, High(GTypeKeys));
  while GTypeKeys[J] <> nil do J := (J + 1) and High(GTypeKeys);
  GTypeKeys[J] := Key;
  GTypeCodes[J] := Code;
  GTypeRealms[J] := CurRealm;
  Inc(GTypeCount);
end;

{ the global object O's property Key was deleted: a var of the name declared later starts with its own type }
procedure GlobalVarTypeDrop(O: PObj; Key: PStr);
var J: Integer; G: TValue;
begin
  if GTypeCount = 0 then Exit;
  J := AtomSlot(Key, High(GTypeKeys));
  while GTypeKeys[J] <> nil do
  begin
    if GTypeKeys[J] = Key then
    begin
      G := RealmGlobal(GTypeRealms[J]);
      if IsObject(G) and (ObjOf(G) = O) then GTypeCodes[J] := 0;
    end;
    J := (J + 1) and High(GTypeKeys);
  end;
end;

function GlobalTypeOK(O: PObj; Key: PStr; V: TValue): Boolean;
var Code: Byte;
begin
  Result := True;
  if GTypeCount = 0 then Exit;
  Code := GlobalTypeCodeOf(O, Key);
  if (Code <> 0) and not XTypeOK(V, Code) then Result := XThrowTypeMismatch(V, Code);
end;

function GLexIsConst(I: Integer): Boolean;
begin
  Result := GLexConst[I];
end;

function GLexAdd(Key: PStr; IsConst: Boolean; TypeCode: Byte = 0): Integer;
var I, J: Integer; Hash: array of Integer;
begin
  { all that can fail comes first: the names, which are asked for the room, grow last, and a grown hash takes the old
    one's place when it is whole }
  if GLexCount >= Length(GLexNames) then
  begin
    I := GLexCount * 2 + 16;
    SetLength(GLexConst, I);
    SetLength(GLexCells, I);
    SetLength(GLexTypes, I);
    SetLength(GLexNames, I);
  end;
  if (GLexCount + 1) * 2 > Length(GLexHash) then
  begin
    I := 16;
    while I < (GLexCount + 1) * 4 do I := I * 2;
    Hash := nil;
    SetLength(Hash, I);
    for I := 0 to GLexCount - 1 do
    begin
      J := AtomSlot(GLexNames[I], High(Hash));
      while Hash[J] <> 0 do J := (J + 1) and High(Hash);
      Hash[J] := I + 1;
    end;
    GLexHash := Hash;
  end;
  Result := GLexCount;
  GLexNames[Result] := Key;
  GLexConst[Result] := IsConst;
  GLexTypes[Result] := TypeCode;
  GLexCells[Result] := VUndefined;
  Inc(GLexCount);
  J := AtomSlot(Key, High(GLexHash));
  while GLexHash[J] <> 0 do J := (J + 1) and High(GLexHash);
  GLexHash[J] := Result + 1;
end;

function GVarHas(Key: PStr): Boolean;
var J: Integer;
begin
  if GVarHash = nil then Exit(False);
  J := AtomSlot(Key, High(GVarHash));
  while GVarHash[J] <> nil do
  begin
    if GVarHash[J] = Key then Exit(True);
    J := (J + 1) and High(GVarHash);
  end;
  Result := False;
end;

procedure GVarAdd(Key: PStr);
var Hash: array of PStr; I, J, N: Integer;
begin
  if GVarHas(Key) then Exit;
  if (GVarCount + 1) * 2 > Length(GVarHash) then
  begin
    N := 32;
    while N < (GVarCount + 1) * 4 do N := N * 2;
    { it takes the old one's place when it is whole }
    Hash := nil;
    SetLength(Hash, N);
    for I := 0 to High(GVarHash) do
      if GVarHash[I] <> nil then
      begin
        J := AtomSlot(GVarHash[I], High(Hash));
        while Hash[J] <> nil do J := (J + 1) and High(Hash);
        Hash[J] := GVarHash[I];
      end;
    GVarHash := Hash;
  end;
  J := AtomSlot(Key, High(GVarHash));
  while GVarHash[J] <> nil do J := (J + 1) and High(GVarHash);
  GVarHash[J] := Key;
  Inc(GVarCount);
end;

{ the global object's own property Key: its flags, False if absent }
function GlobalOwn(Key: PStr; var Flags: Byte): Boolean;
var S: Integer; P: PObj;
begin
  P := ObjOf(GlobalObj);
  S := ShapeLookup(P^.Shape, Key);
  Result := S >= 0;
  if Result then Flags := P^.Shape^.PFlags[S];
end;

function GlobalExtensible: Boolean; inline;
begin
  Result := (ObjOf(GlobalObj)^.OFlags and 8) = 0;
end;

{ 9.1.1.4.15 CanDeclareGlobalFunction }
function CanDeclareGlobalFunction(Key: PStr): Boolean;
var F: Byte;
begin
  if not GlobalOwn(Key, F) then Exit(GlobalExtensible);
  Result := ((F and pfConfigurable) <> 0) or
    (((F and pfAccessor) = 0) and ((F and pfWritable) <> 0) and ((F and pfEnumerable) <> 0));
end;

{ 9.1.1.4.16 CanDeclareGlobalVar }
function CanDeclareGlobalVar(Key: PStr): Boolean;
var F: Byte;
begin
  Result := GlobalOwn(Key, F) or GlobalExtensible;
end;

{ 9.1.1.4.17 CreateGlobalVarBinding }
function CreateGlobalVarBinding(Key: PStr; Deletable: Boolean): Boolean;
var F: Byte;
begin
  if not GlobalOwn(Key, F) and GlobalExtensible and
     not DefineOwnChecked(GlobalObj, Key, VUndefined, pfWritable or pfEnumerable or Ord(Deletable) * pfConfigurable) then
    Exit(False);
  GVarAdd(Key);
  Result := True;
end;

{ 9.1.1.4.18 CreateGlobalFunctionBinding }
function CreateGlobalFunctionBinding(Key: PStr; V: TValue; Deletable: Boolean): Boolean;
var F: Byte; P: PObj;
begin
  if not GlobalOwn(Key, F) or ((F and pfConfigurable) <> 0) then
  begin
    if not DefineOwnChecked(GlobalObj, Key, V, pfWritable or pfEnumerable or Ord(Deletable) * pfConfigurable) then
      Exit(False);
  end
  else
  begin
    P := ObjOf(GlobalObj);
    SetSlot(P, ShapeLookup(P^.Shape, Key), V);   { CanDeclareGlobalFunction held: a writable data property }
  end;
  GVarAdd(Key);
  Result := True;
end;

function ThrowRedeclared(Key: PStr): Boolean;
begin
  Result := ThrowError('SyntaxError', 'Identifier ''' + StrToUnicode(Key) + ''' has already been declared');
end;

{ 16.1.7 GlobalDeclarationInstantiation (GdiKind 1), and 19.2.1.3 EvalDeclarationInstantiation of non-strict
  eval code whose variable environment is the global one (GdiKind 2). Function objects are bound afterwards by
  opDefGlobalFunc, once their closures exist; nothing in between can fail. }
function GlobalDeclInst(T: PFuncTemplate): Boolean;
var I, J: Integer; F, Code: Byte; Fork: Boolean;
begin
  Result := False;
  if T^.GdiKind = 1 then
    for I := 0 to High(T^.GdiLex) do
    begin
      { HasLexicalDeclaration, then HasRestrictedGlobalProperty (ES2025 dropped [[VarNames]]: a var made by eval is
        configurable, so a later script's let may shadow it) }
      if GLexFind(T^.GdiLex[I]) >= 0 then Exit(ThrowRedeclared(T^.GdiLex[I]));
      if GlobalOwn(T^.GdiLex[I], F) and ((F and pfConfigurable) = 0) then Exit(ThrowRedeclared(T^.GdiLex[I]));
    end;
  for I := 0 to High(T^.GdiFuncs) do
    if GLexFind(T^.GdiFuncs[I]) >= 0 then Exit(ThrowRedeclared(T^.GdiFuncs[I]));
  for I := 0 to High(T^.GdiVars) do
    if GLexFind(T^.GdiVars[I]) >= 0 then Exit(ThrowRedeclared(T^.GdiVars[I]));
  for I := 0 to High(T^.GdiFuncs) do
    if not CanDeclareGlobalFunction(T^.GdiFuncs[I]) then
      Exit(ThrowTypeError('Cannot declare global function ' + StrToUnicode(T^.GdiFuncs[I])));
  for I := 0 to High(T^.GdiVars) do
    if not CanDeclareGlobalVar(T^.GdiVars[I]) then
      Exit(ThrowTypeError('Cannot declare global variable ' + StrToUnicode(T^.GdiVars[I])));
  { strict-types: binding a function declaration stores the function into a typed var of its name (an earlier
    Script's, else this one's), so a type a function does not have is refused before anything is declared, as on
    entry to a function body }
  for I := 0 to High(T^.GdiFuncs) do
  begin
    Code := GlobalVarType(T^.GdiFuncs[I]);
    if Code = 0 then
      for J := 0 to High(T^.GdiTypedVars) do
        if T^.GdiTypedVars[J] = T^.GdiFuncs[I] then
        begin
          Code := T^.GdiTypedVarCodes[J];
          Break;
        end;
    if (Code <> 0) and (Code <> TYPE_OBJECT) then Exit(XThrowTypeMismatchOf('function', Code));
  end;
  T^.GdiLexBase := GLexCount;
  Fork := False;
  for I := 0 to High(T^.GdiLex) do
  begin
    { a configurable global property it shadows from now on: global inline caches that found it must miss }
    if GlobalOwn(T^.GdiLex[I], F) then Fork := True;
    if I < Length(T^.GdiLexTypes) then Code := T^.GdiLexTypes[I] else Code := 0;
    GLexAdd(T^.GdiLex[I], T^.GdiLexConst[I], Code);
  end;
  { strict-types: each typed var's property is tagged with its type; one that exists already may sit in a global
    inline cache, which must miss from now on so the store is checked }
  for I := 0 to High(T^.GdiTypedVars) do
  begin
    if GlobalOwn(T^.GdiTypedVars[I], F) then Fork := True;
    GlobalVarTypeAdd(T^.GdiTypedVars[I], T^.GdiTypedVarCodes[I]);
  end;
  if Fork then ObjOf(GlobalObj)^.Shape := ShapeFork(ObjOf(GlobalObj)^.Shape);
  for I := 0 to High(T^.GdiVars) do
    if not CreateGlobalVarBinding(T^.GdiVars[I], T^.GdiKind = 2) then Exit(False);
  Result := True;
end;

const
  okRetComp = 25;   { a generator's return completion travelling as an exception: Aux1 the value }

function IsRetComp(V: TValue): Boolean; inline;
begin
  Result := IsObject(V) and (ObjOf(V)^.OKind = okRetComp);
end;

function IsRetCompV(V: TValue): Boolean;
begin
  Result := IsRetComp(V);
end;

function NewRetComp(V: TValue): TValue;
var O: PObj;
begin
  PushRoot(V);
  O := NewObject(RootShapeFor(VNull), 0, okRetComp);
  O^.Aux1 := RootAt(TempTop - 1);
  PopRoots(1);
  Result := MkPtr(O);
end;

function TakeEvalHint: Integer;
begin
  Result := -1;
  EvalDesc := VUndefined;
  if (EvalHintMode > 0) and (FrameTop = EvalHintFrame) and (FrameTop > 0) and
     (FrameAt(FrameTop - 1)^.PC = EvalHintPC + 1) then
  begin
    Result := EvalHintMode - 1;
    if EvalHintDesc > 0 then EvalDesc := FrameAt(FrameTop - 1)^.Tpl^.Consts[EvalHintDesc - 1];
  end;
  EvalHintMode := 0;
end;

function NewClosure(T: PFuncTemplate; Upvals: TValue): PObj; forward;

{ goal 4: the closure of a direct eval's code (compiled as an arrow in a stand-in for its caller): each upvalue the
  caller's binding the description names, a register of the calling frame (opened as an upvalue) or one of its
  closure's upvalues }
function MakeEvalClosure(T: PFuncTemplate; Desc: TValue; var Clo: TValue): Boolean;
var Fr: ^TFrame; Kinds, Idxs: array of Integer; D, Entry: UnicodeString; P, N, J, K: Integer; Fields: TUnicodeStringArray;
  Ups: PValueArray; V: TValue;
begin
  D := StrToUnicode(StrOf(Desc));
  N := 0;
  SetLength(Kinds, 0); SetLength(Idxs, 0);
  while D <> '' do
  begin
    P := Pos(#1, D);
    Entry := Copy(D, 1, P - 1);
    Delete(D, 1, P);
    Fields := Entry.Split([#2]);
    SetLength(Kinds, N + 1); SetLength(Idxs, N + 1);
    Kinds[N] := StrToInt(Fields[1]);
    Idxs[N] := StrToInt(Fields[2]);
    Inc(N);
  end;
  K := Length(T^.Upvals);
  if K = 0 then begin Clo := MkPtr(NewClosure(T, VUndefined)); Exit(True); end;
  Ups := NewValueArray(K);
  Ups^.Len := K;
  for J := 0 to K - 1 do Ups^.Data[J] := VUndefined;
  PushRoot(MkPtr(Ups));
  for J := 0 to K - 1 do
  begin
    Fr := FrameAt(FrameTop - 1);
    P := T^.Upvals[J].Index;
    if Kinds[P] = 0 then V := FindOrOpenUpval(Fr^.Base + Idxs[P])
    else V := PValueArray(PtrOf(ObjOf(Fr^.Closure)^.Aux2))^.Data[Idxs[P]];
    ValueArrayStore(PValueArray(PtrOf(RootAt(TempTop - 1))), J, V);
  end;
  Clo := MkPtr(NewClosure(T, RootAt(TempTop - 1)));
  PopRoots(1);
  Result := True;
end;

function ProtoFromNewTarget(Default: TValue; var P: TValue): Boolean;
begin
  P := Default;
  Result := True;
  { a plain call, such as Error('x'), leaves the flag to the native construct running around it }
  if not IsObject(CurNewTarget) then Exit;
  ConstructProtoTaken := True;
  Result := GetPrototypeFromConstructor(CurNewTarget, Default, P);
end;

function GetPrototypeFromConstructor(C, Default: TValue; var P: TValue): Boolean;
var R: Integer;
begin
  PushRoot(C); PushRoot(Default);
  Result := GetV(C, AtomPrototype, P);
  Default := RootAt(TempTop - 1); C := RootAt(TempTop - 2);
  PopRoots(2);
  if not Result or IsObject(P) then Exit;
  P := Default;
  { step 3.a GetFunctionRealm: a revoked proxy throws even with one realm, also behind bound functions }
  if not MultiRealm and not GetFunctionRealm(C, R) then Exit(False);
  if MultiRealm then
  begin
    { step 3: the intrinsic of the constructor's realm }
    if not GetFunctionRealm(C, R) then Exit(False);
    P := MapIntrinsic(Default, CurRealm, R);
  end;
end;

function SymKey(Sym: TValue): PStr; inline;
begin
  Result := PStr(PPointer(PByte(PtrOf(Sym)) + 16)^);
end;

procedure DefineNativeGetterKey(O: TValue; Key: PStr; const Name: UnicodeString; Fn: TNativeFn);
var F, A: TValue;
begin
  PushRoot(O);
  F := NewNativeFunction(Fn, Name, 0);
  PushRoot(F);
  A := MkPtr(NewAccessor(RootAt(TempTop - 1), VUndefined));
  DefineOwn(RootAt(TempTop - 2), Key, A, pfConfigurable or pfAccessor);
  PopRoots(2);
end;

function GenIterationIntact(G: PObj): Boolean; forward;

threadvar
  GCShapeGP: PShape;   { GenCloseIntact's cached lookup of %GeneratorPrototype%.return (the shape it was made for) }
  GCSlotGP: Integer;

{ GenIterationIntact, and %GeneratorPrototype%'s own return is the intrinsic (a generator's close resumes it with
  a return completion, as the intrinsic does; its iterator result, always an object, not made) }
function GenCloseIntact(G: PObj): Boolean;
var GP: PObj; S: Integer;
begin
  Result := False;
  if not GenIterationIntact(G) then Exit;
  GP := ObjOf(GeneratorProto);
  if GP^.Shape <> GCShapeGP then
  begin
    GCShapeGP := GP^.Shape;
    S := ShapeLookup(GP^.Shape, AtomReturn);
    if (S >= 0) and ((GP^.Shape^.PFlags[S] and pfAccessor) <> 0) then S := -1;
    GCSlotGP := S;
  end;
  Result := (GCSlotGP >= 0) and (GetSlot(GP, GCSlotGP) = GenReturnFn);
end;

{ an iterator whose prototype chain, its own shape included, has no "return" key and only ordinary objects (an
  array or a string iterator over the intrinsic prototypes): IteratorClose's GetMethod(iterator, "return") is
  undefined. The last chain that held is cached by shape and version (a prototype change gives a new shape, a
  property added to a dictionary shape a new version) }
type
  TIterReturnChain = record
    Shapes: array[0..3] of PShape;
    Vers: array[0..3] of Cardinal;
    Len: Integer;
  end;

threadvar
  IRClose: TIterReturnChain;     { IteratorCloseV's chain }
  IRArrDestr: TIterReturnChain;  { ArrDestrOk's chain, from %ArrayIteratorPrototype% }

function IterReturnAbsentSlow(O: PObj; var C: TIterReturnChain): Boolean;
var S: PShape; P: TValue; N: Integer;
begin
  C.Len := 0;
  N := 0;
  S := O^.Shape;
  while True do
  begin
    if (N > High(C.Shapes)) or (ShapeLookup(S, AtomReturn) >= 0) then Exit(False);
    C.Shapes[N] := S;
    C.Vers[N] := S^.Version;
    Inc(N);
    P := S^.Proto;
    if not IsObject(P) then Break;
    if ObjOf(P)^.OKind <> okPlain then Exit(False);
    S := ObjOf(P)^.Shape;
  end;
  C.Len := N;
  Result := True;
end;

function IterReturnAbsent(O: PObj; var C: TIterReturnChain): Boolean;
var S: PShape; P: TValue; N: Integer;
begin
  S := O^.Shape;
  N := 0;
  while N < C.Len do
  begin
    if (S <> C.Shapes[N]) or (S^.Version <> C.Vers[N]) then Break;
    Inc(N);
    P := S^.Proto;
    if not IsObject(P) then
    begin
      if N = C.Len then Exit(True);
      Break;
    end;
    S := ObjOf(P)^.Shape;
  end;
  Result := IterReturnAbsentSlow(O, C);
end;

function IteratorCloseV(It: TValue; Throwing: Boolean): Boolean;
var Ret, R, Saved, V: TValue; Done: Boolean;
begin
  { an array or string iterator with no "return" anywhere on its chain: nothing to call (a throw stays pending) }
  if IsObject(It) and (ObjOf(It)^.OKind = okIterator) and IterReturnAbsent(ObjOf(It), IRClose) then Exit(not Throwing);
  if IsObject(It) and (ObjOf(It)^.OKind = okGenerator) and GenCloseIntact(ObjOf(It)) then
  begin
    if Throwing then
    begin
      Saved := Pending;
      Pending := VUndefined;
      PushRoot(Saved);
      GenYieldRaw := False;
      GeneratorResume(It, VUndefined, 2, V, Done);
      GenYieldRaw := False;
      Pending := RootAt(TempTop - 1);
      PopRoots(1);
      Exit(False);
    end;
    GenYieldRaw := False;
    Result := GeneratorResume(It, VUndefined, 2, V, Done);
    GenYieldRaw := False;
    Exit;
  end;
  if Throwing then
  begin
    Saved := Pending;
    Pending := VUndefined;
    PushRoot(Saved); PushRoot(It);
    if GetV(It, AtomReturn, Ret) and IsCallable(Ret) then CallValue(Ret, RootAt(TempTop - 1), nil, 0, R);
    Pending := RootAt(TempTop - 2);
    PopRoots(2);
    Exit(False);
  end;
  PushRoot(It);
  if not GetV(It, AtomReturn, Ret) then begin PopRoots(1); Exit(False); end;
  if IsNullish(Ret) then begin PopRoots(1); Exit(True); end;
  if not IsCallable(Ret) then begin PopRoots(1); Exit(ThrowTypeError(SErrorIteratorReturnMustBeCallable)); end;
  if not CallValue(Ret, RootAt(TempTop - 1), nil, 0, R) then begin PopRoots(1); Exit(False); end;
  PopRoots(1);
  if not IsObject(R) then Exit(ThrowIterResultNotObject(R));
  Result := True;
end;

{ Array.prototype[@@iterator] and %ArrayIteratorPrototype%.next are the intrinsics: array iteration may skip
  the lookups. Slots are cached by shape and its version (a dictionary shape a collection freed can come back at
  the same address, never with the same version); the values are read every time (an assignment keeps the shape). }
threadvar
  AIShapeA, AIShapeB: PShape;
  AIVerA, AIVerB: Cardinal;
  AISlotA, AISlotB: Integer;

function ArrayIterNextFnOf: TValue; noinline;
begin
  Result := ArrayIterNextFn;
end;

threadvar
  { StringIterationIntact's cached lookups, by shape and version as ArrayIterationIntact's }
  SIShapeA, SIShapeB: PShape; SIVerA, SIVerB: Cardinal; SISlotA, SISlotB: Integer;

{ String.prototype[@@iterator] and %StringIteratorPrototype%.next are the intrinsics (data properties): a string
  iterates without a call }
function StringIterationIntact: Boolean;
var A, B: PObj;
begin
  A := ObjOf(StringProto); B := ObjOf(StringIterProto);
  if (A^.Shape <> SIShapeA) or (A^.Shape^.Version <> SIVerA) then
  begin
    SIShapeA := A^.Shape; SIVerA := A^.Shape^.Version; SISlotA := ShapeLookup(A^.Shape, SymKey(SymIterator));
  end;
  if (B^.Shape <> SIShapeB) or (B^.Shape^.Version <> SIVerB) then
  begin
    SIShapeB := B^.Shape; SIVerB := B^.Shape^.Version; SISlotB := ShapeLookup(B^.Shape, AtomNext);
  end;
  Result := (SISlotA >= 0) and (SISlotB >= 0) and ((A^.Shape^.PFlags[SISlotA] and pfAccessor) = 0) and
    ((B^.Shape^.PFlags[SISlotB] and pfAccessor) = 0) and (GetSlot(A, SISlotA) = StringIterFnPublic) and
    (GetSlot(B, SISlotB) = StringIterNextFn);
end;

function ArrayIterationIntact: Boolean;
var A, B: PObj;
begin
  A := ObjOf(ArrayProto); B := ObjOf(ArrayIteratorProto);
  if (A^.Shape <> AIShapeA) or (A^.Shape^.Version <> AIVerA) then
  begin
    AIShapeA := A^.Shape; AIVerA := A^.Shape^.Version; AISlotA := ShapeLookup(A^.Shape, SymKey(SymIterator));
  end;
  if (B^.Shape <> AIShapeB) or (B^.Shape^.Version <> AIVerB) then
  begin
    AIShapeB := B^.Shape; AIVerB := B^.Shape^.Version; AISlotB := ShapeLookup(B^.Shape, AtomNext);
  end;
  Result := (AISlotA >= 0) and (AISlotB >= 0) and ((A^.Shape^.PFlags[AISlotA] and pfAccessor) = 0) and
    ((B^.Shape^.PFlags[AISlotB] and pfAccessor) = 0) and (GetSlot(A, AISlotA) = ArrayValuesFnPublic) and
    (GetSlot(B, AISlotB) = ArrayIterNextFn);
end;

threadvar
  ADOk: Boolean;   { ArrDestrIntact last held, for AIShapeA/AIShapeB and IRArrDestr's chain as they are }

{ ArrayIterationIntact and IterReturnAbsent(%ArrayIteratorPrototype%, IRArrDestr) together, the fast path first:
  while Array.prototype's and %ArrayIteratorPrototype%'s shapes and versions and the rest of the return chain's
  are those both recorded when they last held, only the two slots' accessor bits and values are read again (an
  assignment keeps the shape) }
function ArrDestrIntact: Boolean;
var A, B: PObj; S: PShape; P: TValue; N: Integer;
begin
  A := ObjOf(ArrayProto); B := ObjOf(ArrayIteratorProto);
  if ADOk and (A^.Shape = AIShapeA) and (A^.Shape^.Version = AIVerA) and (B^.Shape = AIShapeB) and
     (B^.Shape^.Version = AIVerB) and (IRArrDestr.Len > 0) and (B^.Shape = IRArrDestr.Shapes[0]) and
     (B^.Shape^.Version = IRArrDestr.Vers[0]) then
  begin
    S := B^.Shape;
    N := 1;
    while True do
    begin
      P := S^.Proto;
      if not IsObject(P) then Break;
      if N >= IRArrDestr.Len then begin N := -1; Break; end;
      S := ObjOf(P)^.Shape;
      if (S <> IRArrDestr.Shapes[N]) or (S^.Version <> IRArrDestr.Vers[N]) then begin N := -1; Break; end;
      Inc(N);
    end;
    if (N = IRArrDestr.Len) and (AISlotA >= 0) and (AISlotB >= 0) and
       ((A^.Shape^.PFlags[AISlotA] and pfAccessor) = 0) and ((B^.Shape^.PFlags[AISlotB] and pfAccessor) = 0) and
       (GetSlot(A, AISlotA) = ArrayValuesFnPublic) and (GetSlot(B, AISlotB) = ArrayIterNextFn) then Exit(True);
  end;
  Result := ArrayIterationIntact and IterReturnAbsent(ObjOf(ArrayIteratorProto), IRArrDestr);
  ADOk := Result;
end;

{ V, an iterator record's next or its iterator, leaves the results of its steps unseen: next is an intrinsic one, which
  makes a plain object (or throws), and the iterator is no generator whose yield* hands on another iterator's results.
  When both hold, no code can tell whether a result's value is read }
function ResultUnseen(V: TValue): Boolean;
var O: PObj;
begin
  if not IsObject(V) then Exit(False);
  O := ObjOf(V);
  if O^.OKind = okGenerator then
    Exit(IsObject(O^.Aux1) and not PFuncTemplate(ObjOf(O^.Aux1)^.Native)^.HasYieldStar);
  if not IsCallable(V) then Exit(True);
  Result := (V = ArrayIterNextFn) or (V = GenNextFn) or (V = StringIterNextFn) or (V = MapIterNextFn) or
    (V = SetIterNextFn);
end;

{ array destructuring of N elements may read V's first N elements by index (opJNotArrIdx): V is an array whose
  prototype is %Array.prototype%, with no own @@iterator, so GetIterator makes an intrinsic array iterator
  (ArrayIterationIntact); its first N elements are present data elements, so each of the N steps reads one
  without running code and none ends the iteration; and no "return" on %ArrayIteratorPrototype%'s chain, so
  closing the unfinished iterator after the N steps calls nothing. N = 0, before a pattern with a hole, asks about
  its iterator record instead (ResultUnseen) }
function ArrDestrOk(V: TValue; N: Integer): Boolean;
var O: PObj; E: PValueArray; I: Integer;
begin
  if N = 0 then Exit(ResultUnseen(V));
  Result := False;
  if not IsObject(V) then Exit;
  O := ObjOf(V);
  if (O^.OKind <> okArray) or (O^.Shape^.Proto <> ArrayProto) then Exit;
  E := O^.Elements;
  if (E = nil) or (Integer(E^.Len) < N) then Exit;
  for I := 0 to N - 1 do
    if E^.Data[I] = VHole then Exit;
  if ShapeLookup(O^.Shape, SymKey(SymIterator)) >= 0 then Exit;
  Result := ArrDestrIntact;
end;

threadvar
  GIShapeGP, GIShapeIP: PShape;   { GenIterationIntact's cached lookups (the shapes they were made for), per agent }
  GISlotGP, GISlotIP: Integer;
  GIOkGP, GIOkIP: Boolean;

{ a generator object iterates as itself with the intrinsic next: neither it nor its prototype (its function's
  prototype property) has own properties, that prototype's is %GeneratorPrototype% with its own next the intrinsic
  and no own @@iterator, and %IteratorPrototype%'s @@iterator is the intrinsic (returns this); no dictionary
  shape among them (a dictionary changes in place, its shape the same) }
function GenIterationIntact(G: PObj): Boolean;
var P, GP, IP: PObj; S: Integer;
begin
  Result := False;
  if MultiRealm or (G^.Shape^.Count <> 0) or G^.Shape^.IsDict or not IsObject(G^.Shape^.Proto) then Exit;
  P := ObjOf(G^.Shape^.Proto);
  if (P^.Shape^.Count <> 0) or P^.Shape^.IsDict or (P^.Shape^.Proto <> GeneratorProto) then Exit;
  GP := ObjOf(GeneratorProto);
  if GP^.Shape^.IsDict then Exit;
  if GP^.Shape <> GIShapeGP then
  begin
    GIShapeGP := GP^.Shape;
    S := ShapeLookup(GP^.Shape, AtomNext);
    GISlotGP := S;
    GIOkGP := (S >= 0) and ((GP^.Shape^.PFlags[S] and pfAccessor) = 0) and
      (ShapeLookup(GP^.Shape, SymKey(SymIterator)) < 0) and (GP^.Shape^.Proto = IteratorProto);
  end;
  if not GIOkGP or (GetSlot(GP, GISlotGP) <> GenNextFn) then Exit;
  IP := ObjOf(IteratorProto);
  if IP^.Shape^.IsDict then Exit;
  if IP^.Shape <> GIShapeIP then
  begin
    GIShapeIP := IP^.Shape;
    S := ShapeLookup(IP^.Shape, SymKey(SymIterator));
    GISlotIP := S;
    GIOkIP := (S >= 0) and ((IP^.Shape^.PFlags[S] and pfAccessor) = 0);
  end;
  Result := GIOkIP and (GetSlot(IP, GISlotIP) = IterSelfFn);
end;

function GetIteratorRec(V: TValue; var It, NextM: TValue; const NotIterable: UnicodeString): Boolean;
var F: TValue;
begin
  if IsNullish(V) then Exit(ThrowNotIterable(V, NotIterable));
  { a generator with the intrinsics in place: itself, its next the intrinsic (stepped without a call) }
  if IsObject(V) and (ObjOf(V)^.OKind = okGenerator) and GenIterationIntact(ObjOf(V)) then
  begin
    It := V;
    NextM := GenNextFn;
    Exit(True);
  end;
  { strings, arguments objects and typed arrays iterate like arrays while the intrinsics are in place }
  if (IsString(V) or (IsObject(V) and (ObjOf(V)^.OKind in [okArguments, okTypedArray]))) and ArrayIterationIntact then
  begin
    if not GetIterator(V, It, NotIterable) then Exit(False);
    if IsObject(It) and (ObjOf(It)^.OKind = okIterator) and ((KindFlags(ObjOf(It)) <> 1) or StringIterationIntact) then
    begin
      if KindFlags(ObjOf(It)) = 1 then NextM := StringIterNextFn else NextM := ArrayIterNextFn;
    end
    else
    begin
      PushRoot(It);
      Result := GetV(It, AtomNext, NextM);
      It := RootAt(TempTop - 1);
      PopRoots(1);
      Exit;
    end;
    Exit(True);
  end;
  if IsObject(V) and (ObjOf(V)^.OKind = okArray) and (ObjOf(V)^.Shape^.Proto = ArrayProto) and
     (ShapeLookup(ObjOf(V)^.Shape, SymKey(SymIterator)) < 0) and ArrayIterationIntact then
  begin
    It := NewArrayIterator(V, 0);
    NextM := ArrayIterNextFn;
    Exit(True);
  end;
  if IsObject(V) and (ObjOf(V)^.OKind in [okMap, okSet]) and CallMapSetIterHook(V, It, NextM) then Exit(True);
  PushRoot(V);
  if not GetElemV(V, SymIterator, F) then begin PopRoots(1); Exit(False); end;
  if not IsCallable(F) then
  begin
    V := RootAt(TempTop - 1);
    PopRoots(1);
    Exit(ThrowNotIterable(V, NotIterable));
  end;
  if not CallValue(F, RootAt(TempTop - 1), nil, 0, It) then begin PopRoots(1); Exit(False); end;
  PopRoots(1);
  if not IsObject(It) then Exit(ThrowTypeError('iterator is not an object'));
  PushRoot(It);
  if not GetV(It, AtomNext, NextM) then begin PopRoots(1); Exit(False); end;
  It := RootAt(TempTop - 1);
  PopRoots(1);
  Result := True;
end;

{ a step's read of the result object Res (7.4.10 IteratorStepValue): its done, then its value unless it is done }
function IterResultRead(Res: TValue; var Value: TValue; var Done: Boolean): Boolean;
begin
  PushRoot(Res);
  Result := GetV(Res, AtomDone, Value);
  Done := Result and ToBool(Value);
  Value := VUndefined;
  if Result and not Done then Result := GetV(RootAt(TempTop - 1), AtomValue, Value);
  PopRoots(1);
end;

function IteratorStepRec(It, NextM: TValue; var Value: TValue; var Done: Boolean): Boolean;
var R: TValue; K: Byte;
begin
  { the record's next is the intrinsic one (read once, at GetIterator): the iterator steps itself }
  if ((NextM = ArrayIterNextFn) or (NextM = MapIterNextFn) or (NextM = SetIterNextFn)) and IsObject(It) and
     (ObjOf(It)^.OKind = okIterator) then
  begin
    K := KindFlags(ObjOf(It));
    if ((K >= 5) = (NextM <> ArrayIterNextFn)) and ((K >= ikSetValues) = (NextM = SetIterNextFn)) and (K <> 1) then
      Exit(IntrinsicIteratorStep(It, Value, Done));
  end;
  { OFlags itself (see ofObjectBits): a string iterator with an object bit set calls its next }
  if (NextM = StringIterNextFn) and IsObject(It) and (ObjOf(It)^.OKind = okIterator) and (ObjOf(It)^.OFlags = 1) then
    Exit(IntrinsicIteratorStep(It, Value, Done));
  if (NextM = GenNextFn) and IsObject(It) and (ObjOf(It)^.OKind = okGenerator) then
  begin
    GenYieldRaw := False;
    if not GeneratorResume(It, VUndefined, 0, Value, Done) then Exit(False);
    if not GenYieldRaw then Exit(True);
    GenYieldRaw := False;
    R := Value;
  end
  else
  begin
    if not IsCallable(NextM) then Exit(ThrowTypeError('iterator.next is not a function'));
    if not CallValue(NextM, It, nil, 0, R) then Exit(False);
  end;
  if not IsObject(R) then Exit(ThrowIterResultNotObject(R));
  Result := IterResultRead(R, Value, Done);
end;

function ThrowGLexTDZ(I: Integer): Boolean;
begin
  Result := ThrowError('ReferenceError', 'Cannot access ''' + StrToUnicode(GLexNames[I]) + ''' before initialization');
end;

{ the value of global lexical binding I; False (ReferenceError) while its Script has not reached it }
function GLexGet(I: Integer; var V: TValue): Boolean;
var U: PUpval;
begin
  if GLexCells[I] = VUndefined then Exit(ThrowGLexTDZ(I));
  U := PUpval(PtrOf(GLexCells[I]));
  if U^.StackIndex >= 0 then V := VStack[U^.StackIndex] else V := U^.Value;
  if V = VHole then Exit(ThrowGLexTDZ(I));
  Result := True;
end;

threadvar
  { the global lexical bindings the host injected into the thread's engine, as their key atoms in a table hashed as
    GLexHash is (empty slots nil, filled at most half): they go with that engine's heap, so VMDone empties it. A file
    of many names looks each one up once, not through all the names before it }
  InjectedGLex: array of PStr;
  InjectedGLexCount: Integer;

function InjectedGLexHas(Key: PStr): Boolean;
var J, M: Integer; KP: ^PStr;
begin
  Result := False;
  KP := Pointer(InjectedGLex);
  if KP = nil then Exit;
  M := High(InjectedGLex);
  J := AtomSlot(Key, M);
  while KP[J] <> nil do
  begin
    if KP[J] = Key then Exit(True);
    J := (J + 1) and M;
  end;
end;

procedure InjectedGLexAdd(Key: PStr);
var Old: array of PStr; I, J, N: Integer;
begin
  N := InjectedGLexCount + 1;
  if N * 2 > Length(InjectedGLex) then
  begin
    Old := InjectedGLex;
    I := 16;
    while I < N * 4 do I := I * 2;
    InjectedGLex := nil;
    SetLength(InjectedGLex, I);
    for I := 0 to High(Old) do
      if Old[I] <> nil then
      begin
        J := AtomSlot(Old[I], High(InjectedGLex));
        while InjectedGLex[J] <> nil do J := (J + 1) and High(InjectedGLex);
        InjectedGLex[J] := Old[I];
      end;
  end;
  J := AtomSlot(Key, High(InjectedGLex));
  while InjectedGLex[J] <> nil do J := (J + 1) and High(InjectedGLex);
  InjectedGLex[J] := Key;
  InjectedGLexCount := N;
end;

function InjectGlobalBinding(const Name: UnicodeString; V: TValue): Boolean;
var I: Integer; Key: PStr; U: PUpval;
begin
  Key := AtomOf(Name);
  I := GLexFind(Key);
  { a binding the host injected before may be injected again; one the script or the engine declared may not }
  if ((I >= 0) and not InjectedGLexHas(Key)) or ((I < 0) and IsObject(GlobalObj) and
     (ShapeLookup(ObjOf(GlobalObj)^.Shape, Key) >= 0)) then
    Exit(ThrowTypeError('Cannot override built-in global "' + Name + '" via globals injection.'));
  PushRoot(V);
  if I < 0 then
  begin
    I := GLexAdd(Key, True);
    InjectedGLexAdd(Key);
  end;
  U := NewUpval;
  U^.Value := RootAt(TempTop - 1);
  WriteBarrier(@U^.Hdr, U^.Value);
  GLexCells[I] := MkPtr(U);
  { and on the global object, as GocciaScript's injected globals are (writable, configurable, not enumerable) }
  if IsObject(GlobalObj) then DefineOwn(GlobalObj, Key, RootAt(TempTop - 1), pfHidden);
  PopRoots(1);
  Result := True;
end;

function BindGlobalImport(Key: PStr; Cell: TValue): Boolean;
var I: Integer; F: Byte;
begin
  if (GLexFind(Key) >= 0) or (IsObject(GlobalObj) and GlobalOwn(Key, F) and ((F and pfConfigurable) = 0)) then
    Exit(ThrowRedeclared(Key));
  PushRoot(Cell);
  I := GLexAdd(Key, True);
  GLexCells[I] := RootAt(TempTop - 1);
  PopRoots(1);
  { a configurable global property it shadows from now on: global inline caches that found it must miss }
  if IsObject(GlobalObj) and GlobalOwn(Key, F) then ObjOf(GlobalObj)^.Shape := ShapeFork(ObjOf(GlobalObj)^.Shape);
  Result := True;
end;

function GLexSet(I: Integer; V: TValue): Boolean;
var U: PUpval;
begin
  if GLexConst[I] then Exit(ThrowTypeError('Assignment to constant variable ''' + StrToUnicode(GLexNames[I]) + ''''));
  if GLexCells[I] = VUndefined then Exit(ThrowGLexTDZ(I));
  { strict-types: a store from code compiled apart from the binding (another Script, a Function body) }
  if (GLexTypes[I] <> 0) and not XTypeOK(V, GLexTypes[I]) then Exit(XThrowTypeMismatch(V, GLexTypes[I]));
  U := PUpval(PtrOf(GLexCells[I]));
  if U^.StackIndex >= 0 then VStack[U^.StackIndex] := V
  else
  begin
    U^.Value := V;
    WriteBarrier(@U^.Hdr, V);
  end;
  Result := True;
end;

{ ---------------- errors ---------------- }

const
  STACK_TRACE_FRAME_LIMIT = 100;   { frames a stack trace renders; the rest are counted in a last line }
  { ReserveErrorText: a message longer than LONG_ERROR_MESSAGE code units is reserved with what repeats it, a stack's
    frame lines counted at STACK_FRAME_RESERVE code units each }
  LONG_ERROR_MESSAGE = 4096;
  STACK_FRAME_RESERVE = 128;

{ a data property of O or its prototypes (False for an accessor or none: reading it never runs code) }
function DataPropertyOf(O: PObj; Key: PStr; var V: TValue): Boolean;
var CI, Depth: Integer;
begin
  Result := False;
  for Depth := 0 to 63 do
  begin
    CI := ShapeLookup(O^.Shape, Key);
    if CI >= 0 then
    begin
      if (O^.Shape^.PFlags[CI] and pfAccessor) <> 0 then Exit;
      V := GetSlot(O, CI);
      Exit(True);
    end;
    if not IsObject(O^.Shape^.Proto) then Exit;
    O := ObjOf(O^.Shape^.Proto);
  end;
end;

threadvar
  { ThrowError is making the error: a built-in raised it, so the built-in the innermost frame is calling is a frame
    of the trace (a script's new Error() is made by the constructor it calls, which is not) }
  NativeRaising: Boolean;

{ the built-in frame I is calling (its call instruction's callee, held in the callee register while the call is
  in flight), nil for none }
function NativeCallee(I: Integer): PObj;
var T: PFuncTemplate; PC: Integer; Ins: QWord; V: TValue;
begin
  Result := nil;
  T := FrameAt(I)^.Tpl;
  if T = nil then Exit;
  PC := FrameAt(I)^.PC - 1;
  if (PC < 0) or (PC >= T^.CodeLen) then Exit;
  Ins := T^.Code[PC];
  if not (TOp(Ins and $FF) in [opCall, opCallV, opNew, opNewV]) then Exit;
  V := VStack[FrameAt(I)^.Base + InsA(Ins)];
  if IsObject(V) and (ObjOf(V)^.OKind = okNative) then Result := ObjOf(V);
end;

{ NativeCallee, True with its name }
function NativeCalleeOf(I: Integer; var Nm: UnicodeString): Boolean;
var O: PObj; NV: TValue;
begin
  O := NativeCallee(I);
  Result := O <> nil;
  if not Result then Exit;
  if DataPropertyOf(O, AtomName, NV) and IsString(NV) then Nm := StrToUnicode(StrOf(NV)) else Nm := '';
  if Nm = '' then Nm := '<anonymous>';
end;

const
  { the characters a stack trace's text holds on the stack before it moves to the heap }
  TRACE_INLINE = 512;

type
  { a stack trace's text as it is built: one buffer that doubles, so a trace of n lines is written in O(n), not
    copied again with each line. It starts on the stack (F), so a short trace, as most errors under a few frames
    have, asks the heap for no buffer; a longer one moves to a dynamic array (C), where a write is not a string's
    copy-on-write check. P is where the text is, Cap how many characters it holds. }
  TTraceText = record
    P: PWideChar;
    N, Cap: Integer;
    C: array of WideChar;
    F: array[0..TRACE_INLINE - 1] of WideChar;
  end;

const
  { UnicodeString constants: converted once, not at each use }
  TRACE_AT: UnicodeString = #10'    at ';
  TRACE_NATIVE: UnicodeString = ' (native)';
  TRACE_OPEN: UnicodeString = ' (';
  TRACE_COLON: UnicodeString = ':';
  TRACE_CLOSE: UnicodeString = ')';
  TRACE_ONE_MORE: UnicodeString = #10'    ... 1 more frame';
  TRACE_MORE_OPEN: UnicodeString = #10'    ... ';
  TRACE_MORE_CLOSE: UnicodeString = ' more frames';

procedure TraceGrow(var B: TTraceText; L: Integer); noinline;
var NewCap: Integer;
begin
  if 2 * B.Cap > B.N + L + 256 then NewCap := 2 * B.Cap else NewCap := B.N + L + 256;
  SetLength(B.C, NewCap);
  { the text so far moves off the stack the first time }
  if B.P = @B.F[0] then Move(B.F[0], B.C[0], B.N * SizeOf(WideChar));
  B.P := @B.C[0];
  B.Cap := NewCap;
end;

procedure TraceRoom(var B: TTraceText; L: Integer); inline;
begin
  if B.N + L > B.Cap then TraceGrow(B, L);
end;

procedure TracePut(var B: TTraceText; const T: UnicodeString);
var L: Integer;
begin
  L := Length(T);
  if L = 0 then Exit;
  TraceRoom(B, L);
  Move(PWideChar(T)^, B.P[B.N], L * SizeOf(WideChar));
  Inc(B.N, L);
end;

procedure TracePutInt(var B: TTraceText; V: Integer);
var D: array[0..11] of WideChar; I, K: Integer; Neg: Boolean;
begin
  Neg := V < 0;
  if Neg then V := -V;
  K := 0;
  repeat
    D[K] := WideChar(Ord('0') + V mod 10);
    V := V div 10;
    Inc(K);
  until V = 0;
  if Neg then begin D[K] := '-'; Inc(K); end;
  TraceRoom(B, K);
  for I := K - 1 downto 0 do
  begin
    B.P[B.N] := D[I];
    Inc(B.N);
  end;
end;

{ the frames below the error being made, innermost first, one line each ("    at name (source:line:column)", and
  "    at name (native)" for a built-in a frame is calling: between that frame and the frame the built-in called, or
  innermost when the built-in raised the error); frames of the preludes and of field initializers are left out,
  and past STACK_TRACE_FRAME_LIMIT a last line counts the rest. The frames past the limit are only counted, with no
  string made for them: a throw from a deep recursion (one under the tail-call floor, TAIL_FLOOR) walks them all. }
function StackFramesText(AShown: Boolean = False): UnicodeString;
var I, N, Skipped, PC, L, C: Integer; T: PFuncTemplate; Nm: UnicodeString; Raising, UserSrc: Boolean;
  B: TTraceText;
begin
  B.P := @B.F[0];
  B.N := 0;
  B.Cap := TRACE_INLINE;
  N := 0;
  Skipped := 0;
  Raising := NativeRaising;
  for I := FrameTop - 1 downto 0 do
  begin
    T := FrameAt(I)^.Tpl;
    if T = nil then Continue;
    { the preludes' sources are named <...>; a host's <stdin> is the user's code }
    UserSrc := (T^.SourceName <> '') and ((T^.SourceName[1] <> '<') or IsStdinSourceName(T^.SourceName));
    { a user frame calling a built-in: the built-in's frame first (the innermost one only when it raised) }
    if ((I < FrameTop - 1) or Raising) and UserSrc then
      if N >= STACK_TRACE_FRAME_LIMIT then
      begin
        if NativeCallee(I) <> nil then Inc(Skipped);
      end
      else if NativeCalleeOf(I, Nm) then
      begin
        TracePut(B, TRACE_AT);
        TracePut(B, Nm);
        TracePut(B, TRACE_NATIVE);
        Inc(N);
      end;
    if not UserSrc then Continue;
    { a function named <...> is the compiler's (a field initializer), except a script's, a module's and eval's }
    if (T^.Name <> nil) and (T^.Name^.Len > 0) and (StrChars(T^.Name)[0] = '<') then
    begin
      Nm := StrToUnicode(T^.Name);
      if Nm = '<script>' then Nm := '<module>'
      else if (Nm <> '<module>') and (Nm <> '<eval>') then Continue;
    end
    else if N >= STACK_TRACE_FRAME_LIMIT then Nm := ''
    else if T^.Name <> nil then Nm := StrToUnicode(T^.Name)
    else Nm := '';
    if N >= STACK_TRACE_FRAME_LIMIT then begin Inc(Skipped); Continue; end;
    if Nm = '' then Nm := '<anonymous>';
    PC := FrameAt(I)^.PC - 1;
    L := 0;
    C := 0;
    if (PC >= 0) and (PC <= High(T^.Lines)) then L := T^.Lines[PC];
    if (PC >= 0) and (PC <= High(T^.Cols)) then C := T^.Cols[PC];
    TracePut(B, TRACE_AT);
    TracePut(B, Nm);
    TracePut(B, TRACE_OPEN);
    { AShown: the file as diagnostics show it under hidden paths (Goccia.DiagnosticPaths) }
    if AShown then TracePut(B, StackSourceForDisplay(T^.SourceName)) else TracePut(B, T^.SourceName);
    TracePut(B, TRACE_COLON);
    TracePutInt(B, L);
    TracePut(B, TRACE_COLON);
    TracePutInt(B, C);
    TracePut(B, TRACE_CLOSE);
    Inc(N);
  end;
  if Skipped = 1 then TracePut(B, TRACE_ONE_MORE)
  else if Skipped > 1 then
  begin
    TracePut(B, TRACE_MORE_OPEN);
    TracePutInt(B, Skipped);
    TracePut(B, TRACE_MORE_CLOSE);
  end;
  SetLength(Result, B.N);
  if B.N > 0 then Move(B.P^, PWideChar(Result)^, B.N * SizeOf(WideChar));
end;

function StackFramesNow: UnicodeString;
begin
  if ProfileStackTraces then Result := StackFramesText else Result := '';
end;

threadvar
  SuggestionKey, FeatureKey: PStr;
  SuggestionKeyGen: Integer;

procedure SuggestionKeysNow;
begin
  if FirstInEngine(SuggestionKeyGen) then
  begin
    SuggestionKey := nil;
    FeatureKey := nil;
  end;
  if SuggestionKey = nil then SuggestionKey := NewKeyAtom('%hostSuggestion', kfInternal);
  if FeatureKey = nil then FeatureKey := NewKeyAtom('%feature', kfInternal);
end;

procedure SetHiddenText(E: TValue; K: PStr; const Text: UnicodeString);
begin
  PushRoot(E);
  PushRoot(StrFromUnicode(Text));
  DefineOwn(RootAt(TempTop - 2), K, RootAt(TempTop - 1), pfHidden);
  PopRoots(1);
  PopRoots(1);
end;

procedure SetErrorHostSuggestion(E: TValue; const Text: UnicodeString);
begin
  if not IsObject(E) or (Text = '') then Exit;
  SuggestionKeysNow;
  SetHiddenText(E, SuggestionKey, Text);
end;

procedure SetErrorFeature(E: TValue; const Switch: UnicodeString);
begin
  if not IsObject(E) then Exit;
  SuggestionKeysNow;
  SetHiddenText(E, FeatureKey, Switch);
end;

threadvar
  HeaderNameKey, HeaderMessageKey: PStr;
  HeaderKeyGen: Integer;

procedure ErrorHeaderKeysNow;
begin
  if FirstInEngine(HeaderKeyGen) then
  begin
    HeaderNameKey := nil;
    HeaderMessageKey := nil;
  end;
  { each made when it is missing: the system may have had no memory for it the last time }
  if HeaderNameKey = nil then HeaderNameKey := NewKeyAtom('%errorName', kfInternal);
  if HeaderMessageKey = nil then HeaderMessageKey := NewKeyAtom('%errorMessage', kfInternal);
end;

function SetErrorHeader(E: TValue; const Name, Msg: UnicodeString): Boolean;
var V: TValue;
begin
  Result := True;
  if not IsObject(E) then Exit;
  ErrorHeaderKeysNow;
  PushRoot(E);
  if not StrFromUnicodeChecked(Name, V) then begin PopRoots(1); Exit(False); end;
  PushRoot(V);
  DefineOwn(RootAt(TempTop - 2), HeaderNameKey, RootAt(TempTop - 1), pfHidden);
  PopRoots(1);
  if not StrFromUnicodeChecked(Msg, V) then begin PopRoots(1); Exit(False); end;
  PushRoot(V);
  DefineOwn(RootAt(TempTop - 2), HeaderMessageKey, RootAt(TempTop - 1), pfHidden);
  PopRoots(2);
end;

function ErrorHeader(E: TValue; out Name, Msg: UnicodeString): Boolean;
var N, M: Integer;
begin
  Result := False;
  Name := '';
  Msg := '';
  if not IsObject(E) then Exit;
  ErrorHeaderKeysNow;
  N := GetOwnSlot(ObjOf(E), HeaderNameKey);
  M := GetOwnSlot(ObjOf(E), HeaderMessageKey);
  if (N < 0) or (M < 0) or not IsString(GetSlot(ObjOf(E), N)) or not IsString(GetSlot(ObjOf(E), M)) then Exit;
  Name := StrToUnicode(StrOf(GetSlot(ObjOf(E), N)));
  Msg := StrToUnicode(StrOf(GetSlot(ObjOf(E), M)));
  Result := True;
end;

function ThrowMemoryLimit(const Msg: UnicodeString): Boolean;
begin
  Inc(MemRefusals);
  { the collection that refused this request found the heap over the limit too, and marked that refusal pending:
    this error is it, delivered here rather than again at the next safe point (its strike already counted) }
  if MemRefusePending and (AbortKind = 0) and DeliverMemoryRefusal(False) then
  begin
    ReserveRefusedBytes := 0;   { (that refusal's strike is the one counted) }
    if Msg <> '' then
    begin
      MemDelivering := True;
      try
        ThrowError('RangeError', Msg);
        RefusalError(Pending, SSuggestMemoryLimitExceeded);
      finally
        MemDelivering := False;
      end;
    end;
    Exit(False);
  end;
  { a reservation refused after a collection that ended within the limit, now refused to the script: it counts, and
    the eighth in a row ends the run, past every handler, naming the request (ADR 0210), where it reaches a frame of
    the script's or the next job starts (SettleMemoryRefusal) }
  if NoteReserveRefusal then
  begin
    XAbort(3);
    Exit(False);
  end;
  { as DeliverMemoryRefusal's: making the error does not refuse again (the refused request's caller may still hold
    what took the heap to the limit, a builder's buffer) }
  MemDelivering := True;
  try
    if Msg = '' then ThrowError('RangeError', SErrorMemoryLimitExceeded) else ThrowError('RangeError', Msg);
    RefusalError(Pending, SSuggestMemoryLimitExceeded);
  finally
    MemDelivering := False;
  end;
  Result := False;
end;

function ThrowHostRefusal(AError: EHeapExternalMemoryLimit): Boolean;
begin
  HeapPutRefusal(AError.Refusal);
  Result := ThrowMemoryLimit;
end;

function CountHostRefusal(const ARefusal: THeapRefusal): Boolean;
begin
  HeapPutRefusal(ARefusal);
  Result := NoteReserveRefusal;
end;

function ReserveHeap(Bytes: Int64): Boolean;
begin
  Result := HeapReserve(Bytes) or ThrowMemoryLimit;
end;

function ReserveElements(N: Int64): Boolean; inline;
begin
  Result := (N <= SMALL_ELEMENTS) or ReserveHeap(ValueArrayBytes(N) + ObjectCellBytes);
end;

function SubStringValue(S: PStr; Start, Len: Integer; out Res: TValue): Boolean; inline;
begin
  Result := SubString(S, Start, Len, Res) or ThrowMemoryLimit;
end;

function ConcatRefused(R: TValue): Boolean;
begin
  if R = VHole then Exit(ThrowError('RangeError', 'Invalid string length'));
  Result := ThrowMemoryLimit;
end;

function ConcatStringsValue(A, B: PStr; out Res: TValue): Boolean; inline;
begin
  Res := ConcatStrings(A, B);
  { a result is a pointer; a refusal (VUndefined) and a length past the maximum (VHole) are not: one test for both }
  Result := ((Res shr 48) = TAG_PTR_HI) or ConcatRefused(Res);
end;

function ArrayPushChecked(A: PObj; V: TValue): Boolean; inline;
begin
  Result := ArrayPushReserved(A, V) or ThrowMemoryLimit;
end;

function EnsureElementsCapChecked(A: PObj; Need: Integer): Boolean; inline;
begin
  Result := EnsureElementsCapReserved(A, Need) or ThrowMemoryLimit;
end;

function ReserveWideProperty(O: PObj; Key: PStr): Boolean; noinline;
begin
  { a function's prototype property is made while it has few others: making it puts it before them, in a shape made
    anew, and a read of it that is the first has no room reserved }
  if (O^.OKind = okFunction) and (Key <> AtomPrototype) then
  begin
    PushRoot(MkPtr(O));
    FunctionPrototypeOf(RootAt(TempTop - 1));
    O := ObjOf(RootAt(TempTop - 1));
    PopRoots(1);
  end;
  Result := WidePropertyReserved(O, Key) or ThrowMemoryLimit;
end;

function ReserveProperty(O: PObj; Key: PStr): Boolean; inline;
begin
  Result := not PropertyGrows(O) or ReserveWideProperty(O, Key);
end;

function ReserveStringHeap(Len: Int64): Boolean; inline;
begin
  Result := HeapReserveString(Len) or ThrowMemoryLimit;
end;

function NewStringChecked(Len: Integer; out S: PStr): Boolean; inline;
begin
  Result := NewStringReserved(Len, S) or ThrowMemoryLimit;
end;

function StrFromUnicodeChecked(const S: UnicodeString; var Res: TValue): Boolean;
begin
  Result := StrFromWideCharsChecked(PWideChar(S), Length(S), Res);
end;

function ArraySetLengthReserved(A: TValue; NewLen: Int64): Boolean;
var P: PObj;
begin
  P := ObjOf(A);
  { the elements grown here, to the capacity GrowValueCap gives, reserved and made before ArraySetLengthAny finds
    room for NewLen (#3655) }
  if ((P^.OFlags and ofBigLen) = 0) and (NewLen > Int64(P^.Elements^.Cap)) and (NewLen <= ArrayDenseMax) then
  begin
    PushRoot(A);
    Result := EnsureElementsCapChecked(P, Integer(NewLen));
    A := RootAt(TempTop - 1);
    PopRoots(1);
    if not Result then Exit;
  end;
  ArraySetLengthAny(ObjOf(A), NewLen);
  Result := True;
end;

{ ES2026 §10.4.2.4 ArraySetLength(A, Desc) steps 3-5 }
function ArrayLengthFromValue(V: TValue; var NewLen: Int64): Boolean;
var D1, D2: Double; U: UInt32;
begin
  if IsInt(V) then
  begin
    if IntOf(V) < 0 then Exit(ThrowError('RangeError', 'Invalid array length'));
    NewLen := IntOf(V);
    Exit(True);
  end;
  { ES2026 §10.4.2.4 steps 3-4: both conversions run ToPrimitive on V, so root it across the first conversion }
  PushRoot(V);
  if not ToNumberV(V, D1) or not ToNumberV(RootAt(TempTop - 1), D2) then
  begin
    PopRoots(1);
    Exit(False);
  end;
  PopRoots(1);
  { ES2026 §10.4.2.4 step 3: newLen is ToUint32(V) }
  U := DoubleToUint32Mod(D1);
  { ES2026 §10.4.2.4 step 5: throw RangeError unless SameValueZero(newLen, numberLen) }
  if IsNaN(D2) or (Double(U) <> D2) then
    Exit(ThrowError('RangeError', 'Invalid array length'));
  NewLen := Int64(U);
  Result := True;
end;

function HiddenText(E: TValue; K: PStr; out Text: UnicodeString): Boolean;
var I: Integer;
begin
  Text := '';
  I := GetOwnSlot(ObjOf(E), K);
  Result := (I >= 0) and IsString(GetSlot(ObjOf(E), I));
  if Result then Text := StrToUnicode(StrOf(GetSlot(ObjOf(E), I)));
end;

function ErrorHostSuggestion(E: TValue; out Text: UnicodeString): Boolean;
begin
  Text := '';
  if not IsObject(E) then Exit(False);
  SuggestionKeysNow;
  Result := HiddenText(E, SuggestionKey, Text);
end;

function ErrorFeature(E: TValue; out Switch: UnicodeString): Boolean;
begin
  Switch := '';
  if not IsObject(E) then Exit(False);
  SuggestionKeysNow;
  Result := HiddenText(E, FeatureKey, Switch);
end;

function CallSiteNow(out Source: UnicodeString; out Line, Column: Integer): Boolean;
var I, PC: Integer; T: PFuncTemplate; Src: UnicodeString;
begin
  Source := '';
  Line := 0;
  Column := 0;
  for I := FrameTop - 1 downto 0 do
  begin
    T := FrameAt(I)^.Tpl;
    if T = nil then Continue;
    Src := T^.SourceName;
    if (Src = '') or EngineCode(T) then Continue;
    PC := FrameAt(I)^.PC - 1;
    Source := Src;
    if (PC >= 0) and (PC <= High(T^.Lines)) then Line := T^.Lines[PC];
    if (PC >= 0) and (PC <= High(T^.Cols)) then Column := T^.Cols[PC];
    Exit(True);
  end;
  Result := False;
end;

function AttachStackWithHeader(E: TValue; const Name, Msg: UnicodeString; Reserved: Boolean): Boolean;
var Text, Src, Frames: UnicodeString; Line, Column: Integer; Hidden: Boolean; V: TValue;
begin
  Result := True;
  if not IsObject(E) then Exit;
  if not ProfileStackTraces then
  begin
    { the conformance host: no stack property (a test observes an error's own properties), only the provenance of
      where the error was made, "    at source:line:column", for the host's diagnostics }
    if (ObjOf(E)^.OKind = okError) and CallSiteNow(Src, Line, Column) then
    begin
      PushRoot(E);
      PushRoot(StrFromUnicode('    at ' + Src + ':' + IntToStr(Line) + ':' + IntToStr(Column)));
      ObjOf(RootAt(TempTop - 2))^.Aux2 := RootAt(TempTop - 1);
      WriteBarrier(PCell(ObjOf(RootAt(TempTop - 2))), RootAt(TempTop - 1));
      PopRoots(2);
    end;
    Exit;
  end;
  if Msg = '' then Text := Name else if Name = '' then Text := Msg else Text := Name + ': ' + Msg;
  Frames := StackFramesText;
  { under hidden paths (Goccia.DiagnosticPaths) the script's stack shows each frame's file as a diagnostic does }
  Hidden := StackPathRoot <> '';
  PushRoot(E);
  if Hidden then
  begin
    if not Reserved then V := StrFromUnicode(Text + StackFramesText(True))
    else if not StrFromUnicodeChecked(Text + StackFramesText(True), V) then begin PopRoots(1); Exit(False); end;
    PushRoot(V);
  end;
  Text := Text + Frames;
  if not Reserved then V := StrFromUnicode(Text)
  else if not StrFromUnicodeChecked(Text, V) then begin PopRoots(1 + Ord(Hidden)); Exit(False); end;
  PushRoot(V);
  DefineOwn(RootAt(TempTop - 2 - Ord(Hidden)), AtomStack, RootAt(TempTop - 1 - Ord(Hidden)), pfHidden);
  { the provenance a host reads (ErrorStackProvenance): the stack as made, its files by the names they were compiled
    under, which the script cannot rewrite }
  ObjOf(RootAt(TempTop - 2 - Ord(Hidden)))^.Aux2 := RootAt(TempTop - 1);
  WriteBarrier(PCell(ObjOf(RootAt(TempTop - 2 - Ord(Hidden)))), RootAt(TempTop - 1));
  PopRoots(2 + Ord(Hidden));
end;

function AttachStack(E: TValue; Reserved: Boolean): Boolean;
var V: TValue; Name, Msg: UnicodeString;
begin
  Result := True;
  if not IsObject(E) then Exit;
  if not ProfileStackTraces then Exit(AttachStackWithHeader(E, '', ''));
  { the first line as Error.prototype.toString would make it, from data properties only }
  Name := 'Error';
  if DataPropertyOf(ObjOf(E), AtomName, V) and IsString(V) then Name := StrToUnicode(StrOf(V));
  Msg := '';
  if DataPropertyOf(ObjOf(E), AtomMessage, V) and IsString(V) then Msg := StrToUnicode(StrOf(V));
  Result := AttachStackWithHeader(E, Name, Msg, Reserved);
end;

{ Aux2 is undefined, a stack string, or [stack, source, line, column]. Its values
  are traced by the collector and saved by the ordinary Error snapshot codec. }
function ErrorStackFields(V: TValue): PValueArray;
var Fields: PValueArray;
begin
  Result := nil;
  if not IsObject(V) or (ObjOf(V)^.OKind <> okArray) then Exit;
  Fields := ObjOf(V)^.Elements;
  if (Fields = nil) or (Fields^.Len <> 4) then Exit;
  if IsString(Fields^.Data[0]) and IsString(Fields^.Data[1]) and
     IsInt(Fields^.Data[2]) and (IntOf(Fields^.Data[2]) > 0) and
     IsInt(Fields^.Data[3]) and (IntOf(Fields^.Data[3]) > 0) then Result := Fields;
end;

function ValidErrorStackProvenance(V: TValue): Boolean;
begin
  Result := (V = VUndefined) or IsString(V) or (ErrorStackFields(V) <> nil);
end;

procedure SetEngineErrorStack(E: TValue; const Text: UnicodeString; ExposeToGuest: Boolean;
  const Source: UnicodeString; Line, Column: Integer);
var Base: Integer; O: PObj; Provenance: TValue;
begin
  Base := TempTop;
  PushRoot(E);
  PushRoot(StrFromUnicode(Text));
  { under hidden paths the script's stack shows each frame's file as a diagnostic does; the provenance keeps them }
  if ExposeToGuest and (StackPathRoot <> '') then
  begin
    PushRoot(StrFromUnicode(StackTextForDisplay(Text, 1)));
    DefineOwn(RootAt(Base), AtomStack, RootAt(Base + 2), pfHidden);
    PopRoots(1);
  end
  else if ExposeToGuest then DefineOwn(RootAt(Base), AtomStack, RootAt(Base + 1), pfHidden);
  if ObjOf(RootAt(Base))^.OKind = okError then
  begin
    Provenance := RootAt(Base + 1);
    if (Line > 0) and (Column > 0) then
    begin
      PushRoot(StrFromUnicode(Source));
      PushRoot(MkPtr(NewArray(0, 4)));
      ArrayPush(ObjOf(RootAt(Base + 3)), RootAt(Base + 1));
      ArrayPush(ObjOf(RootAt(Base + 3)), RootAt(Base + 2));
      ArrayPush(ObjOf(RootAt(Base + 3)), MkInt(Line));
      ArrayPush(ObjOf(RootAt(Base + 3)), MkInt(Column));
      Provenance := RootAt(Base + 3);
    end;
    O := ObjOf(RootAt(Base));
    O^.Aux2 := Provenance;
    WriteBarrier(PCell(O), Provenance);
  end;
  PopRoots(TempTop - Base);
end;

function ErrorStackProvenance(E: TValue; out Stack: UnicodeString): Boolean;
var V: TValue; Fields: PValueArray;
begin
  Stack := '';
  Result := IsObject(E) and (ObjOf(E)^.OKind = okError);
  if not Result then Exit;
  V := ObjOf(E)^.Aux2;
  Fields := ErrorStackFields(V);
  if Fields <> nil then V := Fields^.Data[0];
  Result := IsString(V);
  if Result then Stack := StrToUnicode(StrOf(V));
end;

function ErrorSourceLocation(E: TValue; out Source: UnicodeString; out Line, Column: Integer): Boolean;
var Fields: PValueArray;
begin
  Result := False;
  if not IsObject(E) or (ObjOf(E)^.OKind <> okError) then Exit;
  Fields := ErrorStackFields(ObjOf(E)^.Aux2);
  if Fields = nil then Exit;
  Source := StrToUnicode(StrOf(Fields^.Data[1]));
  Line := IntOf(Fields^.Data[2]);
  Column := IntOf(Fields^.Data[3]);
  Result := True;
end;

function MakeError(Proto: TValue; const Msg: UnicodeString): TValue;
var O: PObj; M: TValue;
begin
  PushRoot(Proto);   { the message's allocation can move a young prototype }
  M := StrFromUnicode(Msg);
  PushRoot(M);
  O := NewObject(RootShapeFor(RootAt(TempTop - 2)), 4, okError);
  M := RootAt(TempTop - 1);
  PopRoots(2);
  AddProperty(O, AtomMessage, M, pfHidden);
  Result := MkPtr(O);
  { the stack, or under a profile without stack traces the site it was made at (AttachStack) }
  PushRoot(Result);
  AttachStack(Result);
  Result := RootAt(TempTop - 1);
  PopRoots(1);
end;

function ReserveErrorText(MsgLen: Int64; Extra: Int64; NameLen: Int64): Boolean;
var Stacks: Integer;
begin
  if (MsgLen + NameLen <= LONG_ERROR_MESSAGE) or MemDelivering then Exit(True);
  Stacks := 0;
  if ProfileStackTraces then
  begin
    Stacks := 1;
    if StackPathRoot <> '' then Stacks := 2;
  end;
  Result := HeapReserve(StringBytes(MsgLen) +
    Stacks * StringBytes(NameLen + 2 + MsgLen + STACK_TRACE_FRAME_LIMIT * STACK_FRAME_RESERVE) + Extra) or
    ThrowMemoryLimit;
end;

function ErrorProtoOfKind(const Kind: UnicodeString): TValue;
begin
  if Kind = 'TypeError' then Result := TypeErrorProto
  else if Kind = 'RangeError' then Result := RangeErrorProto
  else if Kind = 'SyntaxError' then Result := SyntaxErrorProto
  else if Kind = 'ReferenceError' then Result := ReferenceErrorProto
  else if Kind = 'URIError' then Result := URIErrorProto
  else if Kind = 'EvalError' then Result := EvalErrorProto
  else Result := ErrorProto;
end;

function ThrowError(const Kind, Msg: UnicodeString): Boolean;
var P, N: TValue; NameLen: Int64;
begin
  { a message that quotes what the script named, such as a property key, is as long as the script made it, and so is
    the name the stack's first line reads from the prototype when the script set one (AttachStack): the message and
    its stacks are reserved first, and when they do not fit the limit's RangeError is thrown instead }
  P := ErrorProtoOfKind(Kind);
  NameLen := 0;
  if IsObject(P) and DataPropertyOf(ObjOf(P), AtomName, N) and IsString(N) then NameLen := StrOf(N)^.Len;
  if not ReserveErrorText(Length(Msg), 0, NameLen) then Exit(False);
  { read again: the reservation can collect, and a young prototype (a new ShadowRealm's) moves }
  P := ErrorProtoOfKind(Kind);
  NativeRaising := True;
  try
    Pending := MakeError(P, Msg);
  finally
    NativeRaising := False;
  end;
  Result := False;
end;

function ThrowTypeError(const Msg: UnicodeString): Boolean;
begin
  Result := ThrowError('TypeError', Msg);
end;

{ ---------------- functions ---------------- }

function DescribeTemplate(P: Pointer): string;
var T: PFuncTemplate;
begin
  T := PFuncTemplate(P);
  Result := '?';
  if T = nil then Exit;
  if T^.Name <> nil then Result := string(StrToUnicode(T^.Name)) else Result := '<anon>';
  Result := Result + ' @' + string(T^.SourceName);
  if Length(T^.Lines) > 0 then Result := Result + ':' + IntToStr(T^.Lines[0]);
end;

{ the GC-verify report of a closure made with a bad upvalue array (out of NewClosure: its strings would give it an
  exception frame) }
procedure XBadClosure(T: PFuncTemplate; C: PObj); noinline;
begin
  {$PUSH}{$I-}   { the finding is written with I/O checks off: a failed write cannot raise }
  BeginEngineCheckReport;
  WriteLn(ErrOutput, 'closure ', DescribeTemplate(T), ' created with a bad upvalue array ', IntToHex(C^.Aux2, 16), ' minor ', GCMinorCount, ' temptop ', TempTop, ' cap ', TEMP_ROOTS_MAX);
  StopOnEngineCheck('closure upvalue');
  {$POP}
end;

function NewClosure(T: PFuncTemplate; Upvals: TValue): PObj;
begin
  PushRoot(Upvals);
  if not (T^.IsGenerator or T^.IsAsync) or (GenFunctionShape = nil) then Result := NewObject(FunctionShape, 3, okFunction)
  else if T^.IsGenerator and T^.IsAsync then Result := NewObject(AsyncGenFunctionShape, 3, okFunction)
  else if T^.IsGenerator then Result := NewObject(GenFunctionShape, 3, okFunction)
  else Result := NewObject(AsyncFunctionShape, 3, okFunction);
  Result^.Native := T;
  Result^.Aux2 := RootAt(TempTop - 1);
  Result^.Pad := UInt32(CurRealm) shl REALM_SHIFT;
  PopRoots(1);
  if GCVerify and not NurseryCellOK(Result^.Aux2) then XBadClosure(T, Result);
  if T^.IsArrow then Result^.OFlags := Result^.OFlags or 4;
  Result^.Slots[0] := MkInt(T^.Length);
  Result^.Slots[1] := MkPtr(T^.Name);
end;

function NewNativeFunction(Fn: TNativeFn; const Name: UnicodeString; Length: Integer): TValue;
var O: PObj;
begin
  O := NewObject(FunctionShape, 3, okNative);
  O^.Native := Pointer(@Fn);
  O^.Pad := UInt32(CurRealm) shl REALM_SHIFT;
  O^.Aux1 := MkPtr(AtomOf(Name));
  O^.Aux2 := MkInt(Length);
  O^.Slots[0] := MkInt(Length);
  O^.Slots[1] := MkPtr(AtomOf(Name));
  Result := MkPtr(O);
end;

{ an upvalue cell's value: an open cell's is its frame's register (VStack), a closed one's its own }
function UpvalRead(U: PUpval): TValue; inline;
begin
  if U^.StackIndex >= 0 then Result := VStack[U^.StackIndex] else Result := U^.Value;
end;

function ScriptFunctionTemplate(F: TValue): PFuncTemplate;
begin
  Result := nil;
  if IsObject(F) and (ObjOf(F)^.OKind = okFunction) then Result := PFuncTemplate(ObjOf(F)^.Native);
end;

function ClosureCaptureCount(F: TValue): Integer;
var T: PFuncTemplate;
begin
  T := ScriptFunctionTemplate(F);
  if T = nil then Exit(-1);
  Result := Length(T^.Upvals);
end;

function ClosureCaptureName(F: TValue; I: Integer): UnicodeString;
var T: PFuncTemplate;
begin
  Result := '';
  T := ScriptFunctionTemplate(F);
  if (T = nil) or (I < 0) or (I > High(T^.Upvals)) or (I > High(T^.UpvalNames)) or (T^.UpvalNames[I] = nil) then Exit;
  Result := StrToUnicode(T^.UpvalNames[I]);
end;

function ClosureCaptureValue(F: TValue; I: Integer): TValue;
var T: PFuncTemplate; O: PObj; VA: PValueArray; Cell: TValue;
begin
  Result := VUndefined;
  T := ScriptFunctionTemplate(F);
  if (T = nil) or (I < 0) or (I > High(T^.Upvals)) then Exit;
  O := ObjOf(F);
  if not IsPtr(O^.Aux2) then Exit;
  VA := PValueArray(PtrOf(O^.Aux2));
  if UInt32(I) >= VA^.Len then Exit;
  Cell := VA^.Data[I];
  if not IsPtr(Cell) then Exit;
  Result := UpvalRead(PUpval(PtrOf(Cell)));
end;

function ScriptFunctionSource(F: TValue; out Text: UnicodeString): Boolean;
var T: PFuncTemplate;
begin
  Text := '';
  T := ScriptFunctionTemplate(F);
  if (T = nil) or T^.SourceRange.IsEmpty then Exit(False);
  Text := T^.SourceRange.Get;
  Result := True;
end;

procedure RefuseNativeData(Data: UInt32); noinline;
begin
  raise EArgumentOutOfRangeException.CreateFmt('A native function''s data is at most %d, not %d',
    [MAX_NATIVE_DATA, Int64(Data)]);
end;

function NewNativeFunctionData(Fn: TNativeFn; const Name: UnicodeString; Length: Integer; Data: UInt32): TValue;
begin
  if Data > MAX_NATIVE_DATA then RefuseNativeData(Data);
  Result := NewNativeFunction(Fn, Name, Length);
  ObjOf(Result)^.Pad := ObjOf(Result)^.Pad or Data;
end;

function DefineOwn(O: TValue; Key: PStr; V: TValue; Flags: Byte): Boolean;
var P: PObj; S: Integer;
begin
  P := ObjOf(O);
  { the built-in constructors are the natives given a prototype property (Symbol and BigInt included: their
    [[Construct]] throws) }
  if (Key = AtomPrototype) and (P^.OKind = okNative) and IntrinsicsInit then P^.OFlags := P^.OFlags or 32;
  S := ShapeLookup(P^.Shape, Key);
  if S >= 0 then
  begin
    if P^.Shape^.PFlags[S] <> Flags then
    begin
      { flags change: same position, new attributes }
      ChangeFlags(P, Key, Flags);
      SetSlot(P, S, V);
    end
    else
      SetSlot(P, S, V);
  end
  else
    AddProperty(P, Key, V, Flags);
  Result := True;
end;

function DefineOwnGrowing(O: TValue; Key: PStr; V: TValue; Flags: Byte): Boolean;
begin
  PushRoot(O); PushRoot(V);
  Result := ReserveProperty(ObjOf(O), Key);
  O := RootAt(TempTop - 2); V := RootAt(TempTop - 1);
  PopRoots(2);
  if Result then Result := DefineOwn(O, Key, V, Flags);
end;

function DefineOwnChecked(O: TValue; Key: PStr; V: TValue; Flags: Byte): Boolean; inline;
begin
  if PropertyGrows(ObjOf(O)) then Result := DefineOwnGrowing(O, Key, V, Flags)
  else Result := DefineOwn(O, Key, V, Flags);
end;

procedure DefineHidden(O: TValue; const Name: UnicodeString; V: TValue);
begin
  DefineOwn(O, AtomOf(Name), V, pfHidden);
end;

procedure DefineNative(O: TValue; const Name: UnicodeString; Fn: TNativeFn; Length: Integer);
var F: TValue;
begin
  PushRoot(O);
  F := NewNativeFunction(Fn, Name, Length);
  O := RootAt(TempTop - 1);
  PopRoots(1);
  DefineOwn(O, AtomOf(Name), F, pfHidden);
end;

{ ES2026 §10.2.5 MakeConstructor(F [, writablePrototype [, prototype]]), §15.4.5, §15.5.3-15.5.4, §15.6.3-15.6.4,
  §20.2.1.1.1 CreateDynamicFunction: whether an okFunction object owns a 'prototype' property (ordinary functions,
  generator functions/methods, and async generator functions/methods; not arrows, non-generator methods, or plain
  async functions) }
function FunctionHasPrototype(O: PObj): Boolean; inline;
var T: PFuncTemplate;
begin
  if (O^.OFlags and 4) <> 0 then Exit(False);
  T := PFuncTemplate(O^.Native);
  Result := T^.IsGenerator or not (T^.IsArrow or T^.IsMethod or T^.IsAsync);
end;

{ ES2026 §10.2.5 MakeConstructor and §10.1.11.1 OrdinaryOwnPropertyKeys, for the functions FunctionHasPrototype names:
  inserts a function's lazily created 'prototype' property at its creation-time slot (immediately after 'length' and
  'name', ahead of any properties added before first use) while keeping prototype object allocation lazy }
procedure InsertFunctionPrototype(F, V: TValue); noinline;
var O: PObj; Old, NS: PShape; I, M, InsPos, Total, Over, NewCap: Integer; NO: PValueArray;
begin
  O := ObjOf(F);
  Old := O^.Shape;
  M := Old^.Count;
  InsPos := 0;
  if (InsPos < M) and (Old^.Keys[InsPos] = AtomLength) then Inc(InsPos);
  if (InsPos < M) and (Old^.Keys[InsPos] = AtomName) then Inc(InsPos);
  if InsPos = M then
  begin
    AddProperty(O, AtomPrototype, V, pfWritable);
    Exit;
  end;
  PushRoot(F); PushRoot(V);
  { a non-extensible object stays off the tree shapes extensible objects share (see DeleteProperty) }
  if Old^.IsDict or ((O^.OFlags and 8) <> 0) then NS := NewDictShape(Old^.Proto)
  else NS := RootShapeFor(Old^.Proto);
  for I := 0 to InsPos - 1 do NS := ShapeAdd(NS, Old^.Keys[I], Old^.PFlags[I]);
  NS := ShapeAdd(NS, AtomPrototype, pfWritable);
  for I := InsPos to M - 1 do NS := ShapeAdd(NS, Old^.Keys[I], Old^.PFlags[I]);
  Total := M + 1;
  Over := Total - O^.InlineCap;
  if (Over > 0) and ((O^.Overflow = nil) or (Over > Integer(O^.Overflow^.Cap))) then
  begin
    if O^.Overflow = nil then NewCap := Max(4, Over)
    else
    begin
      NewCap := Integer(O^.Overflow^.Cap) * 2;
      if NewCap < Over then NewCap := Over;
    end;
    NO := NewValueArray(NewCap);
    O := ObjOf(RootAt(TempTop - 2));
    if O^.Overflow <> nil then
    begin
      Move(O^.Overflow^.Data[0], NO^.Data[0], O^.Overflow^.Len * SizeOf(TValue));
      NO^.Len := O^.Overflow^.Len;
    end;
    O^.Overflow := NO;
    WriteBarrier(@O^.Hdr, MkPtr(NO));
    if (NO^.Hdr.Flags and cfOld) <> 0 then Remember(@NO^.Hdr);
  end;
  if (Over > 0) and (Integer(O^.Overflow^.Len) < Over) then O^.Overflow^.Len := Over;
  V := RootAt(TempTop - 1);
  for I := M - 1 downto InsPos do SetSlot(O, I + 1, GetSlot(O, I));
  SetSlot(O, InsPos, V);
  O^.Shape := NS;
  PopRoots(2);
end;

{ a function's 'prototype' object, created on first use }
{ FunctionPrototypeOf's first use of a function's prototype property: made in the function's realm (MakeConstructor
  ran when it was created) }
function MakeFunctionPrototype(F: TValue): TValue; noinline;
var O, P: PObj; T: PFuncTemplate;
begin
  O := ObjOf(F);
  if not FunctionHasPrototype(O) then Exit(VUndefined);
  T := PFuncTemplate(O^.Native);
  if T^.IsGenerator then
  begin
    { 15.5.4 / 15.6.4: a generator's prototype inherits %GeneratorPrototype% (or the async one) and has no
      constructor property }
    PushRoot(F);
    if T^.IsAsync then P := NewPlainObject(MapIntrinsic(AsyncGeneratorProto, CurRealm, FnRealm(O)), 4)
    else P := NewPlainObject(MapIntrinsic(GeneratorProto, CurRealm, FnRealm(O)), 4);
    PushRoot(MkPtr(P));
    InsertFunctionPrototype(RootAt(TempTop - 2), RootAt(TempTop - 1));
    Result := RootAt(TempTop - 1);
    PopRoots(2);
    Exit;
  end;
  PushRoot(F);
  P := NewPlainObject(MapIntrinsic(ObjectProto, CurRealm, FnRealm(O)), 4);
  PushRoot(MkPtr(P));
  AddProperty(P, AtomConstructor, RootAt(TempTop - 2), pfHidden);
  InsertFunctionPrototype(RootAt(TempTop - 2), RootAt(TempTop - 1));
  Result := RootAt(TempTop - 1);
  PopRoots(2);
end;

function FunctionPrototypeOf(F: TValue): TValue;
var O: PObj; S: Integer;
begin
  O := ObjOf(F);
  S := ShapeLookup(O^.Shape, AtomPrototype);
  if S >= 0 then Exit(GetSlot(O, S));
  if O^.OKind <> okFunction then Exit(VUndefined);
  Result := MakeFunctionPrototype(F);
end;

{ 10.1.14 GetPrototypeFromConstructor's Get(constructor, "prototype"): a function's own data property (made on
  first use), else a full [[Get]] (an accessor, a proxy, a bound function's own property), which can run code }
function PrototypeForConstruct(NewTarget: TValue; var Proto: TValue): Boolean;
var O: PObj; S: Integer;
begin
  O := ObjOf(NewTarget);
  S := ShapeLookup(O^.Shape, AtomPrototype);
  if ((S >= 0) and ((O^.Shape^.PFlags[S] and pfAccessor) = 0)) or
     ((S < 0) and (O^.OKind = okFunction) and FunctionHasPrototype(O)) then
  begin
    Proto := FunctionPrototypeOf(NewTarget);
    Exit(True);
  end;
  Result := GetV(NewTarget, AtomPrototype, Proto);
end;

{ OrdinaryCreateFromConstructor's intrinsicDefaultProto for constructor F, used when newTarget NT's prototype
  is not an object (10.1.14 step 3: the intrinsic of NT's realm): a built-in class written in a prelude (marked
  by MarkIntrinsicClass) falls back to its own prototype property, any other constructor to %Object.prototype% }
function DefaultConstructProto(F, NT: TValue; var P: TValue): Boolean;
var O: PObj; S, R, FR: Integer;
begin
  O := ObjOf(F);
  P := ObjectProto;
  FR := CurRealm;
  if (O^.OKind = okFunction) and ((O^.Pad and INTRINSIC_CLASS) <> 0) then
  begin
    S := ShapeLookup(O^.Shape, AtomPrototype);
    if (S >= 0) and ((O^.Shape^.PFlags[S] and pfAccessor) = 0) then
    begin
      P := GetSlot(O, S);
      FR := FnRealm(O);
    end;
  end;
  Result := True;
  { GetFunctionRealm(new.target): a revoked proxy throws even with one realm, also behind bound functions }
  if not MultiRealm and not GetFunctionRealm(NT, R) then Exit(False);
  if MultiRealm then
  begin
    if not GetFunctionRealm(NT, R) then Exit(False);
    P := MapIntrinsic(P, FR, R);
  end;
end;

procedure AppendIntrinsicRaw(V: TValue);
begin
  PushRoot(V);
  if not IsObject(IntrinsicList) then IntrinsicList := MkPtr(NewArray(0, 64));
  ArrayPush(ObjOf(IntrinsicList), RootAt(TempTop - 1));
  PopRoots(1);
end;

{ an intrinsic a prelude registers: in its realm's list, or the list of the deferred build registering it
  (Goccia.LazySetup), which holds that build's place in the realm's list }
procedure AppendIntrinsic(V: TValue);
begin
  if not LazyAddIntrinsic(V) then AppendIntrinsicRaw(V);
end;

{ markIntrinsic(V), for preludes: V is an intrinsic. A function is a built-in class (DefaultConstructProto):
  it and its prototype are registered.
  markIntrinsic(V, C): V, an intrinsic of the running realm, as the same intrinsic of constructor C's realm
  (10.1.14 GetPrototypeFromConstructor step 3 for a prelude's OrdinaryCreateFromConstructor) }
function MarkIntrinsicClass(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var O: PObj; S, R: Integer;
begin
  Res := VUndefined;
  if Argc >= 2 then
  begin
    if not GetFunctionRealm(Args[2], R) then Exit(False);
    Res := MapIntrinsic(Args[1], CurRealm, R);
    Exit(True);
  end;
  Result := True;
  if (Argc < 1) or not IsObject(Args[1]) then Exit;
  O := ObjOf(Args[1]);
  AppendIntrinsic(Args[1]);
  if O^.OKind <> okFunction then Exit;
  O := ObjOf(Args[1]);
  O^.Pad := O^.Pad or INTRINSIC_CLASS;
  S := ShapeLookup(O^.Shape, AtomPrototype);
  if (S >= 0) and ((O^.Shape^.PFlags[S] and pfAccessor) = 0) and IsObject(GetSlot(O, S)) then
    AppendIntrinsic(GetSlot(O, S));
end;

{ ---------------- property access ---------------- }

{ an index write an array keeps dense: anywhere below 4M elements, past that only within 1,024 of its length. A
  jump to several times the length past 4M would fill holes up to ArrayDenseMax (512 MB of them on a 64-bit build,
  past a 32-bit build's whole heap) for an array that holds a few elements }
function ArrayDenseOK(E: PValueArray; Idx: Int64): Boolean; inline;
begin
  { past ArrayDenseMax an index is a property of the shape and the length is kept apart (ArraySetLengthSparse) }
  Result := (Idx < ArrayDenseMax) and ((Idx < 4 * 1024 * 1024) or (Idx < Int64(E^.Len) + 1024));
end;

{ [[Delete]] on an ordinary object: a non-configurable property stays (the delete reports false) }
{ 10.4.4 a mapped arguments object: okArgumentsOrd whose Aux1 is the parameter map, a value array whose entry I
  is parameter I's upvalue (open while the call runs, then closed) or undefined once the index is unmapped }
function ArgsMapCell(O: PObj; Key: PStr; var Idx: Int64): PUpval;
var E: PValueArray;
begin
  Result := nil;
  if (O^.OKind <> okArgumentsOrd) or ((O^.Aux1 shr 48) <> TAG_PTR_HI) then Exit;
  if not IndexFromString(Key, Idx) then Exit;
  E := PValueArray(PtrOf(O^.Aux1));
  if (Idx >= E^.Len) or ((E^.Data[Idx] shr 48) <> TAG_PTR_HI) then Exit;
  Result := PUpval(PtrOf(E^.Data[Idx]));
end;

function ArgsMapGet(U: PUpval): TValue;
begin
  Result := UpvalRead(U);
end;

{ The compiler supplies one type code per index in Aux2, up to the last typed parameter. Only a live
  mapping applies the code. Keeping it on the object also covers closed and suspended parameter cells. }
function ArgsMapCheck(O: PObj; Idx: Int64; V: TValue): Boolean;
var Types: PStr; Code: QWord;
begin
  if not IsString(O^.Aux2) then Exit(True);
  Types := StrOf(O^.Aux2);
  if Idx >= Types^.Len then Exit(True);
  Code := Ord(StrChars(Types)[Idx]);
  Result := XTypeOK(V, Code) or XThrowTypeMismatch(V, Code);
end;

procedure ArgsMapSet(U: PUpval; V: TValue);
begin
  if U^.StackIndex >= 0 then VStack[U^.StackIndex] := V
  else
  begin
    U^.Value := V;
    WriteBarrier(@U^.Hdr, V);
  end;
end;

function ArgsMapStore(O: PObj; U: PUpval; Idx: Int64; V: TValue): Boolean;
begin
  Result := ArgsMapCheck(O, Idx, V);
  if Result then ArgsMapSet(U, V);
end;

procedure ArgsUnmap(O: PObj; Idx: Int64);
begin
  ValueArrayStore(PValueArray(PtrOf(O^.Aux1)), Idx, VUndefined);
end;

{ CreateMappedArgumentsObject's parameter map: the arguments object in register ArgsReg made ordinary (its
  indices shape properties), its first N indices aliasing the parameter registers 1 .. N }
function XMapArguments(Base, N, ArgsReg: Integer): Boolean; noinline;
var E: PValueArray; I: Integer; V: TValue;
begin
  if not DemoteArgumentsChecked(VStack[Base + ArgsReg]) then Exit(False);
  E := NewValueArray(N);
  E^.Len := N;
  for I := 0 to N - 1 do E^.Data[I] := VUndefined;
  PushRoot(MkPtr(E));
  for I := 0 to N - 1 do
  begin
    V := FindOrOpenUpval(Base + 1 + I);
    ValueArrayStore(PValueArray(PtrOf(RootAt(TempTop - 1))), I, V);
  end;
  ObjOf(VStack[Base + ArgsReg])^.Aux1 := RootAt(TempTop - 1);
  WriteBarrier(@ObjOf(VStack[Base + ArgsReg])^.Hdr, RootAt(TempTop - 1));
  PopRoots(1);
  Result := True;
end;

function DeleteIfConfigurable0(O: PObj; Key: PStr): Boolean; forward;

{ 10.4.4.5 [[Delete]]: an index deleted from a mapped arguments object is unmapped }
function DeleteIfConfigurable(O: PObj; Key: PStr): Boolean;
var U: PUpval; Idx: Int64;
begin
  if (Key = AtomLength) and (O^.Hdr.Extra <> 0) then TAWatchedChanged(O);
  { strict-types: a deleted typed var property loses its type (a configurable one: a var of non-strict eval code,
    or a property the var was declared over) }
  if (GTypeCount <> 0) and (GlobalTypeCodeOf(O, Key) <> 0) then
  begin
    Result := DeleteIfConfigurable0(O, Key);
    if Result then GlobalVarTypeDrop(O, Key);
    Exit;
  end;
  U := ArgsMapCell(O, Key, Idx);
  if U = nil then Exit(DeleteIfConfigurable0(O, Key));
  PushRoot(MkPtr(O));
  Result := DeleteIfConfigurable0(O, Key);
  O := ObjOf(RootAt(TempTop - 1));
  PopRoots(1);
  if Result then ArgsUnmap(O, Idx);
end;

function DeleteIfConfigurable0(O: PObj; Key: PStr): Boolean;
var S: Integer; Idx: Int64; V: TValue; Found: Boolean;
begin
  S := ShapeLookup(O^.Shape, Key);
  if (S >= 0) and ((O^.Shape^.PFlags[S] and pfConfigurable) = 0) then Exit(False);
  if (O^.OKind = okTypedArray) and (S < 0) and CanonicalNumericNonIndex(Key) then Exit(True);
  if (O^.OKind = okModuleNS) and ((Key^.Hdr.Extra and kfSymbol) = 0) then
  begin
    NSLookup(O, Key, False, V, Found);
    Exit(not Found);   { 10.4.6.10 }
  end;
  { an array's length, a String object's length and characters: non-configurable }
  if (S < 0) and (O^.OKind = okArray) and (Key = AtomLength) then Exit(False);
  if (S < 0) and (O^.OKind = okStringObj) and
     ((Key = AtomLength) or (IndexFromString(Key, Idx) and (Idx < StrOf(O^.Aux1)^.Len))) then Exit(False);
  if (O^.OKind = okArguments) and (Key = AtomLength) then
  begin
    O := ObjOf(DemoteArguments(MkPtr(O)));
    DeleteProperty(O, Key);
    Exit(True);
  end;
  if (S < 0) and IndexFromString(Key, Idx) then
  begin
    { 10.4.5.6: a typed array's in-bounds element is not deletable }
    if O^.OKind = okTypedArray then Exit(Idx >= TALength(O));
    { an element (default attributes; non-configurable ones live in the shape) }
    if (O^.Elements <> nil) and (Idx < O^.Elements^.Len) then
    begin
      O^.Elements^.Data[Idx] := VHole;
      Exit(True);
    end;
  end;
  { a function's 'prototype' not created yet is non-configurable too }
  if (S < 0) and (O^.OKind = okFunction) and (Key = AtomPrototype) and FunctionHasPrototype(O) then
    Exit(False);
  { deleting 'length' or 'name' before 'prototype' is materialized: materialize 'prototype' first so its
    creation-time position stays ahead of any later or re-created properties }
  if (S >= 0) and (O^.OKind = okFunction) and ((Key = AtomLength) or (Key = AtomName)) and
     (ShapeLookup(O^.Shape, AtomPrototype) < 0) and FunctionHasPrototype(O) then
  begin
    PushRoot(MkPtr(O));
    FunctionPrototypeOf(MkPtr(O));
    O := ObjOf(RootAt(TempTop - 1));
    PopRoots(1);
  end;
  DeleteProperty(O, Key);
  Result := True;
end;

function TypeErrorRead(Obj: TValue; Key: PStr): Boolean;
begin
  if Obj = VNull then Result := ThrowTypeError('Cannot read properties of null (reading ''' + StrToUnicode(Key) + ''')')
  else Result := ThrowTypeError('Cannot read properties of undefined (reading ''' + StrToUnicode(Key) + ''')');
end;

function ProtoForPrimitive(V: TValue): TValue; inline;
begin
  if IsNumber(V) then Result := NumberProto
  else if (V = VTrue) or (V = VFalse) then Result := BooleanProto
  else if IsString(V) then Result := StringProto
  else if IsPtr(V) and (PCell(PtrOf(V))^.Kind = ckSymbol) then Result := SymbolProto
  else if IsBigInt(V) then Result := BigIntProto
  else Result := VNull;
end;

{ Keep in sync with HasVirtualProp below whenever a new computed own property is added. }
function VirtualProp(O: PObj; Key: PStr; var Res: TValue): Boolean;
var T: PFuncTemplate; Idx: Int64;
begin
  Result := False;
  case O^.OKind of
    okArray, okArguments:
      if Key = AtomLength then
      begin
        if (O^.OFlags and ofBigLen) = 0 then Res := MkInt(O^.Elements^.Len) else Res := MkNumber(ArrayLength(O));
        Exit(True);
      end;
    okStringObj:
      begin
        if Key = AtomLength then begin Res := MkInt(StrOf(O^.Aux1)^.Len); Exit(True); end;
        if IndexFromString(Key, Idx) and (Idx < StrOf(O^.Aux1)^.Len) then
        begin
          Res := ShortSubString(StrOf(O^.Aux1), Idx, 1);
          Exit(True);
        end;
      end;
  end;
end;

{ whether O has a computed own property for Key without allocating or materializing it (VirtualProp plus a
  function's lazily created 'prototype') }
function HasVirtualProp(O: PObj; Key: PStr): Boolean; inline;
var Idx: Int64;
begin
  Result := False;
  case O^.OKind of
    okArray, okArguments:
      Result := Key = AtomLength;
    okStringObj:
      Result := (Key = AtomLength) or (IndexFromString(Key, Idx) and (Idx < StrOf(O^.Aux1)^.Len));
    okFunction:
      Result := (Key = AtomPrototype) and FunctionHasPrototype(O);
  end;
end;

{ property lookup on an object chain; Receiver is the this for getters }
function ProxyGet(PV: TValue; Key: PStr; Receiver: TValue; var Res: TValue): Boolean; forward;

function GetFromObject(O: PObj; Key: PStr; Receiver: TValue; var Res: TValue): Boolean;
var S: Integer; Flags: Byte; Acc: PAccessor; P: TValue; Idx: Int64; V: TValue; Found: Boolean; U: PUpval;
begin
  while True do
  begin
    if O^.OKind = okProxy then Exit(ProxyGet(MkPtr(O), Key, Receiver, Res));
    { 10.4.4.3 [[Get]] of a mapped index: the parameter's current value }
    if (O^.OKind = okArgumentsOrd) and ((O^.Aux1 shr 48) = TAG_PTR_HI) then
    begin
      U := ArgsMapCell(O, Key, Idx);
      if U <> nil then begin Res := ArgsMapGet(U); Exit(True); end;
    end;
    if (O^.OKind = okModuleNS) and ((Key^.Hdr.Extra and kfSymbol) = 0) then
    begin
      if not NSLookup(O, Key, True, Res, Found) then Exit(False);
      if not Found then Res := VUndefined;
      Exit(True);
    end;
    { 10.4.5.4: a typed array's integer index is its element or undefined, never inherited }
    if (O^.OKind = okTypedArray) and IndexFromString(Key, Idx) then
    begin
      if Idx < TALength(O) then Res := TAGet(O, Idx) else Res := VUndefined;
      Exit(True);
    end;
    if (O^.OKind = okTypedArray) and CanonicalNumericNonIndex(Key) then begin Res := VUndefined; Exit(True); end;
    S := ShapeLookup(O^.Shape, Key);
    if S >= 0 then
    begin
      Flags := O^.Shape^.PFlags[S];
      V := GetSlot(O, S);
      if (Flags and pfAccessor) <> 0 then
      begin
        Acc := PAccessor(PtrOf(V));
        if Acc^.Getter = VUndefined then begin Res := VUndefined; Exit(True); end;
        AccessorGetKey := Key;
        Exit(CallValue(Acc^.Getter, Receiver, nil, 0, Res));
      end;
      Res := V;
      Exit(True);
    end;
    if VirtualProp(O, Key, Res) then Exit(True);
    if (O^.Elements <> nil) and IndexFromString(Key, Idx) then
    begin
      if Idx < O^.Elements^.Len then
      begin
        Res := O^.Elements^.Data[Idx];
        if Res <> VHole then Exit(True);
      end;
    end;
    if (O^.OKind = okFunction) and (Key = AtomPrototype) and FunctionHasPrototype(O) then
    begin
      Res := FunctionPrototypeOf(MkPtr(O));
      Exit(True);
    end;
    P := O^.Shape^.Proto;
    if not IsObject(P) then begin Res := VUndefined; Exit(True); end;
    O := ObjOf(P);
  end;
end;

function GetV(Obj: TValue; Key: PStr; var Res: TValue): Boolean;
var Idx: Int64; S: PStr; P: TValue;
begin
  if IsObject(Obj) then Exit(GetFromObject(ObjOf(Obj), Key, Obj, Res));
  if IsNullish(Obj) then Exit(TypeErrorRead(Obj, Key));
  if IsString(Obj) then
  begin
    S := StrOf(Obj);
    if Key = AtomLength then begin Res := MkInt(S^.Len); Exit(True); end;
    if IndexFromString(Key, Idx) and (Idx < S^.Len) then
    begin
      Res := ShortSubString(S, Idx, 1);
      Exit(True);
    end;
  end;
  P := ProtoForPrimitive(Obj);
  if not IsObject(P) then begin Res := VUndefined; Exit(True); end;
  Result := GetFromObject(ObjOf(P), Key, Obj, Res);
end;


{ An arguments object keeps its length equal to its element count, which the array fast paths rely on. An
  operation that would break that (a new index, a write, define or delete of length) first turns it into an
  ordinary object with the indices and length as shape properties. Returns the object (it may have moved).
  ECMA-262 (es2026, snapshot 0248456c) 10.4.4.6 CreateUnmappedArgumentsObject and 10.4.4.7
  CreateMappedArgumentsObject create length before @@iterator and callee, and 10.1.11.1 OrdinaryOwnPropertyKeys lists
  string and symbol keys in creation order. The virtual length is listed ahead of the shape's keys, so the indices
  and length go ahead of them here too: the shape is built again from the prototype's root, with the indices and
  length first and then the keys it held, in their order (@@iterator, callee, and what the script added). }
function DemoteArguments(Obj: TValue): TValue;
var I, J, N, M, K, Total, Over: Integer; O: PObj; Old, NS: PShape; E, NO: PValueArray;
begin
  PushRoot(Obj);
  O := ObjOf(Obj);
  Old := O^.Shape;
  M := Old^.Count;
  N := O^.Elements^.Len;
  { the new shape (atoms and shapes live outside the collected heap: nothing here can collect) }
  NS := RootShapeFor(Old^.Proto);
  K := 0;
  for I := 0 to N - 1 do
    if O^.Elements^.Data[I] <> VHole then
    begin
      NS := ShapeAdd(NS, IntAtom(I), pfDefault);
      Inc(K);
    end;
  NS := ShapeAdd(NS, AtomLength, pfHidden);
  for I := 0 to M - 1 do NS := ShapeAdd(NS, Old^.Keys[I], Old^.PFlags[I]);
  Total := K + 1 + M;
  { room for Total slots: the overflow grows to hold them, keeping the slots the object has }
  Over := Total - O^.InlineCap;
  if (Over > 0) and ((O^.Overflow = nil) or (Over > Integer(O^.Overflow^.Cap))) then
  begin
    NO := NewValueArray(Over);
    O := ObjOf(RootAt(TempTop - 1));
    if O^.Overflow <> nil then Move(O^.Overflow^.Data[0], NO^.Data[0], O^.Overflow^.Len * SizeOf(TValue));
    O^.Overflow := NO;
    WriteBarrier(@O^.Hdr, MkPtr(NO));
    if (NO^.Hdr.Flags and cfOld) <> 0 then Remember(@NO^.Hdr);
  end;
  if (Over > 0) and (Integer(O^.Overflow^.Len) < Over) then O^.Overflow^.Len := Over;
  { the shape's values move up past the indices and length, from the last, so none is overwritten before it moves.
    A non-extensible object may share NS with extensible ones: every tier's cached add transition checks
    extensibility first (as for a frozen object, whose shape ChangeFlags builds again from the root) }
  for I := M - 1 downto 0 do SetSlot(O, K + 1 + I, GetSlot(O, I));
  SetSlot(O, K, MkInt(N));
  E := O^.Elements;
  J := 0;
  for I := 0 to N - 1 do
    if E^.Data[I] <> VHole then
    begin
      SetSlot(O, J, E^.Data[I]);
      Inc(J);
    end;
  O^.Shape := NS;
  O^.Elements := nil;
  O^.OKind := okArgumentsOrd;
  Result := RootAt(TempTop - 1);
  PopRoots(1);
end;

function DemoteArgumentsChecked(var Obj: TValue): Boolean;
var N: Integer; Room: Int64;
begin
  { the indexes, the length and what the script added }
  N := ObjOf(Obj)^.Elements^.Len + 1 + ObjOf(Obj)^.Shape^.Count;
  if N > SMALL_ELEMENTS then
  begin
    { a slot for each, its place in the shape, and an index's name, which stays for as long as the engine does }
    Room := ValueArrayBytes(N) + WideShapeBytes(N) + IndexNameBytes(ObjOf(Obj)^.Elements^.Len);
    PushRoot(Obj);
    Result := ReserveHeap(Room);
    Obj := RootAt(TempTop - 1);
    PopRoots(1);
    if not Result then Exit;
  end;
  Obj := DemoteArguments(Obj);
  Result := True;
end;

function DeleteOrdinary(V: TValue; Key: PStr; var Ok: Boolean): Boolean; inline;
begin
  if (ObjOf(V)^.OKind = okArguments) and (Key = AtomLength) and not DemoteArgumentsChecked(V) then Exit(False);
  Ok := DeleteIfConfigurable(ObjOf(V), Key);
  Result := True;
end;

function NSLookup(O: PObj; Key: PStr; WantValue: Boolean; var V: TValue; var Found: Boolean): Boolean;
var E: PValueArray; Lo, Hi, M, C: Integer; Cell: TValue;
begin
  Found := False;
  Result := True;
  { a deferred namespace (OFlags 16): "then" is no export of it; any other string key evaluates its module first }
  if (O^.OFlags and 16) <> 0 then
  begin
    if StrToUnicode(Key) = 'then' then Exit;
    PushRoot(MkPtr(O));
    Result := NSDeferHook(RootAt(TempTop - 1));
    O := ObjOf(RootAt(TempTop - 1));
    PopRoots(1);
    if not Result then Exit;
  end;
  E := ObjOf(O^.Aux1)^.Elements;
  Lo := 0; Hi := E^.Len div 2 - 1;
  while Lo <= Hi do
  begin
    M := (Lo + Hi) div 2;
    C := StrCompare(PStr(PtrOf(E^.Data[M * 2])), Key);
    if C = 0 then
    begin
      Found := True;
      if not WantValue then Exit;
      Cell := E^.Data[M * 2 + 1];
      if PUpval(PtrOf(Cell))^.StackIndex >= 0 then V := VStack[PUpval(PtrOf(Cell))^.StackIndex]
      else V := PUpval(PtrOf(Cell))^.Value;
      if V = VHole then
        Exit(ThrowError('ReferenceError', 'Cannot access ''' + StrToUnicode(Key) + ''' before initialization'));
      Exit;
    end;
    if C < 0 then Lo := M + 1 else Hi := M - 1;
  end;
end;

{ 7.1.14 StringToBigInt (decimal, or 0x / 0o / 0b without a sign); False: not a StringIntegerLiteral }
{ 7.1.4.1.1 StrWhiteSpaceChar: WhiteSpace or LineTerminator (Pascal's Trim takes every control character and
  none above U+0020) }
function IsStrWhiteSpace(C: WideChar): Boolean; inline;
begin
  case Ord(C) of
    9..13, 32, $A0, $1680, $2000..$200A, $2028, $2029, $202F, $205F, $3000, $FEFF: Result := True;
  else
    Result := False;
  end;
end;

function StringToBigIntV(S: PStr; var B: TValue): Boolean;
const
  SKIPPED_CHARS_PER_POLL = 16384;
var P: PWideChar; I, Radix, L, H, PollLeft: Integer; Neg: Boolean; Short: Int64; R: TBigInteger;
begin
  P := StrChars(S);
  L := 0;
  H := S^.Len - 1;
  { a countdown, not `if (I and 255) = 0`: FPC 3.3.1 before 3.3.1+10 drops that test after an add to the same variable
    in memory and branches on the add's flags (frostney/fpc-toolchain#23), so an i386 build would never poll.
    scripts/engine/listing-scan.sh finds the pattern }
  PollLeft := SKIPPED_CHARS_PER_POLL;
  while (L <= H) and IsStrWhiteSpace(P[L]) do
  begin
    Inc(L);
    Dec(PollLeft);
    if PollLeft = 0 then
    begin
      PollLeft := SKIPPED_CHARS_PER_POLL;
      if InterruptPending then Exit(False);
    end;
  end;
  while (H >= L) and IsStrWhiteSpace(P[H]) do
  begin
    Dec(H);
    Dec(PollLeft);
    if PollLeft = 0 then
    begin
      PollLeft := SKIPPED_CHARS_PER_POLL;
      if InterruptPending then Exit(False);
    end;
  end;
  Result := False;
  Neg := False;
  Radix := 10;
  I := L;
  if L > H then begin B := BigFromInt64(0); Exit(True); end;
  if (H - L + 1 > 2) and (P[L] = '0') and CharInSet(P[L + 1], ['x', 'X', 'o', 'O', 'b', 'B']) then
  begin
    case P[L + 1] of
      'x', 'X': Radix := 16;
      'o', 'O': Radix := 8;
    else Radix := 2;
    end;
    I := L + 2;
  end
  else if (P[L] = '+') or (P[L] = '-') then
  begin
    Neg := P[L] = '-';
    I := L + 1;
  end;
  if I > H then Exit;
  { leading zeros make no value to multiply }
  while (I <= H) and (P[I] = '0') do
  begin
    Inc(I);
    Dec(PollLeft);
    if PollLeft = 0 then
    begin
      PollLeft := SKIPPED_CHARS_PER_POLL;
      if InterruptPending then Exit;
    end;
  end;
  if H - I < SHORT_DIGITS then
  begin
    Short := TBigInteger.ShortDigitsValue(P + I, H - I + 1, Radix);
    if Short < 0 then Exit;
    if Neg then Short := -Short;
    B := BigFromInt64(Short);
    Exit(True);
  end;
  { the conversion stops at a spent limit (TBigInteger's abort check), False as for no literal, and the caller polls
    before it reads False as one }
  if not TBigInteger.TryFromDigits(P + I, H - I + 1, Radix, R) then Exit;
  { a value past the largest BigInt is no literal either, as in V8 }
  if R.LimbCount > MAX_BIGINT_BITS div 32 then Exit;
  if Neg then R := R.Negate;
  B := BigToValue(R);
  Result := True;
end;

function ToBigIntV(V: TValue; var B: TValue): Boolean;
var P: TValue;
begin
  if IsObject(V) then
  begin
    if not ToPrimitiveHint(V, phNumber, P) then Exit(False);
    V := P;
  end;
  if IsBigInt(V) then begin B := V; Exit(True); end;
  if V = VTrue then begin B := BigFromInt64(1); Exit(True); end;
  if V = VFalse then begin B := BigFromInt64(0); Exit(True); end;
  if IsString(V) then
  begin
    if not StringToBigIntV(StrOf(V), B) then
    begin
      if Interrupt <> 0 then Exit(PollDeadlineLimits);
      Exit(ThrowError('SyntaxError', 'Cannot convert ' + StrToUnicode(StrOf(V)) + ' to a BigInt'));
    end;
    Exit(True);
  end;
  if IsNumber(V) then Exit(ThrowTypeError('Cannot convert a Number to a BigInt'));
  if IsPtr(V) and (PCell(PtrOf(V))^.Kind = ckSymbol) then Exit(ThrowTypeError('Cannot convert a Symbol value to a BigInt'));
  Result := ThrowTypeError('Cannot convert ' + TypeOfStr(V) + ' to a BigInt');
end;

function CanonicalNumericNonIndex(Key: PStr): Boolean;
var C: WideChar; Idx: Int64;
begin
  Result := False;
  if (Key^.Hdr.Extra <> 0) or (Key^.Len = 0) or IndexFromString(Key, Idx) then Exit;
  C := StrChars(Key)[0];
  if not ((C = '-') or ((C >= '0') and (C <= '9')) or (C = 'I') or (C = 'N')) then Exit;
  if StrToUnicode(Key) = '-0' then Exit(True);
  { CanonicalNumericIndexString: ToString(ToNumber(Key)) = Key, through a Pascal string: nothing here allocates
    on the heap, so the callers' object pointers stay valid across it }
  Result := UnicodeString(Goccia.NumericText.NumberToString(PrimitiveToNumber(MkPtr(Key)))) = StrToUnicode(Key);
end;

function TAStoreValue(O: TValue; Idx: Int64; V: TValue): Boolean;
var D: Double; B: TValue; P: PObj;
begin
  PushRoot(O);
  if TAIsBig(ObjOf(O)) then
  begin
    if not ToBigIntV(V, B) then begin PopRoots(1); Exit(False); end;
    P := ObjOf(RootAt(TempTop - 1));
    if (Idx >= 0) and (Idx < TALength(P)) then TASetBig(P, Idx, BigToU64(B));
  end
  else
  begin
    if IsInt(V) then D := IntOf(V)
    else if not ToNumberV(V, D) then begin PopRoots(1); Exit(False); end;
    P := ObjOf(RootAt(TempTop - 1));
    if (Idx >= 0) and (Idx < TALength(P)) then TASet(P, Idx, D);
  end;
  PopRoots(1);
  Result := True;
end;

{ cold: the name an error message gives Obj, its constructor's name as V8 writes it (#<Name>): copied now, because the
  object may move before the message is built. Reads no accessor and runs no code }
procedure NoteSetFailName(Obj: TValue);
var C, N: TValue; Nm: UnicodeString; I: Integer;
begin
  Nm := 'Object';
  if IsObject(Obj) and (ObjOf(Obj)^.OKind <> okProxy) and DataPropertyOf(ObjOf(Obj), AtomConstructor, C) and
     IsObject(C) then
  begin
    // a prelude interface object (DOMException, Blob, File) is a Proxy whose name Host_NameProxy recorded; a
    // script's own Proxy carries no record and keeps the fallback
    if ObjOf(C)^.OKind = okProxy then
    begin
      if ObjOf(C)^.Native <> nil then Nm := StrToUnicode(PStr(ObjOf(C)^.Native));
    end
    else if DataPropertyOf(ObjOf(C), AtomName, N) and IsString(N) and (StrOf(N)^.Len > 0) then
      Nm := StrToUnicode(StrOf(N));
  end;
  SetFailNameLen := Length(Nm);
  if SetFailNameLen > 64 then SetFailNameLen := 64;
  for I := 0 to SetFailNameLen - 1 do SetFailName[I] := Nm[I + 1];
end;

function SetOnObjectOk(Obj: TValue; Key: PStr; V: TValue; var Ok: Boolean): Boolean; forward;

{ SetOnObjectOk at a deferred property's placeholder (Goccia.LazySetup), slot S of H (Obj itself or an object it
  inherits from): the build, then the set again from the start, which finds the property the build defined }
function SetLazyAgain(H: PObj; S: Integer; Obj: TValue; Key: PStr; V: TValue; var Ok: Boolean): Boolean; noinline;
begin
  PushRoot(Obj); PushRoot(V);
  if not LazyMaterialize(H, S) then begin PopRoots(2); Exit(False); end;
  V := RootAt(TempTop - 1);
  Obj := RootAt(TempTop - 2);
  PopRoots(2);
  Result := SetOnObjectOk(Obj, Key, V, Ok);
end;

{ 10.1.9.2 OrdinarySetWithOwnDescriptor (receiver = the object): Ok False where [[Set]] returns false }
function SetOnObjectOk(Obj: TValue; Key: PStr; V: TValue; var Ok: Boolean): Boolean;
var O, W: PObj; S: Integer; Flags: Byte; P: TValue; Acc: PAccessor; Idx: Int64; Dummy: TValue;
  U: PUpval;
begin
  Ok := True;
  O := ObjOf(Obj);
  if O^.OKind = okProxy then Exit(ProxySetHook(Obj, Key, V, Obj, Ok));
  if O^.OKind = okModuleNS then begin SetFailReason := sfReadOnly; Ok := False; Exit(True); end;   { 10.4.6.9 [[Set]]: false }
  { strict-types: a typed var's property of a global object, whether a data property or an accessor whose setter
    would take the value }
  if (GTypeCount <> 0) and not GlobalTypeOK(O, Key, V) then Exit(False);
  { 10.4.3: a String object's characters and length are non-writable own properties }
  if (O^.OKind = okStringObj) and ((Key = AtomLength) or (IndexFromString(Key, Idx) and (Idx < StrOf(O^.Aux1)^.Len))) then
  begin SetFailReason := sfReadOnly; Ok := False; Exit(True); end;
  { 10.4.5.5 [[Set]] with the typed array as its own receiver: TypedArraySetElement, always true (false on an
    immutable buffer) }
  if O^.OKind = okTypedArray then
  begin
    if ViewImmutable(O) and (IndexFromString(Key, Idx) or CanonicalNumericNonIndex(Key)) then
    begin
      SetFailReason := sfReadOnly;
      Ok := False;
      Exit(True);
    end;
    if IndexFromString(Key, Idx) then Exit(TAStoreValue(Obj, Idx, V));
    if CanonicalNumericNonIndex(Key) then Exit(TAStoreValue(Obj, -1, V));
  end;
  { 10.4.4.4 [[Set]] with the arguments object as its own receiver: a mapped index's parameter too }
  if (O^.OKind = okArgumentsOrd) and ((O^.Aux1 shr 48) = TAG_PTR_HI) then
  begin
    U := ArgsMapCell(O, Key, Idx);
    if (U <> nil) and not ArgsMapStore(O, U, Idx, V) then Exit(False);
  end;
  if (O^.OKind = okArguments) and ((Key = AtomLength) or (IndexFromString(Key, Idx) and (Idx >= O^.Elements^.Len))) then
  begin
    PushRoot(V);
    if not DemoteArgumentsChecked(Obj) then begin PopRoots(1); Exit(False); end;
    V := RootAt(TempTop - 1);
    PopRoots(1);
    O := ObjOf(Obj);
  end;
  S := ShapeLookup(O^.Shape, Key);
  if S >= 0 then
  begin
    Flags := O^.Shape^.PFlags[S];
    if (Flags and pfAccessor) <> 0 then
    begin
      { a deferred property (Goccia.LazySetup): its build first, then the set again }
      if LazySlot(O, S) then Exit(SetLazyAgain(O, S, Obj, Key, V, Ok));
      Acc := PAccessor(PtrOf(GetSlot(O, S)));
      if Acc^.Setter = VUndefined then begin SetFailReason := sfGetterOnly; NoteSetFailName(Obj); Ok := False; Exit(True); end;
      Exit(CallValue(Acc^.Setter, Obj, @V, 1, Dummy));
    end;
    if (Flags and pfWritable) = 0 then begin SetFailReason := sfReadOnly; Ok := False; Exit(True); end;
    SetSlot(O, S, V);
    Exit(True);
  end;
  { a function's own 'prototype' not created yet (FunctionPrototypeOf): writable, so the value just becomes it }
  if (O^.OKind = okFunction) and (Key = AtomPrototype) and FunctionHasPrototype(O) then
  begin
    InsertFunctionPrototype(MkPtr(O), V);
    Exit(True);
  end;
  { an own element (a default data property) }
  if (O^.Elements <> nil) and IndexFromString(Key, Idx) and (Idx < O^.Elements^.Len) and
     (O^.Elements^.Data[Idx] <> VHole) and (O^.OKind <> okTypedArray) then
  begin
    ValueArrayStore(O^.Elements, Idx, V);
    Exit(True);
  end;
  if O^.OKind = okArray then
  begin
    if Key = AtomLength then
    begin
      { ES2026 §10.1.9.2 OrdinarySetWithOwnDescriptor step 2.a: the length read before the value is converted }
      if (O^.OFlags and 128) <> 0 then begin SetFailReason := sfReadOnly; Ok := False; Exit(True); end;   { a read-only length }
      { step 2.d.iv: the array's [[DefineOwnProperty]] of length with only the value, §10.4.2.4 ArraySetLength.
        Its conversions of V may make the length read-only (a valueOf that freezes the array); the length the
        array already has is then accepted, any other refused }
      Exit(ArraySetLengthHook(Obj, V, Ok));
    end;
  end;
  { setters and read-only properties on the prototype chain }
  if O^.Shape^.Proto <> VNull then
  begin
    P := O^.Shape^.Proto;
    while IsObject(P) do
    begin
      W := ObjOf(P);
      { a proxy on the chain: its [[Set]] with this object as the receiver }
      if W^.OKind = okProxy then Exit(ProxySetHook(P, Key, V, Obj, Ok));
      { 10.4.6.9 a module namespace on the chain: its [[Set]] returns false for every key }
      if W^.OKind = okModuleNS then begin SetFailReason := sfReadOnly; Ok := False; Exit(True); end;
      { an own property the object model computes instead of storing (HasVirtualProp) decides like any data property
        (10.1.9.2 step 2): a String object's length and characters (10.4.3) and a read-only array length (10.4.2) are
        non-writable and refuse; an array's or arguments object's writable length and a function's 'prototype' not
        created yet end the walk, whatever lies farther up. A property the shape stores keeps its own attributes
        there and decides below: a function's 'prototype' once created may have been made read-only }
      if HasVirtualProp(W, Key) and (ShapeLookup(W^.Shape, Key) < 0) then
      begin
        if (W^.OKind = okStringObj) or ((W^.OKind = okArray) and ((W^.OFlags and 128) <> 0)) then
        begin SetFailReason := sfReadOnly; Ok := False; Exit(True); end;
        Break;
      end;
      { 10.4.5.5 a typed array on the chain answers a canonical numeric key: an invalid index sets nothing (true), a
        valid one is a writable data property, so the receiver gets its own }
      if W^.OKind = okTypedArray then
        if ViewImmutable(W) and (CanonicalNumericNonIndex(Key) or IndexFromString(Key, Idx)) then
        begin
          SetFailReason := sfReadOnly;
          Ok := False;
          Exit(True);
        end
        else if CanonicalNumericNonIndex(Key) then Exit(True)
        else if IndexFromString(Key, Idx) then
        begin
          if TAOutOfBounds(W) or (Idx >= TALength(W)) then Exit(True);
          Break;
        end;
      { an own element on the chain is a default data property: writable, so the walk ends here too }
      if (W^.Elements <> nil) and IndexFromString(Key, Idx) and (Idx < W^.Elements^.Len) and
         (W^.Elements^.Data[Idx] <> VHole) then Break;
      S := ShapeLookup(W^.Shape, Key);
      if S >= 0 then
      begin
        Flags := W^.Shape^.PFlags[S];
        if (Flags and pfAccessor) <> 0 then
        begin
          if LazySlot(W, S) then Exit(SetLazyAgain(W, S, Obj, Key, V, Ok));
          Acc := PAccessor(PtrOf(GetSlot(W, S)));
          if Acc^.Setter = VUndefined then begin SetFailReason := sfGetterOnly; NoteSetFailName(Obj); Ok := False; Exit(True); end;
          { strict-types: a typed var's accessor on a global object the receiver inherits from }
          if (GTypeCount <> 0) and not GlobalTypeOK(W, Key, V) then Exit(False);
          Exit(CallValue(Acc^.Setter, Obj, @V, 1, Dummy));
        end;
        { an inherited read-only data property: the assignment fails (10.1.9.2 step 2.a) }
        if (Flags and pfWritable) = 0 then begin SetFailReason := sfReadOnly; Ok := False; Exit(True); end;
        Break;
      end;
      P := W^.Shape^.Proto;
    end;
  end;
  O := ObjOf(Obj);
  if (O^.OFlags and 8) <> 0 then begin SetFailReason := sfNotExtensible; Ok := False; Exit(True); end;   { not extensible }
  { a new index past a read-only length fails (10.4.2.1 [[DefineOwnProperty]], reached once no setter on the
    prototype chain took the assignment) }
  if (O^.OKind = okArray) and ((O^.OFlags and 128) <> 0) and IndexFromString(Key, Idx) and
     (Idx >= ArrayLength(O)) then
  begin
    SetFailReason := sfReadOnlyLength;
    Ok := False;
    Exit(True);
  end;
  { a new index of an object with elements: an element where the array stays dense }
  if (O^.Elements <> nil) and IndexFromString(Key, Idx) and (O^.OKind in [okArray, okArguments]) and
     ((Idx < O^.Elements^.Len) or (((O^.OFlags and ofBigLen) = 0) and ArrayDenseOK(O^.Elements, Idx))) then
  begin
    PushRoot(Obj); PushRoot(V);
    if (Idx >= O^.Elements^.Cap) and not EnsureElementsCapChecked(O, Idx + 1) then
    begin
      PopRoots(2);
      Exit(False);
    end;
    O := ObjOf(RootAt(TempTop - 2));
    V := RootAt(TempTop - 1);
    PopRoots(2);
    for S := O^.Elements^.Len to Idx - 1 do O^.Elements^.Data[S] := VHole;
    if Idx >= O^.Elements^.Len then O^.Elements^.Len := Idx + 1;
    ValueArrayStore(O^.Elements, Idx, V);
    Exit(True);
  end;
  if PropertyGrows(O) then
  begin
    PushRoot(Obj); PushRoot(V);
    Result := ReserveProperty(O, Key);
    O := ObjOf(RootAt(TempTop - 2));
    V := RootAt(TempTop - 1);
    PopRoots(2);
    if not Result then Exit;
  end;
  { ES2026 §10.4.2.1 step 2.k: an index at or past an array's length extends it; one too far for its elements stays a
    property of the shape. Set before AddProperty, whose overflow allocation can collect and move a young O (safe
    because the prototype-chain, non-extensible and read-only length checks above already ran, the room is reserved
    and AddProperty cannot fail). }
  if (O^.OKind = okArray) and IndexFromString(Key, Idx) then
  begin
    if (O^.Elements <> nil) and (Idx >= ArrayLength(O)) then
      ArraySetLengthSparse(O, Idx + 1)
    else
      O^.OFlags := O^.OFlags or 64;
  end;
  AddProperty(O, Key, V, pfDefault);
  Result := True;
end;

function SetOnObject(Obj: TValue; Key: PStr; V: TValue): Boolean;
var Ok: Boolean;
begin
  Result := SetOnObjectOk(Obj, Key, V, Ok);
end;

{ cold: the TypeError of a strict write whose [[Set]] returned false, naming the step that refused it. The step
  recorded SetFailReason where it failed, so nothing is looked up again here and the object, which a trap or a
  valueOf may have moved, is never read. A module namespace, a string object's characters, a typed array's elements
  and the rest keep the read-only text; a write through super adds " through super" to that text }
function ThrowSetFailed(Key: PStr; ThroughSuper: Boolean): Boolean; noinline;
var Name, Ctor, Suffix: UnicodeString;
begin
  Name := StrToUnicode(Key);
  SetString(Ctor, PWideChar(@SetFailName[0]), SetFailNameLen);
  Suffix := '';
  if ThroughSuper then Suffix := ' through super';
  case SetFailReason of
    sfNotExtensible: Result := ThrowTypeError('Cannot add property ''' + Name + ''', object is not extensible');
    sfGetterOnly: Result := ThrowTypeError('Cannot set property ' + Name + ' of #<' + Ctor + '> which has only a getter');
    sfProxyTrap: Result := ThrowTypeError('''set'' on proxy: trap returned falsish for property ''' + Name + '''');
    sfProxyDefine: Result := ThrowTypeError('''defineProperty'' on proxy: trap returned falsish for property ''' + Name + '''');
    sfReadOnlyLength: Result := ThrowTypeError('Cannot assign to read only property ''length'' of object' + Suffix);
    sfDeleteStopped: Result := ThrowTypeError('Cannot delete property ''' + IntToStr(SetFailIndex) + ''' of [object Array]');
    sfPrimitiveBase: Result := ThrowTypeError('Cannot set property on non-object');
  else
    Result := ThrowTypeError('Cannot assign to read only property ''' + Name + ''' of object' + Suffix);
  end;
end;

{ cold: the TypeError of a [[SetPrototypeOf]] that returned false (Object.setPrototypeOf, the __proto__ setter),
  from the reason SetPrototypeOfV recorded }
function ThrowSetProtoFailed: Boolean;
var Ctor: UnicodeString;
begin
  SetString(Ctor, PWideChar(@SetFailName[0]), SetFailNameLen);
  case SetFailReason of
    sfProtoProxyTrap: Result := ThrowTypeError('''setPrototypeOf'' on proxy: trap returned falsish');
    sfProtoImmutable: Result := ThrowTypeError('Immutable prototype object ''Object.prototype'' cannot have their prototype set');
    sfProtoNotExtensible: Result := ThrowTypeError('#<' + Ctor + '> is not extensible');
  else
    Result := ThrowTypeError('Cyclic __proto__ value');
  end;
end;

{ PutValue: in strict code a failed [[Set]] is a TypeError }
function SetOnObjectS(Obj: TValue; Key: PStr; V: TValue; Strict: Boolean): Boolean;
var Ok: Boolean;
begin
  if not SetOnObjectOk(Obj, Key, V, Ok) then Exit(False);
  if not Ok and Strict then Exit(ThrowSetFailed(Key, False));
  Result := True;
end;

function SetVS(Obj: TValue; Key: PStr; V: TValue; Strict: Boolean): Boolean;
var W: TValue; Ok: Boolean;
begin
  if IsObject(Obj) then Exit(SetOnObjectS(Obj, Key, V, Strict));
  if Obj = VNull then
    Exit(ThrowTypeError('Cannot set properties of null (setting ''' + StrToUnicode(Key) + ''')'));
  if IsNullish(Obj) then
    Exit(ThrowTypeError('Cannot set properties of undefined (setting ''' + StrToUnicode(Key) + ''')'));
  { 6.2.5.6 PutValue step 5.b: ToObject(base).[[Set]](name, value, base) (a setter or a proxy on the prototype
    chain sees the primitive as its receiver; nothing can be created on it) }
  PushRoot(V); PushRoot(Obj);
  if not ToObjectHook(Obj, W) then begin PopRoots(2); Exit(False); end;
  Ok := False;
  Result := SetReceiverHook(W, Key, RootAt(TempTop - 2), RootAt(TempTop - 1), Ok);
  Obj := RootAt(TempTop - 1);
  PopRoots(2);
  if Result and not Ok and Strict then
    Result := ThrowSetFailed(Key, False);
end;

function SetVT(Obj: TValue; Key: PStr; V: TValue): Boolean;
begin
  Result := SetVS(Obj, Key, V, True);
end;

function SetV(Obj: TValue; Key: PStr; V: TValue): Boolean;
begin
  if IsObject(Obj) then Exit(SetOnObject(Obj, Key, V));
  if Obj = VNull then
    Exit(ThrowTypeError('Cannot set properties of null (setting ''' + StrToUnicode(Key) + ''')'));
  if IsNullish(Obj) then
    Exit(ThrowTypeError('Cannot set properties of undefined (setting ''' + StrToUnicode(Key) + ''')'));
  Result := True;
end;

function ToPropKey(V: TValue; var Key: PStr): Boolean;
var S: TValue;
begin
  if IsString(V) then Exit(AtomizeChecked(StrOf(V), Key));
  if IsPtr(V) and (PCell(PtrOf(V))^.Kind = ckSymbol) then
  begin
    Key := PStr(PPointer(PByte(PtrOf(V)) + 16)^);
    Exit(True);
  end;
  if IsInt(V) then begin Key := IntAtom(IntOf(V)); Exit(True); end;
  { 7.1.19 ToPropertyKey: ToPrimitive(hint string), and a symbol is the key }
  if IsObject(V) then
  begin
    if not ToPrimitiveV(V, True, S) then Exit(False);
    Exit(ToPropKey(S, Key));
  end;
  if not ToStringV(V, S) then Exit(False);
  Result := AtomizeChecked(StrOf(S), Key);
end;

{ the atom of S's text, nil when there is none, as AtomizeChecked looks at the limits on a long text }
function FindAtomLong(S: PStr; var Key: PStr): Boolean; noinline;
begin
  if TryFindAtom(S, Key) then Exit(True);
  Result := PollDeadlineLimits;
  if Result then Key := FindAtom(S);
end;

function FindAtomChecked(S: PStr; var Key: PStr): Boolean; inline;
begin
  Key := PStr(S^.Atom);
  if Key <> nil then Exit(True);
  if S^.Len > STR_CMP_POLL_UNITS then Exit(FindAtomLong(S, Key));
  Key := FindAtom(S);
  Result := True;
end;

{ KeyHeldNowhere's test of the objects a read asks, for a key that is no array index }
function NoKeyByText(Obj: TValue; Own: Boolean): Boolean; inline;
var P: TValue; O: PObj;
begin
  if IsObject(Obj) then P := Obj
  else if IsNullish(Obj) then Exit(False)
  else P := ProtoForPrimitive(Obj);
  while IsObject(P) do
  begin
    O := ObjOf(P);
    if (O^.OKind = okProxy) or (O^.OKind = okModuleNS) then Exit(False);
    if Own then Break;
    P := O^.Shape^.Proto;
  end;
  Result := True;
end;

{ whether a read of Obj under S, a text with no atom, finds nothing: S is no array index (an element of an array, a
  string, an arguments object or a typed array is held without its key's atom), and no object the read asks, Obj and
  without Own its prototypes, sees a key by its text (a proxy's traps, a module namespace, whose deferred kind
  evaluates on a read of any name). A typed array's other canonical numeric keys are missing there too. Not for
  undefined or null, whose read throws as before }
function KeyHeldNowhere(Obj: TValue; S: PStr; Own: Boolean): Boolean;
var I, Len, C: Integer; N: Int64; T: PWideChar;
begin
  Len := S^.Len;
  if (Len > 0) and (Len <= 10) then
  begin
    T := StrChars(S);
    if (Ord(T[0]) >= 48) and (Ord(T[0]) <= 57) then
    begin
      N := 0;
      I := 0;
      while I < Len do
      begin
        C := Ord(T[I]) - 48;
        if (C < 0) or (C > 9) then Break;
        N := N * 10 + C;
        Inc(I);
      end;
      if (I = Len) and ((T[0] <> '0') or (Len = 1)) and (N < 4294967295) then Exit(False);
    end;
  end;
  Result := NoKeyByText(Obj, Own);
end;

function ToReadKey(Obj, V: TValue; Own: Boolean; var Key: PStr): Boolean;
var S: TValue;
begin
  if IsString(V) then S := V
  else if IsInt(V) and (IntOf(V) < 0) then
  begin
    { a negative integer's text is no array index: its atom if it has one (no other key is it) }
    Key := IntAtomIfExists(IntOf(V));
    if (Key = nil) and not NoKeyByText(Obj, Own) then Key := IntAtom(IntOf(V));
    Exit(True);
  end
  else if (IsPtr(V) and (PCell(PtrOf(V))^.Kind = ckSymbol)) or IsInt(V) then Exit(ToPropKey(V, Key))
  else
  begin
    { 7.1.19 ToPropertyKey: ToPrimitive(hint string), and a symbol is the key; Obj rooted across them }
    PushRoot(Obj);
    S := V;
    if IsObject(S) then
    begin
      if not ToPrimitiveV(V, True, S) then begin PopRoots(1); Exit(False); end;
      if (IsPtr(S) and (PCell(PtrOf(S))^.Kind = ckSymbol)) or IsInt(S) then
      begin
        { a symbol, or an integer, whose text if it is negative may have no atom: the key as if it were given }
        Obj := RootAt(TempTop - 1);
        PopRoots(1);
        Exit(ToReadKey(Obj, S, Own, Key));
      end;
    end;
    if not IsString(S) and not ToStringV(S, S) then begin PopRoots(1); Exit(False); end;
    Obj := RootAt(TempTop - 1);
    PopRoots(1);
  end;
  if not FindAtomChecked(StrOf(S), Key) then Exit(False);
  if (Key = nil) and not KeyHeldNowhere(Obj, StrOf(S), Own) then Exit(AtomizeChecked(StrOf(S), Key));
  Result := True;
end;

function ToKeyValue(V: TValue; var Res: TValue): Boolean;
var K: PStr; P: TValue;
begin
  if IsString(V) then
  begin
    if not FindAtomChecked(StrOf(V), K) then Exit(False);
    if K <> nil then Res := MkPtr(K) else Res := V;
    Exit(True);
  end;
  if (IsPtr(V) and (PCell(PtrOf(V))^.Kind = ckSymbol)) or IsInt(V) then begin Res := V; Exit(True); end;
  { 7.1.19 ToPropertyKey: ToPrimitive(hint string), and a symbol is the key }
  if IsObject(V) then
  begin
    if not ToPrimitiveV(V, True, P) then Exit(False);
    Exit(ToKeyValue(P, Res));
  end;
  if not ToStringV(V, P) then Exit(False);
  Result := ToKeyValue(P, Res);
end;

{ cold: the TypeError for a property access on undefined or null, naming the key when it is a primitive }
function ThrowNullishBase(Obj, Key: TValue; Setting: Boolean): Boolean; noinline;
var N, T: UnicodeString; V: TValue;
begin
  { only a key that is already a primitive is named: ToPropertyKey has not run (and an object's would run user
    code) }
  if IsObject(Key) then N := '<computed>'
  else if IsString(Key) then N := StrToUnicode(StrOf(Key))
  else N := ValueDisplayText(Key);
  if Obj = VNull then T := 'null' else T := 'undefined';
  if Setting then
    Result := ThrowTypeError('Cannot set properties of ' + T + ' (setting ''' + N + ''')')
  else
    Result := ThrowTypeError('Cannot read properties of ' + T + ' (reading ''' + N + ''')');
end;

function ElemMissUndefined(O: PObj; Idx: Integer): Boolean; forward;

{ some prototype of the primitive Obj has an index key or an element (String.prototype[20] = ...) }
function PrimitiveProtosIndexed(Obj: TValue): Boolean;
var P: TValue; Q: PObj;
begin
  P := ProtoForPrimitive(Obj);
  while IsObject(P) do
  begin
    Q := ObjOf(P);
    if Q^.Shape^.HasIndexKeys or ((Q^.Elements <> nil) and (Q^.Elements^.Len > 0)) then Exit(True);
    { (String.prototype is a String object of "": no indices of its own) }
    if not (Q^.OKind in [okPlain, okArray, okFunction, okNative, okBoolean, okNumber, okSymbolObj]) and
       not ((Q^.OKind = okStringObj) and IsString(Q^.Aux1) and (StrOf(Q^.Aux1)^.Len = 0)) then Exit(True);
    P := Q^.Shape^.Proto;
  end;
  Result := False;
end;

function GetElemV(Obj, Key: TValue; var Res: TValue): Boolean;
var Idx: Int64; O: PObj; K: PStr; S: PStr; J: Integer;
begin
  if IsObject(Obj) and (ObjOf(Obj)^.OKind = okTypedArray) and IndexFromValue(Key, Idx) then
  begin
    O := ObjOf(Obj);
    if Idx < TALength(O) then Res := TAGet(O, Idx) else Res := VUndefined;
    Exit(True);
  end;
  if IsObject(Obj) and IndexFromValue(Key, Idx) and not IsString(Key) then
  begin
    O := ObjOf(Obj);
    if (O^.Elements <> nil) and (Idx < O^.Elements^.Len) then
    begin
      Res := O^.Elements^.Data[Idx];
      if Res <> VHole then Exit(True);
    end;
    { a missing index of a plain object or array with no index-keyed properties (its own or its prototypes'):
      undefined, without the key's string }
    if (Idx <= High(Integer)) and ((O^.OKind = okPlain) or (O^.OKind = okArray)) then
      if not O^.Shape^.HasIndexKeys then
      begin
        if ElemMissUndefined(O, Integer(Idx)) then
        begin
          Res := VUndefined;
          Exit(True);
        end;
      end
      else if O^.OKind = okPlain then
      begin
        { an own data property keyed by the index in the shape (an object literal's key 10): its slot (atoms
          live outside the heap: IntAtom cannot collect) }
        K := IntAtom(Idx);
        J := ShapeLookup(O^.Shape, K);
        if (J >= 0) and ((O^.Shape^.PFlags[J] and pfAccessor) = 0) then
        begin
          Res := GetSlot(O, J);
          Exit(True);
        end;
      end;
  end
  else if IsString(Obj) and IndexFromValue(Key, Idx) and not IsString(Key) then
  begin
    S := StrOf(Obj);
    if Idx < S^.Len then begin Res := ShortSubString(S, Idx, 1); Exit(True); end;
    { 10.4.3.5 StringGetOwnProperty has no index past the end: the prototypes are asked (below) unless none
      has an index key }
    if not PrimitiveProtosIndexed(Obj) then begin Res := VUndefined; Exit(True); end;
  end;
  { 13.3.2.1 / 6.2.5.5 GetValue: ToObject(base) comes before ToPropertyKey(name) }
  if IsNullish(Obj) then Exit(ThrowNullishBase(Obj, Key, False));
  PushRoot(Obj);
  if not ToReadKey(Obj, Key, False, K) then begin PopRoots(1); Exit(False); end;
  Obj := RootAt(TempTop - 1);
  PopRoots(1);
  if K = nil then begin Res := VUndefined; Exit(True); end;
  Result := GetV(Obj, K, Res);
end;

{ 10.1.9.2 OrdinarySetWithOwnDescriptor for an absent own element: nothing on the prototype chain (a proxy, an
  exotic object, an index-keyed shape property, an element there) can intercept or forbid the new property }
{ a [[Get]] of index Idx that O's own elements lack finds nothing on O's prototypes: none has index keys in its
  shape or a non-hole element there, and each is a plain kind (no proxy, string or typed array exotics) }
function ElemMissUndefined(O: PObj; Idx: Integer): Boolean;
var P: TValue; Q: PObj;
begin
  P := O^.Shape^.Proto;
  while IsObject(P) do
  begin
    Q := ObjOf(P);
    if Q^.Shape^.HasIndexKeys or not (Q^.OKind in [okPlain, okArray, okFunction, okNative]) then Exit(False);
    if (Q^.Elements <> nil) and (Idx < Integer(Q^.Elements^.Len)) and (Q^.Elements^.Data[Idx] <> VHole) then Exit(False);
    P := Q^.Shape^.Proto;
  end;
  Result := True;
end;

{ an append to a plain array meets no index accessor or frozen element on Array.prototype and Object.prototype
  (10.1.9.2 OrdinarySetWithOwnDescriptor: a missing own index consults the prototype chain) }
function AppendProtosPlain(O: PObj): Boolean; inline;
var A: PObj;
begin
  A := ObjOf(ArrayProto);
  Result := (O^.Shape^.Proto = ArrayProto) and not A^.Shape^.HasIndexKeys and ((A^.OFlags and 64) = 0) and
            (A^.Shape^.Proto = ObjectProto) and not ObjOf(ObjectProto)^.Shape^.HasIndexKeys and
            ((ObjOf(ObjectProto)^.OFlags and 64) = 0);
end;

function ProtosPlainForElem(O: PObj; Idx: Int64): Boolean;
var P: TValue; Q: PObj;
begin
  P := O^.Shape^.Proto;
  while IsObject(P) do
  begin
    Q := ObjOf(P);
    if Q^.Shape^.HasIndexKeys or not (Q^.OKind in [okPlain, okArray, okFunction, okNative]) then Exit(False);
    if (Q^.Elements <> nil) and (Idx < Q^.Elements^.Len) and (Q^.Elements^.Data[Idx] <> VHole) and
       ((Q^.OFlags and 64) <> 0) then Exit(False);   { ofElemGuard: a frozen or sealed element }
    P := Q^.Shape^.Proto;
  end;
  Result := True;
end;

{ an own default data element at Idx without [[Set]] (CreateDataProperty's store): False when the object's
  elements cannot hold it }
function DefineElemRaw(Obj: TValue; Idx: Int64; V: TValue): Boolean;
var O: PObj; E: PValueArray; I: Integer;
begin
  O := ObjOf(Obj);
  E := O^.Elements;
  if E = nil then Exit(False);
  if Idx < E^.Len then
  begin
    E^.Data[Idx] := V;
    WriteBarrier(@E^.Hdr, V);
    Exit(True);
  end;
  if (O^.OKind <> okArray) or not ArrayDenseOK(E, Idx) then Exit(False);
  if Idx >= E^.Cap then
  begin
    PushRoot(Obj); PushRoot(V);
    EnsureElementsCap(O, Idx + 1);
    Obj := RootAt(TempTop - 2); V := RootAt(TempTop - 1);
    PopRoots(2);
    O := ObjOf(Obj);
    E := O^.Elements;
  end;
  for I := E^.Len to Idx - 1 do E^.Data[I] := VHole;
  E^.Data[Idx] := V;
  WriteBarrier(@E^.Hdr, V);
  if Idx >= E^.Len then E^.Len := Idx + 1;
  Result := True;
end;

function SetElemVS(Obj, Key, V: TValue; Strict: Boolean): Boolean;
var Idx: Int64; O: PObj; E: PValueArray; K: PStr; I: Integer; D: Double;
begin
  if IsObject(Obj) and (ObjOf(Obj)^.OKind = okTypedArray) and IndexFromValue(Key, Idx) then
  begin
    { 10.4.5.5: an immutable buffer's element is not set ([[Set]] false) }
    if ViewImmutable(ObjOf(Obj)) then
    begin
      if Strict then Exit(ThrowTypeError('Cannot assign to an element of a typed array with an immutable buffer'));
      Exit(True);
    end;
    Exit(TAStoreValue(Obj, Idx, V));
  end;
  if IsObject(Obj) and IndexFromValue(Key, Idx) and ((ObjOf(Obj)^.OFlags and 64) = 0) then
  begin
    O := ObjOf(Obj);
    if O^.Elements <> nil then
    begin
      E := O^.Elements;
      if (Idx < E^.Len) and (E^.Data[Idx] <> VHole) then
      begin
        E^.Data[Idx] := V;
        WriteBarrier(@E^.Hdr, V);
        Exit(True);
      end;
      if (O^.OKind = okArray) and ArrayDenseOK(E, Idx) and ProtosPlainForElem(O, Idx) then
      begin
        if Idx >= E^.Cap then
        begin
          PushRoot(Obj); PushRoot(V);
          if not EnsureElementsCapChecked(O, Idx + 1) then begin PopRoots(2); Exit(False); end;
          Obj := RootAt(TempTop - 2); V := RootAt(TempTop - 1);
          PopRoots(2);
          O := ObjOf(Obj);
          E := O^.Elements;
        end;
        for I := E^.Len to Idx - 1 do E^.Data[I] := VHole;
        E^.Data[Idx] := V;
        WriteBarrier(@E^.Hdr, V);
        if Idx >= E^.Len then E^.Len := Idx + 1;
        Exit(True);
      end;
    end;
  end;
  { 6.2.5.6 PutValue: ToObject(base) before ToPropertyKey(name) }
  if IsNullish(Obj) then Exit(ThrowNullishBase(Obj, Key, True));
  PushRoot(Obj); PushRoot(V);
  if not ToPropKey(Key, K) then begin PopRoots(2); Exit(False); end;
  Obj := RootAt(TempTop - 2); V := RootAt(TempTop - 1);
  PopRoots(2);
  Result := SetVS(Obj, K, V, Strict);
end;

function SetElemV(Obj, Key, V: TValue): Boolean;
begin
  Result := SetElemVS(Obj, Key, V, False);
end;

function SetElemVT(Obj, Key, V: TValue): Boolean;
begin
  Result := SetElemVS(Obj, Key, V, True);
end;

{ ---------------- conversions that may call JS ---------------- }

{ 7.1.1.1 OrdinaryToPrimitive }
function OrdinaryToPrimitive(V: TValue; StringFirst: Boolean; var Res: TValue): Boolean;
var F, R: TValue; I: Integer; Key: PStr;
begin
  PushRoot(V);
  for I := 0 to 1 do
  begin
    if (I = 0) = StringFirst then Key := AtomToString else Key := AtomValueOf;
    if not GetV(RootAt(TempTop - 1), Key, F) then begin PopRoots(1); Exit(False); end;
    if IsCallable(F) then
    begin
      if not CallValue(F, RootAt(TempTop - 1), nil, 0, R) then begin PopRoots(1); Exit(False); end;
      if not IsObject(R) then begin Res := R; PopRoots(1); Exit(True); end;
    end;
  end;
  PopRoots(1);
  Result := ThrowTypeError('Cannot convert object to primitive value');
end;

{ 7.1.1 ToPrimitive }
function ToPrimitiveHint(V: TValue; Hint: TPrimHint; var Res: TValue): Boolean;
const HintNames: array[TPrimHint] of UnicodeString = ('default', 'number', 'string');
var F, R, H: TValue;
begin
  if not IsObject(V) then begin Res := V; Exit(True); end;
  if ToPrimitiveKey <> nil then
  begin
    PushRoot(V);
    if not GetV(V, ToPrimitiveKey, F) then begin PopRoots(1); Exit(False); end;
    if (F <> VUndefined) and (F <> VNull) then
    begin
      if not IsCallable(F) then begin PopRoots(1); Exit(ThrowTypeError('Symbol.toPrimitive is not a function')); end;
      H := MkPtr(AtomOf(HintNames[Hint]));
      if not CallValue(F, RootAt(TempTop - 1), @H, 1, R) then begin PopRoots(1); Exit(False); end;
      PopRoots(1);
      if IsObject(R) then Exit(ThrowTypeError('Cannot convert object to primitive value'));
      Res := R;
      Exit(True);
    end;
    V := RootAt(TempTop - 1);
    PopRoots(1);
  end;
  Result := OrdinaryToPrimitive(V, Hint = phString, Res);
end;

function ToPrimitiveV(V: TValue; HintString: Boolean; var Res: TValue): Boolean;
begin
  if HintString then Result := ToPrimitiveHint(V, phString, Res) else Result := ToPrimitiveHint(V, phNumber, Res);
end;

{ out of ToStringV, as its RTL string would give every conversion an exception frame. The conversion stops at a
  spent limit (TBigInteger's abort check) }
function BigIntToStringV(V: TValue; var Res: TValue): Boolean; noinline;
var Text: UnicodeString;
begin
  Text := BigToString(V);
  Result := PollInterrupt and StrFromUnicodeChecked(Text, Res);
end;

{ 7.1.17 ToString }
function ToStringV(V: TValue; var Res: TValue): Boolean;
var P: TValue;
begin
  if IsString(V) then begin Res := V; Exit(True); end;
  if IsInt(V) then begin Res := IntToStrValue(IntOf(V)); Exit(True); end;
  if IsDouble(V) then begin Res := NumberToStr(DoubleOf(V)); Exit(True); end;
  case V of
    VUndefined, VHole: begin Res := MkPtr(AtomOf('undefined')); Exit(True); end;
    VNull: begin Res := MkPtr(AtomOf('null')); Exit(True); end;
    VTrue: begin Res := MkPtr(AtomOf('true')); Exit(True); end;
    VFalse: begin Res := MkPtr(AtomOf('false')); Exit(True); end;
  end;
  if IsPtr(V) and (PCell(PtrOf(V))^.Kind = ckSymbol) then
    Exit(ThrowTypeError('Cannot convert a Symbol value to a string'));
  if IsBigInt(V) then Exit(BigIntToStringV(V, Res));
  { a value that is no script value (an internal cell or marker, which only a malformed heap could hold) is not
    an object: ToPrimitive would return it unchanged and converting it again would not end }
  if not IsObject(V) then Exit(ThrowTypeError('Cannot convert value to a string'));
  if not ToPrimitiveV(V, True, P) then Exit(False);
  Result := ToStringV(P, Res);
end;

function ToNumberV(V: TValue; var D: Double): Boolean;
var P: TValue;
begin
  if IsObject(V) then
  begin
    if not ToPrimitiveV(V, False, P) then Exit(False);
    V := P;
  end;
  if IsBigInt(V) then Exit(ThrowTypeError('Cannot convert a BigInt value to a number'));
  if IsPtr(V) and (PCell(PtrOf(V))^.Kind = ckSymbol) then Exit(ThrowTypeError('Cannot convert a Symbol value to a number'));
  D := PrimitiveToNumber(V);
  if IsString(V) and (Interrupt <> 0) then Exit(PollDeadlineLimits);
  Result := True;
end;

function StrictEquals(A, B: TValue): Boolean;
begin
  if IsNumber(A) and IsNumber(B) then Exit(NumOf(A) = NumOf(B));
  if A = B then Exit(True);
  if IsString(A) and IsString(B) then Exit(StrEquals(StrOf(A), StrOf(B)));
  if IsBigInt(A) and IsBigInt(B) then Exit(BigEquals(A, B));
  Result := False;
end;

function StrictEqualsStatus(A, B: TValue): Integer;
var Eq: Boolean;
begin
  if IsNumber(A) and IsNumber(B) then Exit(Ord(NumOf(A) = NumOf(B)));
  if A = B then Exit(1);
  if IsString(A) and IsString(B) then
  begin
    if not TryStrEquals(StrOf(A), StrOf(B), Eq) then Exit(-1);
    Exit(Ord(Eq));
  end;
  if IsBigInt(A) and IsBigInt(B) then Exit(Ord(BigEquals(A, B)));
  Result := 0;
end;

{ === on the dispatch path: the same bits are equal unless they are NaN, two int32s are equal only as the same
  bits; anything else (doubles, -0 against 0, strings, BigInts) goes to StrictEqualsStatus }
function SEqFastStatus(A, B: TValue): Integer; inline;
begin
  if A = B then Exit(Ord(not IsDouble(A) or (DoubleOf(A) = DoubleOf(A))));
  if IsInt(A) and IsInt(B) then Exit(0);
  Result := StrictEqualsStatus(A, B);
end;

function SEqFast(A, B: TValue): Boolean; inline;
begin
  if A = B then Exit(not IsDouble(A) or (DoubleOf(A) = DoubleOf(A)));
  if IsInt(A) and IsInt(B) then Exit(False);
  Result := StrictEquals(A, B);
end;

{ a BigInt against a Number by their mathematical values (7.2.13 step 13, 7.2.12 step 4.i): -1, 0, 1; 2 when D is
  NaN. Cold: the BigInteger temporaries stay out of the callers' frames }
function BigCmpNum(Big: TValue; D: Double): Integer; noinline;
var T: Double; C: Integer;
begin
  if IsNaN(D) then Exit(2);
  if IsInfinite(D) then
  begin
    if D > 0 then Exit(-1);
    Exit(1);
  end;
  T := WholePart(D);
  C := ValueToBig(Big).Compare(TBigInteger.FromDouble(T));
  if C < 0 then Exit(-1);
  if C > 0 then Exit(1);
  if D > T then Exit(-1);
  if D < T then Exit(1);
  Result := 0;
end;

function BigEqualsNumber(Big: TValue; D: Double): Boolean;
begin
  Result := BigCmpNum(Big, D) = 0;
end;

{ 7.2.13 steps 7-8: a BigInt against a String is StringToBigInt of the string, unequal when that fails }
function BigEqualsString(Big, S: TValue; var Res: Boolean): Boolean; noinline;
var B: TValue;
begin
  PushRoot(Big);
  Result := True;
  if not StringToBigIntV(StrOf(S), B) then
  begin
    Res := False;
    if Interrupt <> 0 then Result := PollDeadlineLimits;
  end
  else Res := BigEquals(RootAt(TempTop - 1), B);
  PopRoots(1);
end;

{ 7.2.13 steps 11-12: convert the object operand while rooting the other across ToPrimitive. Cold: keeps the
  TempRoots/TempTop threadvar lookups out of LooseEquals's prologue on non-object comparisons }
function LooseEqualsObject(Obj, Other: TValue; ObjFirst: Boolean; var Res: Boolean): Boolean; noinline;
var P: TValue;
begin
  PushRoot(Other);
  if not ToPrimitiveHint(Obj, phDefault, P) then begin PopRoots(1); Exit(False); end;
  Other := RootAt(TempTop - 1);
  PopRoots(1);
  if ObjFirst then Result := LooseEquals(P, Other, Res)
  else Result := LooseEquals(Other, P, Res);
end;

function LooseEquals(A, B: TValue; var Res: Boolean): Boolean;
begin
  Result := True;
  if IsNullish(A) or IsNullish(B) then
  begin
    { B.3.6.2: an [[IsHTMLDDA]] object is loosely equal to undefined and null }
    Res := (IsNullish(A) or (IsObject(A) and ((PCell(PtrOf(A))^.Flags and cfEmulatesUndefined) <> 0))) and
           (IsNullish(B) or (IsObject(B) and ((PCell(PtrOf(B))^.Flags and cfEmulatesUndefined) <> 0)));
    Exit;
  end;
  if IsNumber(A) and IsNumber(B) then begin Res := NumOf(A) = NumOf(B); Exit; end;
  if IsString(A) and IsString(B) then
  begin
    if not TryStrEquals(StrOf(A), StrOf(B), Res) then Exit(PollDeadlineLimits);
    Exit;
  end;
  if IsBigInt(A) and IsBigInt(B) then begin Res := BigEquals(A, B); Exit; end;
  if IsBigInt(A) and IsNumber(B) then begin Res := BigEqualsNumber(A, NumOf(B)); Exit; end;
  if IsNumber(A) and IsBigInt(B) then begin Res := BigEqualsNumber(B, NumOf(A)); Exit; end;
  if IsBigInt(A) and IsString(B) then Exit(BigEqualsString(A, B, Res));
  if IsString(A) and IsBigInt(B) then Exit(BigEqualsString(B, A, Res));
  if (A = VTrue) or (A = VFalse) then Exit(LooseEquals(MkInt(Ord(A = VTrue)), B, Res));
  if (B = VTrue) or (B = VFalse) then Exit(LooseEquals(A, MkInt(Ord(B = VTrue)), Res));
  if IsNumber(A) and IsString(B) then
  begin
    Res := NumOf(A) = PrimitiveToNumber(B);
    if Interrupt <> 0 then Exit(PollDeadlineLimits);
    Exit;
  end;
  if IsString(A) and IsNumber(B) then
  begin
    Res := PrimitiveToNumber(A) = NumOf(B);
    if Interrupt <> 0 then Exit(PollDeadlineLimits);
    Exit;
  end;
  if IsObject(A) and IsObject(B) then begin Res := A = B; Exit; end;
  if IsObject(A) then Exit(LooseEqualsObject(A, B, True, Res));
  if IsObject(B) then Exit(LooseEqualsObject(B, A, False, Res));
  Res := A = B;
end;

{ new's and instanceof's cache of F's prototype property: F's shape and the slot of an own data property }
procedure CacheProtoSlot(F: PObj);
var S: Integer;
begin
  if F^.Shape^.IsDict then Exit;
  S := ShapeLookup(F^.Shape, AtomPrototype);
  if (S < 0) or ((F^.Shape^.PFlags[S] and pfAccessor) <> 0) then Exit;
  PFuncTemplate(F^.Native)^.CtorFnShape := F^.Shape;
  PFuncTemplate(F^.Native)^.CtorProtoSlot := S;
end;

threadvar
  { InstanceOf's fast path: Function.prototype's shape (and dictionary version) whose @@hasInstance was found
    to be the intrinsic one, and the last function shape without an own @@hasInstance }
  HIFPShape, HIPlainShape: PShape;
  HIFPVer: Cardinal;
  { instanceof a native constructor (JH_InstanceOf, NativeInstOfFill): the last one's shape, with Function.prototype
    its prototype, no own @@hasInstance and a data prototype property at INSlot (cleared when the shape retires) }
  INShape: PShape;
  INSlot: Integer;

{ C, an ordinary function, gets Function.prototype's intrinsic @@hasInstance: OrdinaryHasInstance decides }
function HasInstanceIntrinsic(O: PObj): Boolean;
var S: Integer; FP: PObj; K: PStr;
begin
  Result := False;
  if (O^.Shape^.Proto <> FunctionProto) or not IsPtr(SymHasInstance) then Exit;
  FP := ObjOf(FunctionProto);
  { the version too: no later shape at a freed shape's address has its version }
  if (FP^.Shape <> HIFPShape) or (FP^.Shape^.Version <> HIFPVer) then
  begin
    K := SymKey(SymHasInstance);
    S := ShapeLookup(FP^.Shape, K);
    if (S < 0) or ((FP^.Shape^.PFlags[S] and pfAccessor) <> 0) or (GetSlot(FP, S) <> FuncHasInstanceFn) then Exit;
    HIFPShape := FP^.Shape;
    HIFPVer := FP^.Shape^.Version;
  end;
  if O^.Shape <> HIPlainShape then
  begin
    if O^.Shape^.IsDict or (ShapeLookup(O^.Shape, SymKey(SymHasInstance)) >= 0) then Exit;
    HIPlainShape := O^.Shape;
  end;
  if O^.OKind = okFunction then PFuncTemplate(O^.Native)^.NoHIShape := O^.Shape;
  Result := True;
end;

{ INShape and INSlot for O, a native function: its shape when instanceof may read its prototype property's slot and
  walk the chain (HasInstanceIntrinsic, a data property), else nil }
procedure NativeInstOfFill(O: PObj);
var S: Integer;
begin
  INShape := nil;
  if O^.Shape^.IsDict or not HasInstanceIntrinsic(O) then Exit;
  S := ShapeLookup(O^.Shape, AtomPrototype);
  if (S < 0) or ((O^.Shape^.PFlags[S] and pfAccessor) <> 0) then Exit;
  INSlot := S;
  INShape := O^.Shape;
end;

const
  { the proxies an internal method may pass through to its target, or through to a handler's trap lookup, as
    GocciaScript bounds them (MAX_PROPERTY_DELEGATION_DEPTH): deeper, a RangeError however much native stack is
    left }
  {$IFDEF GOCCIA_HIDDEN_CALL_STACK}
  { a host whose call stack the program cannot see (HostPlatform.inc) has only the host's: with V8's default
    984 KB for WebAssembly, an assignment forwarded through 1,400 proxies overflowed it, 1,300 did not }
  MAX_PROXY_DELEGATION = 800;
  {$ELSE}
  MAX_PROXY_DELEGATION = 2000;
  {$ENDIF}

{ more than MAX_PROXY_DELEGATION proxies follow PV as targets (Aux1) or as handlers (Aux2) }
function ProxyChainTooDeep(PV: TValue): Boolean;
var T: TValue; D: Integer;
begin
  T := ObjOf(PV)^.Aux1;
  D := 0;
  while IsObject(T) and (ObjOf(T)^.OKind = okProxy) do
  begin
    Inc(D);
    if D > MAX_PROXY_DELEGATION then Exit(True);
    T := ObjOf(T)^.Aux1;
  end;
  T := ObjOf(PV)^.Aux2;
  D := 0;
  while IsObject(T) and (ObjOf(T)^.OKind = okProxy) do
  begin
    Inc(D);
    if D > MAX_PROXY_DELEGATION then Exit(True);
    T := ObjOf(T)^.Aux2;
  end;
  Result := False;
end;

threadvar
  { forwards nested now: a Proxy's call or construction passed to its target, an instanceof through a bound
    function }
  DelegationDepth: Integer;

{ one more nested forward, or a RangeError past MAX_PROXY_DELEGATION of them or where the native stack ends first;
  LeaveDelegation undoes it }
function EnterDelegation: Boolean;
begin
  if (DelegationDepth >= MAX_PROXY_DELEGATION) or NativeStackLow then Exit(ThrowError('RangeError', 'Maximum call stack size exceeded'));
  Inc(DelegationDepth);
  Result := True;
end;

procedure LeaveDelegation;
begin
  Dec(DelegationDepth);
end;

function InstanceOf(V, C: TValue; var Res: Boolean): Boolean;
var P, Proto, H, R: TValue;
begin
  if IsObject(C) and (ObjOf(C)^.OKind = okFunction) and HasInstanceIntrinsic(ObjOf(C)) then
    Exit(OrdinaryHasInstance(C, V, Res));
  { InstanceofOperator: a Symbol.hasInstance method on the right-hand side decides }
  if IsObject(C) and IsPtr(SymHasInstance) then
  begin
    PushRoot(V); PushRoot(C);
    if not GetV(C, PStr(PPointer(PByte(PtrOf(SymHasInstance)) + 16)^), H) then begin PopRoots(2); Exit(False); end;
    C := RootAt(TempTop - 1); V := RootAt(TempTop - 2);
    if not IsNullish(H) and (H <> FuncHasInstanceFn) then
    begin
      P := V;
      Result := CallValue(H, C, @P, 1, R);
      PopRoots(2);
      if Result then Res := ToBool(R);
      Exit;
    end;
    PopRoots(2);
  end;
  if not IsCallable(C) then Exit(ThrowTypeError('Right-hand side of ''instanceof'' is not callable'));
  Result := OrdinaryHasInstance(C, V, Res);
end;

function OrdinaryHasInstance(C, V: TValue; var Res: Boolean): Boolean;
var Proto: TValue;
begin
  Res := False;
  if not IsCallable(C) then Exit(True);
  if ObjOf(C)^.OKind = okBound then
  begin
    { 7.3.21 step 2: InstanceofOperator on the target reads its @@hasInstance, so a chain is not collapsed; each
      step counts as a forward }
    if not EnterDelegation then Exit(False);
    Result := InstanceOf(V, ObjOf(C)^.Aux1, Res);
    LeaveDelegation;
    Exit;
  end;
  if not IsObject(V) then Exit(True);
  { a bytecode function's prototype property through new's cache (F's shape, the slot) }
  if (ObjOf(C)^.OKind = okFunction) and (Pointer(ObjOf(C)^.Shape) = PFuncTemplate(ObjOf(C)^.Native)^.CtorFnShape) then
    Proto := GetSlot(ObjOf(C), PFuncTemplate(ObjOf(C)^.Native)^.CtorProtoSlot)
  else
  begin
    PushRoot(V); PushRoot(C);
    if not GetV(C, AtomPrototype, Proto) then begin PopRoots(2); Exit(False); end;
    C := RootAt(TempTop - 1); V := RootAt(TempTop - 2);
    PopRoots(2);
    if ObjOf(C)^.OKind = okFunction then CacheProtoSlot(ObjOf(C));
  end;
  if not IsObject(Proto) then Exit(ThrowTypeError('Function has non-object prototype in instanceof check'));
  Result := ProtoChainHas(V, Proto, Res);
end;

const
  { an ordinary chain cannot loop (10.1.2.1 OrdinarySetPrototypeOf), but one closed through a Proxy can, and the
    walk would never end: past this many Proxy steps it ends in a RangeError, as a native recursion would }
  MAX_PROXY_STEPS = 100000;

{ 20.1.3.3 / 7.3.21 steps 4-6: whether Proto is on V's prototype chain, through [[GetPrototypeOf]] (a proxy's trap) }
function ProtoChainHas(V, Proto: TValue; var Res: Boolean): Boolean;
var P: TValue; Steps: Integer;
begin
  Res := False;
  P := V;
  Steps := 0;
  while True do
  begin
    if ObjOf(P)^.OKind = okProxy then
    begin
      Inc(Steps);
      if Steps > MAX_PROXY_STEPS then Exit(ThrowError('RangeError', 'Maximum call stack size exceeded'));
      PushRoot(Proto);
      if not GetProtoHook(P, P) then begin PopRoots(1); Exit(False); end;
      Proto := RootAt(TempTop - 1);
      PopRoots(1);
    end
    else P := ObjOf(P)^.Shape^.Proto;
    if not IsObject(P) then Exit(True);
    if P = Proto then begin Res := True; Exit(True); end;
  end;
end;

function OwnKeys(O: PObj; OnlyEnumerable: Boolean; var Keys: TValue): Boolean;
var A: PObj; I, NI, J: Integer; S: PShape; Key: PStr; OV: TValue; Idxs: array of Int64; Idx, D, Limit: Int64;
  HasElements: Boolean;
  procedure AddIdx(X: Int64);
  begin
    if NI >= Length(Idxs) then SetLength(Idxs, NI * 2 + 16);
    Idxs[NI] := X;
    Inc(NI);
  end;
  procedure SiftDown(Root, Last: Integer);
  var Child: Integer; T: Int64;
  begin
    while Root * 2 + 1 <= Last do
    begin
      Child := Root * 2 + 1;
      if (Child < Last) and (Idxs[Child] < Idxs[Child + 1]) then Inc(Child);
      if Idxs[Root] >= Idxs[Child] then Exit;
      T := Idxs[Root]; Idxs[Root] := Idxs[Child]; Idxs[Child] := T;
      Root := Child;
    end;
  end;
  { the shape's index keys ascending, in O(n log n) whatever their creation order: a heap sort, which needs no
    buffer, skipped when they were made ascending }
  procedure SortIdx;
  var K: Integer; T: Int64; Sorted: Boolean;
  begin
    Sorted := True;
    for K := 1 to NI - 1 do
      if Idxs[K - 1] > Idxs[K] then begin Sorted := False; Break; end;
    if Sorted then Exit;
    for K := NI div 2 - 1 downto 0 do SiftDown(K, NI - 1);
    for K := NI - 1 downto 1 do
    begin
      T := Idxs[0]; Idxs[0] := Idxs[K]; Idxs[K] := T;
      SiftDown(0, K - 1);
    end;
  end;
begin
  Result := False;
  { a function's prototype property is made on first use: it exists for key listing too }
  if (O^.OKind = okFunction) and not OnlyEnumerable and (ShapeLookup(O^.Shape, AtomPrototype) < 0) and
     FunctionHasPrototype(O) then
  begin
    PushRoot(MkPtr(O));
    FunctionPrototypeOf(MkPtr(O));
    O := ObjOf(RootAt(TempTop - 1));
    PopRoots(1);
  end;
  { 10.4.6.11: a module namespace's string keys are its exports, already sorted }
  if O^.OKind = okModuleNS then
  begin
    PushRoot(MkPtr(O));
    { a deferred namespace's keys evaluate its module first }
    if ((O^.OFlags and 16) <> 0) and not NSDeferHook(RootAt(TempTop - 1)) then
    begin
      PopRoots(1);
      Exit;
    end;
    A := NewArray(0, 8);
    PushRoot(MkPtr(A));
    for I := 0 to ObjOf(ObjOf(RootAt(TempTop - 2))^.Aux1)^.Elements^.Len div 2 - 1 do
    begin
      if not PollInterrupt then begin PopRoots(2); Exit; end;
      if not ArrayPushChecked(ObjOf(RootAt(TempTop - 1)),
        ObjOf(ObjOf(RootAt(TempTop - 2))^.Aux1)^.Elements^.Data[I * 2]) then begin PopRoots(2); Exit; end;
    end;
    Keys := RootAt(TempTop - 1);
    PopRoots(2);
    Exit(True);
  end;
  { the keys through the traps: a throwing trap's error is pending }
  if O^.OKind = okProxy then Exit(ProxyCheckHook(5 + Ord(OnlyEnumerable), MkPtr(O), nil, Keys));
  OV := MkPtr(O);
  PushRoot(OV);
  A := NewArray(0, 8);
  PushRoot(MkPtr(A));
  { 10.1.11.1 OrdinaryOwnPropertyKeys: the array indices ascending (elements, a String object's characters, a typed
    array's elements and index keys kept in the shape), then the other strings in creation order. The first three
    come ascending already, as 0 to Limit - 1 (the elements' holes left out), and are merged with the shape's, so a
    String object's millions of characters need no list of their indices. Each key added polls the run's limits: a
    script sets how many there are, and an index's atom is charged to the memory limit for good }
  O := ObjOf(RootAt(TempTop - 2));
  SetLength(Idxs, 0);
  NI := 0;
  S := O^.Shape;
  for I := 0 to S^.Count - 1 do
    if (S^.Keys[I]^.Hdr.Extra = 0) and IndexFromString(S^.Keys[I], Idx) and
       (not OnlyEnumerable or ((S^.PFlags[I] and pfEnumerable) <> 0)) then
      AddIdx(Idx);
  if NI > 1 then SortIdx;
  HasElements := False;
  if O^.OKind = okStringObj then Limit := StrOf(O^.Aux1)^.Len
  else if O^.OKind = okTypedArray then Limit := TALength(O)
  else if O^.Elements <> nil then
  begin
    Limit := O^.Elements^.Len;
    HasElements := True;
  end
  else Limit := 0;
  D := 0;
  J := 0;
  while True do
  begin
    if HasElements then
    begin
      { the elements stay where they are while the result grows: no script runs, and a collection only moves them }
      O := ObjOf(RootAt(TempTop - 2));
      while (D < Limit) and (O^.Elements^.Data[D] = VHole) do Inc(D);
    end;
    if (D < Limit) and ((J >= NI) or (D < Idxs[J])) then
    begin
      Idx := D;
      Inc(D);
    end
    else if J < NI then
    begin
      Idx := Idxs[J];
      Inc(J);
    end
    else Break;
    if not PollInterrupt then begin PopRoots(2); Exit; end;
    Key := IntAtom(Idx);
    if not ArrayPushChecked(ObjOf(RootAt(TempTop - 1)), MkPtr(Key)) then begin PopRoots(2); Exit; end;
  end;
  O := ObjOf(RootAt(TempTop - 2));
  if not OnlyEnumerable and (O^.OKind in [okArray, okStringObj, okArguments]) then
  begin
    if not PollInterrupt then begin PopRoots(2); Exit; end;
    if not ArrayPushChecked(ObjOf(RootAt(TempTop - 1)), MkPtr(AtomLength)) then begin PopRoots(2); Exit; end;
  end;
  O := ObjOf(RootAt(TempTop - 2));
  S := O^.Shape;
  for I := 0 to S^.Count - 1 do
  begin
    Key := S^.Keys[I];
    if Key^.Hdr.Extra <> 0 then Continue;   { symbol, private and internal keys }
    if IndexFromString(Key, Idx) then Continue;
    if OnlyEnumerable and ((S^.PFlags[I] and pfEnumerable) = 0) then Continue;
    if not PollInterrupt then begin PopRoots(2); Exit; end;
    if not ArrayPushChecked(ObjOf(RootAt(TempTop - 1)), MkPtr(Key)) then begin PopRoots(2); Exit; end;
    S := ObjOf(RootAt(TempTop - 2))^.Shape;
  end;
  Keys := RootAt(TempTop - 1);
  PopRoots(2);
  Result := True;
end;

{ ---------------- iteration ---------------- }


function LengthOfArrayLike(O: TValue; var Len: Int64): Boolean;
var V: TValue; D: Double;
begin
  if IsObject(O) and (ObjOf(O)^.OKind in [okArray, okArguments]) and (ObjOf(O)^.Elements <> nil) then
  begin
    if ObjOf(O)^.OKind = okArray then Len := ArrayLength(ObjOf(O)) else Len := ObjOf(O)^.Elements^.Len;
    Exit(True);
  end;
  if not GetV(O, AtomLength, V) then Exit(False);
  if IsInt(V) then D := IntOf(V)
  else if not ToNumberV(V, D) then Exit(False);
  { 7.1.20 ToLength }
  if IsNaN(D) or (D <= 0) then Len := 0
  else if D >= 9007199254740991.0 then Len := 9007199254740991
  else Len := Trunc(D);
  Result := True;
end;

function NewArrayIterator(V: TValue; Kind: Integer): TValue;
var O: PObj;
begin
  PushRoot(V);
  if (Kind = 1) and IsObject(StringIterProto) then O := NewObject(RootShapeFor(StringIterProto), 0, okIterator)
  else O := NewObject(RootShapeFor(ArrayIteratorProto), 0, okIterator);
  O^.Aux1 := RootAt(TempTop - 1);
  O^.Aux2 := MkInt(0);
  SetKindFlags(O, Kind);   { 0 array values, 1 string code points, 2 keys, 3 entries }
  PopRoots(1);
  Result := MkPtr(O);
end;

function GetIterator(V: TValue; var It: TValue; const NotIterable: UnicodeString): Boolean;
var F: TValue;
begin
  if IsNullish(V) then Exit(ThrowNotIterable(V, NotIterable));
  { an array whose @@iterator is the intrinsic one (no own property shadows it) }
  if IsObject(V) and (ObjOf(V)^.OKind = okArray) and (ObjOf(V)^.Shape^.Proto = ArrayProto) and
     (ShapeLookup(ObjOf(V)^.Shape, SymKey(SymIterator)) < 0) and ArrayIterationIntact then
  begin
    It := NewArrayIterator(V, 0);
    Exit(True);
  end;
  if IsString(V) and StringIterationIntact then
  begin
    It := NewArrayIterator(V, 1);
    Exit(True);
  end;
  PushRoot(V);
  if not GetV(V, PStr(PPointer(PByte(PtrOf(SymIterator)) + 16)^), F) then begin PopRoots(1); Exit(False); end;
  V := RootAt(TempTop - 1);
  PopRoots(1);
  { a typed array whose @@iterator is %TypedArray%.prototype.values (no own or subclass method shadows it) }
  if (F = TypedArrayValuesFn) and IsObject(V) and (ObjOf(V)^.OKind = okTypedArray) and ArrayIterationIntact then
  begin
    It := NewArrayIterator(V, 4);
    Exit(True);
  end;
  if not IsCallable(F) then
  begin
    if GetEnvironmentVariable('GOCCIA_ITERDBG') <> '' then
    begin
      Write(ErrOutput, 'not iterable: type ', TypeOfStr(V));
      if IsPtr(V) then Write(ErrOutput, ' kind ', PCell(PtrOf(V))^.Kind, ' flags ', PCell(PtrOf(V))^.Flags);
      if IsObject(V) then Write(ErrOutput, ' okind ', ObjOf(V)^.OKind, ' proto=arrayproto ', ObjOf(V)^.Shape^.Proto = ArrayProto, ' F ', IntToHex(F, 16));
      WriteLn(ErrOutput);
    end;
    Exit(ThrowNotIterable(V, NotIterable));
  end;
  if (F = ArrayValuesFnPublic) and IsObject(V) and (ObjOf(V)^.OKind in [okArray, okArguments]) then
  begin
    It := NewArrayIterator(V, 0);
    Exit(True);
  end;
  Result := CallValue(F, V, nil, 0, It);
  if Result and not IsObject(It) then Result := ThrowTypeError('iterator is not an object');
end;

function IteratorStepImpl(It: TValue; var Value: TValue; var Done: Boolean; Raw: Boolean): Boolean; forward;

function IteratorStep(It: TValue; var Value: TValue; var Done: Boolean): Boolean;
begin
  Result := IteratorStepImpl(It, Value, Done, False);
end;

{ the step of an intrinsic iterator itself (its prototype's next, called): never through a replaced next }
function IntrinsicIteratorStep(It: TValue; var Value: TValue; var Done: Boolean): Boolean;
begin
  Result := IteratorStepImpl(It, Value, Done, True);
end;

procedure MapListFollow(var E: PValueArray; var I: Integer);
var Lo, Hi, Mid, Entry: Integer;
begin
  while (E^.Hdr.Extra and MEL_FORWARD) <> 0 do
  begin
    { the dropped entries before entry I div 2 (a binary search: Data[1 ..] is ascending) }
    Entry := I div 2;
    Lo := 1;
    Hi := Integer(E^.Len);
    while Lo < Hi do
    begin
      Mid := (Lo + Hi) div 2;
      if IntOf(E^.Data[Mid]) < Entry then Lo := Mid + 1 else Hi := Mid;
    end;
    Dec(I, (Lo - 1) * 2);
    E := PValueArray(PtrOf(E^.Data[0]));
  end;
end;

{ a step of O, a Map or Set iterator not done (Goccia.Builtins MapIterKind: Aux1 the map, Aux2 the entry list it is
  in, Native its data index there, 24.1.5.1 CreateMapIterator's index: the next entry to look at): True with E the
  list and I the entry's data index (key at I, value at I + 1), O past it; False at the end, O done }
function MapIterAdvance(O: PObj; var E: PValueArray; var I: Integer): Boolean;
var Src: TValue;
begin
  Src := O^.Aux1;
  I := Integer(PtrUInt(O^.Native));
  E := PValueArray(PtrOf(O^.Aux2));
  if O^.Pad <> ObjOf(Src)^.Pad then
  begin
    { a clear since the last step emptied the list: the entries added after it start at 0 (24.1.3.1) }
    I := 0;
    O^.Pad := ObjOf(Src)^.Pad;
    E := PValueArray(PtrOf(ObjOf(Src)^.Aux1));
  end
  else if (E^.Hdr.Extra and MEL_FORWARD) <> 0 then
    MapListFollow(E, I);
  if E <> PValueArray(PtrOf(O^.Aux2)) then
  begin
    O^.Aux2 := MkPtr(E);
    WriteBarrier(@O^.Hdr, MkPtr(E));
    E^.Hdr.Extra := E^.Hdr.Extra or MEL_ITERATED;
  end;
  while (I < Integer(E^.Len)) and (E^.Data[I] = VHole) do Inc(I, 2);
  if I >= Integer(E^.Len) then
  begin
    { done: it holds neither the map nor a list any longer }
    O^.Aux1 := VUndefined;
    O^.Aux2 := VUndefined;
    O^.Native := nil;
    Exit(False);
  end;
  O^.Native := Pointer(PtrUInt(I + 2));
  Result := True;
end;

function IteratorStepImpl(It: TValue; var Value: TValue; var Done: Boolean; Raw: Boolean): Boolean;
var O: PObj; I: Integer; Src: TValue; S: PStr; NextF, R: TValue; C: Integer; Len: Int64; E: PValueArray; K: Byte;
begin
  Value := VUndefined;   { a done step's value }
  O := ObjOf(It);
  K := KindFlags(O);   { an iterator's kind, when O is one: it never changes, though O may move }
  { an intrinsic iterator steps without a call while its prototype's next is the intrinsic one }
  if (O^.OKind = okIterator) and (Raw or ((K = 1) and StringIterationIntact) or
     ((K in [0, 2, 3, 4]) and ArrayIterationIntact) or (K >= 5)) then
  begin
    I := IntOf(O^.Aux2);
    Src := O^.Aux1;
    if K = 1 then
    begin
      S := StrOf(Src);
      if I >= S^.Len then begin Done := True; Exit(True); end;
      C := 1;
      if (Ord(StrChars(S)[I]) >= $D800) and (Ord(StrChars(S)[I]) <= $DBFF) and (I + 1 < S^.Len) and
         (Ord(StrChars(S)[I + 1]) >= $DC00) and (Ord(StrChars(S)[I + 1]) <= $DFFF) then C := 2;
      O^.Aux2 := MkInt(I + C);
      Value := ShortSubString(S, I, C);
      Done := False;
      Exit(True);
    end;
    if K >= 5 then
    begin
      { a Map or Set iterator (Goccia.Builtins MapIterKind): Aux1 the map (undefined once done) }
      if (Src = VUndefined) or not MapIterAdvance(O, E, I) then begin Done := True; Exit(True); end;
      Done := False;
      case K of
        5, ikSetValues: Value := E^.Data[I];
        6: Value := E^.Data[I + 1];
      else
        begin
          PushRoot(It);
          O := NewArray(2, 2);
          E := PValueArray(PtrOf(ObjOf(RootAt(TempTop - 1))^.Aux2));
          O^.Elements^.Data[0] := E^.Data[I];
          if K = 7 then O^.Elements^.Data[1] := E^.Data[I + 1]
          else O^.Elements^.Data[1] := E^.Data[I];
          PopRoots(1);
          Value := MkPtr(O);
        end;
      end;
      Exit(True);
    end;
    if K = 4 then
    begin
      { 23.1.5.1 step 2.b.ii: a typed array out of bounds (detached, or its resizable buffer shrunk) throws }
      if (Src <> VUndefined) and TAOutOfBounds(ObjOf(Src)) then
        Exit(ThrowTypeError('the typed array is detached or out of bounds'));
      if (Src = VUndefined) or (I >= TALength(ObjOf(Src))) then begin O^.Aux1 := VUndefined; Done := True; Exit(True); end;
      O^.Aux2 := MkInt(I + 1);
      Value := TAGet(ObjOf(Src), I);
      Done := False;
      Exit(True);
    end;
    if Src = VUndefined then begin Done := True; Exit(True); end;
    { an array or arguments object whose indices are all elements: read them directly }
    if (ObjOf(Src)^.Elements <> nil) and ((ObjOf(Src)^.OFlags and 64) = 0) and
       (ObjOf(Src)^.OKind in [okArray, okArguments]) then
    begin
      if I >= ObjOf(Src)^.Elements^.Len then
      begin
        O^.Aux1 := VUndefined;
        Done := True;
        Exit(True);
      end;
      if K = 2 then
      begin
        O^.Aux2 := MkInt(I + 1);
        Value := MkInt(I);
        Done := False;
        Exit(True);
      end;
      Value := ObjOf(Src)^.Elements^.Data[I];
      if (Value <> VHole) and (K = 0) then
      begin
        O^.Aux2 := MkInt(I + 1);
        Done := False;
        Exit(True);
      end;
    end;
    { 23.1.5.2.1 %ArrayIteratorPrototype%.next: the array (step 4) and the index (step 6) are read before the
      length (step 8 or 9), whose getter may step this same iterator; the rest of the step uses the two it read,
      not the slots again. Then Get of the index (a hole reads through the prototype chain; accessors run). }
    PushRoot(It);
    PushRoot(Src);
    if ObjOf(Src)^.OKind = okTypedArray then
    begin
      if TAOutOfBounds(ObjOf(Src)) then
      begin
        PopRoots(2);
        Exit(ThrowTypeError('the typed array is detached or out of bounds'));
      end;
      Len := TALength(ObjOf(Src));
    end
    else if not LengthOfArrayLike(Src, Len) then begin PopRoots(2); Exit(False); end;
    { the length's getter can collect and move the iterator }
    O := ObjOf(RootAt(TempTop - 2));
    if I >= Len then
    begin
      O^.Aux1 := VUndefined;
      PopRoots(2);
      Value := VUndefined;
      Done := True;
      Exit(True);
    end;
    O^.Aux2 := MkInt(I + 1);
    if K = 2 then Value := MkInt(I)
    else if not GetElemV(RootAt(TempTop - 1), MkInt(I), Value) then begin PopRoots(2); Exit(False); end;
    PopRoots(2);
    if K = 3 then
    begin
      { entries: CreateArrayFromList(« index, value ») }
      PushRoot(Value);
      O := NewArray(2, 2);
      O^.Elements^.Data[0] := MkInt(I);
      O^.Elements^.Data[1] := RootAt(TempTop - 1);
      WriteBarrier(@O^.Elements^.Hdr, RootAt(TempTop - 1));
      PopRoots(1);
      Value := MkPtr(O);
    end;
    Done := False;
    Exit(True);
  end;
  if (O^.OKind = okGenerator) and GeneratorNextIsIntrinsic(It) then
  begin
    { a yield* hands out the inner iterator's result object as is (GenYieldRaw): its done and value }
    GenYieldRaw := False;
    if not GeneratorResume(It, VUndefined, 0, Value, Done) then Exit(False);
    if not GenYieldRaw then Exit(True);
    GenYieldRaw := False;
    PushRoot(Value);
    if not GetV(RootAt(TempTop - 1), AtomDone, Value) then begin PopRoots(1); Exit(False); end;
    Done := ToBool(Value);
    Value := VUndefined;
    if not Done then
      if not GetV(RootAt(TempTop - 1), AtomValue, Value) then begin PopRoots(1); Exit(False); end;
    PopRoots(1);
    Exit(True);
  end;
  PushRoot(It);
  if not GetV(It, AtomNext, NextF) then begin PopRoots(1); Exit(False); end;
  { IteratorStep's Call of next: the text IteratorStepRec and the preludes give, not CallValue's generic one }
  if not IsCallable(NextF) then
  begin
    PopRoots(1);
    Exit(ThrowTypeError('iterator.next is not a function'));
  end;
  if not CallValue(NextF, RootAt(TempTop - 1), nil, 0, R) then begin PopRoots(1); Exit(False); end;
  PopRoots(1);
  if not IsObject(R) then Exit(ThrowIterResultNotObject(R));
  PushRoot(R);
  if not GetV(R, AtomDone, Value) then begin PopRoots(1); Exit(False); end;
  Done := ToBool(Value);
  if not Done then
    if not GetV(RootAt(TempTop - 1), AtomValue, Value) then begin PopRoots(1); Exit(False); end;
  PopRoots(1);
  Result := True;
end;

{ ---------------- calls from natives ---------------- }

function Execute(StopFrame: Integer; var Res: TValue): Boolean; forward;
function RunFieldInit(Ctor, This: TValue): Boolean; forward;

function PushBytecodeFrame(FObj: PObj; This: TValue; Args: PValue; Argc: Integer; RetIdx: Integer; Kind: Byte;
  NewTarget: TValue): Boolean; forward;

{ ---------------- Proxy objects (ECMA-262 Proxy Object Internal Methods, without the invariant checks) ---------------- }

threadvar
  SymbolKeys: array of record Key: PStr; Sym: TValue; end;
  SymbolKeyCount: Integer;

procedure RegisterSymbolKey(Key: PStr; Sym: TValue);
begin
  if SymbolKeyCount >= Length(SymbolKeys) then SetLength(SymbolKeys, SymbolKeyCount * 2 + 64);
  SymbolKeys[SymbolKeyCount].Key := Key;
  SymbolKeys[SymbolKeyCount].Sym := Sym;   { symbols are permanent cells }
  Inc(SymbolKeyCount);
end;

{ the property key as a JS value: the Symbol for a symbol key, the string otherwise }
function KeyToValue(Key: PStr): TValue;
var I: Integer;
begin
  if (Key^.Hdr.Extra and kfSymbol) <> 0 then Exit(KeyPayload(Key)^);
  Result := MkPtr(Key);
end;

{ the handler's trap (undefined when absent); PV stays rooted by the caller }
function ProxyGetTrap(PV: TValue; const Name: UnicodeString; var Trap: TValue): Boolean;
var H: TValue;
begin
  { every Proxy internal method starts here: a native recursion through proxies (a prototype cycle closed by one)
    ends in a RangeError before the native stack does }
  if NativeStackLow or ProxyChainTooDeep(PV) then Exit(ThrowError('RangeError', 'Maximum call stack size exceeded'));
  H := ObjOf(PV)^.Aux2;
  if not IsObject(H) then Exit(ThrowTypeError('Cannot perform ''' + Name + ''' on a proxy that has been revoked'));
  Result := GetV(H, AtomOf(Name), Trap);
end;

{ call Trap(target, A1, A2, A3) with the handler as this; Argc counts the extra arguments }
function ProxyCallTrap(PV, Trap: TValue; Argc: Integer; A1, A2, A3: TValue; var Res: TValue): Boolean;
var A: array[0..3] of TValue;
begin
  A[0] := ObjOf(PV)^.Aux1; A[1] := A1; A[2] := A2; A[3] := A3;
  Result := CallValue(Trap, ObjOf(PV)^.Aux2, @A[0], Argc + 1, Res);
end;

function ProxyGet(PV: TValue; Key: PStr; Receiver: TValue; var Res: TValue): Boolean;
var Trap: TValue;
begin
  PushRoot(PV); PushRoot(Receiver);
  if not ProxyGetTrap(PV, 'get', Trap) then begin PopRoots(2); Exit(False); end;
  PV := RootAt(TempTop - 2); Receiver := RootAt(TempTop - 1);
  if IsNullish(Trap) then Result := GetFromObject(ObjOf(ObjOf(PV)^.Aux1), Key, Receiver, Res)
  else
  begin
    Result := ProxyCallTrap(PV, Trap, 2, KeyToValue(Key), Receiver, VUndefined, Res);
    if Result then Result := ProxyCheckHook(0, RootAt(TempTop - 2), Key, Res);
  end;
  PopRoots(2);
end;

function ProxyHas(PV: TValue; Key: PStr; var Found: Boolean): Boolean;
var Trap, R: TValue;
begin
  PushRoot(PV);
  if not ProxyGetTrap(PV, 'has', Trap) then begin PopRoots(1); Exit(False); end;
  PV := RootAt(TempTop - 1);
  if IsNullish(Trap) then Result := HasPropertyV(ObjOf(PV)^.Aux1, Key, Found)
  else
  begin
    Result := ProxyCallTrap(PV, Trap, 1, KeyToValue(Key), VUndefined, VUndefined, R);
    if Result then Found := ToBool(R);
    if Result and not Found then Result := ProxyCheckHook(1, RootAt(TempTop - 1), Key, R);
  end;
  PopRoots(1);
end;

{ ES2026 §10.1.7 [[HasProperty]](P) / §10.1.7.1 OrdinaryHasProperty(O, P). Observable: the walk reached a Proxy or a
  deferred module namespace, so it may have run script code }
function HasPropertyTracked(Obj: TValue; Key: PStr; var Found, Observable: Boolean): Boolean;
var O: PObj; V: TValue; Idx: Int64;
begin
  Found := False;
  Observable := False;
  Result := True;
  if not IsObject(Obj) then Exit;
  O := ObjOf(Obj);
  while True do
  begin
    if O^.OKind = okProxy then
    begin
      Observable := True;
      Exit(ProxyHas(MkPtr(O), Key, Found));
    end;
    if (O^.OKind = okModuleNS) and ((Key^.Hdr.Extra and kfSymbol) = 0) then
    begin
      if (O^.OFlags and 16) <> 0 then Observable := True;
      Exit(NSLookup(O, Key, False, V, Found));
    end;
    { 10.4.5.2: a typed array has an integer index exactly when it is in range, and never looks further }
    if (O^.OKind = okTypedArray) and IndexFromString(Key, Idx) then begin Found := Idx < TALength(O); Exit; end;
    if (O^.OKind = okTypedArray) and CanonicalNumericNonIndex(Key) then Exit;
    if (O^.Elements <> nil) and IndexFromString(Key, Idx) and (Idx < O^.Elements^.Len) and (O^.Elements^.Data[Idx] <> VHole) then
    begin Found := True; Exit; end;
    if (ShapeLookup(O^.Shape, Key) >= 0) or HasVirtualProp(O, Key) then begin Found := True; Exit; end;
    if not IsObject(O^.Shape^.Proto) then Exit;
    O := ObjOf(O^.Shape^.Proto);
  end;
end;

{ ES2026 §10.1.7 [[HasProperty]](P) / §10.1.7.1 OrdinaryHasProperty(O, P) }
function HasPropertyV(Obj: TValue; Key: PStr; var Found: Boolean): Boolean;
var Obs: Boolean;
begin
  Result := HasPropertyTracked(Obj, Key, Found, Obs);
end;

function ProxyDelete(PV: TValue; Key: PStr; var Ok: Boolean): Boolean;
var Trap, R: TValue;
begin
  PushRoot(PV);
  if not ProxyGetTrap(PV, 'deleteProperty', Trap) then begin PopRoots(1); Exit(False); end;
  PV := RootAt(TempTop - 1);
  Ok := True;
  if IsNullish(Trap) then
  begin
    if IsObject(ObjOf(PV)^.Aux1) and (ObjOf(ObjOf(PV)^.Aux1)^.OKind = okProxy) then Result := ProxyDelete(ObjOf(PV)^.Aux1, Key, Ok)
    else Result := DeleteOrdinary(ObjOf(PV)^.Aux1, Key, Ok);
  end
  else
  begin
    Result := ProxyCallTrap(PV, Trap, 1, KeyToValue(Key), VUndefined, VUndefined, R);
    if Result then Ok := ToBool(R);
    if Result and Ok then Result := ProxyCheckHook(2, RootAt(TempTop - 1), Key, R);
  end;
  PopRoots(1);
end;

function ProxyOwnKeys(PV: TValue; var Res: TValue): Boolean;
var Trap: TValue;
begin
  PushRoot(PV);
  if not ProxyGetTrap(PV, 'ownKeys', Trap) then begin PopRoots(1); Exit(False); end;
  PV := RootAt(TempTop - 1);
  if IsNullish(Trap) then Result := ProxyCheckHook(4, PV, nil, Res)
  else
  begin
    Result := ProxyCallTrap(PV, Trap, 0, VUndefined, VUndefined, VUndefined, Res);
    if Result then Result := ProxyCheckHook(3, RootAt(TempTop - 1), nil, Res);
  end;
  PopRoots(1);
end;

{ an invariant-free trap call for the Object statics: HadTrap False means fall back to the target }
function ProxyInvoke(PV: TValue; const TrapName: UnicodeString; A1: TValue; Argc: Integer; var Res: TValue;
  var HadTrap: Boolean): Boolean;
var Trap: TValue;
begin
  PushRoot(PV); PushRoot(A1);
  HadTrap := False;
  if not ProxyGetTrap(PV, TrapName, Trap) then begin PopRoots(2); Exit(False); end;
  PV := RootAt(TempTop - 2); A1 := RootAt(TempTop - 1);
  Result := True;
  if not IsNullish(Trap) then
  begin
    HadTrap := True;
    Result := ProxyCallTrap(PV, Trap, Argc, A1, VUndefined, VUndefined, Res);
  end;
  PopRoots(2);
end;

function ProxyCall(PV, This: TValue; Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Trap: TValue; A: PObj; Base, SavedTop, I: Integer;
begin
  { the arguments go to the value stack first: Args may be an unrooted buffer }
  SavedTop := StackTop;
  Base := StackTop;
  if StackOver(Base + Argc + 4) then Exit(ThrowError('RangeError', 'Maximum call stack size exceeded'));
  VStack[Base] := PV; VStack[Base + 1] := This;
  if Args <> nil then Move(Args^, VStack[Base + 2], Argc * SizeOf(TValue));
  StackTop := Base + Argc + 2;
  if not ProxyGetTrap(PV, 'apply', Trap) then begin StackTop := SavedTop; Exit(False); end;
  if IsNullish(Trap) then
  begin
    Result := EnterDelegation;
    if Result then
    begin
      Result := CallValue(ObjOf(VStack[Base])^.Aux1, VStack[Base + 1], @VStack[Base + 2], Argc, Res);
      LeaveDelegation;
    end;
  end
  else
  begin
    PushRoot(Trap);
    if not ReserveElements(Argc) then begin PopRoots(1); StackTop := SavedTop; Exit(False); end;
    A := NewArray(Argc, Argc);
    for I := 0 to Argc - 1 do ValueArrayStore(A^.Elements, I, VStack[Base + 2 + I]);
    Trap := RootAt(TempTop - 1);
    PopRoots(1);
    Result := ProxyCallTrap(VStack[Base], Trap, 2, VStack[Base + 1], MkPtr(A), VUndefined, Res);
  end;
  StackTop := SavedTop;
end;

function ProxyConstruct(PV: TValue; Args: PValue; Argc: Integer; NewTarget: TValue; var Res: TValue): Boolean;
var Trap: TValue; A: PObj; Base, SavedTop, I: Integer;
begin
  { 10.5.15 ProxyCreate: a proxy has [[Construct]] only when its target has }
  if not IsConstructorV(PV) then Exit(ThrowTypeError('value is not a constructor'));
  SavedTop := StackTop;
  Base := StackTop;
  if StackOver(Base + Argc + 4) then Exit(ThrowError('RangeError', 'Maximum call stack size exceeded'));
  VStack[Base] := PV; VStack[Base + 1] := NewTarget;
  if Args <> nil then Move(Args^, VStack[Base + 2], Argc * SizeOf(TValue));
  StackTop := Base + Argc + 2;
  if not ProxyGetTrap(PV, 'construct', Trap) then begin StackTop := SavedTop; Exit(False); end;
  if IsNullish(Trap) then
  begin
    Result := EnterDelegation;
    if Result then
    begin
      Result := Construct(ObjOf(VStack[Base])^.Aux1, @VStack[Base + 2], Argc, VStack[Base + 1], Res);
      LeaveDelegation;
    end;
  end
  else
  begin
    PushRoot(Trap);
    if not ReserveElements(Argc) then begin PopRoots(1); StackTop := SavedTop; Exit(False); end;
    A := NewArray(Argc, Argc);
    for I := 0 to Argc - 1 do ValueArrayStore(A^.Elements, I, VStack[Base + 2 + I]);
    Trap := RootAt(TempTop - 1);
    PopRoots(1);
    Result := ProxyCallTrap(VStack[Base], Trap, 2, MkPtr(A), VStack[Base + 1], VUndefined, Res);
    if Result and not IsObject(Res) then Result := ThrowTypeError('proxy [[Construct]] must return an object');
  end;
  StackTop := SavedTop;
end;


{ 10.2.1 [[Call]] step 2 of a class constructor: the TypeError of its realm }
function ThrowClassCall(F: PObj): Boolean;
var R0, Slot: Integer; Nm: UnicodeString; T: PFuncTemplate;
begin
  { the name the class was created with: its template's, or the one SetFunctionName gave it (a computed key)
    while its name property is still a data property holding a string }
  Nm := '';
  T := PFuncTemplate(F^.Native);
  if (T <> nil) and (T^.Name <> nil) and (T^.Name^.Len > 0) then Nm := StrToUnicode(T^.Name)
  else
  begin
    Slot := ShapeLookup(F^.Shape, AtomName);
    if (Slot >= 0) and ((F^.Shape^.PFlags[Slot] and pfAccessor) = 0) and IsString(GetSlot(F, Slot)) then
      Nm := StrToUnicode(StrOf(GetSlot(F, Slot)));
  end;
  R0 := CurRealm;
  if MultiRealm then SwitchRealm(FnRealm(F));
  if Nm <> '' then Nm := Nm + ' ';
  Result := ThrowTypeError('Class constructor ' + Nm + 'cannot be invoked without ''new''');
  SwitchRealm(R0);
end;

{$IFDEF GOCCIA_JIT}
function JitRunPushed(var Res: TValue; var Ok: Boolean): Boolean; forward;
function JitCallFast(O: PObj; This: TValue; Args: PValue; Argc: Integer; var Res: TValue; var Ok: Boolean): Boolean; forward;
{$ENDIF}

{ the arguments a chain of bound functions starting at O passes to the first target that is not one: written at
  StackTop (not raised), their count returned, -1 after a RangeError. Target is that function, This the innermost
  bound this; a new.target (NT) equal to a bound function on the way becomes that function's target }
function BoundChainArgs(O: PObj; Args: PValue; Argc: Integer; var Target, This: TValue; NT: PValue): Integer;
var L: PObj; T: TValue; BArgs: PValueArray; Total, P, N, I: Integer;
begin
  Total := Argc;
  L := O;
  while L^.OKind = okBound do
  begin
    Inc(Total, PValueArray(PtrOf(L^.Aux2))^.Len - 1);
    L := ObjOf(L^.Aux1);
  end;
  if StackOver(StackTop + Total + 2) then
  begin
    ThrowError('RangeError', 'Maximum call stack size exceeded');
    Exit(-1);
  end;
  P := StackTop + Total - Argc;
  if (Args <> nil) and (Argc > 0) then Move(Args^, VStack[P], Argc * SizeOf(TValue));
  T := MkPtr(O);
  L := O;
  while L^.OKind = okBound do
  begin
    BArgs := PValueArray(PtrOf(L^.Aux2));
    N := BArgs^.Len - 1;
    Dec(P, N);
    for I := 0 to N - 1 do VStack[P + I] := BArgs^.Data[I + 1];
    This := BArgs^.Data[0];
    if (NT <> nil) and (NT^ = T) then NT^ := L^.Aux1;
    T := L^.Aux1;
    L := ObjOf(T);
  end;
  Target := T;
  Result := Total;
end;

function ReentryTooDeep: Boolean; forward;
function RunPushedFrame(Tpl: PFuncTemplate; var Res: TValue): Boolean; forward;

threadvar
  { set by Execute's `new` of a built-in, taken by the CallValue it reaches: that call skips the native stack guard,
    as a call of a built-in from bytecode does (the built-in's own calls are guarded), so `new RegExp` on a deep stack
    gets to report its own limit (a pattern nested too deep for the stack left is a SyntaxError) }
  NativeGuardOff: Boolean;

{$IFDEF GOCCIA_HIDDEN_CALL_STACK}
function CallValueNested(F, This: TValue; Args: PValue; Argc: Integer; var Res: TValue): Boolean; forward;

{ a host whose call stack the program cannot see (HostPlatform.inc): the nesting counted for the native stack
  guard (Goccia.Core NativeDepth) }
function CallValue(F, This: TValue; Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Inc(NativeDepth, NATIVE_DEPTH_ENTRY);
  Result := CallValueNested(F, This, Args, Argc, Res);
  Dec(NativeDepth, NATIVE_DEPTH_ENTRY);
end;

function CallValueNested(F, This: TValue; Args: PValue; Argc: Integer; var Res: TValue): Boolean;
{$ELSE}
function CallValue(F, This: TValue; Args: PValue; Argc: Integer; var Res: TValue): Boolean;
{$ENDIF}
var O: PObj; Base, I, ArgBase, N, SavedTop: Integer; P: PValue; T: PFuncTemplate;
begin
  if not IsCallable(F) then Exit(ThrowTypeError('value is not a function'));
  O := ObjOf(F);
  case O^.OKind of
    okProxy: Result := ProxyCall(F, This, Args, Argc, Res);
    okNative:
      begin
        { a native that calls a native that calls it again (join of an array nested 10,000 deep: join, ToString,
          toString, join) recurses on the native stack, which ends before the value stack does }
        if NativeGuardOff then NativeGuardOff := False
        else if NativeStackLow then
        begin
          { a deferred property's placeholder (Goccia.LazySetup) stands for the property, whose read or write calls
            nothing: its build borrows from the margin below the guard (RunSetup), as it would have run at set-up }
          if not LazyAccessor(O) then Exit(ThrowError('RangeError', 'Maximum call stack size exceeded'));
        end;
        SavedTop := StackTop;
        Base := StackTop;
        if StackOver(Base + Argc + 2) then Exit(ThrowError('RangeError', 'Maximum call stack size exceeded'));
        { args may point into the value stack: copy before writing }
        VStack[Base] := This;
        if Args <> nil then Move(Args^, VStack[Base + 1], Argc * SizeOf(TValue));
        StackTop := Base + Argc + 1;
        Res := VUndefined;
        { a native sees new.target only when Construct called it; the caller's value comes back afterwards
          (saved on the root stack: a raw local would go stale if the native collects) }
        PushRoot(CurNewTarget);
        CurNewTarget := ConstructNT;
        ConstructNT := VUndefined;
        NativeData := O^.Pad and MAX_NATIVE_DATA;
        NativeSelf := MkPtr(O);
        if MultiRealm and (FnRealm(O) <> CurRealm) then
        begin
          { a built-in function runs in its own realm (10.3.1 [[Call]] step 6) }
          I := CurRealm;
          SwitchRealm(FnRealm(O));
          Result := TNativeFn(O^.Native)(@VStack[Base], Argc, Res);
          SwitchRealm(I);
        end
        else
          Result := TNativeFn(O^.Native)(@VStack[Base], Argc, Res);
        CurNewTarget := RootAt(TempTop - 1);
        PopRoots(1);
        StackTop := SavedTop;
      end;
    okBound:
      begin
        if NativeStackLow then Exit(ThrowError('RangeError', 'Maximum call stack size exceeded'));
        { uncurryThis(f) (Function.prototype.call.bind(f), no bound arguments) called with (t, ...args): f called
          with this t and the rest, as the call native would call it }
        if (PValueArray(PtrOf(O^.Aux2))^.Len = 1) and IsObject(O^.Aux1) and (ObjOf(O^.Aux1)^.OKind = okNative) and
           (ObjOf(O^.Aux1)^.Native = FuncCallNative) and IsCallable(PValueArray(PtrOf(O^.Aux2))^.Data[0]) then
        begin
          if Argc = 0 then Exit(CallValue(PValueArray(PtrOf(O^.Aux2))^.Data[0], VUndefined, nil, 0, Res));
          Exit(CallValue(PValueArray(PtrOf(O^.Aux2))^.Data[0], Args^, PValue(PtrUInt(Args) + SizeOf(TValue)), Argc - 1, Res));
        end;
        { 10.4.1.1: a chain of bound functions followed in a loop, each level's bound arguments in front of those
          of the level outside it, the innermost bound this }
        N := BoundChainArgs(O, Args, Argc, F, This, nil);
        if N < 0 then Exit(False);
        SavedTop := StackTop;
        StackTop := StackTop + N;
        Result := CallValue(F, This, @VStack[SavedTop], N, Res);
        StackTop := SavedTop;
      end;
  else
    begin
      if (O^.OFlags and 1) <> 0 then
        Exit(ThrowClassCall(O));
      { native code entering the interpreter (or compiled code) nests it on the native stack }
      if ReentryTooDeep then Exit(False);
      {$IFDEF GOCCIA_JIT}
      { a compiled callee whose frame the fast path pushes: its code run directly }
      if JitCallFast(O, This, Args, Argc, Res, Result) then Exit;
      {$ENDIF}
      SavedTop := StackTop;
      ArgBase := StackTop;
      if StackOver(ArgBase + Argc + 2) then Exit(ThrowError('RangeError', 'Maximum call stack size exceeded'));
      P := @VStack[ArgBase];
      P[0] := This;
      { a loop: a callback has an argument or a few, which Move's call costs more than copying }
      if Args <> nil then
        for I := 0 to Argc - 1 do P[I + 1] := Args[I];
      StackTop := ArgBase + Argc + 1;
      T := PFuncTemplate(O^.Native);   { no cell, so a collection in the call leaves it }
      if not PushBytecodeFrame(O, This, @P[1], Argc, ArgBase, 0, VUndefined) then
      begin
        StackTop := SavedTop;
        Exit(False);
      end;
      if T^.IsAsync and not T^.IsGenerator then
      begin
        Res := SuspendNewGenerator;
        StackTop := SavedTop;
        Res := CallAsyncStartHook(Res);
        Result := True;
      end
      else
      {$IFDEF GOCCIA_JIT}
      { the callee's compiled code, run natively when it has some (a callback from a native) }
      if not JitRunPushed(Res, Result) then
      {$ENDIF}
        Result := RunPushedFrame(T, Res);
      StackTop := SavedTop;
    end;
  end;
end;

{$IFDEF GOCCIA_HIDDEN_CALL_STACK}
function ConstructNested(F: TValue; Args: PValue; Argc: Integer; NewTarget: TValue; var Res: TValue): Boolean; forward;

{ a host whose call stack the program cannot see (HostPlatform.inc): the nesting counted for the native stack
  guard (Goccia.Core NativeDepth) }
function Construct(F: TValue; Args: PValue; Argc: Integer; NewTarget: TValue; var Res: TValue): Boolean;
begin
  Inc(NativeDepth, NATIVE_DEPTH_ENTRY);
  Result := ConstructNested(F, Args, Argc, NewTarget, Res);
  Dec(NativeDepth, NATIVE_DEPTH_ENTRY);
end;

function ConstructNested(F: TValue; Args: PValue; Argc: Integer; NewTarget: TValue; var Res: TValue): Boolean;
{$ELSE}
function Construct(F: TValue; Args: PValue; Argc: Integer; NewTarget: TValue; var Res: TValue): Boolean;
{$ENDIF}
var O, ThisO: PObj; Proto, SavedNT, ProtoDummy: TValue; ArgBase, SavedTop: Integer; T: PFuncTemplate; BArgs: PValueArray;
  N, Base, I: Integer; Taken, OuterTaken: Boolean;
begin
  if not IsCallable(F) then Exit(ThrowTypeError('value is not a constructor'));
  O := ObjOf(F);
  if O^.OKind = okNative then
  begin
    if (O^.OFlags and 32) = 0 then Exit(ThrowTypeError('not a constructor'));
    { a subclass (new.target other than the built-in): a native that takes its prototype from new.target
      does so at its step (ProtoFromNewTarget); for the others it is given to the instance afterwards, so
      their argument checks still come first }
    {$IFDEF CPUWASM}
    { TempRoots grows on demand on WebAssembly; recompute Args if it pointed inside TempRoots before PushRoot }
    if (Args <> nil) and (PtrUInt(Args) >= PtrUInt(TempRoots)) and
       (PtrUInt(Args) < PtrUInt(TempRoots) + PtrUInt(TempCap) * SizeOf(TValue)) then
    begin
      I := Args - TempRoots;
      PushRoot(F); PushRoot(NewTarget);
      Args := @TempRoots[I];
    end
    else
    {$ENDIF}
    begin
      PushRoot(F); PushRoot(NewTarget);
    end;
    { kept for an outer construct that took its prototype before the guest code that led here }
    OuterTaken := ConstructProtoTaken;
    ConstructProtoTaken := False;
    ConstructNT := NewTarget;
    Result := CallValue(F, VUndefined, Args, Argc, Res);
    ConstructNT := VUndefined;
    Taken := ConstructProtoTaken;
    ConstructProtoTaken := OuterTaken;
    if Result and IsObject(Res) and not Taken and (RootAt(TempTop - 1) <> RootAt(TempTop - 2)) and
       IsObject(RootAt(TempTop - 1)) then
    begin
      PushRoot(Res);
      if not GetV(RootAt(TempTop - 2), AtomPrototype, Proto) then Result := False
      else if IsObject(Proto) and (ObjOf(RootAt(TempTop - 1))^.Shape^.Proto <> Proto) then
        SetProto(ObjOf(RootAt(TempTop - 1)), Proto)
      else if not IsObject(Proto) and not MultiRealm then
      begin
        { 10.1.14 step 3.a GetFunctionRealm(new.target): a revoked proxy throws even with one realm, also behind
          bound functions }
        if not GetFunctionRealm(RootAt(TempTop - 2), N) then
          Result := False;
      end
      else if not IsObject(Proto) and MultiRealm then
      begin
        { the default prototype of new.target's realm }
        if not GetFunctionRealm(RootAt(TempTop - 2), N) then Result := False
        else
        begin
          Proto := MapIntrinsic(ObjOf(RootAt(TempTop - 1))^.Shape^.Proto, FnRealm(ObjOf(RootAt(TempTop - 3))), N);
          if ObjOf(RootAt(TempTop - 1))^.Shape^.Proto <> Proto then SetProto(ObjOf(RootAt(TempTop - 1)), Proto);
        end;
      end;
      Res := RootAt(TempTop - 1);
      PopRoots(1);
    end;
    PopRoots(2);
    Exit;
  end;
  if O^.OKind = okBound then
  begin
    { 10.4.1.2: the bound arguments first; a new.target that is the bound function becomes its target. A chain
      is followed in a loop }
    N := BoundChainArgs(O, Args, Argc, F, ProtoDummy, @NewTarget);
    if N < 0 then Exit(False);
    SavedTop := StackTop;
    StackTop := StackTop + N;
    Result := Construct(F, @VStack[SavedTop], N, NewTarget, Res);
    StackTop := SavedTop;
    Exit;
  end;
  if O^.OKind = okProxy then Exit(ProxyConstruct(F, Args, Argc, NewTarget, Res));
  T := PFuncTemplate(O^.Native);
  if T^.IsArrow or (T^.IsMethod and not T^.IsClassCtor) or T^.IsGenerator or T^.IsAsync then
    Exit(ThrowTypeError('not a constructor'));
  { the arguments go to the value stack first, rooted: the prototype's lookup, the new object and the field
    initializer allocate (and can run code), and Args may be an unrooted buffer or a heap array's elements
    (Reflect.construct's list), which a collection moves }
  SavedTop := StackTop;
  ArgBase := StackTop;
  if StackOver(ArgBase + Argc + 2) then Exit(ThrowError('RangeError', 'Maximum call stack size exceeded'));
  VStack[ArgBase] := VUndefined;
  if Args <> nil then Move(Args^, VStack[ArgBase + 1], Argc * SizeOf(TValue));
  StackTop := ArgBase + Argc + 1;
  if T^.IsDerived then
  begin
    { this is bound by super() }
    VStack[ArgBase] := VHole;
    if ReentryTooDeep or
       not PushBytecodeFrame(ObjOf(F), VHole, @VStack[ArgBase + 1], Argc, ArgBase, 1, NewTarget) then
    begin
      StackTop := SavedTop;
      Exit(False);
    end;
    Result := Execute(FrameTop - 1, Res);
    StackTop := SavedTop;
    Exit;
  end;
  PushRoot(F); PushRoot(NewTarget);
  if not PrototypeForConstruct(NewTarget, Proto) then begin PopRoots(2); StackTop := SavedTop; Exit(False); end;
  if not IsObject(Proto) and not DefaultConstructProto(RootAt(TempTop - 2), RootAt(TempTop - 1), Proto) then
  begin
    PopRoots(2);
    StackTop := SavedTop;
    Exit(False);
  end;
  PushRoot(Proto);
  ThisO := NewObject(RootShapeFor(RootAt(TempTop - 1)), Max(4, T^.ExpectedProps), okPlain);
  F := RootAt(TempTop - 3); NewTarget := RootAt(TempTop - 2);
  PopRoots(3);
  if Assigned(T^.FieldInit) and not T^.IsDerived then
  begin
    PushRoot(F); PushRoot(NewTarget); PushRoot(MkPtr(ThisO));
    if not RunFieldInit(F, MkPtr(ThisO)) then begin PopRoots(3); StackTop := SavedTop; Exit(False); end;
    ThisO := ObjOf(RootAt(TempTop - 1)); NewTarget := RootAt(TempTop - 2); F := RootAt(TempTop - 3);
    PopRoots(3);
  end;
  VStack[ArgBase] := MkPtr(ThisO);
  if ReentryTooDeep or
     not PushBytecodeFrame(ObjOf(F), VStack[ArgBase], @VStack[ArgBase + 1], Argc, ArgBase, 1, NewTarget) then
  begin
    StackTop := SavedTop;
    Exit(False);
  end;
  Result := Execute(FrameTop - 1, Res);
  StackTop := SavedTop;
end;

{ 10.4.4.6 CreateUnmappedArgumentsObject / 10.4.4.7 CreateMappedArgumentsObject (the parameters are not
  aliased): the elements, a virtual length, then @@iterator and callee in a cached shape's two inline slots.
  The callee (Callee, the top root) is the function for a mapped object, %ThrowTypeError% accessors otherwise. }
threadvar
  ArgsShapeMapped, ArgsShapeUnmapped: PShape;

function NewArgumentsObject(Args: PValue; Argc: Integer; Mapped: Boolean): TValue;
var O: PObj; E: PValueArray; I: Integer; IterKey: PStr;
begin
  if ArgsShapeMapped = nil then
  begin
    IterKey := PStr(PPointer(PByte(PtrOf(SymIterator)) + 16)^);
    O := NewPlainObject(ObjectProto, 2);
    AddProperty(O, IterKey, VUndefined, pfHidden);
    AddProperty(O, AtomCallee, VUndefined, pfHidden);
    ArgsShapeMapped := O^.Shape;
    O := NewPlainObject(ObjectProto, 2);
    AddProperty(O, IterKey, VUndefined, pfHidden);
    AddProperty(O, AtomCallee, VUndefined, pfAccessor);
    ArgsShapeUnmapped := O^.Shape;
  end;
  E := NewValueArray(Argc);
  PushRoot(MkPtr(E));
  if Mapped then O := NewObject(ArgsShapeMapped, 2, okArguments)
  else O := NewObject(ArgsShapeUnmapped, 2, okArguments);
  E := PValueArray(PtrOf(RootAt(TempTop - 1)));
  PopRoots(1);
  for I := 0 to Argc - 1 do E^.Data[I] := Args[I];
  E^.Len := Argc;
  O^.Elements := E;
  WriteBarrier(@O^.Hdr, MkPtr(E));
  SetSlot(O, 0, ArrayValuesFnPublic);
  if Mapped then SetSlot(O, 1, RootAt(TempTop - 1)) else SetSlot(O, 1, ThrowerAcc);
  Result := MkPtr(O);
end;

{ sets up a frame whose this is at Args[-1] (the slot before the first argument) }
{ the frame of a function of another realm is set up in that realm (10.2.1.1 PrepareForOrdinaryCall: its this
  binding, its arguments object); the caller's realm comes back until the callee runs (Execute's LReload) }
function PushBytecodeFrameInRealm(FObj: PObj; This: TValue; Args: PValue; Argc: Integer; RetIdx: Integer; Kind: Byte;
  NewTarget: TValue): Boolean;
var R0: Integer;
begin
  R0 := CurRealm;
  SwitchRealm(FnRealm(FObj));
  Result := PushBytecodeFrame(FObj, This, Args, Argc, RetIdx, Kind, NewTarget);
  SwitchRealm(R0);
end;

{ the frame just pushed, to the profiler while this thread profiles }
procedure ProfPush(Resume: Boolean); noinline;
begin
  if ProfileOn then ProfPushHook(FrameTop - 1, Resume);
end;

{ PushBytecodeFrame's full case: another realm, a rest parameter or an arguments object, or a this to bind }
function PushBytecodeFrameFull(FObj: PObj; This: TValue; Args: PValue; Argc: Integer; RetIdx: Integer; Kind: Byte;
  NewTarget: TValue): Boolean; noinline;
var T: PFuncTemplate; Base, I, NP, Extra, OldTop: Integer; Fr: PFrame; R: PValue; A: PObj; FV, Tmp, ArgsObj: TValue;
  FI: Integer;
begin
  if MultiRealm and (FnRealm(FObj) <> CurRealm) then
    Exit(PushBytecodeFrameInRealm(FObj, This, Args, Argc, RetIdx, Kind, NewTarget));
  T := PFuncTemplate(FObj^.Native);
  if (T^.Lazy <> nil) and not CallLazyCompileHook(T) then Exit(False);
  Base := (Args - VStack) - 1;
  if StackOver(Base + T^.MaxRegs) or FramesFull then
    Exit(XFrameOverflow);
  FV := MkPtr(FObj);
  R := @VStack[Base];
  if not T^.IsStrict and not T^.IsArrow then
    { 10.2.1.2 OrdinaryCallBindThis: the global object for undefined and null, a primitive as an object of the
      callee's realm (the running one here) }
    if (This = VUndefined) or (This = VNull) then This := GlobalObj
    else if not IsObject(This) and (This <> VHole) then
    begin
      PushRoot(FV); PushRoot(NewTarget);
      Tmp := This;
      if not ToObjectHook(Tmp, This) then begin PopRoots(2); Exit(False); end;
      NewTarget := RootAt(TempTop - 1); FV := RootAt(TempTop - 2);
      PopRoots(2);
      FObj := ObjOf(FV);
    end;
  R[0] := This;
  NP := T^.NumParams;
  if (T^.RestReg >= 0) or (T^.ArgsReg >= 0) then
  begin
    { collect extra / all arguments before the locals overwrite them (the rest array and the arguments object
      allocate: new.target and the function stay rooted, read back afterwards) }
    PushRoot(NewTarget);
    PushRoot(FV);
    if T^.RestReg >= 0 then
    begin
      Extra := Argc - NP;
      if Extra < 0 then Extra := 0;
      if not ReserveElements(Extra) then begin PopRoots(2); Exit(False); end;
      A := NewArray(Extra, Extra);
      for I := 0 to Extra - 1 do A^.Elements^.Data[I] := VStack[Base + 1 + NP + I];
      Tmp := MkPtr(A);
    end
    else Tmp := VUndefined;
    if T^.ArgsReg >= 0 then
    begin
      PushRoot(Tmp);
      PushRoot(RootAt(TempTop - 2));   { the function, for a mapped object's callee }
      if not ReserveElements(Argc) then begin PopRoots(4); Exit(False); end;
      ArgsObj := NewArgumentsObject(Args, Argc, not T^.IsStrict and T^.SimpleParams);
      Tmp := RootAt(TempTop - 2);
      PopRoots(2);
    end;
    FV := RootAt(TempTop - 1);
    NewTarget := RootAt(TempTop - 2);
    PopRoots(2);
    OldTop := StackTop;
    StackTop := Max(StackTop, Base + T^.MaxRegs);
    I := Min(Argc, NP) + 1;
    if I < T^.MaxRegs then FillUndef(@R[I], T^.MaxRegs - I);
    if T^.RestReg >= 0 then R[T^.RestReg] := Tmp;
    if T^.ArgsReg >= 0 then
    begin
      R[T^.ArgsReg] := ArgsObj;
      if T^.MappedArgs and (Min(Argc, NP) > 0) then
      begin
        PushRoot(NewTarget);
        PushRoot(FV);
        if not XMapArguments(Base, Min(Argc, NP), T^.ArgsReg) then
        begin
          PopRoots(2);
          StackTop := OldTop;
          Exit(False);
        end;
        FV := RootAt(TempTop - 1);
        NewTarget := RootAt(TempTop - 2);
        PopRoots(2);
        FObj := ObjOf(FV);
      end;
    end;
  end
  else
  begin
    I := Min(Argc, NP) + 1;
    if I < T^.MaxRegs then FillUndef(@R[I], T^.MaxRegs - I);
  end;
  if StackTop < Base + T^.MaxRegs then StackTop := Base + T^.MaxRegs;
  EnsureFrameSlot;
  Fr := FrameAt(FrameTop);
  Fr^.Closure := FV;
  Fr^.NewTarget := NewTarget;
  Fr^.Tpl := T;
  Fr^.Base := Base;
  Fr^.PC := T^.EntryPC;
  Fr^.RetIdx := RetIdx;
  Fr^.Argc := Argc;
  Fr^.Kind := Kind;
  Inc(FrameTop);
  if ProfilingAny then ProfPush(False);
  Result := True;
end;

{ a bytecode function's frame: the arguments at Args (Args[-1] its this slot), Kind 0 call, 1 construct, 2
  script; the common case here, the rest in PushBytecodeFrameFull }
threadvar
  { the lowest native stack address native code may enter the interpreter at (a native's call into a function nests
    Execute on the native stack): REENTRY_HEADROOM above Goccia.Core's native stack guard, 0 where the bounds are
    unknown; ReentryFloorSet once it is found }
  ReentryFloor: PtrUInt;
  ReentryFloorSet: Boolean;
  { PushBytecodeFrame's floor, REENTRY_BACKSTOP_SLACK below ReentryFloor (0 where the bounds are unknown) }
  ReentryBackstop: PtrUInt;
  {$IFDEF GOCCIA_HIDDEN_CALL_STACK}
  { the depth a lazy build's loan (NativeStackLend's Setup) takes off REENTRY_DEPTH_HEADROOM }
  ReentryDepthGrant: Integer;
  {$ENDIF}

const
  { how far below the re-entry floor a frame push from the interpreter may still go: the native entries (CallValue,
    Construct, GeneratorResume) refuse at the floor, so a push here only meets this backstop through a native path
    that skipped them; both shrink with a small stack (NativeStackShare) and stay within Goccia.Core's margin }
  REENTRY_BACKSTOP_SLACK = 256 * 1024;
  { how far above the native stack guard (Goccia.Core NativeStackLow, where a built-in's call is refused) re-entering
    the interpreter is refused: the code that catches a refused re-entry (a generator resume refused before its body
    ran, a callback refused) still calls built-ins, such as promise.catch, that need no re-entry }
  REENTRY_HEADROOM = 128 * 1024;
  {$IFDEF GOCCIA_HIDDEN_CALL_STACK}
  { the depth counterparts of REENTRY_HEADROOM and REENTRY_BACKSTOP_SLACK, on a host whose call stack the program
    cannot see (Goccia.Core NativeDepth) }
  REENTRY_DEPTH_HEADROOM = 50 * NATIVE_DEPTH_ENTRY;
  REENTRY_DEPTH_BACKSTOP = 50 * NATIVE_DEPTH_ENTRY;
  {$ENDIF}

{ whether the native stack is below the re-entry floor: a native that calls back into code that calls the native
  again recurses on the native stack, which ends before the frames do, so it is refused with a RangeError (pending)
  before it overflows }
procedure SetReentryFloor;
begin
  { Goccia.Core's guard, not Goccia.NativeStackBounds' NativeStackLimit (a smaller reserve): a re-entry is refused above the
    point where a built-in's call is }
  ReentryFloor := NativeGuardLimit;
  if ReentryFloor <> 0 then ReentryFloor := ReentryFloor + NativeStackShare(REENTRY_HEADROOM);
  if ReentryFloor <> 0 then ReentryBackstop := ReentryFloor - NativeStackShare(REENTRY_BACKSTOP_SLACK)
  else ReentryBackstop := 0;
  ReentryFloorSet := True;
end;

const
  { what a realm's set-up borrows of the native stack's error margin (Goccia.Core NATIVE_STACK_MARGIN; both
    shrink with a small stack, NativeStackShare) }
  REALM_STACK_LOAN = 128 * 1024;

procedure NativeStackLend(var L: TNativeStackLoan; Setup: Boolean);
var Lowered: PtrUInt;
begin
  if not ReentryFloorSet then SetReentryFloor;
  Lowered := NativeStackShare(REALM_STACK_LOAN);
  L.Limit := NativeGuardLend(Lowered);
  {$IFDEF GOCCIA_HIDDEN_CALL_STACK}
  L.DepthLent := NativeDepthLend;
  L.DepthGrant := ReentryDepthGrant;
  if Setup then ReentryDepthGrant := L.DepthGrant + REENTRY_DEPTH_HEADROOM;
  {$ENDIF}
  L.Floor := ReentryFloor;
  L.Backstop := ReentryBackstop;
  L.FloorSet := ReentryFloorSet;
  { a realm's set-up keeps the headroom above the lowered guard; a lazy build starts wherever its first use was, so
    it may enter the interpreter down to the lowered guard itself (still inside NATIVE_STACK_MARGIN) }
  if Setup then Lowered := Lowered + NativeStackShare(REENTRY_HEADROOM);
  if L.Floor > Lowered then ReentryFloor := L.Floor - Lowered;
  if L.Backstop > Lowered then ReentryBackstop := L.Backstop - Lowered;
end;

procedure NativeStackReturn(const L: TNativeStackLoan);
begin
  NativeGuardRestore(L.Limit);
  {$IFDEF GOCCIA_HIDDEN_CALL_STACK}
  NativeDepthRestore(L.DepthLent);
  ReentryDepthGrant := L.DepthGrant;
  {$ENDIF}
  ReentryFloor := L.Floor;
  ReentryBackstop := L.Backstop;
  ReentryFloorSet := L.FloorSet;
end;

function ReentryTooDeep: Boolean; noinline;
var Marker: Byte; {$IFDEF GOCCIA_HIDDEN_CALL_STACK}Depth, Grant: Integer;{$ENDIF}
begin
  if not ReentryFloorSet then SetReentryFloor;
  Result := PtrUInt(@Marker) < ReentryFloor;
  {$IFDEF GOCCIA_HIDDEN_CALL_STACK}
  Depth := NativeDepth;
  Grant := ReentryDepthGrant;
  if Depth + REENTRY_DEPTH_HEADROOM - Grant >= NativeDepthLimit then Result := True;
  {$ENDIF}
  if Result then ThrowError('RangeError', 'Maximum call stack size exceeded');
end;

function PushBytecodeFrame(FObj: PObj; This: TValue; Args: PValue; Argc: Integer; RetIdx: Integer; Kind: Byte;
  NewTarget: TValue): Boolean;
var T: PFuncTemplate; Base, I: Integer; Fr: PFrame; R: PValue; Marker: Byte;
  {$IFDEF GOCCIA_HIDDEN_CALL_STACK}Depth: Integer;{$ENDIF}
begin
  { a call from the interpreter's own code needs no native stack, but one from native code that bypassed the entries
    that check the re-entry floor still finds a backstop below it }
  if not ReentryFloorSet then SetReentryFloor;
  if PtrUInt(@Marker) < ReentryBackstop then
    Exit(ThrowError('RangeError', 'Maximum call stack size exceeded'));
  {$IFDEF GOCCIA_HIDDEN_CALL_STACK}
  Depth := NativeDepth;
  if Depth >= NativeDepthLimit + REENTRY_DEPTH_BACKSTOP then
    Exit(ThrowError('RangeError', 'Maximum call stack size exceeded'));
  {$ENDIF}
  T := PFuncTemplate(FObj^.Native);
  if (T^.Lazy <> nil) and not CallLazyCompileHook(T) then Exit(False);
  { a non-strict function's undefined or null this is the global object (OrdinaryCallBindThis) }
  if not T^.IsStrict and not T^.IsArrow and ((This = VUndefined) or (This = VNull)) and not MultiRealm then
    This := GlobalObj;
  if MultiRealm or (T^.RestReg >= 0) or (T^.ArgsReg >= 0) or
     (not T^.IsStrict and not T^.IsArrow and not IsObject(This)) then
    Exit(PushBytecodeFrameFull(FObj, This, Args, Argc, RetIdx, Kind, NewTarget));
  Base := (Args - VStack) - 1;
  if StackOver(Base + T^.MaxRegs) or FramesFull then
    Exit(XFrameOverflow);
  R := @VStack[Base];
  R[0] := This;
  I := Min(Argc, T^.NumParams) + 1;
  if I < T^.MaxRegs then FillUndef(@R[I], T^.MaxRegs - I);
  if StackTop < Base + T^.MaxRegs then StackTop := Base + T^.MaxRegs;
  EnsureFrameSlot;
  Fr := FrameAt(FrameTop);
  Fr^.Closure := MkPtr(FObj);
  Fr^.NewTarget := NewTarget;
  Fr^.Tpl := T;
  Fr^.Base := Base;
  Fr^.PC := T^.EntryPC;
  Fr^.RetIdx := RetIdx;
  Fr^.Argc := Argc;
  Fr^.Kind := Kind;
  Inc(FrameTop);
  if ProfilingAny then ProfPush(False);
  Result := True;
end;

{ ---------------- proper tail calls (15.10, 10.4.1.1 PrepareForTailCall) ----------------
  The compiler sets bit 41 of an opCall or opCallV in tail position. Once the frames are TAIL_FLOOR deep (half a
  smaller --max-stack bound), such a call of a bytecode function replaces the calling frame instead of pushing on
  it: the frames a tail-call chain leaves stay bounded, while shallow calls keep their frames (and the stack traces
  that name them) and compiled code keeps its own calls. }
const
  TAIL_FLOOR = 1024;

function TailFloorNow: Integer; inline;
begin
  if FrameLimitBase - 3 < 2 * TAIL_FLOOR then Result := (FrameLimitBase - 3) div 2 else Result := TAIL_FLOOR;
end;

{ whether a tail call of F may take the calling frame's place: a bytecode function, not a class constructor (which
  throws), not a generator or an async function (their calls return at once), in the running realm }
function XTailCallOk(F: TValue): Boolean;
var O: PObj; T: PFuncTemplate;
begin
  Result := False;
  if not IsObject(F) then Exit;
  O := ObjOf(F);
  if (O^.OKind <> okFunction) or ((O^.OFlags and 1) <> 0) then Exit;
  T := PFuncTemplate(O^.Native);
  if T^.IsAsync or T^.IsGenerator then Exit;
  if MultiRealm and (FnRealm(O) <> CurRealm) then Exit;
  Result := True;
end;

{ frame Fr's tail call (opCall A, Argc arguments, its this already in R[A + 1]) of the function in R[A]: Fr closes
  its upvalues and gives up its place, and the callee's frame is pushed where Fr's was, with Fr's return index and
  kind, its this and arguments moved down to Fr's base. False: a throw pending, with Fr gone when the push failed }
function XTailCall(Fr: PFrame; A, Argc: Integer): Boolean; noinline;
var Base, RetIdx: Integer; Kind: Byte; FV: TValue; T: PFuncTemplate;
begin
  Base := Fr^.Base;
  T := PFuncTemplate(ObjOf(VStack[Base + A])^.Native);
  { a lazy callee is compiled while this frame still holds it (a collection in its compile moves it) }
  if (T^.Lazy <> nil) and not CallLazyCompileHook(T) then Exit(False);
  FV := VStack[Base + A];
  CloseUpvals(Base);
  while (HandlerTop > 0) and (Handlers[HandlerTop - 1].Frame >= FrameTop - 1) do Dec(HandlerTop);
  RetIdx := Fr^.RetIdx;
  Kind := Fr^.Kind;
  Move(VStack[Base + A + 1], VStack[Base], (Argc + 1) * SizeOf(TValue));
  Dec(FrameTop);
  { (nothing collects before the push takes the function: PushBytecodeFrameFull roots it before it allocates) }
  StackTop := Base + 1 + Argc;
  Result := PushBytecodeFrame(ObjOf(FV), VStack[Base], @VStack[Base + 1], Argc, RetIdx, Kind, VUndefined);
end;

{ whether the frames are past the tail-call floor: the interpreter loops' test, out of line. Inline in FastLoop, the
  two threadvar reads (calls to FPC_THREADVAR_RELOCATE on x86_64-darwin, where FPC 3.3.1+7 has no native TLS) made
  that build fail 12 test files with a TypeError before their tests ran, though the test itself compiled right and
  never fired; out of line, or with no threadvar read there, they pass (the cause in the rest of FastLoop's code is
  not found) }
function XTailDeep: Boolean; noinline;
begin
  Result := FrameTop > TailFloorNow;
end;

{ ---------------- the interpreter ---------------- }

function ICGetEntry(E: PICEntry; O: PObj; var Res: TValue): Boolean;
var P: PObj; D: Integer;
begin
  if E^.Acc <> 0 then Exit(False);   { an accessor: the miss path calls the getter }
  P := O;
  for D := 0 to E^.Depth - 1 do
  begin
    { a dictionary on the way may have gained the key since }
    if ((E^.VerMask shr D) and 1 <> 0) and (P^.Shape^.Version <> E^.Vers[D]) then Exit(False);
    P := ObjOf(P^.Shape^.Proto);
    if P^.Shape <> E^.Holder[D] then begin {$IFDEF GOCCIA_ICSTATS}Inc(ICMissDepthFail);{$ENDIF} Exit(False); end;
  end;
  Res := GetSlot(P, E^.Slot);
  Result := True;
end;

{ the megamorphic get cache: a site whose four entries are full (more receiver shapes than it holds) looks its
  receiver's shape and key up here before the miss walk, and the walk's cacheable results go in. An entry is
  the one the walk would add to the site, checked the same way (ICGetEntry), so it is right wherever the
  site's own entry would be: shapes and atoms live until HeapDone, and a dictionary that changes in place
  either bumps its version (checked) or takes a new shape }
const
  MEGA_BITS = 12;
type
  TMegaEntry = record
    Key: PStr;
    E: TICEntry;
  end;
  PMegaEntry = ^TMegaEntry;

procedure JitForgetRetiredShapes; forward;
{ a double stored through store cache IC (Goccia.Opt.inc: the optimizing tier then reads that property as a double) }
procedure JitNoteDblStore(IC: PPropIC); forward;

{ Goccia.Core's GCShapeSweepHook: the templates' caches, the compiled code's, then the megamorphic cache's entries that
  name a retired shape }
procedure ForgetRetiredShapesVM;
var I, D: Integer; E: PMegaEntry; Stale: Boolean;
begin
  ForgetRetiredShapes;
  JitForgetRetiredShapes;
  for I := 0 to 1 do
    if (MapSetIterShapes[I] <> nil) and ShapeRetired(MapSetIterShapes[I]) then MapSetIterShapes[I] := nil;
  if (INShape <> nil) and ShapeRetired(INShape) then INShape := nil;
  if MegaICTab = nil then Exit;
  for I := 0 to (1 shl MEGA_BITS) - 1 do
  begin
    E := @PMegaEntry(MegaICTab)[I];
    Stale := (E^.E.Shape <> nil) and ShapeRetired(E^.E.Shape);
    { the holders up to Depth (past it, what the stack held where the entry was built) }
    for D := 0 to Min(E^.E.Depth, IC_MAX_DEPTH) - 1 do
      Stale := Stale or ((E^.E.Holder[D] <> nil) and ShapeRetired(E^.E.Holder[D]));
    if Stale then FillChar(E^, SizeOf(TMegaEntry), 0);
  end;
end;

function MegaSlot(Sh: PShape; Key: PStr): PMegaEntry; inline;
begin
  Result := @PMegaEntry(MegaICTab)[((PtrUInt(Sh) shr 4) xor (PtrUInt(Key) shr 3) xor (PtrUInt(Key) shr 15)) and
    ((1 shl MEGA_BITS) - 1)];
end;

{ ICGetEntry for a megamorphic entry: Slot -1 is a key absent from the whole chain (the last shape's prototype
  is null), its value undefined }
function MegaGet(E: PICEntry; O: PObj; var Res: TValue): Boolean;
var P: PObj; D: Integer;
begin
  P := O;
  for D := 0 to E^.Depth - 1 do
  begin
    if ((E^.VerMask shr D) and 1 <> 0) and (P^.Shape^.Version <> E^.Vers[D]) then Exit(False);
    P := ObjOf(P^.Shape^.Proto);
    if P^.Shape <> E^.Holder[D] then Exit(False);
  end;
  if E^.Slot < 0 then Res := VUndefined else Res := GetSlot(P, E^.Slot);
  Result := True;
end;

procedure MegaPut(Key: PStr; const E: TICEntry);
var M: PMegaEntry;
begin
  if MegaICTab = nil then MegaICTab := AllocMem(SizeOf(TMegaEntry) shl MEGA_BITS);
  M := MegaSlot(E.Shape, Key);
  M^.Key := Key;
  M^.E := E;
end;

{ the IC's other entries (out of line: the dispatch loop stays small) }
function ICGetOther(IC: PPropIC; O: PObj; var Res: TValue): Boolean;
var I: Integer;
begin
  for I := 1 to IC^.PolyCount - 1 do
    if (IC^.More^[I].Shape = O^.Shape) and (IC^.More^[I].Kind = O^.OKind) then
      begin {$IFDEF GOCCIA_ICSTATS}Inc(ICHitOther);{$ENDIF} Exit(ICGetEntry(@IC^.More^[I], O, Res)); end;
  Result := False;
end;

{ a property get through the IC's entries: the receiver's shape and kind pick the entry }
function ICGet(IC: PPropIC; O: PObj; var Res: TValue): Boolean; inline;
begin
  if (IC^.Poly0.Shape = O^.Shape) and (IC^.Poly0.Kind = O^.OKind) and (IC^.Poly0.Acc = 0) then
  begin
    {$IFDEF GOCCIA_ICSTATS}Inc(ICHit0);{$ENDIF}
    case IC^.Poly0.Depth of
      0:
        begin
          Res := GetSlot(O, IC^.Poly0.Slot);
          Exit(True);
        end;
      1:
        { a method on the prototype: the common case, inline }
        if (IC^.Poly0.VerMask = 0) and (ObjOf(O^.Shape^.Proto)^.Shape = IC^.Poly0.Holder[0]) then
        begin
          Res := GetSlot(ObjOf(O^.Shape^.Proto), IC^.Poly0.Slot);
          Exit(True);
        end;
    end;
    Exit(ICGetEntry(@IC^.Poly0, O, Res));
  end;
  Result := (IC^.PolyCount > 1) and ICGetOther(IC, O, Res);
end;

{ ES2026 §9.1.1.4.1 HasBinding(N), §10.1.7.1 OrdinaryHasProperty(O, P): same walk as HasPropertyV starting at
  O's prototype, so proxies, module namespaces, typed arrays, elements and computed own properties are seen.
  With Observable (see HasPropertyTracked) a caller asks HasProperty once more, as the standard does; without it the
  second answer is the first one }
function InheritedHasV(O: PObj; Key: PStr; var Found, Observable: Boolean): Boolean;
begin
  Result := HasPropertyTracked(O^.Shape^.Proto, Key, Found, Observable);
end;

const
  { the kinds of object OwnVirtual can answer for }
  VirtualPropKinds = [okArray, okArguments, okFunction, okNative, okStringObj];

{ own properties the object model computes instead of storing: value and the spec's attributes }
function OwnVirtual(O: PObj; Key: PStr; var V: TValue; var Flags: Byte): Boolean;
begin
  Result := False;
  if not (O^.OKind in VirtualPropKinds) then Exit;
  if VirtualProp(O, Key, V) then
  begin
    if O^.OKind in [okFunction, okNative] then Flags := pfConfigurable
    else if O^.OKind = okArguments then Flags := pfWritable or pfConfigurable
    else if O^.OKind = okArray then Flags := pfWritable
    else Flags := 0;
    Exit(True);
  end;
  if (O^.OKind = okFunction) and (Key = AtomPrototype) and FunctionHasPrototype(O) then
  begin
    V := FunctionPrototypeOf(MkPtr(O));
    Flags := pfWritable;
    Result := not IsNullish(V);
  end;
end;

{ the first shape stays in entry 0 (checked inline); later ones take entries 1-3 in turn }
procedure ICAddEntry(IC: PPropIC; const E: TICEntry);
var N: Integer;
begin
  if IC^.PolyCount = 0 then
  begin
    IC^.Poly0 := E;
    IC^.PolyCount := 1;
    IC^.PolyNext := 1;
  end
  else
  begin
    N := IC^.PolyNext;
    if IC^.More = nil then IC^.More := AllocMem(SizeOf(TICEntryMore));
    IC^.More^[N] := E;
    if N >= IC^.PolyCount then IC^.PolyCount := N + 1;
    if N = 3 then IC^.PolyNext := 1 else IC^.PolyNext := N + 1;
  end;
end;

function ICHasShape(IC: PPropIC; O: PObj): Boolean;
var I: Integer;
begin
  for I := 1 to IC^.PolyCount - 1 do
    if (IC^.More^[I].Shape = O^.Shape) and (IC^.More^[I].Kind = O^.OKind) then Exit(True);
  Result := False;
end;

{ an IC accessor entry for O's shape whose holder still checks out: 1 its getter called (Res its result), 0 the
  getter threw, 2 no such entry }
{ ICAccGet's lookup: G the getter (undefined for none) of the accessor IC holds for O; False when it holds none
  that the shapes and versions still decide }
function ICAccGetter(IC: PPropIC; O: PObj; var G: TValue): Boolean;
var E: PICEntry; P: PObj; D, I: Integer;
begin
  Result := False;
  E := nil;
  if (IC^.Poly0.Shape = O^.Shape) and (IC^.Poly0.Kind = O^.OKind) then E := @IC^.Poly0
  else
    for I := 1 to IC^.PolyCount - 1 do
      if (IC^.More^[I].Shape = O^.Shape) and (IC^.More^[I].Kind = O^.OKind) then begin E := @IC^.More^[I]; Break; end;
  if (E = nil) or (E^.Acc = 0) then Exit;
  P := O;
  for D := 0 to E^.Depth - 1 do
  begin
    if ((E^.VerMask shr D) and 1 <> 0) and (P^.Shape^.Version <> E^.Vers[D]) then Exit;
    P := ObjOf(P^.Shape^.Proto);
    if P^.Shape <> E^.Holder[D] then Exit;
  end;
  G := PAccessor(PtrOf(GetSlot(P, E^.Slot)))^.Getter;
  Result := True;
end;

function ICAccGet(IC: PPropIC; O: PObj; Receiver: TValue; var Res: TValue): Integer;
var G: TValue;
begin
  Result := 2;
  if not ICAccGetter(IC, O, G) then Exit;
  if G = VUndefined then begin Res := VUndefined; Exit(1); end;
  AccessorGetKey := IC^.Key;
  if CallValue(G, Receiver, nil, 0, Res) then Result := 1 else Result := 0;
end;

{ an IC miss: GetFromObject's walk (same order: own shape, virtual property, elements, function prototype,
  then the prototype), and an entry for the IC when the value is a data property the shapes alone decide }
function ICGetMiss(IC: PPropIC; O: PObj; Receiver: TValue; var Res: TValue): Boolean;
var M: PMegaEntry; P: PObj; S, D, N: Integer; Flags: Byte; Acc: PAccessor; Pv, V: TValue; Idx: Int64; E: TICEntry; Cacheable: Boolean;
begin
  { an index-like key can hit virtual properties that depend on more than the shape (a String object's
    characters): never cached }
  {$IFDEF GOCCIA_ICSTATS}Inc(ICMissN);{$ENDIF}
  if MegaICTab <> nil then
  begin
    M := MegaSlot(O^.Shape, IC^.Key);
    if (M^.Key = IC^.Key) and (M^.E.Shape = O^.Shape) and (M^.E.Kind = O^.OKind) and (M^.E.Acc = 0) and
       MegaGet(@M^.E, O, Res) then
    begin
      { what the walk would add to the site (an absent key: nothing): runs of one shape hit it inline }
      if M^.E.Slot >= 0 then
      begin
        if (M^.E.Depth = 0) and (M^.E.Slot >= O^.InlineCap) then IC^.OvfSeen := 1;
        ICAddEntry(IC, M^.E);
      end;
      Exit(True);
    end;
  end;
  Cacheable := not IndexFromString(IC^.Key, Idx);
  {$IFDEF GOCCIA_ICSTATS}if not Cacheable then Inc(ICWhy[1]);{$ENDIF}
  { every field, the holders and versions past the walk's depth too: the entry is copied into the site and the
    megamorphic cache whole, so it carries no stack bytes (an engine image built twice is the same) }
  FillChar(E, SizeOf(E), 0);
  E.Shape := O^.Shape;
  E.Kind := O^.OKind;
  P := O;
  D := 0;
  while True do
  begin
    if P^.OKind = okProxy then begin {$IFDEF GOCCIA_ICSTATS}Inc(ICWhy[6]);{$ENDIF} Exit(ProxyGet(MkPtr(P), IC^.Key, Receiver, Res)); end;
    { a module namespace's exports are live bindings: never cached }
    if P^.OKind = okModuleNS then Exit(GetFromObject(P, IC^.Key, Receiver, Res));
    S := ShapeLookup(P^.Shape, IC^.Key);
    if S >= 0 then
    begin
      Flags := P^.Shape^.PFlags[S];
      V := GetSlot(P, S);
      if (Flags and pfAccessor) <> 0 then
      begin
        {$IFDEF GOCCIA_ICSTATS}Inc(ICWhy[3]);{$ENDIF}
        { an entry for the accessor, once (generic readers treat it as a miss and come back here): FastLoop calls a
          bytecode getter from it without this walk }
        if Cacheable and (IC^.Poly0.Shape <> O^.Shape) and not ICHasShape(IC, O) then
        begin
          E.Depth := D;
          E.Slot := S;
          E.Acc := 1;
          ICAddEntry(IC, E);
        end;
        Acc := PAccessor(PtrOf(V));
        if Acc^.Getter = VUndefined then begin Res := VUndefined; Exit(True); end;
        AccessorGetKey := IC^.Key;
        Exit(CallValue(Acc^.Getter, Receiver, nil, 0, Res));
      end;
      Res := V;
      if Cacheable then
      begin
        {$IFDEF GOCCIA_ICSTATS}Inc(ICMissFill);{$ENDIF}
        E.Depth := D;
        E.Slot := S;
        if (D = 0) and (S >= O^.InlineCap) then IC^.OvfSeen := 1;
        ICAddEntry(IC, E);
        MegaPut(IC^.Key, E);
      end;
      Exit(True);
    end;
    if VirtualProp(P, IC^.Key, Res) then begin {$IFDEF GOCCIA_ICSTATS}Inc(ICWhy[4]);{$ENDIF} Exit(True); end;
    if (P^.Elements <> nil) and IndexFromString(IC^.Key, Idx) then
    begin
      Cacheable := False;   { elements change without a shape change }
      if Idx < P^.Elements^.Len then
      begin
        Res := P^.Elements^.Data[Idx];
        if Res <> VHole then Exit(True);
      end;
    end;
    if (P^.OKind = okFunction) and (IC^.Key = AtomPrototype) then
    begin
      if FunctionHasPrototype(P) then
      begin
        {$IFDEF GOCCIA_ICSTATS}Inc(ICWhy[7]);{$ENDIF}
        Res := FunctionPrototypeOf(MkPtr(P));
        Exit(True);
      end;
      { a non-prototype callable (such as an arrow or async function) may share its shape and kind (okFunction) with an
        ordinary function whose prototype has not been materialized yet, so do not cache a walk past it }
      Cacheable := False;
    end;
    Pv := P^.Shape^.Proto;
    if not IsObject(Pv) then
    begin
      {$IFDEF GOCCIA_ICSTATS}Inc(ICWhy[2]);{$ENDIF}
      Res := VUndefined;
      { absent from the chain: each object past the receiver is the one its predecessor's shape names, so the
        shapes (and the dictionaries' versions) decide it again; the last object's version is not kept, so not
        past a dictionary }
      if Cacheable and not P^.Shape^.IsDict then
      begin
        E.Depth := D;
        E.Slot := -1;
        MegaPut(IC^.Key, E);
      end;
      Exit(True);
    end;
    if D >= IC_MAX_DEPTH then
    begin
      {$IFDEF GOCCIA_ICSTATS}if Cacheable then Inc(ICWhy[5]);{$ENDIF}
      Cacheable := False;
    end
    else if P^.Shape^.IsDict then
    begin
      { passing a dictionary: a key added to it later would shadow what is found below }
      E.VerMask := E.VerMask or (1 shl D);
      E.Vers[D] := P^.Shape^.Version;
    end;
    P := ObjOf(Pv);
    if D < IC_MAX_DEPTH then E.Holder[D] := P^.Shape;
    Inc(D);
  end;
end;

{ a keyed get O[Key] (Obj, a string key) through the megamorphic get cache: Done False leaves it to GetElemV
  (an index-like key, a typed array, a proxy, a module namespace, mapped arguments, a String object, whose
  string keys GetFromObject treats apart). Otherwise ICGetMiss's walk with a cache of its own, which is
  GetFromObject's for these, and fills the megamorphic cache }
function KeyedMegaGet(O: PObj; Obj: TValue; Key: PStr; var Res: TValue; var Done: Boolean): Boolean;
var M: PMegaEntry; IC: TPropIC; Idx: Int64; C: WideChar; P: PObj; Pv: TValue;
begin
  Done := False;
  Result := True;
  if O^.OKind in [okTypedArray, okProxy, okModuleNS, okArgumentsOrd, okStringObj] then Exit;
  { a key that may be a canonical numeric string ("-0", "NaN", "1.5") reads undefined at a typed array on the
    chain (10.4.5.4), which the walk does not know: such a chain is GetElemV's }
  if Key^.Len > 0 then
  begin
    C := StrChars(Key)[0];
    if (C = '-') or ((C >= '0') and (C <= '9')) or (C = 'I') or (C = 'N') then
    begin
      P := O;
      while True do
      begin
        if P^.OKind = okTypedArray then Exit;
        Pv := P^.Shape^.Proto;
        if not IsObject(Pv) then Break;
        P := ObjOf(Pv);
      end;
    end;
  end;
  if MegaICTab <> nil then
  begin
    M := MegaSlot(O^.Shape, Key);
    if (M^.Key = Key) and (M^.E.Shape = O^.Shape) and (M^.E.Kind = O^.OKind) and (M^.E.Acc = 0) and
       MegaGet(@M^.E, O, Res) then
    begin
      Done := True;
      Exit;
    end;
  end;
  if IndexFromString(Key, Idx) then Exit;
  FillChar(IC, SizeOf(IC), 0);
  IC.Key := Key;
  Done := True;
  Result := ICGetMiss(@IC, O, Obj, Res);
  if IC.More <> nil then FreeMem(IC.More);
end;

{ A property read on a string primitive: a cache of String.prototype's own data property, in the IC's receiver
  shape and slot (a get IC's own entries are Poly0 and More). Deleting or redefining one of the prototype's
  properties gives it a new shape; adding one keeps every key's slot. A string's own properties are its indices
  and length, which no other key names. }
procedure ICFillString(IC: PPropIC); noinline;
var P: PObj; S: Integer;
begin
  if IC^.Key = AtomLength then Exit;
  P := ObjOf(StringProto);
  S := ShapeLookup(P^.Shape, IC^.Key);
  if (S >= 0) and ((P^.Shape^.PFlags[S] and pfAccessor) = 0) then
  begin
    IC^.Shape := P^.Shape;
    IC^.Slot := S;
  end;
end;

procedure ICFillGet(IC: PPropIC; O: PObj);
var P: PObj; D, S: Integer; Pv: TValue;
begin
  IC^.Shape := nil;
  if O^.Shape^.IsDict then Exit;
  P := O;
  D := 0;
  while True do
  begin
    S := ShapeLookup(P^.Shape, IC^.Key);
    if S >= 0 then
    begin
      if (P^.Shape^.PFlags[S] and pfAccessor) <> 0 then Exit;
      IC^.Shape := O^.Shape;
      IC^.Depth := D;
      IC^.Slot := S;
      Exit;
    end;
    { a dictionary prototype changes in place, so a shadowing key added to it would go unseen }
    if (D > 0) and P^.Shape^.IsDict then begin IC^.Shape := nil; Exit; end;
    if P^.OKind in [okArray, okFunction, okNative, okStringObj, okArguments] then
      if (IC^.Key = AtomLength) or (IC^.Key = AtomName) or (IC^.Key = AtomPrototype) then Exit;
    Pv := P^.Shape^.Proto;
    if not IsObject(Pv) or (D >= 4) then Exit;
    P := ObjOf(Pv);
    IC^.Holder[D] := P^.Shape;
    Inc(D);
  end;
end;

{ out of AddNumbersSlow, as its managed temporaries would give every "a" + i an exception frame }
function AddBigIntsV(A, B: TValue; var Res: TValue): Boolean; noinline;
begin
  if not (IsBigInt(A) and IsBigInt(B)) then
    Exit(ThrowTypeError('Cannot mix BigInt and other types, use explicit conversions'));
  Res := BigToValue(ValueToBig(A).Add(ValueToBig(B)));
  Result := True;
end;

function AddNumbersSlow(A, B: TValue; var Res: TValue): Boolean;
var PA, PB, SA, SB: TValue; DA, DB: Double;
begin
  { a string and an integer: neither has a conversion a script can see }
  if IsString(A) and IsInt(B) then
  begin
    PushRoot(A);
    SB := IntToStrValue(IntOf(B));
    A := RootAt(TempTop - 1);
    PopRoots(1);
    Exit(ConcatStringsValue(StrOf(A), StrOf(SB), Res));
  end;
  PushRoot(B);
  if not ToPrimitiveHint(A, phDefault, PA) then begin PopRoots(1); Exit(False); end;
  PushRoot(PA);
  if not ToPrimitiveHint(RootAt(TempTop - 2), phDefault, PB) then begin PopRoots(2); Exit(False); end;
  PA := RootAt(TempTop - 1);
  PopRoots(2);
  if (IsBigInt(PA) or IsBigInt(PB)) and not (IsString(PA) or IsString(PB)) then
    Exit(AddBigIntsV(PA, PB, Res));
  if IsString(PA) or IsString(PB) then
  begin
    PushRoot(PB);
    if not ToStringV(PA, SA) then begin PopRoots(1); Exit(False); end;
    PushRoot(SA);
    if not ToStringV(RootAt(TempTop - 2), SB) then begin PopRoots(2); Exit(False); end;
    SA := RootAt(TempTop - 1);
    PopRoots(2);
    Exit(ConcatStringsValue(StrOf(SA), StrOf(SB), Res));
  end;
  { ToNumeric of each: a Symbol throws }
  if not ToNumberV(PA, DA) then Exit(False);
  if not ToNumberV(PB, DB) then Exit(False);
  Res := MkNumber(DA + DB);
  Result := True;
end;

{ TBigInteger's abort check: a limit is spent (the deadline, the instruction budget, the memory ceiling, a host's
  abort), so the operation can stop; BigArith then polls and aborts }
function BigAbortCheck: Boolean;
begin
  Result := InterruptPending;
end;

function BigTooLarge: Boolean;
begin
  Result := ThrowError('RangeError', 'Maximum BigInt size exceeded');
end;

{ X shifted left by Count bits (right when Left is False), Count any BigInt: a negative count shifts the other way
  (6.1.6.2.9 BigInt::leftShift, 6.1.6.2.10 BigInt::signedRightShift). A count past MAX_BIGINT_BITS shifts every bit
  out to the right (0, or -1 for a negative X) and to the left makes a BigInt too large, without a count that only
  fits in Int64 truncated to the 32 bits TBigInteger's shifts take }
function BigShift(const X, Count: TBigInteger; Left: Boolean; var Z: TBigInteger): Boolean;
var N: Int64;
begin
  Result := True;
  if Count.IsNegative then Left := not Left;
  if X.IsZero or Count.IsZero then begin Z := X; Exit; end;
  if Count.BitLength > 40 then N := Int64(MAX_BIGINT_BITS) + 1 else N := Abs(Count.ToInt64);
  if Left then
  begin
    if Int64(X.BitLength) + N > MAX_BIGINT_BITS then Exit(BigTooLarge);
    Z := X.ShiftLeft(Integer(N));
  end
  else if N >= X.BitLength then
  begin
    if X.IsNegative then Z := TBigInteger.NegativeOne else Z := TBigInteger.Zero;
  end
  else
    Z := X.ShiftRight(Integer(N));
end;

{ 6.1.6.2.3 BigInt::exponentiate of a non-negative exponent: a base of 0, 1 or -1 has its answer at once, any other
  base past MAX_BIGINT_BITS bits of result is too large }
function BigPower(const X, Y: TBigInteger; var Z: TBigInteger): Boolean;
var M: TBigInteger;
begin
  Result := True;
  if Y.IsZero then begin Z := TBigInteger.One; Exit; end;
  if X.IsZero or X.IsOne then begin Z := X; Exit; end;
  if X.IsMinusOne then
  begin
    if Y.GetBit(0) then Z := X else Z := TBigInteger.One;
    Exit;
  end;
  { |X| >= 2: the result has at least (X.BitLength - 1) * Y + 1 bits }
  if (Y.BitLength > 31) or ((Int64(X.BitLength) - 1) * Y.ToInt64 + 1 > MAX_BIGINT_BITS) then Exit(BigTooLarge);
  M := X.AbsValue;
  if M.Subtract(TBigInteger.One).BitwiseAnd(M).IsZero then
  begin
    { a power of two, 2^k: the result is 2^(k * Y), a shift, where repeated squaring takes time quadratic in it }
    Z := TBigInteger.One.ShiftLeft(Integer((Int64(X.BitLength) - 1) * Y.ToInt64));
    if X.IsNegative and Y.GetBit(0) then Z := Z.Negate;
    Exit;
  end;
  Z := X.Power(Y);
  if Z.BitLength > MAX_BIGINT_BITS then Exit(BigTooLarge);
end;

{ The BigInt arithmetic of 6.1.6.2. Multiplication, division and exponentiation take time that grows faster than
  their operands, so TBigInteger asks the engine's limits as they go (BigAbortCheck): a run past its deadline stops
  inside one, and its unfinished result is never stored }
function BigArith(Op: TOp; A, B: TValue; var Res: TValue): Boolean;
var X, Y, Z: TBigInteger;
begin
  if not (IsBigInt(A) and IsBigInt(B)) then Exit(ThrowTypeError('Cannot mix BigInt and other types, use explicit conversions'));
  X := ValueToBig(A); Y := ValueToBig(B);
  case Op of
    opSub: Z := X.Subtract(Y);
    opMul:
      begin
        { the product has at least X.BitLength + Y.BitLength - 1 bits }
        if not X.IsZero and not Y.IsZero and (Int64(X.BitLength) + Y.BitLength - 1 > MAX_BIGINT_BITS) then
          Exit(BigTooLarge);
        Z := X.Multiply(Y);
      end;
    opDiv: begin if Y.IsZero then Exit(ThrowError('RangeError', 'Division by zero')); Z := X.Divide(Y); end;
    opMod: begin if Y.IsZero then Exit(ThrowError('RangeError', 'Division by zero')); Z := X.Modulo(Y); end;
    opPow:
      begin
        { 6.1.6.2.3 BigInt::exponentiate: a negative exponent is a RangeError }
        if Y.IsNegative then Exit(ThrowError('RangeError', 'Exponent must be non-negative'));
        if not BigPower(X, Y, Z) then Exit(False);
      end;
    opBitAnd: Z := X.BitwiseAnd(Y);
    opBitOr: Z := X.BitwiseOr(Y);
    opBitXor: Z := X.BitwiseXor(Y);
    opShl: if not BigShift(X, Y, True, Z) then Exit(False);
    opShr: if not BigShift(X, Y, False, Z) then Exit(False);
  else
    Exit(ThrowTypeError('BigInts have no unsigned right shift, use >> instead'));
  end;
  if not PollInterrupt then Exit(False);
  Res := BigToValue(Z);
  Result := True;
end;

{ 7.1.3 ToNumeric: a BigInt stays one, anything else becomes a Number }
function ToNumericV(V: TValue; var Res: TValue): Boolean;
var D: Double;
begin
  if IsNumber(V) or IsBigInt(V) then begin Res := V; Exit(True); end;
  if IsObject(V) then
  begin
    if not ToPrimitiveHint(V, phNumber, V) then Exit(False);
    if IsBigInt(V) then begin Res := V; Exit(True); end;
  end;
  if not ToNumberV(V, D) then Exit(False);
  Res := MkNumber(D);
  Result := True;
end;

function ArithSlow(Op: TOp; A, B: TValue; var Res: TValue): Boolean;
var DA, DB, R: Double; IA, IB: Int32;
begin
  { 13.15.3 ApplyStringOrNumericBinaryOperator: ToNumeric of both operands, left first; mixed types throw }
  if not (IsNumber(A) and IsNumber(B)) then
  begin
    PushRoot(B);
    if not ToNumericV(A, A) then begin PopRoots(1); Exit(False); end;
    B := RootAt(TempTop - 1);
    PushRoot(A);
    if not ToNumericV(B, B) then begin PopRoots(2); Exit(False); end;
    A := RootAt(TempTop - 1);
    PopRoots(2);
    if IsBigInt(A) or IsBigInt(B) then Exit(BigArith(Op, A, B, Res));
  end;
  DA := NumOf(A);
  DB := NumOf(B);
  case Op of
    opSub: R := DA - DB;
    opMul: R := DA * DB;
    opDiv: R := DA / DB;
    opMod: R := NumberRemainder(DA, DB);
    opPow: R := NumberExponentiation(DA, DB);
  else
    begin
      IA := Int32(DoubleToUint32Mod(DA));
      IB := Int32(DoubleToUint32Mod(DB));
      case Op of
        opBitAnd: Res := MkInt(IA and IB);
        opBitOr: Res := MkInt(IA or IB);
        opBitXor: Res := MkInt(IA xor IB);
        opShl: Res := MkInt(Int32(UInt32(IA) shl (IB and 31)));
        opShr: Res := MkInt(SarLongint(IA, IB and 31));
        opUShr: Res := MkNumber(UInt32(IA) shr (IB and 31));
      end;
      Exit(True);
    end;
  end;
  Res := MkNumber(R);
  Result := True;
end;

function CompareSlow(A, B: TValue; var Res: Integer): Boolean;   { -1 less, 0 equal, 1 greater, 2 undefined (NaN) }
var PA, PB, V: TValue; DA, DB: Double; C: Integer;
begin
  PushRoot(B);
  if not ToPrimitiveV(A, False, PA) then begin PopRoots(1); Exit(False); end;
  PushRoot(PA);
  if not ToPrimitiveV(RootAt(TempTop - 2), False, PB) then begin PopRoots(2); Exit(False); end;
  PA := RootAt(TempTop - 1);
  PopRoots(2);
  { 7.2.12 IsLessThan: a BigInt against a String goes through StringToBigInt (undefined when that fails), against
    anything else through ToNumeric (a Symbol throws) and an exact comparison }
  if IsBigInt(PA) or IsBigInt(PB) then
  begin
    if IsBigInt(PA) and IsBigInt(PB) then C := BigCompare(PA, PB)
    else if IsString(PA) or IsString(PB) then
    begin
      PushRoot(PA); PushRoot(PB);
      if IsString(PA) then
      begin
        if not StringToBigIntV(StrOf(PA), V) then
        begin
          PopRoots(2);
          Res := 2;
          if Interrupt <> 0 then Exit(PollDeadlineLimits);
          Exit(True);
        end;
        C := BigCompare(V, RootAt(TempTop - 1));
      end
      else
      begin
        if not StringToBigIntV(StrOf(PB), V) then
        begin
          PopRoots(2);
          Res := 2;
          if Interrupt <> 0 then Exit(PollDeadlineLimits);
          Exit(True);
        end;
        C := BigCompare(RootAt(TempTop - 2), V);
      end;
      PopRoots(2);
    end
    else if IsBigInt(PA) then
    begin
      if not ToNumberV(PB, DB) then Exit(False);
      C := BigCmpNum(PA, DB);
    end
    else
    begin
      if not ToNumberV(PA, DA) then Exit(False);
      C := BigCmpNum(PB, DA);
      if C <> 2 then C := -C;
    end;
    if C = 2 then Res := 2
    else if C < 0 then Res := -1 else if C > 0 then Res := 1 else Res := 0;
    Exit(True);
  end;
  if IsString(PA) and IsString(PB) then
  begin
    if not TryStrCompare(StrOf(PA), StrOf(PB), C) then Exit(PollDeadlineLimits);
    if C < 0 then Res := -1 else if C > 0 then Res := 1 else Res := 0;
    Exit(True);
  end;
  if not ToNumberV(PA, DA) then Exit(False);
  if not ToNumberV(PB, DB) then Exit(False);
  if IsNaN(DA) or IsNaN(DB) then Res := 2
  else if DA < DB then Res := -1 else if DA > DB then Res := 1 else Res := 0;
  Result := True;
end;

type
  PTypeofAtoms = ^TTypeofAtoms;
  TTypeofAtoms = record Undef, Obj, Bool, Num, Str, Sym, Big, Fn: PStr; end;

threadvar
  TypeofAtoms: PTypeofAtoms;   { on the heap: the TLS miscompile avoids loads through a threadvar record }

function TypeofAtomsInit: PTypeofAtoms; noinline;
begin
  New(Result);
  Result^.Undef := AtomOf('undefined'); Result^.Obj := AtomOf('object'); Result^.Bool := AtomOf('boolean');
  Result^.Num := AtomOf('number'); Result^.Str := AtomOf('string'); Result^.Sym := AtomOf('symbol');
  Result^.Big := AtomOf('bigint'); Result^.Fn := AtomOf('function');
  TypeofAtoms := Result;
end;

{ 13.5.3 typeof: the result string's atom, made once }
function TypeofValue(V: TValue): TValue;
var A: PTypeofAtoms;
begin
  A := TypeofAtoms;
  if A = nil then A := TypeofAtomsInit;
  if IsNumber(V) then Exit(MkPtr(A^.Num));
  case V of
    VUndefined, VHole: Exit(MkPtr(A^.Undef));
    VNull: Exit(MkPtr(A^.Obj));
    VTrue, VFalse: Exit(MkPtr(A^.Bool));
  end;
  case PCell(PtrOf(V))^.Kind of
    ckString: Result := MkPtr(A^.Str);
    ckSymbol: Result := MkPtr(A^.Sym);
    9: Result := MkPtr(A^.Big);
    ckObject:
      if (PCell(PtrOf(V))^.Flags and cfEmulatesUndefined) <> 0 then Result := MkPtr(A^.Undef)
      else if IsCallable(V) then Result := MkPtr(A^.Fn) else Result := MkPtr(A^.Obj);
  else Result := MkPtr(A^.Undef);
  end;
end;

{ appends the elements of the array Src, which nothing iterates but the intact intrinsics, to the array Arr: the room
  for all of them is reserved and made once (#3655), then each run of values is copied in pieces, an instruction unit
  for each value once its piece has shown how many there are, and one for a hole before it is read. A hole, or an index
  a getter left past the elements (a sparse array), reads as the iterator's Get would, through the prototype chain, and
  that getter can change Src, so its elements are looked at again after it }
function SpreadArray(Arr, Src: TValue): Boolean;
const
  PIECE_VALUES = 1024;   { copied between two looks at the run's limits }
var E, D: PValueArray; A: PObj; V: TValue; I, Left: Int64; N, K: Integer;
begin
  PushRoot(Arr); PushRoot(Src);
  I := 0;
  Result := False;
  while True do
  begin
    A := ObjOf(RootAt(TempTop - 1));
    if (A^.Elements = nil) or (I >= ArrayLength(A)) then Break;
    Left := Int64(A^.Elements^.Len) - I;
    N := 1;
    if Left > 0 then
    begin
      A := ObjOf(RootAt(TempTop - 2));
      if (Int64(A^.Elements^.Len) + Left > Int64(A^.Elements^.Cap)) and
         not EnsureElementsCapChecked(A, Integer(A^.Elements^.Len) + Integer(Left)) then begin PopRoots(2); Exit; end;
      N := Min(Left, PIECE_VALUES);
    end;
    K := 0;
    if Left > 0 then
    begin
      E := ObjOf(RootAt(TempTop - 1))^.Elements;
      D := ObjOf(RootAt(TempTop - 2))^.Elements;
      while K < N do
      begin
        V := E^.Data[I + K];
        if V = VHole then Break;
        D^.Data[Integer(D^.Len) + K] := V;
        Inc(K);
      end;
      Inc(D^.Len, K);
      Inc(I, K);
      { (the values are not looked at one by one: an old array is scanned once at the next minor collection) }
      if (D^.Hdr.Flags and (cfOld or cfRemembered)) = cfOld then Remember(@D^.Hdr);
    end;
    { charged after the copy: a getter at the hole can shorten Src, and then nothing past the hole is read }
    if not PollInstructionUnits(K + Ord(K < N)) then begin PopRoots(2); Exit; end;
    if K = N then Continue;
    if not GetElemV(RootAt(TempTop - 1), MkNumber(I), V) or not ArrayPushChecked(ObjOf(RootAt(TempTop - 2)), V) then
    begin
      PopRoots(2);
      Exit;
    end;
    Inc(I);
  end;
  PopRoots(2);
  Result := True;
end;

function SpreadIntoArray(Arr, Src: TValue): Boolean;
var It, V: TValue; Done: Boolean; I, N: Integer; E, D: PValueArray;
begin
  { an array iterated by the intact intrinsics, with all its indices as elements: read them directly }
  if IsObject(Src) and (ObjOf(Src)^.OKind = okArray) and (ObjOf(Src)^.Shape^.Proto = ArrayProto) and
     ((ObjOf(Src)^.OFlags and 64) = 0) and (ShapeLookup(ObjOf(Src)^.Shape, SymKey(SymIterator)) < 0) and
     ArrayIterationIntact then
  begin
    { a few values that the array has room for, with no limit to look at: nothing here can collect }
    E := ObjOf(Src)^.Elements;
    if E = nil then Exit(True);
    N := Integer(E^.Len);
    D := ObjOf(Arr)^.Elements;
    if (N > 8) or (N > Integer(D^.Cap) - Integer(D^.Len)) or InstrCounted then Exit(SpreadArray(Arr, Src));
    if Interrupt <> 0 then Exit(SpreadArray(Arr, Src));
    I := 0;
    while I < N do
    begin
      V := E^.Data[I];
      if V = VHole then Exit(SpreadArray(Arr, Src));   { (nothing is counted yet: it starts again) }
      D^.Data[Integer(D^.Len) + I] := V;
      Inc(I);
    end;
    Inc(D^.Len, N);
    if (D^.Hdr.Flags and (cfOld or cfRemembered)) = cfOld then Remember(@D^.Hdr);
    Exit(True);
  end;
  { a string iterated by the intact intrinsics: its code points pushed directly }
  if IsString(Src) and StringIterationIntact then
  begin
    PushRoot(Arr); PushRoot(Src);
    { a short string's room is made once }
    N := StrOf(Src)^.Len;
    if (N <= SMALL_ELEMENTS) and not EnsureElementsCapChecked(ObjOf(Arr), Integer(ObjOf(Arr)^.Elements^.Len) + N) then
    begin
      PopRoots(2);
      Exit(False);
    end;
    I := 0;
    while I < StrOf(RootAt(TempTop - 1))^.Len do
    begin
      N := 1;
      if (Ord(StrChars(StrOf(RootAt(TempTop - 1)))[I]) >= $D800) and (Ord(StrChars(StrOf(RootAt(TempTop - 1)))[I]) <= $DBFF) and
         (I + 1 < StrOf(RootAt(TempTop - 1))^.Len) and (Ord(StrChars(StrOf(RootAt(TempTop - 1)))[I + 1]) >= $DC00) and
         (Ord(StrChars(StrOf(RootAt(TempTop - 1)))[I + 1]) <= $DFFF) then N := 2;
      if not PollInterrupt then begin PopRoots(2); Exit(False); end;
      V := ShortSubString(StrOf(RootAt(TempTop - 1)), I, N);
      if not ArrayPushChecked(ObjOf(RootAt(TempTop - 2)), V) then begin PopRoots(2); Exit(False); end;
      Inc(I, N);
    end;
    PopRoots(2);
    Exit(True);
  end;
  { 13.2.4.1 ArrayAccumulation: GetIterator's record keeps the next method read once (7.4.2) }
  PushRoot(Arr);
  if not GetIteratorRec(Src, It, V) then begin PopRoots(1); Exit(False); end;
  PushRoot(It); PushRoot(V);
  while True do
  begin
    if not PollInterrupt then begin PopRoots(3); Exit(False); end;
    if not IteratorStepRec(RootAt(TempTop - 2), RootAt(TempTop - 1), V, Done) then begin PopRoots(3); Exit(False); end;
    if Done then Break;
    if not ArrayPushChecked(ObjOf(RootAt(TempTop - 3)), V) then begin PopRoots(3); Exit(False); end;
  end;
  PopRoots(3);
  Result := True;
end;

function CopyDataProps(Target, Src: TValue): Boolean;
var Keys, V: TValue; I, N: Integer; K: PStr; S: PShape;
begin
  if IsNullish(Src) then Exit(True);
  if not IsObject(Src) then
  begin
    { ToObject: only a String object has own enumerable properties }
    if IsString(Src) and (StrOf(Src)^.Len > 0) then Exit(CopyDataPropsHook(Target, Src));
    Exit(True);
  end;
  if not (ObjOf(Src)^.OKind in [okPlain, okArray, okFunction]) then Exit(CopyDataPropsHook(Target, Src));
  S := ObjOf(Src)^.Shape;
  for I := 0 to S^.Count - 1 do
    if (S^.Keys[I]^.Hdr.Extra and kfSymbol) <> 0 then Exit(CopyDataPropsHook(Target, Src));
  PushRoot(Target); PushRoot(Src);
  if not OwnKeys(ObjOf(Src), True, Keys) then begin PopRoots(2); Exit(False); end;
  PushRoot(Keys);
  N := ArrayLen(ObjOf(Keys));
  for I := 0 to N - 1 do
  begin
    if not PollInterrupt then begin PopRoots(3); Exit(False); end;
    K := Atomize(StrOf(ObjOf(RootAt(TempTop - 1))^.Elements^.Data[I]));
    if not GetV(RootAt(TempTop - 2), K, V) then begin PopRoots(3); Exit(False); end;
    if not DefineOwnChecked(RootAt(TempTop - 3), K, V, pfDefault) then begin PopRoots(3); Exit(False); end;
  end;
  PopRoots(3);
  Result := True;
end;

{ an own property of an ordinary object }
function ForInOwnHas(O: PObj; Key: PStr): Boolean;
var Idx: Int64;
begin
  if (O^.OKind = okTypedArray) and IndexFromString(Key, Idx) then Exit(Idx < TALength(O));
  if (O^.Elements <> nil) and IndexFromString(Key, Idx) and (Idx < O^.Elements^.Len) and (O^.Elements^.Data[Idx] <> VHole) then
    Exit(True);
  Result := (ShapeLookup(O^.Shape, Key) >= 0) or HasVirtualProp(O, Key);
end;

{ ForInKeys for a chain with a proxy on it: the chain is walked once, a proxy asked for its keys and then for its
  prototype. All of a proxy's own string keys are listed, enumerable or not: ForInVisit asks for each when its turn
  comes. Seen has the own keys of the objects walked so far, as they were then: a trap can change those objects, and
  a chain closed through a proxy comes back to them }
function ForInKeysProxy(V: TValue; var It, Obj: TValue): Boolean;
var P: TValue; Steps: Integer; IsProxy: Boolean;

  { the own string keys of the object on top of the roots, below it Seen and the result: those not in Seen go to the
    result (AList) or into Seen (AMark) }
  function TakeKeys(AEnumerable, AList, AMark: Boolean): Boolean;
  var K: TValue; I: Integer; Key: PStr;
  begin
    Result := False;
    if not OwnKeys(ObjOf(RootAt(TempTop - 1)), AEnumerable, K) then Exit;
    PushRoot(K);
    for I := 0 to ArrayLen(ObjOf(K)) - 1 do
    begin
      if not PollInterrupt then begin PopRoots(1); Exit; end;
      Key := Atomize(StrOf(ObjOf(RootAt(TempTop - 1))^.Elements^.Data[I]));
      if ForInOwnHas(ObjOf(RootAt(TempTop - 3)), Key) then Continue;
      if AList and not ArrayPushChecked(ObjOf(RootAt(TempTop - 4)),
        ObjOf(RootAt(TempTop - 1))^.Elements^.Data[I]) then begin PopRoots(1); Exit; end;
      if AMark and not DefineOwnChecked(RootAt(TempTop - 3), Key, VUndefined, pfDefault) then begin PopRoots(1); Exit; end;
    end;
    PopRoots(1);
    Result := True;
  end;

begin
  PushRoot(V);
  PushRoot(MkPtr(NewArray(0, 8)));
  PushRoot(MkPtr(NewObject(RootShapeFor(VNull), 0, okPlain)));
  P := RootAt(TempTop - 3);
  Steps := 0;
  { roots, from the top: P, Seen, the result, V }
  while IsObject(P) do
  begin
    PushRoot(P);
    if not PollInterrupt then begin PopRoots(4); Exit(False); end;
    IsProxy := ObjOf(RootAt(TempTop - 1))^.OKind = okProxy;
    if IsProxy then
    begin
      Inc(Steps);
      if Steps > MAX_PROXY_STEPS then
      begin
        PopRoots(4);
        Exit(ThrowError('RangeError', 'Maximum call stack size exceeded'));
      end;
      if not TakeKeys(False, True, True) or not GetProtoHook(RootAt(TempTop - 1), P) then
      begin PopRoots(4); Exit(False); end;
    end
    else
    begin
      { an ordinary object's keys that are not enumerable are only marked: they hide a later object's }
      if not TakeKeys(True, True, False) or not TakeKeys(False, False, True) then begin PopRoots(4); Exit(False); end;
      P := ObjOf(RootAt(TempTop - 1))^.Shape^.Proto;
    end;
    PopRoots(1);
  end;
  It := NewArrayIterator(RootAt(TempTop - 2), 0);
  Obj := RootAt(TempTop - 3);
  PopRoots(3);
  Result := True;
end;

{ 14.7.5.9 EnumerateObjectProperties: the enumerable string keys of V and its prototypes, each once, a prototype's
  key left out when an object before it has that key as an own property (enumerable or not). Obj: ToObject(V), for
  the loop's check that a key is still there when its turn comes }
function ForInKeys(V: TValue; var It, Obj: TValue): Boolean;
var A, K, P, Q: TValue; I, N, J, D: Integer; Key: PStr; Shadow: Boolean;
begin
  Obj := VUndefined;
  if not IsNullish(V) and not IsObject(V) and Assigned(ToObjectHook) then
    if not ToObjectHook(V, V) then Exit(False);
  if not IsObject(V) then
  begin
    A := MkPtr(NewArray(0, 0));
    It := NewArrayIterator(A, 0);
    Exit(True);
  end;
  if ObjOf(V)^.OKind = okProxy then Exit(ForInKeysProxy(V, It, Obj));
  PushRoot(V);
  if not OwnKeys(ObjOf(V), True, A) then begin PopRoots(1); Exit(False); end;
  PushRoot(A);
  { a namespace's [[GetOwnProperty]] reads each export: an uninitialized one is a ReferenceError }
  if ObjOf(RootAt(TempTop - 2))^.OKind = okModuleNS then
    for I := 0 to ArrayLen(ObjOf(RootAt(TempTop - 1))) - 1 do
      if not NSLookup(ObjOf(RootAt(TempTop - 2)), StrOf(ObjOf(RootAt(TempTop - 1))^.Elements^.Data[I]), True, K,
        Shadow) then begin PopRoots(2); Exit(False); end;
  P := ObjOf(RootAt(TempTop - 2))^.Shape^.Proto;
  D := 1;
  while IsObject(P) do
  begin
    if ObjOf(P)^.OKind = okProxy then
    begin
      { from the start again: no trap has run, and the walk so far has no effect a script can see }
      V := RootAt(TempTop - 2);
      PopRoots(2);
      Exit(ForInKeysProxy(V, It, Obj));
    end;
    PushRoot(P);
    if not OwnKeys(ObjOf(P), True, K) then begin PopRoots(3); Exit(False); end;
    N := ArrayLen(ObjOf(K));
    if N > 0 then
    begin
      PushRoot(K);
      for I := 0 to N - 1 do
      begin
        if not PollInterrupt then begin PopRoots(4); Exit(False); end;
        Key := Atomize(StrOf(ObjOf(RootAt(TempTop - 1))^.Elements^.Data[I]));
        Shadow := False;
        Q := RootAt(TempTop - 4);
        for J := 0 to D - 1 do
        begin
          if ForInOwnHas(ObjOf(Q), Key) then begin Shadow := True; Break; end;
          Q := ObjOf(Q)^.Shape^.Proto;
        end;
        if not Shadow and not ArrayPushChecked(ObjOf(RootAt(TempTop - 3)),
          ObjOf(RootAt(TempTop - 1))^.Elements^.Data[I]) then begin PopRoots(4); Exit(False); end;
      end;
      PopRoots(1);
    end;
    P := ObjOf(RootAt(TempTop - 1))^.Shape^.Proto;
    PopRoots(1);
    Inc(D);
  end;
  It := NewArrayIterator(RootAt(TempTop - 1), 0);
  Obj := RootAt(TempTop - 2);
  PopRoots(2);
  Result := True;
end;

{ ---------------- generators ---------------- }

threadvar
  GenNextNative: Pointer;

function GeneratorNextIsIntrinsic(Gen: TValue): Boolean;
var F: TValue;
begin
  Result := False;
  if ShapeLookup(ObjOf(Gen)^.Shape, AtomNext) >= 0 then Exit;
  if not GetFromObject(ObjOf(Gen), AtomNext, Gen, F) then begin Pending := VUndefined; Exit; end;
  Result := IsObject(F) and (ObjOf(F)^.OKind = okNative) and (ObjOf(F)^.Native = GenNextNative);
end;

{ the newest frame becomes a suspended generator: its registers move into the generator object }
function SuspendNewGenerator: TValue;
var Fr: PFrame; T: PFuncTemplate; State: PValueArray; G: PObj; I, NU: Integer; P: TValue;
begin
  Fr := FrameAt(FrameTop - 1);
  T := Fr^.Tpl;
  { the open upvalues of the frame: none, unless a mapped arguments object (10.4.4) opened its parameters' }
  if AsideCount > 0 then MergeUpvalsAside(Fr^.Base);
  NU := 0;
  while (OpenCount - 1 - NU >= 0) and (PUpval(PtrOf(OpenUpvals[OpenCount - 1 - NU]))^.StackIndex >= Fr^.Base) do Inc(NU);
  State := NewValueArray(T^.MaxRegs + 4 + NU * 2);
  State^.Len := T^.MaxRegs + 4 + NU * 2;
  Fr := FrameAt(FrameTop - 1);
  Move(VStack[Fr^.Base], State^.Data[0], T^.MaxRegs * SizeOf(TValue));
  State^.Data[T^.MaxRegs] := MkInt(-1);
  State^.Data[T^.MaxRegs + 1] := MkInt(T^.MaxRegs);
  State^.Data[T^.MaxRegs + 2] := MkInt(0);
  State^.Data[T^.MaxRegs + 3] := MkInt(NU);
  for I := 0 to NU - 1 do
  begin
    State^.Data[T^.MaxRegs + 4 + I * 2] := OpenUpvals[OpenCount - NU + I];
    State^.Data[T^.MaxRegs + 5 + I * 2] := MkInt(PUpval(PtrOf(OpenUpvals[OpenCount - NU + I]))^.StackIndex - Fr^.Base);
    State^.Data[PUpval(PtrOf(OpenUpvals[OpenCount - NU + I]))^.StackIndex - Fr^.Base] := VUndefined;   { (its upvalue has it) }
  end;
  if (NU > 0) and ((State^.Hdr.Flags and (cfOld or cfRemembered)) = cfOld) then Remember(@State^.Hdr);
  PushRoot(MkPtr(State));
  { 27.5.3.1 OrdinaryCreateFromConstructor(functionObject, "%GeneratorPrototype%"): the function's prototype
    property (a data property: generator functions' is not configurable) }
  P := FunctionPrototypeOf(FrameAt(FrameTop - 1)^.Closure);
  if not IsObject(P) then
    if T^.IsAsync then P := AsyncGeneratorProto else P := GeneratorProto;
  PushRoot(P);
  G := NewObject(RootShapeFor(RootAt(TempTop - 1)), 0, okGenerator);
  PopRoots(1);
  Fr := FrameAt(FrameTop - 1);
  G^.Aux1 := Fr^.Closure;
  G^.Aux2 := RootAt(TempTop - 1);
  G^.Pad := 0;
  SetKindFlags(G, 0);
  PopRoots(1);
  CloseUpvals(Fr^.Base);
  Dec(FrameTop);
  Result := MkPtr(G);
end;

{ a generator done: a sync one gives up the frame it kept, which nothing resumes again (an async generator's keeps
  its queue of requests) }
procedure GenDone(G: PObj); inline;
begin
  SetKindFlags(G, 3);
  if G^.OKind = okGenerator then G^.Aux2 := VUndefined;
end;

function ActivationNow: TActivation;
begin
  Result.Frames := FrameTop;
  Result.Handlers := HandlerTop;
  Result.Stack := StackTop;
  Result.Roots := TempTop;
  Result.Realm := CurRealm;
  Result.Nesting := {$IFDEF GOCCIA_HIDDEN_CALL_STACK}NativeDepth{$ELSE}0{$ENDIF};
end;

procedure UnwindActivation(const Kept: TActivation);
var Fr: PFrame;
begin
  while FrameTop > Kept.Frames do
  begin
    Fr := FrameAt(FrameTop - 1);
    CloseUpvals(Fr^.Base);
    { a generator's frame (GeneratorResume, for-of) }
    if Fr^.Kind in [3, 4] then GenDone(ObjOf(Fr^.NewTarget));
    Dec(FrameTop);
  end;
  if HandlerTop > Kept.Handlers then HandlerTop := Kept.Handlers;
  StackTop := Kept.Stack;
  InjectThrow := False;
  GenYielded := False;
  Pending := VUndefined;
  CurNewTarget := VUndefined;
  ConstructNT := VUndefined;
  if CurRealm <> Kept.Realm then SwitchRealm(Kept.Realm);
  if TempTop > Kept.Roots then PopRoots(TempTop - Kept.Roots);
  {$IFDEF GOCCIA_HIDDEN_CALL_STACK}
  NativeDepth := Kept.Nesting;
  {$ENDIF}
end;

{ the slot that the next call's frame takes }
procedure MarkCalls;
begin
  EnsureFrameSlot;
  FrameAt(FrameTop)^.Tpl := nil;
end;

function CallsSinceMark: Boolean;
begin
  Result := FrameAt(FrameTop)^.Tpl <> nil;
end;

{ Mode: 0 next, 1 throw, 2 return }
{$IFDEF GOCCIA_HIDDEN_CALL_STACK}
function GeneratorResumeNested(Gen: TValue; Arg: TValue; Mode: Integer; var Value: TValue; var Done: Boolean): Boolean; forward;

{ a host whose call stack the program cannot see (HostPlatform.inc): the nesting counted for the native stack
  guard (Goccia.Core NativeDepth) }
function GeneratorResume(Gen: TValue; Arg: TValue; Mode: Integer; var Value: TValue; var Done: Boolean): Boolean;
begin
  Inc(NativeDepth, NATIVE_DEPTH_ENTRY);
  Result := GeneratorResumeNested(Gen, Arg, Mode, Value, Done);
  Dec(NativeDepth, NATIVE_DEPTH_ENTRY);
end;

function GeneratorResumeNested(Gen: TValue; Arg: TValue; Mode: Integer; var Value: TValue; var Done: Boolean): Boolean;
{$ELSE}
function GeneratorResume(Gen: TValue; Arg: TValue; Mode: Integer; var Value: TValue; var Done: Boolean): Boolean;
{$ENDIF}
var G: PObj; State: PValueArray; T: PFuncTemplate; Base, I, NH, NU, J, ResumeReg, SavedTop, NLive: Integer; Fr: PFrame;
  U: PUpval;
  Res: TValue; Ok: Boolean;
begin
  if not IsObject(Gen) or not (ObjOf(Gen)^.OKind in [okGenerator, okAsyncGen]) then Exit(ThrowTypeError('next method called on incompatible receiver'));
  G := ObjOf(Gen);
  case KindFlags(G) of
    2: Exit(ThrowTypeError('Generator is already running'));
    3:
      begin
        Done := True;
        if Mode = 1 then begin Pending := Arg; Exit(False); end;
        if Mode = 2 then Value := Arg else Value := VUndefined;
        Exit(True);
      end;
  end;
  ResumeRefused := False;
  if (KindFlags(G) = 0) and (Mode <> 0) then
  begin
    GenDone(G);
    Done := True;
    if Mode = 1 then begin Pending := Arg; Exit(False); end;
    Value := Arg;
    Exit(True);
  end;
  { 27.5.3.4 GeneratorResumeAbrupt: a return at a yield outside every try (no handler saved with the suspension)
    and not in yield* leaves the body at once, nothing run: the generator completes with it, without the frame }
  if (Mode = 2) and (G^.OKind = okGenerator) and not ProfilingAny then
  begin
    T := PFuncTemplate(ObjOf(G^.Aux1)^.Native);
    State := PValueArray(PtrOf(G^.Aux2));
    if (IntOf(State^.Data[T^.MaxRegs + 2]) = 0) and (IntOf(State^.Data[T^.MaxRegs]) >= -1) then
    begin
      GenDone(G);
      Done := True;
      Value := Arg;
      Exit(True);
    end;
  end;
  { a next() at a suspension whose next instruction returns (the body's last yield), with no handler, no captured
    register and nothing counted per instruction: the generator completes with that value, without the frame }
  if (Mode = 0) and (G^.OKind = okGenerator) and not (ProfilingAny or CoverageOn or ProfileOn or InstrCounted) then
  begin
    T := PFuncTemplate(ObjOf(G^.Aux1)^.Native);
    State := PValueArray(PtrOf(G^.Aux2));
    if (IntOf(State^.Data[T^.MaxRegs + 2]) = 0) and (IntOf(State^.Data[T^.MaxRegs + 3]) = 0) and
       (IntOf(State^.Data[T^.MaxRegs]) >= -1) and (TOp(T^.Code[G^.Pad] and $FF) in [opRet, opRetUndef]) then
    begin
      if TOp(T^.Code[G^.Pad] and $FF) = opRetUndef then Value := VUndefined
      else
      begin
        J := Integer((T^.Code[G^.Pad] shr 8) and $FFFF);
        if J = IntOf(State^.Data[T^.MaxRegs]) then Value := Arg
        else if J < IntOf(State^.Data[T^.MaxRegs + 1]) then Value := State^.Data[J]
        else Value := VUndefined;
      end;
      GenDone(G);
      Done := True;
      Exit(True);
    end;
  end;
  { a resumption from native code (next, return, throw) nests the interpreter: refused at the re-entry floor with
    the generator left as it was }
  if ReentryTooDeep then
  begin
    ResumeRefused := True;
    Exit(False);
  end;
  T := PFuncTemplate(ObjOf(G^.Aux1)^.Native);
  State := PValueArray(PtrOf(G^.Aux2));
  SavedTop := StackTop;
  Base := StackTop;
  if StackOver(Base + T^.MaxRegs + 4) or FramesFull then
  begin
    ResumeRefused := True;
    Exit(XFrameOverflow);
  end;
  { the registers live at the suspension; the others read as a fresh frame's (and the collector, which scans
    the stack, sees no stale value in them) }
  NLive := IntOf(State^.Data[T^.MaxRegs + 1]);
  Move(State^.Data[0], VStack[Base], NLive * SizeOf(TValue));
  if NLive < T^.MaxRegs then FillQWord(VStack[Base + NLive], T^.MaxRegs - NLive, VUndefined);
  { the saved copy is stale while the frame runs (the next suspension writes it again): cleared, so what the
    running frame drops (a container a catch clause abandons, a binding set to null) is not kept alive by it }
  if NLive > 0 then FillQWord(State^.Data[0], NLive, VUndefined);
  ResumeReg := IntOf(State^.Data[T^.MaxRegs]);
  EnsureFrameSlot;
  Fr := FrameAt(FrameTop);
  Fr^.Closure := G^.Aux1;
  Fr^.NewTarget := Gen;
  Fr^.Tpl := T;
  Fr^.Base := Base;
  Fr^.PC := G^.Pad;
  Fr^.RetIdx := Base;
  Fr^.Argc := 0;
  Fr^.Kind := 3;
  Inc(FrameTop);
  if ProfilingAny then ProfPush(True);
  NH := IntOf(State^.Data[T^.MaxRegs + 2]);
  for I := 0 to NH - 1 do
  begin
    if HandlerTop >= Length(Handlers) then SetLength(Handlers, HandlerTop * 2 + 64);
    Handlers[HandlerTop].Frame := FrameTop - 1;
    Handlers[HandlerTop].PC := IntOf(State^.Data[T^.MaxRegs + 3 + I * 2]) and $0FFFFFFF;
    Handlers[HandlerTop].Kind := IntOf(State^.Data[T^.MaxRegs + 3 + I * 2]) shr 28;
    Handlers[HandlerTop].ExcIdx := Base + IntOf(State^.Data[T^.MaxRegs + 4 + I * 2]);
    Inc(HandlerTop);
  end;
  { reopen the frame's upvalues on the new registers; a closure may have changed a variable meanwhile: its cell
    has the current value }
  NU := IntOf(State^.Data[T^.MaxRegs + 3 + NH * 2]);
  { their room first: one that is open but in no list would stay open when the memory is refused }
  if OpenCount + NU > OpenCap then GrowOpenUpvals(NU);
  for I := 0 to NU - 1 do
  begin
    U := PUpval(PtrOf(State^.Data[T^.MaxRegs + 4 + NH * 2 + I * 2]));
    J := IntOf(State^.Data[T^.MaxRegs + 5 + NH * 2 + I * 2]);
    if U^.StackIndex < 0 then
    begin
      VStack[Base + J] := U^.Value;
      U^.Value := VUndefined;   { (stale from here on, and a collection would keep what it was) }
      U^.StackIndex := Base + J;
      OpenUpvals[OpenCount] := MkPtr(U);
      Inc(OpenCount);
    end;
  end;
  { the received value after the reopening: a captured register (y = yield x with y captured) takes it }
  if ResumeReg <= -2 then
  begin
    { suspended in yield*: the step op gets the received value and mode and runs again }
    VStack[Base - ResumeReg - 2] := Arg;
    VStack[Base - ResumeReg - 1] := MkInt(Mode);
    Mode := 0;
  end
  else if (ResumeReg >= 0) and (Mode = 0) then VStack[Base + ResumeReg] := Arg;
  if StackTop < Base + T^.MaxRegs then StackTop := Base + T^.MaxRegs;   { (never below the caller's registers: a collection scans them) }
  SetKindFlags(G, 2);
  if Mode = 1 then
  begin
    Pending := Arg;
    InjectThrow := True;
  end
  else if Mode = 2 then
  begin
    { 27.5.3.4 GeneratorResumeAbrupt: a return completion at the yield, through the finally blocks }
    PushRoot(Gen);
    Pending := NewRetComp(Arg);
    Gen := RootAt(TempTop - 1);
    PopRoots(1);
    InjectThrow := True;
  end;
  GenYielded := False;
  { the generator may move while it runs: read it back from a root afterwards }
  PushRoot(Gen);
  Ok := Execute(FrameTop - 1, Res);
  Gen := RootAt(TempTop - 1);
  PopRoots(1);
  StackTop := SavedTop;
  G := ObjOf(Gen);
  if not Ok then
  begin
    GenDone(G);
    if IsRetComp(Pending) then
    begin
      Value := ObjOf(Pending)^.Aux1;
      Pending := VUndefined;
      Done := True;
      GenYieldRaw := False;
      Exit(True);
    end;
    Exit(False);
  end;
  Value := Res;
  if GenYielded then
  begin
    GenYielded := False;
    Done := False;
  end
  else
  begin
    GenDone(G);
    Done := True;
  end;
  Result := True;
end;

{ ---- generators resumed by for-of inside Execute (frame Kind 4) ----
  A for-of step over a suspended generator whose next is the intrinsic one pushes the generator's frame above
  the consumer's instead of a nested Execute: a yield saves it and hands the value to the consumer's register
  (RetIdx), a yield* its inner iterator's result, which can end the consumer's loop or throw into it while the
  generator stays suspended (XGenConsumerTake); its completion marks it done and takes the consumer's opIterNext
  done jump; an exception through it marks it done and leaves the consumer's iterator done (an abrupt next() is not
  closed). }

{ the generator's frame, restored as GeneratorResume restores it for next(undefined) }
{ FastLoop's opGetProp hit on its first IC entry: a data property, own or on a prototype the entry vouches for.
  Out of line so it gets registers of its own (FastLoop's locals live in memory); False leaves the get to the
  general path, which checks the same entry again. }
function ICGetHit(O: PObj; IC: PPropIC; Dst: PValue): Boolean; noinline;
var E: PICEntry; O2: PObj; J, Slot: Integer;
begin
  E := @IC^.Poly0;
  if E^.Shape <> O^.Shape then
  begin
    { a polymorphic site: its other entries, here too (FastLoop searches them with its values in memory) }
    E := nil;
    for J := 1 to IC^.PolyCount - 1 do
      if IC^.More^[J].Shape = O^.Shape then
      begin
        E := @IC^.More^[J];
        Break;
      end;
    if E = nil then Exit(False);
  end;
  { the commonest hit, an own data property: Kind, Depth, VerMask and Acc (four adjacent bytes) are the
    receiver's kind, 0, 0 and 0, one 32-bit compare }
  if PCardinal(@E^.Kind)^ = O^.OKind then
  begin
    Slot := E^.Slot;
    if Slot < O^.InlineCap then Dst^ := O^.Slots[Slot]
    else Dst^ := O^.Overflow^.Data[Slot - O^.InlineCap];
    Exit(True);
  end;
  if (E^.Kind <> O^.OKind) or (E^.Acc <> 0) then Exit(False);
  O2 := O;
  for J := 0 to E^.Depth - 1 do
  begin
    if ((E^.VerMask shr J) and 1 <> 0) and (O2^.Shape^.Version <> E^.Vers[J]) then Exit(False);
    O2 := PObj(PtrUInt(O2^.Shape^.Proto and PTR_MASK));
    if O2^.Shape <> E^.Holder[J] then Exit(False);
  end;
  Slot := E^.Slot;
  if Slot < O2^.InlineCap then Dst^ := O2^.Slots[Slot]
  else Dst^ := O2^.Overflow^.Data[Slot - O2^.InlineCap];
  Result := True;
end;

{ FastLoop's instanceof walk (out of line for registers, as ICGetHit): 1 when Target (an object) is on O's
  prototype chain, 0 when the chain ends first (a prototype is an object or null), 2 at a proxy (Execute's) }
function FastProtoChainHas(O: PObj; Target: TValue): Integer; noinline;
var P: TValue;
begin
  while True do
  begin
    if O^.OKind = okProxy then Exit(2);
    P := O^.Shape^.Proto;
    if P = Target then Exit(1);
    if (P shr 48) <> TAG_PTR_HI then Exit(0);
    O := PObj(PtrUInt(P and PTR_MASK));
  end;
end;

function XGenInline(Gen: TValue; RetIdx: Integer): Boolean; noinline;
var G: PObj; State: PValueArray; T: PFuncTemplate; Base, I, NH, NU, J, ResumeReg, NLive: Integer; Fr: PFrame;
  U: PUpval;
begin
  G := ObjOf(Gen);
  T := PFuncTemplate(ObjOf(G^.Aux1)^.Native);
  State := PValueArray(PtrOf(G^.Aux2));
  Base := StackTop;
  if StackOver(Base + T^.MaxRegs + 4) or FramesFull then
    Exit(XFrameOverflow);
  NLive := IntOf(State^.Data[T^.MaxRegs + 1]);
  Move(State^.Data[0], VStack[Base], NLive * SizeOf(TValue));
  if NLive < T^.MaxRegs then FillQWord(VStack[Base + NLive], T^.MaxRegs - NLive, VUndefined);
  { the saved copy is stale while the frame runs (the next suspension writes it again): cleared, so what the
    running frame drops (a container a catch clause abandons, a binding set to null) is not kept alive by it }
  if NLive > 0 then FillQWord(State^.Data[0], NLive, VUndefined);
  ResumeReg := IntOf(State^.Data[T^.MaxRegs]);
  EnsureFrameSlot;
  Fr := FrameAt(FrameTop);
  Fr^.Closure := G^.Aux1;
  Fr^.NewTarget := Gen;
  Fr^.Tpl := T;
  Fr^.Base := Base;
  Fr^.PC := G^.Pad;
  Fr^.RetIdx := RetIdx;
  Fr^.Argc := 0;
  Fr^.Kind := 4;
  Inc(FrameTop);
  if ProfilingAny then ProfPush(True);
  NH := IntOf(State^.Data[T^.MaxRegs + 2]);
  for I := 0 to NH - 1 do
  begin
    if HandlerTop >= Length(Handlers) then SetLength(Handlers, HandlerTop * 2 + 64);
    Handlers[HandlerTop].Frame := FrameTop - 1;
    Handlers[HandlerTop].PC := IntOf(State^.Data[T^.MaxRegs + 3 + I * 2]) and $0FFFFFFF;
    Handlers[HandlerTop].Kind := IntOf(State^.Data[T^.MaxRegs + 3 + I * 2]) shr 28;
    Handlers[HandlerTop].ExcIdx := Base + IntOf(State^.Data[T^.MaxRegs + 4 + I * 2]);
    Inc(HandlerTop);
  end;
  NU := IntOf(State^.Data[T^.MaxRegs + 3 + NH * 2]);
  if OpenCount + NU > OpenCap then GrowOpenUpvals(NU);   { (first, as in GeneratorResume) }
  for I := 0 to NU - 1 do
  begin
    U := PUpval(PtrOf(State^.Data[T^.MaxRegs + 4 + NH * 2 + I * 2]));
    J := IntOf(State^.Data[T^.MaxRegs + 5 + NH * 2 + I * 2]);
    if U^.StackIndex < 0 then
    begin
      VStack[Base + J] := U^.Value;
      U^.Value := VUndefined;   { (stale from here on, and a collection would keep what it was) }
      U^.StackIndex := Base + J;
      OpenUpvals[OpenCount] := MkPtr(U);
      Inc(OpenCount);
    end;
  end;
  { next() with undefined, after the reopening (as GeneratorResume) }
  if ResumeReg <= -2 then
  begin
    VStack[Base - ResumeReg - 2] := VUndefined;
    VStack[Base - ResumeReg - 1] := MkInt(0);
  end
  else if ResumeReg >= 0 then VStack[Base + ResumeReg] := VUndefined;
  if StackTop < Base + T^.MaxRegs then StackTop := Base + T^.MaxRegs;   { (never below the caller's registers: a collection scans them) }
  SetKindFlags(G, 2);
  GenYielded := False;
  Result := True;
end;

{ the consumer below a Kind 4 frame that is gone: its iterator register (opIterNext's B) done; Jump: also take
  that instruction's done jump }
procedure XGenConsumerDone(Jump: Boolean); inline;
var CF: PFrame; Ins: QWord;
begin
  CF := FrameAt(FrameTop - 1);
  Ins := CF^.Tpl^.Code[CF^.PC - 1];
  VStack[CF^.Base + Integer((Ins shr 24) and $FFFF)] := VUndefined;
  if Jump then Inc(CF^.PC, SarInt64(Int64(Ins), 40));
end;

{ a Kind 4 frame's generator, suspended in a yield*, gives the consumer its inner iterator's result object InnerRes
  as it is: the consumer's step reads it, its value into VStack[RetIdx]. True done ends the consumer's loop; a read
  that throws (False) leaves its iterator done, so it is not closed }
function XGenConsumerTake(InnerRes: TValue; RetIdx: Integer): Boolean; noinline;
var V: TValue; Done: Boolean;
begin
  Result := IterResultRead(InnerRes, V, Done);
  if Done or not Result then XGenConsumerDone(Done)
  else VStack[RetIdx] := V;
end;

{ a Kind 4 frame returned (the generator completed): it is done, the consumer's loop ends }
procedure XGenInlineReturn(Fr: PFrame); noinline;
begin
  GenDone(ObjOf(Fr^.NewTarget));
  CloseUpvals(Fr^.Base);
  while (HandlerTop > 0) and (Handlers[HandlerTop - 1].Frame >= FrameTop - 1) do Dec(HandlerTop);
  Dec(FrameTop);
  XGenConsumerDone(True);
end;

{ an exception unwinds the frame at FrameTop - 1 (its upvalues closed by the caller): a Kind 4 one leaves its
  generator done and its consumer's iterator done }
procedure XGenUnwind; noinline;
begin
  GenDone(ObjOf(FrameAt(FrameTop - 1)^.NewTarget));
  Dec(FrameTop);
  XGenConsumerDone(False);
  Inc(FrameTop);
end;

{ the registers from a call's callee on belong to the call: its arguments, and what the callee's frames left there. The
  call of frame Fr threw, so nothing reads them again, but a collection keeps them while a frame waits at its call }
procedure ClearCallRegisters(Fr: PFrame);
var G: TGCIns; R: Integer;
begin
  if (Fr^.Tpl^.Lazy <> nil) or (Fr^.PC < 1) or (Fr^.PC > Fr^.Tpl^.CodeLen) then Exit;
  GCInsRegs(Fr^.Tpl^.Code[Fr^.PC - 1], Fr^.Tpl^.MaxRegs, G);
  if G.Kind <> GCK_CALL then Exit;
  for R := G.Stop to Fr^.Tpl^.MaxRegs - 1 do VStack[Fr^.Base + R] := VUndefined;
end;

{ a memory refusal is on its way out of the activation whose bottom frame is StopFrame (Execute, the top frame's PC
  stored): what the script holds is measured in its own topmost frame. The engine's JavaScript is a built-in like
  others: its frames above that one, which the error would end next, go first, with what they were building. Where the
  error passes more of them on its way to its handler, it is measured again below them. True: the run ends }
function MemoryRefusalLeaves(StopFrame: Integer): Boolean; noinline;
var Floor, Below: Integer; Ends: Boolean; Fr: PFrame;

  procedure EndTopFrame;
  begin
    CloseUpvals(FrameAt(FrameTop - 1)^.Base);
    if FrameAt(FrameTop - 1)^.Kind = 4 then XGenUnwind;
    Dec(FrameTop);
  end;

begin
  Result := False;
  Ends := (HandlerTop > 0) and (Handlers[HandlerTop - 1].Frame >= StopFrame);
  if Ends then Floor := Handlers[HandlerTop - 1].Frame else Floor := StopFrame;
  { the script's own handler takes it, or nothing is left to pass it on to }
  Ends := (Ends or (StopFrame = 0)) and not EngineCode(FrameAt(Floor)^.Tpl);
  repeat
    while (FrameTop - 1 > Floor) and EngineCode(FrameAt(FrameTop - 1)^.Tpl) do
    begin
      EndTopFrame;
      MemCrossed := True;
    end;
    Fr := FrameAt(FrameTop - 1);
    { the engine's JavaScript takes it, or passes it on to another built-in: it is measured where the script gets it }
    if EngineCode(Fr^.Tpl) then
    begin
      MemCrossed := True;
      Exit;
    end;
    Below := FrameTop - 2;
    while (Below > Floor) and not EngineCode(FrameAt(Below)^.Tpl) do Dec(Below);
    { no built-in is gone since the last time, as when a finally block passes the error on }
    if (MemSettles > 0) and (MemSettledStop = StopFrame) and not MemCrossed then
    begin
      if (Below <= Floor) and Ends then MemUnsettled := False;
    end
    else
    begin
      ClearCallRegisters(Fr);
      StackTop := Fr^.Base + Fr^.Tpl^.MaxRegs;
      MemSettledStop := StopFrame;
      MemCrossed := False;
      if SettleMemoryRefusal((Below <= Floor) and Ends) then Exit(True);
    end;
    if Below <= Floor then Exit;
    while FrameTop - 1 > Below do EndTopFrame;
  until False;
end;

{ runs the instance field initializer of a class constructor on This, if it has one }
function RunFieldInit(Ctor, This: TValue): Boolean;
var CI: Integer; V: TValue;
begin
  CI := ShapeLookup(ObjOf(Ctor)^.Shape, AtomFieldInit);
  if CI < 0 then Exit(True);
  Result := CallValue(GetSlot(ObjOf(Ctor), CI), This, nil, 0, V);
end;

{ a value as an error message names it: a primitive as its string (a symbol as Symbol(description)), an object as
  [object Object] }
function ValueDisplayText(V: TValue): UnicodeString;
var S, D: TValue; T: UnicodeString;
begin
  if TypeOfStr(V) = 'symbol' then
  begin
    { the symbol's description (as Goccia.ObjModel's SymbolDescription reads it) }
    if PCell(PtrOf(V))^.Extra = 1 then D := VUndefined else D := PValue(PByte(PtrOf(V)) + 8)^;
    if IsString(D) then T := 'Symbol(' + StrToUnicode(StrOf(D)) + ')' else T := 'Symbol()';
  end
  else if IsObject(V) then T := '[object Object]'
  else if ToStringV(V, S) and IsString(S) then T := StrToUnicode(StrOf(S))
  else T := TypeOfStr(V);
  Result := T;
end;

{ the TypeError for an iterator result that is not an object, naming the value }
function ThrowIterResultNotObject(V: TValue): Boolean;
begin
  Result := ThrowTypeError('Iterator result ' + ValueDisplayText(V) + ' is not an object');
end;

function ThrowNotIterable(V: TValue; const Text: UnicodeString): Boolean;
var Name: UnicodeString;
begin
  if Text <> '' then Exit(ThrowTypeError(Text));
  if V = VNull then Name := 'null'
  else if IsObject(V) and (ObjOf(V)^.OKind = okMap) then Name := 'Map'
  else if IsObject(V) and (ObjOf(V)^.OKind = okSet) then Name := 'Set'
  else Name := TypeOfStr(V);
  Result := ThrowTypeError(Format(SErrorNotIterable, [Name]));
end;

function DescribeValue(V: TValue): UnicodeString;
var M: TValue; S: Integer;
begin
  if IsObject(V) then
  begin
    S := ShapeLookup(ObjOf(V)^.Shape, AtomMessage);
    if S >= 0 then
    begin
      M := GetSlot(ObjOf(V), S);
      if IsString(M) then Exit(StrToUnicode(StrOf(M)));
    end;
    Exit('[object]');
  end;
  if IsString(V) then Exit(StrToUnicode(StrOf(V)));
  Result := TypeOfStr(V);
end;

{ for a failed call: the property or variable the callee register was loaded from, when the previous
  instruction loaded it }
function CalleeDescription(T: PFuncTemplate; CallPC, Reg: Integer): UnicodeString;
var P: Integer; I: QWord;
begin
  Result := 'value';
  for P := CallPC - 1 downto Max(0, CallPC - 64) do
  begin
    I := T^.Code[P];
    if ((I shr 8) and $FFFF) <> QWord(Reg) then Continue;
    case TOp(I and $FF) of
      opGetProp, opGetLength, opGetGlobal, opGetMethod: Exit(StrToUnicode(T^.ICs[I shr 40].Key));
      opGetSuper: if SarInt64(Int64(I), 40) >= 0 then Exit('super.' + StrToUnicode(T^.ICs[I shr 40].Key));
    end;
    Exit;
  end;
end;

{ ---------------- private elements (7.3.31 PrivateGet, 7.3.32 PrivateSet) ---------------- }

function PrivateGet(Obj: TValue; Key: PStr; var V: TValue): Boolean;
var O: PObj; CI: Integer; A: PAccessor;
begin
  if not IsObject(Obj) then Exit(ThrowTypeError('Private field ' + StrToUnicode(Key) + ' is not accessible'));
  O := ObjOf(Obj);
  CI := ShapeLookup(O^.Shape, Key);
  if CI < 0 then
    Exit(ThrowTypeError('Private field ' + StrToUnicode(Key) + ' is not accessible'));
  if (O^.Shape^.PFlags[CI] and pfAccessor) = 0 then begin V := GetSlot(O, CI); Exit(True); end;
  A := PAccessor(PtrOf(GetSlot(O, CI)));
  if not IsCallable(A^.Getter) then Exit(ThrowTypeError('Private accessor ' + StrToUnicode(Key) + ' was defined without a getter'));
  Result := CallValue(A^.Getter, Obj, nil, 0, V);
end;

function PrivateSet(Obj: TValue; Key: PStr; V: TValue): Boolean;
var O: PObj; CI: Integer; F: Byte; A: PAccessor; R: TValue;
begin
  if not IsObject(Obj) then Exit(ThrowTypeError('Private field ' + StrToUnicode(Key) + ' is not accessible'));
  O := ObjOf(Obj);
  CI := ShapeLookup(O^.Shape, Key);
  if CI < 0 then
    Exit(ThrowTypeError('Private field ' + StrToUnicode(Key) + ' is not accessible'));
  F := O^.Shape^.PFlags[CI];
  if (F and pfAccessor) <> 0 then
  begin
    A := PAccessor(PtrOf(GetSlot(O, CI)));
    if not IsCallable(A^.Setter) then Exit(ThrowTypeError('Private accessor ' + StrToUnicode(Key) + ' was defined without a setter'));
    Exit(CallValue(A^.Setter, Obj, @V, 1, R));
  end;
  if (F and pfWritable) = 0 then Exit(ThrowTypeError('Private method ' + StrToUnicode(Key) + ' is not writable'));
  SetSlot(O, CI, V);
  Result := True;
end;

{ CreateDataPropertyOrThrow's store of index Idx into an object's elements, when it is one: an existing element
  (always a default data property while no element is guarded), a hole of an extensible object with no index in its
  shape, or an append to an extensible dense array within its capacity. False: the full [[DefineOwnProperty]] has to
  run. No prototype is consulted. }
function DefineElemFast(O: PObj; Idx: Int64; V: TValue): Boolean; inline;
var E: PValueArray;
begin
  Result := False;
  E := O^.Elements;
  { ofElemGuard (64): a frozen, sealed or non-extensible object's elements, or an array whose length is read-only }
  if (E = nil) or ((O^.OFlags and 64) <> 0) or not (O^.OKind in [okPlain, okArray]) or (Idx < 0) then Exit;
  if Idx < E^.Len then
  begin
    if (E^.Data[Idx] = VHole) and (((O^.OFlags and 8) <> 0) or O^.Shape^.HasIndexKeys) then Exit;
  end
  else if (Idx <> E^.Len) or (Idx >= E^.Cap) or (O^.OKind <> okArray) or ((O^.OFlags and (8 or ofBigLen)) <> 0) or
          O^.Shape^.HasIndexKeys then Exit;
  E^.Data[Idx] := V;
  WriteBarrier(@E^.Hdr, V);
  if Idx = E^.Len then E^.Len := Idx + 1;
  Result := True;
end;

{ CreateDataPropOrThrow's current property when the shape lacks Key: one the object model computes instead of storing
  (OwnVirtual), its attributes in Flags. Computing it can allocate (a function's prototype made on first use), so Obj
  and V are read again from roots after it. Kept out of its caller, whose frame every class field pays for }
function VirtualOwnFlags(var Obj: TValue; Key: PStr; var V: TValue; var Flags: Byte): Boolean; noinline;
var Cur: TValue;
begin
  PushRoot(Obj); PushRoot(V);
  Result := OwnVirtual(ObjOf(Obj), Key, Cur, Flags);
  Obj := RootAt(TempTop - 2); V := RootAt(TempTop - 1);
  PopRoots(2);
end;

{ 7.3.6 CreateDataPropertyOrThrow: a class field's (opDefField, opDefFieldC) and a prelude's (opDefFieldC, the
  compiler's CreateDataPropertyOrThrow(O, P, V)); nothing on the prototype chain is consulted. The current property
  is the one [[GetOwnProperty]] gives (10.1.6.3 ValidateAndApplyPropertyDescriptor): the shape's, else one the object
  model computes instead of storing (OwnVirtual: a function's prototype not made yet, writable, not enumerable, not
  configurable) }
function CreateDataPropOrThrow(Obj: TValue; Key: PStr; V: TValue): Boolean;
var O: PObj; CI: Integer; Idx: Int64; Flags: Byte; Found: Boolean;
begin
  O := ObjOf(Obj);
  { an array's index or length, or an index of an object with elements: an element store when it is one, else the
    object's [[DefineOwnProperty]] (10.4.2.1 for an array) }
  if ((O^.OKind = okArray) or (O^.Elements <> nil)) and IndexFromString(Key, Idx) then
  begin
    if DefineElemFast(O, Idx, V) then Exit(True);
    Exit(CreateDataHook(Obj, Key, V));
  end;
  if (O^.OKind = okArray) and (Key = AtomLength) then Exit(CreateDataHook(Obj, Key, V));
  if O^.OKind in [okProxy, okModuleNS, okTypedArray, okArguments, okArgumentsOrd, okStringObj] then
    Exit(CreateDataHook(Obj, Key, V));
  CI := ShapeLookup(O^.Shape, Key);
  Found := CI >= 0;
  if Found then Flags := O^.Shape^.PFlags[CI]
  else if O^.OKind in VirtualPropKinds then
  begin
    Found := VirtualOwnFlags(Obj, Key, V, Flags);
    O := ObjOf(Obj);
  end;
  if Found then
  begin
    if (Flags and pfConfigurable) = 0 then
      Exit(ThrowTypeError('Cannot redefine property: ' + StrToUnicode(Key)));
  end
  else if (O^.OFlags and 8) <> 0 then
    Exit(ThrowTypeError('Cannot define property ' + StrToUnicode(Key) + ', object is not extensible'));
  if (GTypeCount <> 0) and not GlobalTypeOK(O, Key, V) then Exit(False);
  Result := DefineOwnChecked(Obj, Key, V, pfDefault);
end;

{ opDefEnumMember: an enum member's 7.3.8 DefinePropertyOrThrow(O, P, the data descriptor of value V, not writable,
  enumerable, not configurable), the proposal's desugaring's Object.defineProperty. A name the ordinary object does
  not have is added (a TypeError when it is not extensible, worded as CreateDataPropertyOrThrow's above); a property
  an initializer made under the name goes through [[DefineOwnProperty]] (10.1.6.3), extensible or not: a
  configurable one is replaced; a non-configurable one becomes the member when it is an enumerable data property that
  is still writable, stays when it is that member already, and is a TypeError otherwise. Nothing on the prototype
  chain is consulted }
function DefineEnumMemberOrThrow(Obj: TValue; Key: PStr; V: TValue): Boolean;
var O: PObj;
begin
  O := ObjOf(Obj);
  if (O^.OKind = okPlain) and (ShapeLookup(O^.Shape, Key) < 0) then
  begin
    if (O^.OFlags and 8) <> 0 then
      Exit(ThrowTypeError('Cannot define property ' + StrToUnicode(Key) + ', object is not extensible'));
    if (GTypeCount <> 0) and not GlobalTypeOK(O, Key, V) then Exit(False);
    Exit(DefineOwnChecked(Obj, Key, V, pfEnumerable));
  end;
  Result := EnumMemberHook(Obj, Key, V);
end;

{ opDefFieldC: CreateDataPropertyOrThrow(R[A], ToPropertyKey(R[C]), R[B]), the registers VStack[Base + ...]; an
  index key of an array or of an object's elements is stored without making its string }
function XDefFieldC(Base, A, B, C: Integer): Boolean; noinline;
var K: TValue; Key: PStr;
begin
  if not IsObject(VStack[Base + A]) then Exit(ThrowTypeError('CreateDataPropertyOrThrow called on non-object'));
  K := VStack[Base + C];
  if IsInt(K) and DefineElemFast(ObjOf(VStack[Base + A]), IntOf(K), VStack[Base + B]) then Exit(True);
  if not ToPropKey(K, Key) then Exit(False);
  Result := CreateDataPropOrThrow(VStack[Base + A], Key, VStack[Base + B]);
end;

{ 7.2.4 IsConstructor }
function IsConstructorV(V: TValue): Boolean;
var O: PObj; T: PFuncTemplate;
begin
  { a bound function or a proxy has [[Construct]] when its target has: followed in a loop, a chain thousands deep
    takes no native stack }
  while True do
  begin
    if not IsCallable(V) then Exit(False);
    O := ObjOf(V);
    case O^.OKind of
      okFunction:
        begin
          T := PFuncTemplate(O^.Native);
          Exit(not (T^.IsArrow or (T^.IsMethod and not T^.IsClassCtor) or T^.IsGenerator or T^.IsAsync));
        end;
      okBound, okProxy: V := O^.Aux1;
      okNative: Exit((O^.OFlags and 32) <> 0);
    else
      Exit(False);
    end;
  end;
end;

{ the running generator frame (the newest) suspends: its live registers (Live, from the suspending instruction's C;
  0 for all of them), the resume code (>= 0 a register for the resumption value, <= -2 a yield* step's received
  value / mode registers) and its handlers go into its generator object; it resumes at ResumePC. The state array
  holds the registers, then the resume code, the live register count, the handlers and the open upvalues. }
procedure SaveSuspension(Fr: PFrame; Tpl: PFuncTemplate; R: PValue; ResumeCode, ResumePC, Live: Integer);
var NP, NU, J, Off, N: Integer; O: PObj; E: PValueArray;
begin
  { (growing the state array can collect before the registers are copied: the frame's PC is the resumption's, so a
    collection keeps what the generator reads when it resumes, whichever tier suspends it) }
  Fr^.PC := ResumePC;
  if (Live <= 0) or (Live > Tpl^.MaxRegs) then Live := Tpl^.MaxRegs;
  NP := 0;
  while (HandlerTop - 1 - NP >= 0) and (Handlers[HandlerTop - 1 - NP].Frame = FrameTop - 1) do
  begin
    if Handlers[HandlerTop - 1 - NP].ExcIdx - Fr^.Base >= Live then Live := Handlers[HandlerTop - 1 - NP].ExcIdx - Fr^.Base + 1;
    Inc(NP);
  end;
  { the frame's open upvalues (closures made in it): closed now, reopened on its registers when it resumes, so
    the closures and the frame keep sharing the variables }
  if AsideCount > 0 then MergeUpvalsAside(Fr^.Base);
  NU := 0;
  while (OpenCount - 1 - NU >= 0) and (PUpval(PtrOf(OpenUpvals[OpenCount - 1 - NU]))^.StackIndex >= Fr^.Base) do Inc(NU);
  if ResumeCode >= Live then Live := ResumeCode + 1
  else if (ResumeCode <= -2) and (-ResumeCode > Live) then Live := -ResumeCode;
  if Live > Tpl^.MaxRegs then Live := Tpl^.MaxRegs;
  N := Tpl^.MaxRegs + 4 + NP * 2 + NU * 2;
  O := ObjOf(Fr^.NewTarget);
  E := PValueArray(PtrOf(O^.Aux2));
  if Integer(E^.Cap) < N then
  begin
    E := NewValueArray(N);
    O := ObjOf(Fr^.NewTarget);
    O^.Aux2 := MkPtr(E);
    WriteBarrier(@O^.Hdr, O^.Aux2);
  end;
  E^.Len := N;
  Move(R^, E^.Data[0], Live * SizeOf(TValue));
  E^.Data[Tpl^.MaxRegs] := MkInt(ResumeCode);
  E^.Data[Tpl^.MaxRegs + 1] := MkInt(Live);
  E^.Data[Tpl^.MaxRegs + 2] := MkInt(NP);
  for J := 0 to NP - 1 do
  begin
    E^.Data[Tpl^.MaxRegs + 3 + J * 2] := MkInt(Handlers[HandlerTop - NP + J].PC or (Handlers[HandlerTop - NP + J].Kind shl 28));
    E^.Data[Tpl^.MaxRegs + 4 + J * 2] := MkInt(Handlers[HandlerTop - NP + J].ExcIdx - Fr^.Base);
  end;
  Off := Tpl^.MaxRegs + 3 + NP * 2;
  E^.Data[Off] := MkInt(NU);
  for J := 0 to NU - 1 do
  begin
    { a captured variable outside the live registers would not come back: keep its register too }
    if PUpval(PtrOf(OpenUpvals[OpenCount - NU + J]))^.StackIndex - Fr^.Base >= Live then
    begin
      Move(R[Live], E^.Data[Live], (PUpval(PtrOf(OpenUpvals[OpenCount - NU + J]))^.StackIndex - Fr^.Base + 1 - Live) * SizeOf(TValue));
      Live := PUpval(PtrOf(OpenUpvals[OpenCount - NU + J]))^.StackIndex - Fr^.Base + 1;
      E^.Data[Tpl^.MaxRegs + 1] := MkInt(Live);
    end;
    E^.Data[Off + 1 + J * 2] := OpenUpvals[OpenCount - NU + J];
    E^.Data[Off + 2 + J * 2] := MkInt(PUpval(PtrOf(OpenUpvals[OpenCount - NU + J]))^.StackIndex - Fr^.Base);
    { its value comes back from the upvalue: a copy here would keep what a closure drops meanwhile }
    E^.Data[PUpval(PtrOf(OpenUpvals[OpenCount - NU + J]))^.StackIndex - Fr^.Base] := VUndefined;
  end;
  if (E^.Hdr.Flags and (cfOld or cfRemembered)) = cfOld then Remember(@E^.Hdr);
  Dec(HandlerTop, NP);
  O^.Pad := ResumePC;
  SetKindFlags(O, 1);
  CloseUpvals(Fr^.Base);
  Dec(FrameTop);
  GenYielded := True;
end;

{ SaveSuspension can collect (it may grow the state array): V, the value the suspension hands out, stays rooted }
procedure SuspendKeep(Fr: PFrame; Tpl: PFuncTemplate; R: PValue; ResumeCode, ResumePC, Live: Integer; var V: TValue);
begin
  PushRoot(V);
  SaveSuspension(Fr, Tpl, R, ResumeCode, ResumePC, Live);
  V := RootAt(TempTop - 1);
  PopRoots(1);
end;

{ ---- Execute's cold paths: their strings out of its frame (managed temporaries would be initialized and
  finalized, under an exception frame, on every entry to Execute) ---- }

{ opImport: the import call's referrer is the active script or module, the caller's for eval code and dynamic
  functions, whose sources are named <...> as a host's stdin source is not (19.2.1.1 step 23: an eval context's
  ScriptOrModule is its caller's), marked #1 first: it names where the
  specifier resolves from, not whose code asks (Goccia.Modules TLoadRules) }
function XImport(Tpl: PFuncTemplate; Spec, Opts: TValue; var V: TValue): Boolean; noinline;
var J: Integer; T: PFuncTemplate;
begin
  if not Assigned(ImportHook) then Exit(ThrowError('SyntaxError', 'import() is not supported by this host'));
  T := Tpl;
  J := FrameTop - 2;
  while (T^.SourceName <> '') and (T^.SourceName[1] = '<') and not IsStdinSourceName(T^.SourceName) and (J >= 0) do
  begin
    if FrameAt(J)^.Tpl <> nil then T := FrameAt(J)^.Tpl;
    Dec(J);
  end;
  if (T^.SourceName <> '') and (T^.SourceName[1] = '<') and not IsStdinSourceName(T^.SourceName) then T := Tpl;
  if T = Tpl then Result := ImportHook(T^.SourceName, T^.ModuleId, Spec, Opts, V)
  else Result := ImportHook(#1 + T^.SourceName, T^.ModuleId, Spec, Opts, V);
end;

{ 9.1.1.2.6 GetBindingValue of an object environment: the property may have gone since HasBinding (undefined,
  or a ReferenceError for a strict reference); C's bit 23 (I's bit 63) the reference's strictness }
function XWithGet(Obj: TValue; Key: PStr; Strict: Boolean; var V: TValue): Boolean; noinline;
var Found: Boolean;
begin
  PushRoot(Obj);
  Result := HasPropertyV(Obj, Key, Found);
  Obj := RootAt(TempTop - 1);
  PopRoots(1);
  if not Result then Exit;
  if not Found then
  begin
    if Strict then Exit(ThrowError('ReferenceError', StrToUnicode(Key) + ' is not defined'));
    V := VUndefined;
    Exit(True);
  end;
  Result := GetV(Obj, Key, V);
end;

{ opWithSet. Mode (I's bits 63 and 62): 0 a plain Set (a var's initialization in an eval variable environment);
  2 / 3 9.1.1.2.5 SetMutableBinding of an object environment, sloppy / strict: the property may have gone since
  HasBinding (a ReferenceError for a strict reference), then Set(O, N, V, S) }
function XWithSet(Obj: TValue; Key: PStr; V: TValue; Mode: Integer): Boolean; noinline;
var Found: Boolean;
begin
  if Mode = 0 then Exit(SetVS(Obj, Key, V, False));
  PushRoot(Obj); PushRoot(V);
  Result := HasPropertyV(Obj, Key, Found);
  V := RootAt(TempTop - 1); Obj := RootAt(TempTop - 2);
  PopRoots(2);
  if not Result then Exit;
  if not Found and (Mode = 3) then Exit(ThrowError('ReferenceError', StrToUnicode(Key) + ' is not defined'));
  Result := SetVS(Obj, Key, V, Mode = 3);
end;

{ whether the instruction running now is a read of `arguments` that --compat-arguments-object would have answered
  (opGetGlobal's B, TCompiler.LoadIdentStatic) }
function ReadsArgumentsObject: Boolean;
var Fr: PFrame; I: QWord;
begin
  if FrameTop = 0 then Exit(False);
  Fr := FrameAt(FrameTop - 1);
  if (Fr^.Tpl = nil) or (Fr^.PC < 1) or (Fr^.PC > Length(Fr^.Tpl^.Code)) then Exit(False);
  I := Fr^.Tpl^.Code[Fr^.PC - 1];
  Result := (TOp(I and $FF) = opGetGlobal) and ((I shr 24) and $FFFF = 1);
end;

function XThrowNotDefined(Key: PStr): Boolean; noinline;
begin
  Result := ThrowError('ReferenceError', StrToUnicode(Key) + ' is not defined');
  if not ReadsArgumentsObject then Exit;
  SetErrorHostSuggestion(Pending, UnicodeString(OffByDefaultSuggestion(obdArgumentsObject)));
  SetErrorFeature(Pending, UnicodeString(OFF_BY_DEFAULT[obdArgumentsObject].Switch));
end;

{ A read of a name that is neither a global lexical binding nor the global object's own property: ES2026
  §9.1.1.4.1 HasBinding(N) asks for it, then §9.1.1.2.6 GetBindingValue(N, S) asks again. The second question is
  only asked when the first may have run script code (Observable), since it has the first one's answer otherwise }
function XGlobalGetInherited(Key: PStr; IsTypeof, Strict: Boolean; var Res: TValue): Boolean; noinline;
var CI: Integer; Found, Observable: Boolean;
begin
  if not InheritedHasV(ObjOf(GlobalObj), Key, Found, Observable) then Exit(False);
  if not Found then
  begin
    if not IsTypeof then Exit(XThrowNotDefined(Key));
    Res := MkPtr(AtomOf('undefined'));
    Exit(True);
  end;
  if Observable then
  begin
    { a global lexical binding made meanwhile comes first (§9.1.1.4.6 GetBindingValue(N, S)) }
    CI := GLexFind(Key);
    if CI >= 0 then
    begin
      if not GLexGet(CI, Res) then Exit(False);
      if IsTypeof then Res := TypeofValue(Res);
      Exit(True);
    end;
    if not HasPropertyV(GlobalObj, Key, Found) then Exit(False);
    if not Found then
    begin
      if Strict then Exit(XThrowNotDefined(Key));
      if IsTypeof then Res := TypeofValue(VUndefined) else Res := VUndefined;
      Exit(True);
    end;
  end;
  if not GetV(GlobalObj, Key, Res) then Exit(False);
  if IsTypeof then Res := TypeofValue(Res);
  Result := True;
end;

{ A store to such a name. Resolved: this store resolves no reference, because an earlier instruction asked §9.1.1.4.1
  HasBinding(N) or because Annex B's copy of a block's function asks no such question, so the one question here is
  §9.1.1.2.5 SetMutableBinding(N, V, S)'s; otherwise it is HasBinding's, and SetMutableBinding's follows where script
  can tell. A name that is not found throws in strict code either way (§6.2.5.6 PutValue(V, W) step 2.a, §9.1.1.2.5
  step 3). V is a root of its own here: a question can collect, and it can give the register V came from another value,
  which for a block's function is the block's own binding }
function XGlobalSetInherited(Key: PStr; V: TValue; Resolved, Strict: Boolean): Boolean; noinline;
var CI: Integer; Found, Observable: Boolean;
begin
  PushRoot(V);
  Result := InheritedHasV(ObjOf(GlobalObj), Key, Found, Observable);
  CI := -1;
  if Result and Found and Observable and not Resolved then
  begin
    CI := GLexFind(Key);
    if CI < 0 then Result := HasPropertyV(GlobalObj, Key, Found);
  end;
  if Result then
    if CI >= 0 then Result := GLexSet(CI, RootAt(TempTop - 1))
    else if not Found and Strict then Result := XThrowNotDefined(Key)
    else Result := SetVS(GlobalObj, Key, RootAt(TempTop - 1), Strict);
  PopRoots(1);
end;

{ opHasGlobalRef where its cache does not answer: §9.1.1.4.1 HasBinding(N) of the global environment }
function XHasGlobalRef(Key: PStr; var Found: Boolean): Boolean; noinline;
var O: PObj; Observable: Boolean;
begin
  O := ObjOf(GlobalObj);
  Found := (GLexFind(Key) >= 0) or (ShapeLookup(O^.Shape, Key) >= 0);
  Result := Found or InheritedHasV(O, Key, Found, Observable);
end;

{ opSetGlobalRef where its cache does not answer: §6.2.5.6 PutValue(V, W) for the reference opHasGlobalRef resolved.
  Found: the global environment had the name then. A name it did not have is a ReferenceError in strict code (step 2.a)
  and becomes a property of the global object in non-strict code (step 2.c), whatever the value has declared since }
function XSetGlobalRef(IC: PPropIC; V: TValue; Found, Strict: Boolean): Boolean; noinline;
var CI: Integer; O: PObj;
begin
  if not Found then
  begin
    if Strict then Exit(XThrowNotDefined(IC^.Key));
    Exit(SetVS(GlobalObj, IC^.Key, V, False));
  end;
  CI := GLexFind(IC^.Key);
  if CI >= 0 then Exit(GLexSet(CI, V));
  O := ObjOf(GlobalObj);
  CI := ShapeLookup(O^.Shape, IC^.Key);
  if CI < 0 then Exit(XGlobalSetInherited(IC^.Key, V, True, Strict));
  { (as opSetGlobal caches it: never a strict-types typed var's) }
  if ((O^.Shape^.PFlags[CI] and (pfAccessor or pfWritable)) = pfWritable) and (GlobalVarType(IC^.Key) = 0) then
  begin
    IC^.Shape := O^.Shape;
    IC^.Slot := CI;
    SetSlot(O, CI, V);
    Exit(True);
  end;
  Result := SetVS(GlobalObj, IC^.Key, V, Strict);
end;

{ a new private name (Flags kfPrivate, with kfBuiltinSlot for an internal slot's) }
function XPrivateKey(Name: PStr; Flags: Word): PStr; noinline;
begin
  Result := NewKeyAtom(StrToUnicode(Name), Flags);
end;

{ a private name of a prelude's class (15.7.14 ClassDefinitionEvaluation makes a new Private Name for each of the
  class body's private identifiers each time the class is evaluated). A prelude's private names stand for a
  built-in's internal slots, which are the same slots whichever realm's methods check them (an iterator helper's next
  from another realm, say), and each realm runs its own copy of the prelude's templates. The preludes evaluate
  their classes in the same order in every realm (CreateRealm runs the same Init procedures), so the Nth evaluation
  of an instruction in a realm makes the same class as the Nth in any other realm: it takes that evaluation's private
  names, and every evaluation within a realm takes names of its own (several slots classes from one factory's class
  expression, a class a prelude function makes for each call). }
function XPrivateKeyAt(Tpl: PFuncTemplate; PC: Integer; Name: PStr): PStr; noinline;
var At: UnicodeString; I, N: Integer; E: ^TPreludePriv;
begin
  if Tpl^.Prelude = pkNone then Exit(XPrivateKey(Name, kfPrivate));
  { the instruction: named by the prelude, the function and its index }
  At := Tpl^.SourceName + '/';
  if Tpl^.Name <> nil then At := At + StrToUnicode(Tpl^.Name);
  At := At + '/' + IntToStr(PC) + '/' + StrToUnicode(Name);
  I := 0;
  while (I < PreludePrivCount) and (PreludePriv[I].At <> At) do Inc(I);
  { the table lives as long as the engine: its growth is charged as permanent, as the key atoms' index is }
  if I = PreludePrivCount then
  begin
    if PreludePrivCount >= Length(PreludePriv) then
    begin
      SetLength(PreludePriv, PreludePrivCount * 2 + 32);
      HeapNativeCharge(Int64(PreludePrivCount + 32) * SizeOf(TPreludePriv), True);
    end;
    HeapNativeCharge(Int64(Length(At)) * SizeOf(WideChar), True);
    PreludePriv[I].At := At;
    PreludePriv[I].KeyCount := 0;
    Inc(PreludePrivCount);
  end;
  E := @PreludePriv[I];
  { (SetLength zeroes the new counts: a realm that has not evaluated the instruction yet) }
  if Length(E^.Taken) <= CurRealm then
  begin
    N := CurRealm + 1 - Length(E^.Taken);
    SetLength(E^.Taken, CurRealm + 1);
    HeapNativeCharge(Int64(N) * SizeOf(Integer), True);
  end;
  N := E^.Taken[CurRealm];
  if N = E^.KeyCount then
  begin
    { the first realm to evaluate the instruction an Nth time: a name only prelude code holds, marked as an internal
      slot's (kfBuiltinSlot) when the prelude defines built-ins }
    if Tpl^.Prelude = pkBuiltins then Result := XPrivateKey(Name, kfPrivate or kfBuiltinSlot)
    else Result := XPrivateKey(Name, kfPrivate);
    E := @PreludePriv[I];
    if E^.KeyCount >= Length(E^.Keys) then
    begin
      SetLength(E^.Keys, E^.KeyCount * 2 + 4);
      HeapNativeCharge(Int64(E^.KeyCount + 4) * SizeOf(PStr), True);
    end;
    E^.Keys[E^.KeyCount] := Result;
    Inc(E^.KeyCount);
  end
  else Result := E^.Keys[N];
  { a deferred build's, which gives it back when it does not finish }
  LazyNotePrivate(I, CurRealm);
  PreludePriv[I].Taken[CurRealm] := N + 1;
end;

function XThrowInitTwice(Key: PStr): Boolean; noinline;
begin
  Result := ThrowTypeError('Cannot initialize ' + StrToUnicode(Key) + ' twice on the same object');
end;

function XThrowCannotDelete(Key: PStr): Boolean; noinline;
begin
  Result := ThrowTypeError('Cannot delete property ''' + StrToUnicode(Key) + ''' of object');
end;

{ the source text of the callee of the call or construct at PC, '' when none was recorded }
function CallSiteText(Tpl: PFuncTemplate; PC: Integer): UnicodeString;
var Lo, Hi, M: Integer;
begin
  Lo := 0;
  Hi := High(Tpl^.CallSites);
  while Lo <= Hi do
  begin
    M := (Lo + Hi) shr 1;
    if Tpl^.CallSites[M].PC = PC then Exit(StrToUnicode(Tpl^.CallSites[M].Text));
    if Tpl^.CallSites[M].PC < PC then Lo := M + 1 else Hi := M - 1;
  end;
  Result := '';
end;

{ the host's suggestion for a callee that is not callable, as GocciaScript words it (Goccia.Error.CallDiagnostics):
  a member call names its receiver's type, a plain one the callee's; '' for other shapes }
function NotCallableSuggestion(const Text: UnicodeString; Callee, This: TValue; IsNew: Boolean): UnicodeString;
var Dot, I: Integer; Simple: Boolean;
begin
  Result := '';
  if Text = '' then Exit;
  Simple := True;
  Dot := 0;
  for I := 1 to Length(Text) do
    if Text[I] = '.' then Dot := I
    else if not ((Text[I] = '_') or (Text[I] = '$') or ((Text[I] >= 'a') and (Text[I] <= 'z')) or
      ((Text[I] >= 'A') and (Text[I] <= 'Z')) or ((Text[I] >= '0') and (Text[I] <= '9'))) then Simple := False;
  if not Simple then Exit;
  if IsNew then
  begin
    if Dot = 0 then
      Result := '''' + Text + ''' is of type ''' + TypeOfStr(Callee) + ''' and cannot be used with ''new''';
    Exit;
  end;
  if Dot > 0 then
    Result := '''' + Copy(Text, 1, Dot - 1) + ''' is of type ''' + TypeOfStr(This) +
      ''' which does not have method ''' + Copy(Text, Dot + 1, MaxInt) + ''''
  else
    Result := '''' + Text + ''' is of type ''' + TypeOfStr(Callee) + ''' and cannot be called as a function';
end;

{ the callee at PC (in register A, its receiver in A + 1) is not callable: a construct says it is not a
  constructor }
function XThrowNotFunction(Tpl: PFuncTemplate; PC, A: Integer; IsNew: Boolean; Callee, This: TValue): Boolean;
  noinline;
var Text, Suggestion: UnicodeString;
begin
  Text := CallSiteText(Tpl, PC);
  if Text = '' then Text := CalleeDescription(Tpl, PC, A);
  Suggestion := NotCallableSuggestion(Text, Callee, This, IsNew);
  if IsNew then Result := ThrowTypeError(Text + ' is not a constructor')
  else Result := ThrowTypeError(Text + ' is not a function');
  if (Suggestion <> '') and IsObject(Pending) then SetErrorHostSuggestion(Pending, Suggestion);
end;

{ the function T constructed at PC has no [[Construct]] }
function XThrowNotCtor(Tpl: PFuncTemplate; PC: Integer; T: PFuncTemplate): Boolean; noinline;
var Text: UnicodeString;
begin
  Text := CallSiteText(Tpl, PC);
  if Text = '' then Text := StrToUnicode(T^.Name);
  Result := ThrowTypeError(Text + ' is not a constructor');
end;

function XThrowTDZ(Key: PStr): Boolean; noinline;
begin
  Result := ThrowError('ReferenceError', 'Cannot access ''' + StrToUnicode(Key) + ''' before initialization');
end;

function XThrowReadOnlySuper(Key: PStr): Boolean; noinline;
begin
  Result := ThrowSetFailed(Key, True);
end;

function XThrowUnimplemented(Op: Integer): Boolean; noinline;
begin
  Result := ThrowError('Error', 'unimplemented opcode ' + IntToStr(Op));
end;

procedure XReportRootImbalance(O: PObj; Delta: Integer; Ok: Boolean; Tpl: PFuncTemplate); noinline;
begin
  {$PUSH}{$I-}   { the finding is written with I/O checks off: a failed write cannot raise }
  BeginEngineCheckReport;
  if IsString(O^.Aux1) then WriteLn(ErrOutput, 'root imbalance ', Delta, ' after native ',
    UTF8Encode(StrToUnicode(StrOf(O^.Aux1))), ' ok=', Ok, ' in ', DescribeTemplate(Tpl))
  else WriteLn(ErrOutput, 'root imbalance ', Delta, ' after an unnamed native ok=', Ok, ' in ', DescribeTemplate(Tpl));
  {$POP}
end;

procedure XReportBadUps(J, GcBefore, Base: Integer; Tpl: PFuncTemplate); noinline;
begin
  {$PUSH}{$I-}   { the finding is written with I/O checks off: a failed write cannot raise }
  BeginEngineCheckReport;
  WriteLn(ErrOutput, 'opClosure: ups went bad at J=', J, ' gc before ', GcBefore, ' after ', GCMinorCount,
    ' StackTop ', StackTop, ' temp root ', TempTop - 1, ' base ', Base, ' maxregs ', Tpl^.MaxRegs, ' frames ', FrameTop,
    ' fn ', DescribeTemplate(Tpl));
  {$POP}
end;

procedure XTraceThrow; noinline;
var Fr: PFrame; CI: Integer;
begin
  Fr := FrameAt(FrameTop - 1);
  if (Fr^.PC > 0) and (Fr^.PC - 1 < Length(Fr^.Tpl^.Lines)) then
  begin
    WriteLn(ErrOutput, 'throw in ', UTF8Encode(StrToUnicode(Fr^.Tpl^.Name)), ' line ', Fr^.Tpl^.Lines[Fr^.PC - 1], ': ',
      UTF8Encode(DescribeValue(Pending)), ' [op ', Fr^.Tpl^.Code[Fr^.PC - 1] and $FF, ' pc ', Fr^.PC - 1, ']');
    if GetEnvironmentVariable('GOCCIA_DUMPIC') <> '' then
      for CI := 0 to High(Fr^.Tpl^.ICs) do
        if Fr^.Tpl^.ICs[CI].Key <> nil then Write(ErrOutput, ' ', CI, ':', UTF8Encode(StrToUnicode(Fr^.Tpl^.ICs[CI].Key)));
    if GetEnvironmentVariable('GOCCIA_DUMPIC') <> '' then WriteLn(ErrOutput);
  end;
end;

function XBigAddInt(V: TValue; N: Integer): TValue; noinline;
begin
  Result := BigToValue(ValueToBig(V).Add(TBigInteger.FromInt64(N)));
end;

{ opGetSuper: 13.3.7.3 GetSuperBase, then GetValue: ToObject of the base (null throws), then the key's
  ToPropertyKey (CI < 0: KeyV; else the IC's key), then [[Get]] with This as the receiver }
function XGetSuper(Home, KeyV: TValue; CI: Integer; Tpl: PFuncTemplate; This: TValue; var Res: TValue): Boolean; noinline;
var Base: TValue; Key: PStr; Ok: Boolean;
begin
  if IsObject(Home) then Base := ObjOf(Home)^.Shape^.Proto else Base := VUndefined;
  if not IsObject(Base) then
    Exit(ThrowTypeError('Cannot read a super property: the home object''s prototype is not an object'));
  if CI < 0 then
  begin
    PushRoot(Base); PushRoot(This);
    Ok := ToReadKey(Base, KeyV, False, Key);
    This := RootAt(TempTop - 1); Base := RootAt(TempTop - 2);
    PopRoots(2);
    if not Ok then Exit(False);
    if Key = nil then begin Res := VUndefined; Exit(True); end;
  end
  else Key := Tpl^.ICs[CI].Key;
  Result := GetFromObject(ObjOf(Base), Key, This, Res);
end;

{ 13.5.1.2 delete of a property reference whose base is not an object: ToObject (null and undefined throw), then
  the key's ToPropertyKey (Key nil: KeyV), then [[Delete]] on the wrapper (a String's indices and length are not
  configurable) }
function XDeletePrim(Base, KeyV: TValue; Key: PStr; Strict: Boolean; var Res: Boolean): Boolean; noinline;
var W: TValue; Ok: Boolean;
begin
  { the message of a read on a nullish base, naming the key as a read names it, as the suite expects }
  if IsNullish(Base) then
  begin
    if Key = nil then Exit(ThrowNullishBase(Base, KeyV, False));
    if Base = VNull then
      Exit(ThrowTypeError('Cannot read properties of null (reading ''' + StrToUnicode(Key) + ''')'));
    Exit(ThrowTypeError('Cannot read properties of undefined (reading ''' + StrToUnicode(Key) + ''')'));
  end;
  PushRoot(KeyV);
  Ok := ToObjectHook(Base, W);
  KeyV := RootAt(TempTop - 1);
  PopRoots(1);
  if not Ok then Exit(False);
  if Key = nil then
  begin
    PushRoot(W);
    Ok := ToReadKey(W, KeyV, True, Key);
    W := RootAt(TempTop - 1);
    PopRoots(1);
    if not Ok then Exit(False);
    { a key held nowhere: nothing to delete }
    if Key = nil then begin Res := True; Exit(True); end;
  end;
  Res := DeleteIfConfigurable(ObjOf(W), Key);
  if not Res and Strict then
  begin
    XThrowCannotDelete(Key);
    Exit(False);
  end;
  Result := True;
end;

{ opTemplateObj: Mode 0 Res := the realm's template object for Site (undefined until made); Mode 1 freezes the
  strings array T (and its raw array) and records it for Site (13.2.8.4 GetTemplateObject steps 2-14) }
function XTemplateObj(Mode, Site: Integer; T: TValue; var Res: TValue): Boolean; noinline;
var E: PValueArray;
begin
  Res := VUndefined;
  if Mode = 0 then
  begin
    if IsObject(TemplateCache) then
    begin
      E := ObjOf(TemplateCache)^.Elements;
      if (E <> nil) and (Site < Integer(E^.Len)) and (E^.Data[Site] <> VHole) then Res := E^.Data[Site];
    end;
    Exit(True);
  end;
  PushRoot(T);
  if Assigned(TemplateFreezeHook) and not TemplateFreezeHook(RootAt(TempTop - 1)) then begin PopRoots(1); Exit(False); end;
  if not IsObject(TemplateCache) then TemplateCache := MkPtr(NewArray(0, 16));
  { step 16: append to [[TemplateMap]], a List no script observes. The store goes into the cache's elements, not
    through [[Set]], so it reaches no index setter a script put on Array.prototype or Object.prototype }
  if Site >= ArrayLen(ObjOf(TemplateCache)) then ArraySetLength(ObjOf(TemplateCache), Site + 1);
  E := ObjOf(TemplateCache)^.Elements;
  E^.Data[Site] := RootAt(TempTop - 1);
  WriteBarrier(@E^.Hdr, E^.Data[Site]);
  Res := RootAt(TempTop - 1);
  PopRoots(1);
  Result := True;
end;

{ the immediate bitwise and shift instructions outside FastLoop: the binary operator with a Number constant }
function XBitImm(Op: TOp; VA: TValue; CI: Int32; var Res: TValue): Boolean; noinline;
const Base: array[opBitAndI..opUShrI] of TOp = (opBitAnd, opBitOr, opBitXor, opShl, opShr, opUShr);
begin
  Result := ArithSlow(Base[Op], VA, MkInt(CI), Res);
end;

{ new F: PrototypeForConstruct, and the prototype property's slot cached when it is an own data property }
function XCtorProto(T: PFuncTemplate; F: TValue; var Proto: TValue): Boolean; noinline;
var S: Integer; O: PObj;
begin
  PushRoot(F);
  Result := PrototypeForConstruct(F, Proto);
  O := ObjOf(RootAt(TempTop - 1));
  PopRoots(1);
  if not Result then Exit;
  S := ShapeLookup(O^.Shape, AtomPrototype);
  if (S >= 0) and ((O^.Shape^.PFlags[S] and pfAccessor) = 0) and not O^.Shape^.IsDict then
  begin
    T^.CtorFnShape := O^.Shape;
    T^.CtorProtoSlot := S;
  end;
end;

{ opNew: the instance field initializer of the constructor whose frame was just pushed, as a frame above it (a
  native or missing one: RunFieldInit now, before the body). The constructor is read from that frame, which a
  collection updates: pushing the frame can allocate (an arguments object, a rest array), and a copy taken before it
  can point at a young constructor's old place (#2641, #2655) }
function XPushFieldInit: Boolean; noinline;
var CI, J: Integer; V, C: TValue; T: PFuncTemplate;
begin
  C := FrameAt(FrameTop - 1)^.Closure;
  T := PFuncTemplate(ObjOf(C)^.Native);
  if Pointer(ObjOf(C)^.Shape) = T^.FIShape then CI := T^.FISlot
  else
  begin
    CI := ShapeLookup(ObjOf(C)^.Shape, AtomFieldInit);
    if not ObjOf(C)^.Shape^.IsDict then
    begin
      T^.FIShape := ObjOf(C)^.Shape;
      T^.FISlot := CI;
    end;
  end;
  if CI < 0 then Exit(True);
  V := GetSlot(ObjOf(C), CI);
  if not IsObject(V) or (ObjOf(V)^.OKind <> okFunction) then
    Exit(RunFieldInit(C, VStack[FrameAt(FrameTop - 1)^.Base]));
  J := FrameAt(FrameTop - 1)^.Base + FrameAt(FrameTop - 1)^.Tpl^.MaxRegs;
  if J < StackTop then J := StackTop;
  Result := PushBytecodeFrame(ObjOf(V), VStack[FrameAt(FrameTop - 1)^.Base], @VStack[J + 1], 0, J, 0, VUndefined);
end;

{ 13.3.7.1 SuperCall in the running frame (A its register, the arguments at A + 2, Argc of them) with a bytecode
  parent VA: the parent's [[Construct]] (10.2.2) as Construct's, its frame pushed as Kind 5 instead of run in a
  nested Execute (this from new.target's prototype, unbound for a derived parent; the parent's field
  initializer's frame above it); the Kind 5 return binds this (XSuperReturn). 1 pushed, 0 for Construct (a
  constructor it rejects), -1 a throw pending (from the parent's frame when it was pushed) }
function XSuperPush(VA: TValue; A, Argc: Integer): Integer; noinline;
var Fr: PFrame; T: PFuncTemplate; Proto, NT, This: TValue; ThisO: PObj; Base: Integer;
begin
  Fr := FrameAt(FrameTop - 1);
  T := PFuncTemplate(ObjOf(VA)^.Native);
  if T^.IsArrow or (T^.IsMethod and not T^.IsClassCtor) or T^.IsGenerator or T^.IsAsync then Exit(0);
  NT := Fr^.NewTarget;
  Base := Fr^.Base + A + 1;
  if T^.IsDerived then This := VHole
  else
  begin
    PushRoot(VA); PushRoot(NT);
    if not PrototypeForConstruct(NT, Proto) then begin PopRoots(2); Exit(-1); end;
    if not IsObject(Proto) and not DefaultConstructProto(RootAt(TempTop - 2), RootAt(TempTop - 1), Proto) then
    begin
      PopRoots(2);
      Exit(-1);
    end;
    PushRoot(Proto);
    ThisO := NewObject(RootShapeFor(RootAt(TempTop - 1)), Max(4, T^.ExpectedProps), okPlain);
    VA := RootAt(TempTop - 3); NT := RootAt(TempTop - 2);
    PopRoots(3);
    This := MkPtr(ThisO);
  end;
  VStack[Base] := This;
  if not PushBytecodeFrame(ObjOf(VA), This, @VStack[Base + 1], Argc, Base - 1, 5, NT) then Exit(-1);
  { the frame holds the parent: read it there (pushing the frame can collect) }
  if not T^.IsDerived and Assigned(T^.FieldInit) and not XPushFieldInit then Exit(-1);
  Result := 1;
end;

{ super() in frame Fr, its register A, has constructed this: the registers past A are done with (a call's register
  is the top one in use, and the ones past it are the call's), and the field initializers, which run before the
  instruction ends, can collect }
procedure SuperCallDone(Fr: PFrame; A: Integer);
begin
  if Fr^.Tpl^.MaxRegs > A + 1 then FillUndef(@VStack[Fr^.Base + A + 1], Fr^.Tpl^.MaxRegs - A - 1);
end;

{ a Kind 5 frame (XSuperPush's) returned V, the parent's constructed object; FrameTop is past it, Fr its record:
  13.3.7.1 SuperCall steps 7-11 in the frame that called super, BindThisValue (a second super() throws), the
  result in the call's register, then that constructor's field initializers (as RunFieldInit). Returns the new
  top frame (FrameAt(FrameTop - 1)), or nil on a throw. FastLoop takes the frame from here and does not compute
  FrameAt(FrameTop - 1) itself after the call: that statement is where FPC 3.3.1+14 on aarch64-darwin reused the
  register holding InjectThrow's address (#2715; docs/engine/README.md, Working rules). }
function XSuperReturn(Fr: PFrame; V: TValue): PFrame; noinline;
var CF: PFrame;
begin
  CF := FrameAt(FrameTop - 1);
  if VStack[CF^.Base] <> VHole then
  begin
    ThrowError('ReferenceError', 'Super constructor may only be called once');
    Exit(nil);
  end;
  VStack[CF^.Base] := V;
  VStack[Fr^.RetIdx] := V;
  { (the parent's frame lay in those registers past the call's: its this, arguments and own registers) }
  SuperCallDone(CF, Fr^.RetIdx - CF^.Base);
  if not XPushFieldInit then Exit(nil);
  Result := FrameAt(FrameTop - 1);
end;

{ FastLoop's opSuperCall (A its register, Argc arguments at A + 2, C 1 when the super constructor was read
  into A + 1 before them): XSuperPush's result for a bytecode parent, 0 (Execute's) for anything else }
function XFastSuper(A, Argc, C: Integer; Spread: Boolean): Integer; noinline;
var Fr: PFrame; VA, V: TValue; T: PFuncTemplate; O: PObj; J: Integer;
begin
  if MultiRealm then Exit(0);
  Fr := FrameAt(FrameTop - 1);
  if C = 1 then VA := VStack[Fr^.Base + A + 1] else VA := ObjOf(Fr^.Closure)^.Shape^.Proto;
  if not IsObject(VA) or (ObjOf(VA)^.OKind <> okFunction) or not IsConstructorV(VA) then Exit(0);
  T := PFuncTemplate(ObjOf(VA)^.Native);
  if T^.IsArrow or (T^.IsMethod and not T^.IsClassCtor) or T^.IsGenerator or T^.IsAsync then Exit(0);
  if Spread then
  begin
    { super(...args): the array in A + 2 spread into the registers from there (as Execute), once nothing can
      send the call back to Execute }
    O := ObjOf(VStack[Fr^.Base + A + 2]);
    Argc := ArrayLen(O);
    if StackShort(Fr^.Base + A + 2 + Argc + 4) then Exit(0);
    for J := 0 to Argc - 1 do
    begin
      V := O^.Elements^.Data[J];
      if V = VHole then V := VUndefined;
      VStack[Fr^.Base + A + 2 + J] := V;
    end;
  end;
  if StackTop < Fr^.Base + A + 2 + Argc then StackTop := Fr^.Base + A + 2 + Argc;
  Result := XSuperPush(VA, A, Argc);
end;

{ the slow path of the immediate adds: opAddI is binary + (a string concatenates, a BigInt throws), opSubI binary
  - (C is the negated constant), opIncI ++ and -- (ToNumeric, then a BigInt steps by C) }
function XAddImmSlow(Op: TOp; VA: TValue; CI: Integer; var Res: TValue): Boolean; noinline;
begin
  case Op of
    opAddI: Result := AddNumbersSlow(VA, MkInt(CI), Res);
    opSubI: Result := ArithSlow(opSub, VA, MkInt(-CI), Res);
  else
    begin
      if not ToNumericV(VA, VA) then Exit(False);
      if IsBigInt(VA) then Res := XBigAddInt(VA, CI) else Res := MkNumber(NumOf(VA) + CI);
      Result := True;
    end;
  end;
end;

function XBigNegate(V: TValue): TValue; noinline;
begin
  Result := BigToValue(ValueToBig(V).Negate);
end;

{ the instructions FastLoop has a fast path for: Execute calls it only before one of them }
var
  FastOp: array[0..255] of Boolean;
  {$IFDEF GOCCIA_BAILSTATS}BailCounts: array[0..255] of Int64; FastOpI: Integer;{$ENDIF}
  {$IFDEF GOCCIA_JITSTATS}{$IFNDEF GOCCIA_BAILSTATS}FastOpI: Integer;{$ENDIF}{$ENDIF}

procedure InitFastOps;
const
  Ops: array[0..88] of TOp = (opSuperCall, opSuperCallV, opClosure, opNew, opNewObj, opDefProp, opIterNext, opYield, opNop, opMov, opLoadK, opLoadI, opLoadUndef, opLoadNull, opLoadTrue, opLoadFalse,
    opLoadHole, opGetUpv, opSetUpv, opModGet, opModGetC, opModGetUC, opModGetU, opGetProp, opGetLength, opGetMethod, opSetProp, opGetElem, opSetElem, opAdd, opAddI, opSubI, opIncI, opBitAndI, opBitOrI, opBitXorI, opShlI, opShrI, opUShrI, opCheckHole, opGetGlobal, opInstanceof, opSub,
    opMul, opDiv, opMod, opShr, opUShr, opBitAnd, opBitOr, opBitXor, opShl, opNeg, opBitNot, opNot, opSEq, opSNe,
    opLt, opLe, opGt, opGe, opJmp, opJT, opJF, opJNullish, opJNotNullish, opJUndef, opJNotUndef, opJNLt, opJNLe,
    opJNGt, opJNGe, opJNSEq, opJSEq, opCall, opRet, opRetUndef, opToNum, opToNumeric, opEq, opNe, opTypeof, opDefField,
    opDefFieldC, opDefEnumMember, opSetGlobal, opHasGlobalRef, opSetGlobalRef, opArgCount);
var Op: TOp;
begin
  for Op in Ops do FastOp[Ord(Op)] := True;
end;

{ The hot instructions' fast paths, in a function small enough for FPC to keep its loop variables in registers.
  FPC spills whole live ranges and picks the variable with the most interferences, so in Execute, whose size
  gives the dispatch variables the most, PC, R and Code live in memory: every instruction loads and stores them,
  and PC's store-to-load chain bounds the dispatch rate. FastLoop runs from PC until an instruction it does not
  handle, or whose fast path does not apply, and returns that instruction's PC before doing any of it: Execute
  runs it. Each case is Execute's fast path for the instruction. FastLoop calls little (a call would make the
  loop variables compete for the callee-saved registers), out of line (XFastNative, XFastNativeGetter). Where it
  allocates or calls a native, which can collect, no local holds a cell across it: the registers are roots up to
  StackTop and every instruction reads them afresh. Fr is the running frame (its closure's upvalue array is read through it: a collection in Execute
  can move the array). A store the write barrier would have to remember is left to Execute.
  A call of a plain bytecode function and its return run here too, so a call does not end the fast path.
  FastLoop then returns -1: the frame it stopped in is no longer Execute's, and its PC is in the frame record.
  It never returns from StopFrame, the frame Execute was entered for. }
{ StrEquals without a call, for FastLoop: lengths, atoms, hashes, then the characters }
function FastStrEquals(A, B: PStr): Boolean; inline;
var P, Q: PWideChar; N: Integer;
begin
  if A^.Len <> B^.Len then Exit(False);
  if (A^.Atom <> nil) and (A^.Atom = B^.Atom) then Exit(True);
  if (A^.Hash <> 0) and (B^.Hash <> 0) and (A^.Hash <> B^.Hash) then Exit(False);
  P := StrChars(A);
  Q := StrChars(B);
  for N := 0 to A^.Len - 1 do
    if P[N] <> Q[N] then Exit(False);
  Result := True;
end;

{ FastLoop's opHasGlobalRef and opSetGlobal, out of line for its registers: whether the global object still has the
  cached shape, so the name is there; and the store to its cached slot }
function FastHasGlobal(IC: PPropIC): Boolean; noinline;
begin
  Result := ObjOf(GlobalObj)^.Shape = IC^.Shape;
end;

function FastSetGlobal(IC: PPropIC; V: TValue): Boolean; noinline;
var O: PObj;
begin
  O := ObjOf(GlobalObj);
  Result := O^.Shape = IC^.Shape;
  if Result then SetSlot(O, IC^.Slot, V);
end;

{ FastLoop's opGetElem past its fast paths, as Execute's: GetElemV, its result in Dst^ }
function XFastGetElem(VA, VB: TValue; Dst: PValue): Boolean; noinline;
var V: TValue;
begin
  Result := GetElemV(VA, VB, V);
  if Result then Dst^ := V;
end;

{ FastLoop's opGetProp on an object its IC misses, as Execute's: an accessor entry's getter, else ICGetMiss }
function XFastGetPropMiss(IC: PPropIC; O: PObj; VB: TValue; Dst: PValue): Boolean; noinline;
var V: TValue; J: Integer;
begin
  J := ICAccGet(IC, O, VB, V);
  if J = 0 then Exit(False);
  if J <> 1 then
    if not ICGetMiss(IC, O, VB, V) then Exit(False);
  Dst^ := V;
  Result := True;
end;

{$IF TA_WATCHED_KINDS <> TAKindCount}{$ERROR Goccia.Core's TA_WATCHED_KINDS must equal Goccia.Typed's TAKindCount}{$ENDIF}
procedure RecordTypedArrayIntrinsics(Root: TValue; const KindProtos: array of TValue);
var I: Integer;
begin
  TAWatched[0] := Root;
  for I := 0 to Min(High(KindProtos), TA_WATCHED_KINDS - 1) do TAWatched[1 + I] := KindProtos[I];
end;

function TAProtoPristine(O: PObj): Boolean; inline;
begin
  Result := O^.Shape^.Proto = TAWatched[1 + TAKind(O)];
end;

{ A native call runs with StackTop lowered to its last argument (Lo), so the frames it makes reuse the caller's
  registers above that, which are dead at the call. A collection meanwhile neither scans nor updates them, and
  clears the pointers among them (ClearDeadPastStackTop), so none is stale once StackTop is back at Top; what the
  call's frames wrote there after the last collection would still be scanned as the caller's registers, keeping
  it alive, so a call that collected leaves them undefined. Epoch: the collections counted before the call. }
procedure ClearDeadAfterNative(Lo, Top, Epoch: Integer); inline;
begin
  if (Epoch <> GCEpochNow) and (Top > Lo) then FillQWord(VStack[Lo], Top - Lo, VUndefined);
end;

{ opNew's [[Construct]] of a native or other non-bytecode constructor, its arguments in the registers at Args (the
  constructor two below, the this slot one below, which such a construction leaves unused): as a native's call, the
  registers past the arguments are dead while it runs (a collection does not scan them, and they are cleared after
  one), and so is the this slot }
function ConstructInPlace(Callee: TValue; Args: PValue; Argc: Integer; NewTarget: TValue; var Res: TValue): Boolean;
var SavedTop, Lo, Epoch: Integer;
begin
  PValue(Args)[-1] := VUndefined;
  Lo := Integer((PtrUInt(Args) - PtrUInt(VStack)) div SizeOf(TValue)) + Argc;
  SavedTop := StackTop;
  StackTop := Lo;
  Epoch := GCEpochNow;
  Result := Construct(Callee, Args, Argc, NewTarget, Res);
  ClearDeadAfterNative(Lo, SavedTop, Epoch);
  StackTop := SavedTop;
end;

{ FastLoop's call of a native function O (as Execute's opCall): its result in R[A]; False with its throw pending.
  Apart from FastLoop, whose register allocation the call's work would spoil }
function XFastNative(O: PObj; R: PValue; A: NativeInt; I: QWord; Fr: PFrame): Boolean; noinline;
var Argc, SavedTop, NP, Epoch: Integer; V: TValue;
begin
  Argc := (I shr 24) and $FFFF;
  if (I shr 40) and 1 <> 0 then R[A + 1] := VUndefined;
  SavedTop := StackTop;
  StackTop := Fr^.Base + A + 2 + Argc;
  Epoch := GCEpochNow;
  V := VUndefined;
  PushRoot(CurNewTarget);   { a plain call: the native must not see an outer new.target }
  CurNewTarget := VUndefined;
  NP := TempTop;
  NativeData := O^.Pad and MAX_NATIVE_DATA;
  NativeSelf := MkPtr(O);
  Result := TNativeFn(O^.Native)(@R[A + 1], Argc, V);
  if RootCheck and (TempTop <> NP) then
  begin
    XReportRootImbalance(O, TempTop - NP, Result, Fr^.Tpl);
    StopOnEngineCheck('native root balance');
  end;
  CurNewTarget := RootAt(TempTop - 1);
  PopRoots(1);
  ClearDeadAfterNative(Fr^.Base + A + 2 + Argc, SavedTop, Epoch);
  StackTop := SavedTop;
  if Result then R[A] := V;
end;

{ ToInt32 (7.1.6) of a double QuickInt32 leaves (|D| >= 2^53, an integer, or NaN or an infinity, 0): its low
  32 bits, from the mantissa shifted to the units }
function BigDoubleToInt32(V: TValue): Int32; noinline;
var E: Integer; L: UInt32;
begin
  E := Integer((V shr 52) and $7FF) - 1075;   { the weight of the mantissa's last bit: 2^E }
  if (E < 0) or (E >= 32) then Exit(0);
  L := UInt32(((V and $000FFFFFFFFFFFFF) or $0010000000000000) shl E);
  if (V shr 63) <> 0 then L := UInt32(0) - L;
  Result := Int32(L);
end;

{ opClosure, in every tier: the closure of the running frame's child template Idx in R[A], which holds its old value
  until the closure is made (Goccia.GCLive.inc's last writes) }
procedure XFastClosure(Fr: PFrame; R: PValue; A: NativeInt; Idx: Integer); noinline;
var T: PFuncTemplate; NP, J, NP2: Integer; Ups: PValueArray; V: TValue; O: PObj; Shape: PShape;
begin
  T := Fr^.Tpl^.Children[Idx];
  NP := Length(T^.Upvals);
  { the captures first (an open upvalue may allocate), held as roots; then both cells in one bump (NewClosure's
    shape and fields), else the cells one at a time }
  if not GCVerify and (NP <= 16) then
  begin
    for J := 0 to NP - 1 do
      if T^.Upvals[J].FromParentLocal then PushRoot(FindOrOpenUpval(Fr^.Base + T^.Upvals[J].Index))
      else PushRoot(PValueArray(PtrOf(ObjOf(Fr^.Closure)^.Aux2))^.Data[T^.Upvals[J].Index]);
    if not (T^.IsGenerator or T^.IsAsync) or (GenFunctionShape = nil) then Shape := FunctionShape
    else if T^.IsGenerator and T^.IsAsync then Shape := AsyncGenFunctionShape
    else if T^.IsGenerator then Shape := GenFunctionShape
    else Shape := AsyncFunctionShape;
    O := NewClosurePair(Shape, NP, Ups);
    if O = nil then
    begin
      { (a collection while the cells are made: the captures are roots) }
      if NP > 0 then
      begin
        Ups := NewValueArray(NP);
        Ups^.Len := NP;
        PushRoot(MkPtr(Ups));
        O := NewObject(Shape, 3, okFunction);
        Ups := PValueArray(PtrOf(RootAt(TempTop - 1)));
        PopRoots(1);
      end
      else O := NewObject(Shape, 3, okFunction);
    end;
    if NP > 0 then
    begin
      { (the array is no older than the object: young values need no barrier in either) }
      for J := 0 to NP - 1 do Ups^.Data[J] := RootAt(TempTop - NP + J);
      PopRoots(NP);
      if (Ups^.Hdr.Flags and cfOld) <> 0 then
        for J := 0 to NP - 1 do WriteBarrier(@Ups^.Hdr, Ups^.Data[J]);
      O^.Aux2 := MkPtr(Ups);
      if (O^.Hdr.Flags and cfOld) <> 0 then WriteBarrier(@O^.Hdr, O^.Aux2);
    end;
    O^.Native := T;
    O^.Pad := UInt32(CurRealm) shl REALM_SHIFT;
    if T^.IsArrow then O^.OFlags := O^.OFlags or 4;
    O^.Slots[0] := MkInt(T^.Length);
    O^.Slots[1] := MkPtr(T^.Name);
    R[A] := MkPtr(O);
    Exit;
  end;
  if NP > 0 then
  begin
    Ups := NewValueArray(NP);
    Ups^.Len := NP;
    PushRoot(MkPtr(Ups));   { while upvalues allocate }
    for J := 0 to NP - 1 do
    begin
      NP2 := GCMinorCount;
      if T^.Upvals[J].FromParentLocal then V := FindOrOpenUpval(Fr^.Base + T^.Upvals[J].Index)
      else V := PValueArray(PtrOf(ObjOf(Fr^.Closure)^.Aux2))^.Data[T^.Upvals[J].Index];
      if GCVerify and not NurseryCellOK(RootAt(TempTop - 1)) then
      begin
        XReportBadUps(J, NP2, Fr^.Base, Fr^.Tpl);
        StopOnEngineCheck('captured register');
      end;
      ValueArrayStore(PValueArray(PtrOf(RootAt(TempTop - 1))), J, V);
    end;
    O := NewClosure(T, RootAt(TempTop - 1));
    PopRoots(1);
  end
  else
    O := NewClosure(T, VUndefined);
  R[A] := MkPtr(O);
end;

{ FastLoop's opNew (as Execute's, which takes anything else): 0 for Execute; 1 a built-in constructor's result in
  R[A]; 2 a base constructor's frame pushed (10.2.2 [[Construct]]: this from the template's caches of the
  prototype slot and its root shape; the field initializer's frame above it, step 6.b) with StackTop set; -1 a
  throw pending (from the constructor's frame when it was pushed). The caller saved the frame's PC. }
function XFastNew(R: PValue; A: NativeInt; Argc: Integer): Integer; noinline;
var VA, V: TValue; O: PObj; T: PFuncTemplate; Base, J: Integer; Fr: PFrame;
begin
  VA := R[A];
  if not IsObject(VA) or MultiRealm then Exit(0);
  O := ObjOf(VA);
  if (O^.OKind = okNative) and ((O^.OFlags and 32) <> 0) then
  begin
    V := VUndefined;
    if not ConstructInPlace(VA, @R[A + 2], Argc, VA, V) then Exit(-1);
    R[A] := V;
    Exit(1);
  end;
  if O^.OKind <> okFunction then Exit(0);
  T := PFuncTemplate(O^.Native);
  if T^.IsArrow or (T^.IsMethod and not T^.IsClassCtor) or T^.IsGenerator or T^.IsAsync then Exit(0);
  Fr := FrameAt(FrameTop - 1);
  Base := Fr^.Base + A + 1;
  if StackTop < Base + 1 + Argc then StackTop := Base + 1 + Argc;
  if T^.IsDerived then
  begin
    { this is bound by super() }
    R[A + 1] := VHole;
    if not PushBytecodeFrame(O, VHole, @R[A + 2], Argc, Base - 1, 1, VA) then Exit(-1);
    Exit(2);
  end;
  if (Pointer(O^.Shape) <> T^.CtorFnShape) or (T^.CtorRootShape = nil) or
     (PShape(T^.CtorRootShape)^.Proto <> GetSlot(O, T^.CtorProtoSlot)) then Exit(0);
  { the arguments are roots while the new object is allocated (a collection can move the callee: read again
    from its register) }
  R[A + 1] := MkPtr(NewObject(PShape(T^.CtorRootShape), Max(4, T^.ExpectedProps), okPlain));
  VA := R[A];
  if not T^.FastCall or StackShort(Base + T^.MaxRegs) or FramesShort then
  begin
    { a rest parameter, an arguments object, not compiled yet, no room before PushBytecodeFrame has looked: its work }
    if not PushBytecodeFrame(ObjOf(VA), R[A + 1], @R[A + 2], Argc, Base - 1, 1, VA) then Exit(-1);
    if Assigned(T^.FieldInit) and not XPushFieldInit then Exit(-1);
    Exit(2);
  end;
  if Argc < T^.NumParams then J := Argc + 1 else J := T^.NumParams + 1;
  if J < T^.MaxRegs then FillUndef(@VStack[Base + J], T^.MaxRegs - J);
  EnsureFrameSlot;
  {$IFDEF CPUWASM}
  Fr := FrameAt(FrameTop);
  {$ELSE}
  Inc(Fr);
  {$ENDIF}
  Fr^.Closure := VA;
  Fr^.NewTarget := VA;
  Fr^.Tpl := T;
  Fr^.Base := Base;
  Fr^.PC := 0;   { EntryPC, as opCall's }
  Fr^.RetIdx := Base - 1;
  Fr^.Argc := Argc;
  Fr^.Kind := 1;
  Inc(FrameTop);
  if ProfilingAny then ProfPush(False);
  if StackTop < Base + T^.MaxRegs then StackTop := Base + T^.MaxRegs;   { (never below the caller's registers: a collection scans them) }
  if Assigned(T^.FieldInit) and not XPushFieldInit then Exit(-1);
  Result := 2;
end;

{ opSetProp past its cache (Execute's and FastLoop's): the store to the object or primitive in Reg^ (a register,
  read again after the store, which can collect), then the cache of an own data store or an add transition }
function XSetPropSlow(IC: PPropIC; Reg: PValue; V: TValue; Strict: Boolean): Boolean; noinline;
var VA, VB: TValue; O: PObj; CI, Majors: Integer;
begin
  VA := Reg^;
  if not IsObject(VA) then Exit(SetVS(VA, IC^.Key, V, Strict));
  O := ObjOf(VA);
  if (O^.Shape = IC^.Shape) and (O^.OKind = okPlain) and (IC^.NewShape <> nil) and ((O^.OFlags and 8) = 0) then
  begin
    { the cached add transition, its overflow slots full: grown here (the callers took every other case). Not for
      an object that is not extensible, which can have the cached shape (Object.freeze and Object.seal leave it on
      the shapes extensible objects share): the store below refuses the add (10.1.6.3 step 2.a). Only for an
      okPlain object, the kind that fills the cache: an object of another kind can have the same shape while its
      own [[Set]] is not an ordinary add (an array's length, a function's prototype not made yet, a String object's
      length, a typed array's NaN or Infinity, an arguments object's length), which the store below performs }
    AddPropertyTo(O, IC^.NewShape, V);
    if (V < DOUBLE_LIMIT) and (IC^.DblNoted = 0) then JitNoteDblStore(IC);
    Exit(True);
  end;
  CI := ShapeLookup(O^.Shape, IC^.Key);
  if (CI >= 0) and ((O^.Shape^.PFlags[CI] and (pfAccessor or pfWritable)) = pfWritable) and not O^.Shape^.IsDict and
     ((GTypeCount = 0) or (GlobalTypeCodeOf(O, IC^.Key) = 0)) then
  begin
    IC^.Shape := O^.Shape; IC^.Slot := CI; IC^.NewShape := nil; IC^.DblNoted := 0;
    SetSlot(O, CI, V);
    if (V < DOUBLE_LIMIT) and (IC^.DblNoted = 0) then JitNoteDblStore(IC);
    Exit(True);
  end;
  if CI < 0 then
  begin
    IC^.Depth := ProtoEpoch;   { an add transition is cached only if no prototype changed meanwhile }
    VB := MkPtr(O^.Shape);
    { a setter the store calls can collect: a major collection may retire VB (the object's prototype changed and
      the old one died) and free it, and a new shape can take its address }
    Majors := GCMajorCount;
    if not SetOnObjectS(VA, IC^.Key, V, Strict) then Exit(False);
    O := ObjOf(Reg^);
    { not into a dictionary: it belongs to one object (another object of VB's shape taking it would share it) }
    if (Majors = GCMajorCount) and (O^.OKind = okPlain) and not O^.Shape^.IsDict and
       (O^.Shape^.Parent = PShape(PtrOf(VB))) and (O^.Shape^.Count > 0) and
       (O^.Shape^.Keys[O^.Shape^.Count - 1] = IC^.Key) and (IC^.Depth = ProtoEpoch) and not AddICUnsafe then
    begin
      { Goccia.Core ProtoChanged forgets it when a prototype gains a setter or read-only property }
      CacheAddTransition(IC, O^.Shape);
      if (V < DOUBLE_LIMIT) and (IC^.DblNoted = 0) then JitNoteDblStore(IC);
    end;
    Exit(True);
  end;
  Result := SetOnObjectS(VA, IC^.Key, V, Strict);
end;

{ FastLoop's f.call(t, ...args) (R[A] the intrinsic call, R[A + 1] f, Argc counting t): 1 when FastLoop can run
  it once the registers are shifted, a native f or a bytecode f that FastLoop's opCall takes (FastCall, not a
  class constructor, room on the stacks, a this it needs not box); 0 for Execute }
function XFastCallCheck(R: PValue; A: NativeInt; Argc: Integer): Integer; noinline;
var VB, This: TValue; O: PObj; T: PFuncTemplate;
begin
  Result := 0;
  VB := R[A + 1];
  if not IsObject(VB) then Exit;
  O := ObjOf(VB);
  if O^.OKind = okNative then
  begin
    if O^.Native = FuncCallNative then Exit;
    Exit(1);
  end;
  if (O^.OKind <> okFunction) or ((O^.OFlags and 1) <> 0) then Exit;
  T := PFuncTemplate(O^.Native);
  if not T^.FastCall then Exit;
  if StackShort(FrameAt(FrameTop - 1)^.Base + A + 1 + T^.MaxRegs) or FramesShort then Exit;
  if Argc = 0 then This := VUndefined else This := R[A + 2];
  if not T^.IsStrict and not T^.IsArrow and not IsObject(This) and (This <> VUndefined) and (This <> VNull) then Exit;
  Result := 1;
end;

{ whether O is uncurryThis(f) for a native f other than Function.prototype.call: Function.prototype.call.bind(f) with
  no bound arguments (the preludes' captured prototype methods), which the JIT's call paths call as f.call. FastLoop
  leaves such a call to Execute: on x86_64-darwin any further code in its opCall breaks the test runner's files that
  follow a ShadowRealm's (#2232) }
function XUncurriedNative(O: PObj): Boolean; inline;
var B: PValueArray;
begin
  B := PValueArray(PtrOf(O^.Aux2));
  Result := (B^.Len = 1) and IsObject(O^.Aux1) and (ObjOf(O^.Aux1)^.OKind = okNative) and
    (ObjOf(O^.Aux1)^.Native = FuncCallNative) and IsObject(B^.Data[0]) and (ObjOf(B^.Data[0])^.OKind = okNative) and
    { f = Function.prototype.call itself: its shifted call would be one XJitCall hands back to the interpreter, which runs
      the instruction again on the shifted registers }
    (ObjOf(B^.Data[0])^.Native <> FuncCallNative);
end;

{ FastLoop's opNewObj (as Execute's): an object literal's object with room for N properties in R[A] }
procedure XFastNewObj(R: PValue; A: NativeInt; N: Integer); noinline;
begin
  R[A] := MkPtr(NewObject(RootShapeFor(ObjectProto), Max(4, N), okPlain));
end;

{ FastLoop's opDefProp (as Execute's): an object literal's data property Key on Obj. An object spread into the literal
  before it can have made it wide }
function XFastDefProp(Obj: TValue; Key: PStr; V: TValue): Boolean; noinline;
var O: PObj; CI: Integer;
begin
  Result := True;
  O := ObjOf(Obj);
  CI := ShapeLookup(O^.Shape, Key);
  if CI < 0 then
    if O^.Shape^.Count >= WIDE_SHAPE_KEYS then Result := DefineOwnChecked(Obj, Key, V, pfDefault)
    else AddProperty(O, Key, V, pfDefault)
  else if O^.Shape^.PFlags[CI] = pfDefault then SetSlot(O, CI, V)
  else DefineOwn(Obj, Key, V, pfDefault);   { replaces an accessor of the same name }
end;

{ ToInt32 of a Number (False for anything else), out of line for FastLoop's two-operand bitwise operators }
function NumToInt32(V: TValue; out I: Int32): Boolean; noinline;
begin
  if QuickInt32(V, I) then Exit(True);
  if V >= DOUBLE_LIMIT then Exit(False);
  I := BigDoubleToInt32(V);
  Result := True;
end;

{ FastLoop's call of a native getter O on This (an accessor property's [[Get]] of Key, as ICAccGet's CallValue):
  its result in Dst^; False with its throw pending. The caller checked the stack has room for the receiver }
function XFastNativeGetter(O: PObj; This: TValue; Dst: PValue; Key: PStr): Boolean; noinline;
var SavedTop, NP: Integer; V: TValue;
begin
  { (a getter shared by keys, %ThrowTypeError% for caller and arguments, tells them apart by it) }
  AccessorGetKey := Key;
  SavedTop := StackTop;
  VStack[SavedTop] := This;
  StackTop := SavedTop + 1;
  V := VUndefined;
  PushRoot(CurNewTarget);   { a plain call: the native must not see an outer new.target }
  CurNewTarget := VUndefined;
  NP := TempTop;
  NativeData := O^.Pad and MAX_NATIVE_DATA;
  NativeSelf := MkPtr(O);
  Result := TNativeFn(O^.Native)(@VStack[SavedTop], 0, V);
  if RootCheck and (TempTop <> NP) then
  begin
    XReportRootImbalance(O, TempTop - NP, Result, nil);
    StopOnEngineCheck('native root balance');
  end;
  CurNewTarget := RootAt(TempTop - 1);
  PopRoots(1);
  StackTop := SavedTop;
  if Result then Dst^ := V;
end;

{ a bytecode file's instruction whose operand is not the kind it requires (the checks below and JH_DefField) }
function XBadOperand: Boolean; noinline;
begin
  Result := ThrowTypeError('Invalid bytecode: an instruction''s operand is not the kind it requires');
end;

function OpdDefineTarget(V: TValue; Key: PStr): Boolean; forward;

{$I Goccia.Jit.inc}

{ the floors that stand on the stack guard, after it changed: the re-entry floor, and the compiled code's own, which its
  next entry finds again }
procedure FollowStackGuard;
begin
  if ReentryFloorSet then SetReentryFloor;
  {$IFDEF GOCCIA_JIT}JitDepthMax := 0;{$ENDIF}
end;

procedure SetNativeStackReserve(Bytes: PtrUInt);
begin
  StackGuardReserve(Bytes);
  FollowStackGuard;
end;

procedure FollowNativeStack(const Stack: TNativeStack);
begin
  UseNativeStack(Stack);
  StackGuardFollow;
  FollowStackGuard;
end;

function StackLimitsNow: TStackLimits;
begin
  Result := Default(TStackLimits);
  Result.Guard := StackGuardNow;
  Result.ReentryFloor := ReentryFloor;
  Result.ReentryBackstop := ReentryBackstop;
  Result.HasReentryFloor := ReentryFloorSet;
  {$IFDEF GOCCIA_JIT}
  Result.CompiledFloor := JitStackFloor;
  Result.CompiledDepth := JitDepthMax;
  {$ENDIF}
end;

procedure RestoreStackLimits(const Limits: TStackLimits);
begin
  if not StackGuardRestore(Limits.Guard) then
  begin
    FollowStackGuard;
    Exit;
  end;
  ReentryFloor := Limits.ReentryFloor;
  ReentryBackstop := Limits.ReentryBackstop;
  ReentryFloorSet := Limits.HasReentryFloor;
  {$IFDEF GOCCIA_JIT}
  JitStackFloor := Limits.CompiledFloor;
  JitDepthMax := Limits.CompiledDepth;
  {$ENDIF}
end;

function JitInterpretThread(AOn: Boolean): Boolean;
begin
  Result := JitInterpretOnly;
  JitInterpretOnly := AOn;
  JitBlocked := JitBlockedNow;
end;

function JitRunsHere: Boolean;
begin
  Result := {$IFDEF GOCCIA_JIT}(JitEnabled = 1) and not JitBlockedNow and JitHasPlace{$ELSE}False{$ENDIF};
end;

procedure JitSetCompileThreshold(AEntries: Integer);
begin
  {$IFDEF GOCCIA_JIT}
  if GetEnvironmentVariable('GOCCIA_JIT_HOT') <> '' then Exit;
  if AEntries < 1 then AEntries := 1;
  JitHot := AEntries;
  {$ENDIF}
end;

function JitBlockedNow: Boolean;
begin
  if JitSetupDepth <> 0 then Exit(True);
  if CoverageOn then Exit(True);
  if ProfileOn then Exit(True);
  if JitInterpretOnly then Exit(True);
  {$IFDEF GOCCIA_JIT}
  { the optimizing tier charges no instructions and checks no frame bound: an engine that installed one of its
    regions runs a counted or frame-bounded run in the interpreter }
  if OptInstalled then
  begin
    if InstrCounted then Exit(True);
    if FrameLimitBase <> FRAME_MAX then Exit(True);
  end;
  {$ENDIF}
  Result := False;
end;

{ ---- a bytecode file's code (Goccia.Artifact; TFuncTemplate.Loaded): the instructions that trust a register's kind
  check it there, since the file can put anything in a register. The compiler's code always passes, so its
  templates skip the checks (FastLoop hands these instructions to Execute for a loaded template, the baseline JIT
  exits to the interpreter for them, the optimizing tier leaves such templates alone). opDefField and
  opDefEnumMember are the exception: every tier that runs one checks its receiver is an object (FastLoop inline; the
  baseline JIT inline for a field, in JH_DefField for a field's slow path and for an enum member; the optimizing
  tier's receiver guard for a field, and it does not take an enum member), so a class's field initializers and an
  enum's members keep the fast tiers. ---- }

{ a dense array (no length past its elements) }
function OpdArray(V: TValue): Boolean;
begin
  Result := IsObject(V) and (ObjOf(V)^.OKind = okArray) and ((ObjOf(V)^.OFlags and ofBigLen) = 0);
end;

{ an array ArrayPush can append to: dense, with elements, extensible }
function OpdPushArray(V: TValue): Boolean;
begin
  Result := OpdArray(V) and (ObjOf(V)^.Elements <> nil) and ((ObjOf(V)^.OFlags and 8) = 0);
end;

{ a bytecode closure (its Aux1 is its home object) }
function OpdClosure(V: TValue): Boolean;
begin
  Result := IsObject(V) and (ObjOf(V)^.OKind = okFunction);
end;

{ a class constructor's closure not yet set up (opClassSetup adds its prototype property) }
function OpdClassCtor(V: TValue): Boolean;
begin
  Result := OpdClosure(V) and PFuncTemplate(ObjOf(V)^.Native)^.IsClassCtor and
    (ShapeLookup(ObjOf(V)^.Shape, AtomPrototype) < 0);
end;

{ a private name (a key atom) }
function OpdPrivKey(V: TValue): Boolean;
begin
  Result := IsString(V) and ((PStr(PtrOf(V))^.Hdr.Extra and kfPrivate) <> 0);
end;

{ a module's cell table (okModCells) with a slot C }
function OpdModCells(V: TValue; C: Integer): Boolean;
begin
  Result := IsObject(V) and (ObjOf(V)^.OKind = okModCells) and (C >= 0) and
    (C < Integer(ModCellsOf(ObjOf(V))^.Len));
end;

{ a module's cell table whose slot C is a cell or holds none yet (opModGet reads the slot as a cell): only
  opMakeModCell and the module loader write a slot, but a file's code can make opMakeModCell store into a table
  any cell of its frame, so this stays a check }
function OpdModCell(V: TValue; C: Integer): Boolean;
var E: TValue;
begin
  Result := OpdModCells(V, C);
  if not Result then Exit;
  E := ModCellsOf(ObjOf(V))^.Data[C];
  Result := not IsPtr(E) or (PCell(PtrOf(E))^.Kind = ckUpval);
end;

{ an object a literal's or a class's raw define (AddProperty, DefineOwn) may write Key on as
  [[DefineOwnProperty]] would: an ordinary object, function or array that is extensible, with no non-configurable
  property Key }
function OpdDefineTarget(V: TValue; Key: PStr): Boolean;
var O: PObj; CI: Integer;
begin
  Result := False;
  if not IsObject(V) then Exit;
  O := ObjOf(V);
  if not (O^.OKind in [okPlain, okFunction, okArray]) or ((O^.OFlags and 8) <> 0) then Exit;
  CI := ShapeLookup(O^.Shape, Key);
  Result := (CI < 0) or ((O^.Shape^.PFlags[CI] and pfConfigurable) <> 0);
end;

{ an object a class's computed method or accessor may be defined on: an ordinary object, function or array that is
  extensible. A non-configurable property of that name is the instruction's own TypeError, as in compiled code. }
function OpdDefineObject(V: TValue): Boolean;
var O: PObj;
begin
  Result := False;
  if not IsObject(V) then Exit;
  O := ObjOf(V);
  Result := (O^.OKind in [okPlain, okFunction, okArray]) and ((O^.OFlags and 8) = 0);
end;

{ an object literal's __proto__: what [[SetPrototypeOf]] would do (an extensible ordinary object, no cycle). The walk
  ends without a count: every way to set a prototype refuses a cycle, except one behind a Proxy, where it stops }
function OpdLiteralProto(Target, Proto: TValue): Boolean;
var O: PObj; P: TValue;
begin
  Result := False;
  if not IsObject(Target) then Exit;
  O := ObjOf(Target);
  if (O^.OKind <> okPlain) or ((O^.OFlags and 8) <> 0) then Exit;
  P := Proto;
  while IsObject(P) do
  begin
    if ObjOf(P) = O then Exit;
    if ObjOf(P)^.OKind = okProxy then Break;
    P := ObjOf(P)^.Shape^.Proto;
  end;
  Result := True;
end;

{ FastLoop's cases with operands of their own. FPC gives a variable of FastLoop one place for the whole loop, for most
  of them memory, so a case that reads its operands into FastLoop's VA and VB writes them to memory and reads them
  back at once. A parameter or variable of a function inlined there lives in a register for that case only.
  Fast<Op> is R[A] := VA op VB for int32 operands, then two doubles (the numeric kernels' common case), then mixed
  numbers; False, with R[A] as it was, for any other operand, which is Execute's }
function FastAdd(VA, VB: TValue; const R: PValue; const A: NativeInt): Boolean; inline;
var Sum: Int64;
begin
  Result := True;
  if ((VA shr 48) = TAG_INT_HI) and ((VB shr 48) = TAG_INT_HI) then
  begin
    Sum := Int64(Int32(UInt32(VA))) + Int64(Int32(UInt32(VB)));
    if (Sum >= -2147483648) and (Sum <= 2147483647) then R[A] := TAG_INT or QWord(UInt32(Sum))
    else R[A] := MkDouble(Sum);
  end
  else if (VA < DOUBLE_LIMIT) and (VB < DOUBLE_LIMIT) then R[A] := MkArith(PDouble(@VA)^ + PDouble(@VB)^)
  else if IsNumber(VA) and IsNumber(VB) then R[A] := MkArith(NumOf(VA) + NumOf(VB))
  else Result := False;
end;

function FastSub(VA, VB: TValue; const R: PValue; const A: NativeInt): Boolean; inline;
var Sum: Int64;
begin
  Result := True;
  if ((VA shr 48) = TAG_INT_HI) and ((VB shr 48) = TAG_INT_HI) then
  begin
    Sum := Int64(Int32(UInt32(VA))) - Int64(Int32(UInt32(VB)));
    if (Sum >= -2147483648) and (Sum <= 2147483647) then R[A] := TAG_INT or QWord(UInt32(Sum))
    else R[A] := MkDouble(Sum);
  end
  else if (VA < DOUBLE_LIMIT) and (VB < DOUBLE_LIMIT) then R[A] := MkArith(PDouble(@VA)^ - PDouble(@VB)^)
  else if IsNumber(VA) and IsNumber(VB) then R[A] := MkArith(NumOf(VA) - NumOf(VB))
  else Result := False;
end;

function FastMul(VA, VB: TValue; const R: PValue; const A: NativeInt): Boolean; inline;
var Sum: Int64;
begin
  Result := True;
  if ((VA shr 48) = TAG_INT_HI) and ((VB shr 48) = TAG_INT_HI) then
  begin
    Sum := Int64(Int32(UInt32(VA))) * Int64(Int32(UInt32(VB)));
    { a zero product of a negative operand is -0, a double }
    if (Sum >= -2147483648) and (Sum <= 2147483647) and
       not ((Sum = 0) and ((Int32(UInt32(VA)) < 0) or (Int32(UInt32(VB)) < 0))) then
      R[A] := TAG_INT or QWord(UInt32(Sum))
    else R[A] := MkDouble(Double(Int32(UInt32(VA))) * Double(Int32(UInt32(VB))));
  end
  else if (VA < DOUBLE_LIMIT) and (VB < DOUBLE_LIMIT) then R[A] := MkArith(PDouble(@VA)^ * PDouble(@VB)^)
  else if IsNumber(VA) and IsNumber(VB) then R[A] := MkArith(NumOf(VA) * NumOf(VB))
  else Result := False;
end;

{ VA + N, N the instruction's int32 }
function FastAddI(VA: TValue; N: Integer; const R: PValue; const A: NativeInt): Boolean; inline;
var Sum: Int64;
begin
  Result := True;
  if (VA shr 48) = TAG_INT_HI then
  begin
    Sum := Int64(Int32(UInt32(VA))) + N;
    if (Sum >= -2147483648) and (Sum <= 2147483647) then R[A] := TAG_INT or QWord(UInt32(Sum))
    else R[A] := MkDouble(Sum);
  end
  else if VA < DOUBLE_LIMIT then R[A] := MkArith(PDouble(@VA)^ + N)
  else Result := False;
end;

{ VA Op VB of two numbers, 1 or 0; -1 for any other operand. Op is a constant, so each case keeps one comparison }
function FastCompare(VA, VB: TValue; const Op: TOp): Integer; inline;
begin
  if ((VA shr 48) = TAG_INT_HI) and ((VB shr 48) = TAG_INT_HI) then
    case Op of
      opLt: Result := Ord(Int32(UInt32(VA)) < Int32(UInt32(VB)));
      opLe: Result := Ord(Int32(UInt32(VA)) <= Int32(UInt32(VB)));
      opGt: Result := Ord(Int32(UInt32(VA)) > Int32(UInt32(VB)));
    else Result := Ord(Int32(UInt32(VA)) >= Int32(UInt32(VB)));
    end
  else if IsNumber(VA) and IsNumber(VB) then
    case Op of
      opLt: Result := Ord(NumOf(VA) < NumOf(VB));
      opLe: Result := Ord(NumOf(VA) <= NumOf(VB));
      opGt: Result := Ord(NumOf(VA) > NumOf(VB));
    else Result := Ord(NumOf(VA) >= NumOf(VB));
    end
  else Result := -1;
end;

{ StrictEquals: 1 or 0; -1 for two BigInts and for strings long enough to need the limits' polls }
function FastStrictEquals(VA, VB: TValue): Integer; inline;
begin
  if VA = VB then Result := Ord(not IsDouble(VA) or (PDouble(@VA)^ = PDouble(@VA)^))
  else if ((VA shr 48) = TAG_PTR_HI) and ((VB shr 48) = TAG_PTR_HI) then
  begin
    if IsString(VA) and IsString(VB) then
    begin
      if (StrOf(VA)^.Len > STR_CMP_POLL_UNITS) and (StrOf(VA)^.Len = StrOf(VB)^.Len) then Result := -1
      else Result := Ord(FastStrEquals(StrOf(VA), StrOf(VB)));
    end
    else if IsBigInt(VA) and IsBigInt(VB) then Result := -1
    else Result := 0;   { objects and symbols: the same one only }
  end
  { a double against a Number: equal by value (1 and 1.0, 0 and -0); any other pair of different bits (ints, the
    specials, a pointer and a non-pointer) differs }
  else if (VA < DOUBLE_LIMIT) or (VB < DOUBLE_LIMIT) then
    Result := Ord(IsNumber(VA) and IsNumber(VB) and (NumOf(VA) = NumOf(VB)))
  else Result := 0;
end;

{ R[A] := VA[VB] for an int32 index of an element that is there, or of a typed array over an ordinary buffer (the
  length is the view's) whose kind is read without a call; False for anything else }
function FastGetElem(VA, VB: TValue; const R: PValue; const A: NativeInt): Boolean; inline;
var O, Buf: PObj; E: PValueArray; V: TValue; I: Integer; P: PByte;
begin
  Result := False;
  if IsInt(VB) and IsObject(VA) then
  begin
    O := ObjOf(VA);
    I := IntOf(VB);
    E := O^.Elements;
    if E <> nil then
    begin
      if (I >= 0) and (I < Integer(E^.Len)) then
      begin
        V := E^.Data[I];
        if V <> VHole then begin R[A] := V; Result := True; end;
      end;
    end
    else if (O^.OKind = okTypedArray) and (I >= 0) and (I < Int32(UInt32(O^.Aux2))) then
    begin
      Buf := ObjOf(O^.Aux1);
      if (Buf^.OFlags and bfNoCellRead) = 0 then
      begin
        P := @PBytes(PtrOf(Buf^.Aux1))^.Data[0] + O^.Pad;
        Result := True;
        case O^.OFlags shr 4 of
          taInt8: R[A] := MkInt(PShortInt(P)[I]);
          taUint8, taUint8C: R[A] := MkInt(P[I]);
          taInt16: R[A] := MkInt(PSmallInt(P)[I]);
          taUint16: R[A] := MkInt(PWord(P)[I]);
          taInt32: R[A] := MkInt(PLongInt(P)[I]);
          taUint32: R[A] := MkNumber(PLongWord(P)[I]);
          taFloat32: R[A] := MkNumber(PSingle(P)[I]);
          taFloat64: R[A] := MkNumber(PDouble(P)[I]);
        else Result := False;
        end;
      end;
    end;
  end;
end;

{ an array iterator's step, It the register that holds it with its next method behind it: the element in R[A]; False
  when it is another iterator, at its end or at a hole }
function FastArrayNext(It: PValue; const R: PValue; const A: NativeInt): Boolean; inline;
var O, List: PObj; E: PValueArray; V: TValue; I: Integer;
begin
  Result := False;
  V := It[0];
  if IsObject(V) and (It[1] = ArrayIterNextFn) then
  begin
    O := ObjOf(V);
    if (O^.OKind = okIterator) and (O^.OFlags = 0) then
    begin
      V := O^.Aux1;
      if IsObject(V) then
      begin
        List := ObjOf(V);
        E := List^.Elements;
        I := IntOf(O^.Aux2);
        if (E <> nil) and ((List^.OFlags and 64) = 0) and (List^.OKind in [okArray, okArguments]) and
           (I < Integer(E^.Len)) then
        begin
          V := E^.Data[I];
          if V <> VHole then
          begin
            R[A] := V;
            O^.Aux2 := MkInt(I + 1);
            Result := True;
          end;
        end;
      end;
    end;
  end;
end;

{$I Goccia.FastLoop.inc}

{$IFDEF GOCCIA_NO_THREADS}
{ a run under a deadline counts its instructions here (CountForDeadline), so counted runs get a fast loop too.
  Where a timer thread keeps the deadline, only an instruction limit or a measurement counts, and Execute runs it }
{$DEFINE GOCCIA_FASTLOOP_COUNTS}
{$I Goccia.FastLoop.inc}
{$UNDEF GOCCIA_FASTLOOP_COUNTS}
{$ENDIF}

{ Execute's frame Fr runs in its function's realm }
procedure SyncFrameRealm(Fr: PFrame); noinline;
begin
  if IsObject(Fr^.Closure) and (ObjOf(Fr^.Closure)^.OKind = okFunction) and
     (FnRealm(ObjOf(Fr^.Closure)) <> CurRealm) then
    SwitchRealm(FnRealm(ObjOf(Fr^.Closure)));
end;

{ 10.2.2 [[Construct]] steps 10-12 of a derived constructor: its errors come after the caller's context is
  restored, so from the caller's realm (Kind 0 the TypeError of a non-object result, 1 the ReferenceError of an
  uninitialized this; EntryRealm the realm Execute was called from) }
procedure XThrowConstructResult(Kind, StopFrame, EntryRealm: Integer); noinline;
var R0, RC: Integer;
begin
  R0 := CurRealm;
  RC := R0;
  if MultiRealm then
    if (FrameTop - 1 > StopFrame) and IsObject(FrameAt(FrameTop - 2)^.Closure) and
       (ObjOf(FrameAt(FrameTop - 2)^.Closure)^.OKind = okFunction) then RC := FnRealm(ObjOf(FrameAt(FrameTop - 2)^.Closure))
    else if FrameTop - 1 = StopFrame then RC := EntryRealm;
  SwitchRealm(RC);
  if Kind = 0 then ThrowTypeError('Derived constructors may only return object or undefined')
  else ThrowError('ReferenceError', 'Must call super constructor in derived class before accessing ''this'' or returning from derived constructor');
  SwitchRealm(R0);
end;

{ opIntrinsic: Intrinsics[Idx](Args[0], ..., Args[Argc - 1]) }
{ 14.7.5.9 EnumerateObjectProperties, as its informative definition reads it: at its turn a key is visited when
  the first object on the chain with the key as an own property (V's own keys first) has it enumerable. A key
  deleted before its turn is left out (the spec requires it), and so is one made non-enumerable; one whose own
  shadow was deleted is visited from the prototype that has it. A proxy is asked for the key's descriptor and, when
  it has none, for its prototype }
function ForInVisit(Key, Obj: TValue; var Res: TValue): Boolean;
var O: PObj; P: TValue; K: PStr; S, Steps: Integer; Idx: Int64; V: TValue; Flags: Byte; Found: Boolean;
begin
  if not IsString(Key) or not IsObject(Obj) then
  begin
    Res := VFalse;
    Exit(True);
  end;
  Steps := 0;
  if not AtomizeChecked(StrOf(Key), K) then Exit(False);
  P := Obj;
  while IsObject(P) do
  begin
    O := ObjOf(P);
    if O^.OKind = okProxy then
    begin
      if not PollInterrupt then Exit(False);
      PushRoot(P);
      if not ProxyCheckHook(7, P, K, Res) then begin PopRoots(1); Exit(False); end;
      P := RootAt(TempTop - 1);
      PopRoots(1);
      if Res <> VUndefined then Exit(True);
      Inc(Steps);
      if Steps > MAX_PROXY_STEPS then Exit(ThrowError('RangeError', 'Maximum call stack size exceeded'));
      if not GetProtoHook(P, P) then Exit(False);
      Continue;
    end;
    if O^.OKind = okModuleNS then
    begin
      Result := HasPropertyV(P, K, Found);
      Res := MkBool(Found);
      Exit;
    end;
    if (O^.OKind = okTypedArray) and IndexFromString(K, Idx) then
    begin
      Res := MkBool(Idx < TALength(O));
      Exit(True);
    end;
    { 10.4.3.5 StringGetOwnProperty: a String object's character indices are enumerable }
    if (O^.OKind = okStringObj) and IsString(O^.Aux1) and IndexFromString(K, Idx) and
       (Idx < StrOf(O^.Aux1)^.Len) then
    begin
      Res := VTrue;
      Exit(True);
    end;
    if (O^.Elements <> nil) and IndexFromString(K, Idx) and (Idx < O^.Elements^.Len) and
       (O^.Elements^.Data[Idx] <> VHole) then
    begin
      Res := VTrue;
      Exit(True);
    end;
    S := ShapeLookup(O^.Shape, K);
    if S >= 0 then
    begin
      Res := MkBool((O^.Shape^.PFlags[S] and pfEnumerable) <> 0);
      Exit(True);
    end;
    Flags := 0;
    if OwnVirtual(O, K, V, Flags) then
    begin
      Res := MkBool((Flags and pfEnumerable) <> 0);
      Exit(True);
    end;
    P := O^.Shape^.Proto;
  end;
  Res := VFalse;
  Result := True;
end;

function XIntrinsic(Idx: Integer; Args: PValue; Argc: Integer; var Res: TValue): Boolean; noinline;
begin
  if Idx = INTRINSIC_FORIN_VISIT then Exit(ForInVisit(Args[0], Args[1], Res));
  if Idx = INTRINSIC_IS_RETCOMP then
  begin
    Res := MkBool(IsRetComp(Args[0]));
    Exit(True);
  end;
  Result := CallValue(Intrinsics[Idx], VUndefined, Args, Argc, Res);
end;

{ ---------------- coverage ---------------- }

threadvar
  { the coverage record of the source the last counter belonged to: a counter looks its file up once per source, not
    once per hit (CovFile is valid for CovTracker's CovSource) }
  CovSerial: Integer;
  CovSource: Pointer;
  CovFile: TGocciaFileCoverage;

{ the coverage record of a source's file (nil: none); out of line, as its string conversion would give CovStep an
  implicit exception frame }
function CovFileFor(Tr: TGocciaCoverageTracker; Tpl: PFuncTemplate): TGocciaFileCoverage; noinline;
begin
  Result := Tr.FileFor(Tpl^.SourceName);
end;

{ the coverage of instruction PC of frame Fr: the compiler put Istanbul's counters in the code (opCovStmt a
  statement, opCovBranch a path of a branch, opCovFn a function's body), and each counts as it runs }
procedure CovStep(Fr: PFrame; PC: Integer); noinline;
var T: PFuncTemplate; Tr: TGocciaCoverageTracker; I: QWord; Op: TOp;
begin
  T := Fr^.Tpl;
  I := T^.Code[PC];
  Op := InsOp(I);
  if (Op <> opCovStmt) and (Op <> opCovBranch) and (Op <> opCovFn) then Exit;
  Tr := TGocciaCoverageTracker.Instance;
  if (Tr = nil) or not Tr.Enabled then Exit;
  { the file of the template's source; a template of the same source as the last one reuses its record }
  if (Tr.Serial <> CovSerial) or (CovFile = nil) or (Pointer(T^.SourceName) <> CovSource) then
  begin
    CovFile := CovFileFor(Tr, T);
    CovSerial := Tr.Serial;
    CovSource := Pointer(T^.SourceName);
  end;
  case Op of
    opCovStmt: CovFile.RecordStatementHit(InsCU(I));
    opCovBranch: CovFile.RecordBranchHit(InsCU(I), InsA(I));
    opCovFn: CovFile.RecordFunctionHit(InsCU(I));
  end;
end;

{ a module binding read in its temporal dead zone (opModGet): its ReferenceError, naming it when the loader can }
procedure ThrowModTDZ(Table: TValue; Slot: Integer);
var S: UnicodeString;
begin
  S := '';
  if Assigned(ModSlotNameHook) then S := ModSlotNameHook(Table, Slot);
  if S <> '' then ThrowError('ReferenceError', 'Cannot access ''' + S + ''' before initialization')
  else ThrowError('ReferenceError', 'Cannot access an imported binding before its initialization');
end;

{ The errors of Execute whose message is put together: a string temporary in Execute itself would give each call of
  it an exception frame and a release, and a built-in enters Execute once per callback }

{ #key in V, where V is no object }
procedure XThrowPrivInPrimitive(Key: PStr; V: TValue); noinline;
begin
  ThrowTypeError('Cannot use ''in'' operator to search for ''' + StrToUnicode(Key) + ''' in ' + ValueDisplayText(V));
end;

{ yield* into an iterator whose throw is no function }
procedure XThrowThrowNotCallable; noinline;
begin
  ThrowTypeError(Format(SErrorIteratorMethodNotCallable, ['throw']));
end;

{ opThrowConst's (Kind is its B) }
procedure XThrowConstMessage(Kind: Integer; Text: PStr); noinline;
begin
  case Kind of
    3: ThrowError('ReferenceError', StrToUnicode(Text));
    4: ThrowTypeError(StrToUnicode(Text));
  else ThrowTypeError('Assignment to constant variable ''' + StrToUnicode(Text) + '''');
  end;
end;

function Execute(StopFrame: Integer; var Res: TValue): Boolean;
label LThrow, LReload, LNext, LDone, LBackEdge;
var
  NativeEpoch: Integer;
  Fr: PFrame;
  Tpl: PFuncTemplate;
  Code: PQWord;
  PC: Integer;
  R: PValue;
  K: PValue;
  I: QWord;
  A, B, C: Integer;
  VA, VB, V: TValue;
  O, O2: PObj;
  IC: PPropIC;
  Sum: Int64;
  D: Double;
  E: PValueArray;
  Idx: Int64;
  U, U2: PUpval;
  Ups: PValueArray;
  T: PFuncTemplate;
  CI, NP, Argc, Base, J, Cmp: Integer;
  Counted: Boolean;
  {$IFDEF GOCCIA_NO_THREADS}CountedFast: Boolean;{$ENDIF}
  Key: PStr;
  Bool: Boolean;
  H: ^THandler;
  Done: Boolean;
  Ok: Boolean;
  SavedTop: Integer;
  NP2: Integer;
  ICB: PPropIC;
  R0: Integer;
begin
  R0 := CurRealm;   { the caller's realm, restored when this returns }
  Counted := InstrCounted or CoverageOn or ProfileOn;
  {$IFDEF GOCCIA_NO_THREADS}
  CountedFast := InstrCounted and not (CoverageOn or ProfileOn);
  {$ENDIF}
LReload:
  Fr := FrameAt(FrameTop - 1);
  { the running function's realm (a call or a return crossed into another) }
  if MultiRealm then SyncFrameRealm(Fr);
  Tpl := Fr^.Tpl;
  StackTop := Fr^.Base + Tpl^.MaxRegs;
  Code := @Tpl^.Code[0];
  PC := Fr^.PC;
  R := @VStack[Fr^.Base];
  K := Tpl^.KBase;
  ICB := Tpl^.ICBase;
  if InjectThrow then
  begin
    InjectThrow := False;
    goto LThrow;
  end;
  {$IFDEF GOCCIA_JIT}
  { a counted run's way into compiled code, which charges its own instructions (FastLoop's way in, which a counted run
    does not take): on entering a frame, and returning or throwing into one }
  if Counted and (JitEnabled = 1) and not JitBlocked and JitWorthRun(Tpl) then
  begin
    PC := XJitRun(Fr, PC);
    if PC < 0 then
    begin
      InjectThrow := True;
      goto LReload;
    end;
  end;
  {$ENDIF}
  while True do
  begin
    if Counted then
    begin
      {$IF defined(GOCCIA_NO_THREADS) and not defined(GOCCIA_OPSTATS)}
      if CountedFast and FastOp[Code[PC] and $FF] then
      begin
        PC := FastLoopCounted(Code, PC, R, K, ICB, Fr, StopFrame);
        if PC < 0 then goto LReload;
      end;
      {$ENDIF}
      if CoverageOn then CovStep(Fr, PC);
      if ProfileOn then ProfStepHook(Fr, PC);
      { an instruction limit: every instruction here but those FastLoopCounted ran and charged }
      if InstrCounted then
      begin
        if not ChargeInstruction then
        begin
          Fr^.PC := PC + 1;
          XAbort(2);
          goto LThrow;
        end;
      end;
    end
    {$IFNDEF GOCCIA_OPSTATS}
    else if FastOp[Code[PC] and $FF] then
    begin
      PC := FastLoop(Code, PC, R, K, ICB, Fr, StopFrame);
      if PC < 0 then goto LReload;
    end
    {$ENDIF};
    I := Code[PC];
    A := PWord(PByte(@Code[PC]) + 1)^;
    Inc(PC);
    Fr^.PC := PC;
    {$IFDEF GOCCIA_OPSTATS}Inc(OpCounts[I and $FF]); Inc(PairCounts[PrevOp * 256 + (I and $FF)]); PrevOp := I and $FF;{$ENDIF}
    case TOp(I and $FF) of
      opNop, opCovStmt, opCovBranch, opCovFn: ;
      opMov: R[A] := R[(I shr 24) and $FFFF];
      opLoadK: R[A] := K[I shr 40];
      opLoadI: R[A] := MkInt(SarInt64(Int64(I), 40));
      opLoadUndef: R[A] := VUndefined;
      opLoadNull: R[A] := VNull;
      opLoadTrue: R[A] := VTrue;
      opLoadFalse: R[A] := VFalse;
      opLoadHole: R[A] := VHole;

      opGetUpv:
        begin
          Ups := PValueArray(PtrOf(ObjOf(Fr^.Closure)^.Aux2));
          U := PUpval(PtrOf(Ups^.Data[InsUpv(I)]));
          if U^.StackIndex >= 0 then R[A] := VStack[U^.StackIndex] else R[A] := U^.Value;
        end;
      opSetUpv:
        begin
          Ups := PValueArray(PtrOf(ObjOf(Fr^.Closure)^.Aux2));
          U := PUpval(PtrOf(Ups^.Data[InsUpv(I)]));
          if U^.StackIndex >= 0 then VStack[U^.StackIndex] := R[A]
          else
          begin
            U^.Value := R[A];
            WriteBarrier(@U^.Hdr, R[A]);
          end;
        end;
      opClose:
        begin
          CloseUpvals(Fr^.Base + A);
          { B > A: registers A..B-1 are dead (a catch clause's entry): cleared, so a suspended frame's saved
            registers keep nothing alive }
          B := (I shr 24) and $FFFF;
          for J := A to B - 1 do VStack[Fr^.Base + J] := VUndefined;
        end;

      opGetGlobal, opTypeofGlobal:
        begin
          IC := @Tpl^.ICs[I shr 40];
          O := ObjOf(GlobalObj);
          if O^.Shape = IC^.Shape then R[A] := GetSlot(O, IC^.Slot)
          else
          begin
            { a global lexical binding comes before the global object (9.1.1.4.1 HasBinding order); creating
              one that shadows a property forks the global object's shape, so a hit above cannot skip it }
            CI := GLexFind(IC^.Key);
            if CI >= 0 then
            begin
              { a global lexical binding is never removed: FastLoop reads its cell from the IC (Depth -2 - index) }
              IC^.Shape := nil;
              IC^.Depth := -2 - CI;
              Fr^.PC := PC;
              if not GLexGet(CI, V) then goto LThrow;   { typeof of a binding in its TDZ throws too }
              R[A] := V;
              if TOp(I and $FF) = opTypeofGlobal then R[A] := TypeofValue(R[A]);
              Continue;
            end;
            CI := ShapeLookup(O^.Shape, IC^.Key);
            if CI < 0 then
            begin
              { the global object inherits from Object.prototype: a bare hasOwnProperty resolves there }
              Fr^.PC := PC;
              if not XGlobalGetInherited(IC^.Key, TOp(I and $FF) = opTypeofGlobal, Tpl^.IsStrict, V) then goto LThrow;
              R[A] := V;
              Continue;
            end;
            if (O^.Shape^.PFlags[CI] and pfAccessor) = 0 then
            begin
              IC^.Shape := O^.Shape; IC^.Slot := CI;
              R[A] := GetSlot(O, CI);
            end
            else
            begin
              Fr^.PC := PC;
              if not GetV(GlobalObj, IC^.Key, V) then goto LThrow;
              R[A] := V;
            end;
          end;
          if TOp(I and $FF) = opTypeofGlobal then R[A] := TypeofValue(R[A]);
        end;
      opSetGlobal:
        begin
          IC := @Tpl^.ICs[I shr 40];
          O := ObjOf(GlobalObj);
          if O^.Shape = IC^.Shape then SetSlot(O, IC^.Slot, R[A])
          else
          begin
            Fr^.PC := PC;
            CI := GLexFind(IC^.Key);
            if CI >= 0 then
            begin
              if not GLexSet(CI, R[A]) then goto LThrow;
              Continue;
            end;
            CI := ShapeLookup(O^.Shape, IC^.Key);
            if (CI >= 0) and ((O^.Shape^.PFlags[CI] and (pfAccessor or pfWritable)) = pfWritable) and
               (GlobalVarType(IC^.Key) = 0) then
            begin
              { an own writable data property: cache it (the global object's dictionary shape keeps its
                identity while properties are added, and gets a new one when one is deleted or changed); a
                typed var's (strict-types) is never cached, so every store reaches GlobalTypeOK }
              IC^.Shape := O^.Shape; IC^.Slot := CI;
              SetSlot(O, CI, R[A]);
              Continue;
            end;
            if CI < 0 then
            begin
              { B = 1: this store resolves no reference }
              if not XGlobalSetInherited(IC^.Key, R[A], (I shr 24) and $FFFF = 1, Tpl^.IsStrict) then goto LThrow;
              Continue;
            end;
            if not SetVS(GlobalObj, IC^.Key, R[A], Tpl^.IsStrict) then goto LThrow;
          end;
        end;
      opDeclGlobals:
        begin
          Fr^.PC := PC;
          if not GlobalDeclInst(Tpl) then goto LThrow;
        end;
      opDefGlobalFunc:
        begin
          Fr^.PC := PC;
          if not CreateGlobalFunctionBinding(PStr(PtrOf(K[I shr 40])), R[A], ((I shr 24) and $FFFF) = 1) then goto LThrow;
        end;
      opMakeGLex: GLexCells[Tpl^.GdiLexBase + Integer(I shr 40)] := FindOrOpenUpval(Fr^.Base + A);
      opGetGLex:
        begin
          if not GLexGet(I shr 40, V) then begin Fr^.PC := PC; goto LThrow; end;
          R[A] := V;
        end;
      opSetGLex:
        if not GLexSet(I shr 40, R[A]) then begin Fr^.PC := PC; goto LThrow; end;
      opNewPrivName:
        R[A] := MkPtr(XPrivateKeyAt(Tpl, PC, PStr(PtrOf(K[I shr 40]))));
      opGetPriv:
        begin
          Fr^.PC := PC;
          if Tpl^.Loaded and not (OpdPrivKey(R[I shr 40])) then begin Fr^.PC := PC; XBadOperand; goto LThrow; end;
          if not PrivateGet(R[(I shr 24) and $FFFF], PStr(PtrOf(R[I shr 40])), V) then goto LThrow;
          R[A] := V;
        end;
      opSetPriv:
        begin
          Fr^.PC := PC;
          if Tpl^.Loaded and not (OpdPrivKey(R[I shr 40])) then begin Fr^.PC := PC; XBadOperand; goto LThrow; end;
          if not PrivateSet(R[A], PStr(PtrOf(R[I shr 40])), R[(I shr 24) and $FFFF]) then goto LThrow;
        end;
      opDefPrivField, opAddPriv:
        begin
          Fr^.PC := PC;
          CI := I shr 40;
          if TOp(I and $FF) = opAddPriv then
          begin
            Bool := (CI and ADDPRIV_ACCESSOR) <> 0;
            CI := CI and OPERAND_REG_MASK;
          end
          else Bool := False;
          if Tpl^.Loaded and not (OpdPrivKey(R[CI])) then begin Fr^.PC := PC; XBadOperand; goto LThrow; end;
          Key := PStr(PtrOf(R[CI]));
          if not IsObject(R[A]) then begin ThrowTypeError('Cannot add a private element to a primitive'); goto LThrow; end;
          if ShapeLookup(ObjOf(R[A])^.Shape, Key) >= 0 then
          begin
            if TOp(I and $FF) = opDefPrivField then
              XThrowInitTwice(Key)
            else
              ThrowTypeError('Cannot initialize private methods of class twice on the same object');
            goto LThrow;
          end;
          { non-extensible applies to private: no new private element on a non-extensible object }
          if (ObjOf(R[A])^.OKind <> okProxy) and ((ObjOf(R[A])^.OFlags and 8) <> 0) then
          begin
            ThrowTypeError('Cannot add a private element to a non-extensible object');
            goto LThrow;
          end;
          { (a base class can return one object each time, which then gets the elements of class after class) }
          if not ReserveProperty(ObjOf(R[A]), Key) then goto LThrow;
          B := (I shr 24) and $FFFF;
          if TOp(I and $FF) = opDefPrivField then AddProperty(ObjOf(R[A]), Key, R[B], pfWritable)
          else if not Bool then AddProperty(ObjOf(R[A]), Key, R[B], 0)
          else
          begin
            VB := MkPtr(NewAccessor(R[B], R[B + 1]));
            AddProperty(ObjOf(R[A]), Key, VB, pfAccessor);
          end;
        end;
      opPrivIn:
        begin
          if Tpl^.Loaded and not (OpdPrivKey(R[I shr 40])) then begin Fr^.PC := PC; XBadOperand; goto LThrow; end;
          VB := R[(I shr 24) and $FFFF];
          if not IsObject(VB) then
          begin
            Fr^.PC := PC;
            XThrowPrivInPrimitive(PStr(PtrOf(R[I shr 40])), VB);
            goto LThrow;
          end;
          if ShapeLookup(ObjOf(VB)^.Shape, PStr(PtrOf(R[I shr 40]))) >= 0 then R[A] := VTrue else R[A] := VFalse;
        end;
      opDefField, opDefFieldC, opDefEnumMember:
        begin
          Fr^.PC := PC;
          if Tpl^.Loaded and not (IsObject(R[A])) then begin Fr^.PC := PC; XBadOperand; goto LThrow; end;
          if (TOp(I and $FF) = opDefEnumMember) and Tpl^.Loaded then
          begin
            { a bytecode file's enum member: always the define itself, and the cache is neither read nor filled. The
              cached add transition is right only for the compiler's code, whose receiver is the ordinary object the
              declaration made: a file can put a function with the cached shape in the register. (No other
              instruction of a file has its cache: the verifier refuses that) }
            if not DefineEnumMemberOrThrow(R[A], Tpl^.ICs[I shr 40].Key, R[(I shr 24) and $FFFF]) then goto LThrow;
          end
          else if TOp(I and $FF) <> opDefFieldC then
          begin
            { a field's CreateDataPropertyOrThrow and an enum member's define ignore the prototype chain: an
              extensible ordinary object with the cached shape (so without the key) takes the cached add
              transition, which adds the key with the attributes the first define gave it. Only an okPlain one,
              the kind that fills the cache: objects of other kinds can have the same shape, and some have own
              properties no shape holds (a function's prototype not made yet, an array's length, ...), which the
              define below must see. Not an enum that is already some object's prototype (Hdr.Extra): its member
              is read-only, so the define below adds it and tells the caches that hold an add transition below the
              enum (Goccia.Core AddProperty's ProtoChanged) }
            IC := @Tpl^.ICs[I shr 40];
            Key := IC^.Key;
            O := ObjOf(R[A]);
            if (O^.Shape = IC^.Shape) and (O^.OKind = okPlain) and (IC^.NewShape <> nil) and
               (IC^.Slot < O^.InlineCap) and ((O^.OFlags and 8) = 0) and
               ((O^.Hdr.Extra = 0) or (TOp(I and $FF) = opDefField)) then
            begin
              V := R[(I shr 24) and $FFFF];
              if (V < DOUBLE_LIMIT) and (IC^.DblNoted = 0) then JitNoteDblStore(IC);
              O^.Shape := IC^.NewShape;
              O^.Slots[IC^.Slot] := V;
              WriteBarrier(@O^.Hdr, V);
              Continue;
            end;
            VB := MkPtr(O^.Shape);
            if TOp(I and $FF) = opDefField then
            begin
              if not CreateDataPropOrThrow(R[A], Key, R[(I shr 24) and $FFFF]) then goto LThrow;
            end
            else if not DefineEnumMemberOrThrow(R[A], Key, R[(I shr 24) and $FFFF]) then goto LThrow;
            O := ObjOf(R[A]);
            if (O^.OKind = okPlain) and not O^.Shape^.IsDict and (O^.Shape^.Parent = PShape(PtrOf(VB))) and
               (O^.Shape^.Count > 0) and (O^.Shape^.Keys[O^.Shape^.Count - 1] = Key) then
            begin
              CacheAddTransition(IC, O^.Shape);
              V := R[(I shr 24) and $FFFF];
              if (V < DOUBLE_LIMIT) and (IC^.DblNoted = 0) then JitNoteDblStore(IC);
            end;
            Continue;
          end
          else if not XDefFieldC(Fr^.Base, A, (I shr 24) and $FFFF, I shr 40) then goto LThrow;
        end;
      opSetHome:
        begin
          if Tpl^.Loaded and not (OpdClosure(R[A])) then begin Fr^.PC := PC; XBadOperand; goto LThrow; end;
          ObjOf(R[A])^.Aux1 := R[(I shr 24) and $FFFF];
          WriteBarrier(@ObjOf(R[A])^.Hdr, R[(I shr 24) and $FFFF]);
        end;
      opCheckThis:
        if R[A] = VHole then
        begin
          Fr^.PC := PC;
          ThrowError('ReferenceError', 'Must call super constructor in derived class before accessing ''this'' or returning from derived constructor');
          goto LThrow;
        end;
      opEvalHint:
        begin
          { 13.3.6.1 step 6: direct only when the callee (the next call's base register) is this realm's %eval%
            itself: not a bound eval, nor another realm's }
          if R[(Code[PC] shr 8) and $FFFF] = RealmEvalFn then
          begin
            EvalHintMode := A + 1; EvalHintFrame := FrameTop; EvalHintPC := PC; EvalHintDesc := I shr 40;
          end
          else EvalHintMode := 0;
        end;

      opGetProp, opGetLength, opGetMethod:
        begin
          if TOp(I and $FF) = opGetMethod then
          begin
            { this := the receiver; the rest is opGetProp's, reading the receiver from A + 1 }
            R[A + 1] := R[(I shr 24) and $FFFF];
            I := (I and $FFFFFF0000FFFF00) or (QWord(A + 1) shl 24) or QWord(Ord(opGetProp));
          end;
          VB := R[(I shr 24) and $FFFF];
          IC := @Tpl^.ICs[I shr 40];
          if (VB shr 48) = TAG_PTR_HI then
          begin
            O := PObj(PtrUInt(VB and PTR_MASK));
            if O^.Hdr.Kind = ckObject then
            begin
              if ICGet(IC, O, R[A]) then Continue;
              if (TOp(I and $FF) = opGetLength) and (O^.OKind = okArray) and ((O^.OFlags and ofBigLen) = 0) then
              begin
                R[A] := MkInt(O^.Elements^.Len);
                Continue;
              end;
              { the intrinsic %TypedArray%.prototype.length getter's value, for a typed array without own
                properties whose prototype chain is the intrinsic one, unchanged }
              if (TOp(I and $FF) = opGetLength) and (O^.OKind = okTypedArray) and (O^.Shape^.Count = 0) and
                 TAProtoPristine(O) then
              begin
                R[A] := MkInt(TALength(O));
                Continue;
              end;
              Fr^.PC := PC;
              { an accessor entry: its getter called without the miss path's walk }
              J := ICAccGet(IC, O, VB, V);
              if J = 0 then goto LThrow;
              if J = 1 then begin R[A] := V; Continue; end;
              if not ICGetMiss(IC, O, VB, V) then goto LThrow;
              R[A] := V;
              Continue;
            end
            else if O^.Hdr.Kind = ckString then
            begin
              if TOp(I and $FF) = opGetLength then
              begin
                R[A] := MkInt(PStr(O)^.Len);
                Continue;
              end;
              O := ObjOf(StringProto);
              if O^.Shape = IC^.Shape then
              begin
                R[A] := GetSlot(O, IC^.Slot);
                Continue;
              end;
              ICFillString(IC);
            end;
          end;
          Fr^.PC := PC;
          if not GetV(VB, IC^.Key, V) then goto LThrow;
          R[A] := V;
        end;
      opSetProp:
        begin
          VA := R[A];
          IC := @Tpl^.ICs[I shr 40];
          V := R[(I shr 24) and $FFFF];
          if IsObject(VA) then
          begin
            O := ObjOf(VA);
            if O^.Shape = IC^.Shape then
            begin
              if (V < DOUBLE_LIMIT) and (IC^.DblNoted = 0) then JitNoteDblStore(IC);
              if IC^.NewShape = nil then
              begin
                SetSlot(O, IC^.Slot, V);
                Continue;
              end;
              { an add transition: an object that is not extensible, or of a kind other than okPlain, may have the
                cached shape (XSetPropSlow's) }
              if (IC^.Slot < O^.InlineCap) and ((O^.OFlags and 8) = 0) and (O^.OKind = okPlain) then
              begin
                O^.Shape := IC^.NewShape;
                O^.Slots[IC^.Slot] := V;
                WriteBarrier(@O^.Hdr, V);
                Continue;
              end;
              { an add into the overflow slots' spare capacity }
              if (IC^.Slot >= O^.InlineCap) and (O^.Overflow <> nil) and
                 (IC^.Slot - O^.InlineCap < Integer(O^.Overflow^.Cap)) and ((O^.OFlags and 8) = 0) and
                 (O^.OKind = okPlain) then
              begin
                if Integer(O^.Overflow^.Len) <= IC^.Slot - O^.InlineCap then O^.Overflow^.Len := IC^.Slot - O^.InlineCap + 1;
                O^.Shape := IC^.NewShape;
                SetSlot(O, IC^.Slot, V);
                Continue;
              end;
            end;
          end;
          Fr^.PC := PC;
          if not XSetPropSlow(IC, @R[A], V, Tpl^.IsStrict) then goto LThrow;
        end;

      opGetElem:
        begin
          VA := R[(I shr 24) and $FFFF];
          VB := R[I shr 40];
          if IsInt(VB) and IsObject(VA) then
          begin
            O := ObjOf(VA);
            E := O^.Elements;
            CI := IntOf(VB);
            if (E <> nil) and (CI >= 0) and (CI < Integer(E^.Len)) and (E^.Data[CI] <> VHole) then
            begin
              R[A] := E^.Data[CI];
              Continue;
            end;
            if (O^.OKind = okTypedArray) and (CI >= 0) and (CI < TALength(O)) then
            begin
              R[A] := TAGet(O, CI);
              Continue;
            end;
          end;
          Fr^.PC := PC;
          if not GetElemV(VA, VB, V) then goto LThrow;
          R[A] := V;
        end;
      opSetElem:
        begin
          VA := R[A];
          VB := R[(I shr 24) and $FFFF];
          V := R[I shr 40];
          if IsInt(VB) and IsObject(VA) then
          begin
            O := ObjOf(VA);
            E := O^.Elements;
            CI := IntOf(VB);
            if (E <> nil) and (CI >= 0) and (CI < Integer(E^.Len)) and ((O^.OFlags and 64) = 0) and (E^.Data[CI] <> VHole) then
            begin
              E^.Data[CI] := V;
              WriteBarrier(@E^.Hdr, V);
              Continue;
            end;
            if (E <> nil) and (CI = Integer(E^.Len)) and (CI < Integer(E^.Cap)) and ((O^.OFlags and 64) = 0) and
               (O^.OKind = okArray) and AppendProtosPlain(O) then
            begin
              E^.Data[CI] := V;
              WriteBarrier(@E^.Hdr, V);
              E^.Len := CI + 1;
              Continue;
            end;
            if (O^.OKind = okTypedArray) and (CI >= 0) and (CI < TALength(O)) and not TAIsBig(O) and
               not ViewImmutable(O) then
            begin
              if IsInt(V) then begin TASetInt(O, CI, IntOf(V)); Continue; end;
              if IsDouble(V) then begin TASet(O, CI, DoubleOf(V)); Continue; end;
            end;
          end;
          Fr^.PC := PC;
          if not SetElemVS(VA, VB, V, Tpl^.IsStrict) then goto LThrow;
        end;
      opDelProp:
        begin
          VB := R[(I shr 24) and $FFFF];
          Bool := True;
          if IsObject(VB) and (ObjOf(VB)^.OKind = okProxy) then
          begin
            Fr^.PC := PC;
            if not ProxyDelete(VB, PStr(PtrOf(K[I shr 40])), Bool) then goto LThrow;
          end
          else if IsObject(VB) then
          begin
            Fr^.PC := PC;
            if not DeleteOrdinary(VB, PStr(PtrOf(K[I shr 40])), Bool) then goto LThrow;
          end
          else
          begin
            Fr^.PC := PC;
            if not XDeletePrim(VB, VUndefined, PStr(PtrOf(K[I shr 40])), Tpl^.IsStrict, Bool) then goto LThrow;
          end;
          { 13.5.1.2 step 5.e: in strict code a delete that returns false is a TypeError }
          if not Bool and Tpl^.IsStrict then
          begin
            Fr^.PC := PC;
            XThrowCannotDelete(PStr(PtrOf(K[I shr 40])));
            goto LThrow;
          end;
          R[A] := MkBool(Bool);
        end;
      opDelElem:
        begin
          VA := R[(I shr 24) and $FFFF];
          VB := R[I shr 40];
          Fr^.PC := PC;
          Bool := True;
          if IsObject(VA) then
          begin
            O := ObjOf(VA);
            if IndexFromValue(VB, Idx) and (O^.Elements <> nil) and (Idx < O^.Elements^.Len) and
               ((O^.OFlags and 64) = 0) and (O^.OKind <> okTypedArray) then
              O^.Elements^.Data[Idx] := VHole
            else
            begin
              if not ToReadKey(VA, VB, True, Key) then goto LThrow;
              { Key nil: held nowhere, nothing to delete (Bool stays True) }
              if Key <> nil then
              begin
                if ObjOf(R[(I shr 24) and $FFFF])^.OKind = okProxy then
                begin
                  if not ProxyDelete(R[(I shr 24) and $FFFF], Key, Bool) then goto LThrow;
                end
                else if not DeleteOrdinary(R[(I shr 24) and $FFFF], Key, Bool) then goto LThrow;
                if not Bool and Tpl^.IsStrict then
                begin
                  XThrowCannotDelete(Key);
                  goto LThrow;
                end;
              end;
            end;
          end
          else if not XDeletePrim(VA, VB, nil, Tpl^.IsStrict, Bool) then goto LThrow;
          R[A] := MkBool(Bool);
        end;
      opIn:
        begin
          VA := R[(I shr 24) and $FFFF];   { key }
          VB := R[I shr 40];               { object }
          Fr^.PC := PC;
          if not IsObject(VB) then begin ThrowTypeError('Cannot use ''in'' operator to search for a key in a non-object'); goto LThrow; end;
          O := ObjOf(VB);
          Bool := False;
          if IndexFromValue(VA, Idx) and (O^.Elements <> nil) and (Idx < O^.Elements^.Len) and
             (O^.Elements^.Data[Idx] <> VHole) then Bool := True
          else
          begin
            if not ToReadKey(VB, VA, False, Key) then goto LThrow;
            { Key nil: held nowhere (Bool stays False) }
            if (Key <> nil) and not HasPropertyV(R[I shr 40], Key, Bool) then goto LThrow;
          end;
          R[A] := MkBool(Bool);
        end;
      opInstanceof:
        begin
          Fr^.PC := PC;
          if not InstanceOf(R[(I shr 24) and $FFFF], R[I shr 40], Bool) then goto LThrow;
          R[A] := MkBool(Bool);
        end;

      opLoadHome: R[A] := ObjOf(Fr^.Closure)^.Aux1;
      opLoadNewTarget: R[A] := Fr^.NewTarget;
      opDelGlobal:
        begin
          { 13.5.1.2 delete of an identifier the global environment resolves: a declarative binding is not deleted;
            otherwise ResolveBinding asks the global object HasProperty (9.1.1.2.1, through its prototype chain,
            which can run guest code), a name it does not have is unresolvable (true), and one it has goes to
            DeleteBinding (9.1.1.4.7), which deletes only an own property }
          Key := PStr(PtrOf(K[I shr 40]));
          if GLexFind(Key) >= 0 then R[A] := VFalse
          else
          begin
            Fr^.PC := PC;
            if not HasPropertyV(GlobalObj, Key, Bool) then goto LThrow;
            if Bool then R[A] := MkBool(DeleteIfConfigurable(ObjOf(GlobalObj), Key))
            else R[A] := VTrue;
          end;
        end;
      opSetSuper:
        begin
          Fr^.PC := PC;
          CI := SarInt64(Int64(I), 40);
          if CI < 0 then
          begin
            if not ToPropKey(R[-1 - CI], Key) then goto LThrow;
          end
          else Key := Tpl^.ICs[CI].Key;
          VB := R[(I shr 24) and $FFFF];   { home object }
          if IsObject(VB) then VA := ObjOf(VB)^.Shape^.Proto else VA := VUndefined;
          if not IsObject(VA) then begin ThrowNullishBase(VA, MkPtr(Key), True); goto LThrow; end;
          if not SetReceiverHook(VA, Key, R[A], R[A + 1], Bool) then goto LThrow;
          if not Bool and Tpl^.IsStrict then begin XThrowReadOnlySuper(Key); goto LThrow; end;
        end;
      opGetSuper:
        begin
          Fr^.PC := PC;
          CI := SarInt64(Int64(I), 40);
          if CI < 0 then VA := R[-1 - CI] else VA := VUndefined;
          if not XGetSuper(R[(I shr 24) and $FFFF], VA, CI, Tpl, R[0], V) then goto LThrow;
          R[A] := V;
        end;

      opAdd:
        begin
          VA := R[(I shr 24) and $FFFF];
          VB := R[I shr 40];
          if ((VA and VB and TAG_MASK) = TAG_INT) and ((VA shr 48) = TAG_INT_HI) and ((VB shr 48) = TAG_INT_HI) then
          begin
            Sum := Int64(Int32(UInt32(VA))) + Int64(Int32(UInt32(VB)));
            if (Sum >= -2147483648) and (Sum <= 2147483647) then R[A] := TAG_INT or QWord(UInt32(Sum))
            else R[A] := MkDouble(Sum);
          end
          else if IsNumber(VA) and IsNumber(VB) then
            R[A] := MkDouble(NumOf(VA) + NumOf(VB))
          else if IsString(VA) and IsString(VB) then
          begin
            V := ConcatStrings(StrOf(VA), StrOf(VB));
            { not a pointer: refused (VUndefined) or past the longest string (VHole) }
            if (V shr 48) <> TAG_PTR_HI then
            begin
              Fr^.PC := PC;
              ConcatRefused(V);
              goto LThrow;
            end;
            R[A] := V;
          end
          else
          begin
            Fr^.PC := PC;
            if not AddNumbersSlow(VA, VB, V) then goto LThrow;
            R[A] := V;
          end;
        end;
      opTemplateObj:
        begin
          Fr^.PC := PC;
          if not XTemplateObj((I shr 24) and $FFFF, I shr 40, R[A], V) then goto LThrow;
          R[A] := V;
        end;
      opAddI, opSubI, opIncI:
        begin
          VA := R[(I shr 24) and $FFFF];
          CI := SarInt64(Int64(I), 40);
          if (VA shr 48) = TAG_INT_HI then
          begin
            Sum := Int64(Int32(UInt32(VA))) + CI;
            if (Sum >= -2147483648) and (Sum <= 2147483647) then R[A] := TAG_INT or QWord(UInt32(Sum))
            else R[A] := MkDouble(Sum);
          end
          else if VA < DOUBLE_LIMIT then R[A] := MkDouble(PDouble(@VA)^ + CI)
          else
          begin
            Fr^.PC := PC;
            if not XAddImmSlow(TOp(I and $FF), VA, CI, V) then goto LThrow;
            R[A] := V;
          end;
        end;
      opSub, opMul:
        begin
          VA := R[(I shr 24) and $FFFF];
          VB := R[I shr 40];
          if ((VA shr 48) = TAG_INT_HI) and ((VB shr 48) = TAG_INT_HI) then
          begin
            if TOp(I and $FF) = opSub then Sum := Int64(Int32(UInt32(VA))) - Int64(Int32(UInt32(VB)))
            else Sum := Int64(Int32(UInt32(VA))) * Int64(Int32(UInt32(VB)));
            if (Sum >= -2147483648) and (Sum <= 2147483647) and not ((Sum = 0) and (TOp(I and $FF) = opMul) and
               ((Int32(UInt32(VA)) < 0) or (Int32(UInt32(VB)) < 0))) then
              R[A] := TAG_INT or QWord(UInt32(Sum))
            else if TOp(I and $FF) = opSub then R[A] := MkDouble(Sum)
            else R[A] := MkDouble(Double(Int32(UInt32(VA))) * Double(Int32(UInt32(VB))));
          end
          else if IsNumber(VA) and IsNumber(VB) then
          begin
            if TOp(I and $FF) = opSub then R[A] := MkDouble(NumOf(VA) - NumOf(VB))
            else R[A] := MkDouble(NumOf(VA) * NumOf(VB));
          end
          else
          begin
            Fr^.PC := PC;
            if not ArithSlow(TOp(I and $FF), VA, VB, V) then goto LThrow;
            R[A] := V;
          end;
        end;
      opDiv:
        begin
          VA := R[(I shr 24) and $FFFF];
          VB := R[I shr 40];
          if IsNumber(VA) and IsNumber(VB) then R[A] := MkNumber(NumOf(VA) / NumOf(VB))
          else
          begin
            Fr^.PC := PC;
            if not ArithSlow(opDiv, VA, VB, V) then goto LThrow;
            R[A] := V;
          end;
        end;
      opMod:
        begin
          VA := R[(I shr 24) and $FFFF];
          VB := R[I shr 40];
          if ((VA shr 48) = TAG_INT_HI) and ((VB shr 48) = TAG_INT_HI) and (Int32(UInt32(VB)) > 0) and
             (Int32(UInt32(VA)) >= 0) then
            R[A] := MkInt(Int32(UInt32(VA)) mod Int32(UInt32(VB)))
          else if IsNumber(VA) and IsNumber(VB) then
            R[A] := MkNumber(NumberRemainder(NumOf(VA), NumOf(VB)))
          else
          begin
            Fr^.PC := PC;
            if not ArithSlow(opMod, VA, VB, V) then goto LThrow;
            R[A] := V;
          end;
        end;
      opBitAndI, opBitOrI, opBitXorI, opShlI, opShrI, opUShrI:
        begin
          Fr^.PC := PC;
          if not XBitImm(TOp(I and $FF), R[(I shr 24) and $FFFF], Int32(SarInt64(Int64(I), 40)), V) then goto LThrow;
          R[A] := V;
        end;
      opPow, opShr, opUShr:
        begin
          VA := R[(I shr 24) and $FFFF];
          VB := R[I shr 40];
          if (TOp(I and $FF) <> opPow) and QuickInt32(VA, CI) and QuickInt32(VB, NP) then
          begin
            if TOp(I and $FF) = opShr then R[A] := MkInt(SarLongint(CI, NP and 31))
            else R[A] := MkNumber(UInt32(CI) shr (NP and 31));
          end
          else if (TOp(I and $FF) = opPow) and IsNumber(VA) and IsNumber(VB) then
            R[A] := MkNumber(NumberExponentiation(NumOf(VA), NumOf(VB)))
          else
          begin
            Fr^.PC := PC;
            if not ArithSlow(TOp(I and $FF), VA, VB, V) then goto LThrow;
            R[A] := V;
          end;
        end;
      opBitAnd, opBitOr, opBitXor, opShl:
        begin
          VA := R[(I shr 24) and $FFFF];
          VB := R[I shr 40];
          if ((VA shr 48) = TAG_INT_HI) and ((VB shr 48) = TAG_INT_HI) then
          begin
            case TOp(I and $FF) of
              opBitAnd: R[A] := MkInt(IntOf(VA) and IntOf(VB));
              opBitOr: R[A] := MkInt(IntOf(VA) or IntOf(VB));
              opBitXor: R[A] := MkInt(IntOf(VA) xor IntOf(VB));
            else R[A] := MkInt(Int32(UInt32(IntOf(VA)) shl (IntOf(VB) and 31)));
            end;
          end
          else if QuickInt32(VA, CI) and QuickInt32(VB, NP) then
          begin
            { a double operand within int32 range: ToInt32 is its truncation }
            case TOp(I and $FF) of
              opBitAnd: R[A] := MkInt(CI and NP);
              opBitOr: R[A] := MkInt(CI or NP);
              opBitXor: R[A] := MkInt(CI xor NP);
            else R[A] := MkInt(Int32(UInt32(CI) shl (NP and 31)));
            end;
          end
          else
          begin
            Fr^.PC := PC;
            if not ArithSlow(TOp(I and $FF), VA, VB, V) then goto LThrow;
            R[A] := V;
          end;
        end;
      opNeg:
        begin
          VA := R[(I shr 24) and $FFFF];
          if IsInt(VA) and (IntOf(VA) <> 0) and (IntOf(VA) <> Low(Int32)) then R[A] := MkInt(-IntOf(VA))
          else if IsBigInt(VA) then R[A] := XBigNegate(VA)
          else
          begin
            Fr^.PC := PC;
            if not ToNumericV(VA, V) then goto LThrow;
            if IsBigInt(V) then R[A] := XBigNegate(V) else R[A] := MkDouble(-NumOf(V));
          end;
        end;
      opBitNot:
        begin
          VA := R[(I shr 24) and $FFFF];
          if IsInt(VA) then R[A] := MkInt(not IntOf(VA))
          else
          begin
            { 13.5.6: ~x of a BigInt is -x - 1 }
            Fr^.PC := PC;
            if not ToNumericV(VA, V) then goto LThrow;
            if IsBigInt(V) then R[A] := XBigAddInt(XBigNegate(V), -1)
            else if not ArithSlow(opBitXor, V, MkInt(-1), V) then goto LThrow
            else R[A] := V;
          end;
        end;
      opNot: R[A] := MkBool(not ToBool(R[(I shr 24) and $FFFF]));
      opTypeof: R[A] := TypeofValue(R[(I shr 24) and $FFFF]);
      opToNum, opToNumeric:
        begin
          VA := R[(I shr 24) and $FFFF];
          if IsNumber(VA) then R[A] := VA
          else if TOp(I and $FF) = opToNumeric then
          begin
            { 7.1.3 ToNumeric: a BigInt stays one, also the one an object converts to }
            Fr^.PC := PC;
            if not ToNumericV(VA, V) then goto LThrow;
            R[A] := V;
          end
          else
          begin
            Fr^.PC := PC;
            if not ToNumberV(VA, D) then goto LThrow;
            R[A] := MkNumber(D);
          end;
        end;
      opToStr:
        begin
          VA := R[(I shr 24) and $FFFF];
          if not IsString(VA) then
          begin
            Fr^.PC := PC;
            if not ToStringV(VA, V) then goto LThrow;
            R[A] := V;
          end
          else R[A] := VA;
        end;
      opToPropKey:
        begin
          VA := R[(I shr 24) and $FFFF];
          if not IsInt(VA) then
          begin
            Fr^.PC := PC;
            { C = base + 1: GetValue's ToObject(base) precedes the key's conversion }
            if ((I shr 40) <> 0) and IsObject(VA) and IsNullish(R[(I shr 40) - 1]) then
            begin
              ThrowNullishBase(R[(I shr 40) - 1], VUndefined, False);
              goto LThrow;
            end;
            { the key's value: a text with no atom stays its string, made into an atom only by a use that
              stores it (a read of a key no object holds makes none) }
            if not ToKeyValue(VA, V) then goto LThrow;
            R[A] := V;
          end
          else R[A] := VA;
        end;

      opSEq:
        begin
          CI := SEqFastStatus(R[(I shr 24) and $FFFF], R[I shr 40]);
          if CI < 0 then if not PollDeadlineLimits then goto LThrow;
          R[A] := MkBool(CI <> 0);
        end;
      opSNe:
        begin
          CI := SEqFastStatus(R[(I shr 24) and $FFFF], R[I shr 40]);
          if CI < 0 then if not PollDeadlineLimits then goto LThrow;
          R[A] := MkBool(CI = 0);
        end;
      opEq, opNe:
        begin
          Fr^.PC := PC;
          if not LooseEquals(R[(I shr 24) and $FFFF], R[I shr 40], Bool) then goto LThrow;
          if TOp(I and $FF) = opNe then Bool := not Bool;
          R[A] := MkBool(Bool);
        end;
      opLt, opLe, opGt, opGe:
        begin
          VA := R[(I shr 24) and $FFFF];
          VB := R[I shr 40];
          if IsInt(VA) and IsInt(VB) then
          begin
            case TOp(I and $FF) of
              opLt: Bool := IntOf(VA) < IntOf(VB);
              opLe: Bool := IntOf(VA) <= IntOf(VB);
              opGt: Bool := IntOf(VA) > IntOf(VB);
            else Bool := IntOf(VA) >= IntOf(VB);
            end;
          end
          else if IsNumber(VA) and IsNumber(VB) then
          begin
            case TOp(I and $FF) of
              opLt: Bool := NumOf(VA) < NumOf(VB);
              opLe: Bool := NumOf(VA) <= NumOf(VB);
              opGt: Bool := NumOf(VA) > NumOf(VB);
            else Bool := NumOf(VA) >= NumOf(VB);
            end;
          end
          else
          begin
            Fr^.PC := PC;
            if not CompareSlow(VA, VB, Cmp) then goto LThrow;
            case TOp(I and $FF) of
              opLt: Bool := Cmp = -1;
              opLe: Bool := (Cmp = -1) or (Cmp = 0);
              opGt: Bool := Cmp = 1;
            else Bool := (Cmp = 1) or (Cmp = 0);
            end;
          end;
          R[A] := MkBool(Bool);
        end;

      opJmp: begin CI := SarInt64(Int64(I), 40); Inc(PC, CI); if CI < 0 then goto LBackEdge; end;
      opJT: if ToBool(R[A]) then begin CI := SarInt64(Int64(I), 40); Inc(PC, CI); if CI < 0 then goto LBackEdge; end;
      opJF: if not ToBool(R[A]) then begin CI := SarInt64(Int64(I), 40); Inc(PC, CI); if CI < 0 then goto LBackEdge; end;
      opJNullish: if (R[A] = VUndefined) or (R[A] = VNull) then begin CI := SarInt64(Int64(I), 40); Inc(PC, CI); if CI < 0 then goto LBackEdge; end;
      opJNotNullish: if (R[A] <> VUndefined) and (R[A] <> VNull) then begin CI := SarInt64(Int64(I), 40); Inc(PC, CI); if CI < 0 then goto LBackEdge; end;
      opJUndef: if R[A] = VUndefined then begin CI := SarInt64(Int64(I), 40); Inc(PC, CI); if CI < 0 then goto LBackEdge; end;
      opJNotUndef: if R[A] <> VUndefined then begin CI := SarInt64(Int64(I), 40); Inc(PC, CI); if CI < 0 then goto LBackEdge; end;
      opJNotArrIdx: if not ArrDestrOk(R[A], (I shr 24) and $FFFF) then begin CI := SarInt64(Int64(I), 40); Inc(PC, CI); if CI < 0 then goto LBackEdge; end;
      opJNLt, opJNLe, opJNGt, opJNGe:
        begin
          VA := R[A];
          VB := R[(I shr 24) and $FFFF];
          if ((VA shr 48) = TAG_INT_HI) and ((VB shr 48) = TAG_INT_HI) then
          begin
            case TOp(I and $FF) of
              opJNLt: Bool := Int32(UInt32(VA)) < Int32(UInt32(VB));
              opJNLe: Bool := Int32(UInt32(VA)) <= Int32(UInt32(VB));
              opJNGt: Bool := Int32(UInt32(VA)) > Int32(UInt32(VB));
            else Bool := Int32(UInt32(VA)) >= Int32(UInt32(VB));
            end;
          end
          else if IsNumber(VA) and IsNumber(VB) then
          begin
            case TOp(I and $FF) of
              opJNLt: Bool := NumOf(VA) < NumOf(VB);
              opJNLe: Bool := NumOf(VA) <= NumOf(VB);
              opJNGt: Bool := NumOf(VA) > NumOf(VB);
            else Bool := NumOf(VA) >= NumOf(VB);
            end;
          end
          else
          begin
            Fr^.PC := PC;
            if not CompareSlow(VA, VB, Cmp) then goto LThrow;
            case TOp(I and $FF) of
              opJNLt: Bool := Cmp = -1;
              opJNLe: Bool := (Cmp = -1) or (Cmp = 0);
              opJNGt: Bool := Cmp = 1;
            else Bool := (Cmp = 1) or (Cmp = 0);
            end;
          end;
          if not Bool then begin CI := SarInt64(Int64(I), 40); Inc(PC, CI); if CI < 0 then goto LBackEdge; end;
        end;
      opJNSEq:
        begin
          CI := SEqFastStatus(R[A], R[(I shr 24) and $FFFF]);
          if CI < 0 then if not PollDeadlineLimits then goto LThrow;
          if CI = 0 then begin CI := SarInt64(Int64(I), 40); Inc(PC, CI); if CI < 0 then goto LBackEdge; end;
        end;
      opJSEq:
        begin
          CI := SEqFastStatus(R[A], R[(I shr 24) and $FFFF]);
          if CI < 0 then if not PollDeadlineLimits then goto LThrow;
          if CI <> 0 then begin CI := SarInt64(Int64(I), 40); Inc(PC, CI); if CI < 0 then goto LBackEdge; end;
        end;

      opCall, opCallV, opNew, opNewV:
        begin
          VA := R[A];
          { a plain call's this: the compiler sets bit 40 instead of loading undefined first }
          if (I shr 40) and 1 <> 0 then R[A + 1] := VUndefined;
          if (TOp(I and $FF) = opCallV) or (TOp(I and $FF) = opNewV) then
          begin
            { spread call: arguments array in R[A+2] -> registers }
            if Tpl^.Loaded and not OpdArray(R[A + 2]) then begin Fr^.PC := PC; XBadOperand; goto LThrow; end;
            O := ObjOf(R[A + 2]);
            Argc := ArrayLen(O);
            if StackOver(Fr^.Base + A + 2 + Argc + 4) then
            begin
              Fr^.PC := PC; ThrowError('RangeError', 'Maximum call stack size exceeded'); goto LThrow;
            end;
            for J := 0 to Argc - 1 do
            begin
              V := O^.Elements^.Data[J];
              if V = VHole then V := VUndefined;
              R[A + 2 + J] := V;
            end;
            if StackTop < Fr^.Base + A + 2 + Argc then StackTop := Fr^.Base + A + 2 + Argc;
          end
          else
            Argc := (I shr 24) and $FFFF;
          Fr^.PC := PC;
          { a call in tail position once the frames are deep: this frame gives way to the callee's (a construction's
            frame keeps its own, which checks the result) }
          if ((I shr 41) and 1 <> 0) and XTailDeep and ((Fr^.Kind = 0) or (Fr^.Kind = 2)) and
             ((TOp(I and $FF) = opCall) or (TOp(I and $FF) = opCallV)) and XTailCallOk(VA) then
          begin
            if not XTailCall(Fr, A, Argc) then goto LThrow;
            goto LReload;
          end;
          if not IsCallable(VA) then
          begin
            XThrowNotFunction(Tpl, PC - 1, A, (TOp(I and $FF) = opNew) or (TOp(I and $FF) = opNewV), VA, R[A + 1]);
            goto LThrow;
          end;
          O := ObjOf(VA);
          if (TOp(I and $FF) = opNew) or (TOp(I and $FF) = opNewV) then
          begin
            if (O^.OKind = okFunction) then
            begin
              T := PFuncTemplate(O^.Native);
              if T^.IsArrow or (T^.IsMethod and not T^.IsClassCtor) then
              begin
                XThrowNotCtor(Tpl, PC - 1, T);
                goto LThrow;
              end;
              if T^.IsGenerator or T^.IsAsync then
              begin
                XThrowNotCtor(Tpl, PC - 1, T);
                goto LThrow;
              end;
              SavedTop := StackTop;
              StackTop := Max(StackTop, Fr^.Base + A + 2 + Argc);
              if T^.IsDerived then
              begin
                { 10.2.2 [[Construct]]: a derived constructor's this is bound by super() }
                R[A + 1] := VHole;
                if not PushBytecodeFrame(ObjOf(VA), VHole, @R[A + 2], Argc, Fr^.Base + A, 1, VA) then goto LThrow;
                goto LReload;
              end;
              { the prototype property's slot and the prototype's root shape from the template's caches }
              if Pointer(O^.Shape) = T^.CtorFnShape then V := GetSlot(O, T^.CtorProtoSlot)
              else if not XCtorProto(T, VA, V) then goto LThrow;
              if not IsObject(V) and not DefaultConstructProto(R[A], R[A], V) then goto LThrow;
              if (T^.CtorRootShape = nil) or (PShape(T^.CtorRootShape)^.Proto <> V) then
              begin
                PushRoot(V);
                T^.CtorRootShape := RootShapeFor(RootAt(TempTop - 1));
                PopRoots(1);
              end;
              O := NewObject(PShape(T^.CtorRootShape), Max(4, T^.ExpectedProps), okPlain);
              R[A + 1] := MkPtr(O);
              VA := R[A];
              StackTop := Max(StackTop, Fr^.Base + A + 2 + Argc);
              if not PushBytecodeFrame(ObjOf(VA), R[A + 1], @R[A + 2], Argc, Fr^.Base + A, 1, VA) then goto LThrow;
              { 10.2.2 step 6.b InitializeInstanceElements before the body: the field initializer's frame goes above
                the constructor's (which has not run yet), its result into its own first slot; its return resumes the
                constructor at its entry, all in this Execute }
              if Assigned(T^.FieldInit) and not T^.IsDerived and not XPushFieldInit then goto LThrow;
              goto LReload;
            end;
            { native or bound constructor }
            NativeGuardOff := O^.OKind = okNative;
            Ok := ConstructInPlace(VA, @R[A + 2], Argc, VA, V);
            NativeGuardOff := False;
            if not Ok then goto LThrow;
            R[A] := V;
            Continue;
          end;
          { uncurryThis(f), the preludes' captured prototype methods (Function.prototype.call.bind(f) with no bound
            arguments), called with (t, ...args): f is called with this t and the rest, as the bound function's call
            of the call native would call it, without that copy of the arguments and the native in between }
          if (O^.OKind = okBound) and (PValueArray(PtrOf(O^.Aux2))^.Len = 1) and IsObject(O^.Aux1) and
             (ObjOf(O^.Aux1)^.OKind = okNative) and (ObjOf(O^.Aux1)^.Native = FuncCallNative) and
             IsObject(PValueArray(PtrOf(O^.Aux2))^.Data[0]) and
             (ObjOf(PValueArray(PtrOf(O^.Aux2))^.Data[0])^.OKind in [okFunction, okNative]) then
          begin
            VA := PValueArray(PtrOf(O^.Aux2))^.Data[0];
            R[A] := VA;
            if Argc = 0 then R[A + 1] := VUndefined
            else
            begin
              for J := 0 to Argc - 1 do R[A + 1 + J] := R[A + 2 + J];
              Dec(Argc);
            end;
            O := ObjOf(VA);
          end
          { f.call(t, ...args) with the intrinsic call and a bytecode or native f: the registers shift down a place
            (f the callee, t its this) and f is called here, without the call native's nested Execute }
          else if (O^.OKind = okNative) and (O^.Native = FuncCallNative) and ((R[A + 1] shr 48) = TAG_PTR_HI) and
             (PCell(PtrUInt(R[A + 1] and PTR_MASK))^.Kind = ckObject) and (ObjOf(R[A + 1])^.OKind in [okFunction, okNative]) then
          begin
            VA := R[A + 1];
            R[A] := VA;
            if Argc = 0 then R[A + 1] := VUndefined
            else
            begin
              for J := 0 to Argc - 1 do R[A + 1 + J] := R[A + 2 + J];
              Dec(Argc);
            end;
            O := ObjOf(VA);
          end;
          if O^.OKind = okFunction then
          begin
            if (O^.OFlags and 1) <> 0 then
            begin
              ThrowClassCall(O);
              goto LThrow;
            end;
            StackTop := Max(StackTop, Fr^.Base + A + 2 + Argc);
            if not PushBytecodeFrame(O, R[A + 1], @R[A + 2], Argc, Fr^.Base + A, 0, VUndefined) then goto LThrow;
            if FrameAt(FrameTop - 1)^.Tpl^.IsAsync and not FrameAt(FrameTop - 1)^.Tpl^.IsGenerator then
            begin
              V := SuspendNewGenerator;
              StackTop := Fr^.Base + Tpl^.MaxRegs;
              V := CallAsyncStartHook(V);
              R[A] := V;
              Continue;
            end;
            goto LReload;
          end;
          { a native's call: the registers past its arguments are dead (a collection in it does not scan them) }
          if O^.OKind = okNative then
          begin
            SavedTop := StackTop;
            StackTop := Fr^.Base + A + 2 + Argc;
            NativeEpoch := GCEpochNow;
            V := VUndefined;
            PushRoot(CurNewTarget);   { a plain call: the native must not see an outer new.target }
            CurNewTarget := VUndefined;
            NP2 := TempTop;
            NativeData := O^.Pad and MAX_NATIVE_DATA;
            NativeSelf := MkPtr(O);
            if MultiRealm and (FnRealm(O) <> CurRealm) then
            begin
              { a built-in function runs in its own realm (10.3.1 [[Call]] step 6) }
              J := CurRealm;
              SwitchRealm(FnRealm(O));
              Ok := TNativeFn(O^.Native)(@R[A + 1], Argc, V);
              SwitchRealm(J);
            end
            else
              Ok := TNativeFn(O^.Native)(@R[A + 1], Argc, V);
            if RootCheck and (TempTop <> NP2) then
            begin
              XReportRootImbalance(O, TempTop - NP2, Ok, Tpl);
              StopOnEngineCheck('native root balance');
            end;
            CurNewTarget := RootAt(TempTop - 1);
            PopRoots(1);
            ClearDeadAfterNative(Fr^.Base + A + 2 + Argc, SavedTop, NativeEpoch);
            StackTop := SavedTop;
            if not Ok then goto LThrow;
            R[A] := V;
            { a cancellation the native requested or that arrived while it ran ends the run before the next call }
            if (Interrupt <> 0) and RunAbortRequested then
            begin
              Fr^.PC := PC;
              XAbort(1);
              goto LThrow;
            end;
            Continue;
          end;
          if not CallValue(VA, R[A + 1], @R[A + 2], Argc, V) then goto LThrow;
          R[A] := V;
          { a bound or other callee's native: the checkpoint of a direct native call above }
          if (Interrupt <> 0) and RunAbortRequested then
          begin
            Fr^.PC := PC;
            XAbort(1);
            goto LThrow;
          end;
        end;

      opSuperCall, opSuperCallV:
        begin
          if TOp(I and $FF) = opSuperCallV then
          begin
            if Tpl^.Loaded and not OpdArray(R[A + 2]) then begin Fr^.PC := PC; XBadOperand; goto LThrow; end;
            O := ObjOf(R[A + 2]);
            Argc := ArrayLen(O);
            { the arguments go to the registers past R[A + 1]: as many as the value stack holds (opCallV's check) }
            if StackOver(Fr^.Base + A + 2 + Argc + 4) then
            begin
              Fr^.PC := PC; ThrowError('RangeError', 'Maximum call stack size exceeded'); goto LThrow;
            end;
            for J := 0 to Argc - 1 do
            begin
              V := O^.Elements^.Data[J];
              if V = VHole then V := VUndefined;
              R[A + 2 + J] := V;
            end;
          end
          else Argc := (I shr 24) and $FFFF;
          Fr^.PC := PC;
          { 13.3.7.1 SuperCall: GetSuperConstructor is the running constructor's [[GetPrototypeOf]], read before
            the arguments into R[A + 1] when C is 1 }
          if (I shr 40) = 1 then VA := R[A + 1] else VA := ObjOf(Fr^.Closure)^.Shape^.Proto;
          if not IsConstructorV(VA) then begin ThrowTypeError('Super constructor is not a constructor'); goto LThrow; end;
          StackTop := Max(StackTop, Fr^.Base + A + 2 + Argc);
          if (ObjOf(VA)^.OKind = okFunction) and (not MultiRealm or (FnRealm(ObjOf(VA)) = CurRealm)) then
          begin
            { a bytecode parent's frame, in this Execute (XSuperPush; its return binds this). A parent of another
              realm goes through Construct, which switches to it; one of this realm stays here once the engine has
              a second realm too, or a chain of default constructors would recurse on the native stack }
            J := XSuperPush(VA, A, Argc);
            if J < 0 then goto LThrow;
            if J > 0 then goto LReload;
          end;
          if not Construct(VA, @R[A + 2], Argc, Fr^.NewTarget, V) then goto LThrow;
          StackTop := Fr^.Base + Tpl^.MaxRegs;
          { BindThisValue }
          if R[0] <> VHole then
          begin
            ThrowError('ReferenceError', 'Super constructor may only be called once');
            goto LThrow;
          end;
          R[0] := V;
          R[A] := V;
          SuperCallDone(Fr, A);
          if not RunFieldInit(Fr^.Closure, V) then goto LThrow;
        end;

      opRet, opRetUndef:
        begin
          { RunPushedFrame repeats this for the frame it pushed: a change here goes there too }
          if Fr^.Kind = 4 then
          begin
            XGenInlineReturn(Fr);
            goto LReload;
          end;
          if TOp(I and $FF) = opRet then V := R[A] else V := VUndefined;
          if ((Fr^.Kind = 1) or (Fr^.Kind = 5)) and not IsObject(V) then
          begin
            { 10.2.2 [[Construct]] steps 10-12 }
            if Tpl^.IsDerived and Tpl^.IsClassCtor then
            begin
              Fr^.PC := PC;
              if V <> VUndefined then
              begin
                XThrowConstructResult(0, StopFrame, R0);
                goto LThrow;
              end;
              if R[0] = VHole then
              begin
                XThrowConstructResult(1, StopFrame, R0);
                goto LThrow;
              end;
            end;
            V := R[0];
            if IsObject(V) and (Tpl^.ExpectedProps < ObjOf(V)^.Shape^.Count) then
              Tpl^.ExpectedProps := Min(ObjOf(V)^.Shape^.Count, 64);
          end;
          CloseUpvals(Fr^.Base);
          while (HandlerTop > 0) and (Handlers[HandlerTop - 1].Frame >= FrameTop - 1) do Dec(HandlerTop);
          Dec(FrameTop);
          if FrameTop = StopFrame then
          begin
            Res := V;
            begin Result := True; goto LDone; end;
          end;
          if Fr^.Kind = 5 then
          begin
            { the parent's construction for super(): this bound in the frame that called it }
            if XSuperReturn(Fr, V) = nil then InjectThrow := True;
            goto LReload;
          end;
          if Fr^.Kind <> 2 then VStack[Fr^.RetIdx] := V;
          goto LReload;
        end;

      opNewObj:
        begin
          O := NewObject(RootShapeFor(ObjectProto), Max(4, I shr 40), okPlain);
          R[A] := MkPtr(O);
        end;
      opNewArr:
        begin
          B := (I shr 24) and $FFFF;
          O := NewArray(B, Max(B, 4));
          C := I shr 40;
          { a large literal's elements are born old: those stores need the barrier }
          if (O^.Elements^.Hdr.Flags and cfOld) <> 0 then
            for J := 0 to B - 1 do ValueArrayStore(O^.Elements, J, R[C + J])
          else
            for J := 0 to B - 1 do O^.Elements^.Data[J] := R[C + J];
          R[A] := MkPtr(O);
        end;
      opArrPush, opArrHole:
        begin
          if Tpl^.Loaded and not OpdPushArray(R[A]) then begin Fr^.PC := PC; XBadOperand; goto LThrow; end;
          { an element after a spread grows an array as long as the script's data: reserved first (#3655) }
          if TOp(I and $FF) = opArrPush then V := R[(I shr 24) and $FFFF] else V := VHole;
          { the refusal's error is made in the push: the frame's position first, as opArrSpread's }
          Fr^.PC := PC;
          if not ArrayPushChecked(ObjOf(R[A]), V) then goto LThrow;
        end;
      opArrSpread:
        begin
          Fr^.PC := PC;
          if Tpl^.Loaded and not OpdPushArray(R[A]) then begin Fr^.PC := PC; XBadOperand; goto LThrow; end;
          if not SpreadIntoArray(R[A], R[(I shr 24) and $FFFF]) then goto LThrow;
        end;
      opObjSpread, opCopyDataProps:
        begin
          Fr^.PC := PC;
          { code read from a file: the target the copy writes into must be an object (the compiler's is the
            literal or rest object it just made), and an object rest's excluded keys an array }
          if Tpl^.Loaded and (not IsObject(R[A]) or not (((I shr 40) = 0) or OpdArray(R[(I shr 40) - 1]))) then
          begin
            Fr^.PC := PC;
            XBadOperand;
            goto LThrow;
          end;
          if (I shr 40) <> 0 then
          begin
            { an object rest: the keys in the array R[C - 1] excluded }
            if not CopyDataPropsExclHook(R[A], R[(I shr 24) and $FFFF], R[(I shr 40) - 1]) then goto LThrow;
          end
          else if not CopyDataProps(R[A], R[(I shr 24) and $FFFF]) then goto LThrow;
        end;
      opWithObj:
        begin
          Fr^.PC := PC;
          if IsNullish(R[A]) then begin ThrowTypeError('Cannot convert undefined or null to object'); goto LThrow; end;
          if not IsObject(R[A]) then
          begin
            if not ToObjectHook(R[A], V) then goto LThrow;
            R[A] := V;
          end;
        end;
      opWithHas:
        begin
          { 9.1.1.2.1 HasBinding of an object environment with withEnvironment true }
          Fr^.PC := PC;
          Key := PStr(PtrOf(K[I shr 40]));
          if not HasPropertyV(R[(I shr 24) and $FFFF], Key, Bool) then goto LThrow;
          if Bool then
          begin
            if not GetElemV(R[(I shr 24) and $FFFF], SymUnscopables, V) then goto LThrow;
            if IsObject(V) then
            begin
              if not GetV(V, PStr(PtrOf(K[I shr 40])), V) then goto LThrow;
              if ToBool(V) then Bool := False;
            end;
          end;
          R[A] := MkBool(Bool);
        end;
      opWithGet:
        begin
          Fr^.PC := PC;
          if not XWithGet(R[(I shr 24) and $FFFF], PStr(PtrOf(K[(I shr 40) and $7FFFFF])), (I shr 63) <> 0, V) then goto LThrow;
          R[A] := V;
        end;
      opWithSet:
        begin
          Fr^.PC := PC;
          if not XWithSet(R[A], PStr(PtrOf(K[(I shr 40) and $3FFFFF])), R[(I shr 24) and $FFFF], I shr 62) then goto LThrow;
        end;
      opMakeModCell:
        begin
          C := (I shr 40) and not MODCELL_CONST;
          if Tpl^.Loaded and not (OpdModCells(R[(I shr 24) and $FFFF], C)) then begin Fr^.PC := PC; XBadOperand; goto LThrow; end;
          V := FindOrOpenUpval(Fr^.Base + A);
          { an export const's: immutable once initialized, which an importer's cache relies on }
          if ((I shr 40) and MODCELL_CONST) <> 0 then
            PUpval(PtrOf(V))^.Hdr.Extra := PUpval(PtrOf(V))^.Hdr.Extra or UPVAL_CONST;
          ValueArrayStore(ModCellsOf(ObjOf(R[(I shr 24) and $FFFF])), C, V);
        end;
      opModGet:
        begin
          if Tpl^.Loaded and not (OpdModCell(R[(I shr 24) and $FFFF], I shr 40)) then begin Fr^.PC := PC; XBadOperand; goto LThrow; end;
          V := ModCellsOf(ObjOf(R[(I shr 24) and $FFFF]))^.Data[I shr 40];
          if IsPtr(V) then
          begin
            if PUpval(PtrOf(V))^.StackIndex >= 0 then V := VStack[PUpval(PtrOf(V))^.StackIndex]
            else V := PUpval(PtrOf(V))^.Value;
          end
          else V := VHole;
          if V = VHole then
          begin
            Fr^.PC := PC;
            ThrowModTDZ(R[(I shr 24) and $FFFF], Integer(I shr 40));
            goto LThrow;
          end;
          R[A] := V;
        end;
      { an import read through its cache register R[C shr 12]: the cache when it holds a value, else the read of
        slot C and $FFF of the table R[B] (opModGet's), which an immutable binding's value fills the cache with }
      opModGetC:
        begin
          V := R[I shr 52];
          if V = VHole then
          begin
            B := (I shr 24) and $FFFF;
            C := (I shr 40) and $FFF;
            if Tpl^.Loaded and not (OpdModCell(R[B], C)) then begin Fr^.PC := PC; XBadOperand; goto LThrow; end;
            VB := ModCellsOf(ObjOf(R[B]))^.Data[C];
            if IsPtr(VB) then
            begin
              if PUpval(PtrOf(VB))^.StackIndex >= 0 then V := VStack[PUpval(PtrOf(VB))^.StackIndex]
              else V := PUpval(PtrOf(VB))^.Value;
            end;
            if V = VHole then
            begin
              Fr^.PC := PC;
              ThrowModTDZ(R[B], C);
              goto LThrow;
            end;
            { an immutable binding's value fills the cache; any other binding is read from its cell each time,
              so the instruction becomes the plain read (opModGet, the same table and slot) }
            if (PUpval(PtrOf(VB))^.Hdr.Extra and UPVAL_CONST) <> 0 then R[I shr 52] := V
            else Code[PC - 1] := Ins(opModGet, A, B, C);
          end;
          R[A] := V;
        end;
      { opModGetC in a nested function: the cache is upvalue B, the table upvalue C shr 12 }
      opModGetUC:
        begin
          Ups := PValueArray(PtrOf(ObjOf(Fr^.Closure)^.Aux2));
          U := PUpval(PtrOf(Ups^.Data[(I shr 24) and $FFFF]));
          if U^.StackIndex >= 0 then V := VStack[U^.StackIndex] else V := U^.Value;
          if V = VHole then
          begin
            C := (I shr 40) and $FFF;
            U2 := PUpval(PtrOf(Ups^.Data[I shr 52]));
            if U2^.StackIndex >= 0 then VA := VStack[U2^.StackIndex] else VA := U2^.Value;
            if Tpl^.Loaded and not (OpdModCell(VA, C)) then begin Fr^.PC := PC; XBadOperand; goto LThrow; end;
            VB := ModCellsOf(ObjOf(VA))^.Data[C];
            if IsPtr(VB) then
            begin
              if PUpval(PtrOf(VB))^.StackIndex >= 0 then V := VStack[PUpval(PtrOf(VB))^.StackIndex]
              else V := PUpval(PtrOf(VB))^.Value;
            end;
            if V = VHole then
            begin
              Fr^.PC := PC;
              ThrowModTDZ(VA, C);
              goto LThrow;
            end;
            if (PUpval(PtrOf(VB))^.Hdr.Extra and UPVAL_CONST) <> 0 then
            begin
              if U^.StackIndex >= 0 then VStack[U^.StackIndex] := V
              else
              begin
                U^.Value := V;
                WriteBarrier(@U^.Hdr, V);
              end;
            end
            else Code[PC - 1] := Ins(opModGetU, A, Integer(I shr 52), C);
          end;
          R[A] := V;
        end;
      { opModGet of the table upvalue B }
      opModGetU:
        begin
          Ups := PValueArray(PtrOf(ObjOf(Fr^.Closure)^.Aux2));
          U := PUpval(PtrOf(Ups^.Data[(I shr 24) and $FFFF]));
          if U^.StackIndex >= 0 then VA := VStack[U^.StackIndex] else VA := U^.Value;
          C := I shr 40;
          if Tpl^.Loaded and not (OpdModCell(VA, C)) then begin Fr^.PC := PC; XBadOperand; goto LThrow; end;
          V := ModCellsOf(ObjOf(VA))^.Data[C];
          if IsPtr(V) then
          begin
            if PUpval(PtrOf(V))^.StackIndex >= 0 then V := VStack[PUpval(PtrOf(V))^.StackIndex]
            else V := PUpval(PtrOf(V))^.Value;
          end
          else V := VHole;
          if V = VHole then
          begin
            Fr^.PC := PC;
            ThrowModTDZ(VA, C);
            goto LThrow;
          end;
          R[A] := V;
        end;
      opImport:
        begin
          Fr^.PC := PC;
          { C: options register ($FFFF none) in its low 16 bits, the phase (1 source, 2 defer) above }
          ImportPhase := (I shr 56) and $0F;
          ImportComputed := ((I shr 56) and $10) = 0;
          if ((I shr 40) and $FFFF) = $FFFF then VB := VUndefined else VB := R[(I shr 40) and $FFFF];
          if not XImport(Tpl, R[(I shr 24) and $FFFF], VB, V) then
          begin
            ImportPhase := 0;
            ImportComputed := False;
            goto LThrow;
          end;
          ImportPhase := 0;
          ImportComputed := False;
          R[A] := V;
        end;
      opImportMeta:
        begin
          Fr^.PC := PC;
          if not Assigned(ImportMetaHook) or not ImportMetaHook(Tpl^.ModuleId, V) then goto LThrow;
          R[A] := V;
        end;
      opSetProtoLit:
        begin
          V := R[(I shr 24) and $FFFF];
          if Tpl^.Loaded and (IsObject(V) or (V = VNull)) and not OpdLiteralProto(R[A], V) then begin Fr^.PC := PC; XBadOperand; goto LThrow; end;
          if IsObject(V) or (V = VNull) then SetProto(ObjOf(R[A]), V);
        end;
      opDefProp:
        begin
          Key := PStr(PtrOf(K[I shr 40]));
          if Tpl^.Loaded and not OpdDefineTarget(R[A], Key) then begin Fr^.PC := PC; XBadOperand; goto LThrow; end;
          O := ObjOf(R[A]);
          V := R[(I shr 24) and $FFFF];
          CI := ShapeLookup(O^.Shape, Key);
          if CI < 0 then
            if O^.Shape^.Count >= WIDE_SHAPE_KEYS then
            begin
              Fr^.PC := PC;
              if not DefineOwnChecked(R[A], Key, V, pfDefault) then goto LThrow;
            end
            else AddProperty(O, Key, V, pfDefault)
          else if O^.Shape^.PFlags[CI] = pfDefault then SetSlot(O, CI, V)
          else DefineOwn(R[A], Key, V, pfDefault);   { replaces an accessor of the same name }
        end;
      opDefPropC:
        begin
          Fr^.PC := PC;
          if Tpl^.Loaded and not IsObject(R[A]) then begin Fr^.PC := PC; XBadOperand; goto LThrow; end;
          VB := R[(I shr 24) and $FFFF];
          if IsInt(VB) and (ObjOf(R[A])^.OKind = okArray) then
          begin
            if not SetElemV(R[A], VB, R[I shr 40]) then goto LThrow;
            Continue;
          end;
          if not ToPropKey(VB, Key) then goto LThrow;
          if Tpl^.Loaded and not OpdDefineTarget(R[A], Key) then begin Fr^.PC := PC; XBadOperand; goto LThrow; end;
          if not DefineOwnChecked(R[A], Key, R[I shr 40], pfDefault) then goto LThrow;
        end;
      opDefMethod:
        begin
          Key := PStr(PtrOf(K[I shr 40]));
          V := R[(I shr 24) and $FFFF];
          { a method closure, or a tagged template's raw strings array (an array has no Aux1 of its own) }
          if Tpl^.Loaded and not (OpdDefineTarget(R[A], Key) and (OpdClosure(V) or OpdArray(V))) then begin Fr^.PC := PC; XBadOperand; goto LThrow; end;
          ObjOf(V)^.Aux1 := R[A];
          WriteBarrier(@ObjOf(V)^.Hdr, R[A]);
          Fr^.PC := PC;
          if not DefineOwnChecked(R[A], Key, V, pfHidden) then goto LThrow;
        end;
      opDefGetter, opDefSetter:
        begin
          CI := I shr 40;
          Bool := (CI and DEF_ACCESSOR_ENUM) <> 0;
          Key := PStr(PtrOf(K[CI and DEF_ACCESSOR_KEY_MASK]));
          B := (I shr 24) and $FFFF;
          if Tpl^.Loaded and not (OpdDefineTarget(R[A], Key) and OpdClosure(R[B])) then begin Fr^.PC := PC; XBadOperand; goto LThrow; end;
          V := R[B];
          ObjOf(V)^.Aux1 := R[A];
          WriteBarrier(@ObjOf(V)^.Hdr, R[A]);
          O := ObjOf(R[A]);
          CI := ShapeLookup(O^.Shape, Key);
          if (CI >= 0) and ((O^.Shape^.PFlags[CI] and pfAccessor) <> 0) then
          begin
            U := PUpval(PtrOf(GetSlot(O, CI)));   { an accessor cell }
            if TOp(I and $FF) = opDefGetter then PAccessor(U)^.Getter := V else PAccessor(U)^.Setter := V;
            WriteBarrier(@PAccessor(U)^.Hdr, V);
          end
          else
          begin
            if TOp(I and $FF) = opDefGetter then VB := MkPtr(NewAccessor(R[B], VUndefined))
            else VB := MkPtr(NewAccessor(VUndefined, R[B]));
            Fr^.PC := PC;
            if not DefineOwnChecked(R[A], Key, VB, pfConfigurable or pfAccessor or Ord(Bool) * pfEnumerable) then goto LThrow;
          end;
        end;

      opClosure: XFastClosure(Fr, R, A, I shr 40);
      opClassSetup:
        begin
          Fr^.PC := PC;
          if Tpl^.Loaded and not (OpdClassCtor(R[A])) then begin Fr^.PC := PC; XBadOperand; goto LThrow; end;
          { R[A] constructor closure, R[B] parent (C = 1 when derived) }
          VB := R[(I shr 24) and $FFFF];
          if (I shr 40) = 1 then
          begin
            if VB = VNull then V := VNull
            else
            begin
              if not IsConstructorV(VB) then begin ThrowTypeError('Class extends value is not a constructor or null'); goto LThrow; end;
              if not GetV(VB, AtomPrototype, V) then goto LThrow;
              if not IsObject(V) and (V <> VNull) then
              begin
                ThrowTypeError('Class extends value does not have valid prototype property');
                goto LThrow;
              end;
            end;
          end
          else V := ObjectProto;
          O := NewPlainObject(V, 8);
          V := MkPtr(O);
          AddProperty(O, AtomConstructor, R[A], pfHidden);
          O := ObjOf(R[A]);
          O^.OFlags := O^.OFlags or 1;
          if (I shr 40) = 1 then
          begin
            O^.OFlags := O^.OFlags or 2;
            if IsObject(R[(I shr 24) and $FFFF]) then SetProto(O, R[(I shr 24) and $FFFF]);
          end;
          O := ObjOf(R[A]);
          O^.Aux1 := V;
          WriteBarrier(@O^.Hdr, V);
          AddProperty(O, AtomPrototype, V, 0);
        end;
      opClassField:
        begin
          if Tpl^.Loaded and not (OpdClosure(R[A]) and OpdClosure(R[(I shr 24) and $FFFF])) then begin Fr^.PC := PC; XBadOperand; goto LThrow; end;
          V := R[(I shr 24) and $FFFF];
          ObjOf(V)^.Aux1 := ObjOf(R[A])^.Aux1;
          { the initializer may be in old space and the class's home object in the nursery }
          WriteBarrier(@ObjOf(V)^.Hdr, ObjOf(V)^.Aux1);
          DefineOwn(R[A], AtomFieldInit, V, 0);
        end;

      opGetIter:
        begin
          { the iterator record: R[A] the iterator (undefined once done), R[A + 1] its next method }
          Fr^.PC := PC;
          if not GetIteratorRec(R[(I shr 24) and $FFFF], V, VA) then goto LThrow;
          R[A] := V;
          R[A + 1] := VA;
        end;
      opForIn:
        begin
          Fr^.PC := PC;
          if not ForInKeys(R[(I shr 24) and $FFFF], V, VB) then goto LThrow;
          R[A] := V;
          R[I shr 40] := VB;
          R[A + 1] := ArrayIterNextFnOf;   { not the threadvar directly: FPC 3.3.1+3 gave this load an absolute
                                             relocation (R_X86_64_32S) here; tools/tlsscan.py caught it }
        end;
      opIterNext:
        begin
          B := (I shr 24) and $FFFF;
          VB := R[B];
          if not IsObject(VB) then
          begin
            { a done iterator record: no next() call, the value stays as it is (undefined in patterns) }
            Inc(PC, SarInt64(Int64(I), 40));
            Continue;
          end;
          O := ObjOf(VB);
          if (O^.OKind = okIterator) and (O^.OFlags = 0) and (R[B + 1] = ArrayIterNextFn) then
          begin
            VA := O^.Aux1;
            CI := IntOf(O^.Aux2);
            if VA = VUndefined then
            begin
              R[B] := VUndefined;   { done: nothing to close }
              Inc(PC, SarInt64(Int64(I), 40));
              Continue;
            end;
            if (ObjOf(VA)^.Elements <> nil) and ((ObjOf(VA)^.OFlags and 64) = 0) and
               (ObjOf(VA)^.OKind in [okArray, okArguments]) then
            begin
              if CI >= Integer(ObjOf(VA)^.Elements^.Len) then
              begin
                O^.Aux1 := VUndefined;
                R[B] := VUndefined;
                Inc(PC, SarInt64(Int64(I), 40));
                Continue;
              end;
              V := ObjOf(VA)^.Elements^.Data[CI];
              if V <> VHole then
              begin
                R[A] := V;
                O^.Aux2 := MkInt(CI + 1);
                Continue;
              end;
            end;
          end;
          Fr^.PC := PC;
          { a suspended generator with the intrinsic next: resumed in this Execute (Kind 4) }
          if (O^.OKind = okGenerator) and (O^.OFlags <= 1) and (R[B + 1] = GenNextFn) and not MultiRealm then
          begin
            if not XGenInline(VB, Fr^.Base + A) then
            begin
              R[B] := VUndefined;   { no room for its frame: a next() that throws, as below }
              goto LThrow;
            end;
            goto LReload;
          end;
          if not IteratorStepRec(VB, R[B + 1], V, Done) then
          begin
            R[B] := VUndefined;   { an abrupt next() leaves the iterator done (7.4.8): it is not closed }
            goto LThrow;
          end;
          if Done then
          begin
            R[B] := VUndefined;
            Inc(PC, SarInt64(Int64(I), 40));
          end
          else R[A] := V;
        end;
      opIterClose:
        if IsObject(R[A]) then
        begin
          Fr^.PC := PC;
          VB := R[A];
          R[A] := VUndefined;
          if not IteratorCloseV(VB, False) then goto LThrow;
        end;
      opYieldStar:
        begin
          Fr^.PC := PC;
          B := (I shr 24) and $FFFF;
          J := IntOf(R[B + 3]);
          V := R[B + 2];
          R[B + 3] := MkInt(0);
          if (J = 0) and (R[B + 1] = GenNextFn) and IsObject(R[B]) and (ObjOf(R[B])^.OKind = okGenerator) then
          begin
            { a generator stepped by its intrinsic next (IteratorStepImpl's shortcut): resumed here, its value and
              done read without the iterator result object next would make for them (a fresh object nothing else
              sees); a raw result (its own yield* of another iterator's) goes on as next's result would }
            GenYieldRaw := False;
            if not GeneratorResume(R[B], V, 0, VB, Done) then goto LThrow;
            if GenYieldRaw then
            begin
              GenYieldRaw := False;
              VA := VB;
            end
            else
            begin
              if Done then
              begin
                R[A] := VB;
                Continue;
              end;
              R[B + 2] := VB;
              if Fr^.Kind = 4 then
              begin
                { a for-of's generator (Kind 4): suspended at the step, the consumer gets the value }
                J := Fr^.RetIdx;
                SuspendKeep(Fr, Tpl, R, -(B + 2) - 2, PC - 1, Integer(Code[PC - 1] shr 40), VB);
                GenYielded := False;
                VStack[J] := VB;
                goto LReload;
              end;
              if (Fr^.Kind <> 3) or (FrameTop - 1 <> StopFrame) then
              begin
                ThrowError('SyntaxError', 'yield outside a running generator');
                goto LThrow;
              end;
              { the value yielded as it is (the step runs again): the outer next makes its result }
              SuspendKeep(Fr, Tpl, R, -(B + 2) - 2, PC - 1, Integer(Code[PC - 1] shr 40), VB);
              GenYieldRaw := False;
              SuspendedByAwait := False;
              Res := VB;
              begin Result := True; goto LDone; end;
            end;
          end
          else
          case J of
            0: begin
                 if not IsCallable(R[B + 1]) then begin ThrowTypeError('iterator.next is not a function'); goto LThrow; end;
                 if not CallValue(R[B + 1], R[B], @V, 1, VA) then goto LThrow;
               end;
            1: begin
                 if not GetV(R[B], AtomOf('throw'), VB) then goto LThrow;
                 if IsNullish(VB) then
                 begin
                   { no throw method: close the iterator, then a TypeError }
                   if not IteratorCloseV(R[B], False) then goto LThrow;
                   ThrowTypeError('The iterator does not provide a ''throw'' method');
                   goto LThrow;
                 end;
                 if not IsCallable(VB) then
                 begin
                   XThrowThrowNotCallable;
                   goto LThrow;
                 end;
                 { the received value from its register: the throw getter may have collected }
                 V := R[B + 2];
                 if not CallValue(VB, R[B], @V, 1, VA) then goto LThrow;
               end;
          else
            begin
              if not GetV(R[B], AtomReturn, VB) then goto LThrow;
              if IsNullish(VB) then begin Pending := NewRetComp(R[B + 2]); goto LThrow; end;
              if not IsCallable(VB) then begin ThrowTypeError(SErrorIteratorReturnMustBeCallable); goto LThrow; end;
              V := R[B + 2];
              if not CallValue(VB, R[B], @V, 1, VA) then goto LThrow;
            end;
          end;
          if not IsObject(VA) then begin ThrowIterResultNotObject(VA); goto LThrow; end;
          R[B + 2] := VA;   { rooted while done and value are read }
          if not GetV(VA, AtomDone, V) then goto LThrow;
          if ToBool(V) then
          begin
            if not GetV(R[B + 2], AtomValue, V) then goto LThrow;
            if J = 2 then begin Pending := NewRetComp(V); goto LThrow; end;
            R[A] := V;
            Continue;
          end;
          { yield the inner result as is; resume here with the next received value and mode }
          if Fr^.Kind = 4 then
          begin
            { a for-of's generator (Kind 4): suspended at the step, the consumer gets the inner result }
            V := R[B + 2];
            J := Fr^.RetIdx;
            SuspendKeep(Fr, Tpl, R, -(B + 2) - 2, PC - 1, Integer(Code[PC - 1] shr 40), V);
            GenYielded := False;
            if not XGenConsumerTake(V, J) then goto LThrow;
            goto LReload;
          end;
          if (Fr^.Kind <> 3) or (FrameTop - 1 <> StopFrame) then
          begin
            ThrowError('SyntaxError', 'yield outside a running generator');
            goto LThrow;
          end;
          V := R[B + 2];
          SuspendKeep(Fr, Tpl, R, -(B + 2) - 2, PC - 1, Integer(Code[PC - 1] shr 40), V);   { the step runs again }
          GenYieldRaw := True;
          SuspendedByAwait := False;
          Res := V;
          begin Result := True; goto LDone; end;
        end;
      opLoadCallee: R[A] := Fr^.Closure;
      opArgCount: R[A] := MkInt(Fr^.Argc and FRAME_ARGC);
      opSuperCallUp:
        begin
          Fr^.PC := PC;
          if Tpl^.Loaded and not (IsObject(R[A])) then begin Fr^.PC := PC; XBadOperand; goto LThrow; end;
          Argc := (I shr 24) and $FFFF;
          if ((I shr 40) and SUPER_UP_SPREAD) <> 0 then
          begin
            { the arguments as opSuperCallV takes them: the array in R[A + 2], into the registers from R[A + 2] }
            if Tpl^.Loaded and not OpdArray(R[A + 2]) then begin XBadOperand; goto LThrow; end;
            O := ObjOf(R[A + 2]);
            Argc := ArrayLen(O);
            if StackOver(Fr^.Base + A + 2 + Argc + 4) then
            begin
              ThrowError('RangeError', 'Maximum call stack size exceeded'); goto LThrow;
            end;
            for J := 0 to Argc - 1 do
            begin
              V := O^.Elements^.Data[J];
              if V = VHole then V := VUndefined;
              R[A + 2 + J] := V;
            end;
          end;
          VA := ObjOf(R[A])^.Shape^.Proto;
          if not IsConstructorV(VA) then begin ThrowTypeError('Super constructor is not a constructor'); goto LThrow; end;
          StackTop := Max(StackTop, Fr^.Base + A + 2 + Argc);
          if not Construct(VA, @R[A + 2], Argc, R[A + 1], V) then goto LThrow;
          StackTop := Fr^.Base + Tpl^.MaxRegs;
          { BindThisValue through the constructor's this, an upvalue of this arrow }
          Ups := PValueArray(PtrOf(ObjOf(Fr^.Closure)^.Aux2));
          U := PUpval(PtrOf(Ups^.Data[(I shr 40) and (SUPER_UP_SPREAD - 1)]));
          if U^.StackIndex >= 0 then VB := VStack[U^.StackIndex] else VB := U^.Value;
          if VB <> VHole then
          begin
            ThrowError('ReferenceError', 'Super constructor may only be called once');
            goto LThrow;
          end;
          if U^.StackIndex >= 0 then VStack[U^.StackIndex] := V
          else
          begin
            U^.Value := V;
            WriteBarrier(@U^.Hdr, V);
          end;
          { (the result stays in A + 2 while the field initializers run: R[A] is read after them) }
          SuperCallDone(Fr, A + 2);
          R[A + 1] := VUndefined;
          R[A + 2] := V;
          if not RunFieldInit(R[A], V) then goto LThrow;
          R[A] := R[A + 2];
        end;
      opGetAsyncIter:
        begin
          Fr^.PC := PC;
          VB := R[(I shr 24) and $FFFF];
          if IsNullish(VB) then begin ThrowNotIterable(VB, ''); goto LThrow; end;
          if not GetElemV(VB, SymAsyncIterator, V) then goto LThrow;
          if IsNullish(V) then
          begin
            { 7.4.2 step 1.b: the sync iterator, wrapped by CreateAsyncFromSyncIterator }
            if not GetIteratorRec(R[(I shr 24) and $FFFF], VA, V) then goto LThrow;
            R[A] := VA; R[A + 1] := V;
            if not CallAsyncFromSyncHook(R[A], R[A + 1], V) then goto LThrow;
          end
          else
          begin
            if not IsCallable(V) then begin ThrowNotIterable(R[(I shr 24) and $FFFF], ''); goto LThrow; end;
            if not CallValue(V, R[(I shr 24) and $FFFF], nil, 0, V) then goto LThrow;
            if not IsObject(V) then begin ThrowTypeError('async iterator is not an object'); goto LThrow; end;
          end;
          R[A] := V;
          if not GetV(V, AtomNext, VA) then goto LThrow;
          R[A + 1] := VA;
        end;
      opIterCallNext:
        begin
          Fr^.PC := PC;
          B := (I shr 24) and $FFFF;
          if not IsCallable(R[B + 1]) then
          begin
            R[B] := VUndefined;
            ThrowTypeError('iterator.next is not a function');
            goto LThrow;
          end;
          if not CallValue(R[B + 1], R[B], nil, 0, V) then begin R[B] := VUndefined; goto LThrow; end;
          R[A] := V;
        end;
      opIterUnpack:
        begin
          Fr^.PC := PC;
          if not IsObject(R[A]) then begin ThrowIterResultNotObject(R[A]); goto LThrow; end;
          if not GetV(R[A], AtomDone, V) then goto LThrow;
          if ToBool(V) then
          begin
            R[(I shr 24) and $FFFF] := VUndefined;
            Inc(PC, SarInt64(Int64(I), 40));
            Continue;
          end;
          if not GetV(R[A], AtomValue, V) then goto LThrow;
          R[A] := V;
        end;
      opAsyncIterReturn:
        begin
          Fr^.PC := PC;
          VB := R[(I shr 24) and $FFFF];
          if not IsObject(VB) then begin Inc(PC, SarInt64(Int64(I), 40)); Continue; end;
          if not GetV(VB, AtomReturn, V) then goto LThrow;
          if IsNullish(V) then begin Inc(PC, SarInt64(Int64(I), 40)); Continue; end;
          { AsyncIteratorClose: GetMethod refuses a return that is not callable }
          if not IsCallable(V) then begin ThrowTypeError(SErrorIteratorReturnMustBeCallable); goto LThrow; end;
          if not CallValue(V, R[(I shr 24) and $FFFF], nil, 0, V) then goto LThrow;
          R[A] := V;
        end;
      opIterCheckObj:
        if not IsObject(R[A]) then
        begin
          Fr^.PC := PC;
          ThrowIterResultNotObject(R[A]);
          goto LThrow;
        end;
      opYieldStarAsync:
        begin
          { 15.5.5 yield* for async generators, as phases (R[B + 4]): 0 call the inner method for the received
            mode, then await its result (phase 1, or 3 for return); 1/3 the awaited inner result: done ends the
            yield* (3: with a return completion of its value, which step 7.c does not await) or its value is
            yielded (phase 0); 2 throw without a throw method: the closing return() result awaited, then a
            TypeError; 4 return without a return method: the received value awaited, then the return }
          Fr^.PC := PC;
          if (Fr^.Kind <> 3) or (FrameTop - 1 <> StopFrame) then
          begin
            ThrowError('SyntaxError', 'yield outside a running generator');
            goto LThrow;
          end;
          B := (I shr 24) and $FFFF;
          J := IntOf(R[B + 4]);
          case J of
            0:
              begin
                CI := IntOf(R[B + 3]);
                V := R[B + 2];
                R[B + 3] := MkInt(0);
                case CI of
                  0: begin
                       if not IsCallable(R[B + 1]) then begin ThrowTypeError('iterator.next is not a function'); goto LThrow; end;
                       if not CallValue(R[B + 1], R[B], @V, 1, VA) then goto LThrow;
                       R[B + 4] := MkInt(1);
                     end;
                  1: begin
                       if not GetV(R[B], AtomOf('throw'), VB) then goto LThrow;
                       if IsNullish(VB) then
                       begin
                         if not GetV(R[B], AtomReturn, VB) then goto LThrow;
                         if IsNullish(VB) then begin ThrowTypeError('The iterator does not provide a ''throw'' method'); goto LThrow; end;
                         if not IsCallable(VB) then begin ThrowTypeError(SErrorIteratorReturnMustBeCallable); goto LThrow; end;
                         if not CallValue(VB, R[B], nil, 0, VA) then goto LThrow;
                         R[B + 4] := MkInt(2);
                       end
                       else
                       begin
                         if not IsCallable(VB) then
                         begin
                           XThrowThrowNotCallable;
                           goto LThrow;
                         end;
                         { the received value from its register: a getter on the way may have collected }
                         V := R[B + 2];
                         if not CallValue(VB, R[B], @V, 1, VA) then goto LThrow;
                         R[B + 4] := MkInt(1);
                       end;
                     end;
                else
                  begin
                    if not GetV(R[B], AtomReturn, VB) then goto LThrow;
                    { the received value from its register: the return getter may have collected }
                    V := R[B + 2];
                    if IsNullish(VB) then
                    begin
                      VA := V;
                      R[B + 4] := MkInt(4);
                    end
                    else
                    begin
                      if not IsCallable(VB) then begin ThrowTypeError(SErrorIteratorReturnMustBeCallable); goto LThrow; end;
                      if not CallValue(VB, R[B], @V, 1, VA) then goto LThrow;
                      R[B + 4] := MkInt(3);
                    end;
                  end;
                end;
                { await VA, then run again }
                SuspendKeep(Fr, Tpl, R, B + 2, PC - 1, Integer(Code[PC - 1] shr 40), VA);
                SuspendedByAwait := True;
                GenYieldRaw := False;
                Res := VA;
                begin Result := True; goto LDone; end;
              end;
            1, 3:
              begin
                VA := R[B + 2];
                if not IsObject(VA) then begin R[B + 4] := MkInt(0); ThrowIterResultNotObject(VA); goto LThrow; end;
                if not GetV(VA, AtomDone, V) then begin R[B + 4] := MkInt(0); goto LThrow; end;
                if ToBool(V) then
                begin
                  if not GetV(R[B + 2], AtomValue, V) then begin R[B + 4] := MkInt(0); goto LThrow; end;
                  if J = 3 then
                  begin
                    R[B + 4] := MkInt(0);
                    Pending := NewRetComp(V);
                    goto LThrow;
                  end;
                  R[B + 4] := MkInt(0);
                  R[A] := V;
                  Continue;
                end;
                if not GetV(R[B + 2], AtomValue, V) then begin R[B + 4] := MkInt(0); goto LThrow; end;
                R[B + 4] := MkInt(0);
                SuspendKeep(Fr, Tpl, R, -(B + 2) - 2, PC - 1, Integer(Code[PC - 1] shr 40), V);
                SuspendedByAwait := False;
                GenYieldRaw := False;
                Res := V;
                begin Result := True; goto LDone; end;
              end;
            2:
              begin
                R[B + 4] := MkInt(0);
                if not IsObject(R[B + 2]) then ThrowIterResultNotObject(R[B + 2])
                else ThrowTypeError('The iterator does not provide a ''throw'' method');
                goto LThrow;
              end;
          else
            begin
              { 4: the awaited received value is returned }
              R[B + 4] := MkInt(0);
              Pending := NewRetComp(R[B + 2]);
              goto LThrow;
            end;
          end;
        end;
      opSetFnName:
        begin
          Fr^.PC := PC;
          if Tpl^.Loaded and not (OpdDefineTarget(R[A], AtomName)) then begin Fr^.PC := PC; XBadOperand; goto LThrow; end;
          if not ToPropKey(R[(I shr 24) and $FFFF], Key) then goto LThrow;
          case I shr 40 of
            1: if not SetFnNameFromKey(R[A], Key, 'get') then goto LThrow;
            2: if not SetFnNameFromKey(R[A], Key, 'set') then goto LThrow;
          else
            if not SetFnNameFromKey(R[A], Key, '') then goto LThrow;
          end;
        end;
      opCheckHole:
        if R[A] = VHole then
        begin
          Fr^.PC := PC;
          XThrowTDZ(PStr(PtrOf(K[I shr 40])));
          goto LThrow;
        end;
      opHasGlobalRef:
        begin
          IC := @Tpl^.ICs[I shr 40];
          if ObjOf(GlobalObj)^.Shape = IC^.Shape then R[A] := VTrue
          else
          begin
            Fr^.PC := PC;
            if not XHasGlobalRef(IC^.Key, Bool) then goto LThrow;
            R[A] := MkBool(Bool);
          end;
        end;
      opSetGlobalRef:
        begin
          IC := @Tpl^.ICs[I shr 40];
          B := (I shr 24) and $FFFF;
          O := ObjOf(GlobalObj);
          if (R[B] = VTrue) and (O^.Shape = IC^.Shape) then SetSlot(O, IC^.Slot, R[A])
          else
          begin
            Fr^.PC := PC;
            if not XSetGlobalRef(IC, R[A], R[B] = VTrue, Tpl^.IsStrict) then goto LThrow;
          end;
        end;
      opThrowConst:
        begin
          Fr^.PC := PC;
          { B = 1: 13.5.1.2 delete of a super reference; 3: a ReferenceError with the message Consts[C] (Annex B call
            assignment targets); 4: a TypeError with the message Consts[C] (an enum member with no initializer after a
            member that is no Number) }
          case (I shr 24) and $FFFF of
            1: ThrowError('ReferenceError', 'Unsupported reference to ''super''');
          else XThrowConstMessage((I shr 24) and $FFFF, PStr(PtrOf(K[I shr 40])));
          end;
          goto LThrow;
        end;
      opCheckType:
        if not XTypeOK(R[A], I shr 40) then
        begin
          Fr^.PC := PC;
          XThrowTypeMismatch(R[A], I shr 40);
          goto LThrow;
        end;
      opMapArgTypes:
        if IsObject(R[A]) and (ObjOf(R[A])^.OKind = okArgumentsOrd) then
        begin
          O := ObjOf(R[A]);
          O^.Aux2 := K[I shr 40];
          WriteBarrier(@O^.Hdr, O^.Aux2);
        end;
      opIntrinsic:
        begin
          Fr^.PC := PC;
          if not XIntrinsic(I shr 40, @R[A], (I shr 24) and $FFFF, V) then goto LThrow;
          R[A] := V;
        end;
      opSuperBase:
        begin
          VB := R[(I shr 24) and $FFFF];
          if IsObject(VB) then R[A] := ObjOf(VB)^.Shape^.Proto else R[A] := VUndefined;
        end;
      opGetSuperB, opSetSuperB:
        begin
          { GetValue / PutValue: ToObject(base) (null: TypeError), then ToPropertyKey, then [[Get]] / [[Set]] with
            this as the receiver }
          Fr^.PC := PC;
          B := (I shr 24) and $FFFF;
          CI := SarInt64(Int64(I), 40);
          if not IsObject(R[B]) then
          begin
            if CI >= 0 then ThrowNullishBase(R[B], MkPtr(Tpl^.ICs[CI].Key), TOp(I and $FF) = opSetSuperB)
            else ThrowNullishBase(R[B], R[-1 - CI], TOp(I and $FF) = opSetSuperB);
            goto LThrow;
          end;
          if CI < 0 then
          begin
            if not ToPropKey(R[-1 - CI], Key) then goto LThrow;
            R[-1 - CI] := KeyToValue(Key);
          end
          else Key := Tpl^.ICs[CI].Key;
          if TOp(I and $FF) = opGetSuperB then
          begin
            if not GetFromObject(ObjOf(R[B]), Key, R[B + 1], V) then goto LThrow;
            R[A] := V;
          end
          else
          begin
            if not SetReceiverHook(R[B], Key, R[A], R[B + 1], Bool) then goto LThrow;
            if not Bool and Tpl^.IsStrict then begin XThrowReadOnlySuper(Key); goto LThrow; end;
          end;
        end;
      opIterCloseThrow:
        if IsObject(R[A]) then
        begin
          VB := R[A];
          R[A] := VUndefined;
          { C = 1: R[B] is the completion; a generator's return completion closes as a normal one would (7.4.11
            IteratorClose step 5: return()'s errors and a non-object result are thrown) }
          if ((I shr 40) = 1) and IsRetComp(R[(I shr 24) and $FFFF]) then
          begin
            Fr^.PC := PC;
            if not IteratorCloseV(VB, False) then goto LThrow;
            Continue;
          end;
          V := Pending;
          Pending := VUndefined;
          IteratorCloseV(VB, True);
          Pending := V;
        end;

      opTry:
        begin
          if HandlerTop >= Length(Handlers) then SetLength(Handlers, HandlerTop * 2 + 64);
          Handlers[HandlerTop].Frame := FrameTop - 1;
          Handlers[HandlerTop].PC := PC + SarInt64(Int64(I), 40);
          Handlers[HandlerTop].ExcIdx := Fr^.Base + A;
          Handlers[HandlerTop].Kind := (I shr 24) and $FFFF;
          Inc(HandlerTop);
        end;
      opEndTry: Dec(HandlerTop);
      opThrow:
        begin
          Fr^.PC := PC;
          Pending := R[A];
          goto LThrow;
        end;
      opRegExp:
        begin
          Fr^.PC := PC;
          if not Assigned(RegExpCreateHook) then begin ThrowError('SyntaxError', 'RegExp is not available'); goto LThrow; end;
          if not CallRegExpCreateHook(PStr(PtrOf(K[I shr 40])), (I shr 24) and $FFFF, V) then goto LThrow;
          R[A] := V;
        end;
      opYield, opAwait:
        begin
          Fr^.PC := PC;
          SuspendedByAwait := TOp(I and $FF) = opAwait;
          if (Fr^.Kind = 4) and (TOp(I and $FF) = opYield) then
          begin
            { a for-of's generator yields: suspended, its value in the consumer's register }
            PushRoot(R[(I shr 24) and $FFFF]);
            J := Fr^.RetIdx;
            SaveSuspension(Fr, Tpl, R, A, PC, Integer(Code[PC - 1] shr 40));
            GenYielded := False;
            VStack[J] := RootAt(TempTop - 1);
            PopRoots(1);
            goto LReload;
          end;
          if (Fr^.Kind <> 3) or (FrameTop - 1 <> StopFrame) then
          begin
            ThrowError('SyntaxError', 'yield outside a running generator');
            goto LThrow;
          end;
          { SaveSuspension may grow the state array (a collection): the value is read back from a root }
          PushRoot(R[(I shr 24) and $FFFF]);
          SaveSuspension(Fr, Tpl, R, A, PC, Integer(Code[PC - 1] shr 40));
          Res := RootAt(TempTop - 1);
          PopRoots(1);
          begin Result := True; goto LDone; end;
        end;
      opGenStart:
        begin
          { the generator object (OrdinaryCreateFromConstructor: the function's prototype property, else the
            intrinsic), suspended at start, is this call's result }
          Fr^.PC := PC;
          V := FunctionPrototypeOf(Fr^.Closure);
          if not IsObject(V) then
            if Tpl^.IsAsync then V := AsyncGeneratorProto else V := GeneratorProto;
          PushRoot(V);
          E := NewValueArray(Tpl^.MaxRegs + 4 + Tpl^.GenHandlerRoom);
          PushRoot(MkPtr(E));
          O := NewObject(RootShapeFor(RootAt(TempTop - 2)), 0, okGenerator);
          O^.Aux1 := Fr^.Closure;
          O^.Aux2 := RootAt(TempTop - 1);
          O^.OFlags := 0;
          PopRoots(2);
          Fr^.NewTarget := MkPtr(O);
          SaveSuspension(Fr, Tpl, R, -1, PC, Integer(Code[PC - 1] shr 40));
          GenYielded := False;
          V := Fr^.NewTarget;
          SetKindFlags(ObjOf(V), 0);   { suspended start }
          if Tpl^.IsAsync then V := CallAsyncGenStartHook(V);
          if FrameTop = StopFrame then
          begin
            Res := V;
            begin Result := True; goto LDone; end;
          end;
          if Fr^.Kind <> 2 then VStack[Fr^.RetIdx] := V;
          goto LReload;
        end;
      opDefMethodC:
        begin
          Fr^.PC := PC;
          V := R[(I shr 24) and $FFFF];
          if Tpl^.Loaded and not (IsObject(R[A]) and OpdClosure(V)) then begin Fr^.PC := PC; XBadOperand; goto LThrow; end;
          ObjOf(V)^.Aux1 := R[A];
          WriteBarrier(@ObjOf(V)^.Hdr, R[A]);
          if not ToPropKey(R[I shr 40], Key) then goto LThrow;
          if Tpl^.Loaded and not OpdDefineObject(R[A]) then begin Fr^.PC := PC; XBadOperand; goto LThrow; end;
          { DefineMethodProperty: DefinePropertyOrThrow fails on a non-configurable own property (a class's prototype) }
          CI := ShapeLookup(ObjOf(R[A])^.Shape, Key);
          if (CI >= 0) and ((ObjOf(R[A])^.Shape^.PFlags[CI] and pfConfigurable) = 0) then
          begin
            ThrowTypeError('Cannot redefine a non-configurable property with a computed method name');
            goto LThrow;
          end;
          if not DefineOwnChecked(R[A], Key, R[(I shr 24) and $FFFF], pfHidden) then goto LThrow;
        end;
      opDefGetterC, opDefSetterC:
        begin
          Fr^.PC := PC;
          CI := I shr 40;
          Bool := (CI and DEF_ACCESSORC_ENUM) <> 0;   { enumerable: an object literal's accessor (a class's is not) }
          if not ToPropKey(R[CI and OPERAND_REG_MASK], Key) then goto LThrow;
          B := (I shr 24) and $FFFF;
          if Tpl^.Loaded and not (OpdDefineObject(R[A]) and OpdClosure(R[B])) then
            begin Fr^.PC := PC; XBadOperand; goto LThrow; end;
          CI := ShapeLookup(ObjOf(R[A])^.Shape, Key);
          if (CI >= 0) and ((ObjOf(R[A])^.Shape^.PFlags[CI] and pfConfigurable) = 0) then
          begin
            ThrowTypeError('Cannot redefine a non-configurable property with a computed accessor name');
            goto LThrow;
          end;
          ObjOf(R[B])^.Aux1 := R[A];
          WriteBarrier(@ObjOf(R[B])^.Hdr, R[A]);
          O := ObjOf(R[A]);
          CI := ShapeLookup(O^.Shape, Key);
          if (CI >= 0) and ((O^.Shape^.PFlags[CI] and pfAccessor) <> 0) then
          begin
            U := PUpval(PtrOf(GetSlot(O, CI)));
            if TOp(I and $FF) = opDefGetterC then PAccessor(U)^.Getter := R[B] else PAccessor(U)^.Setter := R[B];
            WriteBarrier(@PAccessor(U)^.Hdr, R[B]);
          end
          else
          begin
            if TOp(I and $FF) = opDefGetterC then VB := MkPtr(NewAccessor(R[B], VUndefined))
            else VB := MkPtr(NewAccessor(VUndefined, R[B]));
            if not DefineOwnChecked(R[A], Key, VB, pfConfigurable or pfAccessor or Ord(Bool) * pfEnumerable) then goto LThrow;
          end;
        end;

    else
      begin
        Fr^.PC := PC;
        XThrowUnimplemented(I and $FF);
        goto LThrow;
      end;
    end;
    Continue;
LBackEdge:
    { a taken backward jump: the poll of a spent limit }
    if Interrupt <> 0 then
    begin
      Fr^.PC := PC;
      XAbort(1);
      goto LThrow;
    end;
    {$IFDEF GOCCIA_JIT}
    { a counted run's loop: into its compiled code }
    if Counted and (JitEnabled = 1) and not JitBlocked and JitWorthRun(Tpl) then
    begin
      PC := XJitRun(Fr, PC);
      if PC < 0 then
      begin
        InjectThrow := True;
        goto LReload;
      end;
    end;
    {$ENDIF}
    Continue;
LThrow:
    if ThrowTrace then XTraceThrow;
    { a host's cancellation requested by a native that then threw is the run's end, not an error a handler takes }
    if (Interrupt <> 0) and not Aborting and RunAbortRequested then
    begin
      Fr^.PC := PC;
      XAbort(1);
    end;
    { a memory refusal on its way out: what the script holds is measured here, and the last of a row ends the run }
    if MemUnsettled and not Aborting and not IsRetComp(Pending) then
    begin
      Fr^.PC := PC;
      if MemoryRefusalLeaves(StopFrame) then XAbort(3);
    end;
    { an abort: no handler of this activation runs }
    if Aborting then
      while (HandlerTop > 0) and (Handlers[HandlerTop - 1].Frame >= StopFrame) do
        Dec(HandlerTop);
    { find a handler in a frame this activation owns; a generator's return completion passes catch handlers }
    if IsRetComp(Pending) then
      while (HandlerTop > 0) and (Handlers[HandlerTop - 1].Frame >= StopFrame) and (Handlers[HandlerTop - 1].Kind = 0) do
        Dec(HandlerTop);
    if (HandlerTop > 0) and (Handlers[HandlerTop - 1].Frame >= StopFrame) then
    begin
      Dec(HandlerTop);
      H := @Handlers[HandlerTop];
      while FrameTop - 1 > H^.Frame do
      begin
        CloseUpvals(FrameAt(FrameTop - 1)^.Base);
        if FrameAt(FrameTop - 1)^.Kind = 4 then XGenUnwind;
        Dec(FrameTop);
      end;
      FrameAt(FrameTop - 1)^.PC := H^.PC;
      VStack[H^.ExcIdx] := Pending;
      Pending := VUndefined;
      goto LReload;
    end;
    while FrameTop > StopFrame do
    begin
      CloseUpvals(FrameAt(FrameTop - 1)^.Base);
      if (FrameAt(FrameTop - 1)^.Kind = 4) and (FrameTop - 1 > StopFrame) then XGenUnwind
      else if FrameAt(FrameTop - 1)^.Kind = 4 then GenDone(ObjOf(FrameAt(FrameTop - 1)^.NewTarget));
      Dec(FrameTop);
    end;
    Res := VUndefined;
    begin Result := False; goto LDone; end;
  end;
LDone:
  if CurRealm <> R0 then SwitchRealm(R0);
end;

{ Runs the frame native code just pushed (Kind 0, template Tpl) to its return. A built-in's callback is often a few
  instructions that FastLoop runs to the return itself; such a call is over without Execute, whose entry would cost
  more than the callback. Everything else goes on in Execute from where FastLoop left it }
function RunPushedFrame(Tpl: PFuncTemplate; var Res: TValue): Boolean;
var Fr: PFrame; Code: PQWord; PC, StopFrame: Integer; R: PValue; Op: TOp;
begin
  StopFrame := FrameTop - 1;
  {$IFNDEF GOCCIA_OPSTATS}
  Fr := FrameAt(StopFrame);
  Code := @Tpl^.Code[0];
  PC := Fr^.PC;
  if FastOp[Code[PC] and $FF] and
     not ({$IFNDEF GOCCIA_NO_THREADS}InstrCounted or {$ENDIF}CoverageOn or ProfileOn or MultiRealm) then
  begin
    StackTop := Fr^.Base + Tpl^.MaxRegs;
    R := @VStack[Fr^.Base];
    {$IFDEF GOCCIA_NO_THREADS}
    if InstrCounted then PC := FastLoopCounted(Code, PC, R, Tpl^.KBase, Tpl^.ICBase, Fr, StopFrame)
    else
    {$ENDIF}
      PC := FastLoop(Code, PC, R, Tpl^.KBase, Tpl^.ICBase, Fr, StopFrame);
    { below zero: another frame runs now, or an error is thrown (InjectThrow) }
    if PC >= 0 then
    begin
      Op := TOp(Code[PC] and $FF);
      if ((Op = opRet) or (Op = opRetUndef))
         {$IFDEF GOCCIA_NO_THREADS}and (not InstrCounted or (InstrLeft > 0)){$ENDIF} then
      begin
        { Execute's opRet for a frame of Kind 0 that ends at StopFrame, charged as there }
        {$IFDEF GOCCIA_NO_THREADS}if InstrCounted then Dec(InstrLeft);{$ENDIF}
        if Op = opRet then Res := R[InsA(Code[PC])] else Res := VUndefined;
        CloseUpvals(Fr^.Base);
        while (HandlerTop > 0) and (Handlers[HandlerTop - 1].Frame >= StopFrame) do Dec(HandlerTop);
        Dec(FrameTop);
        Exit(True);
      end;
      Fr^.PC := PC;
    end;
  end;
  {$ENDIF}
  Result := Execute(StopFrame, Res);
end;

{ ---------------- entry ---------------- }

{$IFDEF GOCCIA_JIT}
{ unmaps the code this thread's engine published, and empties its list. At process exit the registry's cleanup runs
  after the RTL released the main thread's managed threadvars: the list is gone while its count is not, and the
  kernel takes the mappings with the process }
procedure JitReleaseCodeMappings;
var I: Integer; Mapping: TJitCodeMapping;
begin
  for I := 0 to Min(JitCodeMappingCount, Length(JitCodeMappings)) - 1 do
  begin
    Mapping := JitCodeMappings[I];
    Fpmunmap(Mapping.Address, Mapping.Size);
  end;
  JitCodeMappings := nil;
  JitCodeMappingCount := 0;
  if JitSpareCode.Address <> nil then Fpmunmap(JitSpareCode.Address, JitSpareCode.Size);
  JitSpareCode.Address := nil;
  { the thread's next engine looks for itself: the memory or the place this one missed may be there again }
  JitPlaceTried := False;
  JitNoPlace := False;
end;
{$ENDIF}

{ Release the engine's compiled code and its instanceof cache before HeapDone frees its shapes. The stubs its thread's
  engines share go with the last of them that compiled. }
procedure JitEngineDone;
{$IFDEF GOCCIA_JIT}
var I: Integer;
begin
  OptInstalled := False;
  JitReleaseCodeMappings;
  { the define and private-member caches of the engine's templates: this thread's, as its code mappings are }
  for I := 0 to JitDefListCount - 1 do FreeMem(JitDefList[I]);
  for I := 0 to JitPrivListCount - 1 do FreeMem(JitPrivList[I]);
  JitDefList := nil; JitPrivList := nil; JitDefListCount := 0; JitPrivListCount := 0;
  ODblShapes := nil; ODblShapeCount := 0;
  { the closure cells: the engine's code that held them is gone, and the closures they name die with its heap }
  OptReleaseCells;
  JitFreeInstOf;
  JitCompilerDone;
end;
{$ELSE}
begin
end;
{$ENDIF}

procedure VMDone;
var Atoms: PTypeofAtoms; I: Integer;
begin
  ReleaseSharedBudget;
  NativeWorkHook := nil;
  NativeWaitHook := nil;
  CompileLimitHook := nil;
  JitEngineDone;
  Atoms := TypeofAtoms;
  if Atoms <> nil then Dispose(Atoms);
  TypeofAtoms := nil;
  OSFree(VStack, STACK_CAP * SizeOf(TValue));
  VStack := nil; StackTop := 0;
  {$IFDEF CPUWASM}
  FreeFrameChunks;
  {$ELSE}
  OSFree(Frames, FRAME_CAP * SizeOf(TFrame));
  Frames := nil;
  {$ENDIF}
  FrameTop := 0; Handlers := nil; HandlerTop := 0;
  if OpenUpvals <> nil then FreeMem(OpenUpvals);
  OpenUpvals := nil; OpenCount := 0; OpenCap := 0;
  if AsideUpvals <> nil then FreeMem(AsideUpvals);
  AsideUpvals := nil; AsideCount := 0;
  { a registered root's value goes with the heap: the thread's next engine roots the same thread variables before its
    set-up assigns them, and a collection in between (GCStress collects at nursery allocations) would scan what they
    still pointed to (#2549). Memory freed before this (Goccia.Weak's state) unregisters its roots first
    (RemoveRoot). }
  for I := 0 to ExtraRootCount - 1 do ExtraRoots[I]^ := VUndefined;
  ExtraRoots := nil; ExtraRootCount := 0;
  GlobalObj := VUndefined; Pending := VUndefined; CurNewTarget := VUndefined; ConstructNT := VUndefined;
  { the realms and the slots their Init procedures registered, and realm 0's global declarations: the thread's next
    engine registers and declares its own }
  Realms := nil; RealmTotal := 0; CurRealm := 0; RealmInit := False; MultiRealm := False;
  { the preludes' private names (XPrivateKeyAt): their key atoms go with the heap }
  PreludePrivCount := 0; PreludePriv := nil;
  { the values the slots name go with the heap too: the thread's next engine registers the same thread variables
    before its set-up assigns them, and a collection in between (GCStress collects at nursery allocations) would scan
    what they still pointed to (#2549) }
  ResetRealmSlots;
  RealmValSlots := nil; RealmPtrSlots := nil; RealmIntSlots := nil;
  GLexCells := nil; GLexNames := nil; GLexConst := nil; GLexHash := nil; GLexCount := 0;
  InjectedGLex := nil; InjectedGLexCount := 0;
  GVarHash := nil; GVarCount := 0;
  GLexTypes := nil; GTypeKeys := nil; GTypeCodes := nil; GTypeRealms := nil; GTypeCount := 0;
end;

{ the register stack, and the frame stack where it is one block: zeroed pages on first touch }
procedure StacksInit;
begin
  VStack := OSAllocReserved(STACK_CAP * SizeOf(TValue),
    {$IFDEF GOCCIA_COMMIT_STEPS}STACK_STEP{$ELSE}STACK_CAP{$ENDIF} * SizeOf(TValue));
  if VStack = nil then raise EOutOfMemory.Create('cannot reserve the register stack');
  {$IFNDEF CPUWASM}
  Frames := OSAllocReserved(FRAME_CAP * SizeOf(TFrame),
    {$IFDEF GOCCIA_COMMIT_STEPS}FRAME_STEP{$ELSE}FRAME_CAP{$ENDIF} * SizeOf(TFrame));
  if Frames = nil then raise EOutOfMemory.Create('cannot reserve the call frame stack');
  {$ENDIF}
  {$IFDEF GOCCIA_COMMIT_STEPS}
  StackUsable := STACK_STEP;
  FrameCap := FRAME_STEP;
  {$ENDIF}
  SetStackBound(STACK_MAX);
end;

procedure VMAttachClone;
begin
  {$IFDEF CPUWASM}
  raise Exception.Create('an engine image cannot be cloned on WebAssembly');
  {$ELSE}
  StacksInit;
  {$IFDEF GOCCIA_COMMIT_STEPS}
  FrameLimit := FrameBound;
  {$ENDIF}
  JitBlocked := JitBlockedNow;
  { the floors from this thread's stack guard (HeapAttachClone's StackGuardInit), as the image's set-up had them }
  ReentryFloor := 0;
  ReentryBackstop := 0;
  FollowStackGuard;
  {$ENDIF}
end;

function VMAttachedVars: TArray<Pointer>;
begin
  {$IFDEF CPUWASM}
  Result := [@VStack, @JitBlocked, @ReentryFloor, @ReentryBackstop];
  {$ELSE}
  Result := [@VStack, @Frames, {$IFDEF GOCCIA_COMMIT_STEPS}@StackLimit, @StackBound, @StackUsable, @FrameLimit, @FrameCap, {$ENDIF}
    @JitBlocked, @ReentryFloor, @ReentryBackstop];
  {$ENDIF}
end;

{ ---- a thread that changes engine ---- }

function CountNesting: TNesting;
begin
  Result.Entries := {$IFDEF GOCCIA_HIDDEN_CALL_STACK}NativeDepth{$ELSE}0{$ENDIF};
  Result.Compiled := {$IFDEF GOCCIA_JIT}JitDepth{$ELSE}0{$ENDIF};
end;

procedure SetNesting(const N: TNesting);
begin
  {$IFDEF GOCCIA_HIDDEN_CALL_STACK}NativeDepth := N.Entries;{$ENDIF}
  {$IFDEF GOCCIA_JIT}JitDepth := N.Compiled;{$ENDIF}
end;

function SetNestingFloor(AEntries: Integer): Integer;
begin
  Result := NestingFloor;
  NestingFloor := AEntries;
end;

procedure StopWords(out AInterrupt, AFrameLimit: PLongInt);
begin
  AInterrupt := @Interrupt;
  AFrameLimit := @FrameLimit;
end;

{ where a stop of the engine's arrives from now on: its two words at the addresses AInterrupt and AFrameLimit, and one
  that reached the old ones since they were copied carried over. The timer thread stores with its lock held, and the
  abort signal stores a request it has again when it is bound }
procedure MoveStops(AOldInterrupt, AInterrupt, AFrameLimit: PLongInt);
{$IFNDEF GOCCIA_NO_THREADS}
var T: TLimitTimer;
{$ENDIF}
begin
  {$IFNDEF GOCCIA_NO_THREADS}
  { a host without threads looks at the clock itself, for the engine that runs }
  T := LimitTimer;
  if T <> nil then
  begin
    LockLimitTimer(T);
    T.PInterrupt := AInterrupt;
    T.PFrameLimit := AFrameLimit;
    { both words, also when the copy of the interrupt has it: a stop that came during the copy can have missed the
      frame limit's }
    if AOldInterrupt^ <> 0 then
    begin
      AInterrupt^ := 1;
      AFrameLimit^ := 0;
    end;
    LeaveCriticalSection(T.Lock);
  end;
  {$ENDIF}
  if ActiveRunAbort <> nil then ActiveRunAbort.Bind(AInterrupt, AFrameLimit);
end;

procedure StopsLeaveThread(AInterrupt, AFrameLimit: PLongInt);
begin
  MoveStops(@Interrupt, AInterrupt, AFrameLimit);
end;

procedure StopsTakeThread(AInterrupt: PLongInt);
begin
  MoveStops(AInterrupt, @Interrupt, @FrameLimit);
  { the host can have put the thread in the interpreter meanwhile (JitInterpretThread) }
  if JitBlockedNow then JitBlocked := True;
end;

procedure VMInit;
var OldTypeof: PTypeofAtoms;
begin
  StackGuardInit;
  FollowStackGuard;
  {$IFDEF GOCCIA_HIDDEN_CALL_STACK}
  { a new engine nests from where the thread is (NestingFloor), whatever an exception that left the counted entries
    kept counted }
  NativeDepth := NestingFloor;
  NativeDepthLent := 0;
  {$ENDIF}
  GCDescribeNative := @DescribeTemplate;
  { not GetMem + FillChar of the 32 MB: 8,192 page faults and 32 MB of RSS in every run, empty script included. The
    frames' about 11 MB likewise (#2861) }
  StacksInit;
  StackTop := 0;
  {$IFDEF CPUWASM}
  FillChar(FrameChunks, SizeOf(FrameChunks), 0);
  FrameChunks[0] := AllocMem(FRAME_CHUNK_SIZE * SizeOf(TFrame));
  if FrameChunks[0] = nil then raise EOutOfMemory.Create('cannot reserve the call frame stack');
  FrameCap := FRAME_CHUNK_SIZE;
  {$ENDIF}
  FrameTop := 0;
  FrameLimitBase := FRAME_MAX;
  FrameLimit := FrameBound;
  { compiled code charges every instruction: with nothing counted, from a counter it never runs out of }
  if not InstrCounted then InstrLeft := INSTR_UNCOUNTED;
  { a new thread's first engine runs its preludes before any limit is armed: blocked from here on a thread that is
    kept in the interpreter }
  JitBlocked := JitBlockedNow;
  SetLength(Handlers, 256);
  HandlerTop := 0;
  OpenUpvals := GetMem(256 * SizeOf(TValue));
  OpenCap := 256;
  OpenCount := 0;
  AsideUpvals := GetMem(UPVALS_ASIDE * SizeOf(TValue));
  AsideCount := 0;
  Pending := VUndefined;
  CurNewTarget := VUndefined;
  ConstructNT := VUndefined;   { a threadvar starts as 0, which is the number 0, not undefined }
  ArgsShapeMapped := nil; ArgsShapeUnmapped := nil;   { shapes of this engine's Object.prototype }
  { the iteration and instanceof caches' shapes: a previous engine's on this thread went with its heap, and a shape
    of this one can come back at the same address }
  FillChar(MapSetIterShapes, SizeOf(MapSetIterShapes), 0);
  FillChar(MSIShape, SizeOf(MSIShape), 0);
  IRClose.Len := 0;
  IRArrDestr.Len := 0;
  ADOk := False;
  INShape := nil;
  AIShapeA := nil; AIShapeB := nil; SIShapeA := nil; SIShapeB := nil;
  GCShapeGP := nil; GCSlotGP := -1;
  GIShapeGP := nil; GIShapeIP := nil; GIOkGP := False; GIOkIP := False;
  HIFPShape := nil; HIPlainShape := nil;
  { typeof's result atoms: a previous engine's on this thread went with its heap }
  OldTypeof := TypeofAtoms;
  if OldTypeof <> nil then Dispose(OldTypeof);
  TypeofAtomsInit;
  { the preludes' private names (XPrivateKeyAt): key atoms of the thread's previous engine, freed with its heap }
  PreludePrivCount := 0;
  PreludePriv := nil;
  ConstructProto := VUndefined;
  NativeSelf := VUndefined;
  GCRootScanner := @ScanRoots;
  GCLimitHook := @MemoryLimitHit;
  GCLimitClearHook := @MemoryLimitClear;
  NativeWorkHook := @ChargeNativeWork;
  NativeWaitHook := @WaitNativeEvent;
  CompileLimitHook := @CompileLimitSpent;
  AtomLength := AtomOf('length');
  AtomPrototype := AtomOf('prototype');
  AtomConstructor := AtomOf('constructor');
  AtomName := AtomOf('name');
  AtomBoundPrefix := AtomOf('bound ');
  AtomMessage := AtomOf('message');
  AtomNext := AtomOf('next');
  AtomReturn := AtomOf('return');
  AtomDone := AtomOf('done');
  AtomValue := AtomOf('value');
  AtomToString := AtomOf('toString');
  AtomValueOf := AtomOf('valueOf');
  AtomFieldInit := NewKeyAtom('fieldinit', kfInternal);
  AtomStack := AtomOf('stack');
  AtomCallee := AtomOf('callee');
  AtomByteLength := AtomOf('byteLength');
  AtomByteOffset := AtomOf('byteOffset');
  AtomBuffer := AtomOf('buffer');
  FunctionShape := RootShapeFor(VNull);   { replaced once Function.prototype exists }
  { a realm's intrinsics (the builtins' Init procedures make them) }
  RealmVals([@ObjectProto, @FunctionProto, @ArrayProto, @StringProto, @NumberProto, @BooleanProto, @ErrorProto,
    @IteratorProto, @ArrayIteratorProto, @GeneratorProto, @MapProto, @SetProtoObj, @SymbolProto, @GlobalObj,
    @TypedArrayValuesFn, @ThrowerAcc, @ArrayIterNextFn, @GenNextFn, @IterSelfFn, @GenReturnFn, @MapIterNextFn, @SetIterNextFn,
    @GenFunctionProto, @AsyncFunctionProto, @AsyncGenFunctionProto, @AsyncGeneratorProto, @AsyncIteratorProto,
    @AsyncFromSyncIterProto, @ArrayValuesFnPublic, @StringIterProto, @StringIterNextFn, @StringIterFnPublic, @FuncHasInstanceFn, @BigIntProto, @ErrorProtoType, @TypeErrorProto,
    @RangeErrorProto, @SyntaxErrorProto, @ReferenceErrorProto, @EvalErrorProto, @URIErrorProto]);
  RealmValRange(@Intrinsics[0], INTRINSIC_COUNT);
  AddRoot(@IntrinsicList);
  IntrinsicList := VUndefined;
  RealmVals([@IntrinsicList]);
  IntrinsicListIdx := High(RealmValSlots);
  AddRoot(@PermissionDeniedCtor);
  PermissionDeniedCtor := VUndefined;
  RealmVals([@PermissionDeniedCtor]);
  RealmValRange(@TAWatched[0], 1 + TA_WATCHED_KINDS);
  RealmPtrs([@EmptyShapeForArray, @FunctionShape, @GenFunctionShape, @AsyncFunctionShape, @AsyncGenFunctionShape,
    @ArgsShapeMapped, @ArgsShapeUnmapped]);
end;

procedure SetGenNextNative(P: Pointer);
begin
  GenNextNative := P;
end;

function FnShapeFor(Proto: TValue): PShape;
begin
  Result := ShapeAdd(ShapeAdd(RootShapeFor(Proto), AtomOf('length'), pfConfigurable), AtomOf('name'), pfConfigurable);
end;

function SetFnNameFromKey(F: TValue; Key: PStr; const Prefix: UnicodeString): Boolean;
var N: UnicodeString; S: TValue;
begin
  if (Key^.Hdr.Extra and kfSymbol) <> 0 then
  begin
    { [description] (an empty description gives "[]"), or empty without one (the symbol cell's Extra 1) }
    S := PValue(PByte(PtrOf(KeyPayload(Key)^)) + 8)^;
    if (PCell(PtrOf(KeyPayload(Key)^))^.Extra <> 1) and IsString(S) then N := '[' + StrToUnicode(StrOf(S)) + ']'
    else N := '';
  end
  else if (Key^.Hdr.Extra and kfPrivate) <> 0 then N := StrToUnicode(Key)
  else N := StrToUnicode(Key);
  if Prefix <> '' then N := Prefix + ' ' + N;
  PushRoot(F);
  { the key's text, as long as the script made it: reserved (F rooted across the collection it may run) }
  if not StrFromUnicodeChecked(N, S) then begin PopRoots(1); Exit(False); end;
  DefineOwn(RootAt(TempTop - 1), AtomName, S, pfConfigurable);
  PopRoots(1);
  Result := True;
end;

procedure SetFunctionProto(P: TValue);
begin
  FunctionShape := FnShapeFor(P);
end;

function MakeScriptClosure(T: PFuncTemplate; var Clo: TValue): Boolean;
begin
  Clo := MkPtr(NewClosure(T, VUndefined));
  Result := True;
end;

{ a Script's frame has returned (or thrown): its registers are dead, and what the host runs next (its jobs, a
  test's body, the next Script) starts above VStack[0] instead of past them, so they are not roots for it }
procedure ScriptEnded;
begin
  if FrameTop = 0 then StackTop := 1;
end;

function RunScript(T: PFuncTemplate): Boolean;
var Clo: PObj; Res: TValue;
begin
  FunctionShape := FnShapeFor(FunctionProto);
  Clo := NewClosure(T, VUndefined);
  VStack[0] := VUndefined;
  StackTop := 1;
  if not PushBytecodeFrame(Clo, GlobalObj, @VStack[1], 0, 0, 2, VUndefined) then Exit(False);   { a Script's this: the global object }
  Result := Execute(0, Res);
  ScriptEnded;
end;

function RunScriptRes(T: PFuncTemplate; var Res: TValue): Boolean;
var Clo: PObj;
begin
  FunctionShape := FnShapeFor(FunctionProto);
  Clo := NewClosure(T, VUndefined);
  VStack[0] := VUndefined;
  StackTop := 1;
  Res := VUndefined;
  if not PushBytecodeFrame(Clo, GlobalObj, @VStack[1], 0, 0, 2, VUndefined) then Exit(False);   { a Script's this: the global object }
  Result := Execute(0, Res);
  ScriptEnded;
end;

{ Goccia.Instructions's FreeJitStateHook: a template's entry tables and optimizing state (its feedback, OptFb, is freed with
  the template) }
procedure FreeTemplateJitState(T: PFuncTemplate);
{$IFDEF GOCCIA_JIT}
var Info: POptInfo; Base, Opt: PPtrUInt; D: Integer;
begin
  Info := POptInfo(T^.Opt);
  if Info = nil then
  begin
    if T^.JitTable <> nil then FreeMem(T^.JitTable);
  end
  else
  begin
    Base := Info^.BaseTable;
    Opt := Info^.Table;
    if (Opt <> nil) and (Opt <> Base) then FreeMem(Opt);
    if Base <> nil then FreeMem(Base);
    if Info^.LeadTable <> nil then FreeMem(Info^.LeadTable);
    for D := 0 to High(Info^.Descs) do FreeMem(Info^.Descs[D]);
    Dispose(Info);
  end;
  T^.JitTable := nil;
  T^.Opt := nil;
end;
{$ELSE}
begin
  T^.JitTable := nil;
  T^.Opt := nil;
end;
{$ENDIF}

{ Eval code and a Script a host runs run once, so nothing enters their code after the run returns: without this, each
  eval or Script kept a mapping until the engine ended. The mapping stays sealed as the engine's spare, which the next
  code takes (JitPublish) without a new mapping; the larger of two spares is kept. Code with an optimized region
  installed (a direct eval in a function is an arrow, which the optimizing tier may take) keeps its mappings until the
  engine ends: they are more than the baseline's }
procedure ReleaseScriptCode(T: PFuncTemplate);
{$IFDEF GOCCIA_JIT}
var I, Last: Integer; Code, Start: PtrUInt; Mapping: TJitCodeMapping;
begin
  if (T = nil) or (T^.JitState <> 1) then Exit;
  if (T^.Opt <> nil) and (POptInfo(T^.Opt)^.Table <> nil) then Exit;
  Code := PtrUInt(T^.Jit);
  for I := Min(JitCodeMappingCount, Length(JitCodeMappings)) - 1 downto 0 do
  begin
    Mapping := JitCodeMappings[I];
    Start := PtrUInt(Mapping.Address);
    if (Code < Start) or (Code - Start >= Mapping.Size) then Continue;
    FreeTemplateJitState(T);
    T^.Jit := nil; T^.JitCall := nil; T^.JitEnter := nil; T^.JitResume := nil;
    T^.JitCallKind := 0;   { the call stub's sign of JitState 1 }
    T^.JitState := 2;
    Last := JitCodeMappingCount - 1;
    JitCodeMappings[I] := JitCodeMappings[Last];
    JitCodeMappingCount := Last;
    Mapping.Size := (Mapping.Size + JIT_PAGE - 1) and not PtrUInt(JIT_PAGE - 1);
    if JitSpareCode.Address = nil then JitSpareCode := Mapping
    else if Mapping.Size > JitSpareCode.Size then
    begin
      Fpmunmap(JitSpareCode.Address, JitSpareCode.Size);
      JitSpareCode := Mapping;
    end
    else Fpmunmap(Mapping.Address, Mapping.Size);
    Exit;
  end;
end;
{$ELSE}
begin
end;
{$ENDIF}

{ the managed threadvars of this unit, released when the thread ends (Goccia.ThreadCleanupRegistry): FPC does not
  finalize a threadvar, and every engine thread leaves its strings, arrays and objects behind otherwise }
procedure GocciaVMThreadvarCleanup;
begin
  { FPC does not finalize managed threadvars: the budget reference goes, with what it holds back to the job }
  ReleaseSharedBudget;
  { the code a thread's engine published and the closure cells it reads, when the thread ends without freeing the
    engine. What the thread's engines share stays while another of them lives: these cleanups also run when one of
    several ends (Goccia.EngineSwitch) }
  {$IFDEF GOCCIA_JIT}
  JitReleaseCodeMappings;
  OptReleaseCells;
  JitFreeInstOf;
  JitCompilerDone;
  {$ENDIF}
  {$IFDEF CPUWASM}
  FreeFrameChunks;
  {$ELSE}
  OSFree(Frames, FRAME_CAP * SizeOf(TFrame));
  Frames := nil;
  {$ENDIF}
  Handlers := nil;
  ExtraRoots := nil;
  GLexCells := nil;
  GLexNames := nil;
  GLexConst := nil;
  GLexHash := nil;
  GVarHash := nil;
  GLexTypes := nil;
  GTypeKeys := nil;
  GTypeCodes := nil;
  GTypeRealms := nil;
  GTypeCount := 0;
  HostAbortText := '';
  HostAbortCeiling := False;
  AuditSiteSource := '';
  Realms := nil;
  RealmValSlots := nil;
  RealmPtrSlots := nil;
  RealmIntSlots := nil;
  InjectedGLex := nil;
  InjectedGLexCount := 0;
  SymbolKeys := nil;
  PreludePriv := nil;
  CovFile := nil;
  CovSource := nil;
  CovSerial := 0;
end;

initialization
  {$I Goccia.VM.ThreadState.inc}
  RegisterThreadvarCleanup(@GocciaVMThreadvarCleanup);
  BigIntegerAbortCheck := @BigAbortCheck;
  FreeJitStateHook := @FreeTemplateJitState;
  GCShapeSweepHook := @ForgetRetiredShapesVM;
  InitFastOps;
  {$IFDEF GOCCIA_NO_THREADS}DeadlinePollHook := @PollDeadline;{$ENDIF}
  {$IFDEF GOCCIA_KEEPS_LIMIT_TIMERS}InitCriticalSection(IdleLimitTimersLock);{$ENDIF}
  {$IFDEF GOCCIA_JIT}JitOn;{$ENDIF}

finalization
  {$IFDEF GOCCIA_KEEPS_LIMIT_TIMERS}
  EndIdleLimitTimers;
  DoneCriticalSection(IdleLimitTimersLock);
  {$ENDIF}
{$IFDEF GOCCIA_JITSTATS}
  WriteLn(ErrOutput, 'jitentries ', JitEntries);
  WriteLn(ErrOutput, 'jitfallbacks ', JitFallbacks);
  WriteLn(ErrOutput, 'jitcompiles ', JitCompiles, ' bytes ', JitCodeBytes);
  for FastOpI := 0 to 255 do
  begin
    if JitExits[FastOpI] > 0 then WriteLn(ErrOutput, 'jitexit ', FastOpI, ' ', JitExits[FastOpI]);
    if JitNestedExits[FastOpI] > 0 then WriteLn(ErrOutput, 'jitnested ', FastOpI, ' ', JitNestedExits[FastOpI]);
    if JitNoEntry[FastOpI] > 0 then WriteLn(ErrOutput, 'jitnoentry ', FastOpI, ' ', JitNoEntry[FastOpI]);
    if JitOpCount[FastOpI] > 0 then WriteLn(ErrOutput, 'jitopbytes ', FastOpI, ' ', JitOpCount[FastOpI], ' ', JitOpBytes[FastOpI]);
  end;
{$ENDIF}
{$IFDEF GOCCIA_BAILSTATS}
  for FastOpI := 0 to 255 do
    if BailCounts[FastOpI] > 0 then WriteLn(ErrOutput, 'bail ', FastOpI, ' ', BailCounts[FastOpI]);
{$ENDIF}

end.
