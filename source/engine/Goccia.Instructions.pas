unit Goccia.Instructions;
{ Instruction format: 64 bits = op (8) | A (16) | B (16) | C (24, signed where an offset). }
{$mode delphiunicode}{$H+}
{$I Goccia.Checks.inc}
{$MINFPCONSTPREC 64}
{$POINTERMATH ON}

interface

uses
  Goccia.Core, Goccia.SourceSpan;

const
  { opCheckType's types }
  TYPE_NUMBER = 1;
  TYPE_BOOLEAN = 2;
  TYPE_STRING = 3;
  TYPE_OBJECT = 4;
  { opSuperCallUp's C flag: the arguments are one array (a spread argument list) in R[A + 2] }
  SUPER_UP_SPREAD = $800000;
  { prototype hops a get IC's entry follows to the property's holder (VerMask has a bit for each) }
  IC_MAX_DEPTH = 8;

  { opMakeModCell's C: the binding is immutable once initialized (an export const): an importer may cache its value
    (opModGetC, opModGetUC) }
  MODCELL_CONST = $800000;
  { a cell's Hdr.Extra: MODCELL_CONST's binding }
  UPVAL_CONST = 1;
  { opModGetC's and opModGetUC's packed C: a slot and a register or upvalue index below 4096 each }
  MODCACHE_LIMIT = 4096;

  { opRegExp's B operand: canonical RegExp flags bitmask (dgimsuvy); C holds the pattern's 24-bit constant index }
  REGEXP_FLAG_D = 1 shl 0;
  REGEXP_FLAG_G = 1 shl 1;
  REGEXP_FLAG_I = 1 shl 2;
  REGEXP_FLAG_M = 1 shl 3;
  REGEXP_FLAG_S = 1 shl 4;
  REGEXP_FLAG_U = 1 shl 5;
  REGEXP_FLAG_V = 1 shl 6;
  REGEXP_FLAG_Y = 1 shl 7;
  REGEXP_FLAGS_MASK = $FF;

  { opDefGetter / opDefSetter's C flag: enumerable (an object literal's accessor; a class's is not); B holds the full 16-bit closure register }
  DEF_ACCESSOR_ENUM = $800000;
  { opDefGetter / opDefSetter's C below DEF_ACCESSOR_ENUM: the name's constant index }
  DEF_ACCESSOR_KEY_MASK = DEF_ACCESSOR_ENUM - 1;
  { opDefGetterC / opDefSetterC's C flag: enumerable (bits 0..15 hold the key register; B holds the full 16-bit closure register) }
  DEF_ACCESSORC_ENUM = $10000;
  { opAddPriv's C flag: private getter/setter pair in R[B], R[B + 1] instead of a method in R[B] (bits 0..15 hold the private name register) }
  ADDPRIV_ACCESSOR = $10000;
  { the register below DEF_ACCESSORC_ENUM and ADDPRIV_ACCESSOR in opDefGetterC's, opDefSetterC's and opAddPriv's C }
  OPERAND_REG_MASK = $FFFF;

  { table-index limits of the 64-bit instruction (16-bit B, 24-bit C, and a C that keeps flags beside the index): the
    compiler refuses a function past one (no index is written through a mask) and the bytecode verifier a file }
  MAX_UPVALS = SUPER_UP_SPREAD;  { 8,388,608 upvalues: every index fits opSuperCallUp's C below its flag, and the wide
                                   operand of opGetUpv and opSetUpv (InsUpv) }
  MAX_B_INDEX = $FFFF;           { 65,535: the largest index in the 16-bit B (opModGetUC's cache upvalue) }
  MAX_C_INDEX = $FFFFFF;         { 16,777,215: the largest index in the 24-bit unsigned C (16,777,216 entries) }
  MAX_C_SIGNED_INDEX = $7FFFFF;  { 8,388,607: the largest in a C with a sign or a flag in bit 23 (8,388,608 entries) }
  MAX_WITH_SET_CONST = $3FFFFF;  { 4,194,303: the largest in opWithSet's 22-bit C (4,194,304 entries) }

type
  TOp = (
    opNop, opMov, opLoadK, opLoadI, opLoadUndef, opLoadNull, opLoadTrue, opLoadFalse, opLoadHole,
    opGetUpv, opSetUpv,      { R[A] from / to upvalue K: its index is B and C read as one operand (InsUpv) }
    opClose,
    { opGetGlobal: B = 1 for an `arguments` that is off by default; opSetGlobal: B = 1 when it resolves no reference }
    opGetGlobal, opSetGlobal, opTypeofGlobal,
    opGetProp, opSetProp, opGetElem, opSetElem, opDelProp, opDelElem, opIn, opInstanceof,
    opGetSuper, opSetSuper, opLoadHome, opLoadNewTarget,
    opAdd, opSub, opMul, opDiv, opMod, opPow,
    opBitAnd, opBitOr, opBitXor, opShl, opShr, opUShr,
    opAddI,                  { R[A] = R[B] + C (immediate): binary +, so a string concatenates, a BigInt throws }
    opSubI,                  { R[A] = R[B] - (-C): binary - of a Number constant, C holds the negated constant }
    opIncI,                  { R[A] = ToNumeric(R[B]) + C: ++ and --, a BigInt steps by C }
    opBitAndI, opBitOrI, opBitXorI, opShlI, opShrI, opUShrI,   { R[A] = R[B] op C (an int32 immediate) }
    opNeg, opBitNot, opNot, opTypeof, opToNum, opToNumeric, opToStr, opToPropKey,
    opEq, opNe, opSEq, opSNe, opLt, opLe, opGt, opGe,
    opJmp, opJT, opJF, opJNullish, opJNotNullish, opJUndef, opJNotUndef,
    opJNLt, opJNLe, opJNGt, opJNGe, opJNSEq, opJSEq,
    opCall, opCallV, opNew, opNewV, opSuperCall, opSuperCallV, opRet, opRetUndef,
    opNewObj, opNewArr, opArrPush, opArrSpread, opArrHole,
    opDefProp, opDefPropC, opDefMethod, opDefMethodC, opDefGetter, opDefSetter, opDefGetterC, opDefSetterC,
    opObjSpread, opCopyDataProps,
    opClosure, opClassSetup, opClassField,
    opGetIter, opIterNext, opIterClose, opForIn,
    opTry, opEndTry, opThrow, opThrowConst,
    opRest, opTemplateObj,
    opYield, opAwait, opRegExp, opDebugger, opSwap, opInc, opDec,
    opSpreadCallArgs, opGetLength,
    { global declarations (ES2026 16.1.7 GlobalDeclarationInstantiation, 19.2.1.3 EvalDeclarationInstantiation) }
    opDeclGlobals,           { the template's Gdi record: checks, then the lexical and var bindings }
    opDefGlobalFunc,         { CreateGlobalFunctionBinding(Consts[C], R[A]), configurable when B = 1 }
    opMakeGLex,              { global lexical binding Gdi.LexBase + C is the cell of this frame's register A }
    opGetGLex, opSetGLex,    { R[A] from / to global lexical binding C }
    { classes (15.7): private names are key atoms (kfPrivate) held in registers }
    opNewPrivName,           { R[A] := a fresh private name described by Consts[C] }
    opGetPriv,               { R[A] := R[B].#R[C] (PrivateGet) }
    opSetPriv,               { R[A].#R[C] := R[B] (PrivateSet) }
    opDefPrivField,          { PrivateFieldAdd(R[A], R[C], R[B]) }
    opAddPriv,               { PrivateMethodOrAccessorAdd(R[A], R[C and $FFFF], method R[B]; C or ADDPRIV_ACCESSOR: get R[B], set R[B + 1]) }
    opPrivIn,                { R[A] := #R[C] in R[B] }
    opDefField, opDefFieldC, { CreateDataPropertyOrThrow(R[A], ICs[C].Key / R[C], R[B]); opDefField caches the add transition }
    opSetHome,               { closure R[A]'s home object := R[B] }
    opCheckThis,             { ReferenceError if R[A] is a derived constructor's this before super() }
    opYieldStar,             { one step of yield* (15.5.5): R[B] iterator, R[B+1] next, R[B+2] received value,
                               R[B+3] received mode (0 next, 1 throw, 2 return); suspends and runs again, or
                               completes with R[A] := the inner result's value }
    opLoadCallee,            { R[A] := the running function (a derived constructor's, for super() in its arrows) }
    opSuperCallUp,           { super() in an arrow: R[A] constructor, R[A+1] new.target, B args from R[A+2]; this is
                               bound through upvalue C (its low 23 bits); C's SUPER_UP_SPREAD bit: the arguments
                               are the array in R[A+2] (a spread argument list) }
    opGetAsyncIter,          { 7.4.2 GetIterator(R[B], async): R[A] iterator, R[A + 1] next }
    opIterCallNext,          { R[A] := Call(R[B + 1], R[B]); an abrupt call leaves R[B] done }
    opIterUnpack,            { R[A] (an iterator result) not an object: TypeError; done: jump C; else R[A] := its value }
    opAsyncIterReturn,       { R[A] := Call(GetMethod(R[B], "return"), R[B]); no method (or R[B] done): jump C }
    opIterCheckObj,          { TypeError unless R[A] is an object }
    opYieldStarAsync,        { one step of yield* in an async generator: R[B] iterator, R[B+1] next, R[B+2] received
                               value, R[B+3] mode, R[B+4] phase }
    opSetFnName,             { SetFunctionName(R[A], key R[B]); C: 0 no prefix, 1 "get", 2 "set" }
    opCheckHole,             { ReferenceError (Consts[C] the name) if R[A] is a lexical binding in its TDZ }
    opGenStart,              { a generator after FunctionDeclarationInstantiation: made here, suspended at start and
                               returned to the caller (15.5.4, 27.6.3.2 order) }
    opIterCloseThrow,        { IteratorClose(R[A]) for a throw completion: return() runs, its errors are ignored }
    opEvalHint               { the next instruction is a direct eval call; A: 2 its var declarations are global
                               (non-strict code at a Script's top level), 0 they stay its own (until the engine has
                               direct eval's caller scope) }
    ,opSetProtoLit           { 13.2.5.6 __proto__: v in an object literal: R[A]'s prototype becomes R[B] if an object or null }
    ,opMakeModCell           { module: R[B] (the cell table)[C] := the cell of this frame's register A }
    ,opModGet                { module: R[A] := the value of cell R[B][C] (an import), ReferenceError before its initialization }
    ,opModGetC               { module: an import read with a cache register R[C shr 12]: R[A] := the cache unless it
                               holds the hole, else opModGet's read of R[B][C and $FFF], which also fills the cache when
                               the cell is an immutable binding's (an export const, MODCELL_CONST) }
    ,opModGetUC              { module: opModGetC in a nested function: the cache is upvalue B, the table upvalue
                               C shr 12 and the slot C and $FFF (compiled only for indices these hold, else
                               opGetUpv of the table and opModGet) }
    ,opModGetU               { module: opModGet of the table upvalue B (what opModGetUC becomes for a binding that is
                               not immutable) }
    ,opImport                { 13.3.10 import(R[B], R[C]): a promise (C = 0xFFFF: no options) }
    ,opImportMeta            { 13.3.12 import.meta of this code's module }
    ,opWithObj               { 14.11.2 with: R[A] := ToObject(R[A]) }
    ,opWithHas               { R[A] := HasBinding of object environment R[B] for Consts[C] (with @@unscopables) }
    ,opWithGet               { R[A] := Get(R[B], Consts[C]) }
    ,opWithSet               { Set(R[A], Consts[C], R[B], false) }
    ,opDelGlobal             { R[A] := delete of the global object's property Consts[C] (false for a global lexical) }
    ,opSuperBase             { 13.3.7 a super reference's GetSuperBase: R[A] := the prototype of home object R[B] }
    ,opGetSuperB             { R[A] := GetValue of the super reference with base R[B], this R[B + 1], key ICs[C] or
                               R[-1 - C] (ToPropertyKey'd in place) }
    ,opSetSuperB             { PutValue(that super reference, R[A]) }
    ,opHasGlobalRef          { R[A] := whether the global environment has a binding for ICs[C].Key (9.1.1.4.1
                               HasBinding: an assignment's reference, resolved before its value). It reads the cache
                               its opSetGlobalRef fills, and fills none }
    ,opSetGlobalRef          { PutValue of R[A] to that reference: R[B] what opHasGlobalRef answered, ICs[C] its
                               cache }
    ,opGetMethod             { a method call's callee and this: R[A + 1] := R[B], then R[A] := R[A + 1].ICs[C] (as
                               opGetProp) }
    ,opIntrinsic             { R[A] := Intrinsics[C](R[A], ..., R[A + B - 1]): a helper of the builtins5 prelude for
                               a construct the compiler lowers to a call (INTRINSIC_* in Goccia.VM) }
    ,opCheckType             { a TypeError unless R[A] has type C (strict-types: TYPE_NUMBER, TYPE_BOOLEAN,
                               TYPE_STRING, TYPE_OBJECT) }
    ,opCovStmt               { nothing: under coverage, an Istanbul statement counter (the site's index in the file's statement
                               list is C): Goccia.VM's coverage hook counts it each time execution reaches it }
    ,opCovBranch             { nothing: under coverage, an Istanbul branch counter: path A of the branch registered at index C }
    ,opCovFn                 { nothing: under coverage, an Istanbul function counter at the start of a function's body: the
                               function registered at index C is called }
    ,opMapArgTypes           { attach the parameter type codes in Consts[C] to the arguments object in R[A] }
    ,opDefEnumMember         { an enum member: DefinePropertyOrThrow(R[A], ICs[C].Key, the data descriptor of value R[B],
                               not writable, enumerable, not configurable); caches the add transition as opDefField
                               does, for an enum that is no object's prototype yet }
    ,opJNotArrIdx            { jump C unless array destructuring of B elements may read R[A]'s first B elements by
                               index instead of through an iterator (Goccia.VM ArrDestrOk); B = 0: unless no code
                               can observe the step results of the iterator, or of the next method, in R[A] }
    ,opArgCount              { R[A] := the number of arguments the call passed (the frame's Argc): arguments.length in
                               a strict function that has no arguments object, as the compiler emits it only where the
                               object would still hold that count (TCompiler.CompileMember) }
  );

  PFuncTemplate = ^TFuncTemplate;

  { whose code a template is: a script's (pkNone), or the engine's own, a prelude's (Goccia.Snapshot's CompilePrelude).
    A prelude that defines built-ins (pkBuiltins: the engine's and the host's global objects, their namespaces and
    their iterators) keeps their internal slots in its classes' private fields, so its private names are marked as
    internal slots' (Goccia.Core's kfBuiltinSlot, which structuredClone refuses). A prelude that is a module library's
    source (pkLibrary: node:async_hooks, goccia:test and the like) defines ordinary classes: an instance's private
    fields are [[PrivateElements]], as a script class's are, and the object clones as one. }
  TPreludeKind = (pkNone, pkBuiltins, pkLibrary);

  TUpvalDesc = record
    FromParentLocal: Boolean;   { True: parent register Index; False: parent upvalue Index }
    Index: Integer;
  end;

  { a get IC entry: a receiver of this shape and object kind finds Key at prototype depth Depth, slot Slot,
    while the prototypes on the way have the shapes in Holder }
  PICEntry = ^TICEntry;
  TICEntry = record
    Shape: PShape;
    Kind: Byte;
    Depth: Byte;
    VerMask: Byte;                   { bit d: the object at depth d (before the holder) is a dictionary }
    Acc: Byte;                       { 1: the slot holds an accessor (FastLoop calls a bytecode getter inline) }
    Slot: Integer;
    Holder: array[0..IC_MAX_DEPTH - 1] of PShape;
    Vers: array[0..IC_MAX_DEPTH - 1] of Cardinal;   { those dictionaries' versions when the entry was made }
  end;

  TICEntryMore = array[1..3] of TICEntry;
  PICEntryMore = ^TICEntryMore;

  PPropIC = ^TPropIC;
  TPropIC = record
    Key: PStr;
    Shape: PShape;          { receiver shape (stores and globals) }
    Slot: Integer;
    Depth: Integer;         { 0 own, 1.. prototype hops }
    Holder: array[0..3] of PShape;
    NewShape: PShape;       { store IC: transition target }
    Misses: Integer;
    Poly0: TICEntry;        { property gets: the first receiver shape, checked inline }
    More: PICEntryMore;     { up to three more shapes, allocated when a second one is seen: most sites
                              stay monomorphic, and four inline entries made an IC 336 bytes }
    PolyCount, PolyNext: Byte;
    { a store cache's: a double stored through its shape and slot noted (Goccia.Opt.inc JitNoteDblStore, from the
      interpreter's stores and cache fills; the baseline's cached stores do not check), so later doubles skip the
      note; cleared when it caches another shape (in the padding after the counts) }
    DblNoted: Byte;
    { a get cache's: an entry made for an own property read from the overflow store (the slot at or past that
      receiver's inline capacity; ICGetMiss), so the optimizing tier does not check once, at an earlier get, that
      later receivers hold the slot inline (Goccia.Opt.inc OInlHoist). Sticky }
    OvfSeen: Byte;
    { a store cache's: it is in AddTransitionICs (CacheAddTransition) }
    AddNoted: Boolean;
  end;

  TCallSite = record
    PC: Integer;
    Text: PStr;
  end;

  TFuncTemplate = record
    Name: PStr;
    Code: array of QWord;
    CodeLen: Integer;
    EntryPC: Integer;        { first instruction a call runs: the prologue's unused placeholders are skipped }
    { set by FinishTemplate once the arrays are final: the first constant and IC (nil when there are none), and
      whether a call can push the frame directly (not async, no rest parameter, no arguments object) }
    KBase: PValue;
    ICBase: PPropIC;
    FastCall: Boolean;
    { no upvalue can be open on its frame's registers: no nested function, no arguments object, no direct eval,
      not a Script's or module's top level (their lexical cells) }
    NoCaptures: Boolean;
    { no opTry: a return from its frame has no exception handlers of the frame's to pop }
    NoHandlers: Boolean;
    { a generator's code has a yield*, whose results are the inner iterator's own objects }
    HasYieldStar: Boolean;
    { a generator's state array's room for the handlers a suspension saves (two words each) past its MaxRegs + 4:
      two for each opTry, at most 8, so a yield inside a try or a for-of does not grow it }
    GenHandlerRoom: Integer;
    { a compiled generator function XJitGenCreate never makes the generator of (async, a rest or arguments object, or
      code before its opGenStart): the call stub leaves its calls to XJitCall without trying XJitGenCall }
    GenNoDirect: Boolean;
    { a strict generator function XJitGenCreate made a generator of, and the live register count its opGenStart saves:
      the call stub then makes its generators itself while its caches and the nursery allow }
    GenFast: Boolean;
    GenLive: Integer;
    Consts: array of TValue;
    Children: array of PFuncTemplate;
    Upvals: array of TUpvalDesc;
    { the name of the binding each upvalue captures, index for index with Upvals (atoms); a host reads them through
      Goccia.VM's ClosureCaptureName }
    UpvalNames: array of PStr;
    ICs: array of TPropIC;
    Lines: array of Integer;
    Cols: array of Integer;   { each instruction's source column (1-based, 0 unknown), beside Lines }
    { the callee of each call and construct site as its source wrote it (Goccia's CalleeDescriptorFor), by the
      instruction's index in ascending order: a callee that is not callable is named so in the TypeError }
    CallSites: array of TCallSite;
    NumParams: Integer;
    MaxRegs: Integer;
    RestReg: Integer;       { -1 none }
    ArgsReg: Integer;       { -1 none }
    HomeReg: Integer;       { register holding the home object, -1 none }
    NewTargetReg: Integer;
    IsArrow, IsClassCtor, IsDerived, IsMethod, IsGenerator, IsAsync, IsStrict: Boolean;
    SimpleParams: Boolean;  { no rest, default or pattern parameter: a sloppy one gets a mapped arguments object }
    { 10.4.4 the arguments object aliases the parameters (a sloppy function with simple parameters whose aliasing
      the compiler could not rule out: a parameter written, arguments escaping, or a direct eval) }
    MappedArgs: Boolean;
    ExpectedProps: Integer;
    { new F(...)'s caches (emptied when a shape they name is retired: ForgetRetiredShapes): F's shape and its
      prototype property's slot, the root shape of the last prototype, the field initializer's slot in F's shape }
    CtorFnShape: Pointer;
    CtorProtoSlot: Integer;
    CtorRootShape: Pointer;
    GenRootShape: Pointer;   { a generator function's: the root shape of its last generators' prototype }
    FIShape: Pointer;
    FISlot: Integer;
    NoHIShape: Pointer;   { instanceof: F's shape, known to have no own @@hasInstance under Function.prototype }
    FieldInit: PFuncTemplate;   { class field initializer, run on construction }
    SourceName: UnicodeString;
    SourceRange: TGocciaLazySourceText;   { the function's source for Function.prototype.toString: a range of the parse's source, copied only when read }
    Length: Integer;          { function.length }
    { the top level of a Script (GdiKind 1) or of non-strict eval code (2): its global declarations }
    GdiKind: Byte;
    TopLevel: Boolean;   { the code of a Script, a module or eval code (no function of its own) }
    GdiLex: array of PStr;        { let, const and class names, in register order of GdiLexRegs }
    GdiLexConst: array of Boolean;
    GdiLexTypes: array of Byte;   { strict-types: each GdiLex binding's type code (TYPE_*, 0 none); empty when none is typed }
    GdiVars: array of PStr;       { var names (functions excluded) }
    { strict-types: the typed var names (a function's too) and their type codes, which become the global object's
      property type tags }
    GdiTypedVars: array of PStr;
    GdiTypedVarCodes: array of Byte;
    GdiFuncs: array of PStr;      { function declaration names, last declaration of a name only }
    GdiLexBase: Integer;          { first global lexical binding index, set when the declarations run }
    AsyncReg: Integer;            { an async function's register holding its promise, -1 otherwise }
    ModuleId: Integer;            { the Source Text Module Record (Goccia.Modules) whose code this is, 0 none }
    DeclLine, DeclCol: Integer;   { where the function's source starts (coverage locates the function there), 0 unknown,
                                    DeclLine -1 for one the source does not have (a class's implicit constructor) }
    { a lazily compiled function not compiled yet (Goccia.Lazy's PLazyStub): no code, FastCall False; its first call
      compiles it (LazyCompileHook) }
    Lazy: Pointer;
    { the baseline JIT (Goccia.Jit.inc): Jit the machine code (nil: none), JitTable its entry address for each
      instruction, JitState 0 not tried, 1 compiled, 2 not compiled (unsupported template) or its code released
      (ReleaseScriptCode) }
    Jit: Pointer;
    JitTable: Pointer;
    JitState: Byte;
    JitCallKind: Byte;   { set with JitState 1: bit 0 the shared call stub calls it inline (FastCall, not a
                           generator), bit 1 strict or an arrow (its this as given) }
    JitCount: Integer;   { entries before it is compiled (the JIT compiles hot templates only) }
    Opt: Pointer;        { the optimizing tier's state (Goccia.Opt.inc's POptInfo), nil when the template is not eligible }
    CoverRegs: Integer;  { the most registers an optimized region of it covers with StackTop (its ORegs, past MaxRegs,
                           when the region raises StackTop over its inlined callees' registers; 0 none): a collection
                           clears the dead pointers past StackTop up to there (Goccia.VM's ClearDeadPastStackTop) }
    JitComplete: Boolean;   { the code takes every instruction but returns (XJitCall's callees) }
    { a function whose code is only `return this.<name>` (an opGetProp from this, register 0, then opRet of its
      result; not an arrow, generator, async function or class constructor): that get's cache, which the baseline
      JIT's getter calls read for the receiver instead of calling it (FinishTemplate; nil otherwise) }
    TrivGetIC: PPropIC;
    JitCall: Pointer;    { set with JitState 1 and JitCallKind bit 0: the call and new stubs' entry into the code
                           (it sets the registers past the arguments undefined first) }
    JitEnter: Pointer;   { set with JitCall: compiled code's call sites' entry (rdi &R[A] of the caller, ecx A, esi
                           Argc | the this flag shl 16, r12 the caller's frame): the frame pushed with the template's
                           constants, then JitCall's work; eax -3 when it cannot (nothing changed: the call stub's) }
    JitResume: Pointer;  { set with JitState 1 for a generator's code: JitGenStepStub's resume of a suspension of it
                           (JitEmitResume), nil when the stub's generic path does it }
    GCLive: Pointer;     { Goccia.VM's liveness of its registers for a collection (Goccia.GCLive.inc), nil until a
                           collection meets a frame of it; Pointer(1) when it keeps every register }
    OptFb: PByte;        { the optimizing tier's feedback, a byte per instruction (CodeLen + 1, nil until needed):
                           the guards that failed there, in the template's own regions or wherever it is inlined }
    ProfIdx: Integer;    { the profiler's (Goccia.Profile): 0 not seen yet, -1 not profiled (the host's code), else its
                           function profile's index + 1 }
    ProfSuspends: Byte;  { Goccia.Profile's: 0 not seen yet, 1 the code has an opGenStart (a call only creates the
                           generator or async state, its resumptions run the body), 2 not }
    { read from a bytecode file (Goccia.Artifact): its instructions that trust a register's kind check it (Goccia.VM's
      Opd* checks in Execute); FastLoop and the baseline JIT hand them to Execute, the optimizing tier leaves the
      template alone when it has one (Trusting) }
    Loaded: Boolean;
    Trusting: Boolean;
    { the engine's own code: a prelude's (Goccia.Snapshot's CompilePrelude), whose classes' private names are the same
      in every realm (Goccia.VM's XPrivateKeyAt), and of which kind. Never a script's, whatever its source name. }
    Prelude: TPreludeKind;
  end;

function Ins(Op: TOp; A, B: Integer; C: Integer): QWord; inline;
function InsOp(I: QWord): TOp; inline;
function InsA(I: QWord): Integer; inline;
function InsB(I: QWord): Integer; inline;
function InsC(I: QWord): Integer; inline;      { signed 24-bit }
function InsCU(I: QWord): Integer; inline;     { unsigned }

{ opGetUpv's and opSetUpv's upvalue index K, in B and the bits of C above it as one operand: C is 0 for an index B
  holds. A reader takes 32 bits from bit 24, which MAX_UPVALS keeps every index within; the bytecode verifier checks
  all 40 }
function InsWithUpv(Op: TOp; A, K: Integer): QWord; inline;
function InsUpv(I: QWord): Integer; inline;

{ a regular expression literal's flags as opRegExp's B (REGEXP_FLAG_*), and back as a string in the order dgimsuvy
  (the flags getter's, ES2026 22.2.6.4); a character outside dgimsuvy adds nothing }
function EncodeRegExpFlags(const Flags: UnicodeString): Integer;
function DecodeRegExpFlags(FlagsMask: Integer): UnicodeString;

{ whether the legacy function reflection (Function.prototype.caller and .arguments) serves T's functions: non-strict
  and ordinary (no arrow, method, class, generator or async function, nor a Script's, a module's or eval code's own
  closure, which is no function of the program's) }
function IsSloppyOrdinary(T: PFuncTemplate): Boolean;

{ Every template this thread's engine made, so EngineDone can free them: templates live as long as the
  engine (closures and the code of running functions point at them). }
procedure RegisterTemplate(T: PFuncTemplate);
procedure FinishTemplate(T: PFuncTemplate);
procedure FreeAllTemplates;
{ The number of templates registered so far: a mark an embedder takes before compiling code it will not run. }
function TemplateMark: Integer;
{ Frees the templates registered since Mark, as FreeAllTemplates frees each, and leaves the list at Mark. Only for an
  embedder that compiled code it never ran and keeps nothing made from it (no function, no running frame); templates
  registered before Mark are untouched. Between the mark and this call the thread runs no script and compiles nothing
  else: a lazy compile of older code, eval, Function, an import or a prelude would register templates after the mark
  that live code points at. Take the mark right before the compile and release right after reading its result. Marks
  are released in the reverse order they were taken. }
procedure FreeTemplatesFrom(Mark: Integer);
var
  { Goccia.Lazy's: frees a template's lazy stub (TFuncTemplate.Lazy), one a function never called still holds }
  FreeLazyStubHook: procedure(P: Pointer) = nil;
  { Goccia.VM's: frees what the baseline JIT and the optimizing tier made for a template (its entry tables, its
    optimizing state). JitEngineDone unmaps the engine's compiled code. }
  FreeJitStateHook: procedure(T: PFuncTemplate) = nil;
{ makes IC hold the add transition from NewShape's parent to NewShape, until the next ForgetAddTransitions. A cache
  gets one only here, because that visits only the caches this lists }
procedure CacheAddTransition(IC: PPropIC; NewShape: PShape);
{ clears every cached add transition of this thread's templates (Goccia.Core ProtoChanged) }
procedure ForgetAddTransitions;
{ forgets the retired shapes (Goccia.Core ShapeRetired) this thread's templates cache: an inline cache that names one
  starts over (its receiver part or its entries), a constructor cache is emptied }
procedure ForgetRetiredShapes;

implementation

uses
  Math, SysUtils, Goccia.ThreadCleanupRegistry,
  Goccia.ThreadState;

function IsSloppyOrdinary(T: PFuncTemplate): Boolean;
begin
  Result := not (T^.IsStrict or T^.IsArrow or T^.IsMethod or T^.IsClassCtor or T^.IsGenerator or T^.IsAsync or
    T^.TopLevel);
end;

function Ins(Op: TOp; A, B: Integer; C: Integer): QWord; inline;
begin
  Result := QWord(Ord(Op)) or (QWord(A and $FFFF) shl 8) or (QWord(B and $FFFF) shl 24) or
    (QWord(C and $FFFFFF) shl 40);
end;
function InsOp(I: QWord): TOp; inline; begin Result := TOp(I and $FF); end;
function InsA(I: QWord): Integer; inline; begin Result := (I shr 8) and $FFFF; end;
function InsB(I: QWord): Integer; inline; begin Result := (I shr 24) and $FFFF; end;
function InsC(I: QWord): Integer; inline; begin Result := SarInt64(Int64(I), 40); end;
function InsCU(I: QWord): Integer; inline; begin Result := I shr 40; end;
function InsWithUpv(Op: TOp; A, K: Integer): QWord; inline;
begin
  Result := QWord(Ord(Op)) or (QWord(A and $FFFF) shl 8) or (QWord(Cardinal(K)) shl 24);
end;
function InsUpv(I: QWord): Integer; inline; begin Result := Integer(Cardinal(I shr 24)); end;

function EncodeRegExpFlags(const Flags: UnicodeString): Integer;
var I: Integer;
begin
  Result := 0;
  for I := 1 to Length(Flags) do
    case Flags[I] of
      'd': Result := Result or REGEXP_FLAG_D;
      'g': Result := Result or REGEXP_FLAG_G;
      'i': Result := Result or REGEXP_FLAG_I;
      'm': Result := Result or REGEXP_FLAG_M;
      's': Result := Result or REGEXP_FLAG_S;
      'u': Result := Result or REGEXP_FLAG_U;
      'v': Result := Result or REGEXP_FLAG_V;
      'y': Result := Result or REGEXP_FLAG_Y;
    end;
end;

function DecodeRegExpFlags(FlagsMask: Integer): UnicodeString;
var Buf: array[0..7] of WideChar; Len: Integer;
begin
  if FlagsMask = 0 then Exit('');
  Len := 0;
  if (FlagsMask and REGEXP_FLAG_D) <> 0 then begin Buf[Len] := 'd'; Inc(Len); end;
  if (FlagsMask and REGEXP_FLAG_G) <> 0 then begin Buf[Len] := 'g'; Inc(Len); end;
  if (FlagsMask and REGEXP_FLAG_I) <> 0 then begin Buf[Len] := 'i'; Inc(Len); end;
  if (FlagsMask and REGEXP_FLAG_M) <> 0 then begin Buf[Len] := 'm'; Inc(Len); end;
  if (FlagsMask and REGEXP_FLAG_S) <> 0 then begin Buf[Len] := 's'; Inc(Len); end;
  if (FlagsMask and REGEXP_FLAG_U) <> 0 then begin Buf[Len] := 'u'; Inc(Len); end;
  if (FlagsMask and REGEXP_FLAG_V) <> 0 then begin Buf[Len] := 'v'; Inc(Len); end;
  if (FlagsMask and REGEXP_FLAG_Y) <> 0 then begin Buf[Len] := 'y'; Inc(Len); end;
  SetString(Result, PWideChar(@Buf[0]), Len);
end;


procedure FinishTemplate(T: PFuncTemplate);
var I: Integer; I0, I1: QWord;
begin
  if Length(T^.Consts) > 0 then T^.KBase := @T^.Consts[0] else T^.KBase := nil;
  if Length(T^.ICs) > 0 then T^.ICBase := @T^.ICs[0] else T^.ICBase := nil;
  T^.FastCall := not T^.IsAsync and (T^.RestReg < 0) and (T^.ArgsReg < 0);
  T^.NoHandlers := True;
  T^.HasYieldStar := False;
  T^.GenHandlerRoom := 0;
  for I := 0 to T^.CodeLen - 1 do
    if InsOp(T^.Code[I]) = opYieldStar then T^.HasYieldStar := True
    else if (InsOp(T^.Code[I]) = opTry) and (T^.GenHandlerRoom < 8) then
    begin
      T^.NoHandlers := False;
      Inc(T^.GenHandlerRoom, 2);
    end;
  T^.NoCaptures := (Length(T^.Children) = 0) and (T^.FieldInit = nil) and (T^.ArgsReg < 0) and not T^.TopLevel;
  if T^.NoCaptures then
    for I := 0 to T^.CodeLen - 1 do
      if InsOp(T^.Code[I]) in [opEvalHint, opMakeGLex, opMakeModCell, opClosure] then
      begin
        T^.NoCaptures := False;
        Break;
      end;
  T^.TrivGetIC := nil;
  if (T^.Lazy = nil) and not (T^.IsArrow or T^.IsGenerator or T^.IsAsync or T^.IsClassCtor) and
     (T^.EntryPC + 2 <= T^.CodeLen) then
  begin
    I0 := T^.Code[T^.EntryPC];
    I1 := T^.Code[T^.EntryPC + 1];
    if (InsOp(I0) = opGetProp) and (InsB(I0) = 0) and (InsCU(I0) < Length(T^.ICs)) and (InsOp(I1) = opRet) and
       (InsA(I1) = InsA(I0)) then
      T^.TrivGetIC := @T^.ICs[InsCU(I0)];
  end;
end;

threadvar
  AllTemplates: array of PFuncTemplate;
  TemplateCount: Integer;
  { the store caches that got an add transition since the last ForgetAddTransitions, each once (its AddNoted), so that
    a prototype's change visits these and not every cache of every template. The templates FreeTemplatesFrom frees
    never ran, so none of their caches is here }
  AddTransitionICs: array of PPropIC;
  AddTransitionCount: Integer;

procedure RegisterTemplate(T: PFuncTemplate);
begin
  if TemplateCount = Length(AllTemplates) then SetLength(AllTemplates, TemplateCount * 2 + 256);
  AllTemplates[TemplateCount] := T;
  Inc(TemplateCount);
end;

procedure CacheAddTransition(IC: PPropIC; NewShape: PShape);
begin
  if not IC^.AddNoted then
  begin
    { first, for growing the list can raise: a cached add that is not in it would outlive a prototype's change }
    if AddTransitionCount = Length(AddTransitionICs) then
      SetLength(AddTransitionICs, AddTransitionCount * 2 + 64);
    AddTransitionICs[AddTransitionCount] := IC;
    Inc(AddTransitionCount);
    IC^.AddNoted := True;
  end;
  IC^.Shape := NewShape^.Parent;
  IC^.NewShape := NewShape;
  IC^.Slot := NewShape^.Count - 1;
  IC^.DblNoted := 0;
end;

procedure ForgetAddTransitions;
var I: Integer; IC: PPropIC;
begin
  for I := 0 to AddTransitionCount - 1 do
  begin
    IC := AddTransitionICs[I];
    AddTransitionICs[I] := nil;
    IC^.AddNoted := False;
    { it can have cached a store to an own property since }
    if IC^.NewShape = nil then Continue;
    IC^.Shape := nil;
    IC^.NewShape := nil;
    { and the epoch it was made in (opSetProp's Depth): a forgotten transition keeps nothing of when it was made,
      so an engine image's captures, whose epochs differ, hold the same bytes (ADR 0274) }
    IC^.Depth := 0;
  end;
  AddTransitionCount := 0;
end;

procedure ForgetRetiredShapes;
var I, J, D: Integer; T: PFuncTemplate; IC: PPropIC; Stale: Boolean;
  function Gone(S: Pointer): Boolean; inline;
  begin
    Result := (S <> nil) and ShapeRetired(PShape(S));
  end;
  { only the holders up to Depth: an entry is built on the stack, and those past it are whatever was there }
  function EntryGone(const E: TICEntry): Boolean;
  var K: Integer;
  begin
    Result := Gone(E.Shape);
    for K := 0 to Min(E.Depth, IC_MAX_DEPTH) - 1 do Result := Result or Gone(E.Holder[K]);
  end;
begin
  for I := 0 to TemplateCount - 1 do
  begin
    T := AllTemplates[I];
    if Gone(T^.CtorFnShape) then T^.CtorFnShape := nil;
    if Gone(T^.CtorRootShape) then T^.CtorRootShape := nil;
    if Gone(T^.GenRootShape) then T^.GenRootShape := nil;
    if Gone(T^.FIShape) then begin T^.FIShape := nil; T^.FISlot := -1; end;
    if Gone(T^.NoHIShape) then T^.NoHIShape := nil;
    for J := 0 to High(T^.ICs) do
    begin
      IC := @T^.ICs[J];
      Stale := Gone(IC^.Shape) or Gone(IC^.NewShape);
      for D := 0 to Min(IC^.Depth, Length(IC^.Holder)) - 1 do Stale := Stale or Gone(IC^.Holder[D]);
      if Stale then
      begin
        IC^.Shape := nil; IC^.NewShape := nil; IC^.DblNoted := 0;
        FillChar(IC^.Holder, SizeOf(IC^.Holder), 0);
        IC^.Depth := 0; IC^.Slot := -1;
      end;
      if IC^.PolyCount = 0 then Continue;
      Stale := EntryGone(IC^.Poly0);
      for D := 1 to IC^.PolyCount - 1 do Stale := Stale or EntryGone(IC^.More^[D]);
      if Stale then
      begin
        FillChar(IC^.Poly0, SizeOf(TICEntry), 0);
        if IC^.More <> nil then FillChar(IC^.More^, SizeOf(TICEntryMore), 0);
        IC^.PolyCount := 0; IC^.PolyNext := 0;
      end;
    end;
  end;
end;

{ a template and what it owns: its IC side tables, optimizer feedback, lazy stub and JIT state }
procedure FreeTemplate(T: PFuncTemplate);
var J: Integer;
begin
  for J := 0 to High(T^.ICs) do if T^.ICs[J].More <> nil then FreeMem(T^.ICs[J].More);
  if T^.OptFb <> nil then FreeMem(T^.OptFb);
  if PtrUInt(T^.GCLive) > 1 then FreeMem(T^.GCLive);
  if (T^.Lazy <> nil) and Assigned(FreeLazyStubHook) then FreeLazyStubHook(T^.Lazy);
  if (T^.JitTable <> nil) or (T^.Opt <> nil) then
    if Assigned(FreeJitStateHook) then FreeJitStateHook(T);
  Dispose(T);
end;

procedure FreeAllTemplates;
var I: Integer;
begin
  for I := 0 to TemplateCount - 1 do FreeTemplate(AllTemplates[I]);
  AllTemplates := nil;
  TemplateCount := 0;
  AddTransitionICs := nil;
  AddTransitionCount := 0;
end;

function TemplateMark: Integer;
begin
  Result := TemplateCount;
end;

procedure FreeTemplatesFrom(Mark: Integer);
var I: Integer;
begin
  if (Mark < 0) or (Mark > TemplateCount) then
    raise EArgumentOutOfRangeException.CreateFmt('template mark %d outside 0..%d', [Mark, TemplateCount]);
  for I := TemplateCount - 1 downto Mark do
  begin
    FreeTemplate(AllTemplates[I]);
    AllTemplates[I] := nil;
  end;
  TemplateCount := Mark;
end;
{ the managed threadvars of this unit, released when the thread ends (Goccia.ThreadCleanupRegistry): FPC does not
  finalize a threadvar, and every engine thread leaves its strings, arrays and objects behind otherwise }
procedure GocciaInstructionsThreadvarCleanup;
begin
  AllTemplates := nil;
  AddTransitionICs := nil;
end;

initialization
  {$I Goccia.Instructions.ThreadState.inc}
  RegisterThreadvarCleanup(@GocciaInstructionsThreadvarCleanup);
  ProtoChangeHook := @ForgetAddTransitions;
end.
