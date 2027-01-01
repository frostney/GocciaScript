{ ==== The optimizing tier (O1): a function's or a loop's region as typed SSA ====

  A region is everything reachable from an entry instruction (a function's PC 0 or a loop header). Its numbers and
  booleans become SSA values in machine registers (ints in GPRs, doubles in XMM), typed by a fixpoint over the
  region with the frame's values at compile time as the entry's speculation; tagged values stay in their VStack
  registers. An instruction the tier does not take, or whose operand kinds it does not, ends its block with a side
  exit: the live numbers boxed into VStack, then the baseline code at that instruction (the interpreter's when it
  has none). A failed guard (a type, an int overflow) deopts the same way and records why, so that the next
  compilation of the region speculates less; too many deopts drop the region's code.

  The code shares the baseline's conventions (rbx R, r12 the frame, r13 the pointer tag, r14 the ICs, ebp the
  flags) and is entered through the baseline's prologue (the template's JitTable entry for the instruction). It
  saves r15 and keeps its spill slots below it; rax, rcx, rdx, xmm0 and xmm1 are its scratch registers. }

const
  vkNone = 0; vkInt = 1; vkDbl = 2; vkBool = 3; vkTag = 4;
  OPT_MISS_LIMIT = 2000;   { generic calls of a polymorphic call's dispatch before its regions go (OCode's onEmbed) }
  OPT_MAX_RESPECS = 8;     { regions a template drops for them }
  OPT_QUICK_RETRIES = 3;   { a region whose first estimate failed with an upvalue's callee in it: asked again (another frame's
                             callee may be one the tier inlines) }

  { nodes }
  onConst = 1; onEntry = 2; onPhi = 3;
  onAddI = 10; onSubI = 11; onMulI = 12; onModI = 13; onNegI = 14; onAndI = 15; onOrI = 16; onXorI = 17;
  onShlI = 18; onShrI = 19; onUShrI = 20; onNotI = 21;
  onAddD = 30; onSubD = 31; onMulD = 32; onDivD = 33; onNegD = 34;
  onModID = 35;    { int X % int Y as a double: NaN for a zero Y, -0 for a zero remainder of a negative X }
  onModTruthy = 36; { int X % int Y's truthiness (OModTruthy: an onModID only an onTruthyD read): a nonzero remainder }
  onI2D = 40; onD2I = 41;
  onCmpI = 50; onCmpD = 51; onNotB = 52; onTruthyI = 53; onTruthyD = 54;
  onStoreTag = 60; onLoadKTag = 61; onCopyTag = 62;
  onUnbox = 70;    { a tagged register (Imm) as a number of the node's kind, checked }
  onEmbed = 71;    { the baseline's code of instruction Imm on VStack: X / Y its flushed reads in OFS }
  onFlush = 72;    { node X boxed into VStack register Imm (an edge into a block that holds it tagged, or
                     before a node that checks an object there: OInstr's InVStack) }
  { element access on the speculated receiver in VStack register Reg (checked): X the index (an int node) }
  onTAGet = 73;    { a typed array's element of kind Imm, as the node's kind (int or double) }
  onTASet = 74;    { Y (a node of the element kind's number kind) into a typed array of kind Imm }
  onArrGet = 75;   { an elements store's value (not a hole) into VStack register Y }
  onArrSet = 76;   { Y (a node >= 0, else VStack register -1 - Y) over an elements store's value (not a hole) }
  { property access on the receiver in VStack register Reg, the shape its instruction's IC saw (OPropShape) a
    constant: Imm the slot (an inline one), bit 40 of Imm when the shape is already known to hold }
  onPropGet = 77;  { an own data property: of kind vkNone into VStack register Y, of a number kind unboxed }
  onPropSet = 78;  { Y (a node >= 0, else VStack register -1 - Y) over an own writable data property }
  onLength = 79;   { an array's, typed array's or string's length (Imm a LEN_ kind) as an int }

  onGlobalGet = 80;   { the global object's own property (shape OPropShape, slot Imm and 32 bits up the object's
                        inline capacity) into VStack register Y }
  onMath = 81;        { Math function Imm (OptMathFns) of X (a double; max and min of X and Y), the callee in VStack
                        register Reg checked }
  onUpvGet = 83;      { upvalue Imm of the frame's closure (open: its register's value) into VStack register Y }
  onVAddChk = 95;     { a virtual object's add store (OVirtualize) whose transition the IC must still hold: PROP_ICCHK's
                        check alone, at instruction PC with the store's frame state }
  onUpvSet = 94;      { Y (a node, boxed; or -1 - a VStack register) into upvalue Imm of the frame's own closure (open: the
                        register it is open on; closed: its value, with the write barrier for a register's value) }
  onDVF64 = 87;       { DataView getFloat64 (Imm 1: a double) or setFloat64 (Imm 2: the double Y stored, undefined into VStack
                        register Reg) at index X (an int) of this in VStack register Reg + 1, littleEndian VStack
                        register Imm shr 8; the callee in VStack register Reg checked }
  onElemRecv = 86;    { VStack register Imm, an element receiver no instruction of the region writes, checked once at
                        the entry to be an object (its element accesses then skip the check) }
  onEntryShape = 88;  { VStack register Imm and $FFFFFFFF, a property receiver no instruction of the region writes,
                        checked once at the entry to have shape OShapeChk and kind OShapeChkKind (its accesses then
                        know it); a failure records ofbElem at property instruction Imm shr 32 (there: not checked at
                        the entry again) }
  onFactCheck = 90;   { VStack register OFChk[Imm and $FFFFFFFF].R checked to have that record's shape, kind and inline
                        capacity, at the end of a block that lost what its successor (a join, a loop header) knows of
                        it; a failure records ofbElem at property instruction Imm shr 32 (there: not known again) }
  onLoopOnce = 92;    { loop OLoopOnce[Imm]: its once bits cleared, at the end of each block that enters it }
  onTACache = 91;     { loop typed-array cache OLTC[Imm]: its register's view's length and elements' address into its
                        two spill slots (length 0 when it is no ordinary view of its kind), at the end of each
                        block that enters its loop }
  onEntryHolder = 89; { the prototype holders of IC entry OHoldE[Imm and $FFFFFFFF], checked once at the entry to have
                        its shapes (gets in loops that change no shape then skip it); a failure records ofbElem at
                        property instruction Imm shr 32 }
  onCheckHole = 84;   { VStack register Imm checked not to be the hole (the baseline's code throws the ReferenceError) }
  onNewObj = 85;      { a plain object of inline capacity Imm and shape OPropShape allocated in the nursery into VStack
                        register Reg (the nursery full: an exit) }
  onInlGuard = 82;    { inlined call site Imm (OSites): its callee in VStack register Reg checked to be the inlined
                        template }
  onRoom = 93;        { room for the registers of the outermost inlined sites' callees (and of the callees inlined in
                        them) and for their frames should one deopt, checked once at the entry (Base and FrameTop the
                        same while the region runs; too little: the baseline's code runs the region) }

  OPT_INLINE_MAX = 60;   { an inlined callee's instructions at most }
  { the instructions an inlined callee's code may embed: the baseline's code of these uses neither its template's
    constants nor its inline caches nor its strictness (a call's frame, an operator's helper, typeof's atoms, an
    element read; not an element store, whose helper reads the frame's strictness) }
  OINL_EMBED = [opCall, opNew, opTypeof, opNot, opAdd, opSub, opMul, opDiv, opMod, opPow, opBitAnd, opBitOr, opBitXor,
    opShl, opShr, opUShr, opEq, opNe, opSEq, opSNe, opLt, opLe, opGt, opGe, opToNum, opToNumeric, opNeg, opBitNot,
    opAddI, opSubI, opIncI, opBitAndI, opBitOrI, opBitXorI, opShlI, opShrI, opUShrI, opGetElem];
  OPT_FB_NODES = 200;     { (OFbWeight) }
  OPT_FB_MIN = 20;
  { what an inlined call or allocation counts for in the profit estimates: its call (about 150 instructions of the
    shared call stub, and the callee's entry and return) or its helper gone }
  OPT_INL_GAIN = 6;
  { a prototype's method taken as a callee with no receiver known: its template's length at most (OSpecValue) }
  OPT_PROTO_TPL_MAX = 32;
  OPT_INLINE_DEPTH = 4;  { inlined calls nested this deep at most (a callee's call inlined in turn) }
  OPT_INLINE_TOTAL = 240;   { the instructions of one call's callees, nested ones included, at most }

  PROP_KNOWN = Int64(1) shl 40;
  PROP_POLY = Int64(1) shl 41;   { a polymorphic IC's entries tried in turn (else entry Imm shr 44 and 7: its slot) }
  PROP_ADD = Int64(1) shl 42;    { a store that adds the property: the shape becomes OPropNew }
  PROP_ICCHK = Int64(1) shl 43;  { that add transition still in the store's IC (a prototype change forgets it) }
  PROP_EXT = Int64(1) shl 48;    { the receiver checked extensible (a class field's definition, an add's store) }
  PROP_YOUNG = Int64(1) shl 47;  { the receiver allocated by the region since its last embed: no write barrier }
  PROP_OBJ = Int64(1) shl 50;    { the receiver known to be an object (OIsObj): no pointer or cell kind check }
  PROP_INL = Int64(1) shl 49;    { the slot known inline in the receiver (allocated by the region with it inline, or
                                   known plain with the slot below PLAIN_MIN_CAP): no capacity check }
  LEN_ARRAY = 1; LEN_STR = 3;   { (a typed array's length is a prototype getter a script can replace) }

  ELEM_ARRAY = 100;   { OElemSpec: an object with an elements store (an array, a plain object's indices) }

  { feedback bits (TOptInfo.Feedback per instruction) }
  { a polymorphic call's dispatch (OBuildStream's, role 4): an opJNotUndef whose jump is taken unless VStack register
    A holds a function of template OVTpl (an opcode the tier takes as a jump: no case falls outside the enum) }
  otbTpl = 9;       { (a branch's test) that register's function not of that template }
  OFB_EXIT = 256;   { (OJccGuardFb) a plain exit: no feedback, no deopt counted }
  ofbOverflow = 1; ofbEntry = 2; ofbGiveUp = 4; ofbUnboxDbl = 8; ofbUnboxNo = 16; ofbTagCmp = 32; ofbElem = 64; ofbProp = 128;

  { conditions (onCmpI / onCmpD's Imm, a branch's TermCC) }
  ocLt = 0; ocLe = 1; ocGt = 2; ocGe = 3; ocEq = 4; ocNe = 5;

  { terminators }
  otJmp = 1; otBr = 2; otExit = 3;
  { a branch's test }
  otbCmpI = 1; otbCmpD = 2; otbTruthyI = 3; otbTruthyD = 4; otbTruthyB = 5; otbTagEq = 6; otbTruthyTag = 7;
  otbTagCmp = 8;   { strict equality with a tagged operand: TermX / TermY a node (>= 0) or -1 - a VStack register }

  OPT_MAX_NODES = 30000;
  OPT_MAX_BLOCKS = 4000;

type
  TONode = record
    Op, Kind: Byte;
    Dead: Boolean;           { an inlined callee's onStoreTag or onLoadKTag whose register no code reads after it
                               (OEmit drops it, or keeps it when the region covers the callees' registers); an
                               onInlGuard's: its this already known to be an object (a shape fact); an onCmpI or
                               onCmpD whose boolean nothing reads (not emitted) }
    X, Y: Integer;
    Imm: Int64;
    PC: Integer;             { a guard's (or a side exit's) instruction to resume at }
    FS, FSN: Integer;        { a guard's frame state: OFS[FS .. FS + FSN - 1] }
    Blk: Integer;
    Loc: Integer;            { -1 none; 0 .. 15 a GPR or XMM register (by Kind); >= 100 spill slot Loc - 100 }
    First, Last: Integer;
    PhiArgs: Integer;        { a phi's operands: OPhiArg[PhiArgs + i] for its block's pred i }
    Reg: Integer;            { a phi's bytecode register }
  end;

  TOBlock = record
    StartPC, EndPC: Integer; { its instructions StartPC .. EndPC; StartPC -1 the synthetic entry }
    Succ: array[0..1] of Integer;
    NSucc: Integer;
    Preds: array of Integer;
    Nodes: array of Integer;
    Phis: array of Integer;
    Term, TermTest, TermCC: Integer;
    TermX, TermY: Integer;
    TermImm: Int64;
    TermPC, TermFS, TermFSN: Integer;   { otExit, a poll or a branch's deopt: the instruction and the frame state }
    TermGuard: Integer;                 { otbTagCmp / otbTruthyTag: the node its deopt stub belongs to }
    { a loop's back edge (a backward jump of the region's own code or an inlined callee's): it polls Interrupt,
      set leaving at TermPC with frame state TermFS (the baseline's poll there then ends the run) }
    TermPoll: Boolean;
    InKinds: array of Byte;
    EndMap: array of Integer;
    RPO, PosStart, PosEnd: Integer;
    Label_: Integer;
    Visited: Boolean;
  end;

  TOFSPair = record Reg, Node: Integer; end;
  TQWordArr = array of QWord;
  TOBoolArr = TGCBoolArr;
  TOLoad = record Recv: Integer; Key: PStr; T, TId, Node: Integer; end;

var
  OptLog: Boolean = False;           { GOCCIA_OPTLOG=1: each region's compilation on stderr }
  OptMax: Integer = -1;              { GOCCIA_OPTMAX=N: at most N regions (a debugging aid) }
  OptCompiles: Integer = 0;
  OptNoEmbed: array[0..255] of Boolean;   { GOCCIA_OPTNOEMBED=op,op..: opcodes not embedded (a debugging aid) }
  OSse41: Integer = -1;              { whether the CPU has roundsd (-1 not asked yet) }
  OAvx: Integer = -1;                { whether double ops take AVX's three-operand forms (-1 not asked yet) }
  OptInline: Integer = -1;            { GOCCIA_OPTINLINE=0 turns inlining off (-1 not read yet) }
  OptAlloc: Integer = -1;             { GOCCIA_OPTALLOC=0 turns inline allocation and inlined constructors off }
  OptVirt: Integer = -1;              { GOCCIA_OPTVIRT=0 turns allocation sinking (OVirtualize) off }

threadvar { thread-scratch: the compiler's, for the template it compiles }
  ON: array of TONode;
  ONCount: Integer;
  OB: array of TOBlock;
  OBCount: Integer;
  OBlockOf: array of Integer;        { the block starting at each PC, -1 none }
  OExit: array of Boolean;           { instructions the region exits at }
  OEmbed: array of Boolean;          { instructions the region runs the baseline's code of }
  OTypeofAtom: array of TValue;      { a typeof of a known kind whose template has no string of its atom: the atom
                                       (0 none), stored as a constant }
  OEmbedNode: array of Integer;      { per instruction: its onEmbed node (-1 none) }
  OCurPC: Integer;                   { the instruction being built (an unbox's resume point) }
  OElemSpec: array of Integer;       { per element instruction: the receiver speculated (a typed array kind,
                                       ELEM_ARRAY, -1 none), from the frame's values at compile time }
  OCaptured: array of Boolean;       { per register: a nested function's upvalue can be open on it, so its value
                                       lives in VStack only (never an SSA value) and only embedded code writes it }
  OCapList: array of Integer;
  OPropSlot: array of Integer;       { per GetProp / SetProp: the IC's slot (-1 none); per GetLength a LEN_ kind }
  OPropShape: array of PShape;       { per GetProp / SetProp: the IC's receiver shape }
  OPropKind: array of Byte;          { per GetProp: the IC's receiver object kind (okPlain for an add transition) }
  OPropVK: array of Byte;            { per GetProp: the value's kind speculated (vkTag: kept tagged in VStack) }
  OPropNew: array of PShape;         { per add store (SetProp's transition, DefProp's): the shape after it }
  { per NewObj: its inline capacity (-1 not allocated inline); per DefProp of an object literal: the slot it
    stores (-1 not native), the receiver's shape expected before it and the one after (nil: an existing slot) }
  OAllocCap, ODefSlot: array of Integer;
  ODefShape, ODefNew: array of PShape;
  OFactCap: array of Word;           { per register: the inline capacity of an object the region allocated since its
                                       last embed (0 none known) }
  OEndCap: array of array of Word;
  { per register: a lower bound of its object's inline capacity, checked (an object's never changes; 0 none known) }
  OFactInl: array of Word;
  OEndInl: array of array of Word;
  OQClo: PObj;                       { the region's closure for OQuickProfitable (nil at baseline compile time) }
  OQStatic: Boolean;                 { OQuickProfitable for OptPromising: a callee not known yet may inline }
  OSpecFr: PFrame;                   { the frame the region compiles from (OSpecR's values; nil none) }
  OSpecMemo: array of record R: Integer; K: Byte; end;   { OSpecR's answers, two per virtual PC (R -1 none) }
  OPendR: Integer;                   { a fact OInstr leaves for its written register (-1 none) }
  OPendShape: PShape;
  OPendKind: Byte;
  OPendCap: Word;
  { property gets OBuildSSA reuses: each register's value number (a move copies it, another write takes a new one)
    and the gets since the last write that could change their result (receiver value, key, the register holding
    the result with its value number, its node when unboxed); per block end, for a block with one predecessor }
  OValId: array of Integer;
  OObjVal: array of Integer;         { OBuildSSA: per value number, the block where it is known to be an object (the true
                                       edge of a truthy test, OObjMark; -1 none). The number is the same on the false
                                       edge and past a merge, so the fact holds in that block alone }
  OObjB: Integer;                    { OBuildSSA: the block being built }
  OValNext: Integer;
  OLd: array of TOLoad;
  OLdN: Integer;
  OEndValId: array of array of Integer;
  OEndLd: array of array of TOLoad;
  OHeldTag: array of Boolean;        { per register: the kinds pass holds it tagged, but OMap has a number for it, a
                                       value forwarded or reused without a read (OSettle) }
  OReuseT: Integer;                  { the register whose value property get OInstr takes now (-1: it loads) }
  OPropIC: array of PPropIC;         { per GetProp: its IC (a prototype's property: Poly0.Depth and Holder) }
  OPropAcc: array of PFuncTemplate;  { per GetProp: the getter template OAccFold folds (OPropSlot the receiver's slot it reads) }
  OMathSpec: array of Integer;       { per call: the OptMathFns entry its inline caches name (-1 none) }
  ODVSpec: array of Byte;            { per call: 1 DataView getFloat64, 2 setFloat64 its inline caches name (ODVIndex), 0 none }
  OPropNat: array of Byte;           { per GetProp: 1 DataView byteLength's getter folded (ODVLenFold) }
  OInlMax: array of Integer;         { per GetProp: the highest own slot it and the gets after it of its receiver
                                       in its block read, checked inline by it once (-1: its own check) }
  { shapes known to hold while the SSA is built: per register, the shape its object was checked to have (nil
    none) and that object's kind (255 not checked); per block, the facts at its end }
  OElemChecked: array of Boolean;    { per register: an onElemRecv at the entry checked it (OElemReceiver skips it) }
  { per register OElemChecked: the typed array kind every element instruction on it speculates, which the entry's
    onElemRecv also checks (OTAAddress then skips the kind checks; a view's kind never changes), else -1 }
  OElemTA: array of Integer;
  { per element instruction: the register its receiver was moved from in the same block (an opMov the receiver's
    last write), followed through moves, else its own receiver register }
  OElemFrom: array of Integer;
  OElemTAW: array of Boolean;   { per register: an element instruction of the region stores through it }
  { per register: the shape an onEntryShape checks it has at the entry (nil: none), the kind, and the first property
    instruction on it (where a failed check records its feedback) }
  OShapeChk: array of PShape;
  OShapeChkKind: array of Byte;
  OShapeChkPC: array of Integer;
  OShapeChkCap: array of Word;
  { the IC entries whose holders the entry checks (onEntryHolder), and per instruction whether its get's holders
    are one of them (it then only loads the holder) }
  OHoldE: array of PICEntry;
  OHoldPC: array of Integer;
  OHoldCount: Integer;
  OHoldChk: array of Boolean;
  { the facts onFactCheck nodes check (Kind 255: any; Cap 0: none) }
  OFChk: array of record R: Integer; Shape: PShape; Kind: Byte; Cap: Word; end;
  OFChkCount: Integer;
  { per loop header: the facts it assumes for registers (nil none), each back edge's block checking what it lost,
    and the property instruction a failed check records its feedback at }
  OAsmShape: array of array of PShape;
  OAsmKind: array of array of Byte;
  OAsmInl: array of array of Word;
  OAsmFb: array of array of Integer;   { (the inline capacity its object has now, which the check also checks it has) }
  { per register OElemTA >= 0: the first of the two spill slots onElemRecv fills with the view's length and its
    elements' address when nothing in the region can run code, allocate or collect (no embedded instruction, no
    allocation): no buffer can then be detached and no bytes cell moved before the region exits. -1: none }
  OTASlot: array of Integer;
  OTAKMax: array of Integer;         { OTAGroups: per typed array access node at index x, the largest k of a later
                                       access at x + k in its block through the same cached view (0 none): it checks
                                       x + k below the length too }
  OTADisp: array of Integer;         { OTAGroups: per access node at x + k such a check covers, k (its X now x; no
                                       bounds check, no frame state); 0 for any other }
  { the views inner loops of the region access through a register the loop never writes, in a loop with no
    embedded instruction and no allocation (nothing in it can detach a buffer or move a bytes cell): per loop
    header H and register R, the typed array kind every access speculates, whether one stores, and the first of
    two spill slots an onTACache fills on each edge into the loop; the accesses then check only the index }
  OLTC: array of record H, R, Kind: Integer; W: Boolean; Slot: Integer; end;
  OLTCCount: Integer;
  OLTCOf: array of Integer;   { per element instruction: its OLTC entry, else -1 }
  { the inner loops that run no code, allocate nothing and add no property: a check of constants only (a get's
    prototype holders' shapes, a folded getter's still being its function) passes on every iteration once it passed
    on one, so each such get of the loop has a bit of the loop's spill slot that its first pass sets and that each
    edge into the loop clears (onLoopOnce); later iterations skip the check }
  OLoopOnce: array of record H, Slot: Integer; Quiet: Boolean; end;
  OLoopOnceCount: Integer;
  OOnceOf: array of Integer;   { per property get (and for-of step): its loop's index shl 6 + its bit, else -1 }
  { per embed that can run code in such a loop (its own for-of step's stub step, a polymorphic call's generic
    call): the loop whose once slot it clears first, so each check is made again after it, else -1 }
  OOnceClr: array of Integer;
  { in a loop that also stores nothing (no property, element, upvalue or global, nor a captured register), the get,
    upvalue read or global read of an inlined call's callee just before the call: per that instruction its site
    (else -1), and per the site's guard that instruction (else -1). The read's first pass sets its once bit when it
    found the closure the guard compares with; later passes take that closure from its cell, and the guard skips
    the compare }
  OOnceCallee, OOnceGuardW: array of Integer;
  OFactShape: array of PShape;
  OFactKind: array of Byte;
  OEndShape: array of array of PShape;
  OEndKind: array of array of Byte;
  { the region's instructions, by virtual PC: the template's own (virtual PC = its PC, then a sentinel at
    its CodeLen), each with its origin: the template whose ICs and constants it uses, its PC there and the
    feedback byte its guards record into }
  OVLen: Integer;
  OVCode: array of QWord;
  OVTpl: array of PFuncTemplate;
  OVPC: array of Integer;
  OVFb: array of PByte;
  { per virtual PC: 0 the template's own, 1 an inlined call's guard (the call instruction, at the caller's PC),
    2 an inlined callee's (OVSite its call site) }
  OVRole: array of Byte;
  OVSite: array of Integer;
  { per virtual PC: the inlined call site whose callee frame a deopt there resumes in (-1 the template's own) }
  OVFrame: array of Integer;
  { the inlined call sites: the call at virtual PC VCall (callee register A of the region's frame, Argc
    arguments, Flag 1 no this; at PC Q of its caller's template) runs callee Tc, its guard at virtual PC Guard,
    its returns jumping to virtual PC Ret. Parent the site whose callee makes the call (-1 the template's own
    code), K the outermost such call's PC in the template, Depth the number of inlined callers, D the deopt
    descriptor (OInlDesc) }
  OSites: array of record K, VCall, A, Argc, Flag, Guard, Ret, Parent, Q, Depth: Integer; Tc: PFuncTemplate;
    D: Pointer; IsNew, IsFI: Boolean; Room, FiSite, FnCap: Integer;
    Cell: PValue;   { the callee its guard compares with (OptCellFor), nil: the template's checks }
    Wr: QWord; WrKnown: Boolean;   { (OSiteWrites) bit J: the callee's code may write register A + 1 + J }
    BodyEnd: Integer;   { the virtual PC after the callee's own code (the calls inlined in it come after) }
    PV: array[0..3] of TValue; PVKnown: Byte;   { (OSpecValue) this and the first arguments as the call passes them }
  end;
  OSiteCount: Integer;
  OInlBan: array of Boolean;          { per caller PC: not inlined in this compilation }
  OInlBanned: Boolean;                { OInferKinds banned a site: the stream is built again }
  OFS: array of TOFSPair;
  OFSCount: Integer;
  OMaskSlot: Integer;                { the spill slot holding TAG_MASK (OTestTagMask) }
  OPhiArg: array of Integer;
  OPhiArgCount: Integer;
  ORepl: array of Integer;           { trivial phis' replacements }
  OOrder: array of Integer;          { blocks in reverse postorder }
  OOrderCount: Integer;
  OT: PFuncTemplate;
  OInfo: POptInfo;
  ORegs: Integer;                    { the template's MaxRegs }
  OCover: Boolean;                   { OEmit: StackTop covers the inlined callees' registers (OCoverNeeded) }
  OSiteTop: array of Integer;        { OEmit: per outermost inlined site, the top of its callees' registers (Room) }
  OElided: array of Boolean;         { OEmit: per register past the frame's, a dropped store of it (Dead): an exit
                                       from an inlined callee stores undefined into it there when it is dead (what
                                       XOptInlDeopt's StackTop covers must hold values) }
  { OVirtualize: the objects the region keeps virtual, one record per frame state that holds one. Such a frame
    state's entry OVReg(D, -1) (node -1) starts object D, and an entry OVReg(D, slot) after it holds a field's value;
    OLeave makes the objects (XOptMat) and stores each into the registers of Regs }
  OVDesc: array of record Shape: PShape; Cap: Integer; Regs: array of Integer; end;
  OVDescCount: Integer;
  OMatMax: Integer;                  { the most fields one frame state's virtual objects have }
  OMatSlot: Integer;                 { the first of OMatMax spill slots their values are boxed into }
  OVDropReg: array of Boolean;       { per register, a store of it OVirtualize dropped (OElided past the frame's) }
  OLive: array of QWord;             { live registers before each instruction: OLiveW words per PC }
  OLiveW: Integer;
  OTplLive: array of QWord;          { the same in the template's own code (the baseline's), per its PC }
  OHandlerLive: array of QWord;      { what the template's handlers (its opTry targets) read: an embedded
                                       instruction that throws leaves the frame to them as it is in VStack }
  OTplLiveTryPC: array of Integer;   { the last OTplLiveOf's template's opTry PCs and their GCTryCover }
  OTplLiveCov: TOBoolArr;
  OWritten: array of Boolean;        { per register: an instruction of the region writes it (OElemCheckSet) }
  OExitLive: array of QWord;         { per virtual PC past the template's code: what runs on after an exit there reads,
                                       the inlined frames' code and the template's after the call (InlExit), or the
                                       template's from its call on at the call's own guard and dispatch }
  OInTry: array of Boolean;          { per PC of the template: inside a try (a handler covers it, GCTryCover) }
  OInlTry: array of Boolean;         { per virtual PC: code of an inlined call in a try (its guard's and dispatch's,
                                       and its callee's, whose outermost call is) }
  OLeaveFbPC: Integer;              { OLeave: the instruction to record its feedback at, when not its PC }
  OLeaveNoteReg: Integer;            { OLeave: an inline guard's exit records the callee in this register }
  OLeaveNotePC: Integer;             { (for the call at this PC of the template) }
  OIterDone: array of Integer;       { per PC: the embedded opIterNext whose done jump goes there (its PC; -1
                                       none, -2 more than one) }
  ONumUse: array of Boolean;         { OptCompile: the template's registers its code from the entry on reads as numbers }
  OMap: array of Integer;            { the building block's register map }
  { per upvalue of the frame's own closure: the node its last opSetUpv stored (OUpvNode), valid while OUpvEpoch is
    its OUpvEp and the block is its OUpvBlk. OEmitNode moves the epoch on for any node that is not plain arithmetic
    (one that can run other code, which may write the upvalue's cell) and for any change of block }
  OUpvNode, OUpvEp, OUpvBlk: array of Integer;
  OUpvEpoch, OUpvB: Integer;
  OFail: Boolean;
  OSpills: Integer;
  OFrame: Integer;                   { bytes below the saved r15 }
  OUsesR14: Boolean;                 { r14 in the pool: an exit into the baseline loads the template's ICs back }
  OBPSlot: Integer;                  { rbp given to a node: the spill slot of the baseline's flags (ebp), else -1 }
  OScratch: Integer;                 { the scratch slot's offset from rsp }
  OEntry: Integer;
  OGuards: array of Integer;         { nodes and blocks needing a cold stub: >= 0 node, < 0 -1 - block (exit) }
  OGuardJumps: array of Integer;     { per guard: the first of its jumps in OGJ }
  OGJ: array of record G, At, Fb: Integer; end;
  { the code's cold fragments, emitted after its blocks: Kind 1 an overflow slot's load (Slot the slot), 2 its store,
    3 a store into an array's hole (Slot the onArrSet node); At the hot code's jump to it, Back where it returns }
  OCold: array of record Kind, At, Back, Slot: Integer; end;
  OColdCount: Integer;
  OGJCount: Integer;
  OBranchFix: array of record At, Blk: Integer; end;
  OBranchFixCount: Integer;

{ ---- small helpers ---- }

function ONew(Op, Kind: Integer; X, Y: Integer; Imm: Int64): Integer;
begin
  if ONCount >= OPT_MAX_NODES then begin OFail := True; Exit(0); end;
  if ONCount >= Length(ON) then SetLength(ON, ONCount * 2 + 256);
  Result := ONCount;
  Inc(ONCount);
  FillChar(ON[Result], SizeOf(TONode), 0);
  ON[Result].Op := Op; ON[Result].Kind := Kind;
  ON[Result].X := X; ON[Result].Y := Y; ON[Result].Imm := Imm;
  ON[Result].Loc := -1; ON[Result].PhiArgs := -1; ON[Result].FS := -1;
end;

procedure OAppend(B, N: Integer);
var L: Integer;
begin
  L := Length(OB[B].Nodes);
  SetLength(OB[B].Nodes, L + 1);
  OB[B].Nodes[L] := N;
  ON[N].Blk := B;
end;

{ whether node op Op's X is a node (the constants, entries, phis and tagged stores have none) }
function OHasNodeX(Op: Integer): Boolean; inline;
begin
  Result := not (Op in [onConst, onEntry, onPhi, onStoreTag, onLoadKTag, onCopyTag, onUnbox, onEmbed, onUpvGet,
    onVAddChk]);
end;

{ a frame state entry of virtual object D (OVDesc): its start (Slot -1) or the value of its field Slot }
function OVReg(D, Slot: Integer): Integer; inline;
begin Result := -2 - ((D shl 12) or (Slot + 1)); end;
function OVRegDesc(Reg: Integer): Integer; inline;
begin Result := (-2 - Reg) shr 12; end;
function OVRegSlot(Reg: Integer): Integer; inline;
begin Result := ((-2 - Reg) and $FFF) - 1; end;

{ the arguments of OptMathFns entry R inlined: Math.max and Math.min (5, 6) of two, the others of one }
function OMathArgc(R: Integer): Integer; inline;
begin if R >= 5 then Result := 2 else Result := 1; end;

{ whether node N's Y is a node too (a store's Y may instead be a VStack register, -1 - its index; a DataView
  setFloat64's is the value stored) }
function OHasNodeY(N: Integer): Boolean;
begin
  Result := (ON[N].Op in [onAddI, onSubI, onMulI, onModI, onAndI, onOrI, onXorI, onShlI, onShrI, onUShrI, onAddD,
    onSubD, onMulD, onDivD, onModID, onModTruthy, onCmpI, onCmpD, onTASet, onArrSet, onPropSet, onUpvSet]) or
    ((ON[N].Op = onDVF64) and ((ON[N].Imm and 3) = 2)) or ((ON[N].Op = onMath) and (OMathArgc(ON[N].Imm) = 2));
end;

function OKindJoin(A, B: Integer): Integer;
begin
  if A = vkNone then Exit(B);
  if B = vkNone then Exit(A);
  if A = B then Exit(A);
  if ((A = vkInt) and (B = vkDbl)) or ((A = vkDbl) and (B = vkInt)) then Exit(vkDbl);
  Result := vkTag;
end;

function OIsNum(K: Integer): Boolean; inline;
begin Result := (K = vkInt) or (K = vkDbl); end;

{ (also what the code an exit there goes on with reads: a failed guard's value can take a branch the region left out) }
function OLiveAt(PC, R: Integer): Boolean; inline;
begin
  Result := ((OLive[PC * OLiveW + (R shr 6)] and (QWord(1) shl (R and 63))) <> 0) or
    ((PC < OT^.CodeLen) and (R < OT^.MaxRegs) and ((OTplLive[PC * OLiveW + (R shr 6)] and (QWord(1) shl (R and 63))) <> 0)) or
    ((PC > OT^.CodeLen) and (PC * OLiveW < Length(OExitLive)) and
     ((OExitLive[PC * OLiveW + (R shr 6)] and (QWord(1) shl (R and 63))) <> 0)) or
    { an inlined call in a try, its guard's exit or its callee's code: what the template's handlers read (a throw
      there reaches them) }
    ((PC > OT^.CodeLen) and (R < OT^.MaxRegs) and (PC < Length(OInlTry)) and OInlTry[PC] and
     ((OHandlerLive[R shr 6] and (QWord(1) shl (R and 63))) <> 0));
end;

function OIns(PC: Integer): QWord; inline; begin Result := OVCode[PC]; end;
function OFb(PC: Integer): Byte; inline; begin Result := OVFb[PC]^; end;
function OOpOf(I: QWord): TOp; inline; begin Result := TOp(I and $FF); end;
function OA(I: QWord): Integer; inline; begin Result := (I shr 8) and $FFFF; end;
function OB_(I: QWord): Integer; inline; begin Result := (I shr 24) and $FFFF; end;
function OC(I: QWord): Integer; inline; begin Result := Integer(SarInt64(Int64(I), 40)); end;
function OCU(I: QWord): Integer; inline; begin Result := Integer(I shr 40); end;

{ IC's entry E (0 Poly0, 1-3 More) }
function OICEntry(IC: PPropIC; E: Integer): PICEntry; inline;
begin
  if E = 0 then Result := @IC^.Poly0 else Result := @IC^.More^[E];
end;

{ whether get-IC entry E can be checked inline: a data property of a non-dictionary receiver shape, found through
  prototypes whose shapes alone tell (none a dictionary's) }
function OEntryOk(E: PICEntry): Boolean;
var D: Integer;
begin
  Result := False;
  if (E^.Shape = nil) or E^.Shape^.IsDict or (E^.Depth > IC_MAX_DEPTH) or (E^.Acc <> 0) or (E^.VerMask <> 0) or
     (E^.Slot < 0) then Exit;
  for D := 0 to E^.Depth - 1 do
    if (E^.Holder[D] = nil) or E^.Holder[D]^.IsDict then Exit;
  Result := True;
end;

{ whether every entry of get-IC IC (one to four) can be checked inline }
function OICOk(IC: PPropIC): Boolean;
var E: Integer;
begin
  Result := False;
  if (IC^.PolyCount < 1) or (IC^.PolyCount > 4) or ((IC^.PolyCount > 1) and (IC^.More = nil)) then Exit;
  for E := 0 to IC^.PolyCount - 1 do
    if not OEntryOk(OICEntry(IC, E)) then Exit;
  Result := True;
end;

{ get-IC IC's getter when its one entry finds an accessor on a prototype, checked as onPropGet checks it: each
  holder of the entry's shape, none a dictionary's (VUndefined: none) }
function OAccGetter(IC: PPropIC): TValue;
var E: PICEntry; D: Integer; V: TValue; O: PObj;
begin
  Result := VUndefined;
  if IC^.PolyCount <> 1 then Exit;
  E := @IC^.Poly0;
  if (E^.Acc <> 1) or (E^.Shape = nil) or E^.Shape^.IsDict or (E^.Depth < 1) or (E^.Depth > IC_MAX_DEPTH) or
     (E^.VerMask <> 0) or (E^.Slot < 0) then Exit;
  V := E^.Shape^.Proto;
  O := nil;
  for D := 0 to E^.Depth - 1 do
  begin
    if (E^.Holder[D] = nil) or E^.Holder[D]^.IsDict or not IsObject(V) then Exit;
    O := ObjOf(V);
    if O^.Shape <> E^.Holder[D] then Exit;
    V := O^.Shape^.Proto;
  end;
  if (E^.Slot >= Length(O^.Shape^.PFlags)) or ((O^.Shape^.PFlags[E^.Slot] and pfAccessor) = 0) then Exit;
  Result := PAccessor(PtrOf(GetSlot(O, E^.Slot)))^.Getter;
end;

{ get-IC IC's getter when its one entry finds an accessor on a prototype whose getter only returns a property of
  its this (TrivGetIC: a get x() that returns this._x), cached as an own data property of the same receiver shape: the
  getter's template, else nil. Its read is compiled as the receiver's slot (onPropGet: the holder's shape, its
  getter still a function of this template, the receiver's shape) }
function OAccFold(IC: PPropIC): PFuncTemplate;
var Ei: PICEntry; V: TValue; T: PFuncTemplate;
begin
  Result := nil;
  V := OAccGetter(IC);
  if not IsObject(V) or (ObjOf(V)^.OKind <> okFunction) or ((ObjOf(V)^.OFlags and 1) <> 0) then Exit;
  T := PFuncTemplate(ObjOf(V)^.Native);
  if (T^.TrivGetIC = nil) or (T^.TrivGetIC^.PolyCount <> 1) then Exit;
  Ei := @T^.TrivGetIC^.Poly0;
  if (Ei^.Shape <> IC^.Poly0.Shape) or (Ei^.Kind <> IC^.Poly0.Kind) or (Ei^.Depth <> 0) or not OEntryOk(Ei) then Exit;
  Result := T;
end;

{ whether get-IC IC's one entry is a DataView receiver's byteLength, the built-in getter on a prototype (OAccGetter):
  read inline (onPropGet, DVP_ByteLength's common case) }
function ODVLenFold(IC: PPropIC): Boolean;
var V: TValue;
begin
  Result := False;
  if JitDVByteLengthFn = nil then Exit;
  V := OAccGetter(IC);
  Result := IsObject(V) and (ObjOf(V)^.OKind = okNative) and (ObjOf(V)^.Native = JitDVByteLengthFn) and
    (IC^.Poly0.Kind = okDataView);
end;

{ IC's entry for a receiver of shape Sh (-1 none, or one not checked inline) }
function OEntryFor(IC: PPropIC; Sh: PShape): Integer;
var E: Integer;
begin
  Result := -1;
  if (IC^.PolyCount < 1) or (IC^.PolyCount > 4) or ((IC^.PolyCount > 1) and (IC^.More = nil)) then Exit;
  for E := 0 to IC^.PolyCount - 1 do
    if OICEntry(IC, E)^.Shape = Sh then
    begin
      if OEntryOk(OICEntry(IC, E)) then Result := E;
      Exit;
    end;
end;

{ the instructions the tier can take at all (whether it takes one also depends on its operands' kinds) }
function OStaticOk(Op: TOp): Boolean;
begin
  case Op of
    opNop, opMov, opLoadK, opLoadI, opLoadUndef, opLoadNull, opLoadTrue, opLoadFalse, opLoadHole,
    opAdd, opSub, opMul, opDiv, opMod, opBitAnd, opBitOr, opBitXor, opShl, opShr, opUShr,
    opAddI, opSubI, opIncI, opBitAndI, opBitOrI, opBitXorI, opShlI, opShrI, opUShrI,
    opNeg, opBitNot, opNot, opToNum, opToNumeric,
    opEq, opNe, opSEq, opSNe, opLt, opLe, opGt, opGe,
    opJmp, opJT, opJF, opJNullish, opJNotNullish, opJUndef, opJNotUndef,
    opJNLt, opJNLe, opJNGt, opJNGe, opJNSEq, opJSEq, opGetElem, opSetElem, opGetProp, opSetProp,
    opGetLength, opGetGlobal, opGetMethod, opGetUpv, opCheckHole, opDefField: Result := True;
  else Result := False;
  end;
end;

{ an instruction the region can run as the baseline's code: the registers it reads (Reads[0 .. NR - 1]) and the
  ones it writes (WFrom .. WTo; WFrom -1 none) }
function OEmbedSets(I: QWord; var Reads: array of Integer; out NR, WFrom, WTo: Integer): Boolean;
var A, B, C, K: Integer;
  procedure R(X: Integer); begin if NR <= High(Reads) then begin Reads[NR] := X; Inc(NR); end else Result := False; end;
begin
  Result := True;
  NR := 0; WFrom := -1; WTo := -1;
  A := OA(I); B := OB_(I); C := OCU(I);
  case OOpOf(I) of
    opGetProp, opGetLength, opTypeof, opNot, opToStr, opToPropKey, opToNum, opToNumeric, opNeg, opBitNot,
    opAddI, opSubI, opIncI, opBitAndI, opBitOrI, opBitXorI, opShlI, opShrI, opUShrI:
      begin R(B); WFrom := A; WTo := A; end;
    opGetMethod: begin R(B); WFrom := A; WTo := A + 1; end;
    opSetProp, opDefProp, opDefField, opArrPush, opSetGlobalRef: begin R(A); R(B); end;
    opArrHole, opSetGlobal, opSetUpv: R(A);
    opMov: begin R(B); WFrom := A; WTo := A; end;
    opLoadK, opLoadI, opLoadUndef, opLoadNull, opLoadTrue, opLoadFalse, opClosure: begin WFrom := A; WTo := A; end;
    { (the registers it closes are captured ones, always current in VStack); B > A: it clears A .. B - 1 }
    opClose: if B > A then begin WFrom := A; WTo := B - 1; end;
    opGetElem, opInstanceof, opIn, opAdd, opSub, opMul, opDiv, opMod, opPow, opBitAnd, opBitOr, opBitXor, opShl,
    opShr, opUShr, opEq, opNe, opSEq, opSNe, opLt, opLe, opGt, opGe:
      begin R(B); R(C); WFrom := A; WTo := A; end;
    opSetElem, opDefFieldC: begin R(A); R(B); R(C); end;
    opGetGlobal, opTypeofGlobal, opHasGlobalRef, opGetUpv, opNewObj, opLoadHole: begin WFrom := A; WTo := A; end;
    { an import binding (the cell table in B) }
    opModGet: begin R(B); WFrom := A; WTo := A; end;
    { an import read through its cache register (C shr 12) and the table in B, or through upvalues: the baseline's
      read leaves the cache to the interpreter, which fills it, so embedded it writes only A }
    opModGetC: begin R(B); R(Integer(C shr 12)); WFrom := A; WTo := A; end;
    opModGetUC, opModGetU: begin WFrom := A; WTo := A; end;
    opNewArr: begin for K := C to C + B - 1 do R(K); WFrom := A; WTo := A; end;
    { a for-of step: the iterator and its next method; done, its code jumps to its target (the region's exit there,
      OIterDone) }
    opIterNext: begin R(B); R(B + 1); WFrom := A; WTo := A; end;
    opCall, opNew:
      begin
        { the callee, this and the arguments (new.target: the instruction's own; a call with no this, bit 0 of C,
          gets undefined there before anything reads it); the callee's frame then overlaps A and up }
        for K := A to A + 1 + B do
          if (K <> A + 1) or ((OOpOf(I) = opCall) and (((I shr 40) and 1) = 0)) then R(K);
        WFrom := A; WTo := ORegs - 1;
      end;
  else Result := False;
  end;
end;

function OEmbeddable(PC: Integer): Boolean;
var Rd: array[0..63] of Integer; NR, WF, WT: Integer;
begin
  { the template's own (the baseline's code there), or an inlined callee's call (OBuildStream let it be: no
    inline caches, its exits through XOptInlDeopt) }
  if OVRole[PC] in [2, 5] then Result := OOpOf(OIns(PC)) in OINL_EMBED
  else Result := (OVTpl[PC] = OT) and (PPtrUInt(OInfo^.BaseTable)[PC] <> 0);
  Result := Result and OEmbedSets(OIns(PC), Rd, NR, WF, WT) and not OptNoEmbed[OIns(PC) and $FF];
end;

function OIsCondJump(Op: TOp): Boolean;
begin
  Result := Op in [opJT, opJF, opJNullish, opJNotNullish, opJUndef, opJNotUndef, opJNLt, opJNLe, opJNGt, opJNGe,
    opJNSEq, opJSEq, opJNotArrIdx];
end;

{ the registers an instruction the tier takes reads (-1 none) }
procedure OReads(I: QWord; var R1, R2: Integer);
var Op: TOp;
begin
  R1 := -1; R2 := -1;
  Op := OOpOf(I);
  case Op of
    opMov, opNeg, opBitNot, opNot, opToNum, opToNumeric,
    opAddI, opSubI, opIncI, opBitAndI, opBitOrI, opBitXorI, opShlI, opShrI, opUShrI: R1 := OB_(I);
    opAdd, opSub, opMul, opDiv, opMod, opBitAnd, opBitOr, opBitXor, opShl, opShr, opUShr,
    opEq, opNe, opSEq, opSNe, opLt, opLe, opGt, opGe, opGetElem: begin R1 := OB_(I); R2 := OCU(I); end;
    opJT, opJF, opJNullish, opJNotNullish, opJUndef, opJNotUndef, opJNotArrIdx, opCheckHole: R1 := OA(I);
    opGetProp, opGetLength, opGetMethod: R1 := OB_(I);
    opCall: begin R1 := OA(I); R2 := OA(I) + 2; end;   { (an intrinsic Math call: the callee and its first argument) }
    opJNLt, opJNLe, opJNGt, opJNGe, opJNSEq, opJSEq: begin R1 := OA(I); R2 := OB_(I); end;
  end;
end;

function OWrites(I: QWord): Integer;
begin
  case OOpOf(I) of
    opMov, opLoadK, opLoadI, opLoadUndef, opLoadNull, opLoadTrue, opLoadFalse, opLoadHole,
    opAdd, opSub, opMul, opDiv, opMod, opBitAnd, opBitOr, opBitXor, opShl, opShr, opUShr,
    opAddI, opSubI, opIncI, opBitAndI, opBitOrI, opBitXorI, opShlI, opShrI, opUShrI,
    opNeg, opBitNot, opNot, opToNum, opToNumeric, opTypeof,
    opEq, opNe, opSEq, opSNe, opLt, opLe, opGt, opGe, opGetElem, opGetProp, opGetLength, opGetGlobal,
    opCall, opGetMethod, opGetUpv, opNewObj, opArgCount: Result := OA(I);   { (GetMethod: A + 1 too, its this) }
  else Result := -1;
  end;
end;

{ ---- the region's blocks ---- }

{ the blocks reachable from OEntry: a block ends at a jump, at an exit or before another block's first
  instruction. False when the region is too large }
function OBuildBlocks: Boolean;
var Leader: array of Boolean; Seen: array of Boolean; Work: array of Integer; NW, PC, Op_, T, K, B, J: Integer;
  I: QWord; Op: TOp;
begin
  Result := False;
  SetLength(Leader, OVLen + 1);
  SetLength(Seen, OVLen + 1);
  SetLength(Work, OVLen + 1);
  { the instructions reachable, and the leaders }
  NW := 0;
  Work[NW] := OEntry; Inc(NW);
  Leader[OEntry] := True;
  while NW > 0 do
  begin
    Dec(NW);
    PC := Work[NW];
    while (PC < OVLen) and not Seen[PC] do
    begin
      Seen[PC] := True;
      I := OIns(PC);
      Op := OOpOf(I);
      if OExit[PC] then Break;
      if Op = opJmp then
      begin
        T := PC + 1 + OC(I);
        Leader[T] := True;
        if not Seen[T] then begin Work[NW] := T; Inc(NW); end;
        if PC + 1 < OVLen then Leader[PC + 1] := True;
        Break;
      end;
      if OIsCondJump(Op) then
      begin
        T := PC + 1 + OC(I);
        Leader[T] := True;
        if not Seen[T] then begin Work[NW] := T; Inc(NW); end;
        Leader[PC + 1] := True;
      end;
      Inc(PC);
    end;
  end;
  { the blocks: block 0 the synthetic entry }
  SetLength(OBlockOf, OVLen + 1);
  for PC := 0 to OVLen do OBlockOf[PC] := -1;
  OBCount := 1;
  SetLength(OB, 64);
  OB[0].StartPC := -1; OB[0].EndPC := -1; OB[0].TermPoll := False;
  for PC := 0 to OVLen - 1 do
    if Seen[PC] and (Leader[PC] or (PC = OEntry)) then
    begin
      if OBCount >= OPT_MAX_BLOCKS then Exit;
      if OBCount >= Length(OB) then SetLength(OB, OBCount * 2);
      OB[OBCount].StartPC := PC;
      OB[OBCount].TermPoll := False;
      OBlockOf[PC] := OBCount;
      Inc(OBCount);
    end;
  { each block's end and successors }
  for B := 1 to OBCount - 1 do
  begin
    PC := OB[B].StartPC;
    repeat
      I := OIns(PC);
      Op := OOpOf(I);
      OB[B].EndPC := PC;
      if OExit[PC] then
      begin
        OB[B].Term := otExit;
        OB[B].TermPC := PC;
        Break;
      end;
      if Op = opJmp then
      begin
        OB[B].Term := otJmp;
        OB[B].Succ[0] := OBlockOf[PC + 1 + OC(I)];
        OB[B].NSucc := 1;
        Break;
      end;
      if OIsCondJump(Op) then
      begin
        OB[B].Term := otBr;
        OB[B].Succ[0] := OBlockOf[PC + 1 + OC(I)];
        OB[B].Succ[1] := OBlockOf[PC + 1];
        OB[B].NSucc := 2;
        Break;
      end;
      if (PC + 1 >= OVLen) then begin OFail := True; Exit; end;
      if OBlockOf[PC + 1] >= 0 then
      begin
        OB[B].Term := otJmp;
        OB[B].Succ[0] := OBlockOf[PC + 1];
        OB[B].NSucc := 1;
        Break;
      end;
      Inc(PC);
    until False;
  end;
  OB[0].Term := otJmp;
  OB[0].Succ[0] := OBlockOf[OEntry];
  OB[0].NSucc := 1;
  { predecessors }
  for B := 0 to OBCount - 1 do
    for K := 0 to OB[B].NSucc - 1 do
    begin
      J := OB[B].Succ[K];
      if J < 0 then begin OFail := True; Exit; end;
      Op_ := Length(OB[J].Preds);
      SetLength(OB[J].Preds, Op_ + 1);
      OB[J].Preds[Op_] := B;
    end;
  Result := not OFail;
end;

{ ---- liveness of the bytecode registers ---- }

{ template T's own liveness, its registers from Off (what its baseline code, or the interpreter running it in an
  inlined callee's frame, reads from each PC on): an instruction not known here reads every register; the
  parameters and the registers closures capture are live throughout }
function OTplLiveOf(T: PFuncTemplate; Off: Integer): TQWordArr;
var N, PC, W, R1, R2, NR, WF, WT, K, B: Integer; I: QWord; Op: TOp; Changed, AllIn: Boolean; Cur, HCur, Always, Gen, Kill: array of QWord;
  ERd: array[0..63] of Integer; HT, HA, TryPC, S1, S2: array of Integer; Cov: TOBoolArr; All: array of Boolean;
  procedure SetBit(R: Integer);
  begin
    if R < 0 then Exit;
    Inc(R, Off);
    if (R >= 0) and (R < ORegs) then Gen[B + R shr 6] := Gen[B + R shr 6] or (QWord(1) shl (R and 63));
  end;
  procedure ClrBit(R: Integer);
  begin
    if R < 0 then Exit;
    Inc(R, Off);
    if (R >= 0) and (R < ORegs) then Kill[B + R shr 6] := Kill[B + R shr 6] or (QWord(1) shl (R and 63));
  end;
  procedure OrFrom(P: Integer);
  var J: Integer;
  begin
    if P = Low(Integer) then Exit;
    if (P < 0) or (P > N) then begin for J := 0 to OLiveW - 1 do Cur[J] := not QWord(0); Exit; end;
    for J := 0 to OLiveW - 1 do Cur[J] := Cur[J] or Result[P * OLiveW + J];
  end;
  { into HCur, a handler's target P: what it reads but its exception register E (the throw writes that one) }
  procedure OrHandler(P, E: Integer);
  var J: Integer; M: QWord;
  begin
    if (P < 0) or (P > N) then begin for J := 0 to OLiveW - 1 do HCur[J] := not QWord(0); Exit; end;
    Inc(E, Off);
    for J := 0 to OLiveW - 1 do
    begin
      M := Result[P * OLiveW + J];
      if (E >= 0) and (E < ORegs) and (E shr 6 = J) then M := M and not (QWord(1) shl (E and 63));
      HCur[J] := HCur[J] or M;
    end;
  end;
begin
  N := T^.CodeLen;
  SetLength(Result, (N + 1) * OLiveW);
  FillChar(Result[0], Length(Result) * 8, 0);
  for W := 0 to OLiveW - 1 do Result[N * OLiveW + W] := not QWord(0);
  SetLength(Cur, OLiveW);
  SetLength(HCur, OLiveW);
  SetLength(Always, OLiveW);
  for W := 0 to OLiveW - 1 do Always[W] := 0;
  { (the parameters and captured registers: SetBit into Gen's row 0 of a one-row scratch, copied to Always) }
  SetLength(Gen, OLiveW);
  FillChar(Gen[0], OLiveW * 8, 0);
  B := 0;
  for K := 0 to T^.NumParams do SetBit(K);
  for K := 0 to High(T^.Children) do
    for R1 := 0 to High(T^.Children[K]^.Upvals) do
      if T^.Children[K]^.Upvals[R1].FromParentLocal then SetBit(T^.Children[K]^.Upvals[R1].Index);
  for W := 0 to OLiveW - 1 do Always[W] := Gen[W];
  { the handlers' targets (each opTry's): what they read is live wherever the code may throw to them (the PCs its
    try covers) }
  HT := nil;
  HA := nil;
  TryPC := nil;
  if not T^.NoHandlers then
    for PC := 0 to N - 1 do
      if OOpOf(T^.Code[PC]) = opTry then
      begin
        SetLength(HT, Length(HT) + 1);
        HT[High(HT)] := PC + 1 + OC(T^.Code[PC]);
        SetLength(HA, Length(HA) + 1);
        HA[High(HA)] := OA(T^.Code[PC]);
        SetLength(TryPC, Length(TryPC) + 1);
        TryPC[High(TryPC)] := PC;
      end;
  if Length(TryPC) > 0 then Cov := GCTryCover(T, TryPC) else Cov := nil;
  OTplLiveTryPC := TryPC;
  OTplLiveCov := Cov;
  { each instruction once: what it reads (Gen) and writes (Kill), or every register (All), and where it goes on
    (S1, S2; Low(Integer) nowhere) }
  SetLength(Gen, N * OLiveW + 1);
  SetLength(Kill, N * OLiveW + 1);
  FillChar(Gen[0], Length(Gen) * 8, 0);
  FillChar(Kill[0], Length(Kill) * 8, 0);
  SetLength(All, N + 1);
  SetLength(S1, N + 1);
  SetLength(S2, N + 1);
  for PC := 0 to N - 1 do
  begin
    I := T^.Code[PC];
    Op := OOpOf(I);
    B := PC * OLiveW;
    All[PC] := False;
    S1[PC] := Low(Integer); S2[PC] := Low(Integer);
    case Op of
      opRet, opRetUndef, opThrow, opThrowConst: ;
      opJmp: S1[PC] := PC + 1 + OC(I);
    else
      begin
        S1[PC] := PC + 1;
        if OIsCondJump(Op) or (Op = opIterNext) then S2[PC] := PC + 1 + OC(I);
      end;
    end;
    case Op of
      opRet, opThrow: SetBit(OA(I));
      opRetUndef, opThrowConst, opJmp, opNop: ;
      { a handler pushed or popped (what a throw reads is the handlers' targets', HT); an iterator closed (C = 1:
        B its completion) }
      opTry, opEndTry: ;
      { an iterator record from B: the iterator in A, its next method in A + 1 }
      opGetIter: begin ClrBit(OA(I)); ClrBit(OA(I) + 1); SetBit(OB_(I)); end;
      opIterClose: SetBit(OA(I));
      opIterCloseThrow: begin SetBit(OA(I)); SetBit(OB_(I)); end;
      opCheckHole, opIterCheckObj: SetBit(OA(I));
      { the result of a step in A, from the iterator record in B and B + 1 }
      opIterCallNext: begin ClrBit(OA(I)); SetBit(OB_(I)); SetBit(OB_(I) + 1); end;
      { (A the resumption's value, written when it resumes) }
      opYield: begin ClrBit(OA(I)); SetBit(OB_(I)); end;
    else
      if OIsCondJump(Op) then
      begin
        OReads(I, R1, R2);
        SetBit(R1); SetBit(R2);
      end
      else if OEmbedSets(I, ERd, NR, WF, WT) then
      begin
        if WF >= 0 then for K := WF to WT do ClrBit(K);
        for K := 0 to NR - 1 do SetBit(ERd[K]);
      end
      else All[PC] := True;
    end;
  end;
  repeat
    Changed := False;
    for PC := N - 1 downto 0 do
    begin
      for W := 0 to OLiveW - 1 do begin Cur[W] := 0; HCur[W] := 0; end;
      { live out }
      OrFrom(S1[PC]);
      OrFrom(S2[PC]);
      { a throw reaches a handler before the instruction's writes: what the handlers read is live before it even
        when it writes that register itself }
      for K := 0 to High(HT) do if Cov[K * (N + 1) + PC] then OrHandler(HT[K], HA[K]);
      { live in }
      AllIn := All[PC];
      B := PC * OLiveW;
      for W := 0 to OLiveW - 1 do
      begin
        if AllIn then Cur[W] := not QWord(0)
        else Cur[W] := (Cur[W] and not Kill[B + W]) or Gen[B + W];
        Cur[W] := Cur[W] or HCur[W] or Always[W];
        if Result[B + W] <> Cur[W] then
        begin
          Result[B + W] := Cur[W];
          Changed := True;
        end;
      end;
    end;
  until not Changed;
end;

{ the registers JitYieldFast saves at T's opYield at PC (bit R: register R): those its code reads after the
  resumption. That is all a frame's suspension must keep only when nothing else reads the frame: no register
  captured (an open upvalue, an arguments object) and no handler (a throw() or return() resumed into a catch or
  finally); every bit otherwise }
function JitYieldLive(T: PFuncTemplate; PC: Integer): QWord;
begin
  if not T^.NoCaptures or not T^.NoHandlers or (T^.MaxRegs > 64) then Exit(not QWord(0));
  Result := JitTplLive(T, PC + 1);
end;

{ the registers of T (at most 64) its code may read from PC on (bit R: register R; OTplLiveOf's, its handlers' and
  captures' reads included), computed once per compile }
function JitTplLive(T: PFuncTemplate; PC: Integer): QWord;
var SRegs, SW: Integer;
begin
  if T^.MaxRegs > 64 then Exit(not QWord(0));
  if JitYieldLiveT <> T then
  begin
    { OTplLiveOf reads the optimizing tier's ORegs and OLiveW: set for T, then as they were }
    SRegs := ORegs;
    SW := OLiveW;
    ORegs := T^.MaxRegs;
    OLiveW := 1;
    JitYieldLiveOf := OTplLiveOf(T, 0);
    ORegs := SRegs;
    OLiveW := SW;
    JitYieldLiveT := T;
  end;
  Result := JitYieldLiveOf[PC];
end;

{ the template's own liveness (OTplLive) }
procedure OComputeTplLive;
var PC, W, Tg, H, K: Integer; TryPC: array of Integer; Cov: TOBoolArr;
begin
  OTplLive := OTplLiveOf(OT, 0);
  SetLength(OHandlerLive, OLiveW);
  for W := 0 to OLiveW - 1 do OHandlerLive[W] := 0;
  SetLength(OInTry, OT^.CodeLen + 1);
  for PC := 0 to OT^.CodeLen do OInTry[PC] := False;
  if not OT^.NoHandlers then
  begin
    { (the coverage OTplLiveOf just found for OT) }
    TryPC := OTplLiveTryPC;
    Cov := OTplLiveCov;
    for H := 0 to High(TryPC) do
      for K := 0 to OT^.CodeLen - 1 do
        if Cov[H * (OT^.CodeLen + 1) + K] then OInTry[K] := True;
  end;
  if not OT^.NoHandlers then
    for PC := 0 to OT^.CodeLen - 1 do
      if OOpOf(OT^.Code[PC]) = opTry then
      begin
        Tg := PC + 1 + OC(OT^.Code[PC]);
        if (Tg < 0) or (Tg > OT^.CodeLen) then
          for W := 0 to OLiveW - 1 do OHandlerLive[W] := not QWord(0)
        else
        begin
          { (its exception register the throw writes) }
          H := OA(OT^.Code[PC]);
          for W := 0 to OLiveW - 1 do
            if H shr 6 = W then
              OHandlerLive[W] := OHandlerLive[W] or (OTplLive[Tg * OLiveW + W] and not (QWord(1) shl (H and 63)))
            else OHandlerLive[W] := OHandlerLive[W] or OTplLive[Tg * OLiveW + W];
        end;
      end;
end;

procedure OComputeLiveness;
var Changed, Same: Boolean; B, PC, K, W, R1, R2, Wr, S, NR, WF, WT: Integer; Cur: array of QWord; I: QWord;
  ERd: array[0..63] of Integer; SiteLive: array of TQWordArr;
  { each block's live out its instructions were last walked with (BWalked: walked once): a block whose live out
    has not changed since gives the same live sets again, so a later pass skips it }
  BOut: array of QWord; BWalked: array of Boolean;
  procedure SetBit(R: Integer); begin if R >= 0 then Cur[R shr 6] := Cur[R shr 6] or (QWord(1) shl (R and 63)); end;
  procedure ClrBit(R: Integer); begin if R >= 0 then Cur[R shr 6] := Cur[R shr 6] and not (QWord(1) shl (R and 63)); end;
  { an exit from an inlined callee at PC: what the interpreter reads, running its frames from there (each one's
    template's liveness at its PC, and its closure, which XOptInlDeopt reads) and then the template's baseline code
    after the outermost call (a field initializer's caller: its constructor from PC 0); False when not known }
  function InlExit(PC: Integer): Boolean;
  var S, P, TP, W: Integer;
  begin
    Result := False;
    S := OVFrame[PC];
    TP := OVPC[PC];
    for W := 0 to OLiveW - 1 do Cur[W] := 0;
    while True do
    begin
      if (TP < 0) or (TP > OSites[S].Tc^.CodeLen) then Exit;
      for W := 0 to OLiveW - 1 do Cur[W] := Cur[W] or SiteLive[S][TP * OLiveW + W];
      SetBit(OSites[S].A);
      P := OSites[S].Parent;
      if P < 0 then Break;
      TP := OSites[S].Q + 1;
      S := P;
    end;
    TP := OSites[S].K + 1;
    if TP >= OT^.CodeLen then Exit;
    for W := 0 to OLiveW - 1 do Cur[W] := Cur[W] or OTplLive[TP * OLiveW + W];
    Result := True;
  end;
begin
  OLiveW := (ORegs + 63) shr 6;
  if OLiveW = 0 then OLiveW := 1;
  SetLength(OLive, (OVLen + 1) * OLiveW);
  FillChar(OLive[0], Length(OLive) * 8, 0);
  OComputeTplLive;
  SetLength(OInlTry, OVLen + 1);
  for PC := 0 to OVLen do
  begin
    OInlTry[PC] := False;
    if OT^.NoHandlers or (PC <= OT^.CodeLen) or (PC >= OVLen) then Continue;
    if OVFrame[PC] < 0 then K := OVPC[PC] else K := OSites[OVFrame[PC]].K;
    OInlTry[PC] := (K < 0) or (K >= OT^.CodeLen) or OInTry[K];
  end;
  SetLength(SiteLive, OSiteCount);
  for S := 0 to OSiteCount - 1 do SiteLive[S] := OTplLiveOf(OSites[S].Tc, OSites[S].A + 1);
  SetLength(Cur, OLiveW);
  SetLength(OExitLive, OVLen * OLiveW);
  for PC := OT^.CodeLen + 1 to OVLen - 1 do
  begin
    if OVFrame[PC] < 0 then
      for W := 0 to OLiveW - 1 do Cur[W] := OTplLive[OVPC[PC] * OLiveW + W]
    else if not InlExit(PC) then
      for W := 0 to OLiveW - 1 do Cur[W] := not QWord(0);
    for W := 0 to OLiveW - 1 do OExitLive[PC * OLiveW + W] := Cur[W];
  end;
  SetLength(BOut, OBCount * OLiveW);
  SetLength(BWalked, OBCount);
  for B := 0 to OBCount - 1 do BWalked[B] := False;
  repeat
    Changed := False;
    for B := OBCount - 1 downto 1 do
    begin
      { live out: the successors' live in }
      for W := 0 to OLiveW - 1 do Cur[W] := 0;
      if OB[B].Term = otExit then
      begin
        { the baseline goes on from the exit: a return reads its value only, the template's own code what it
          reads from there (OTplLive), an inlined call's what OExitLive says }
        I := OIns(OB[B].TermPC);
        if OOpOf(I) = opRetUndef then
        else if OOpOf(I) = opRet then SetBit(OA(I))
        else if OB[B].TermPC < OT^.CodeLen then
          for W := 0 to OLiveW - 1 do Cur[W] := OTplLive[OB[B].TermPC * OLiveW + W]
        else if (OB[B].TermPC > OT^.CodeLen) and (OB[B].TermPC < OVLen) then
          for W := 0 to OLiveW - 1 do Cur[W] := OExitLive[OB[B].TermPC * OLiveW + W]
        else for W := 0 to OLiveW - 1 do Cur[W] := not QWord(0);
      end
      else
        for K := 0 to OB[B].NSucc - 1 do
        begin
          S := OB[B].Succ[K];
          for W := 0 to OLiveW - 1 do Cur[W] := Cur[W] or OLive[OB[S].StartPC * OLiveW + W];
        end;
      Same := BWalked[B];
      for W := 0 to OLiveW - 1 do
        if BOut[B * OLiveW + W] <> Cur[W] then begin BOut[B * OLiveW + W] := Cur[W]; Same := False; end;
      if Same then Continue;
      BWalked[B] := True;
      for PC := OB[B].EndPC downto OB[B].StartPC do
      begin
        I := OIns(PC);
        if not ((PC = OB[B].EndPC) and (OB[B].Term = otExit)) then
          if OEmbed[PC] then
          begin
            OEmbedSets(I, ERd, NR, WF, WT);
            if WF >= 0 then for K := WF to WT do ClrBit(K);
            for K := 0 to NR - 1 do SetBit(ERd[K]);
          end
          else if OVRole[PC] = 1 then
          begin
            { an inlined call's guard: the call's operands (the baseline's call, a failed guard, reads them) }
            for K := OA(I) to OA(I) + 1 + OB_(I) do if (K <> OA(I) + 1) or (OOpOf(I) <> opNew) then SetBit(K);
          end
          else
          begin
            Wr := OWrites(I);
            ClrBit(Wr);
            OReads(I, R1, R2);
            SetBit(R1); SetBit(R2);
            if OOpOf(I) = opSetElem then begin SetBit(OA(I)); SetBit(OB_(I)); SetBit(OCU(I)); end;
            if OOpOf(I) in [opSetProp, opDefProp, opDefField] then begin SetBit(OA(I)); SetBit(OB_(I)); end;
            if OOpOf(I) = opGetMethod then begin ClrBit(OA(I) + 1); SetBit(OB_(I)); end;
            { an intrinsic call's this and arguments: the baseline's call (a failed guard) reads them }
            if OOpOf(I) = opCall then for K := OA(I) + 1 to OA(I) + 1 + OB_(I) do SetBit(K);
          end;
        for W := 0 to OLiveW - 1 do
          if OLive[PC * OLiveW + W] <> Cur[W] then
          begin
            OLive[PC * OLiveW + W] := Cur[W];
            Changed := True;
          end;
      end;
    end;
  until not Changed;
end;

{ ---- kinds: a fixpoint over the region; an instruction whose operands it cannot take becomes an exit ---- }

function OConstKind(V: TValue): Integer;
begin
  if IsInt(V) then Result := vkInt
  else if V < DOUBLE_LIMIT then Result := vkDbl
  else if (V = VTrue) or (V = VFalse) then Result := vkBool
  else Result := vkTag;
end;

function OSpecValue(Fr: PFrame; K, R, Depth: Integer): TValue; forward;
function OTruthyPtr(K, R: Integer): Boolean; forward;
function ODblRead(K, R: Integer): Boolean; forward;

{ the kind a tagged value read as a number at PC is speculated to have from its guards' feedback alone }
function OSpec(PC: Integer): Integer;
begin
  if (OFb(PC) and ofbUnboxNo) <> 0 then Result := vkNone
  else if (OFb(PC) and ofbUnboxDbl) <> 0 then Result := vkDbl
  else Result := vkInt;
end;

{ the baseline took the double path of the add, subtract, multiply or number compare at PC (OPT_FB_DOUBLE: the same
  bit is ofbElem at property and element instructions) }
function OSawDbl(PC: Integer): Boolean;
begin
  Result := ((OFb(PC) and OPT_FB_DOUBLE) <> 0) and (OOpOf(OIns(PC)) in [opAdd, opSub, opMul, opAddI, opSubI, opIncI,
    opJNLt, opJNLe, opJNGt, opJNGe, opLt, opLe, opGt, opGe]);
end;

{ the kind tagged register R read as a number at PC is speculated to have (vkNone: no speculation): what its
  guards there recorded or the baseline saw (OSawDbl), else a double when it holds one now, else an int }
function OSpecR(PC, R: Integer): Integer;
var V: TValue;
begin
  if (OFb(PC) and ofbUnboxNo) <> 0 then Result := vkNone
  else if ((OFb(PC) and ofbUnboxDbl) <> 0) or OSawDbl(PC) then Result := vkDbl
  else
  begin
    Result := vkInt;
    if (OSpecFr <> nil) and (R >= 0) and (R < ORegs) then
    begin
      { (asked again on each pass over the region: kept per instruction, for its first two registers) }
      if PC * 2 + 1 < Length(OSpecMemo) then
      begin
        if OSpecMemo[PC * 2].R = R then Exit(OSpecMemo[PC * 2].K);
        if OSpecMemo[PC * 2 + 1].R = R then Exit(OSpecMemo[PC * 2 + 1].K);
      end;
      V := OSpecValue(OSpecFr, PC, R, 0);
      { a double now, or a property read off shapes whose number properties have held doubles }
      if (not IsInt(V) and (V < DOUBLE_LIMIT)) or ODblRead(PC, R) then Result := vkDbl;
      if PC * 2 + 1 < Length(OSpecMemo) then
        if OSpecMemo[PC * 2].R < 0 then begin OSpecMemo[PC * 2].R := R; OSpecMemo[PC * 2].K := Result; end
        else if OSpecMemo[PC * 2 + 1].R < 0 then begin OSpecMemo[PC * 2 + 1].R := R; OSpecMemo[PC * 2 + 1].K := Result; end;
    end;
  end;
end;

{ the instructions that read their operands as numbers (a tagged operand speculated, then unboxed) }
function ONumConsumer(Op: TOp): Boolean;
begin
  Result := Op in [opAdd, opSub, opMul, opDiv, opMod, opBitAnd, opBitOr, opBitXor, opShl, opShr, opUShr, opAddI, opSubI,
    opIncI, opBitAndI, opBitOrI, opBitXorI, opShlI, opShrI, opUShrI, opNeg, opBitNot, opToNum, opToNumeric, opLt,
    opLe, opGt, opGe, opJNLt, opJNLe, opJNGt, opJNGe];
end;

{ the kind instruction I gives its register from its operands' kinds K (vkNone: the tier does not take it) }
function OResultKind(PC: Integer; I: QWord; const K: array of Byte): Integer;
var Op: TOp; KB, KC: Integer; Ovf: Boolean;
begin
  Op := OOpOf(I);
  Ovf := (OFb(PC) and 1) <> 0;
  KB := vkNone; KC := vkNone;
  case Op of
    opMov, opNeg, opBitNot, opNot, opToNum, opToNumeric, opAddI, opSubI, opIncI, opBitAndI, opBitOrI, opBitXorI,
    opShlI, opShrI, opUShrI: KB := K[OB_(I)];
    opAdd, opSub, opMul, opDiv, opMod, opBitAnd, opBitOr, opBitXor, opShl, opShr, opUShr, opEq, opNe, opSEq, opSNe,
    opLt, opLe, opGt, opGe: begin KB := K[OB_(I)]; KC := K[OCU(I)]; end;
  end;
  if ONumConsumer(Op) then
  begin
    if KB = vkTag then KB := OSpecR(PC, OB_(I));
    if KC = vkTag then KC := OSpecR(PC, OCU(I));
    if (KB = vkNone) and not (Op in [opMov]) and (Op <> opNop) and (Op in [opAdd, opSub, opMul, opDiv, opMod,
      opBitAnd, opBitOr, opBitXor, opShl, opShr, opUShr, opAddI, opSubI, opIncI, opBitAndI, opBitOrI, opBitXorI,
      opShlI, opShrI, opUShrI, opNeg, opBitNot, opToNum, opToNumeric, opLt, opLe, opGt, opGe]) then Exit(vkNone);
  end;
  case Op of
    opNop: Result := vkNone;
    opMov: if KB = vkNone then Result := vkTag else Result := KB;
    opLoadI: Result := vkInt;
    opLoadK: Result := OConstKind(OVTpl[PC]^.Consts[OCU(I)]);
    opLoadUndef, opLoadNull, opLoadHole: Result := vkTag;
    opLoadTrue, opLoadFalse: Result := vkBool;
    opTypeof: if OTypeofAtom[PC] <> 0 then Result := vkTag else Result := vkNone;
    opAdd, opSub, opMul:
      if (KB = vkInt) and (KC = vkInt) and not Ovf then Result := vkInt
      else if OIsNum(KB) and OIsNum(KC) then Result := vkDbl
      else Result := vkNone;
    opDiv: if OIsNum(KB) and OIsNum(KC) then Result := vkDbl else Result := vkNone;
    { (a remainder that was once NaN or -0: a double, onModID) }
    opMod:
      if (KB = vkInt) and (KC = vkInt) then
        if Ovf then Result := vkDbl else Result := vkInt
      else Result := vkNone;
    opAddI, opSubI, opIncI:
      if (KB = vkInt) and not Ovf then Result := vkInt
      else if OIsNum(KB) then Result := vkDbl
      else Result := vkNone;
    opBitAnd, opBitOr, opBitXor, opShl, opShr:
      if OIsNum(KB) and OIsNum(KC) then Result := vkInt else Result := vkNone;
    opUShr: if OIsNum(KB) and OIsNum(KC) and not Ovf then Result := vkInt else Result := vkNone;
    opBitAndI, opBitOrI, opBitXorI, opShlI, opShrI, opBitNot:
      if OIsNum(KB) then Result := vkInt else Result := vkNone;
    opUShrI: if OIsNum(KB) and not Ovf then Result := vkInt else Result := vkNone;
    opNeg:
      if (KB = vkInt) and not Ovf then Result := vkInt
      else if OIsNum(KB) then Result := vkDbl
      else Result := vkNone;
    opNot: if OIsNum(KB) or (KB = vkBool) then Result := vkBool else Result := vkNone;
    opToNum, opToNumeric: if OIsNum(KB) then Result := KB else Result := vkNone;
    opLt, opLe, opGt, opGe: if OIsNum(KB) and OIsNum(KC) then Result := vkBool else Result := vkNone;
    opSEq, opSNe, opEq, opNe:
      if (OIsNum(KB) and OIsNum(KC)) or ((KB = vkBool) and (KC = vkBool)) then Result := vkBool
      else Result := vkNone;
    opGetElem:
      begin
        { a speculated receiver and an int index (a tagged one unboxed as an int): a double or a boolean is a
          property key, not an index }
        KC := K[OCU(I)];
        if KC = vkTag then KC := OSpecR(PC, OCU(I));
        if (KC <> vkInt) or (K[OB_(I)] <> vkTag) then Exit(vkNone);
        case OElemSpec[PC] of
          taInt8, taUint8, taUint8C, taInt16, taUint16, taInt32: Result := vkInt;
          taUint32: if Ovf then Result := vkNone else Result := vkInt;
          taFloat32, taFloat64: Result := vkDbl;
          ELEM_ARRAY: Result := vkTag;
        else Result := vkNone;
        end;
      end;
    opGetProp: if (K[OB_(I)] = vkTag) and (OPropSlot[PC] >= 0) then Result := OPropVK[PC] else Result := vkNone;
    opGetMethod: if (K[OB_(I)] = vkTag) and (OPropSlot[PC] >= 0) then Result := vkTag else Result := vkNone;
    opGetLength: if (K[OB_(I)] = vkTag) and (OPropSlot[PC] > 0) then Result := vkInt else Result := vkNone;
    opGetGlobal: if OPropSlot[PC] >= 0 then Result := vkTag else Result := vkNone;
    opGetUpv: Result := vkTag;
    opNewObj: if OAllocCap[PC] > 0 then Result := vkTag else Result := vkNone;
  else Result := vkNone;
  end;
end;

{ whether the region takes SetElem I with operand kinds K: a speculated receiver, an int index, and for a typed
  array a number to store }
function OSetElemOk(PC: Integer; I: QWord; const K: array of Byte): Boolean;
var KB, KC: Integer;
begin
  KB := K[OB_(I)];
  if KB = vkTag then KB := OSpecR(PC, OB_(I));
  if (KB <> vkInt) or (K[OA(I)] <> vkTag) then Exit(False);
  KC := K[OCU(I)];
  case OElemSpec[PC] of
    taInt8, taUint8, taInt16, taUint16, taInt32, taUint32, taFloat32, taFloat64:
      begin
        if KC = vkTag then KC := OSpecR(PC, OCU(I));
        Result := OIsNum(KC);
      end;
    ELEM_ARRAY: Result := KC <> vkNone;
  else Result := False;
  end;
end;

{ whether the tier takes the jump instruction I with operand kinds K }
function OJumpOk(PC: Integer; I: QWord; const K: array of Byte): Boolean;
var KA, KB: Integer;
begin
  KA := K[OA(I)];
  case OOpOf(I) of
    opJmp: Result := True;
    opJT, opJF: Result := (KA <> vkNone) and ((KA <> vkTag) or ((OFb(PC) and ofbTagCmp) = 0));
    opJNullish, opJNotNullish, opJUndef, opJNotUndef: Result := KA <> vkNone;
    opJNLt, opJNLe, opJNGt, opJNGe:
      begin
        KB := K[OB_(I)];
        if KA = vkTag then KA := OSpecR(PC, OA(I));
        if KB = vkTag then KB := OSpecR(PC, OB_(I));
        Result := OIsNum(KA) and OIsNum(KB);
      end;
    opJNSEq, opJSEq:
      begin
        KB := K[OB_(I)];
        if (KA = vkTag) or (KB = vkTag) then Result := (OFb(PC) and ofbTagCmp) = 0
        else Result := (OIsNum(KA) and OIsNum(KB)) or ((KA = vkBool) and (KB = vkBool));
      end;
  else Result := False;
  end;
end;

function OMk(Op: TOp; A, B: Integer; C: Int64): QWord; forward;

{ the atom typeof gives a value of kind K (VHole: not known) }
function OTypeofOfKind(K: Byte): TValue;
begin
  case K of
    vkInt, vkDbl: Result := TypeofValue(MkInt(0));
    vkBool: Result := TypeofValue(VTrue);
  else Result := VHole;
  end;
end;

{ the index of a string constant of T equal to V, -1 none }
function OStrConstIndex(T: PFuncTemplate; V: TValue): Integer;
var J: Integer;
begin
  for J := 0 to High(T^.Consts) do
    if IsString(T^.Consts[J]) and SEqFast(T^.Consts[J], V) then Exit(J);
  Result := -1;
end;

{ the kinds at each block's start; False when it found an instruction to make an exit (the blocks then change).
  Next to the kinds it follows string constants (opLoadK's, typeof's of a number or a boolean, moved) and folds
  what they decide: typeof of a known kind becomes opLoadK of its atom (when the template has that string), a
  comparison of two known strings opLoadTrue or opLoadFalse, and a strict-equality jump on them opJmp or opNop
  (False then: the blocks change). switch (typeof x) on a number keeps only its case. It folds only in a second
  pass over the blocks, once the kinds and constants have stopped changing: before that, a join has seen only some
  of its ways in, and a register one of them makes a number or a string constant may hold anything on another. A
  strict-equality jump on two known strings passes its block's state only the way it goes, in both passes (decided
  again whenever its block is: a way that a constant ruled out stays unreached only while that constant holds) }
function OInferKinds(const EntryKinds: array of Byte): Boolean;
var Work: array of Integer; InWork: array of Boolean; NW, B, PC, S, K, R, RK, NR, WF, WT: Integer; Cur: array of Byte;
  I: QWord; Op: TOp; Changed: Boolean; ERd: array[0..63] of Integer;
  InConst: array of array of TValue; CVis: array of Boolean; CurC: array of TValue; Folded, Eq, Fold: Boolean;
  TV: TValue; Pass, Only: Integer; AnyC: Boolean; Unboxed: Integer;

  { instruction PC (I) the tier cannot take: the baseline's code for it, embedded, or else an exit. In the first
    pass an embedded one goes on (True) as the next run would: its writes tagged, the index it unboxed tagged again
    (no kind falls, so the kinds settle as they would from the start); in the second its folds may rest on kinds
    that rise, so the inference runs again }
  function EmbedOn: Boolean;
  var Q: Integer;
  begin
    Result := False;
    if not OEmbeddable(PC) then begin OExit[PC] := True; Exit; end;
    OEmbed[PC] := True;
    if Fold then Exit;
    if Unboxed >= 0 then Cur[Unboxed] := vkTag;
    OEmbedSets(I, ERd, NR, WF, WT);
    if WF >= 0 then
      for Q := WF to WT do
      begin
        Cur[Q] := vkTag;
        CurC[Q] := VHole;
      end;
    if OptLog then WriteLn(ErrOutput, 'embed on ', PC, ' op ', Op);
    Result := True;
  end;

begin
  Result := True;
  Folded := False;
  { whether a string constant can reach a register at all (a string loaded, or a typeof): without one every
    register's constant stays a hole, and tracking them is skipped }
  AnyC := False;
  for PC := 0 to OVLen - 1 do
  begin
    Op := OOpOf(OIns(PC));
    if (Op in [opTypeof, opLoadTrue, opLoadFalse]) or ((Op = opLoadK) and IsString(OVTpl[PC]^.Consts[OCU(OIns(PC))])) then
    begin
      AnyC := True;
      Break;
    end;
  end;
  SetLength(InConst, OBCount);
  SetLength(CVis, OBCount);
  SetLength(CurC, ORegs);
  for R := 0 to ORegs - 1 do CurC[R] := VHole;
  SetLength(InConst[0], ORegs);
  for R := 0 to ORegs - 1 do InConst[0][R] := VHole;
  CVis[0] := True;
  for B := 0 to OBCount - 1 do
  begin
    SetLength(OB[B].InKinds, ORegs);
    FillChar(OB[B].InKinds[0], ORegs, vkNone);
  end;
  SetLength(Cur, ORegs);
  SetLength(Work, OBCount * 4 + 16);
  SetLength(InWork, OBCount);
  for R := 0 to ORegs - 1 do OB[0].InKinds[R] := EntryKinds[R];
  NW := 0;
  Work[NW] := 0; Inc(NW); InWork[0] := True;
  for Pass := 0 to 1 do
  begin
    Fold := Pass = 1;
    if Fold then
      { each block reached, once more with the final kinds and constants }
      for B := OBCount - 1 downto 0 do
        if CVis[B] then begin Work[NW] := B; Inc(NW); InWork[B] := True; end;
    while NW > 0 do
    begin
      Dec(NW);
      B := Work[NW];
      InWork[B] := False;
      Move(OB[B].InKinds[0], Cur[0], ORegs);
      if AnyC then for R := 0 to ORegs - 1 do CurC[R] := InConst[B][R];
      Only := -1;
      if B > 0 then
        for PC := OB[B].StartPC to OB[B].EndPC do
        begin
          I := OIns(PC);
          Op := OOpOf(I);
          Unboxed := -1;
          if OExit[PC] then Break;
          { the string constants: folds, then what the instruction writes }
          if Fold and (Op = opTypeof) then
          begin
            TV := OTypeofOfKind(Cur[OB_(I)]);
            if TV <> VHole then
            begin
              K := OStrConstIndex(OVTpl[PC], TV);
              if K >= 0 then
              begin
                OVCode[PC] := OMk(opLoadK, OA(I), 0, K);
                OEmbed[PC] := False;
                I := OIns(PC); Op := opLoadK;
              end
              else if not OCaptured[OA(I)] then
              begin
                { no such string in the template (an inlined callee's typeof of its caller's number): the atom
                  itself, which never moves. Not into a captured register, which only the baseline's code writes
                  (the instruction stays embedded; folded, each pass would embed it again) }
                OTypeofAtom[PC] := TV;
                OEmbed[PC] := False;
              end;
            end;
          end;
          if Fold and (Op in [opSEq, opSNe, opEq, opNe]) and IsString(CurC[OB_(I)]) and IsString(CurC[OCU(I)]) then
          begin
            Eq := SEqFast(CurC[OB_(I)], CurC[OCU(I)]);
            if Eq = (Op in [opSEq, opEq]) then OVCode[PC] := OMk(opLoadTrue, OA(I), 0, 0)
            else OVCode[PC] := OMk(opLoadFalse, OA(I), 0, 0);
            OEmbed[PC] := False;
            I := OIns(PC); Op := OOpOf(I);
          end;
          if (Op in [opJSEq, opJNSEq]) and IsString(CurC[OA(I)]) and IsString(CurC[OB_(I)]) then
          begin
            Eq := SEqFast(CurC[OA(I)], CurC[OB_(I)]);
            { Succ[0] the jump's target, Succ[1] the next instruction's block }
            if Eq = (Op = opJSEq) then Only := OB[B].Succ[0] else Only := OB[B].Succ[1];
            if Fold then
            begin
              if Eq = (Op = opJSEq) then OVCode[PC] := OMk(opJmp, 0, 0, OC(I)) else OVCode[PC] := OMk(opNop, 0, 0, 0);
              Folded := True;
              Break;
            end;
          end;
          if (Op in [opJT, opJF]) and ((CurC[OA(I)] = VTrue) or (CurC[OA(I)] = VFalse)) then
          begin
            { a jump on a known boolean (a folded comparison's, a constant an inlined callee returned) }
            Eq := (CurC[OA(I)] = VTrue) = (Op = opJT);
            if Eq then Only := OB[B].Succ[0] else Only := OB[B].Succ[1];
            if Fold then
            begin
              if Eq then OVCode[PC] := OMk(opJmp, 0, 0, OC(I)) else OVCode[PC] := OMk(opNop, 0, 0, 0);
              Folded := True;
              Break;
            end;
          end;
          if OEmbed[PC] then
          begin
            OEmbedSets(I, ERd, NR, WF, WT);
            if WF >= 0 then for R := WF to WT do CurC[R] := VHole;
          end;
          R := OWrites(I);
          if R >= 0 then CurC[R] := VHole;
          if Op = opGetMethod then CurC[OA(I) + 1] := VHole;
          if AnyC and (Op in [opCall, opNew]) then for R := OA(I) to ORegs - 1 do CurC[R] := VHole;
          case Op of
            opLoadK: if IsString(OVTpl[PC]^.Consts[OCU(I)]) then CurC[OA(I)] := OVTpl[PC]^.Consts[OCU(I)];
            opMov: CurC[OA(I)] := CurC[OB_(I)];
            opTypeof: CurC[OA(I)] := OTypeofOfKind(Cur[OB_(I)]);
            opLoadTrue: CurC[OA(I)] := VTrue;
            opLoadFalse: CurC[OA(I)] := VFalse;
          end;
          for K := 0 to High(OCapList) do CurC[OCapList[K]] := VHole;
          if (Op = opJmp) or OIsCondJump(Op) then
          begin
            if not OJumpOk(PC, I, Cur) then begin OExit[PC] := True; Result := False; end
            else if Op in [opJNLt, opJNLe, opJNGt, opJNGe] then
            begin
              { the tagged operands unboxed }
              if Cur[OA(I)] = vkTag then Cur[OA(I)] := OSpecR(PC, OA(I));
              if Cur[OB_(I)] = vkTag then Cur[OB_(I)] := OSpecR(PC, OB_(I));
              for K := 0 to High(OCapList) do Cur[OCapList[K]] := vkTag;
            end;
            Break;
          end;
          if Op = opNop then Continue;
          if (OVRole[PC] = 1) and OSites[OVSite[PC]].IsFI then Continue;
          if OVRole[PC] = 1 then
          begin
            { an inlined call's guard: a function in the callee register }
            if Cur[OA(I)] <> vkTag then
            begin
              if OptLog then WriteLn(ErrOutput, 'ban guard ', PC, ' kind ', Cur[OA(I)]);
              OInlBan[OSites[OVSite[PC]].K] := True;
              OInlBanned := True;
              Result := False;
              Break;
            end;
            { a constructor's: its new object (this) }
            if OSites[OVSite[PC]].IsNew then Cur[OA(I) + 1] := vkTag;
            if OSites[OVSite[PC]].FiSite >= 0 then Cur[OSites[OSites[OVSite[PC]].FiSite].A] := vkTag;
            Continue;
          end;
          if OEmbed[PC] then
          begin
            OEmbedSets(I, ERd, NR, WF, WT);
            if WF >= 0 then for R := WF to WT do Cur[R] := vkTag;
            Continue;
          end;
          if Op = opSetElem then
          begin
            if not OSetElemOk(PC, I, Cur) then
            begin
              if EmbedOn then Continue;
              Result := False;
              Break;
            end;
            { the tagged index (and a typed array's tagged value) unboxed }
            if Cur[OB_(I)] = vkTag then Cur[OB_(I)] := OSpecR(PC, OB_(I));
            if (OElemSpec[PC] <> ELEM_ARRAY) and (Cur[OCU(I)] = vkTag) then Cur[OCU(I)] := OSpecR(PC, OCU(I));
            for K := 0 to High(OCapList) do Cur[OCapList[K]] := vkTag;
            Continue;
          end;
          if (Op = opCall) and (ODVSpec[PC] <> 0) then
          begin
            { a DataView getFloat64 / setFloat64 (not embedded): a function in the callee register, this and
              littleEndian tagged, an int index, (set) a number value }
            RK := Cur[OA(I) + 2];
            if RK = vkTag then RK := OSpecR(PC, OA(I) + 2);
            NR := vkDbl;
            if ODVSpec[PC] = 2 then
            begin
              NR := Cur[OA(I) + 3];
              if NR = vkTag then NR := OSpecR(PC, OA(I) + 3);
            end;
            if (RK <> vkInt) or not OIsNum(NR) or (Cur[OA(I)] <> vkTag) or OCaptured[OA(I)] or
               (Cur[OA(I) + 1] <> vkTag) or (Cur[OA(I) + 1 + OB_(I)] <> vkTag) then
            begin
              ODVSpec[PC] := 0;
              if EmbedOn then Continue;
              Result := False;
              Break;
            end;
            Cur[OA(I) + 2] := vkInt;
            if (ODVSpec[PC] = 2) and (Cur[OA(I) + 3] = vkTag) then Cur[OA(I) + 3] := NR;
            if ODVSpec[PC] = 1 then Cur[OA(I)] := vkDbl else Cur[OA(I)] := vkTag;
            for K := 0 to High(OCapList) do Cur[OCapList[K]] := vkTag;
            Continue;
          end;
          if Op = opCall then
          begin
            { an intrinsic Math call (not embedded): a function in the callee register, number arguments }
            RK := Cur[OA(I) + 2];
            if RK = vkTag then RK := OSpecR(PC, OA(I) + 2);
            NR := vkDbl;
            if OB_(I) = 2 then
            begin
              NR := Cur[OA(I) + 3];
              if NR = vkTag then NR := OSpecR(PC, OA(I) + 3);
            end;
            if not OIsNum(RK) or not OIsNum(NR) or (Cur[OA(I)] <> vkTag) or OCaptured[OA(I)] then
            begin
              OMathSpec[PC] := -1;
              if EmbedOn then Continue;
              Result := False;
              Break;
            end;
            if Cur[OA(I) + 2] = vkTag then Cur[OA(I) + 2] := OSpecR(PC, OA(I) + 2);
            if (OB_(I) = 2) and (Cur[OA(I) + 3] = vkTag) then Cur[OA(I) + 3] := NR;
            Cur[OA(I)] := vkDbl;
            for K := 0 to High(OCapList) do Cur[OCapList[K]] := vkTag;
            Continue;
          end;
          { a TDZ check writes nothing (a number or a boolean is no hole) }
          if Op = opCheckHole then Continue;
          { an upvalue set of the frame's own closure writes no register (onUpvSet) }
          if (Op = opSetUpv) and (OVFrame[PC] < 0) then Continue;
          if Op = opDefProp then
          begin
            { an object literal's receiver; any value }
            if (Cur[OA(I)] <> vkTag) or (OPropSlot[PC] < 0) or (Cur[OB_(I)] = vkNone) then
            begin
              if EmbedOn then Continue;
              Result := False;
              Break;
            end;
            Continue;
          end;
          if Op in [opSetProp, opDefField] then
          begin
            { a speculated receiver; any value }
            if (Cur[OA(I)] <> vkTag) or (OPropSlot[PC] < 0) or (Cur[OB_(I)] = vkNone) then
            begin
              if EmbedOn then Continue;
              Result := False;
              Break;
            end;
            Continue;
          end;
          if (Op = opGetElem) and (Cur[OCU(I)] = vkTag) and (OResultKind(PC, I, Cur) <> vkNone) then
          begin
            Cur[OCU(I)] := OSpecR(PC, OCU(I));
            Unboxed := OCU(I);
          end;
          RK := OResultKind(PC, I, Cur);
          if RK = vkNone then
          begin
            if EmbedOn then Continue;
            Result := False;
            Break;
          end;
          if ((OWrites(I) >= 0) and OCaptured[OWrites(I)]) or ((Op = opGetMethod) and OCaptured[OA(I) + 1]) then
          begin
            { a captured register is written by the baseline's code only }
            if EmbedOn then Continue;
            Result := False;
            Break;
          end;
          if ONumConsumer(Op) then
          begin
            { the tagged operands unboxed (as OGetAs does) }
            if not (Op in [opMov]) then
            begin
              if Cur[OB_(I)] = vkTag then Cur[OB_(I)] := OSpecR(PC, OB_(I));
              if not (Op in [opNeg, opBitNot, opToNum, opToNumeric, opAddI, opSubI, opIncI, opBitAndI, opBitOrI,
                opBitXorI, opShlI, opShrI, opUShrI]) then
                if Cur[OCU(I)] = vkTag then Cur[OCU(I)] := OSpecR(PC, OCU(I));
            end;
          end;
          Cur[OA(I)] := RK;
          if Op = opGetMethod then Cur[OA(I) + 1] := vkTag;
          { a captured register stays tagged (each read unboxes it again) }
          for K := 0 to High(OCapList) do Cur[OCapList[K]] := vkTag;
        end;
      if not Result then Exit;
      if OB[B].Term = otExit then Continue;
      for K := 0 to OB[B].NSucc - 1 do
      begin
        S := OB[B].Succ[K];
        if (Only >= 0) and (S <> Only) then Continue;
        Changed := False;
        { (most joins change nothing: the registers whose kinds differ only) }
        if (ORegs > 0) and (CompareByte(OB[S].InKinds[0], Cur[0], ORegs) <> 0) then
          for R := 0 to ORegs - 1 do
            if OB[S].InKinds[R] <> Cur[R] then
            begin
              RK := OKindJoin(OB[S].InKinds[R], Cur[R]);
              if RK <> OB[S].InKinds[R] then begin OB[S].InKinds[R] := RK; Changed := True; end;
            end;
        { the constants: one where every way in agrees }
        if not CVis[S] then
        begin
          CVis[S] := True;
          if AnyC then
          begin
            SetLength(InConst[S], ORegs);
            for R := 0 to ORegs - 1 do InConst[S][R] := CurC[R];
          end;
          Changed := True;
        end
        else if AnyC then
          for R := 0 to ORegs - 1 do
            if (InConst[S][R] <> VHole) and (InConst[S][R] <> CurC[R]) then
            begin
              InConst[S][R] := VHole;
              Changed := True;
            end;
        if Changed and not InWork[S] then
        begin
          if NW >= Length(Work) then SetLength(Work, NW * 2);
          Work[NW] := S; Inc(NW); InWork[S] := True;
        end;
      end;
    end;
  end;
  if Folded then Result := False;
end;

{ ---- SSA ---- }

{ the frame state at PC: each live register with a value in OMap }
procedure OSnapshot(PC: Integer; out FS, FSN: Integer);
var R: Integer;
begin
  FS := OFSCount;
  FSN := 0;
  for R := 0 to ORegs - 1 do
    if (OMap[R] >= 0) and OLiveAt(PC, R) then
    begin
      if OFSCount >= Length(OFS) then SetLength(OFS, OFSCount * 2 + 256);
      OFS[OFSCount].Reg := R;
      OFS[OFSCount].Node := OMap[R];
      Inc(OFSCount);
      Inc(FSN);
    end;
end;

function OGuard(N, PC: Integer): Integer;
begin
  ON[N].PC := PC;
  OSnapshot(PC, ON[N].FS, ON[N].FSN);
  Result := N;
end;

function OEmitNode(B, Op, Kind, X, Y: Integer; Imm: Int64): Integer;
begin
  Result := ONew(Op, Kind, X, Y, Imm);
  if not OFail then OAppend(B, Result);
  if (B <> OUpvB) or not (Op in [onConst, onAddI..onNotI, onAddD..onNegD, onModID, onI2D, onD2I, onCmpI, onCmpD, onNotB,
     onTruthyI, onTruthyD, onStoreTag, onLoadKTag, onCopyTag, onUnbox, onUpvGet, onCheckHole]) then
  begin
    Inc(OUpvEpoch);
    OUpvB := B;
  end;
end;

{ the frame's own closure's upvalue K was set to node N in block B (OUpvNode) }
procedure ONoteUpvSet(K, N, B: Integer);
var J, Old: Integer;
begin
  Old := Length(OUpvNode);
  if K >= Old then
  begin
    J := Max(K + 8, Old * 2);
    SetLength(OUpvNode, J); SetLength(OUpvEp, J); SetLength(OUpvBlk, J);
    for J := Old to High(OUpvEp) do OUpvEp[J] := -1;
  end;
  OUpvNode[K] := N; OUpvEp[K] := OUpvEpoch; OUpvBlk[K] := B;
end;

function OConstI(B: Integer; X: Int64): Integer;
begin Result := OEmitNode(B, onConst, vkInt, -1, -1, Int32(X)); end;

function OConstD(B: Integer; D: Double): Integer;
begin Result := OEmitNode(B, onConst, vkDbl, -1, -1, PInt64(@D)^); end;

{ register R's value as kind K (an int converted to a double; a bool to an int) }
function OGetAs(B, R, K: Integer): Integer;
var V, SK, R2: Integer; D: Double; T: Int64;
begin
  V := OMap[R];
  { a register with R's value number already held as a number (a reused get's copy and the get it copies): that
    (neither captured: only an embedded call writes one today, renewing every number, but an inlined upvalue store
    would write it without a new one). Of the kind R is speculated to have, which the kinds pass holds it as from
    here (an int converted for a double): another kind would reach what was compiled for that one unchecked, where
    unboxing R checks it }
  SK := vkNone;
  if V < 0 then
  begin
    SK := OSpecR(OCurPC, R);
    OHeldTag[R] := False;
  end;
  if (SK <> vkNone) and (Length(OValId) = ORegs) then
    for R2 := 0 to ORegs - 1 do
      if (R2 <> R) and (OValId[R2] = OValId[R]) and (OMap[R2] >= 0) and
         ((ON[OMap[R2]].Kind = SK) or ((ON[OMap[R2]].Kind = vkInt) and (SK = vkDbl))) and
         not OCaptured[R] and not OCaptured[R2] then
      begin
        V := OMap[R2];
        if ON[V].Kind <> SK then V := OEmitNode(B, onI2D, vkDbl, V, -1, 0);
        OMap[R] := V;
        Break;
      end;
  if V < 0 then
  begin
    { a tagged register read as a number: unboxed (checked against the speculation), then held as that }
    if SK = vkNone then begin OFail := True; Exit(0); end;
    V := OEmitNode(B, onUnbox, SK, -1, -1, R);
    OGuard(V, OCurPC);
    OMap[R] := V;
  end;
  if ON[V].Kind = K then Exit(V);
  if (ON[V].Kind = vkInt) and (K = vkDbl) then
  begin
    if ON[V].Op = onConst then Exit(OConstD(B, Int32(ON[V].Imm)));
    Exit(OEmitNode(B, onI2D, vkDbl, V, -1, 0));
  end;
  if (ON[V].Kind = vkDbl) and (K = vkInt) then
  begin
    { a constant's ToInt32 (0xffffffff is -1) folded }
    if ON[V].Op = onConst then
    begin
      D := PDouble(@ON[V].Imm)^;
      if (D = D) and (Abs(D) < 9.0e18) then
      begin
        T := Trunc(D) and $FFFFFFFF;
        if T >= $80000000 then T := T - $100000000;
        Exit(OConstI(B, T));
      end;
    end;
    { ToInt32 (a bitwise operand): no guard (past 2^63, an infinity or NaN its cold fragment computes it), so no
      frame state either }
    Result := OEmitNode(B, onD2I, vkInt, V, -1, 0);
    if not OFail then ON[Result].PC := OCurPC;
    Exit;
  end;
  if (ON[V].Kind = vkBool) and (K = vkInt) then Exit(V);
  OFail := True;
  Result := 0;
end;

{ an embedded instruction: its reads that hold numbers flushed to VStack, the baseline's code, its writes tagged.
  Its exits' frame state: the live registers it does not read (their values are in r15 or spill slots there) }
{ an embedded instruction that calls nothing, allocates nothing and cannot throw (opNot: the baseline's ToBool):
  nothing it runs reads the frame past its operands, so it needs no inline descriptor, no flushed frames or
  handler registers and no StackTop raised after it }
function OEmbedQuiet(Op: TOp): Boolean;
begin
  Result := Op = opNot;
end;

procedure OEmbedInstr(B, PC: Integer; I: QWord);
var Rd: array[0..63] of Integer; NR, WF, WT, K, R, N, S: Integer; Flushed: array of Boolean;
  { VStack still has register R's value: the one it had at the region's entry, and nothing in the region writes R
    (when something does, an earlier flush may have left another value there, though R has its first one again) }
  function InFrame(R: Integer): Boolean;
  begin
    Result := not OWritten[R] and (ON[OMap[R]].Op = onEntry) and (Integer(ON[OMap[R]].Imm) = R);
  end;
  { the parameters of T's frame at register Bs (its this) that the region may have changed flushed too, when a legacy
    caller or arguments read while the instruction runs sees them (Goccia.ObjModel's LegacyCallerRead) }
  procedure FlushParams(T: PFuncTemplate; Bs: Integer);
  var R: Integer;
  begin
    if not IsSloppyOrdinary(T) then Exit;
    for R := Bs + 1 to Min(Bs + T^.NumParams, ORegs - 1) do
      if not Flushed[R] and (OMap[R] >= 0) and not InFrame(R) then
      begin
        Flushed[R] := True;
        if OFSCount >= Length(OFS) then SetLength(OFS, OFSCount * 2 + 256);
        OFS[OFSCount].Reg := R; OFS[OFSCount].Node := OMap[R];
        Inc(OFSCount);
        Inc(ON[N].Y);
      end;
  end;
begin
  if not OEmbedSets(I, Rd, NR, WF, WT) then begin OFail := True; Exit; end;
  N := OEmitNode(B, onEmbed, vkNone, OFSCount, 0, PC);
  if OFail then Exit;
  SetLength(Flushed, ORegs);
  for K := 0 to NR - 1 do
  begin
    R := Rd[K];
    if (R < 0) or (R >= ORegs) or Flushed[R] then Continue;
    Flushed[R] := True;
    if OMap[R] >= 0 then
    begin
      if OFSCount >= Length(OFS) then SetLength(OFS, OFSCount * 2 + 256);
      OFS[OFSCount].Reg := R; OFS[OFSCount].Node := OMap[R];
      Inc(OFSCount);
      Inc(ON[N].Y);
    end;
  end;
  { a call in an inlined callee: the inlined frames' registers below its frame valid in VStack (a collection
    during the call scans them) }
  if (OVFrame[PC] >= 0) and not OEmbedQuiet(OOpOf(I)) then
    for R := OT^.MaxRegs to Min(OA(I) + 1 + OB_(I), ORegs - 1) do
      if not Flushed[R] and (OMap[R] >= 0) then
      begin
        Flushed[R] := True;
        if OFSCount >= Length(OFS) then SetLength(OFS, OFSCount * 2 + 256);
        OFS[OFSCount].Reg := R; OFS[OFSCount].Node := OMap[R];
        Inc(OFSCount);
        Inc(ON[N].Y);
      end;
  if not OEmbedQuiet(OOpOf(I)) then FlushParams(OT, 0);
  { in a try (or a call inlined there): what the handlers read, current in VStack (a throw leaves the region with
    the frame as it is there) }
  if OVFrame[PC] >= 0 then S := OSites[OVFrame[PC]].K else S := PC;
  if not OT^.NoHandlers and not OEmbedQuiet(OOpOf(I)) and ((S < 0) or (S >= OT^.CodeLen) or OInTry[S]) then
    for R := 0 to Min(OT^.MaxRegs, ORegs) - 1 do
      if not Flushed[R] and (OMap[R] >= 0) and
         ((OHandlerLive[R shr 6] and (QWord(1) shl (R and 63))) <> 0) and not InFrame(R) then
      begin
        Flushed[R] := True;
        if OFSCount >= Length(OFS) then SetLength(OFS, OFSCount * 2 + 256);
        OFS[OFSCount].Reg := R; OFS[OFSCount].Node := OMap[R];
        Inc(OFSCount);
        Inc(ON[N].Y);
      end;
  if OEmbedQuiet(OOpOf(I)) then S := -1 else S := OVFrame[PC];
  while S >= 0 do
  begin
    FlushParams(OSites[S].Tc, OSites[S].A + 1);
    S := OSites[S].Parent;
  end;
  ON[N].PC := PC;
  ON[N].FS := OFSCount; ON[N].FSN := 0;
  for R := 0 to ORegs - 1 do
    if (OMap[R] >= 0) and not Flushed[R] and OLiveAt(PC, R) then
    begin
      if OFSCount >= Length(OFS) then SetLength(OFS, OFSCount * 2 + 256);
      OFS[OFSCount].Reg := R; OFS[OFSCount].Node := OMap[R];
      Inc(OFSCount);
      Inc(ON[N].FSN);
    end;
  OEmbedNode[PC] := N;
  if OOpOf(I) = opIterNext then
  begin
    S := PC + 1 + OC(I);
    if (S < 0) or (S > OVLen) then OFail := True
    else if (OIterDone[S] = -1) or (OIterDone[S] = PC) then OIterDone[S] := PC
    else OIterDone[S] := -2;
  end;
  if WF >= 0 then for R := WF to WT do if R < ORegs then OMap[R] := -1;
end;

{ get PC's own slot of its receiver's single cached shape, read where it lies: no getter, no prototype holder }
function OOwnGet(PC: Integer): Boolean;
begin
  Result := (OOpOf(OIns(PC)) = opGetProp) and not OEmbed[PC] and (OVRole[PC] <> 1) and (OPropShape[PC] <> nil) and
    (OPropSlot[PC] >= 0) and (OPropAcc[PC] = nil) and (OPropNat[PC] = 0) and (OPropIC[PC] <> nil) and
    (OPropIC[PC]^.Poly0.Depth = 0);
end;

{ the inline capacity get PC (block B, receiver X, not known to hold its slot) checks once for the gets of X after
  it in B with its shape: the highest of their slots, while nothing writes X or runs the baseline's code (-1: none
  higher than its own; a check of it, or of an earlier get of X in B, failed before: ofbElem, so a failed check
  does not move to the next get; or X an object the region allocated, whose inline capacity it knows: its gets
  below that read inline unchecked, the others overflow). A get whose cache was filled from an overflow slot
  (OvfSeen: a class's fields added after its base constructor sized the object) takes no part }
function OInlHoist(B, PC, X: Integer): Integer;
var P: Integer; I: QWord; Op: TOp;
begin
  Result := -1;
  if not OOwnGet(PC) or ((OFb(PC) and ofbElem) <> 0) or (OA(OIns(PC)) = X) or (OFactCap[X] > 0) or
     (OPropIC[PC]^.OvfSeen <> 0) then Exit;
  for P := OB[B].StartPC to PC - 1 do
    if (OOpOf(OIns(P)) = opGetProp) and (OB_(OIns(P)) = X) and ((OFb(P) and ofbElem) <> 0) then Exit;
  for P := PC + 1 to OB[B].EndPC do
  begin
    I := OIns(P);
    Op := OOpOf(I);
    if OEmbed[P] or (OVRole[P] = 1) or not (Op in [opNop, opGetProp, opGetMethod, opSetProp, opDefField, opMov, opLoadK,
       opLoadI, opLoadUndef, opLoadNull, opLoadTrue, opLoadFalse, opAdd, opSub, opMul, opDiv, opMod, opBitAnd, opBitOr,
       opBitXor, opShl, opShr, opUShr, opAddI, opSubI, opIncI, opBitAndI, opBitOrI, opBitXorI, opShlI, opShrI,
       opUShrI, opNeg, opBitNot, opNot, opEq, opNe, opSEq, opSNe, opLt, opLe, opGt, opGe]) then Break;
    if (Op = opGetProp) and (OB_(I) = X) and OOwnGet(P) and (OPropShape[P] = OPropShape[PC]) and
       (OPropIC[P]^.OvfSeen = 0) and (OPropSlot[P] > Max(Result, OPropSlot[PC])) then Result := OPropSlot[P];
    if (OWrites(I) = X) or ((Op = opGetMethod) and (OA(I) + 1 = X)) then Break;
  end;
end;

{ value number V known to be an object in block B (the tested value on a TermCC 2 truthy branch's true edge) }
procedure OObjMark(V, B: Integer);
var K: Integer;
begin
  if V >= Length(OObjVal) then
  begin
    K := Length(OObjVal);
    SetLength(OObjVal, V * 2 + 64);
    while K < Length(OObjVal) do begin OObjVal[K] := -1; Inc(K); end;
  end;
  OObjVal[V] := B;
end;

{ register R's value known to be an object in the block being built (not a captured register: an inlined upvalue
  store could write it with no new value number) }
function OIsObj(R: Integer): Boolean;
begin
  Result := (R >= 0) and (R < ORegs) and not OCaptured[R] and (OValId[R] < Length(OObjVal)) and
    (OObjVal[OValId[R]] = OObjB) and (OObjB >= 0);
end;

{ property get PC's node Imm for receiver register X: one shape's slot (PROP_KNOWN: the receiver's shape already
  known to be it), a polymorphic IC's entry the receiver's known shape picks, else PROP_POLY }
function OPropImm(PC, X: Integer): Int64;
var E: Integer; IC: PPropIC;
begin
  IC := OPropIC[PC];
  if OPropShape[PC] <> nil then
  begin
    Result := OPropSlot[PC];
    if (OFactShape[X] = OPropShape[PC]) and (OFactKind[X] = OPropKind[PC]) then Result := Result or PROP_KNOWN;
  end
  else
  begin
    E := -1;
    if OFactShape[X] <> nil then E := OEntryFor(IC, OFactShape[X]);
    if (E >= 0) and (OFactKind[X] = OICEntry(IC, E)^.Kind) then
      Result := OICEntry(IC, E)^.Slot or PROP_KNOWN or (Int64(E) shl 44)
    else Result := PROP_POLY;
  end;
  { its own slot, inline in an object the region allocated (OFactCap: that object's inline capacity), or below
    PLAIN_MIN_CAP of a plain object (the entry's kind, checked with its shape or known) }
  if ((Result and PROP_POLY) = 0) and (OPropAcc[PC] = nil) and (OPropNat[PC] = 0) and
     (OICEntry(IC, (Result shr 44) and 7)^.Depth = 0) and
     ((OFactCap[X] > (Result and $FFFFFFFF)) or (OFactInl[X] > (Result and $FFFFFFFF)) or
      ((OICEntry(IC, (Result shr 44) and 7)^.Kind = okPlain) and ((Result and $FFFFFFFF) < PLAIN_MIN_CAP))) then
    Result := Result or PROP_INL;
  { (the instruction's own receiver register: a method get's X is the copy it makes, whose number is not yet its) }
  if OIsObj(OB_(OIns(PC))) then Result := Result or PROP_OBJ;
end;

{ what the receiver register X of property get PC (node Imm) is known to be after it }
procedure OPropFact(PC, X: Integer; Imm: Int64);
begin
  if OPropShape[PC] <> nil then
  begin
    OFactShape[X] := OPropShape[PC];
    OFactKind[X] := OPropKind[PC];
  end
  else if (Imm and PROP_POLY) <> 0 then
  begin
    OFactShape[X] := nil;
    OFactKind[X] := 255;
  end;
end;

{ the register element instruction PC's node takes its receiver from: the register it was moved from when
  that one is checked at the entry (it holds the same value), else its own R }
function OElemReg(PC, R: Integer): Integer;
begin
  Result := R;
  if (PC < Length(OElemFrom)) and (OElemFrom[PC] <> R) and (OElemFrom[PC] >= 0) and
     (OElemFrom[PC] < Length(OElemChecked)) and OElemChecked[OElemFrom[PC]] then
    Result := OElemFrom[PC];
end;

{ whether register R is live after instruction PC of block B }
function OLiveOut(B, PC, R: Integer): Boolean;
var K: Integer;
begin
  if PC < OB[B].EndPC then Exit(OLiveAt(PC + 1, R));
  if (OB[B].Term = otExit) or (OB[B].NSucc = 0) then Exit(True);
  for K := 0 to OB[B].NSucc - 1 do
    if OLiveAt(OB[OB[B].Succ[K]].StartPC, R) then Exit(True);
  Result := False;
end;

{ node N, a store of a constant into register R by an inlined callee's instruction PC of block B, dead when no code
  reads R after it (its frame's undefined filling the most; a switch's case labels compared with a folded typeof) }
procedure OMarkDead(N, B, PC, R: Integer);
begin
  if not OFail and (OVFrame[PC] >= 0) and not OLiveOut(B, PC, R) then ON[N].Dead := True;
end;

{ whether property store PC (its opcode Op) takes a cached add transition that only an okPlain receiver may take: a
  class field's definition, and an assignment that adds (an object of another kind can have the shape while its own
  [[Set]] or [[DefineOwnProperty]] is not an ordinary add, XSetPropSlow's). An object literal's define (opDefProp)
  only ever sees the literal }
function OPropAddsOkPlain(Op: TOp; PC: Integer): Boolean; inline;
begin
  Result := (Op = opDefField) or ((Op = opSetProp) and (OPropNew[PC] <> nil));
end;

{ register R, which the number consumer at PC reads, held as the kinds pass takes it from here: a number forwarded or
  reused for a tagged register (OHeldTag) is of the kind OSpecR speculates, or goes back into VStack, where the
  consumer unboxes and checks it like any tagged value. Another kind would reach an index or a result that was
  compiled for the speculated one }
procedure OSettle(B, PC, R: Integer);
var K: Integer;
begin
  if (OMap[R] < 0) or not OHeldTag[R] then Exit;
  OHeldTag[R] := False;
  K := OSpecR(PC, R);
  if ON[OMap[R]].Kind = K then Exit;
  { (an int speculated to be a double: converted, as unboxing it as one would) }
  if (ON[OMap[R]].Kind = vkInt) and (K = vkDbl) then
  begin
    OMap[R] := OGetAs(B, R, vkDbl);
    Exit;
  end;
  OEmitNode(B, onFlush, vkNone, OMap[R], -1, R);
  OMap[R] := -1;
end;

{ OSettle for the operands that instruction I at PC reads as numbers (OInferKinds unboxes the same ones) }
procedure OSettleNums(B, PC: Integer; I: QWord);
var Op: TOp;
begin
  Op := OOpOf(I);
  case Op of
    opJNLt, opJNLe, opJNGt, opJNGe: begin OSettle(B, PC, OA(I)); OSettle(B, PC, OB_(I)); end;
    opGetElem: OSettle(B, PC, OCU(I));
    opSetElem:
      begin
        OSettle(B, PC, OB_(I));
        if OElemSpec[PC] <> ELEM_ARRAY then OSettle(B, PC, OCU(I));
      end;
    opCall:
      begin
        OSettle(B, PC, OA(I) + 2);
        if (ODVSpec[PC] = 2) or ((ODVSpec[PC] = 0) and (OB_(I) = 2)) then OSettle(B, PC, OA(I) + 3);
      end;
  else if ONumConsumer(Op) then
    begin
      OSettle(B, PC, OB_(I));
      if not (Op in [opNeg, opBitNot, opToNum, opToNumeric, opAddI, opSubI, opIncI, opBitAndI, opBitOrI, opBitXorI,
        opShlI, opShrI, opUShrI]) then OSettle(B, PC, OCU(I));
    end;
  end;
end;

{ instruction PC (I) of block B into nodes }
procedure OInstr(B, PC: Integer; I: QWord);
var Op: TOp; A, X, Y, N, DK: Integer; V: TValue; Ovf: Boolean; D: Double; Imm: Int64;
  function Arith(OpI, OpD: Integer): Integer;
  begin
    if OMap[OB_(I)] < 0 then OGetAs(B, OB_(I), OSpecR(PC, OB_(I)));
    if OMap[OCU(I)] < 0 then OGetAs(B, OCU(I), OSpecR(PC, OCU(I)));
    if (OMap[OB_(I)] < 0) or (OMap[OCU(I)] < 0) then begin OFail := True; Exit(0); end;
    if (ON[OMap[OB_(I)]].Kind = vkInt) and (ON[OMap[OCU(I)]].Kind = vkInt) and not Ovf and (OpI > 0) then
    begin
      Result := OEmitNode(B, OpI, vkInt, OMap[OB_(I)], OMap[OCU(I)], 0);
      OGuard(Result, PC);
    end
    else if OpD < 0 then begin OFail := True; Result := 0; end
    else Result := OEmitNode(B, OpD, vkDbl, OGetAs(B, OB_(I), vkDbl), OGetAs(B, OCU(I), vkDbl), 0);
  end;
  function ImmArith: Integer;
  var C: Integer;
  begin
    C := OC(I);
    if OMap[OB_(I)] < 0 then OGetAs(B, OB_(I), OSpecR(PC, OB_(I)));
    if OMap[OB_(I)] < 0 then begin OFail := True; Exit(0); end;
    if (ON[OMap[OB_(I)]].Kind = vkInt) and not Ovf then
    begin
      Result := OEmitNode(B, onAddI, vkInt, OMap[OB_(I)], OConstI(B, C), 0);
      OGuard(Result, PC);
    end
    else Result := OEmitNode(B, onAddD, vkDbl, OGetAs(B, OB_(I), vkDbl), OConstD(B, C), 0);
  end;
  function IntOp(O: Integer; Imm: Boolean): Integer;
  begin
    X := OGetAs(B, OB_(I), vkInt);
    { x | 0, x ^ 0, x << 0, x >> 0 and x & -1: the int itself (x >>> 0 is not: it reads x as unsigned) }
    if Imm and (((O in [onOrI, onXorI, onShlI, onShrI]) and (OC(I) = 0)) or ((O = onAndI) and (OC(I) = -1))) then
      Exit(X);
    if Imm then Y := OConstI(B, OC(I)) else Y := OGetAs(B, OCU(I), vkInt);
    Result := OEmitNode(B, O, vkInt, X, Y, 0);
    if O = onUShrI then OGuard(Result, PC);
  end;
  function Cmp(CC: Integer; R1, R2: Integer): Integer;
  var K1, K2: Integer;
  begin
    if OMap[R1] < 0 then OGetAs(B, R1, OSpecR(PC, R1));
    if OMap[R2] < 0 then OGetAs(B, R2, OSpecR(PC, R2));
    if (OMap[R1] < 0) or (OMap[R2] < 0) then begin OFail := True; Exit(0); end;
    K1 := ON[OMap[R1]].Kind; K2 := ON[OMap[R2]].Kind;
    if ((K1 = vkInt) or (K1 = vkBool)) and (K1 = K2) then
    begin
      { an int compared with itself (a double could be NaN) }
      if OMap[R1] = OMap[R2] then Exit(OEmitNode(B, onConst, vkBool, -1, -1, Ord(CC in [ocLe, ocGe, ocEq])));
      Result := OEmitNode(B, onCmpI, vkBool, OMap[R1], OMap[R2], CC);
    end
    else Result := OEmitNode(B, onCmpD, vkBool, OGetAs(B, R1, vkDbl), OGetAs(B, R2, vkDbl), CC);
  end;
  { register R in VStack, where the node made next reads and checks its object: the kinds pass takes a captured
    variable's read and a get whose feedback promises no number as tagged, but the value forwarded or reused for one
    can be a number, held as its node alone, and VStack then still has what R held before }
  procedure InVStack(R: Integer);
  begin
    if OMap[R] >= 0 then OEmitNode(B, onFlush, vkNone, OMap[R], -1, R);
  end;
begin
  Op := OOpOf(I);
  A := OA(I);
  Ovf := (OFb(PC) and 1) <> 0;
  N := -1;
  if OEmbed[PC] then
  begin
    OEmbedInstr(B, PC, I);
    { the frame's own closure's upvalue set: what it stored, for the reads after it (opGetUpv) }
    if not OFail and (Op = opSetUpv) and (OVFrame[PC] < 0) and (OMap[A] >= 0) then
      ONoteUpvSet(InsUpv(I), OMap[A], B);
    Exit;
  end;
  if OVRole[PC] = 1 then
  begin
    { a field initializer's: its constructor's guard checked it }
    if OSites[OVSite[PC]].IsFI then Exit;
    InVStack(A);
    N := OEmitNode(B, onInlGuard, vkNone, -1, -1, OVSite[PC]);
    if OFail then Exit;
    ON[N].Reg := A;
    ON[N].Dead := OFactShape[A + 1] <> nil;
    OGuard(N, PC);
    if OSites[OVSite[PC]].IsNew then
    begin
      { a constructor's this: allocated as XFastNew allocates it (the nursery full: the new instruction again) }
      N := OEmitNode(B, onNewObj, vkNone, -1, -1, OAllocCap[PC]);
      if OFail then Exit;
      ON[N].Reg := A + 1;
      OGuard(N, PC);
      OMap[A + 1] := -1;
      OFactShape[A + 1] := OPropShape[PC]; OFactKind[A + 1] := okPlain; OFactCap[A + 1] := OAllocCap[PC];
      { the field initializer's closure (the guard put it in VStack) }
      if OSites[OVSite[PC]].FiSite >= 0 then OMap[OSites[OSites[OVSite[PC]].FiSite].A] := -1;
    end;
    Exit;
  end;
  OSettleNums(B, PC, I);
  if OFail then Exit;
  case Op of
    opNop: Exit;
    opGetElem:
      begin
        X := OGetAs(B, OCU(I), vkInt);
        if OFail then Exit;
        InVStack(OElemReg(PC, OB_(I)));
        if OElemSpec[PC] = ELEM_ARRAY then
        begin
          N := OEmitNode(B, onArrGet, vkNone, X, A, 0);
          ON[N].Reg := OElemReg(PC, OB_(I));
          OGuard(N, PC);
          OMap[A] := -1;
          Exit;
        end;
        if OElemSpec[PC] in [taFloat32, taFloat64] then Y := vkDbl else Y := vkInt;
        N := OEmitNode(B, onTAGet, Y, X, -1, OElemSpec[PC]);
        ON[N].Reg := OElemReg(PC, OB_(I));
        OGuard(N, PC);
      end;
    opGetProp:
      begin
        X := OB_(I);
        if OReuseT >= 0 then
        begin
          { the value an earlier get of this receiver and key left in OReuseT (OBuildSSA's table) }
          if OMap[OReuseT] >= 0 then OMap[A] := OMap[OReuseT]
          else
          begin
            if OReuseT <> A then OEmitNode(B, onCopyTag, vkNone, OReuseT, A, 0);
            OMap[A] := -1;
          end;
          Exit;
        end;
        if OPropVK[PC] = vkTag then Y := vkNone else Y := OPropVK[PC];
        InVStack(X);
        N := OEmitNode(B, onPropGet, Y, -1, A, OPropImm(PC, X));
        if OFail then Exit;
        ON[N].Reg := X;
        OGuard(N, PC);
        OPropFact(PC, X, ON[N].Imm);
        { the later gets of X in the block read inline once this one checks the capacity they need }
        if (ON[N].Imm and (PROP_INL or PROP_POLY)) = 0 then
        begin
          OInlMax[PC] := OInlHoist(B, PC, X);
          if OInlMax[PC] >= 0 then OFactInl[X] := Max(OFactInl[X], OInlMax[PC] + 1);
        end;
        { a number unboxed into the node; anything else into VStack }
        if Y = vkNone then OMap[A] := -1 else OMap[A] := N;
        Exit;
      end;
    opGetMethod:
      begin
        { this: the receiver copied into A + 1; the method: the property of that receiver into A }
        X := OB_(I);
        if OMap[X] >= 0 then begin OFail := True; Exit; end;
        if X <> A + 1 then
        begin
          OEmitNode(B, onCopyTag, vkNone, X, A + 1, 0);
          OMap[A + 1] := -1;
          OFactShape[A + 1] := OFactShape[X];
          OFactKind[A + 1] := OFactKind[X];
          OFactInl[A + 1] := OFactInl[X];
        end;
        X := A + 1;
        N := OEmitNode(B, onPropGet, vkNone, -1, A, OPropImm(PC, X));
        if OFail then Exit;
        ON[N].Reg := X;
        OGuard(N, PC);
        OPropFact(PC, X, ON[N].Imm);
        OMap[A] := -1;
        Exit;
      end;
    opSetProp, opDefProp, opDefField:
      begin
        X := A;
        if OMap[OB_(I)] >= 0 then Y := OMap[OB_(I)] else Y := -1 - OB_(I);
        Imm := OPropSlot[PC];
        if OPropNew[PC] <> nil then
        begin
          Imm := Imm or PROP_ADD;
          if Op <> opDefProp then Imm := Imm or PROP_ICCHK;
        end;
        { an add's store: an object that is not extensible may have the cached shape (XSetPropSlow's); one the
          region allocated since its last embed is extensible }
        if OFactCap[X] > OPropSlot[PC] then Imm := Imm or PROP_YOUNG
        else if (Op = opDefField) or ((Op = opSetProp) and (OPropNew[PC] <> nil)) then Imm := Imm or PROP_EXT;
        { a class field's or an assignment's add transition needs its receiver known to be okPlain as well: objects
          of other kinds can have the shape, and the transition is right only for that kind (OPropReceiver checks it
          otherwise) }
        if (OFactShape[X] = OPropShape[PC]) and (not OPropAddsOkPlain(Op, PC) or (OFactKind[X] = okPlain)) then
          Imm := Imm or PROP_KNOWN
        else OFactKind[X] := 255;
        { a slot below PLAIN_MIN_CAP of an object known plain: inline (no capacity check) }
        if ((Imm and PROP_KNOWN) <> 0) and (OFactKind[X] = okPlain) and (OPropSlot[PC] < PLAIN_MIN_CAP) then
          Imm := Imm or PROP_INL;
        if OIsObj(X) then Imm := Imm or PROP_OBJ;
        InVStack(X);
        N := OEmitNode(B, onPropSet, vkNone, -1, Y, Imm);
        if OFail then Exit;
        ON[N].Reg := X;
        OGuard(N, PC);
        if OPropNew[PC] <> nil then OFactShape[X] := OPropNew[PC] else OFactShape[X] := OPropShape[PC];
        if OPropAddsOkPlain(Op, PC) then OFactKind[X] := okPlain;
        Exit;
      end;
    opNewObj:
      begin
        N := OEmitNode(B, onNewObj, vkNone, -1, -1, OAllocCap[PC]);
        if OFail then Exit;
        ON[N].Reg := A;
        OGuard(N, PC);
        OMap[A] := -1;
        OPendR := A; OPendShape := OPropShape[PC]; OPendKind := okPlain; OPendCap := OAllocCap[PC];
        Exit;
      end;
    opCheckHole:
      begin
        if OMap[A] >= 0 then Exit;
        N := OEmitNode(B, onCheckHole, vkNone, -1, -1, A);
        if OFail then Exit;
        OGuard(N, PC);
        Exit;
      end;
    opSetUpv:
      begin
        { (the frame's own closure's only: an inlined callee's is embedded) }
        if OMap[A] >= 0 then Y := OMap[A] else Y := -1 - A;
        N := OEmitNode(B, onUpvSet, vkNone, -1, Y, InsUpv(I));
        if OFail then Exit;
        { what it stored, for the reads after it (opGetUpv), as for an embedded set }
        if OMap[A] >= 0 then ONoteUpvSet(InsUpv(I), OMap[A], B);
        Exit;
      end;
    opGetUpv:
      begin
        { an inlined callee's: its own closure's (in its call's register, the guard checked) }
        if OVFrame[PC] >= 0 then X := OSites[OVFrame[PC]].A else X := -1;
        { the value the frame's own closure's last set of it in this block stored, nothing since able to change it }
        Y := InsUpv(I);
        if (X < 0) and (Y < Length(OUpvNode)) and (OUpvEp[Y] = OUpvEpoch) and (OUpvBlk[Y] = B) then
        begin
          OMap[A] := OUpvNode[Y];
          Exit;
        end;
        N := OEmitNode(B, onUpvGet, vkNone, X, A, Y);
        { (an inlined call's callee: its read's once bit is found by its instruction) }
        if not OFail and (OOnceCallee[PC] >= 0) then ON[N].PC := PC;
        OMap[A] := -1;
        Exit;
      end;
    opGetGlobal:
      begin
        N := OEmitNode(B, onGlobalGet, vkNone, -1, A,
          Int64(OPropSlot[PC]) or (Int64(ObjOf(GlobalObj)^.InlineCap) shl 32));
        if OFail then Exit;
        OGuard(N, PC);
        OMap[A] := -1;
        Exit;
      end;
    opCall:
      begin
        if ODVSpec[PC] <> 0 then
        begin
          X := OGetAs(B, A + 2, vkInt);
          if OFail then Exit;
          Y := -1;
          if ODVSpec[PC] = 2 then
          begin
            Y := OGetAs(B, A + 3, vkDbl);
            if OFail then Exit;
          end;
          if ODVSpec[PC] = 1 then DK := vkDbl else DK := vkNone;
          { the callee, this and littleEndian }
          InVStack(A); InVStack(A + 1); InVStack(A + 1 + OB_(I));
          N := OEmitNode(B, onDVF64, DK, X, Y, Int64(ODVSpec[PC]) or (Int64(A + 1 + OB_(I)) shl 8));
          if OFail then Exit;
          ON[N].Reg := A;
          OGuard(N, PC);
          if ODVSpec[PC] = 2 then begin OMap[A] := -1; Exit; end;
          OMap[A] := N;
          Exit;
        end;
        X := OGetAs(B, A + 2, vkDbl);
        if OFail then Exit;
        Y := -1;
        if OMathArgc(OMathSpec[PC]) = 2 then
        begin
          Y := OGetAs(B, A + 3, vkDbl);
          if OFail then Exit;
        end;
        InVStack(A);
        N := OEmitNode(B, onMath, vkDbl, X, Y, OMathSpec[PC]);
        if OFail then Exit;
        ON[N].Reg := A;
        OGuard(N, PC);
      end;
    opGetLength:
      begin
        InVStack(OB_(I));
        N := OEmitNode(B, onLength, vkInt, -1, -1, OPropSlot[PC]);
        if OFail then Exit;
        ON[N].Reg := OB_(I);
        OGuard(N, PC);
      end;
    opSetElem:
      begin
        X := OGetAs(B, OB_(I), vkInt);
        if OFail then Exit;
        InVStack(OElemReg(PC, A));
        if OElemSpec[PC] = ELEM_ARRAY then
        begin
          if OMap[OCU(I)] >= 0 then Y := OMap[OCU(I)] else Y := -1 - OCU(I);
          N := OEmitNode(B, onArrSet, vkNone, X, Y, 0);
        end
        else
        begin
          if OElemSpec[PC] in [taFloat32, taFloat64] then Y := OGetAs(B, OCU(I), vkDbl)
          else Y := OGetAs(B, OCU(I), vkInt);
          if OFail then Exit;
          N := OEmitNode(B, onTASet, vkNone, X, Y, OElemSpec[PC]);
        end;
        ON[N].Reg := OElemReg(PC, OA(I));
        OGuard(N, PC);
        Exit;
      end;
    opMov:
      if OMap[OB_(I)] >= 0 then N := OMap[OB_(I)]
      else
      begin
        OEmitNode(B, onCopyTag, vkNone, OB_(I), A, 0);
        OMap[A] := -1;
        Exit;
      end;
    opLoadI: N := OConstI(B, OC(I));
    opLoadK:
      begin
        V := OVTpl[PC]^.Consts[OCU(I)];
        case OConstKind(V) of
          vkInt: N := OConstI(B, IntOf(V));
          vkDbl: begin D := PDouble(@V)^; N := OConstD(B, D); end;
          vkBool: N := OEmitNode(B, onConst, vkBool, -1, -1, Ord(V = VTrue));
        else
          begin
            N := OEmitNode(B, onLoadKTag, vkNone, A, -1, Int64(PtrUInt(@OVTpl[PC]^.Consts[OCU(I)])));
            OMarkDead(N, B, PC, A);
            OMap[A] := -1;
            Exit;
          end;
        end;
      end;
    opTypeof:
      begin
        { a known kind's atom (OInferKinds' fold; any other typeof is embedded) }
        N := OEmitNode(B, onStoreTag, vkNone, A, -1, Int64(OTypeofAtom[PC]));
        OMarkDead(N, B, PC, A);
        OMap[A] := -1;
        Exit;
      end;
    opLoadUndef, opLoadNull, opLoadHole:
      begin
        if Op = opLoadUndef then V := VUndefined else if Op = opLoadNull then V := VNull else V := VHole;
        N := OEmitNode(B, onStoreTag, vkNone, A, -1, Int64(V));
        OMarkDead(N, B, PC, A);
        OMap[A] := -1;
        Exit;
      end;
    opLoadTrue: N := OEmitNode(B, onConst, vkBool, -1, -1, 1);
    opLoadFalse: N := OEmitNode(B, onConst, vkBool, -1, -1, 0);
    opAdd: N := Arith(onAddI, onAddD);
    opSub: N := Arith(onSubI, onSubD);
    opMul: N := Arith(onMulI, onMulD);
    opDiv: N := Arith(-1, onDivD);
    opMod:
      if Ovf then
      begin
        { the int remainder's guard failed before (NaN or -0): int operands give a double, no guard }
        if OMap[OB_(I)] < 0 then OGetAs(B, OB_(I), OSpecR(PC, OB_(I)));
        if OMap[OCU(I)] < 0 then OGetAs(B, OCU(I), OSpecR(PC, OCU(I)));
        if (OMap[OB_(I)] >= 0) and (OMap[OCU(I)] >= 0) and (ON[OMap[OB_(I)]].Kind = vkInt) and
          (ON[OMap[OCU(I)]].Kind = vkInt) then
          N := OEmitNode(B, onModID, vkDbl, OMap[OB_(I)], OMap[OCU(I)], 0)
        else begin OFail := True; Exit; end;
      end
      else N := Arith(onModI, -1);
    opAddI, opSubI, opIncI: N := ImmArith;
    opBitAnd: N := IntOp(onAndI, False);
    opBitOr: N := IntOp(onOrI, False);
    opBitXor: N := IntOp(onXorI, False);
    opShl: N := IntOp(onShlI, False);
    opShr: N := IntOp(onShrI, False);
    opUShr: N := IntOp(onUShrI, False);
    opBitAndI: N := IntOp(onAndI, True);
    opBitOrI: N := IntOp(onOrI, True);
    opBitXorI: N := IntOp(onXorI, True);
    opShlI: N := IntOp(onShlI, True);
    opShrI: N := IntOp(onShrI, True);
    opUShrI: N := IntOp(onUShrI, True);
    opBitNot: N := OEmitNode(B, onNotI, vkInt, OGetAs(B, OB_(I), vkInt), -1, 0);
    opNeg:
      begin
        if OMap[OB_(I)] < 0 then OGetAs(B, OB_(I), OSpecR(PC, OB_(I)));
        X := OMap[OB_(I)];
        if X < 0 then begin OFail := True; Exit; end;
        if (ON[X].Kind = vkInt) and not Ovf then
        begin
          N := OEmitNode(B, onNegI, vkInt, X, -1, 0);
          OGuard(N, PC);
        end
        else N := OEmitNode(B, onNegD, vkDbl, OGetAs(B, OB_(I), vkDbl), -1, 0);
      end;
    opNot:
      begin
        X := OMap[OB_(I)];
        if X < 0 then begin OFail := True; Exit; end;
        case ON[X].Kind of
          vkBool: N := OEmitNode(B, onNotB, vkBool, X, -1, 0);
          vkInt: N := OEmitNode(B, onNotB, vkBool, OEmitNode(B, onTruthyI, vkBool, X, -1, 0), -1, 0);
        else N := OEmitNode(B, onNotB, vkBool, OEmitNode(B, onTruthyD, vkBool, X, -1, 0), -1, 0);
        end;
      end;
    opToNum, opToNumeric:
      begin
        if OMap[OB_(I)] < 0 then OGetAs(B, OB_(I), OSpecR(PC, OB_(I)));
        N := OMap[OB_(I)];
      end;
    opLt: N := Cmp(ocLt, OB_(I), OCU(I));
    opLe: N := Cmp(ocLe, OB_(I), OCU(I));
    opGt: N := Cmp(ocGt, OB_(I), OCU(I));
    opGe: N := Cmp(ocGe, OB_(I), OCU(I));
    opSEq, opEq: N := Cmp(ocEq, OB_(I), OCU(I));
    opSNe, opNe: N := Cmp(ocNe, OB_(I), OCU(I));
  else
    OFail := True;
    Exit;
  end;
  if (N < 0) or OFail then begin OFail := True; Exit; end;
  OMap[A] := N;
end;

{ a branch's deopt (otbTruthyTag, otbTagCmp): a guard node of its own, its frame state the block's end }
procedure OTermGuard(B, PC: Integer);
var G: Integer;
begin
  G := ONew(onUnbox, vkNone, -1, -1, -1);
  if OFail then Exit;
  ON[G].Blk := B;
  OGuard(G, PC);
  OB[B].TermGuard := G;
  { (which registers are live there: OVirtualize makes the removed objects they hold) }
  OB[B].TermPC := PC;
  OB[B].TermFS := ON[G].FS;
  OB[B].TermFSN := ON[G].FSN;
end;

{ block B's terminator from its last instruction }
procedure OTerminator(B: Integer);
var PC, R1, R2, K1, K2: Integer; I: QWord; Op: TOp;
  procedure CmpTest(CC: Integer; Negate: Boolean);
  begin
    if OMap[R1] < 0 then OGetAs(B, R1, OSpecR(PC, R1));
    if OMap[R2] < 0 then OGetAs(B, R2, OSpecR(PC, R2));
    if (OMap[R1] < 0) or (OMap[R2] < 0) then begin OFail := True; Exit; end;
    K1 := ON[OMap[R1]].Kind; K2 := ON[OMap[R2]].Kind;
    if ((K1 = vkInt) or (K1 = vkBool)) and (K1 = K2) then
    begin
      OB[B].TermTest := otbCmpI; OB[B].TermX := OMap[R1]; OB[B].TermY := OMap[R2];
    end
    else
    begin
      OB[B].TermTest := otbCmpD; OB[B].TermX := OGetAs(B, R1, vkDbl); OB[B].TermY := OGetAs(B, R2, vkDbl);
    end;
    OB[B].TermCC := CC;
    OB[B].TermImm := Ord(Negate);
  end;
begin
  if OB[B].Term = otExit then
  begin
    OSnapshot(OB[B].TermPC, OB[B].TermFS, OB[B].TermFSN);
    Exit;
  end;
  PC := OB[B].EndPC;
  { (the synthetic entry has no instruction) }
  if PC < 0 then Exit;
  { a back edge: its frame state for the poll's exit (a jump inlining made, roles 2, 4 and 5, is none) }
  I := OIns(PC);
  OB[B].TermPoll := ((OOpOf(I) = opJmp) or OIsCondJump(OOpOf(I))) and (OC(I) < 0) and (OVRole[PC] in [0, 1]);
  if OB[B].TermPoll then
  begin
    OB[B].TermPC := PC;
    OSnapshot(PC, OB[B].TermFS, OB[B].TermFSN);
  end;
  if OB[B].Term <> otBr then Exit;
  I := OIns(PC);
  Op := OOpOf(I);
  R1 := OA(I);
  R2 := OB_(I);
  { Succ[0] the jump target: taken when the test holds (TermImm 1: when it does not) }
  if OVRole[PC] = 4 then
  begin
    if OMap[R1] >= 0 then begin OFail := True; Exit; end;
    OB[B].TermTest := otbTpl;
    OB[B].TermX := R1;
    OB[B].TermImm := 0;
    Exit;
  end;
  OSettleNums(B, PC, I);
  if OFail then Exit;
  case Op of
    opJT, opJF:
      begin
        if OMap[R1] < 0 then
        begin
          { a tagged register's truthiness (its uncommon cases the deopt) }
          OB[B].TermTest := otbTruthyTag;
          OB[B].TermX := R1;
          OB[B].TermImm := Ord(Op = opJF);
          { (TermCC 1: tested for a pointer first) }
          OB[B].TermCC := 0;
          { what the baseline's test met: objects alone, undefined or null alone, else (both, or neither) as the
            register's writer suggests }
          case OFb(PC) and (OPT_FB_TRUTHY_PTR or OPT_FB_TRUTHY_NULLISH) of
            OPT_FB_TRUTHY_PTR: OB[B].TermCC := 1;
            OPT_FB_TRUTHY_NULLISH: ;
          else if OTruthyPtr(PC, R1) then OB[B].TermCC := 1;
          end;
          { (TermCC 2: objects met, and no other truthy value has failed this test: an object is truthy, undefined
            and null falsy, anything else the deopt; the true edge knows the register an object) }
          if ((OFb(PC) and OPT_FB_TRUTHY_PTR) <> 0) and ((OFb(PC) and ofbTagCmp) = 0) then OB[B].TermCC := 2;
          OTermGuard(B, PC);
          Exit;
        end;
        if (ON[OMap[R1]].Op = onConst) and (ON[OMap[R1]].Kind in [vkInt, vkBool]) then
        begin
          { a known int or boolean: the one way it goes }
          OB[B].Term := otJmp;
          if (ON[OMap[R1]].Imm <> 0) <> (Op = opJT) then OB[B].Succ[0] := OB[B].Succ[1];
          OB[B].NSucc := 1;
          Exit;
        end;
        if ON[OMap[R1]].Op in [onCmpI, onCmpD] then
        begin
          { a compare's boolean tested (made in this block or one before it, as an inlined callee returns it): the
            compare's flags (the boolean computed only when something else reads it) }
          if ON[OMap[R1]].Op = onCmpI then OB[B].TermTest := otbCmpI else OB[B].TermTest := otbCmpD;
          OB[B].TermX := ON[OMap[R1]].X;
          OB[B].TermY := ON[OMap[R1]].Y;
          OB[B].TermCC := ON[OMap[R1]].Imm;
          OB[B].TermImm := Ord(Op = opJF);
          if (OB[B].TermTest = otbCmpD) and (OB[B].TermCC = ocNe) then
          begin
            { a double's != as its == negated (the branch's test takes unordered for == alone) }
            OB[B].TermCC := ocEq;
            OB[B].TermImm := Ord(Op = opJT);
          end;
          Exit;
        end;
        case ON[OMap[R1]].Kind of
          vkInt: OB[B].TermTest := otbTruthyI;
          vkDbl: OB[B].TermTest := otbTruthyD;
        else OB[B].TermTest := otbTruthyB;
        end;
        OB[B].TermX := OMap[R1];
        OB[B].TermImm := Ord(Op = opJF);
      end;
    opJNullish, opJNotNullish, opJUndef, opJNotUndef:
      if OMap[R1] >= 0 then
      begin
        { a number or a boolean: never undefined or null }
        OB[B].Term := otJmp;
        if Op in [opJNotNullish, opJNotUndef] then OB[B].Succ[0] := OB[B].Succ[0] else OB[B].Succ[0] := OB[B].Succ[1];
        OB[B].NSucc := 1;
      end
      else
      begin
        OB[B].TermTest := otbTagEq;
        OB[B].TermX := R1;
        OB[B].TermCC := Ord(Op);
        OB[B].TermImm := 0;
      end;
    opJNSEq, opJSEq:
      if (OMap[R1] < 0) or (OMap[R2] < 0) then
      begin
        { a tagged operand: compared as values (pointers of different bits, and doubles, the deopt) }
        OB[B].TermTest := otbTagCmp;
        if OMap[R1] >= 0 then OB[B].TermX := OMap[R1] else OB[B].TermX := -1 - R1;
        if OMap[R2] >= 0 then OB[B].TermY := OMap[R2] else OB[B].TermY := -1 - R2;
        OB[B].TermCC := ocEq;
        OB[B].TermImm := Ord(Op = opJNSEq);
        OTermGuard(B, PC);
        Exit;
      end
      else CmpTest(ocEq, Op = opJNSEq);
    opJNLt: CmpTest(ocLt, True);
    opJNLe: CmpTest(ocLe, True);
    opJNGt: CmpTest(ocGt, True);
    opJNGe: CmpTest(ocGe, True);
  end;
end;

{ the representative of node N after trivial phis were replaced }
function ORep(N: Integer): Integer;
begin
  Result := N;
  if N < 0 then Exit;
  while ORepl[Result] <> Result do Result := ORepl[Result];
end;

{ a phi whose operands are one value (or itself) is that value: replaced everywhere, until none is left }
procedure ORewriteUses; forward;
function ODispatched(G: Integer): Boolean; forward;
procedure ORemoveTrivialPhis;
var Changed: Boolean; B, K, N, P, Same, A: Integer;
begin
  SetLength(ORepl, ONCount);
  for N := 0 to ONCount - 1 do ORepl[N] := N;
  repeat
    Changed := False;
    for B := 0 to OBCount - 1 do
      for K := 0 to High(OB[B].Phis) do
      begin
        N := OB[B].Phis[K];
        if ORepl[N] <> N then Continue;
        Same := -1;
        for P := 0 to High(OB[B].Preds) do
        begin
          A := ORep(OPhiArg[ON[N].PhiArgs + P]);
          if (A = N) or (A = Same) then Continue;
          if Same >= 0 then begin Same := -2; Break; end;
          Same := A;
        end;
        if Same >= 0 then begin ORepl[N] := Same; Changed := True; end;
      end;
  until not Changed;
  ORewriteUses;
end;

{ each node's uses of a node ORepl replaces rewritten (its representative), the replaced phis dropped }
procedure ORewriteUses;
var B, K, J, N, NK: Integer; Keep: array of Integer;
begin
  for N := 0 to ONCount - 1 do
  begin
    { (the tagged stores' X and Y are registers, not nodes) }
    if not OHasNodeX(ON[N].Op) then Continue;
    ON[N].X := ORep(ON[N].X);
    if OHasNodeY(N) then ON[N].Y := ORep(ON[N].Y);
  end;
  for K := 0 to OFSCount - 1 do OFS[K].Node := ORep(OFS[K].Node);
  for K := 0 to OPhiArgCount - 1 do OPhiArg[K] := ORep(OPhiArg[K]);
  for B := 0 to OBCount - 1 do
  begin
    if OB[B].Term = otBr then
      case OB[B].TermTest of
        otbCmpI, otbCmpD: begin OB[B].TermX := ORep(OB[B].TermX); OB[B].TermY := ORep(OB[B].TermY); end;
        otbTruthyI, otbTruthyD, otbTruthyB: OB[B].TermX := ORep(OB[B].TermX);
        otbTagCmp:
          begin
            if OB[B].TermX >= 0 then OB[B].TermX := ORep(OB[B].TermX);
            if OB[B].TermY >= 0 then OB[B].TermY := ORep(OB[B].TermY);
          end;
      end;
    SetLength(Keep, Length(OB[B].Phis));
    NK := 0;
    for J := 0 to High(OB[B].Phis) do
      if ORepl[OB[B].Phis[J]] = OB[B].Phis[J] then begin Keep[NK] := OB[B].Phis[J]; Inc(NK); end;
    SetLength(OB[B].Phis, NK);
    for J := 0 to NK - 1 do OB[B].Phis[J] := Keep[J];
  end;
end;

{ loop header B's blocks (those that reach a back edge into B without passing B) into Body (OBCount long): False
  when no back edge enters B or a block of the loop comes before B (a loop entered other than through B) }
function OLoopBody(B: Integer; var Body: array of Boolean): Boolean;
var Work: array of Integer; NW, K, P, Q: Integer;
begin
  Result := False;
  for Q := 0 to OBCount - 1 do Body[Q] := False;
  SetLength(Work, OBCount);
  NW := 0;
  Body[B] := True;
  for K := 0 to High(OB[B].Preds) do
  begin
    P := OB[B].Preds[K];
    if (OB[P].RPO >= OB[B].RPO) and not Body[P] then begin Body[P] := True; Work[NW] := P; Inc(NW); end;
  end;
  if NW = 0 then Exit;
  while NW > 0 do
  begin
    Dec(NW);
    Q := Work[NW];
    if OB[Q].RPO < OB[B].RPO then Exit;
    for K := 0 to High(OB[Q].Preds) do
    begin
      P := OB[Q].Preds[K];
      if not Body[P] then begin Body[P] := True; Work[NW] := P; Inc(NW); end;
    end;
  end;
  Result := True;
end;

{ whether embedded instruction PC's baseline code changes no object's shape: typeof and not run no code of the
  program (they only write their own register) }
function OEmbedKeeps(PC: Integer): Boolean;
begin
  Result := OOpOf(OIns(PC)) in [opTypeof, opNot];
end;

{ whether block Q's instructions can change no object's shape: it embeds none that can and adds no property }
function OBlockKeepsShapes(Q: Integer): Boolean;
var PC: Integer;
begin
  Result := False;
  for PC := OB[Q].StartPC to OB[Q].EndPC do
  begin
    if OEmbed[PC] and not OEmbedKeeps(PC) then Exit;
    if (OOpOf(OIns(PC)) in [opSetProp, opDefProp, opDefField]) and ((OPropNew[PC] <> nil) or (ODefNew[PC] <> nil)) then
      Exit;
  end;
  Result := True;
end;

{ the blocks of the loops a shape fact from the entry reaches (OLoopFacts at their header) when no block before
  the header changes a shape (GoodFact: the loops' back edges check again what they lost), and of those that change
  no shape either, inside loops that change none (Good: nothing in them can change a prototype) }
procedure OFactLoops(var Good, GoodFact: array of Boolean);
var Bodies: array of array of Boolean; IsLoop, Keeps: array of Boolean; H, H2, Q: Integer; Ok, OkF: Boolean;
begin
  SetLength(Bodies, OBCount);
  SetLength(IsLoop, OBCount);
  SetLength(Keeps, OBCount);
  for Q := 0 to OBCount - 1 do
  begin
    Good[Q] := False; GoodFact[Q] := False; Keeps[Q] := OBlockKeepsShapes(Q);
  end;
  for H := 1 to OBCount - 1 do
  begin
    SetLength(Bodies[H], OBCount);
    IsLoop[H] := OLoopBody(H, Bodies[H]);
  end;
  for H := 1 to OBCount - 1 do
  begin
    if not IsLoop[H] then Continue;
    OkF := True;
    for Q := 1 to OBCount - 1 do
      if not Keeps[Q] and (OB[Q].RPO < OB[H].RPO) then OkF := False;
    Ok := OkF;
    for H2 := 1 to OBCount - 1 do
      if IsLoop[H2] and Bodies[H2][H] then
        for Q := 1 to OBCount - 1 do
          if Bodies[H2][Q] and not Keeps[Q] then Ok := False;
    for Q := 1 to OBCount - 1 do
      if Bodies[H][Q] then
      begin
        if Ok then Good[Q] := True;
        if OkF then GoodFact[Q] := True;
      end;
  end;
end;

{ whether element instruction PC may read its receiver from register S, the register it was moved from, which the
  bytecode reads no more: only where a collection keeps S until the instruction has run (S read after it, as in a
  loop that moves it again), or S is an inlined callee's, which no collection clears (ADR 0394) }
function OElemSrcKept(PC, S: Integer): Boolean;
begin
  if (PC >= OT^.CodeLen) or (OVFrame[PC] >= 0) then Result := S >= OT^.MaxRegs
  else Result := GCKeepsReg(OT, PC + 1, S);
end;

{ OElemChecked: the registers an element instruction of the region takes as its receiver (speculated: an
  elements store or a typed array) that are live at the entry, not captured, and that no instruction of the
  region writes (its own writes, an embedded instruction's, a call's from its register up; any other
  instruction counts as writing its A) }
procedure OElemCheckSet;
var Recv, PBad, PUse, Good, GoodFact: array of Boolean; V: TValue; K, D: Integer; En: PICEntry; Same: Boolean; MovSrc: array of Integer; B, PC, R, NR, WF, WT: Integer; I: QWord; Op: TOp;
  ERd: array[0..63] of Integer;

  procedure W(R: Integer);
  begin
    OWritten[R] := True;
    MovSrc[R] := -1;
  end;

begin
  SetLength(OElemChecked, ORegs);
  SetLength(OElemTA, ORegs);
  SetLength(OElemTAW, ORegs);
  SetLength(Recv, ORegs);
  SetLength(OWritten, ORegs);
  SetLength(MovSrc, ORegs);
  SetLength(OElemFrom, OVLen + 1);
  for PC := 0 to OVLen do OElemFrom[PC] := -1;
  SetLength(OShapeChk, ORegs);
  SetLength(OShapeChkKind, ORegs);
  SetLength(OShapeChkPC, ORegs);
  SetLength(OShapeChkCap, ORegs);
  SetLength(PBad, ORegs);
  SetLength(PUse, ORegs);
  SetLength(Good, OBCount);
  SetLength(GoodFact, OBCount);
  OFactLoops(Good, GoodFact);
  OFChkCount := 0;
  SetLength(OHoldChk, OVLen + 1);
  for PC := 0 to OVLen do OHoldChk[PC] := False;
  OHoldCount := 0;
  for R := 0 to ORegs - 1 do
  begin
    OShapeChk[R] := nil; OShapeChkKind[R] := 255; OShapeChkPC[R] := -1; PBad[R] := False; PUse[R] := False;
  end;
  for R := 0 to ORegs - 1 do
  begin
    OElemChecked[R] := False; Recv[R] := False; OWritten[R] := False; OElemTA[R] := -2;   { -2: no access yet }
    OElemTAW[R] := False;
  end;
  for B := 1 to OBCount - 1 do
  begin
    for R := 0 to ORegs - 1 do MovSrc[R] := -1;
    for PC := OB[B].StartPC to OB[B].EndPC do
    begin
      I := OIns(PC);
      Op := OOpOf(I);
      if OExit[PC] then Break;
      if not OEmbed[PC] and (OElemSpec[PC] >= 0) and (Op in [opGetElem, opSetElem]) then
      begin
        if Op = opGetElem then R := OB_(I) else R := OA(I);
        if (MovSrc[R] >= 0) and OElemSrcKept(PC, MovSrc[R]) then R := MovSrc[R];
        OElemFrom[PC] := R;
        Recv[R] := True;
        if Op = opSetElem then OElemTAW[R] := True;
        if OElemSpec[PC] = ELEM_ARRAY then OElemTA[R] := -1
        else if OElemTA[R] = -2 then OElemTA[R] := OElemSpec[PC]
        else if OElemTA[R] <> OElemSpec[PC] then OElemTA[R] := -1;
      end;
      { a one-shape get from a prototype in a loop that changes no shape: its holders checked at the entry }
      if not OEmbed[PC] and Good[B] and (Op in [opGetProp, opGetMethod]) and (OPropShape[PC] <> nil) and
         ((OFb(PC) and ofbElem) = 0) and
         (OPropIC[PC] <> nil) and (OPropAcc[PC] = nil) and (OPropNat[PC] = 0) and (OPropIC[PC]^.PolyCount = 1) and
         (OPropIC[PC]^.Poly0.Depth > 0) then
      begin
        En := @OPropIC[PC]^.Poly0;
        OHoldChk[PC] := True;
        Same := False;
        for K := 0 to OHoldCount - 1 do
          if (OHoldE[K]^.Shape = En^.Shape) and (OHoldE[K]^.Depth = En^.Depth) then
          begin
            Same := True;
            for D := 0 to En^.Depth - 1 do
              if OHoldE[K]^.Holder[D] <> En^.Holder[D] then Same := False;
            if Same then Break;
          end;
        if not Same then
        begin
          if OHoldCount >= Length(OHoldE) then
          begin
            SetLength(OHoldE, OHoldCount * 2 + 8);
            SetLength(OHoldPC, OHoldCount * 2 + 8);
          end;
          OHoldE[OHoldCount] := En;
          OHoldPC[OHoldCount] := PC;
          Inc(OHoldCount);
        end;
      end;
      { a property receiver: every one-shape instruction on it the same shape (a get's, the same kind) }
      if not OEmbed[PC] and (Op in [opGetProp, opGetMethod, opSetProp]) then
      begin
        if Op = opSetProp then R := OA(I) else R := OB_(I);
        if (R < ORegs) and GoodFact[B] then PUse[R] := True;
        if (R < ORegs) and not PBad[R] then
          if (OPropShape[PC] = nil) or ((Op = opSetProp) and (OPropNew[PC] <> nil)) or ((OFb(PC) and ofbElem) <> 0) then
            PBad[R] := True
          else if OShapeChk[R] = nil then
          begin
            OShapeChk[R] := OPropShape[PC]; OShapeChkPC[R] := PC;
            if Op <> opSetProp then OShapeChkKind[R] := OPropKind[PC];
          end
          else if OShapeChk[R] <> OPropShape[PC] then PBad[R] := True
          else if Op <> opSetProp then
            if OShapeChkKind[R] = 255 then OShapeChkKind[R] := OPropKind[PC]
            else if OShapeChkKind[R] <> OPropKind[PC] then PBad[R] := True;
      end;
      if OEmbed[PC] then
      begin
        OEmbedSets(I, ERd, NR, WF, WT);
        if WF >= 0 then for R := WF to Min(WT, ORegs - 1) do W(R);
      end;
      R := OWrites(I);
      if (R >= 0) and (R < ORegs) then W(R);
      case Op of
        opCall, opNew: for R := OA(I) to ORegs - 1 do W(R);
        opGetMethod: if OA(I) + 1 < ORegs then W(OA(I) + 1);
        opNop, opJmp, opJT, opJF, opJNullish, opJNotNullish, opJUndef, opJNotUndef, opJNLt, opJNLe, opJNGt, opJNGe,
        opJNSEq, opJSEq, opJNotArrIdx, opSetProp, opSetElem, opDefProp, opDefField, opDefFieldC, opCheckHole, opRet,
        opRetUndef, opThrow, opThrowConst: ;
      else
        if (OWrites(I) < 0) and (OA(I) < ORegs) then W(OA(I));
      end;
      { a move's target holds its source's value until either is written again (the source: the receiver's
        register must stay unwritten in the whole region to be checked, so its later writes need no tracking) }
      if not OEmbed[PC] and (Op = opMov) and (OA(I) < ORegs) and (OB_(I) < ORegs) and (OA(I) <> OB_(I)) then
        if MovSrc[OB_(I)] >= 0 then MovSrc[OA(I)] := MovSrc[OB_(I)] else MovSrc[OA(I)] := OB_(I);
    end;
  end;
  for R := 0 to ORegs - 1 do
  begin
    OElemChecked[R] := Recv[R] and not OWritten[R] and not OCaptured[R] and OLiveAt(OEntry, R);
    if not OElemChecked[R] or (OElemTA[R] < 0) then OElemTA[R] := -1;
    { a property receiver whose value now is an object of the shape (and kind) its instructions saw, one of them in
      a loop the fact reaches }
    if (OShapeChk[R] <> nil) and not PBad[R] and PUse[R] and not OWritten[R] and not OCaptured[R] and (OSpecFr <> nil) and
       OLiveAt(OEntry, R) then
    begin
      V := VStack[OSpecFr^.Base + R];
      if IsObject(V) and (PShape(ObjOf(V)^.Shape) = OShapeChk[R]) and
         ((OShapeChkKind[R] = 255) or (ObjOf(V)^.OKind = OShapeChkKind[R])) then
      begin
        OShapeChkKind[R] := ObjOf(V)^.OKind;
        OShapeChkCap[R] := ObjOf(V)^.InlineCap;
      end
      else OShapeChk[R] := nil;
    end
    else OShapeChk[R] := nil;
  end;
end;

{ the loop of header H as its code has it: the blocks that reach a jump back to H (a jump at or after H's start)
  without passing H. OLoopBody also takes in a cycle that only the region's entry makes a loop (a region entered at
  an inner loop's header: the outer loop's way back to it). False: none, or one the region enters elsewhere }
function OLoopTABody(H: Integer; var Body: array of Boolean): Boolean;
var Work: array of Integer; NW, K, P, Q: Integer; I: QWord;
begin
  Result := False;
  for Q := 0 to OBCount - 1 do Body[Q] := False;
  SetLength(Work, OBCount);
  NW := 0;
  Body[H] := True;
  for K := 0 to High(OB[H].Preds) do
  begin
    P := OB[H].Preds[K];
    if Body[P] or (OB[P].StartPC < 0) or (OB[P].EndPC < OB[H].StartPC) then Continue;
    I := OIns(OB[P].EndPC);
    if not ((OOpOf(I) = opJmp) or OIsCondJump(OOpOf(I))) or (OB[P].EndPC + 1 + OC(I) <> OB[H].StartPC) then Continue;
    Body[P] := True; Work[NW] := P; Inc(NW);
  end;
  if NW = 0 then Exit;
  while NW > 0 do
  begin
    Dec(NW);
    Q := Work[NW];
    if Q = 0 then Exit;
    for K := 0 to High(OB[Q].Preds) do
    begin
      P := OB[Q].Preds[K];
      if not Body[P] then begin Body[P] := True; Work[NW] := P; Inc(NW); end;
    end;
  end;
  Result := not Body[0];
end;

{ whether instruction PC (of a loop OLoopOnceSet keeps) stores nothing a read of a callee could see: no property,
  element, upvalue, global or captured register, and no code of its own (an embed) }
function OStoresNothing(PC: Integer): Boolean;
var I: QWord; R: Integer;
begin
  Result := False;
  if OEmbed[PC] then Exit;
  I := OIns(PC);
  case OOpOf(I) of
    opNop, opMov, opLoadK, opLoadI, opLoadUndef, opLoadNull, opLoadTrue, opLoadFalse, opLoadHole,
    opAdd, opSub, opMul, opDiv, opMod, opBitAnd, opBitOr, opBitXor, opShl, opShr, opUShr,
    opAddI, opSubI, opIncI, opBitAndI, opBitOrI, opBitXorI, opShlI, opShrI, opUShrI,
    opNeg, opBitNot, opNot, opToNum, opToNumeric, opTypeof,
    opEq, opNe, opSEq, opSNe, opLt, opLe, opGt, opGe, opGetElem, opGetProp, opGetLength, opGetGlobal, opGetUpv,
    opGetMethod, opCall, opRet, opRetUndef, opCheckHole,
    opJmp, opJT, opJF, opJNullish, opJNotNullish, opJUndef, opJNotUndef, opJNLt, opJNLe, opJNGt, opJNGe, opJNSEq,
    opJSEq, opJNotArrIdx: ;
  else Exit;
  end;
  R := OWrites(I);
  if (R >= 0) and (R < ORegs) and OCaptured[R] then Exit;
  if (OOpOf(I) = opGetMethod) and (OA(I) + 1 < ORegs) and OCaptured[OA(I) + 1] then Exit;
  Result := True;
end;

{ whether instruction PC can write register R: False only for one that writes no register, or only its A (a
  GetMethod also A + 1) }
function OMayWriteReg(PC, R: Integer): Boolean;
var I: QWord;
begin
  I := OIns(PC);
  case OOpOf(I) of
    opNop, opSetUpv, opSetGlobal, opSetGlobalRef, opSetGLex, opSetProp, opSetElem, opArrPush, opCheckHole, opRet, opRetUndef,
    opThrow, opJmp, opJT, opJF, opJNullish, opJNotNullish, opJUndef, opJNotUndef, opJNLt, opJNLe, opJNGt, opJNGe,
    opJNSEq, opJSEq, opJNotArrIdx: Result := False;
    opGetMethod: Result := (OA(I) = R) or (OA(I) + 1 = R);
    opMov, opLoadK, opLoadI, opLoadUndef, opLoadNull, opLoadTrue, opLoadFalse, opLoadHole, opGetUpv, opGetGlobal,
    opTypeofGlobal, opHasGlobalRef, opGetGLex, opGetProp, opGetElem, opGetLength, opIn, opInstanceof,
    opAdd, opSub, opMul, opDiv, opMod, opPow, opBitAnd, opBitOr, opBitXor, opShl, opShr, opUShr,
    opAddI, opSubI, opIncI, opBitAndI, opBitOrI, opBitXorI, opShlI, opShrI, opUShrI,
    opNeg, opBitNot, opNot, opTypeof, opToNum, opToNumeric, opToStr, opToPropKey,
    opEq, opNe, opSEq, opSNe, opLt, opLe, opGt, opGe, opCall, opNew, opNewObj, opNewArr, opClosure, opIterNext:
      Result := OA(I) = R;
  else Result := True;
  end;
end;

{ whether embed PC clears loop K's once slot (OOnceClr): K's own for-of step, or a polymorphic call's generic call
  no earlier loop clears }
function OOnceClears(PC, K: Integer): Boolean;
begin
  if OOpOf(OIns(PC)) = opIterNext then Result := (OOnceOf[PC] >= 0) and (OOnceOf[PC] shr 6 = K)
  else Result := (OVRole[PC] = 5) and (OOpOf(OIns(PC)) = opCall) and ((OOnceClr[PC] < 0) or (OOnceClr[PC] = K));
end;

{ OLoopOnce: the quiet loops and their gets' bits (the outermost such loop takes a get) }
procedure OLoopOnceSet;
var Body: array of Boolean; H, Q, K, P, PC, W, A, S, Bits, Q2, PC2, D: Integer; Ok, Quiet, Entry, Inv: Boolean; Op: TOp;
  I: QWord;
begin
  OLoopOnceCount := 0;
  SetLength(OOnceOf, OVLen + 1);
  SetLength(OOnceCallee, OVLen + 1);
  SetLength(OOnceGuardW, OVLen + 1);
  SetLength(OOnceClr, OVLen + 1);
  for PC := 0 to OVLen do
  begin
    OOnceOf[PC] := -1; OOnceCallee[PC] := -1; OOnceGuardW[PC] := -1; OOnceClr[PC] := -1;
  end;
  SetLength(Body, OBCount);
  for H := 1 to OBCount - 1 do
  begin
    if not OLoopTABody(H, Body) then Continue;
    { Entry: each edge into the loop an onLoopOnce can clear its bits on; Ok: the gets' checks hold too }
    Ok := True;
    Entry := True;
    for Q := 1 to OBCount - 1 do
    begin
      if not Body[Q] then Continue;
      for K := 0 to High(OB[Q].Preds) do
      begin
        P := OB[Q].Preds[K];
        if not Body[P] and ((Q <> H) or (OB[P].NSucc <> 1) or (OB[P].Term = otExit)) then Entry := False;
      end;
      if not Entry then Break;
      if not Ok then Continue;
      { (OBlockKeepsShapes but for its embeds, which the loop below takes) }
      for PC := OB[Q].StartPC to OB[Q].EndPC do
        if (OOpOf(OIns(PC)) in [opSetProp, opDefProp, opDefField]) and ((OPropNew[PC] <> nil) or (ODefNew[PC] <> nil)) then
          Ok := False;
      for PC := OB[Q].StartPC to OB[Q].EndPC do
      begin
        if OExit[PC] then Break;
        if OOpOf(OIns(PC)) in [opNewObj, opDefProp, opDefField] then Ok := False;
      end;
    end;
    if not Entry then Continue;
    Bits := 0;
    { the template's own for-of steps whose iterator and its next no instruction of the loop writes: a pass checks
      what cannot change about them (JitIterOnceD), later ones skip it }
    for Q := 1 to OBCount - 1 do
      if Body[Q] then
        for PC := OB[Q].StartPC to OB[Q].EndPC do
        begin
          if OExit[PC] then Break;
          if (OOpOf(OIns(PC)) <> opIterNext) or not OEmbed[PC] or (OVRole[PC] <> 0) or (OOnceOf[PC] >= 0) or
             (Bits >= 64) then Continue;
          A := OB_(OIns(PC));
          Inv := True;
          for Q2 := 1 to OBCount - 1 do
          begin
            if not Body[Q2] then Continue;
            for PC2 := OB[Q2].StartPC to OB[Q2].EndPC do
            begin
              if OExit[PC2] then Break;
              if OMayWriteReg(PC2, A) or OMayWriteReg(PC2, A + 1) then begin Inv := False; Break; end;
            end;
            if not Inv then Break;
          end;
          if not Inv then Continue;
          OOnceOf[PC] := OLoopOnceCount shl 6 + Bits;
          Inc(Bits);
        end;
    { the embeds: one that runs no code, or one that clears the loop's bits before it runs any (OOnceClears) }
    for Q := 1 to OBCount - 1 do
      if Ok and Body[Q] then
        for PC := OB[Q].StartPC to OB[Q].EndPC do
        begin
          if OExit[PC] then Break;
          if OEmbed[PC] and not OEmbedKeeps(PC) and not OOnceClears(PC, OLoopOnceCount) then
          begin
            Ok := False;
            Break;
          end;
        end;
    if Ok then
      for Q := 1 to OBCount - 1 do
        if Body[Q] then
          for PC := OB[Q].StartPC to OB[Q].EndPC do
          begin
            if OExit[PC] then Break;
            Op := OOpOf(OIns(PC));
            if (Op in [opGetProp, opGetMethod]) and (OOnceOf[PC] < 0) and (Bits < 64) then
            begin
              OOnceOf[PC] := OLoopOnceCount shl 6 + Bits;
              Inc(Bits);
            end;
          end;
    { a loop that stores nothing (but in its embeds that clear its bits first): its inlined calls' callees read
      once per entry into it }
    Quiet := Ok;
    for Q := 1 to OBCount - 1 do
      if Quiet and Body[Q] then
        for PC := OB[Q].StartPC to OB[Q].EndPC do
        begin
          if OExit[PC] then Break;
          if not OStoresNothing(PC) and (OVRole[PC] <> 1) and not (OEmbed[PC] and OOnceClears(PC, OLoopOnceCount)) then
          begin
            Quiet := False;
            Break;
          end;
        end;
    if Quiet then
      for Q := 1 to OBCount - 1 do
        if Body[Q] then
          for PC := OB[Q].StartPC to OB[Q].EndPC do
          begin
            if OExit[PC] then Break;
            { an inlined call (a jump to its site's guard, which compares with a closure) }
            if (OVRole[PC] <> 3) or (OVSite[PC] < 0) then Continue;
            S := OVSite[PC];
            if OSites[S].IsNew or OSites[S].IsFI or (OOpOf(OIns(PC)) <> opJmp) then Continue;
            { the instruction of this block that last wrote the callee's register: a read of a callee }
            A := OSites[S].A;
            W := PC - 1;
            while W >= OB[Q].StartPC do
            begin
              I := OIns(W);
              if (OWrites(I) = A) or ((OOpOf(I) = opGetMethod) and (OA(I) + 1 = A)) or
                 ((OOpOf(I) in [opCall, opNew]) and (OA(I) <= A)) or (OVRole[W] = 1) then Break;
              Dec(W);
            end;
            if (W < OB[Q].StartPC) or (OVRole[W] = 1) or (OWrites(OIns(W)) <> A) then Continue;
            if OSites[S].Cell = nil then
            begin
              { a callee of no one closure read from the region's own closure (the same value on each pass): its
                guard's template checks, or its dispatch's tests, once their pass found the template }
              if (OVRole[W] <> 0) or (OOpOf(OIns(W)) <> opGetUpv) then Continue;
              D := PC + 1 + OC(OIns(PC));
              if (D = OSites[S].Guard) and not ODispatched(D) then
              begin
                if (OBlockOf[D] >= 0) and Body[OBlockOf[D]] and (OOnceOf[D] < 0) and (Bits < 64) then
                begin
                  OOnceOf[D] := OLoopOnceCount shl 6 + Bits;
                  Inc(Bits);
                end;
              end
              else
                while (D > 0) and (D < OVLen) and (OVRole[D] = 4) and (OA(OIns(D)) = A) and (OBlockOf[D] >= 0) and
                      Body[OBlockOf[D]] do
                begin
                  if (OOnceOf[D] < 0) and (Bits < 64) then
                  begin
                    OOnceOf[D] := OLoopOnceCount shl 6 + Bits;
                    Inc(Bits);
                  end;
                  D := D + 1 + OC(OIns(D));
                end;
              Continue;
            end;
            if (PC + 1 + OC(OIns(PC)) <> OSites[S].Guard) or (OBlockOf[OSites[S].Guard] < 0) or
               not Body[OBlockOf[OSites[S].Guard]] then Continue;
            Op := OOpOf(OIns(W));
            if Op in [opGetProp, opGetMethod] then
            begin
              if (OOnceOf[W] < 0) or (OOnceOf[W] shr 6 <> OLoopOnceCount) then Continue;
              { a folded getter's or byteLength's bit says its holders were checked, not that it read the closure }
              if (OPropAcc[W] <> nil) or (OPropNat[W] <> 0) then Continue;
            end
            else if Op in [opGetUpv, opGetGlobal] then
            begin
              if (OOnceOf[W] >= 0) or (Bits >= 64) then Continue;
              OOnceOf[W] := OLoopOnceCount shl 6 + Bits;
              Inc(Bits);
            end
            else Continue;
            OOnceCallee[W] := S;
            OOnceGuardW[OSites[S].Guard] := W;
          end;
    if Bits = 0 then Continue;
    { its embeds that clear its bits }
    for Q := 1 to OBCount - 1 do
      if Body[Q] then
        for PC := OB[Q].StartPC to OB[Q].EndPC do
        begin
          if OExit[PC] then Break;
          if OEmbed[PC] and OOnceClears(PC, OLoopOnceCount) then OOnceClr[PC] := OLoopOnceCount;
        end;
    if OLoopOnceCount >= Length(OLoopOnce) then SetLength(OLoopOnce, OLoopOnceCount * 2 + 4);
    OLoopOnce[OLoopOnceCount].H := H;
    OLoopOnce[OLoopOnceCount].Slot := -1;
    OLoopOnce[OLoopOnceCount].Quiet := Quiet;
    Inc(OLoopOnceCount);
  end;
end;

{ OLTC: the loops whose views can be cached on the edges into them (after OElemCheckSet, which sets OElemFrom) }
procedure OLoopTASet;
var Body, Wr, Wt: array of Boolean; Kd: array of Integer; H, Q, K, P, PC, R, C: Integer; Ok: Boolean; I: QWord;
  Op: TOp;
begin
  OLTCCount := 0;
  SetLength(OLTCOf, OVLen + 1);
  for PC := 0 to OVLen do OLTCOf[PC] := -1;
  { (a region with no typed array access has nothing to cache) }
  Ok := False;
  for PC := 0 to OVLen - 1 do
    if (OElemFrom[PC] >= 0) and (OElemSpec[PC] >= 0) and (OElemSpec[PC] <> ELEM_ARRAY) then begin Ok := True; Break; end;
  if not Ok then Exit;
  SetLength(Body, OBCount);
  SetLength(Wr, ORegs); SetLength(Wt, ORegs); SetLength(Kd, ORegs);
  for H := 1 to OBCount - 1 do
  begin
    if not OLoopTABody(H, Body) then Continue;
    Ok := True;
    for R := 0 to ORegs - 1 do begin Wr[R] := False; Wt[R] := False; Kd[R] := -2; end;
    for Q := 1 to OBCount - 1 do
    begin
      if not Body[Q] then Continue;
      { the loop is entered only at its header, from blocks that go nowhere else }
      for K := 0 to High(OB[Q].Preds) do
      begin
        P := OB[Q].Preds[K];
        if not Body[P] and ((Q <> H) or (OB[P].NSucc <> 1) or (OB[P].Term = otExit)) then Ok := False;
      end;
      for PC := OB[Q].StartPC to OB[Q].EndPC do
      begin
        I := OIns(PC);
        Op := OOpOf(I);
        if OExit[PC] then Break;
        if (OEmbed[PC] and not OEmbedKeeps(PC)) or (Op in [opNewObj, opDefProp, opDefField]) then begin Ok := False; Break; end;
        if (OElemSpec[PC] >= 0) and (Op in [opGetElem, opSetElem]) and (OElemFrom[PC] >= 0) then
        begin
          R := OElemFrom[PC];
          if Op = opSetElem then Wt[R] := True;
          if OElemSpec[PC] = ELEM_ARRAY then Kd[R] := -1
          else if Kd[R] = -2 then Kd[R] := OElemSpec[PC]
          else if Kd[R] <> OElemSpec[PC] then Kd[R] := -1;
        end;
        R := OWrites(I);
        if (R >= 0) and (R < ORegs) then Wr[R] := True;
        case Op of
          opCall, opNew: for R := OA(I) to ORegs - 1 do Wr[R] := True;
          opGetMethod: if OA(I) + 1 < ORegs then Wr[OA(I) + 1] := True;
          opNop, opJmp, opJT, opJF, opJNullish, opJNotNullish, opJUndef, opJNotUndef, opJNLt, opJNLe, opJNGt, opJNGe,
          opJNSEq, opJSEq, opJNotArrIdx, opSetProp, opSetElem, opDefProp, opDefField, opDefFieldC, opCheckHole, opRet,
          opRetUndef, opThrow, opThrowConst: ;
        else
          if (OWrites(I) < 0) and (OA(I) < ORegs) then Wr[OA(I)] := True;
        end;
      end;
      if not Ok then Break;
    end;
    if not Ok then Continue;
    for R := 0 to ORegs - 1 do
    begin
      if (Kd[R] < 0) or Wr[R] or OCaptured[R] or (OB[H].InKinds[R] <> vkTag) then Continue;
      if OLTCCount >= Length(OLTC) then SetLength(OLTC, OLTCCount * 2 + 4);
      C := OLTCCount;
      OLTC[C].H := H; OLTC[C].R := R; OLTC[C].Kind := Kd[R]; OLTC[C].W := Wt[R]; OLTC[C].Slot := -1;
      Inc(OLTCCount);
      for Q := 1 to OBCount - 1 do
        if Body[Q] then
          for PC := OB[Q].StartPC to OB[Q].EndPC do
          begin
            if OExit[PC] then Break;
            if (OElemSpec[PC] >= 0) and (OOpOf(OIns(PC)) in [opGetElem, opSetElem]) and (OElemFrom[PC] = R) and
               (OLTCOf[PC] < 0) then OLTCOf[PC] := C;
          end;
    end;
  end;
end;

{ a check of register R at the end of block P (whose only successor is the block at PC, its frame state OMap's) that
  it holds an object of shape Sh, kind Kind (255 any) and an inline capacity of at least Cap }
procedure ORepair(P, PC, R: Integer; Sh: PShape; Kind: Byte; Cap: Word; Fb: Integer);
var N: Integer;
begin
  { (a number the block holds as a node alone: the check has to find it in VStack, not what R held before) }
  if OMap[R] >= 0 then OEmitNode(P, onFlush, vkNone, OMap[R], -1, R);
  if OFChkCount >= Length(OFChk) then SetLength(OFChk, OFChkCount * 2 + 16);
  OFChk[OFChkCount].R := R; OFChk[OFChkCount].Shape := Sh; OFChk[OFChkCount].Kind := Kind; OFChk[OFChkCount].Cap := Cap;
  N := OEmitNode(P, onFactCheck, vkNone, -1, -1, OFChkCount or (Int64(Fb) shl 32));
  if OFail then Exit;
  OGuard(N, PC);
  Inc(OFChkCount);
end;

{ the first property instruction on register R from block B on (following only successors), before anything writes
  R or can change a shape: -1 none, or one where such a check failed before }
function OUsedSoon(B, R: Integer): Integer;
var Q, PC, K: Integer; I: QWord; Op: TOp;
begin
  Result := -1;
  Q := B;
  for K := 0 to 3 do
  begin
    for PC := OB[Q].StartPC to OB[Q].EndPC do
    begin
      I := OIns(PC);
      Op := OOpOf(I);
      if OEmbed[PC] then
      begin
        if not OEmbedKeeps(PC) then Exit;
        Continue;
      end;
      if ((Op in [opGetProp, opGetMethod]) and (OB_(I) = R)) or ((Op = opSetProp) and (OA(I) = R)) then
      begin
        if (OFb(PC) and ofbElem) = 0 then Result := PC;
        Exit;
      end;
      if OWrites(I) = R then Exit;
      if (Op in [opCall, opNew]) and (OA(I) <= R) then Exit;
    end;
    if (OB[Q].NSucc <> 1) or (OB[Q].Term = otExit) or (OB[OB[Q].Succ[0]].RPO <= OB[Q].RPO) then Exit;
    Q := OB[Q].Succ[0];
  end;
end;

{ loop header B's shape facts: each register that is a property receiver in the loop, that no instruction of the
  loop writes and that no add of the loop takes, keeps the shape, kind and inline capacity bound its entry
  predecessors (all built) agree on. The loop's back edges (each from a block whose only successor is B) check
  again at their end what their block lost (code the loop embeds may have changed the object). None for a loop
  entered other than through B }
procedure OLoopFacts(B: Integer);
var Body, Wr, Use, Bad: array of Boolean; Fb: array of Integer; K, P, Q, E, PC, R, NR, WF, WT, X: Integer;
  I: QWord; Op: TOp; Same: Boolean; ERd: array[0..63] of Integer;
begin
  E := -1;
  SetLength(Body, OBCount);
  if not OLoopBody(B, Body) then Exit;
  for K := 0 to High(OB[B].Preds) do
  begin
    P := OB[B].Preds[K];
    if OB[P].RPO >= OB[B].RPO then
    begin
      if (OB[P].NSucc <> 1) or (OB[P].Term = otExit) then Exit;
    end
    else if OEndShape[P] = nil then Exit
    else if E < 0 then E := P;
  end;
  if E < 0 then Exit;
  SetLength(Wr, ORegs);
  SetLength(Use, ORegs);
  SetLength(Bad, ORegs);
  SetLength(Fb, ORegs);
  for R := 0 to ORegs - 1 do Fb[R] := -1;
  for Q := 0 to OBCount - 1 do
    if Body[Q] then
      for PC := OB[Q].StartPC to OB[Q].EndPC do
      begin
        I := OIns(PC);
        Op := OOpOf(I);
        if OEmbed[PC] then
        begin
          OEmbedSets(I, ERd, NR, WF, WT);
          if WF >= 0 then for R := WF to Min(WT, ORegs - 1) do Wr[R] := True;
          Continue;
        end;
        X := -1;
        case Op of
          opSetProp, opDefProp, opDefField:
            begin
              if (OA(I) < ORegs) and ((OPropNew[PC] <> nil) or (ODefNew[PC] <> nil)) then Bad[OA(I)] := True;
              if Op = opSetProp then X := OA(I);
            end;
          opGetProp, opGetMethod:
            begin
              X := OB_(I);
              if (Op = opGetMethod) and (OA(I) + 1 < ORegs) then Wr[OA(I) + 1] := True;
            end;
          opCall, opNew:
            for R := OA(I) to ORegs - 1 do Wr[R] := True;
        end;
        if (X >= 0) and (X < ORegs) then
        begin
          Use[X] := True;
          if Fb[X] < 0 then Fb[X] := PC;
          if (OFb(PC) and ofbElem) <> 0 then Bad[X] := True;
        end;
        R := OWrites(I);
        if (R >= 0) and (R < ORegs) then Wr[R] := True;
      end;
  for R := 0 to ORegs - 1 do
  begin
    if Wr[R] or Bad[R] or not Use[R] or OCaptured[R] or (OEndShape[E][R] = nil) then Continue;
    Same := True;
    for K := 0 to High(OB[B].Preds) do
    begin
      P := OB[B].Preds[K];
      if (OB[P].RPO < OB[B].RPO) and
         ((OEndShape[P][R] <> OEndShape[E][R]) or (OEndKind[P][R] <> OEndKind[E][R])) then Same := False;
    end;
    if Same then
    begin
      OFactShape[R] := OEndShape[E][R];
      OFactKind[R] := OEndKind[E][R];
      OFactInl[R] := OEndInl[E][R];
      for K := 0 to High(OB[B].Preds) do
        if (OB[OB[B].Preds[K]].RPO < OB[B].RPO) and (OEndInl[OB[B].Preds[K]][R] < OFactInl[R]) then
          OFactInl[R] := OEndInl[OB[B].Preds[K]][R];
      if OAsmShape[B] = nil then
      begin
        SetLength(OAsmShape[B], ORegs);
        SetLength(OAsmKind[B], ORegs);
        SetLength(OAsmInl[B], ORegs);
        SetLength(OAsmFb[B], ORegs);
      end;
      OAsmShape[B][R] := OFactShape[R];
      OAsmKind[B][R] := OFactKind[R];
      OAsmInl[B][R] := OFactInl[R];
      OAsmFb[B][R] := Fb[R];
    end;
  end;
end;

{ whether block P still goes to B, and only to B: a jump to it (a branch OTerminator folded to its other way leaves
  P among B's predecessors, an edge never taken, and code at P's end runs on that other way) }
function OOnlyTo(P, B: Integer): Boolean;
begin
  Result := (OB[P].NSucc = 1) and (OB[P].Term <> otExit) and (OB[P].Succ[0] = B);
end;

{ join B (its predecessors all built): when some predecessors know register R's shape and kind, the rest know
  nothing of it, each of those has B as its only successor (OOnlyTo), and a property instruction soon after B takes R, those
  check it at their end (onFactCheck, a failure resuming at B), so B knows it too }
procedure OJoinRepair(B, R: Integer);
var K, P, F, Fb: Integer; Cap: Word; Saved: array of Integer;
begin
  if OCaptured[R] then Exit;
  F := -1;
  for K := 0 to High(OB[B].Preds) do
  begin
    P := OB[B].Preds[K];
    if OEndShape[P][R] = nil then
    begin
      if not OOnlyTo(P, B) or (OB[P].EndMap = nil) then Exit;
    end
    else if F < 0 then F := P
    else if (OEndShape[P][R] <> OEndShape[F][R]) or (OEndKind[P][R] <> OEndKind[F][R]) then Exit;
  end;
  if F < 0 then Exit;
  Cap := OEndInl[F][R];
  for K := 0 to High(OB[B].Preds) do
  begin
    P := OB[B].Preds[K];
    if (OEndShape[P][R] <> nil) and (OEndInl[P][R] < Cap) then Cap := OEndInl[P][R];
  end;
  Fb := -1;
  for K := 0 to High(OB[B].Preds) do
    if OEndShape[OB[B].Preds[K]][R] = nil then
    begin
      if Fb < 0 then
      begin
        Fb := OUsedSoon(B, R);
        if Fb < 0 then Exit;
      end;
      P := OB[B].Preds[K];
      Saved := Copy(OMap);
      Move(OB[P].EndMap[0], OMap[0], ORegs * SizeOf(Integer));
      ORepair(P, OB[B].StartPC, R, OEndShape[F][R], OEndKind[F][R], Cap, Fb);
      Move(Saved[0], OMap[0], ORegs * SizeOf(Integer));
      if OFail then Exit;
      OEndShape[P][R] := OEndShape[F][R]; OEndKind[P][R] := OEndKind[F][R]; OEndInl[P][R] := Cap;
      OEndCap[P][R] := 0;
    end;
end;

{ the end of block B: what a loop header it jumps back to assumes of each register (OLoopFacts), checked again when
  B lost it }
procedure OLatchRepair(B: Integer);
var H, R: Integer;
begin
  if (OB[B].NSucc <> 1) or (OB[B].Term = otExit) then Exit;
  H := OB[B].Succ[0];
  if (OB[H].RPO > OB[B].RPO) or (OAsmShape[H] = nil) then Exit;
  for R := 0 to ORegs - 1 do
  begin
    if OAsmShape[H][R] = nil then Continue;
    if (OFactShape[R] = OAsmShape[H][R]) and ((OAsmKind[H][R] = 255) or (OFactKind[R] = OAsmKind[H][R])) and
       (OFactInl[R] >= OAsmInl[H][R]) then Continue;
    ORepair(B, OB[H].StartPC, R, OAsmShape[H][R], OAsmKind[H][R], OAsmInl[H][R], OAsmFb[H][R]);
    if OFail then Exit;
    OFactShape[R] := OAsmShape[H][R]; OFactKind[R] := OAsmKind[H][R]; OFactInl[R] := OAsmInl[H][R];
  end;
end;

{ property get PC's value can serve later gets of its receiver and key (OBuildSSA): a data property of one
  receiver shape, no getter }
function OLoadPlain(PC: Integer): Boolean;
begin
  Result := (OPropShape[PC] <> nil) and (OPropSlot[PC] >= 0) and (OPropAcc[PC] = nil) and (OPropNat[PC] = 0) and
    (OPropIC[PC] <> nil);
end;

{ the register holding what property get PC would read (an earlier get of its receiver's value and key, the
  register not written since), -1 none, or none known to be of the kind PC's feedback promises: what follows PC is
  compiled for that kind, which a reused value gets no guard for }
function OLoadFind(PC: Integer): Integer;
var L, Rv: Integer; K: PStr;
begin
  Result := -1;
  Rv := OValId[OB_(OIns(PC))];
  K := OPropIC[PC]^.Key;
  for L := OLdN - 1 downto 0 do
    if (OLd[L].Recv = Rv) and (OLd[L].Key = K) and (OValId[OLd[L].T] = OLd[L].TId) and
       (OMap[OLd[L].T] = OLd[L].Node) then
    begin
      if (OPropVK[PC] <> vkTag) and ((OLd[L].Node < 0) or (ON[OLd[L].Node].Kind <> OPropVK[PC])) then Exit;
      Exit(OLd[L].T);
    end;
end;

{ the gets a store of key K can change forgotten (K nil: all of them) }
procedure OLdForget(K: PStr);
var L, J: Integer;
begin
  if K = nil then begin OLdN := 0; Exit; end;
  J := 0;
  for L := 0 to OLdN - 1 do
    if OLd[L].Key <> K then begin OLd[J] := OLd[L]; Inc(J); end;
  OLdN := J;
end;

procedure OValNew(R: Integer); inline;
begin
  OValId[R] := OValNext;
  Inc(OValNext);
end;

{ what property get, method get or store PC (OBuildSSA, after OLdAfter) leaves known about its receiver holds for
  every register with the receiver's value number: the same object (an inlined field initializer's this and its
  constructor's, a variable and the temporary it was copied from; not a captured register: only an embedded call
  writes one today, renewing every number, but an inlined upvalue store would write it without a new one) }
procedure OFactShare(PC: Integer);
var I: QWord; X, R: Integer;
begin
  I := OIns(PC);
  case OOpOf(I) of
    opGetProp: begin X := OB_(I); if X = OA(I) then Exit; end;
    opGetMethod: X := OA(I) + 1;
    opSetProp, opDefProp, opDefField: X := OA(I);
  else Exit;
  end;
  if OCaptured[X] then Exit;
  for R := 0 to ORegs - 1 do
    if (R <> X) and (OValId[R] = OValId[X]) and not OCaptured[R] then
    begin
      OFactShape[R] := OFactShape[X]; OFactKind[R] := OFactKind[X];
      OFactCap[R] := OFactCap[X]; OFactInl[R] := OFactInl[X];
    end;
end;

{ after instruction PC (its receiver's value number RecvId before it, for a get; Reused the register it took its
  value from, -1 none): the value numbers of what it wrote, the get it adds, the gets it can change forgotten }
procedure OLdAfter(PC, RecvId, Reused: Integer);
var I: QWord; Op: TOp; R, WF, WT, NR: Integer; Rd: array[0..63] of Integer;
begin
  I := OIns(PC);
  Op := OOpOf(I);
  if OEmbed[PC] then
  begin
    { the baseline's code: anything }
    OLdForget(nil);
    for R := 0 to ORegs - 1 do OValNew(R);
    Exit;
  end;
  if OVRole[PC] = 1 then
  begin
    { an inlined call's guard (the call made by the code after it): a constructor's new object and its field
      initializer's closure }
    if OSites[OVSite[PC]].IsNew then
    begin
      OValNew(OA(I) + 1);
      if OSites[OVSite[PC]].FiSite >= 0 then OValNew(OSites[OSites[OVSite[PC]].FiSite].A);
    end;
    Exit;
  end;
  case Op of
    opMov:
      begin
        OValId[OA(I)] := OValId[OB_(I)];
        Exit;
      end;
    opGetProp:
      begin
        if Reused >= 0 then
        begin
          OValId[OA(I)] := OValId[Reused];
          Exit;
        end;
        OValNew(OA(I));
        if OLoadPlain(PC) then
        begin
          if OLdN >= 64 then
          begin
            Move(OLd[1], OLd[0], 63 * SizeOf(TOLoad));
            OLdN := 63;
          end;
          if OLdN >= Length(OLd) then SetLength(OLd, 64);
          OLd[OLdN].Recv := RecvId; OLd[OLdN].Key := OPropIC[PC]^.Key; OLd[OLdN].T := OA(I);
          OLd[OLdN].TId := OValId[OA(I)]; OLd[OLdN].Node := OMap[OA(I)];
          Inc(OLdN);
        end;
        Exit;
      end;
    opSetProp, opDefProp, opDefField:
      begin
        { a store of its key; an add to an object the region did not allocate since its last embed also changes
          that object's shape (other registers may hold it) }
        if (OPropIC[PC] = nil) or ((OPropNew[PC] <> nil) and not (OFactCap[OA(I)] > OPropSlot[PC])) then OLdForget(nil)
        else OLdForget(OPropIC[PC]^.Key);
        Exit;
      end;
    opGetMethod:
      begin
        { this: the receiver copied into A + 1 (its value), the method into A }
        R := OValId[OB_(I)];
        OValNew(OA(I));
        OValId[OA(I) + 1] := R;
        Exit;
      end;
    opNop, opJmp, opCheckHole: Exit;
  end;
  if OIsCondJump(Op) then Exit;
  if not ((Op in [opGetMethod, opGetLength, opLoadK, opLoadI, opLoadUndef, opLoadNull, opLoadTrue, opLoadFalse,
     opLoadHole, opAdd, opSub, opMul, opDiv, opMod, opBitAnd, opBitOr, opBitXor, opShl, opShr, opUShr, opEq, opNe,
     opSEq, opSNe, opLt, opLe, opGt, opGe, opAddI, opSubI, opIncI, opBitAndI, opBitOrI, opBitXorI, opShlI, opShrI,
     opUShrI, opNeg, opBitNot, opNot, opTypeof, opToNum, opToNumeric, opGetUpv, opGetGlobal, opGetElem, opNewObj,
     opClosure, opNewArr]) or
     ((Op = opCall) and (OMathSpec[PC] >= 0) and (ODVSpec[PC] = 0))) then OLdForget(nil);
  if (Op = opCall) and (OMathSpec[PC] >= 0) and (ODVSpec[PC] = 0) then OValNew(OA(I))
  else if OEmbedSets(I, Rd, NR, WF, WT) then
  begin
    if WF >= 0 then
      for R := WF to Min(WT, ORegs - 1) do OValNew(R);
  end
  else
    for R := 0 to ORegs - 1 do OValNew(R);
end;

function OBuildSSA: Boolean;
var Stack: array of Integer; Idx: array of Integer; NS, B, S, K, R, P, PC, N, V, Ph, L: Integer;
  Flushed, SavedMap: array of Integer;
  Phis: array of record B, R, N: Integer; end; NPhis: Integer; Visited, Body: array of Boolean;
  FactS: PShape; FactK: Byte; FactC, FactI: Word; NR, WF, WT: Integer; ERd: array[0..63] of Integer;
  RecvId, K2: Integer; LdPreds: array of Integer;
begin
  Result := False;
  FactS := nil; FactK := 255;
  SetLength(OValId, ORegs);
  SetLength(OObjVal, 0);
  OObjB := -1;
  SetLength(OEndValId, 0); SetLength(OEndValId, OBCount);
  SetLength(OEndLd, 0); SetLength(OEndLd, OBCount);
  SetLength(OLd, 64);
  OValNext := 0; OLdN := 0; OReuseT := -1;
  RecvId := -1;
  { reverse postorder }
  SetLength(Visited, OBCount);
  SetLength(Stack, OBCount + 1);
  SetLength(Idx, OBCount + 1);
  SetLength(OOrder, OBCount);
  OOrderCount := 0;
  NS := 0;
  Stack[0] := 0; Idx[0] := 0; NS := 1; Visited[0] := True;
  while NS > 0 do
  begin
    B := Stack[NS - 1];
    if Idx[NS - 1] < OB[B].NSucc then
    begin
      S := OB[B].Succ[Idx[NS - 1]];
      Inc(Idx[NS - 1]);
      if not Visited[S] then
      begin
        Visited[S] := True;
        Stack[NS] := S; Idx[NS] := 0; Inc(NS);
      end;
    end
    else
    begin
      OOrder[OOrderCount] := B; Inc(OOrderCount);
      Dec(NS);
    end;
  end;
  for K := 0 to (OOrderCount div 2) - 1 do
  begin
    B := OOrder[K]; OOrder[K] := OOrder[OOrderCount - 1 - K]; OOrder[OOrderCount - 1 - K] := B;
  end;
  for K := 0 to OOrderCount - 1 do OB[OOrder[K]].RPO := K;
  { the blocks in that order }
  SetLength(OMap, ORegs);
  SetLength(OHeldTag, ORegs);
  SetLength(OUpvNode, 0); SetLength(OUpvEp, 0); SetLength(OUpvBlk, 0);
  OUpvEpoch := 0; OUpvB := -1;
  SetLength(OFactShape, ORegs);
  SetLength(OFactKind, ORegs);
  SetLength(OFactCap, ORegs);
  SetLength(OEndCap, OBCount);
  SetLength(OFactInl, ORegs);
  SetLength(OEndInl, OBCount);
  SetLength(OAsmShape, 0); SetLength(OAsmKind, 0); SetLength(OAsmInl, 0); SetLength(OAsmFb, 0);
  SetLength(OAsmShape, OBCount); SetLength(OAsmKind, OBCount); SetLength(OAsmInl, OBCount); SetLength(OAsmFb, OBCount);
  SetLength(OEndShape, OBCount);
  SetLength(OEndKind, OBCount);
  NPhis := 0;
  for K := 0 to OOrderCount - 1 do
  begin
    B := OOrder[K];
    if B = 0 then
    begin
      { the entry: each live register of a number or boolean kind loaded and checked }
      for R := 0 to ORegs - 1 do
      begin
        OMap[R] := -1;
        if (OB[0].InKinds[R] in [vkInt, vkDbl, vkBool]) and OLiveAt(OEntry, R) then
        begin
          N := OEmitNode(0, onEntry, OB[0].InKinds[R], -1, -1, R);
          ON[N].PC := OEntry;   { (no frame state: VStack is unchanged) }
          ON[N].FS := OFSCount; ON[N].FSN := 0;
          OMap[R] := N;
        end;
      end;
      { the element receivers the region never writes: checked here once }
      OElemCheckSet;
      OLoopTASet;
      OLoopOnceSet;
      for R := 0 to ORegs - 1 do
        if OElemChecked[R] then
        begin
          N := OEmitNode(0, onElemRecv, vkNone, -1, -1, R or (Int64(OElemTA[R] + 1) shl 32));
          ON[N].PC := OEntry;
          ON[N].FS := OFSCount; ON[N].FSN := 0;
        end;
      for R := 0 to ORegs - 1 do
        if OShapeChk[R] <> nil then
        begin
          N := OEmitNode(0, onEntryShape, vkNone, -1, -1, R or (Int64(OShapeChkPC[R]) shl 32));
          ON[N].PC := OEntry;
          ON[N].FS := OFSCount; ON[N].FSN := 0;
        end;
      for R := 0 to OHoldCount - 1 do
      begin
        N := OEmitNode(0, onEntryHolder, vkNone, -1, -1, R or (Int64(OHoldPC[R]) shl 32));
        ON[N].PC := OEntry;
        ON[N].FS := OFSCount; ON[N].FSN := 0;
      end;
      if OSiteCount > 0 then
      begin
        N := OEmitNode(0, onRoom, vkNone, -1, -1, 0);
        ON[N].PC := OEntry;
        ON[N].FS := OFSCount; ON[N].FSN := 0;
      end;
    end
    else if (Length(OB[B].Preds) = 1) and (OB[OB[B].Preds[0]].RPO < OB[B].RPO) then
      Move(OB[OB[B].Preds[0]].EndMap[0], OMap[0], ORegs * SizeOf(Integer))
    else
    begin
      { a join: a phi for each live register of a number or boolean kind }
      PC := OB[B].StartPC;
      for R := 0 to ORegs - 1 do
      begin
        OMap[R] := -1;
        if (OB[B].InKinds[R] in [vkInt, vkDbl, vkBool]) and OLiveAt(PC, R) then
        begin
          N := ONew(onPhi, OB[B].InKinds[R], -1, -1, 0);
          if OFail then Exit;
          ON[N].Blk := B;
          ON[N].Reg := R;
          L := Length(OB[B].Phis);
          SetLength(OB[B].Phis, L + 1);
          OB[B].Phis[L] := N;
          OMap[R] := N;
          if NPhis >= Length(Phis) then SetLength(Phis, NPhis * 2 + 64);
          Phis[NPhis].B := B; Phis[NPhis].R := R; Phis[NPhis].N := N;
          Inc(NPhis);
        end;
      end;
    end;
    { the shapes known: a single predecessor's at its end, else none }
    if (B > 0) and (Length(OB[B].Preds) = 1) and (OB[OB[B].Preds[0]].RPO < OB[B].RPO) and
       (OEndShape[OB[B].Preds[0]] <> nil) then
    begin
      Move(OEndShape[OB[B].Preds[0]][0], OFactShape[0], ORegs * SizeOf(PShape));
      Move(OEndKind[OB[B].Preds[0]][0], OFactKind[0], ORegs);
      Move(OEndCap[OB[B].Preds[0]][0], OFactCap[0], ORegs * SizeOf(Word));
      Move(OEndInl[OB[B].Preds[0]][0], OFactInl[0], ORegs * SizeOf(Word));
    end
    else
    begin
      FillChar(OFactShape[0], ORegs * SizeOf(PShape), 0);
      FillChar(OFactKind[0], ORegs, 255);
      FillChar(OFactCap[0], ORegs * SizeOf(Word), 0);
      FillChar(OFactInl[0], ORegs * SizeOf(Word), 0);
      { a merge whose predecessors all come before it: what every one of them knows at its end (a shape and kind
        they agree on, the smallest inline capacity) }
      V := Ord((B > 0) and (Length(OB[B].Preds) > 1));
      if V = 1 then
        for P := 0 to High(OB[B].Preds) do
          if (OB[OB[B].Preds[P]].RPO >= OB[B].RPO) or (OEndShape[OB[B].Preds[P]] = nil) then V := 0;
      if V = 1 then
      begin
        for R := 0 to ORegs - 1 do OJoinRepair(B, R);
        S := OB[B].Preds[0];
        for R := 0 to ORegs - 1 do
        begin
          OFactInl[R] := OEndInl[S][R];
          for P := 1 to High(OB[B].Preds) do
            if OEndInl[OB[B].Preds[P]][R] < OFactInl[R] then OFactInl[R] := OEndInl[OB[B].Preds[P]][R];
          if OEndShape[S][R] = nil then Continue;
          V := 1;
          for P := 1 to High(OB[B].Preds) do
            if (OEndShape[OB[B].Preds[P]][R] <> OEndShape[S][R]) or (OEndKind[OB[B].Preds[P]][R] <> OEndKind[S][R]) then
              V := 0;
          if V = 0 then Continue;
          OFactShape[R] := OEndShape[S][R];
          OFactKind[R] := OEndKind[S][R];
          OFactCap[R] := OEndCap[S][R];
          for P := 1 to High(OB[B].Preds) do
            if OEndCap[OB[B].Preds[P]][R] < OFactCap[R] then OFactCap[R] := OEndCap[OB[B].Preds[P]][R];
        end;
      end
      else if B > 0 then OLoopFacts(B);
    end;
    if B = 0 then
      for R := 0 to ORegs - 1 do
        if OShapeChk[R] <> nil then
        begin
          OFactShape[R] := OShapeChk[R]; OFactKind[R] := OShapeChkKind[R]; OFactInl[R] := OShapeChkCap[R];
        end;
    { the property gets it can reuse: its reachable predecessors' (all of them before it), a value number each
      agrees on for a register without a phi here, the gets each has with the same numbers and nodes }
    SetLength(LdPreds, Length(OB[B].Preds));
    L := 0;
    if B > 0 then
      for P := 0 to High(OB[B].Preds) do
        if Visited[OB[B].Preds[P]] then
        begin
          if (OB[OB[B].Preds[P]].RPO >= OB[B].RPO) or (Length(OEndValId[OB[B].Preds[P]]) <> ORegs) then
          begin
            L := -1;
            Break;
          end;
          LdPreds[L] := OB[B].Preds[P];
          Inc(L);
        end;
    if L > 0 then
    begin
      Move(OEndValId[LdPreds[0]][0], OValId[0], ORegs * SizeOf(Integer));
      OLdN := Length(OEndLd[LdPreds[0]]);
      for R := 0 to OLdN - 1 do OLd[R] := OEndLd[LdPreds[0]][R];
      if L > 1 then
      begin
        for R := 0 to ORegs - 1 do
        begin
          V := 0;
          for P := 1 to L - 1 do
            if OEndValId[LdPreds[P]][R] <> OValId[R] then V := 1;
          if V = 0 then
            for Ph := 0 to High(OB[B].Phis) do
              if ON[OB[B].Phis[Ph]].Reg = R then V := 1;
          if V <> 0 then OValNew(R);
        end;
        N := 0;
        for R := 0 to OLdN - 1 do
        begin
          V := 1;
          for P := 1 to L - 1 do
          begin
            S := 0;
            for K2 := 0 to High(OEndLd[LdPreds[P]]) do
              if (OEndLd[LdPreds[P]][K2].Recv = OLd[R].Recv) and (OEndLd[LdPreds[P]][K2].Key = OLd[R].Key) and
                 (OEndLd[LdPreds[P]][K2].T = OLd[R].T) and (OEndLd[LdPreds[P]][K2].TId = OLd[R].TId) and
                 (OEndLd[LdPreds[P]][K2].Node = OLd[R].Node) then S := 1;
            if S = 0 then V := 0;
          end;
          { (its result register's number kept, and the node it had still the register's: OLoadFind checks) }
          if V <> 0 then begin OLd[N] := OLd[R]; Inc(N); end;
        end;
        OLdN := N;
      end;
    end
    else
    begin
      for R := 0 to ORegs - 1 do OValNew(R);
      OLdN := 0;
    end;
    { the true edge of a TermCC 2 truthy branch, its block's only one: the tested register an object here }
    OObjB := B;
    if (B > 0) and (Length(OB[B].Preds) = 1) then
    begin
      P := OB[B].Preds[0];
      if (OB[P].RPO < OB[B].RPO) and (OB[P].Term = otBr) and (OB[P].TermTest = otbTruthyTag) and
         (OB[P].TermCC = 2) and (OB[P].Succ[0] <> OB[P].Succ[1]) and (OB[P].Succ[Ord(OB[P].TermImm <> 0)] = B) and
         not OCaptured[OB[P].TermX] then
        OObjMark(OValId[OB[P].TermX], B);
    end;
    { (a predecessor's number for a register the kinds pass holds tagged here) }
    for R := 0 to ORegs - 1 do OHeldTag[R] := (OMap[R] >= 0) and (OB[B].InKinds[R] = vkTag);
    if B > 0 then
      for PC := OB[B].StartPC to OB[B].EndPC do
      begin
        if (PC = OB[B].EndPC) and ((OB[B].Term = otExit) or (OB[B].Term = otBr) or
           (OOpOf(OIns(PC)) = opJmp)) then Break;
        OCurPC := PC;
        OReuseT := -1;
        RecvId := -1;
        if not OEmbed[PC] and (OVRole[PC] <> 1) and (OOpOf(OIns(PC)) = opGetProp) then
        begin
          RecvId := OValId[OB_(OIns(PC))];
          if OLoadPlain(PC) then OReuseT := OLoadFind(PC);
        end;
        if OOpOf(OIns(PC)) = opMov then
        begin
          FactS := OFactShape[OB_(OIns(PC))]; FactK := OFactKind[OB_(OIns(PC))]; FactC := OFactCap[OB_(OIns(PC))];
          FactI := OFactInl[OB_(OIns(PC))];
        end;
        OPendR := -1;
        OInstr(B, PC, OIns(PC));
        if OFail then Exit;
        { what it wrote: a captured variable's read and a reused get of any type can have given a number }
        R := OWrites(OIns(PC));
        if (R >= 0) and not OEmbed[PC] then
          case OOpOf(OIns(PC)) of
            opGetUpv: OHeldTag[R] := OMap[R] >= 0;
            opGetProp: OHeldTag[R] := (OMap[R] >= 0) and (OPropVK[PC] = vkTag);
            opMov: OHeldTag[R] := (OMap[R] >= 0) and OHeldTag[OB_(OIns(PC))];
          else OHeldTag[R] := False;
          end;
        { a captured register's unboxed value is the instruction's only: VStack holds it }
        for R := 0 to High(OCapList) do OMap[OCapList[R]] := -1;
        { an embedded instruction can change any object's shape (typeof and not none: they forget what they write,
          and the objects allocated since the last other embed); a write forgets its register's }
        if OEmbed[PC] and OEmbedKeeps(PC) then
        begin
          FillChar(OFactCap[0], ORegs * SizeOf(Word), 0);
          OEmbedSets(OIns(PC), ERd, NR, WF, WT);
          if WF >= 0 then
            for R := WF to Min(WT, ORegs - 1) do
            begin
              OFactShape[R] := nil; OFactKind[R] := 255; OFactInl[R] := 0;
            end;
        end
        else if OEmbed[PC] then
        begin
          FillChar(OFactShape[0], ORegs * SizeOf(PShape), 0);
          FillChar(OFactKind[0], ORegs, 255);
          FillChar(OFactCap[0], ORegs * SizeOf(Word), 0);
          FillChar(OFactInl[0], ORegs * SizeOf(Word), 0);
        end
        else
        begin
          R := OWrites(OIns(PC));
          if R >= 0 then begin OFactShape[R] := nil; OFactKind[R] := 255; OFactCap[R] := 0; OFactInl[R] := 0; end;
          if OOpOf(OIns(PC)) = opGetMethod then OFactCap[OA(OIns(PC)) + 1] := 0;
          if OOpOf(OIns(PC)) = opMov then
          begin
            OFactShape[OA(OIns(PC))] := FactS; OFactKind[OA(OIns(PC))] := FactK; OFactCap[OA(OIns(PC))] := FactC;
            OFactInl[OA(OIns(PC))] := FactI;
          end;
          if OPendR >= 0 then
          begin
            OFactShape[OPendR] := OPendShape; OFactKind[OPendR] := OPendKind; OFactCap[OPendR] := OPendCap;
          end;
          { a reused get: what the register it copies is known to be }
          if (OReuseT >= 0) and (OReuseT <> OA(OIns(PC))) then
          begin
            R := OA(OIns(PC));
            OFactShape[R] := OFactShape[OReuseT]; OFactKind[R] := OFactKind[OReuseT];
            OFactCap[R] := OFactCap[OReuseT]; OFactInl[R] := OFactInl[OReuseT];
          end;
        end;
        OLdAfter(PC, RecvId, OReuseT);
        if not OEmbed[PC] and (OVRole[PC] <> 1) then OFactShare(PC);
        OReuseT := -1;
      end;
    SetLength(OEndValId[B], ORegs);
    Move(OValId[0], OEndValId[B][0], ORegs * SizeOf(Integer));
    SetLength(OEndLd[B], OLdN);
    for R := 0 to OLdN - 1 do OEndLd[B][R] := OLd[R];
    if B > 0 then OLatchRepair(B);
    if OFail then Exit;
    SetLength(OEndShape[B], ORegs);
    SetLength(OEndKind[B], ORegs);
    Move(OFactShape[0], OEndShape[B][0], ORegs * SizeOf(PShape));
    Move(OFactKind[0], OEndKind[B][0], ORegs);
    SetLength(OEndCap[B], ORegs);
    Move(OFactCap[0], OEndCap[B][0], ORegs * SizeOf(Word));
    SetLength(OEndInl[B], ORegs);
    Move(OFactInl[0], OEndInl[B][0], ORegs * SizeOf(Word));
    OCurPC := OB[B].EndPC;
    OTerminator(B);
    if OFail then Exit;
    for R := 0 to High(OCapList) do OMap[OCapList[R]] := -1;
    SetLength(OB[B].EndMap, ORegs);
    Move(OMap[0], OB[B].EndMap[0], ORegs * SizeOf(Integer));
  end;
  { a successor that holds a register tagged while this block holds a number in it: the number boxed into VStack
    at the end of this block (before its terminator) }
  for B := 0 to OBCount - 1 do
  begin
    if (OB[B].EndMap = nil) or (OB[B].Term = otExit) then Continue;
    for K := 0 to OB[B].NSucc - 1 do
    begin
      S := OB[B].Succ[K];
      for R := 0 to ORegs - 1 do
        if (OB[B].EndMap[R] >= 0) and (OB[S].InKinds[R] = vkTag) and OLiveAt(OB[S].StartPC, R) then
        begin
          if Flushed = nil then SetLength(Flushed, ORegs);
          if Flushed[R] = B + 1 then Continue;
          Flushed[R] := B + 1;
          OEmitNode(B, onFlush, vkNone, OB[B].EndMap[R], -1, R);
        end;
    end;
  end;
  { the loop typed-array caches, filled at the end of each block that enters their loop (after its flushes: VStack
    then holds the register's value) }
  for K := 0 to OLTCCount - 1 do
  begin
    SetLength(Body, OBCount);
    OLoopTABody(OLTC[K].H, Body);
    for P := 0 to High(OB[OLTC[K].H].Preds) do
    begin
      S := OB[OLTC[K].H].Preds[P];
      if not Body[S] then OEmitNode(S, onTACache, vkNone, -1, -1, K);
      if OFail then Exit;
    end;
  end;
  for K := 0 to OLoopOnceCount - 1 do
  begin
    SetLength(Body, OBCount);
    OLoopTABody(OLoopOnce[K].H, Body);
    for P := 0 to High(OB[OLoopOnce[K].H].Preds) do
    begin
      S := OB[OLoopOnce[K].H].Preds[P];
      if not Body[S] then OEmitNode(S, onLoopOnce, vkNone, -1, -1, K);
      if OFail then Exit;
    end;
  end;
  { the phis' operands, converted at the end of their predecessors }
  for Ph := 0 to NPhis - 1 do
  begin
    B := Phis[Ph].B; R := Phis[Ph].R; N := Phis[Ph].N;
    if OPhiArgCount + Length(OB[B].Preds) > Length(OPhiArg) then SetLength(OPhiArg, (OPhiArgCount + Length(OB[B].Preds)) * 2 + 256);
    ON[N].PhiArgs := OPhiArgCount;
    Inc(OPhiArgCount, Length(OB[B].Preds));
    for P := 0 to High(OB[B].Preds) do
    begin
      S := OB[B].Preds[P];
      V := OB[S].EndMap[R];
      if (V < 0) and (OB[S].EndMap <> nil) and OOnlyTo(S, B) and
         (ON[N].Kind in [vkInt, vkDbl]) and (OB[S].InKinds[R] in [vkInt, vkDbl]) and
         (OSpecR(OB[B].StartPC, R) in [vkInt, ON[N].Kind]) then
      begin
        { the register's number is still tagged in VStack at the end of this predecessor, whose only successor is the
          join (nothing on its way read it as a number): unboxed there, checked against the speculation, a failed
          check resuming at the join. Only as the phi's kind or an int widened to it: a double unboxed for an int
          phi would be truncated (ToInt32), not checked }
        SavedMap := Copy(OMap);
        Move(OB[S].EndMap[0], OMap[0], ORegs * SizeOf(Integer));
        OCurPC := OB[B].StartPC;
        V := OGetAs(S, R, ON[N].Kind);
        Move(SavedMap[0], OMap[0], ORegs * SizeOf(Integer));
        if OFail then Exit;
        OB[S].EndMap[R] := V;
      end;
      { an edge a folded branch never takes: any value of the phi's kind }
      if (V < 0) and (OB[S].NSucc = 1) and (OB[S].Succ[0] <> B) and (ON[N].Kind in [vkInt, vkDbl]) then
        if ON[N].Kind = vkInt then V := OConstI(S, 0) else V := OConstD(S, 0);
      if V < 0 then Exit;
      if ON[V].Kind <> ON[N].Kind then
      begin
        if (ON[V].Kind = vkInt) and (ON[N].Kind = vkDbl) then
          V := OEmitNode(S, onI2D, vkDbl, V, -1, 0)
        else Exit;
      end;
      OPhiArg[ON[N].PhiArgs + P] := V;
    end;
  end;
  ORemoveTrivialPhis;
  Result := not OFail;
end;

{ ---- SSA liveness, intervals and linear-scan allocation ---- }

{ block B's terminator's node operands (-1 none) }
procedure OTermNodes(B: Integer; out X, Y: Integer);
begin
  X := -1; Y := -1;
  if OB[B].Term <> otBr then Exit;
  case OB[B].TermTest of
    otbCmpI, otbCmpD: begin X := OB[B].TermX; Y := OB[B].TermY; end;
    otbTruthyI, otbTruthyD, otbTruthyB: X := OB[B].TermX;
    otbTagCmp:
      begin
        if OB[B].TermX >= 0 then X := OB[B].TermX;
        if OB[B].TermY >= 0 then Y := OB[B].TermY;
      end;
  end;
end;

{ whether block B's terminator has a frame state (an exit, or a branch that can deopt) }
function OTermHasFS(B: Integer): Boolean;
begin
  Result := (OB[B].Term = otExit) or OB[B].TermPoll or
    ((OB[B].Term = otBr) and (OB[B].TermTest in [otbTagCmp, otbTruthyTag]));
end;

{ whether OAllocate gives the cached typed array views of the region's registers slots (OTASlot): no node that can
  run code or allocate }
function OTARegSlots: Boolean;
var K: Integer;
begin
  for K := 0 to ONCount - 1 do
    if ON[K].Op in [onEmbed, onNewObj] then Exit(False);
  Result := True;
end;

{ the cached view typed array access node N reads its length and elements' address from, as OTAAddress picks it
  (a loop's own slots: 1000000 + the loop's OLTC index; the region's slots of a register: that register), else -1 }
function OTAView(N: Integer; RegSlots: Boolean): Integer;
var C, R: Integer;
begin
  C := -1;
  if (ON[N].PC >= 0) and (ON[N].PC < Length(OLTCOf)) then C := OLTCOf[ON[N].PC];
  if (C >= 0) and (OLTC[C].Kind = Integer(ON[N].Imm)) then
  begin
    R := OLTC[C].R;
    if not (RegSlots and (R < Length(OElemTA)) and (OElemTA[R] >= 0) and (OElemTA[R] = OLTC[C].Kind)) then
      Exit(1000000 + C);
  end;
  R := ON[N].Reg;
  if RegSlots and (R >= 0) and (R < Length(OElemTA)) and (OElemTA[R] >= 0) and (OElemTA[R] = Integer(ON[N].Imm)) then
    Result := R
  else Result := -1;
end;

{ a remainder of ints as a double (onModID) that only a truthiness test (onTruthyD) reads, as in !(n % x): the
  test of the int remainder itself (onModTruthy: a zero Y's NaN and a zero remainder's 0 or -0 falsy), the double
  never made. A remainder an exit, a phi or anything else reads is left as it is }
procedure OModTruthy;
var B, T, N, M, Q, P: Integer; Cnt, User: array of Integer;
  procedure Use(M, By: Integer);
  begin
    if (M < 0) or (M >= ONCount) then Exit;
    Inc(Cnt[M]);
    User[M] := By;
  end;
begin
  { (most regions have no such remainder: nothing counted) }
  M := 0;
  for N := 0 to ONCount - 1 do if ON[N].Op = onModID then begin M := 1; Break; end;
  if M = 0 then Exit;
  SetLength(Cnt, ONCount); SetLength(User, ONCount);
  for N := 0 to ONCount - 1 do begin Cnt[N] := 0; User[N] := -1; end;
  { each node's uses (as OTruncAdds counts them), its user when that is one node's X or Y }
  for B := 0 to OBCount - 1 do
  begin
    for T := 0 to High(OB[B].Phis) do
    begin
      N := OB[B].Phis[T];
      for P := 0 to High(OB[B].Preds) do Use(OPhiArg[ON[N].PhiArgs + P], -1);
    end;
    for T := 0 to High(OB[B].Nodes) do
    begin
      N := OB[B].Nodes[T];
      if OHasNodeX(ON[N].Op) then
      begin
        Use(ON[N].X, N);
        if OHasNodeY(N) then Use(ON[N].Y, N);
      end;
      if ON[N].FS >= 0 then
        for Q := ON[N].FS to ON[N].FS + ON[N].FSN - 1 do Use(OFS[Q].Node, -1);
      if ON[N].Op = onEmbed then
        for Q := ON[N].X to ON[N].X + ON[N].Y - 1 do Use(OFS[Q].Node, -1);
    end;
    if OTermHasFS(B) then
      for Q := OB[B].TermFS to OB[B].TermFS + OB[B].TermFSN - 1 do Use(OFS[Q].Node, -1);
    OTermNodes(B, Q, P);
    Use(Q, -1); Use(P, -1);
  end;
  for N := 0 to ONCount - 1 do
  begin
    if (ON[N].Op <> onTruthyD) or ON[N].Dead then Continue;
    M := ON[N].X;
    if (M < 0) or (M >= ONCount) or (ON[M].Op <> onModID) or ON[M].Dead or (ON[M].FS >= 0) or (Cnt[M] <> 1) or
       (User[M] <> N) then Continue;
    ON[N].Op := onModTruthy;
    ON[N].X := ON[M].X;
    ON[N].Y := ON[M].Y;
    ON[M].Dead := True;
  end;
end;

{ double adds and subtracts whose result only a ToInt32 reads (x & m, x | 0, x ^ y ...), directly or through
  others of them, with int operands or integral constants: the exact integer sum (each one below 2^53, so the double
  arithmetic is exact) has the low 32 bits of the 32-bit wrapping sum, so they become int adds with no overflow
  check (Imm 1) and the outermost one takes the ToInt32's node. Hashes such as seed = ((seed + K) + (seed << 12)) &
  0xffffffff, whose int add overflowed into doubles. A node an exit or a phi reads is left as it is }
procedure OTruncAdds;
var B, T, N, M, Q, P, U, Pass: Integer; Changed: Boolean; Cnt, User, Refs, Bits: array of Integer;
  Cand: array of Boolean; D: Double;
  procedure Use(M, By: Integer);
  begin
    if (M < 0) or (M >= ONCount) then Exit;
    Inc(Cnt[M]);
    User[M] := By;
  end;
  function IsAddD(M: Integer): Boolean;
  begin
    Result := (M >= 0) and (M < ONCount) and (ON[M].Op in [onAddD, onSubD]) and not ON[M].Dead;
  end;
  { the double constant M as an integer below 2^32 in magnitude (Ok: it is one) }
  function ConstInt(M: Integer; out V: Int64): Boolean;
  begin
    Result := False;
    if (ON[M].Op <> onConst) or (ON[M].Kind <> vkDbl) then Exit;
    D := PDouble(@ON[M].Imm)^;
    if not ((D > -4294967296.0) and (D < 4294967296.0)) or not IsWhole(D) then Exit;
    V := Trunc(D);
    if (V = 0) and (PInt64(@ON[M].Imm)^ <> 0) then Exit;   { (-0) }
    Result := True;
  end;
  { operand M of a candidate: its bits of magnitude (-1: not one it can take) }
  function OperandBits(M: Integer): Integer;
  var V: Int64;
  begin
    Result := -1;
    if (M < 0) or (M >= ONCount) then Exit;
    if IsAddD(M) then begin if Cand[M] then Result := Bits[M]; Exit; end;
    if (ON[M].Op = onI2D) and (ON[M].X >= 0) and (ON[ON[M].X].Kind = vkInt) then Exit(31);
    if (ON[M].Op = onConst) and (ON[M].Kind = vkInt) then Exit(31);
    if ConstInt(M, V) and (Cnt[M] = Refs[M]) then Exit(32);
  end;
  { operand M as an int node (after the candidates are known) }
  function AsInt(M: Integer): Integer;
  var V: Int64;
  begin
    Result := M;
    if ON[M].Op = onI2D then
    begin
      Result := ON[M].X;
      Dec(Cnt[M]);
      if Cnt[M] = 0 then ON[M].Dead := True;
    end
    else if (ON[M].Op = onConst) and (ON[M].Kind = vkDbl) and ConstInt(M, V) then
    begin
      ON[M].Kind := vkInt;
      ON[M].Imm := Int32(V and $FFFFFFFF);
    end;
  end;
begin
  SetLength(Cnt, ONCount); SetLength(User, ONCount); SetLength(Refs, ONCount); SetLength(Bits, ONCount);
  SetLength(Cand, ONCount);
  for N := 0 to ONCount - 1 do begin Cnt[N] := 0; User[N] := -1; Cand[N] := False; end;
  { each node's uses, and its user when that is one node's X or Y (an exit's, a phi's or an embed's: -1) }
  for B := 0 to OBCount - 1 do
  begin
    for T := 0 to High(OB[B].Phis) do
    begin
      N := OB[B].Phis[T];
      for P := 0 to High(OB[B].Preds) do Use(OPhiArg[ON[N].PhiArgs + P], -1);
    end;
    for T := 0 to High(OB[B].Nodes) do
    begin
      N := OB[B].Nodes[T];
      if OHasNodeX(ON[N].Op) then
      begin
        Use(ON[N].X, N);
        if OHasNodeY(N) then Use(ON[N].Y, N);
      end;
      if ON[N].FS >= 0 then
        for Q := ON[N].FS to ON[N].FS + ON[N].FSN - 1 do Use(OFS[Q].Node, -1);
      if ON[N].Op = onEmbed then
        for Q := ON[N].X to ON[N].X + ON[N].Y - 1 do Use(OFS[Q].Node, -1);
    end;
    if OTermHasFS(B) then
      for Q := OB[B].TermFS to OB[B].TermFS + OB[B].TermFSN - 1 do Use(OFS[Q].Node, -1);
    OTermNodes(B, Q, P);
    Use(Q, -1); Use(P, -1);
  end;
  { the candidates: one use, by a ToInt32 or another candidate; operands it can take; at most 52 bits }
  for N := 0 to ONCount - 1 do
    if IsAddD(N) and (ON[N].FS < 0) and (Cnt[N] = 1) and (User[N] >= 0) then
    begin
      U := User[N];
      Cand[N] := ((ON[U].Op = onD2I) and (ON[U].X = N)) or IsAddD(U);
    end;
  Pass := 0;
  repeat
    Changed := False;
    Inc(Pass);
    for N := 0 to ONCount - 1 do Refs[N] := 0;
    for N := 0 to ONCount - 1 do
      if Cand[N] then
      begin
        if (ON[N].X >= 0) and (ON[N].X < ONCount) then Inc(Refs[ON[N].X]);
        if (ON[N].Y >= 0) and (ON[N].Y < ONCount) then Inc(Refs[ON[N].Y]);
      end;
    { (operands before their users: a pass in node order sees an operand's bits first, the fixpoint the rest) }
    for N := 0 to ONCount - 1 do
      if Cand[N] then
      begin
        P := OperandBits(ON[N].X);
        Q := OperandBits(ON[N].Y);
        if IsAddD(User[N]) and not Cand[User[N]] then P := -1;
        if (P < 0) or (Q < 0) then begin Cand[N] := False; Changed := True; Continue; end;
        if P < Q then P := Q;
        if P + 1 > 52 then begin Cand[N] := False; Changed := True; Continue; end;
        if Bits[N] <> P + 1 then begin Bits[N] := P + 1; Changed := True; end;
      end;
  until not Changed or (Pass > 64);
  if Changed then Exit;
  { into wrapping int adds; the outermost into its ToInt32's node }
  for N := 0 to ONCount - 1 do
    if Cand[N] then
    begin
      ON[N].X := AsInt(ON[N].X);
      ON[N].Y := AsInt(ON[N].Y);
      if ON[N].Op = onAddD then ON[N].Op := onAddI else ON[N].Op := onSubI;
      ON[N].Kind := vkInt;
      ON[N].Imm := 1;
    end;
  for N := 0 to ONCount - 1 do
    if Cand[N] and (ON[User[N]].Op = onD2I) then
    begin
      U := User[N];
      ON[U].Op := ON[N].Op;
      ON[U].X := ON[N].X;
      ON[U].Y := ON[N].Y;
      ON[U].Imm := 1;
      ON[N].Dead := True;
    end;
end;

{ typed array accesses at x and then x + k (k 1 to 7, an int add of a constant) in one block through the same cached
  view: the access at x also checks x + (the largest k) below the cached length, so that 0 <= x + k < length holds for
  each later one, which then needs no check of its own (nor frame state) and addresses its element from x. The view
  is cached for the whole loop (no code runs in it) or region, so its length cannot change in between. An add left
  with no use is not emitted }
procedure OTAGroups;
const MAXL = 16;
var B, T, N, X, Base, K, J, V, NL, Q, P: Integer; RegSlots: Boolean;
  LN, LV, LB: array[0..MAXL - 1] of Integer; Adds: array of Integer; NAdds: Integer; Cnt: array of Integer;
  procedure Count(M: Integer); begin if (M >= 0) and (M < ONCount) then Inc(Cnt[M]); end;
begin
  SetLength(OTAKMax, ONCount);
  SetLength(OTADisp, ONCount);
  for N := 0 to ONCount - 1 do begin OTAKMax[N] := 0; OTADisp[N] := 0; end;
  RegSlots := OTARegSlots;
  NAdds := 0;
  for B := 0 to OBCount - 1 do
  begin
    NL := 0;
    for T := 0 to High(OB[B].Nodes) do
    begin
      N := OB[B].Nodes[T];
      if not (ON[N].Op in [onTAGet, onTASet]) then Continue;
      V := OTAView(N, RegSlots);
      if V < 0 then Continue;
      X := ON[N].X;
      Base := X; K := 0;
      if (X >= 0) and (ON[X].Op = onAddI) and (ON[X].Imm = 0) and (ON[X].Kind = vkInt) and (ON[X].Y >= 0) and (ON[ON[X].Y].Op = onConst) and
         (ON[ON[X].Y].Imm >= 1) and (ON[ON[X].Y].Imm <= 7) and (ON[X].X >= 0) and (ON[ON[X].X].Kind = vkInt) then
      begin
        Base := ON[X].X;
        K := ON[ON[X].Y].Imm;
      end;
      if K = 0 then
      begin
        { (a failed check at this access already: none) }
        if (NL < MAXL) and ((OFb(ON[N].PC) and ofbElem) = 0) then
        begin
          LN[NL] := N; LV[NL] := V; LB[NL] := Base; Inc(NL);
        end;
        Continue;
      end;
      { (a Uint32 get keeps its frame state: its value past 2^31 - 1 fails a guard) }
      if (ON[N].Op = onTAGet) and (ON[N].Imm = taUint32) then Continue;
      for J := 0 to NL - 1 do
        if (LV[J] = V) and (LB[J] = Base) and (Integer(ON[LN[J]].Imm) = Integer(ON[N].Imm)) then
        begin
          if K > OTAKMax[LN[J]] then OTAKMax[LN[J]] := K;
          OTADisp[N] := K;
          ON[N].X := Base;
          ON[N].FS := -1; ON[N].FSN := 0;
          if NAdds >= Length(Adds) then SetLength(Adds, NAdds * 2 + 8);
          Adds[NAdds] := X; Inc(NAdds);
          Break;
        end;
    end;
  end;
  if NAdds = 0 then Exit;
  { the adds the accesses no longer read: not emitted when nothing else does (OAllocate's uses) }
  SetLength(Cnt, ONCount);
  for N := 0 to ONCount - 1 do Cnt[N] := 0;
  for B := 0 to OBCount - 1 do
  begin
    for T := 0 to High(OB[B].Phis) do
    begin
      N := OB[B].Phis[T];
      for P := 0 to High(OB[B].Preds) do Count(OPhiArg[ON[N].PhiArgs + P]);
    end;
    for T := 0 to High(OB[B].Nodes) do
    begin
      N := OB[B].Nodes[T];
      if OHasNodeX(ON[N].Op) then
      begin
        Count(ON[N].X);
        if OHasNodeY(N) then Count(ON[N].Y);
      end;
      if ON[N].FS >= 0 then
        for Q := ON[N].FS to ON[N].FS + ON[N].FSN - 1 do Count(OFS[Q].Node);
      if ON[N].Op = onEmbed then
        for Q := ON[N].X to ON[N].X + ON[N].Y - 1 do Count(OFS[Q].Node);
    end;
    if OTermHasFS(B) then
      for Q := OB[B].TermFS to OB[B].TermFS + OB[B].TermFSN - 1 do Count(OFS[Q].Node);
    OTermNodes(B, Q, P);
    Count(Q); Count(P);
  end;
  for J := 0 to NAdds - 1 do
    if Cnt[Adds[J]] = 0 then ON[Adds[J]].Dead := True;
end;

procedure OAllocate;
var Pos, K, B, J, N, S, P, W, NW, Ph, F, NClob: Integer; Changed, Cross: Boolean; Clob: array of Integer;
  LiveIn, LiveOut: array of array of QWord; Cur: array of QWord; Bits: QWord;
  Sorted: array of Integer; Active: array of Integer; NA: Integer;
  FreeG: array[0..15] of Boolean; FreeX: array[0..15] of Boolean;
  LoopLo, LoopHi: array of Integer; NLoops: Integer; Wt: array of Integer;
  { a use at position At inside a loop counts }
  procedure AddWt(V, At: Integer);
  var L: Integer;
  begin
    if (V < 0) or (V >= Length(Wt)) then Exit;
    for L := 0 to NLoops - 1 do
      if (At >= LoopLo[L]) and (At <= LoopHi[L]) then begin Inc(Wt[V]); Exit; end;
  end;
  { whether V (in a register) is a better value to spill than U: one no loop reads before one a loop reads, else the
    one that lives longer }
  function Lighter(V, U: Integer): Boolean;
  begin
    if (Wt[V] = 0) <> (Wt[U] = 0) then Exit(Wt[V] = 0);
    Result := ON[V].Last > ON[U].Last;
  end;
  procedure Use(V, At: Integer);
  begin
    if V < 0 then Exit;
    if At > ON[V].Last then ON[V].Last := At;
  end;
  procedure SetB(var A: array of QWord; V: Integer); begin A[V shr 6] := A[V shr 6] or (QWord(1) shl (V and 63)); end;
  procedure ClrB(var A: array of QWord; V: Integer); begin A[V shr 6] := A[V shr 6] and not (QWord(1) shl (V and 63)); end;
  function HasValue(V: Integer): Boolean;
  begin Result := (ON[V].Kind in [vkInt, vkDbl, vkBool]); end;
  function IsX(V: Integer): Boolean; begin Result := ON[V].Kind = vkDbl; end;
  procedure Mark(V: Integer); begin if V >= 0 then SetB(Cur, V); end;
  procedure UsesBackward(B: Integer);
  var T, Q, M: Integer;
  begin
    { the terminator's operands and frame state }
    if OTermHasFS(B) then
      for Q := OB[B].TermFS to OB[B].TermFS + OB[B].TermFSN - 1 do Mark(OFS[Q].Node);
    OTermNodes(B, Q, M);
    Mark(Q); Mark(M);
    for T := High(OB[B].Nodes) downto 0 do
    begin
      M := OB[B].Nodes[T];
      ClrB(Cur, M);
      if OHasNodeX(ON[M].Op) then Mark(ON[M].X);
      if OHasNodeY(M) then Mark(ON[M].Y);
      { (a node without operands too: an embedded instruction reads its flushed values and its frame state) }
      if ON[M].FS >= 0 then
        for Q := ON[M].FS to ON[M].FS + ON[M].FSN - 1 do Mark(OFS[Q].Node);
      if ON[M].Op = onEmbed then
        for Q := ON[M].X to ON[M].X + ON[M].Y - 1 do Mark(OFS[Q].Node);
    end;
    for T := 0 to High(OB[B].Phis) do ClrB(Cur, OB[B].Phis[T]);
  end;
begin
  W := (ONCount + 63) shr 6;
  SetLength(LiveIn, OBCount);
  SetLength(LiveOut, OBCount);
  for B := 0 to OBCount - 1 do begin SetLength(LiveIn[B], W); SetLength(LiveOut[B], W); end;
  SetLength(Cur, W);
  repeat
    Changed := False;
    for K := OOrderCount - 1 downto 0 do
    begin
      B := OOrder[K];
      FillChar(Cur[0], W * 8, 0);
      for J := 0 to OB[B].NSucc - 1 do
      begin
        S := OB[B].Succ[J];
        for NW := 0 to W - 1 do Cur[NW] := Cur[NW] or LiveIn[S][NW];
        for Ph := 0 to High(OB[S].Phis) do
        begin
          N := OB[S].Phis[Ph];
          for P := 0 to High(OB[S].Preds) do
            if OB[S].Preds[P] = B then Mark(OPhiArg[ON[N].PhiArgs + P]);
        end;
      end;
      for NW := 0 to W - 1 do
        if LiveOut[B][NW] <> Cur[NW] then begin LiveOut[B][NW] := Cur[NW]; Changed := True; end;
      UsesBackward(B);
      for NW := 0 to W - 1 do
        if LiveIn[B][NW] <> Cur[NW] then begin LiveIn[B][NW] := Cur[NW]; Changed := True; end;
    end;
  until not Changed;
  { positions and intervals }
  Pos := 0;
  NClob := 0;
  for N := 0 to ONCount - 1 do begin ON[N].First := MaxInt; ON[N].Last := -1; end;
  for K := 0 to OOrderCount - 1 do
  begin
    B := OOrder[K];
    OB[B].PosStart := Pos;
    for Ph := 0 to High(OB[B].Phis) do ON[OB[B].Phis[Ph]].First := Pos;
    Inc(Pos, 2);
    for J := 0 to High(OB[B].Nodes) do
    begin
      N := OB[B].Nodes[J];
      ON[N].First := Pos;
      if OHasNodeX(ON[N].Op) then Use(ON[N].X, Pos);
      if OHasNodeY(N) then Use(ON[N].Y, Pos);
      { an embedded instruction's exits write its frame state back after its code ran: past the clobber }
      if ON[N].FS >= 0 then
        for F := ON[N].FS to ON[N].FS + ON[N].FSN - 1 do Use(OFS[F].Node, Pos + Ord(ON[N].Op = onEmbed));
      if ON[N].Op = onEmbed then
      begin
        { its flushed reads, then the clobber }
        for F := ON[N].X to ON[N].X + ON[N].Y - 1 do Use(OFS[F].Node, Pos);
        if NClob >= Length(Clob) then SetLength(Clob, NClob * 2 + 16);
        Clob[NClob] := Pos; Inc(NClob);
      end;
      Inc(Pos, 2);
    end;
    OB[B].PosEnd := Pos;
    if OTermHasFS(B) then
      for F := OB[B].TermFS to OB[B].TermFS + OB[B].TermFSN - 1 do Use(OFS[F].Node, Pos);
    OTermNodes(B, F, P);
    Use(F, Pos); Use(P, Pos);
    Inc(Pos, 2);
    { live across the block: its whole range (the set bits of each word only) }
    for NW := 0 to W - 1 do
    begin
      Bits := LiveOut[B][NW];
      while Bits <> 0 do
      begin
        N := NW * 64 + Integer(BsfQWord(Bits));
        Bits := Bits and (Bits - 1);
        Use(N, Pos);
      end;
      Bits := LiveIn[B][NW];
      while Bits <> 0 do
      begin
        N := NW * 64 + Integer(BsfQWord(Bits));
        Bits := Bits and (Bits - 1);
        if OB[B].PosStart < ON[N].First then ON[N].First := OB[B].PosStart;
      end;
    end;
  end;
  { each value's uses inside a loop (a back edge's span of positions) as an operand, a terminator's or a phi's (the
    edge's move); frame states' uses cost nothing while no exit is taken }
  SetLength(LoopLo, OBCount * 2); SetLength(LoopHi, OBCount * 2);
  NLoops := 0;
  for K := 0 to OOrderCount - 1 do
  begin
    B := OOrder[K];
    for J := 0 to OB[B].NSucc - 1 do
    begin
      S := OB[B].Succ[J];
      if OB[S].PosStart <= OB[B].PosStart then
      begin
        LoopLo[NLoops] := OB[S].PosStart; LoopHi[NLoops] := OB[B].PosEnd + 2; Inc(NLoops);
      end;
    end;
  end;
  SetLength(Wt, ONCount);
  for N := 0 to ONCount - 1 do Wt[N] := 0;
  for K := 0 to OOrderCount - 1 do
  begin
    B := OOrder[K];
    Pos := OB[B].PosStart;
    Inc(Pos, 2);
    for J := 0 to High(OB[B].Nodes) do
    begin
      N := OB[B].Nodes[J];
      if OHasNodeX(ON[N].Op) then AddWt(ON[N].X, Pos);
      if OHasNodeY(N) then AddWt(ON[N].Y, Pos);
      Inc(Pos, 2);
    end;
    OTermNodes(B, F, P);
    AddWt(F, Pos); AddWt(P, Pos);
    for J := 0 to OB[B].NSucc - 1 do
    begin
      S := OB[B].Succ[J];
      for Ph := 0 to High(OB[S].Phis) do
        for P := 0 to High(OB[S].Preds) do
          if OB[S].Preds[P] = B then AddWt(OPhiArg[ON[OB[S].Phis[Ph]].PhiArgs + P], Pos);
    end;
  end;
  { linear scan: GPRs rsi, rdi, r8 - r11, r15; XMM 2 - 15. r14 and rbp too in a region with no embedded
    instruction: only the baseline's instruction code reads them (the template's ICs, the frame's flags), so an exit
    that jumps into the baseline loads them back first (OUsesR14, OBPSlot: the entry saves ebp there), and an exit
    through the epilogue restores the caller's }
  for J := 0 to 15 do begin FreeG[J] := False; FreeX[J] := J >= 2; end;
  FreeG[jSI] := True; FreeG[jDI] := True; FreeG[jR8] := True; FreeG[jR9] := True; FreeG[jR10] := True;
  FreeG[jR11] := True; FreeG[jR15] := True;
  FreeG[jR14] := True;
  for N := 0 to ONCount - 1 do
    if ON[N].Op = onEmbed then begin FreeG[jR14] := False; Break; end;
  OUsesR14 := FreeG[jR14];
  FreeG[jBP] := FreeG[jR14];
  SetLength(Sorted, ONCount);
  NW := 0;
  for N := 0 to ONCount - 1 do
    if ON[N].Op = onConst then ON[N].Loc := -2
    else if HasValue(N) and (ON[N].Last >= 0) then
    begin
      if ON[N].First = MaxInt then ON[N].First := ON[N].Last;
      Sorted[NW] := N; Inc(NW);
    end
    else if HasValue(N) and (ON[N].First <> MaxInt) then
    begin
      { never used: a register for its own def (a compare's dropped: its branch tests the flags) }
      ON[N].Last := ON[N].First;
      if ON[N].Op in [onCmpI, onCmpD] then ON[N].Dead := True;
      Sorted[NW] := N; Inc(NW);
    end;
  { insertion sort by First (regions are small) }
  for J := 1 to NW - 1 do
  begin
    N := Sorted[J]; K := J - 1;
    while (K >= 0) and (ON[Sorted[K]].First > ON[N].First) do begin Sorted[K + 1] := Sorted[K]; Dec(K); end;
    Sorted[K + 1] := N;
  end;
  SetLength(Active, NW);
  NA := 0;
  OSpills := 0;
  for J := 0 to NW - 1 do
  begin
    N := Sorted[J];
    { expire }
    K := 0;
    while K < NA do
      if ON[Active[K]].Last < ON[N].First then
      begin
        if IsX(Active[K]) then FreeX[ON[Active[K]].Loc] := True else FreeG[ON[Active[K]].Loc] := True;
        Active[K] := Active[NA - 1]; Dec(NA);
      end
      else Inc(K);
    { live across an embedded instruction (whose code clobbers the caller-saved registers): r15 or a slot }
    Cross := False;
    for K := 0 to NClob - 1 do
      if (Clob[K] > ON[N].First) and (Clob[K] < ON[N].Last) then begin Cross := True; Break; end;
    if Cross then
    begin
      if not IsX(N) and FreeG[jR15] then
      begin
        ON[N].Loc := jR15;
        FreeG[jR15] := False;
        Active[NA] := N; Inc(NA);
      end
      else begin ON[N].Loc := 100 + OSpills; Inc(OSpills); end;
      Continue;
    end;
    { an op without a guard whose operand dies at it (in a register of its class): the operand's register, the
      two-operand code then needs no copy (X, or Y of an op that commutes) }
    if (ON[N].FS < 0) and ((ON[N].Op in [onAddD, onSubD, onMulD, onDivD, onAndI, onOrI, onXorI, onShlI, onShrI,
      onNotI, onNegD]) or ((ON[N].Op in [onAddI, onSubI]) and (ON[N].Imm = 1))) then
    begin
      S := -1;
      for K := 0 to NA - 1 do
        if (ON[Active[K]].Last = ON[N].First) and (ON[Active[K]].Loc < 100) and (IsX(Active[K]) = IsX(N)) and
           ((Active[K] = ON[N].X) or ((Active[K] = ON[N].Y) and (S < 0) and
            ((ON[N].Op in [onAddD, onMulD, onAndI, onOrI, onXorI]) or ((ON[N].Op = onAddI) and (ON[N].Imm = 1))))) then
          if (S < 0) or (Active[K] = ON[N].X) then S := K;
      if S >= 0 then
      begin
        ON[N].Loc := ON[Active[S]].Loc;
        Active[S] := N;
        Continue;
      end;
    end;
    { a free register of its class (rbp the last: its entry and exits save and load the baseline's flags) }
    P := -1;
    for K := 0 to 15 do
      if (IsX(N) and FreeX[K]) or (not IsX(N) and FreeG[K] and (K <> jBP)) then begin P := K; Break; end;
    if (P < 0) and not IsX(N) and FreeG[jBP] then P := jBP;
    if P >= 0 then
    begin
      ON[N].Loc := P;
      if IsX(N) then FreeX[P] := False else FreeG[P] := False;
      Active[NA] := N; Inc(NA);
    end
    else
    begin
      { spill whichever of the same class Lighter picks }
      S := -1;
      for K := 0 to NA - 1 do
        if (IsX(Active[K]) = IsX(N)) and ((S < 0) or Lighter(Active[K], Active[S])) then S := K;
      if (S >= 0) and Lighter(Active[S], N) then
      begin
        ON[N].Loc := ON[Active[S]].Loc;
        ON[Active[S]].Loc := 100 + OSpills; Inc(OSpills);
        Active[S] := N;
      end
      else
      begin
        ON[N].Loc := 100 + OSpills; Inc(OSpills);
      end;
    end;
  end;
  { the frame below the saved r15: the spill slots, rsp kept 16-byte aligned }
  OBPSlot := -1;
  for K := 0 to ONCount - 1 do
    if HasValue(K) and (ON[K].Loc = jBP) and not IsX(K) then begin OBPSlot := OSpills; Inc(OSpills); Break; end;
  { the cached typed array views' length and elements' address }
  SetLength(OTASlot, Length(OElemTA));
  for K := 0 to High(OTASlot) do OTASlot[K] := -1;
  S := 0;
  for K := 0 to ONCount - 1 do
    if ON[K].Op in [onEmbed, onNewObj] then begin S := 1; Break; end;
  if S = 0 then
    for K := 0 to High(OTASlot) do
      if OElemTA[K] >= 0 then begin OTASlot[K] := OSpills; Inc(OSpills, 2); end;
  for K := 0 to OLoopOnceCount - 1 do begin OLoopOnce[K].Slot := OSpills; Inc(OSpills); end;
  OMatSlot := OSpills; Inc(OSpills, OMatMax);
  OMaskSlot := OSpills; Inc(OSpills);
  { a loop's view the entry's slots already hold for the whole region: its onTACache emits nothing }
  for K := 0 to OLTCCount - 1 do
    if (OTASlot[OLTC[K].R] >= 0) and (OElemTA[OLTC[K].R] = OLTC[K].Kind) then OLTC[K].Slot := -1
    else begin OLTC[K].Slot := OSpills; Inc(OSpills, 2); end;
  { the spill slots, then one scratch slot (an elements store's boxed value) }
  OScratch := OSpills * 8;
  OFrame := OSpills * 8 + 8;
  if (OFrame mod 16) = 0 then Inc(OFrame, 8);
end;

{ ---- code ---- }

procedure OSse(Prefix, Op: Byte; Dst, Src: Integer);   { an SSE op on registers (xmm8 - 15 through REX) }
begin JB(Prefix); JRex(False, Dst, 0, Src); JB($0F); JB(Op); JModRR(Dst, Src); end;

procedure OSseM(Prefix, Op: Byte; X, Base, Disp: Integer);   { an SSE op with memory [Base + Disp] }
begin JB(Prefix); JRex(False, X, 0, Base); JB($0F); JB(Op); JMem(X, Base, Disp); end;

{ a VEX prefix for a scalar double op (F2, map 0F, 128 bits) with register Reg, second source V and ModRM
  register or base RM: the two-byte form unless RM is past r7 }
procedure OVexF2(Reg, V, RM: Integer);
var R: Byte;
begin
  if Reg >= 8 then R := 0 else R := $80;
  if RM < 8 then
  begin
    JB($C5); JB(R or ((15 - V) shl 3) or 3);
  end
  else
  begin
    JB($C4); JB(R or $41); JB(((15 - V) shl 3) or 3);
  end;
end;

{ Dst := V op Src, AVX's three-operand form of the F2 0F Op scalar double op; with memory [Base + Disp] }
procedure OVexRR(Op: Byte; Dst, V, Src: Integer);
begin OVexF2(Dst, V, Src); JB(Op); JModRR(Dst, Src); end;

procedure OVexRM(Op: Byte; Dst, V, Base, Disp: Integer);
begin OVexF2(Dst, V, Base); JB(Op); JMem(Dst, Base, Disp); end;

function OSlot(V: Integer): Integer; inline; begin Result := (ON[V].Loc - 100) * 8; end;
function OInReg(V: Integer): Boolean; inline; begin Result := (ON[V].Loc >= 0) and (ON[V].Loc < 100); end;
function OIsConst(V: Integer): Boolean; inline; begin Result := ON[V].Op = onConst; end;

{ a double constant node's bits into xmm X }
procedure OConstX(X, V: Integer);
begin
  if ON[V].Imm = 0 then OSse($66, $57, X, X)
  else begin MovRI(jAX, QWord(ON[V].Imm)); MovqXR(X, jAX); end;
end;

{ V (int or bool) into GPR R (32 bits) }
procedure OLoadG(R, V: Integer);
begin
  if OIsConst(V) then begin MovRI(R, QWord(Cardinal(Int32(ON[V].Imm)))); Exit; end;
  if OInReg(V) then begin if ON[V].Loc <> R then begin JRex(False, ON[V].Loc, 0, R); JB($89); JModRR(ON[V].Loc, R); end; end
  else Mov32RM(R, jSP, OSlot(V));
end;

{ GPR R (32 bits) into V's place. A spill slot takes all 64 bits (the upper half is never read): the edge moves
  copy slots with 64-bit loads, which a 32-bit store before them cannot forward to, a stall in each iteration of
  a loop that carries the value }
procedure OStoreG(V, R: Integer);
begin
  if OInReg(V) then begin if ON[V].Loc <> R then begin JRex(False, R, 0, ON[V].Loc); JB($89); JModRR(R, ON[V].Loc); end; end
  else MovMR(jSP, OSlot(V), R);
end;

{ the flags of int (or bool) X - Y, each read where it is: a register, an immediate or a spill slot (X through ecx
  unless it is in a register) }
procedure OCmpG(X, Y: Integer);
var RX: Integer;
begin
  if OInReg(X) then RX := ON[X].Loc else begin OLoadG(jCX, X); RX := jCX; end;
  if OIsConst(Y) then AluRI(7, RX, Int32(ON[Y].Imm), False)
  else if OInReg(Y) then AluRR($39, RX, ON[Y].Loc, False)
  else Cmp32RM(RX, jSP, OSlot(Y));
end;

procedure OLoadX(X, V: Integer);
begin
  if OIsConst(V) then begin OConstX(X, V); Exit; end;
  if OInReg(V) then begin if ON[V].Loc <> X then OSse($F2, $10, X, ON[V].Loc); end
  else OSseM($F2, $10, X, jSP, OSlot(V));
end;

procedure OStoreX(V, X: Integer);
begin
  if OInReg(V) then begin if ON[V].Loc <> X then OSse($F2, $10, ON[V].Loc, X); end
  else OSseM($F2, $11, X, jSP, OSlot(V));
end;

{ a jump to guard G's cold stub (Fb its feedback bits; 0 the guard's own) }
procedure OJccGuardFb(CC, G, Fb: Integer);
begin
  if OGJCount >= Length(OGJ) then SetLength(OGJ, OGJCount * 2 + 64);
  if CC < 0 then JB($E9) else begin JB($0F); JB($80 or CC); end;
  OGJ[OGJCount].G := G; OGJ[OGJCount].At := JitLen; OGJ[OGJCount].Fb := Fb;
  Inc(OGJCount);
  JD(0);
end;

procedure OJccGuard(CC, G: Integer);
begin OJccGuardFb(CC, G, 0); end;

procedure OJmpGuard(G: Integer);
begin OJccGuardFb(-1, G, 0); end;

{ the jump whose displacement is at At to block B's start (patched once the blocks are placed) }
procedure OBlockFix(At, B: Integer);
begin
  if OBranchFixCount >= Length(OBranchFix) then SetLength(OBranchFix, OBranchFixCount * 2 + 64);
  OBranchFix[OBranchFixCount].At := At; OBranchFix[OBranchFixCount].Blk := B;
  Inc(OBranchFixCount);
end;

procedure OJmpBlock(CC, B: Integer);   { CC -1: jmp }
begin
  if CC < 0 then JB($E9) else begin JB($0F); JB($80 or CC); end;
  OBlockFix(JitLen, B);
  JD(0);
end;

{ setcc al; movzx eax, al }
procedure OSetCC(CC: Integer);
begin JB($0F); JB($90 or CC); JB($C0); JB($0F); JB($B6); JB($C0); end;

{ ucomisd for condition CC on X, Y (xmm0, xmm1): the flags' condition for "holds" (unordered: does not) }
function OUcomi(CC: Integer): Integer;
begin
  case CC of
    ocLt: begin OSse($66, $2E, 1, 0); Result := ccA; end;
    ocLe: begin OSse($66, $2E, 1, 0); Result := ccAE; end;
    ocGt: begin OSse($66, $2E, 0, 1); Result := ccA; end;
    ocGe: begin OSse($66, $2E, 0, 1); Result := ccAE; end;
  else begin OSse($66, $2E, 0, 1); Result := ccE; end;   { eq / ne: ZF, with PF for unordered }
  end;
end;

function OIntCC(CC: Integer): Integer;
begin
  case CC of
    ocLt: Result := ccL; ocLe: Result := ccLE; ocGt: Result := ccG; ocGe: Result := ccGE; ocEq: Result := ccE;
  else Result := ccNE;
  end;
end;

{ a binary int op (Op the r32, r/m32 opcode: 03 add, 2B sub, 23 and, 0B or, 33 xor, AF imul) computed in N's
  register when it has one (else eax), its second operand a register or its spill slot; that register }
function OBinI(N: Integer; Op: Byte; Commutes: Boolean): Integer;
var X, Y, R, T: Integer;
begin
  X := ON[N].X; Y := ON[N].Y;
  if OInReg(N) then R := ON[N].Loc else R := jAX;
  if OInReg(Y) and (ON[Y].Loc = R) and (X <> Y) then
  begin
    if Commutes then begin T := X; X := Y; Y := T; end else R := jAX;
  end;
  if OIsConst(Y) then
  begin
    { the immediate form: imul R, R, imm32, or the group-1 op with the constant }
    OLoadG(R, X);
    if Op = $AF then
    begin
      JRex(False, R, 0, R); JB($69); JModRR(R, R); JD(Cardinal(Int32(ON[Y].Imm)));
    end
    else
      case Op of
        $03: AluRI(0, R, Int32(ON[Y].Imm), False);
        $2B: AluRI(5, R, Int32(ON[Y].Imm), False);
        $23: AluRI(4, R, Int32(ON[Y].Imm), False);
        $0B: AluRI(1, R, Int32(ON[Y].Imm), False);
      else AluRI(6, R, Int32(ON[Y].Imm), False);
      end;
    Exit(R);
  end;
  OLoadG(R, X);
  if OInReg(Y) then
  begin
    JRex(False, R, 0, ON[Y].Loc);
    if Op = $AF then JB($0F);
    JB(Op);
    JModRR(R, ON[Y].Loc);
  end
  else
  begin
    JRex(False, R, 0, jSP);
    if Op = $AF then JB($0F);
    JB(Op);
    JMem(R, jSP, OSlot(Y));
  end;
  Result := R;
end;

{ a binary double op (F2 0F Op: 58 add, 5C sub, 59 mul, 5E div) computed in N's register when it has one (else
  xmm0); that register }
function OBinX(N: Integer; Op: Byte; Commutes: Boolean): Integer;
var X, Y, R, T: Integer;
begin
  X := ON[N].X; Y := ON[N].Y;
  if OInReg(N) then R := ON[N].Loc else R := 0;
  if (OAvx = 1) and OInReg(X) and (ON[X].Loc <> R) then
  begin
    { AVX: X read where it is, with no copy into R first (registers 0 and 1 are never allocated) }
    if OIsConst(Y) then begin OConstX(1, Y); OVexRR(Op, R, ON[X].Loc, 1); end
    else if OInReg(Y) then OVexRR(Op, R, ON[X].Loc, ON[Y].Loc)
    else OVexRM(Op, R, ON[X].Loc, jSP, OSlot(Y));
    Exit(R);
  end;
  if OInReg(Y) and (ON[Y].Loc = R) and (X <> Y) then
  begin
    if Commutes then begin T := X; X := Y; Y := T; end else R := 0;
  end;
  if OIsConst(Y) then
  begin
    OLoadX(R, X);
    OConstX(1, Y);
    OSse($F2, Op, R, 1);
    Exit(R);
  end;
  OLoadX(R, X);
  if OInReg(Y) then OSse($F2, Op, R, ON[Y].Loc) else OSseM($F2, Op, R, jSP, OSlot(Y));
  Result := R;
end;

procedure OBox(V: Integer); forward;

{ cmp R, the threadvar at Disp (64-bit) }
procedure OCmpRVar(R, Disp: Integer);
begin JVar(True, $3B, R, Disp, 0); end;

threadvar { thread-scratch: the compiler's, for the template it compiles }
  { rax holds VStack register ORaxReg at code position ORaxAt: a node whose last instruction stored it there, every
    path of its code through that store (OSetRax; a block's start clears it) }
  ORaxReg, ORaxAt: Integer;

procedure OSetRax(R: Integer); inline;
begin ORaxReg := R; ORaxAt := JitLen; end;

{ VStack register R into rax, unless the code just before left it there }
procedure OLdTag(R: Integer);
begin
  if (ORaxReg = R) and JitStillAt(ORaxAt) then Exit;
  MovRM(jAX, jBX, R * 8);
end;

{ R (a value xored with r13) against the tag mask in the region's slot (OMaskSlot): NE unless it was a pointer }
procedure OTestTagMask(R: Integer = jAX);
begin
  JRex(True, R, 0, jSP); JB($85); JMem(R, jSP, OMaskSlot * 8);   { test [rsp + OMaskSlot * 8], R }
end;

{ the receiver of element node N (VStack register Reg) as an object in rax, else N's deopt }
procedure OElemReceiver(N: Integer);
begin
  OLdTag(ON[N].Reg);
  AluRR($31, jAX, jR13, True);
  if (ON[N].Reg < Length(OElemChecked)) and OElemChecked[ON[N].Reg] then Exit;
  OTestTagMask;
  OJccGuardFb(ccNE, N, ofbElem);
  CmpBMI(jAX, 4, ckObject);
  OJccGuardFb(ccNE, N, ofbElem);
end;

{ log2 of a typed array kind's element size }
function OTAShift(Kind: Int64): Integer;
begin
  case Kind of
    taUint8, taUint8C, taInt8: Result := 0;
    taInt16, taUint16: Result := 1;
    taFloat64: Result := 3;
  else Result := 2;
  end;
end;

threadvar { thread-scratch: the compiler's, for the template it compiles }
  { the typed array access node that OCode emitted last left its index node OTACacheX in rcx and the elements'
    address from cached view slot OTACacheS in rdx, at code position OTACacheAt (-1 none; reset at each block's
    start). A later access in the block finds them there while no code was emitted since: the nodes between, such
    as the adds OTAGroups folded into displacements, emitted nothing }
  OTACacheX, OTACacheS, OTACacheAt: Integer;

{ node N's code leaves rcx and rdx as they were, so a typed array access emitted before it still finds its index
  and address there. The allocator never hands out rcx or rdx, and these nodes' code touches only rax, xmm0, xmm1
  and N's own register (OBinI, OBinX, OLoadG, OStoreG, the guards' jumps away); onD2I's cold fragment keeps them
  too. Not onMulI (its -0 check), onModI by anything but a power of two, a shift by a variable count, comparisons
  (OCmpG through ecx) }
function OKeepsTACache(N: Integer): Boolean;
begin
  case ON[N].Op of
    onAddI, onSubI, onAndI, onOrI, onXorI, onNegI, onNotI, onAddD, onSubD, onMulD, onDivD, onNegD, onI2D, onD2I:
      Result := True;
    onShlI, onShrI, onUShrI: Result := OIsConst(ON[N].Y);
    onModI:
      Result := OIsConst(ON[N].Y) and (Int32(ON[ON[N].Y].Imm) > 0)
        and (Int32(ON[ON[N].Y].Imm) and (Int32(ON[ON[N].Y].Imm) - 1) = 0);
  else Result := False;
  end;
end;

{ typed array element node N: rax the view (checked: its kind, the index in rcx below its length, an ordinary
  buffer), then rdx the bytes' address (the element at rdx + rcx << size + DataOff). OLoadG's 32-bit moves leave
  rcx's upper half zero, so rcx indexes as it is. Through a cached view, Adjacent says the block's last typed
  array access ends here, with no code since: when it took the same index node and slots, rcx and rdx still hold
  them. The cached view's slots, or -1 }
function OTAAddress(N: Integer; Store, Adjacent: Boolean): Integer;
var S, C: Integer; Hit: Boolean;
begin
  { a loop's cached view: the instruction's receiver register, or the one it was moved from in the same block (the
    loop never writes that one, so the move's target still holds its value) }
  C := -1;
  if (ON[N].PC >= 0) and (ON[N].PC < Length(OLTCOf)) then C := OLTCOf[ON[N].PC];
  if (C >= 0) and (OLTC[C].Kind = Integer(ON[N].Imm)) and (OLTC[C].Slot >= 0) then
    S := OLTC[C].Slot * 8
  else if (ON[N].Reg < Length(OTASlot)) and (OTASlot[ON[N].Reg] >= 0) and (OElemTA[ON[N].Reg] = Integer(ON[N].Imm)) then
    S := OTASlot[ON[N].Reg] * 8
  else S := -1;
  Result := S;
  if S >= 0 then
  begin
    { the entry's or the loop's length (0 when the buffer's bytes are not to be used directly) and elements'
      address }
    Hit := Adjacent and (OTACacheX = ON[N].X) and (OTACacheS = S);
    if not Hit then OLoadG(jCX, ON[N].X);
    { (an access at x + k that an earlier access's check covers: x, below the length less k) }
    if OTADisp[N] = 0 then
    begin
      JRex(False, jCX, 0, jSP); JB($3B); JMem(jCX, jSP, S);   { cmp ecx, [rsp + S] }
      OJccGuardFb(ccAE, N, ofbElem);
      if OTAKMax[N] > 0 then
      begin
        { x + the largest later k below the length too (x < length < 2^31: no wrap) }
        JB($8D); JB($41); JB(OTAKMax[N]);                        { lea eax, [rcx + k] }
        JRex(False, jAX, 0, jSP); JB($3B); JMem(jAX, jSP, S);   { cmp eax, [rsp + S] }
        OJccGuardFb(ccAE, N, ofbElem);
      end;
    end;
    if not Hit then MovRM(jDX, jSP, S + 8);
    Exit;
  end;
  { (OTAGroups covers only accesses through a cached view: a guard with no frame state, so OEmit drops the region) }
  if OTADisp[N] <> 0 then begin OJccGuardFb(-1, N, ofbElem); Exit; end;
  OElemReceiver(N);
  if (ON[N].Reg >= Length(OElemTA)) or (OElemTA[ON[N].Reg] <> Integer(ON[N].Imm)) then
  begin
    CmpBMI(jAX, PtrInt(@PObj(nil)^.OKind), okTypedArray);
    OJccGuardFb(ccNE, N, ofbElem);
    MovzxBRM(jDX, jAX, PtrInt(@PObj(nil)^.OFlags));
    ShiftRI(5, jDX, 4, False);
    AluRI(7, jDX, Integer(ON[N].Imm), False);
    OJccGuardFb(ccNE, N, ofbElem);
  end;
  OLoadG(jCX, ON[N].X);
  Mov32RM(jDX, jAX, PtrInt(@PObj(nil)^.Aux2));
  AluRR($85, jDX, jDX, False);
  OJccGuardFb(ccS, N, ofbElem);
  AluRR($39, jCX, jDX, False);
  OJccGuardFb(ccAE, N, ofbElem);
  MovRM(jDX, jAX, PtrInt(@PObj(nil)^.Aux1));
  AluRR($31, jDX, jR13, True);
  if Store then TestBMI(jDX, PtrInt(@PObj(nil)^.OFlags), bfNoCellWrite)
  else TestBMI(jDX, PtrInt(@PObj(nil)^.OFlags), bfNoCellRead);
  OJccGuardFb(ccNE, N, ofbElem);
  MovRM(jDX, jDX, PtrInt(@PObj(nil)^.Aux1));
  AluRR($31, jDX, jR13, True);
  Mov32RM(jAX, jAX, PtrInt(@PObj(nil)^.Pad));
  AluRR($01, jDX, jAX, True);
end;

{ the write barrier after rax went into the cell in rdx (rcx scratch): an old cell not yet remembered that now
  points into the nursery is remembered, every allocatable register kept around the call }
{ onArrSet's store of V into a hole at index Idx of array O's elements (below their length; no element guard on
  O): JH_SetElem's dense store when the prototypes leave it to one. False: not done (the region's exit) }
function OptHoleStore(O: PObj; Idx: Integer; V: TValue): Boolean;
var E: PValueArray;
begin
  Result := (O^.OKind = okArray) and ((O^.OFlags and 64) = 0) and (Idx < ArrayDenseMax) and   { 64: ofElemGuard }
            AppendProtosPlain(O);
  if not Result then Exit;
  E := O^.Elements;
  E^.Data[Idx] := V;
  WriteBarrier(@E^.Hdr, V);
end;

{ onArrGet's read of a hole at index Idx of O's elements (GetElemV's miss): undefined when O is a plain object or
  an array and no index-keyed property of it or its prototypes can answer it, else the hole (the region's exit) }
function OptHoleRead(O: PObj; Idx: Integer): TValue;
begin
  if ((O^.OKind = okPlain) or (O^.OKind = okArray)) and not O^.Shape^.HasIndexKeys and ElemMissUndefined(O, Idx) then
    Result := VUndefined
  else Result := VHole;
end;

procedure OBarrier;
var L1, L2, L3, L4, K: Integer;
begin
  MovzxBRM(jCX, jDX, 5);
  AluRI(4, jCX, cfOld or cfRemembered, False);
  AluRI(7, jCX, cfOld, False);
  L1 := JccFwd(ccNE);
  MovRR(jCX, jAX);
  ShiftRI(5, jCX, 48, True);
  AluRI(7, jCX, TAG_PTR_HI, False);
  L2 := JccFwd(ccNE);
  MovRR(jCX, jAX);
  AluRR($31, jCX, jR13, True);
  OCmpRVar(jCX, JitVarNurseryStart);
  L3 := JccFwd(ccB);
  OCmpRVar(jCX, JitVarNurseryLimit);
  L4 := JccFwd(ccAE);
  { push rsi, rdi, r8 - r11 (rsp stays aligned), xmm2 - xmm15 below them }
  JB($56); JB($57); JB($41); JB($50); JB($41); JB($51); JB($41); JB($52); JB($41); JB($53);
  AluRI(5, jSP, 112, True);
  for K := 0 to 13 do OSseM($F2, $11, 2 + K, jSP, K * 8);
  MovRR(jDI, jDX);
  CallAbs(@Remember);
  for K := 0 to 13 do OSseM($F2, $10, 2 + K, jSP, K * 8);
  AluRI(0, jSP, 112, True);
  JB($41); JB($5B); JB($41); JB($5A); JB($41); JB($59); JB($41); JB($58); JB($5F); JB($5E);
  PatchHere(L1); PatchHere(L2); PatchHere(L3); PatchHere(L4);
end;

{ property node N's receiver (VStack register Reg) in rax as an object: unless its shape is known to hold, checked
  to be an object of the IC's shape (and for a get or a store taking an add transition, OPropAddsOkPlain, Kind, its
  object kind) }
procedure OPropReceiver(N: Integer; Kind: Boolean);
begin
  OLdTag(ON[N].Reg);
  AluRR($31, jAX, jR13, True);
  if (ON[N].Imm and PROP_KNOWN) <> 0 then Exit;
  if (ON[N].Imm and PROP_OBJ) = 0 then
  begin
    OTestTagMask;
    OJccGuardFb(ccNE, N, ofbProp);
    CmpBMI(jAX, 4, ckObject);
    OJccGuardFb(ccNE, N, ofbProp);
  end;
  MovRI(jCX, JitPin(OPropShape[ON[N].PC]));
  CmpRM(jCX, jAX, PtrInt(@PObj(nil)^.Shape));
  OJccGuardFb(ccNE, N, ofbProp);
  if Kind then
  begin
    CmpBMI(jAX, PtrInt(@PObj(nil)^.OKind), OPropKind[ON[N].PC]);
    OJccGuardFb(ccNE, N, ofbProp);
  end;
end;

{ the slot of property node N in rax's object inline (an overflow slot is the baseline's) }
procedure OPropInline(N: Integer);
begin
  MovzxWRM(jCX, jAX, PtrInt(@PObj(nil)^.InlineCap));
  AluRI(7, jCX, Integer(ON[N].Imm and $FFFFFFFF), False);
  OJccGuardFb(ccBE, N, ofbProp);
end;

{ a cold fragment of Kind for Slot (OCold): At the hot code's forward jump to it (its rel32 emitted), returning to
  the current position }
procedure OAddCold(Kind, At, Slot: Integer);
begin
  JitAlignTarget;
  if OColdCount >= Length(OCold) then SetLength(OCold, OColdCount * 2 + 16);
  OCold[OColdCount].Kind := Kind; OCold[OColdCount].At := At; OCold[OColdCount].Slot := Slot;
  OCold[OColdCount].Back := JitLen;
  Inc(OColdCount);
end;

{ slot Slot of the object in rax (of a shape holding it) into rax: an inline slot, or past the object's inline
  capacity its overflow store's (a cold fragment) }
procedure OSlotLoad(Slot: Integer);
var L: Integer;
begin
  MovzxWRM(jCX, jAX, PtrInt(@PObj(nil)^.InlineCap));
  AluRI(7, jCX, Slot, False);
  L := JccFwd(ccBE);
  MovRM(jAX, jAX, PtrInt(@PObj(nil)^.Slots) + Slot * 8);
  OAddCold(1, L, Slot);
end;

{ property get node N's slot of the object in rax (its receiver's, or the holder's of IC entry E) into rax: read
  inline directly when the receiver's inline capacity is known to hold it (PROP_INL) or the holder is a prototype
  (the object its guarded shapes lead to: its inline capacity known now; an object's never changes) that holds
  it inline }
procedure OPropSlotLoad(N: Integer; E: PICEntry);
var S: Integer; H: PObj;
begin
  S := Integer(ON[N].Imm and $FFFFFFFF);
  if (E^.Depth > 0) and (E^.VerMask = 0) then
  begin
    if E^.Depth = 1 then H := ObjOf(E^.Shape^.Proto) else H := ObjOf(E^.Holder[E^.Depth - 2]^.Proto);
    if S < H^.InlineCap then
    begin
      MovRM(jAX, jAX, PtrInt(@PObj(nil)^.Slots) + S * 8);
      Exit;
    end;
  end
  else if (ON[N].Imm and PROP_INL) <> 0 then
  begin
    MovRM(jAX, jAX, PtrInt(@PObj(nil)^.Slots) + S * 8);
    Exit;
  end
  else if OInlMax[ON[N].PC] >= 0 then
  begin
    { the capacity the later gets of its receiver need (OInlHoist): too little leaves (ofbElem: next time each
      checks its own) }
    MovzxWRM(jCX, jAX, PtrInt(@PObj(nil)^.InlineCap));
    AluRI(7, jCX, OInlMax[ON[N].PC], False);
    OJccGuardFb(ccBE, N, ofbElem);
    MovRM(jAX, jAX, PtrInt(@PObj(nil)^.Slots) + S * 8);
    Exit;
  end;
  OSlotLoad(S);
end;

{ array set node N's store into a hole (rcx the element's address, rdx the elements): OptHoleStore's store when
  the array's prototypes leave it to a dense store, else the exit (rsi, rdi, r8 - r11 and xmm2 - xmm15 kept as
  OBarrier keeps them) }
procedure OHoleStoreCold(N: Integer);
var KH, LF: Integer; LS: array[0..7] of Integer;
begin
  { an array (no element guard: the hot code's check) whose prototypes are this realm's Array.prototype and
    Object.prototype, neither with an index key or an element guard, and elements no longer than ArrayDenseMax:
    OptHoleStore's store without the call (rax only, rcx and rdx kept for the call) }
  MovRM(jAX, jBX, ON[N].Reg * 8);
  AluRR($31, jAX, jR13, True);
  CmpBMI(jAX, PtrInt(@PObj(nil)^.OKind), okArray);
  LS[0] := JccFwd(ccNE);
  MovRM(jAX, jAX, PtrInt(@PObj(nil)^.Shape));
  MovRM(jAX, jAX, PtrInt(@PShape(nil)^.Proto));
  OCmpRVar(jAX, JitVarArrayProto);
  LS[1] := JccFwd(ccNE);
  for KH := 0 to 1 do
  begin
    AluRR($31, jAX, jR13, True);
    TestBMI(jAX, PtrInt(@PObj(nil)^.OFlags), 64);
    LS[2 + KH * 3] := JccFwd(ccNE);
    MovRM(jAX, jAX, PtrInt(@PObj(nil)^.Shape));
    CmpBMI(jAX, PtrInt(@PShape(nil)^.HasIndexKeys), 0);
    LS[3 + KH * 3] := JccFwd(ccNE);
    if KH = 0 then
    begin
      MovRM(jAX, jAX, PtrInt(@PShape(nil)^.Proto));
      OCmpRVar(jAX, JitVarObjectProto);
      LS[4] := JccFwd(ccNE);
    end;
  end;
  MovRI(jAX, ArrayDenseMax);
  Cmp32RM(jAX, jDX, PtrInt(@PValueArray(nil)^.Len));
  LS[7] := JccFwd(ccB);
  if ON[N].Y >= 0 then MovRM(jAX, jSP, OScratch) else MovRM(jAX, jBX, (-1 - ON[N].Y) * 8);
  MovMR(jCX, 0, jAX);
  if ON[N].Y < 0 then OBarrier;
  LF := JmpFwd;
  for KH := 0 to 7 do PatchHere(LS[KH]);
  AluRR($29, jCX, jDX, True);                                { sub rcx, rdx }
  AluRI(5, jCX, PtrInt(@PValueArray(nil)^.Data), True);
  ShiftRI(5, jCX, 3, True);                                  { rcx: the index }
  if ON[N].Y >= 0 then MovRM(jDX, jSP, OScratch) else MovRM(jDX, jBX, (-1 - ON[N].Y) * 8);
  JB($56); JB($57); JB($41); JB($50); JB($41); JB($51); JB($41); JB($52); JB($41); JB($53);
  AluRI(5, jSP, 112, True);
  for KH := 0 to 13 do OSseM($F2, $11, 2 + KH, jSP, KH * 8);
  MovRM(jDI, jBX, ON[N].Reg * 8);
  AluRR($31, jDI, jR13, True);
  JRex(False, jSI, 0, jCX); JB($8B); JModRR(jSI, jCX);   { mov esi, ecx }
  CallAbs(@OptHoleStore);
  for KH := 0 to 13 do OSseM($F2, $10, 2 + KH, jSP, KH * 8);
  AluRI(0, jSP, 112, True);
  JB($41); JB($5B); JB($41); JB($5A); JB($41); JB($59); JB($41); JB($58); JB($5F); JB($5E);
  JB($84); JB($C0);                                          { test al, al }
  OJccGuardFb(ccE, N, ofbElem);
  PatchHere(LF);
end;

{ the cold fragments }
procedure OEmitCold;
var K, L, L2: Integer;
begin
  for K := 0 to OColdCount - 1 do
  begin
    PatchHere(OCold[K].At);
    case OCold[K].Kind of
      1:
        begin
          { rax the object, rcx its inline capacity }
          MovRI(jDX, Cardinal(OCold[K].Slot));
          AluRR($29, jDX, jCX, False);                          { sub edx, ecx }
          MovRM(jAX, jAX, PtrInt(@PObj(nil)^.Overflow));
          MovRMIdx(jAX, jAX, jDX, PtrInt(@PValueArray(nil)^.Data));
        end;
      2:
        begin
          { rax the object, rdx its inline capacity, rcx the value: rax becomes the overflow store (the barrier's
            cell) }
          JB($F7); JB($DA);                                     { neg edx }
          AluRI(0, jDX, OCold[K].Slot, False);
          MovRM(jAX, jAX, PtrInt(@PObj(nil)^.Overflow));
          MovMRIdx(jAX, jDX, PtrInt(@PValueArray(nil)^.Data), jCX);
        end;
      3: OHoleStoreCold(OCold[K].Slot);
      4:
        begin
          { ToInt32 of node Slot's double past 2^63, NaN or an infinity into eax (7.1.6): its integer bits from the
            exponent's shift of the significand (none left past a shift of 31: 0), negated for a negative one. rcx
            and rdx come back as they were (OKeepsTACache) }
          OLoadX(0, ON[OCold[K].Slot].X);
          JB($51); JB($52);                                          { push rcx; push rdx }
          MovqRX(jAX, 0);
          MovRR(jCX, jAX);
          ShiftRI(5, jCX, 52, True);
          AluRI(4, jCX, $7FF, False);
          AluRI(5, jCX, 1075, False);
          AluRI(7, jCX, 31, False);
          L := JccFwd(ccA);
          MovRR(jDX, jAX);
          ShiftRI(4, jDX, 12, True);
          ShiftRI(5, jDX, 12, True);
          JB($48); JB($0F); JB($BA); JB($EA); JB(52);                { bts rdx, 52 }
          JB($48); JB($D3); JB($E2);                                 { shl rdx, cl }
          AluRR($85, jAX, jAX, True);
          L2 := JccFwd(ccNS);
          JB($F7); JB($DA);                                          { neg edx }
          PatchHere(L2);
          JRex(False, jDX, 0, jAX); JB($89); JModRR(jDX, jAX);       { mov eax, edx }
          L2 := JmpFwd;
          PatchHere(L);
          AluRR($31, jAX, jAX, False);
          PatchHere(L2);
          JB($5A); JB($59);                                          { pop rdx; pop rcx }
        end;
    end;
    JB($E9); JD(Cardinal(OCold[K].Back - (JitLen + 4)));
  end;
end;

{ DataView node N's view in rax: its length (an int >= 0) into rcx, zero-extended (rdx clobbered) }
procedure ODVLength(N: Integer);
begin
  MovRM(jCX, jAX, PtrInt(@PObj(nil)^.Aux2));
  MovRR(jDX, jCX);
  ShiftRI(5, jDX, 48, True);
  AluRI(7, jDX, TAG_INT_HI, False);
  OJccGuardFb(ccNE, N, ofbProp);
  JRex(False, jCX, 0, jCX); JB($89); JModRR(jCX, jCX);           { mov ecx, ecx }
  AluRR($85, jCX, jCX, False);
  OJccGuardFb(ccS, N, ofbProp);
end;

{ DataView node N's buffer in rax, the view's offset + length in rdx: the buffer's length an int at least that
  (rax and rcx clobbered) }
procedure ODVBufLen(N: Integer);
begin
  MovRM(jCX, jAX, PtrInt(@PObj(nil)^.Aux2));
  MovRR(jAX, jCX);
  ShiftRI(5, jAX, 48, True);
  AluRI(7, jAX, TAG_INT_HI, False);
  OJccGuardFb(ccNE, N, ofbProp);
  JRex(False, jCX, 0, jCX); JB($89); JModRR(jCX, jCX);           { mov ecx, ecx }
  AluRR($39, jDX, jCX, True);
  OJccGuardFb(ccA, N, ofbProp);
end;

{ get node N's once bit (OLoopOnce): its byte's offset from rsp and its mask in it, False when it has none }
function OOnceBitAt(PC: Integer; out Disp: Integer; out Mask: Byte): Boolean;
var B: Integer;
begin
  Result := False; Disp := 0; Mask := 0;
  if (PC < 0) or (PC >= Length(OOnceOf)) then Exit;
  B := OOnceOf[PC];
  if (B < 0) or (OLoopOnce[B shr 6].Slot < 0) then Exit;
  Disp := OLoopOnce[B shr 6].Slot * 8 + (B and 63) shr 3;
  Mask := Byte(1 shl (B and 7));
  Result := True;
end;

function OOnceBit(N: Integer; out Disp: Integer; out Mask: Byte): Boolean;
begin
  Result := OOnceBitAt(ON[N].PC, Disp, Mask);
end;

procedure OOrBMI(Base, Disp: Integer; Imm: Byte);      { or byte [Base + Disp], Imm }
begin JRex(False, 0, 0, Base); JB($80); JMem(1, Base, Disp); JB(Imm); end;

{ read node N of an inlined call's callee (OOnceCallee) with its once bit: before its read (Lf: the jump past it
  when the bit is set) }
function OCalleeOnceBegin(N: Integer; out Disp: Integer; out Mask: Byte; out Lf: Integer): Boolean;
begin
  Result := (ON[N].PC >= 0) and (ON[N].PC < Length(OOnceCallee)) and (OOnceCallee[ON[N].PC] >= 0) and
    (ON[N].Kind = vkNone) and OOnceBitAt(ON[N].PC, Disp, Mask);
  Lf := -1;
  if not Result then Exit;
  TestBMI(jSP, Disp, Mask);
  Lf := JccFwd(ccNE);
end;

threadvar { thread-scratch: the compiler's, for the template it compiles }
  { a callee read's path for its bit set (OCalleeOnceEnd), placed after the read's store: by its guard when the guard's
    code comes next (onInlGuard), else by OOnceFlush; OOnceFastL the jump to it (-1 none), OOnceFastN the read }
  OOnceFastL, OOnceFastN: Integer;

{ after its read (the value in rax): the bit set when it is the closure the site's guard compares with (Skip: a jump
  from the read that sets no bit, -1 none); the path for the bit set left pending (OOnceFastL) }
procedure OCalleeOnceEnd(N, Disp: Integer; Mask: Byte; Lf, Skip: Integer);
var L1: Integer;
begin
  MovRI(jCX, QWord(PtrUInt(OSites[OOnceCallee[ON[N].PC]].Cell)));
  CmpRM(jAX, jCX, 0);
  L1 := JccFwd(ccNE);
  OOrBMI(jSP, Disp, Mask);
  PatchHere(L1);
  if Skip >= 0 then PatchHere(Skip);
  OOnceFastL := Lf; OOnceFastN := N;
end;

{ the pending read's path for its bit set: the closure from the guard's cell into rax and the read's register }
procedure OOnceFastPath;
begin
  PatchHere(OOnceFastL);
  OOnceFastL := -1;
  MovRI(jCX, QWord(PtrUInt(OSites[OOnceCallee[ON[OOnceFastN].PC]].Cell)));
  MovRM(jAX, jCX, 0);
  MovMR(jBX, ON[OOnceFastN].Y * 8, jAX);
end;

{ the pending read's path for its bit set right here, the read's own path jumping past it (both leave the closure
  in rax and the read's register) }
procedure OOnceFlush;
var L: Integer;
begin
  if OOnceFastL < 0 then Exit;
  L := JmpFwd;
  OOnceFastPath;
  PatchHere(L);
  OSetRax(ON[OOnceFastN].Y);
end;

{ guard node N is the pending read's site's, its code next: the read's own path into its compare, the path for the
  bit set past it }
function OOnceFastFor(N: Integer): Boolean;
begin
  Result := (OOnceFastL >= 0) and (ON[N].Op = onInlGuard) and (OSites[ON[N].Imm].Cell <> nil) and
    (ON[N].PC >= 0) and (ON[N].PC < Length(OOnceGuardW)) and (OOnceGuardW[ON[N].PC] = ON[OOnceFastN].PC) and
    (ON[N].Reg = ON[OOnceFastN].Y) and (OOnceCallee[ON[OOnceFastN].PC] = ON[N].Imm);
end;

{ the guard at virtual PC G is a call's (not a new's) whose callee a polymorphic call's dispatch (role 4, OBuildStream's
  InlineAt, the instruction before it) has just checked: a function of the site's template in the same register,
  and no class constructor (otbTpl's test checks that bit for it), so the guard checks nothing of the callee again.
  Not a guard that compares with one closure (OSites' Cell): that is more than the dispatch knows }
function ODispatched(G: Integer): Boolean;
var S: Integer;
begin
  Result := False;
  if (G <= 0) or (G >= OVLen) or (OVRole[G] <> 1) or (OVRole[G - 1] <> 4) then Exit;
  S := OVSite[G];
  if (S < 0) or (S >= OSiteCount) or OSites[S].IsNew or OSites[S].IsFI or (OSites[S].Cell <> nil) then Exit;
  Result := (OSites[S].Guard = G) and (OVTpl[G - 1] = OSites[S].Tc) and (OA(OIns(G - 1)) = OA(OIns(G)));
end;

{ get-IC entry E's holder for the receiver in rax (of E's shape) into rax: from E's shape (a constant) along its
  prototypes, each checked to have E's holder shape }
procedure OPropHolder(N: Integer; E: PICEntry; Fb: Integer = ofbProp);
var D: Integer;
begin
  if E^.Depth = 0 then Exit;
  MovRI(jCX, JitPin(E^.Shape));
  for D := 0 to E^.Depth - 1 do
  begin
    MovRM(jAX, jCX, PtrInt(@PShape(nil)^.Proto));
    AluRR($31, jAX, jR13, True);
    MovRI(jCX, JitPin(E^.Holder[D]));
    CmpRM(jCX, jAX, PtrInt(@PObj(nil)^.Shape));
    OJccGuardFb(ccNE, N, Fb);
  end;
end;

{ the holder of IC entry E (Depth > 0) into rax, its shapes checked at the entry (onEntryHolder) }
procedure OHolderLoad(E: PICEntry);
begin
  if E^.Depth = 1 then MovRI(jCX, JitPin(E^.Shape)) else MovRI(jCX, JitPin(E^.Holder[E^.Depth - 2]));
  MovRM(jAX, jCX, PtrInt(@PShape(nil)^.Proto));
  AluRR($31, jAX, jR13, True);
end;

{ a polymorphic property get's value into rax: the receiver's shape against each IC entry's in turn (none: the
  deopt), then that entry's holder and inline slot }
procedure OPropPolyGet(N: Integer; IC: PPropIC);
var E, L, ND: Integer; En: PICEntry; Done: array[0..3] of Integer;
begin
  OLdTag(ON[N].Reg);
  AluRR($31, jAX, jR13, True);
  if (ON[N].Imm and PROP_OBJ) = 0 then
  begin
    OTestTagMask;
    OJccGuardFb(ccNE, N, ofbProp);
    CmpBMI(jAX, 4, ckObject);
    OJccGuardFb(ccNE, N, ofbProp);
  end;
  ND := 0;
  for E := 0 to IC^.PolyCount - 1 do
  begin
    En := OICEntry(IC, E);
    MovRI(jCX, JitPin(En^.Shape));
    CmpRM(jCX, jAX, PtrInt(@PObj(nil)^.Shape));
    L := JccFwd(ccNE);
    CmpBMI(jAX, PtrInt(@PObj(nil)^.OKind), En^.Kind);
    OJccGuardFb(ccNE, N, ofbProp);
    OPropHolder(N, En);
    { (an own slot below PLAIN_MIN_CAP of a plain object: inline) }
    if (En^.Depth = 0) and (En^.Kind = okPlain) and (En^.Slot < PLAIN_MIN_CAP) then
      MovRM(jAX, jAX, PtrInt(@PObj(nil)^.Slots) + En^.Slot * 8)
    else OSlotLoad(En^.Slot);
    Done[ND] := JmpFwd;
    Inc(ND);
    PatchHere(L);
  end;
  OJccGuardFb(-1, N, ofbProp);
  for E := 0 to ND - 1 do PatchHere(Done[E]);
end;

type
  { an inlined callee's deopt: its frames, outermost first, each callee register A (of the region's frame), Argc,
    template T, the PC it resumes at once the frame it calls returns; NextPC the region's frame's }
  POInlDesc = ^TOInlDesc;
  TOInlDesc = record
    N, NextPC: Integer;
    Lv: array[0..OPT_INLINE_DEPTH - 1] of record A, Argc, PC: Integer; T: PFuncTemplate; Kind: Byte; end;
  end;

function OInlDesc(S: Integer): POInlDesc; forward;

procedure ORaiseTop; forward;

{ node N's code }
threadvar { thread-scratch: the compiler's, for the template it compiles }
  { rax holds the tagged constant OTagRax since a run of onStoreTag nodes started (a block's start or any other
    node's code ends it) }
  OTagRaxOk: Boolean;
  OTagRax: Int64;
  { ProtoEpoch was checked to be the compile's (OEpoch) since this block's start, with no node since that can run
    code which bumps it (an add store's transition then holds without its IC's check) }
  OEpochOk: Boolean;
  OEpoch: Integer;
  { GPR OUntagR (rax or rdx) holds VStack register OUntagReg's object untagged at code position OUntagAt (a store
    into a young object left it there) }
  OUntagReg, OUntagR, OUntagAt: Integer;
  { the block whose nodes OCode emits and the index of the current one in its Nodes }
  OCurBlk, OCurIdx: Integer;

{ add store PC's transition checked by the prototype epoch alone: its IC caches it at the compile's epoch (a class
  field's define reads no prototype) }
function OAddByEpoch(PC: Integer): Boolean;
begin
  Result := (OPropIC[PC]^.NewShape = OPropNew[PC]) and
    ((OOpOf(OIns(PC)) = opDefField) or ((OPropIC[PC]^.Depth = OEpoch) and not AddICUnsafe));
end;

{ ProtoEpoch the compile's, unless checked since the block's start (OEpochOk): add store N's check }
procedure OEpochCheck(N: Integer);
begin
  if OEpochOk then Exit;
  MovRI(jCX, QWord(PtrUInt(@ProtoEpoch)));
  JRex(False, 0, 0, jCX); JB($81); JMem(7, jCX, 0); JD(Cardinal(OEpoch));   { cmp dword [rcx], OEpoch }
  OJccGuardFb(ccNE, N, ofbProp);
  OEpochOk := True;
end;

{ store node N's value a constant int or boolean node (its tagged value into V: no boxing through rax) }
function OPropSetConst(N: Integer; out V: Int64): Boolean;
var Y: Integer;
begin
  Result := False;
  V := 0;
  Y := ON[N].Y;
  if (Y < 0) or not (OIsConst(Y) and (ON[Y].Kind in [vkInt, vkBool])) then Exit;
  if ON[Y].Kind = vkInt then V := Int64(TAG_INT or QWord(Cardinal(Int32(ON[Y].Imm))))
  else if ON[Y].Imm <> 0 then V := Int64(VTrue)
  else V := Int64(VFalse);
  Result := True;
end;

{ add store N to a young object leaves its shape to the next store's: the next node that does more than store a
  constant or copy a tagged register is an add store to the same young object, known to have N's new shape, whose
  code checks nothing (the prototype epoch already checked, no pending callee read to flush), so nothing between
  them can leave the region or look at the shape (an add after a literal's own properties on the same register
  with the epoch not yet checked cannot be written today: a literal is built in a temporary register) }
function OAddDefers(N: Integer): Boolean;
var J, M: Integer;
begin
  Result := False;
  if (ON[N].Imm and (PROP_ADD or PROP_YOUNG or PROP_KNOWN)) <> (PROP_ADD or PROP_YOUNG or PROP_KNOWN) then Exit;
  if OOnceFastL >= 0 then Exit;
  M := -1;
  for J := OCurIdx + 1 to High(OB[OCurBlk].Nodes) do
    if not (ON[OB[OCurBlk].Nodes[J]].Op in [onConst, onStoreTag, onLoadKTag, onCopyTag]) then
    begin
      M := OB[OCurBlk].Nodes[J];
      Break;
    end;
  if (M < 0) or (ON[M].Op <> onPropSet) or (ON[M].Reg <> ON[N].Reg) then Exit;
  if (ON[M].Imm and (PROP_ADD or PROP_YOUNG or PROP_KNOWN or PROP_EXT)) <> (PROP_ADD or PROP_YOUNG or PROP_KNOWN) then
    Exit;
  if OPropShape[ON[M].PC] <> OPropNew[ON[N].PC] then Exit;
  if ((ON[M].Imm and PROP_ICCHK) <> 0) and not (OEpochOk and OAddByEpoch(ON[M].PC)) then Exit;
  Result := True;
end;

procedure OCode(N: Integer);
var L, CC, LH, KH, LE, LU, R, S, L2, L3, L4, L5, L6, L7, C: Integer; LS: array[0..8] of Integer; D: Int64; IC: PPropIC;
  V: TValue;
  Quiet, VK, Plain: Boolean; OnceM: Byte;
begin
  if (OOnceFastL >= 0) and (ON[N].Op <> onConst) and not OOnceFastFor(N) then OOnceFlush;
  if ON[N].Op <> onStoreTag then OTagRaxOk := False;
  if not ((ON[N].Op <= onCopyTag) or (ON[N].Op in [onUnbox, onFlush, onPropGet, onPropSet, onLength, onNewObj,
    onCheckHole, onInlGuard, onUpvGet, onGlobalGet, onVAddChk])) then OEpochOk := False;
  case ON[N].Op of
    onConst: ;   { materialized where it is used }
    onEntry:
      begin
        OLdTag(Integer(ON[N].Imm));
        case ON[N].Kind of
          vkInt:
            begin
              TagOf(jDX, jAX);
              AluRI(7, jDX, TAG_INT_HI, False);
              OJccGuard(ccNE, N);
              OStoreG(N, jAX);
            end;
          vkDbl:
            begin
              TagOf(jDX, jAX);
              AluRI(7, jDX, TAG_INT_HI, False);
              L := JccFwd(ccNE);
              Cvt32ToX(0, jAX);
              CC := JmpFwd;
              PatchHere(L);
              MovRI(jCX, DOUBLE_LIMIT);
              AluRR($39, jAX, jCX, True);
              OJccGuard(ccAE, N);
              MovqXR(0, jAX);
              PatchHere(CC);
              OStoreX(N, 0);
            end;
        else
          begin
            { true 1, false 0, anything else the deopt }
            MovRI(jCX, VTrue);
            AluRR($39, jAX, jCX, True);
            L := JccFwd(ccE);
            MovRI(jCX, VFalse);
            AluRR($39, jAX, jCX, True);
            OJccGuard(ccNE, N);
            AluRR($31, jAX, jAX, False);
            CC := JmpFwd;
            PatchHere(L);
            MovRI(jAX, 1);
            PatchHere(CC);
            OStoreG(N, jAX);
          end;
        end;
      end;
    onAddI, onSubI, onAndI, onOrI, onXorI, onMulI:
      begin
        { (an add only typed array accesses read, which OTAGroups gave its operand and constant) }
        if ON[N].Dead then Exit;
        case ON[N].Op of
          onAddI: CC := $03; onSubI: CC := $2B; onAndI: CC := $23; onOrI: CC := $0B; onXorI: CC := $33;
        else CC := $AF;
        end;
        L := OBinI(N, CC, ON[N].Op in [onAddI, onAndI, onOrI, onXorI, onMulI]);
        { (a wrapping one, OTruncAdds': no overflow check) }
        if (ON[N].Op = onMulI) or ((ON[N].Op in [onAddI, onSubI]) and (ON[N].Imm = 0)) then OJccGuard(ccO, N);
        if ON[N].Op = onMulI then
        begin
          { a zero product of a negative operand is -0 }
          AluRR($85, L, L, False);
          CC := JccFwd(ccNE);
          OLoadG(jDX, ON[N].X);
          OLoadG(jCX, ON[N].Y);
          AluRR($09, jDX, jCX, False);
          OJccGuard(ccS, N);
          PatchHere(CC);
        end;
        if L = jAX then OStoreG(N, jAX);
      end;
    onModI:
      if OIsConst(ON[N].Y) and (Int32(ON[ON[N].Y].Imm) > 0)
        and (Int32(ON[ON[N].Y].Imm) and (Int32(ON[ON[N].Y].Imm) - 1) = 0) then
      begin
        { a power-of-two divisor: a non-negative dividend's remainder is its low bits (a negative one deopts, as
          below) }
        OLoadG(jAX, ON[N].X);
        AluRR($85, jAX, jAX, False);
        OJccGuard(ccS, N);
        AluRI(4, jAX, Int32(ON[ON[N].Y].Imm) - 1, False);
        OStoreG(N, jAX);
      end
      else
      begin
        { a non-negative dividend and a positive divisor (otherwise -0, NaN or the slow cases: the deopt) }
        OLoadG(jAX, ON[N].X);
        OLoadG(jCX, ON[N].Y);
        AluRR($85, jAX, jAX, False);
        OJccGuard(ccS, N);
        AluRR($85, jCX, jCX, False);
        OJccGuard(ccLE, N);
        AluRR($31, jDX, jDX, False);
        JB($F7); JB($F1);                       { div ecx }
        OStoreG(N, jDX);
      end;
    onNegI:
      begin
        OLoadG(jAX, ON[N].X);
        AluRR($85, jAX, jAX, False);
        OJccGuard(ccE, N);                      { -0 }
        JB($F7); JB($D8);                       { neg eax }
        OJccGuard(ccO, N);
        OStoreG(N, jAX);
      end;
    onNotI:
      begin
        OLoadG(jAX, ON[N].X);
        JB($F7); JB($D0);                       { not eax }
        OStoreG(N, jAX);
      end;
    onShlI, onShrI, onUShrI:
      if OIsConst(ON[N].Y) then
      begin
        { a constant count (its low five bits): the shift by an immediate, in N's register when it has one; a
          logical shift by 1 - 31 cannot leave 2^31 and up }
        if OInReg(N) then L := ON[N].Loc else L := jAX;
        OLoadG(L, ON[N].X);
        CC := Integer(ON[ON[N].Y].Imm) and 31;
        if CC <> 0 then
          case ON[N].Op of
            onShlI: ShiftRI(4, L, CC, False);
            onShrI: ShiftRI(7, L, CC, False);
          else ShiftRI(5, L, CC, False);
          end
        else if ON[N].Op = onUShrI then
        begin
          AluRR($85, L, L, False);
          OJccGuard(ccS, N);
        end;
        OStoreG(N, L);
      end
      else
      begin
        OLoadG(jAX, ON[N].X);
        OLoadG(jCX, ON[N].Y);
        JB($D3);
        case ON[N].Op of
          onShlI: JB($E0);
          onShrI: JB($F8);
        else JB($E8);
        end;
        if ON[N].Op = onUShrI then
        begin
          AluRR($85, jAX, jAX, False);
          OJccGuard(ccS, N);                    { 2^31 and up: not an int32 }
        end;
        OStoreG(N, jAX);
      end;
    onAddD, onSubD, onMulD, onDivD:
      begin
        case ON[N].Op of
          onAddD: CC := $58; onSubD: CC := $5C; onMulD: CC := $59;
        else CC := $5E;
        end;
        L := OBinX(N, CC, ON[N].Op in [onAddD, onMulD]);
        if L = 0 then OStoreX(N, 0);
      end;
    onModID:
      begin
        { a non-negative X: idiv's remainder (any Y but 0); a negative one: -0 for Y -1 (idiv would trap at
          -2^31) or a zero remainder; Y 0: NaN }
        if ON[N].Dead then Exit;
        OLoadG(jAX, ON[N].X);
        OLoadG(jCX, ON[N].Y);
        AluRR($85, jCX, jCX, False);
        L := JccFwd(ccE);
        AluRR($85, jAX, jAX, False);
        CC := JccFwd(ccS);
        JB($99); JB($F7); JB($F9);              { cdq; idiv ecx }
        Cvt32ToX(0, jDX);
        L5 := JmpFwd;
        PatchHere(CC);
        AluRI(7, jCX, -1, False);
        L2 := JccFwd(ccE);
        JB($99); JB($F7); JB($F9);              { cdq; idiv ecx }
        AluRR($85, jDX, jDX, False);
        L3 := JccFwd(ccE);
        Cvt32ToX(0, jDX);
        L4 := JmpFwd;
        PatchHere(L2); PatchHere(L3);
        MovRI(jAX, QWord($8000000000000000));
        MovqXR(0, jAX);
        L2 := JmpFwd;
        PatchHere(L);
        MovRI(jAX, CANON_NAN);
        MovqXR(0, jAX);
        PatchHere(L5); PatchHere(L2); PatchHere(L4);
        OStoreX(N, 0);
      end;
    onModTruthy:
      begin
        { Y 0 (NaN) and Y -1 (0 or -0; idiv would trap at -2^31) falsy, else the remainder nonzero }
        OLoadG(jAX, ON[N].X);
        OLoadG(jCX, ON[N].Y);
        AluRR($85, jCX, jCX, False);
        L := JccFwd(ccE);
        AluRI(7, jCX, -1, False);
        L2 := JccFwd(ccE);
        JB($99); JB($F7); JB($F9);              { cdq; idiv ecx }
        AluRR($85, jDX, jDX, False);
        OSetCC(ccNE);
        L3 := JmpFwd;
        PatchHere(L); PatchHere(L2);
        AluRR($31, jAX, jAX, False);
        PatchHere(L3);
        OStoreG(N, jAX);
      end;
    onNegD:
      begin
        OLoadX(0, ON[N].X);
        MovRI(jAX, QWord($8000000000000000));
        MovqXR(1, jAX);
        OSse($66, $57, 0, 1);                   { xorpd }
        OStoreX(N, 0);
      end;
    onI2D:
      begin
        if ON[N].Dead then Exit;
        if OInReg(N) then L := ON[N].Loc else L := 0;
        if OInReg(ON[N].X) then Cvt32ToX(L, ON[ON[N].X].Loc)
        else if not OIsConst(ON[N].X) then OSseM($F2, $2A, L, jSP, OSlot(ON[N].X))   { cvtsi2sd xmmL, dword [slot] }
        else begin OLoadG(jAX, ON[N].X); Cvt32ToX(L, jAX); end;
        OStoreX(N, L);
      end;
    onD2I:
      begin
        { ToInt32: the truncation's low 32 bits; past 2^63 (cvttsd2si's indefinite value) a cold fragment's }
        if OInReg(ON[N].X) then CvtTX64(jAX, ON[ON[N].X].Loc)
        else begin OLoadX(0, ON[N].X); CvtTX64(jAX, 0); end;
        AluRI(7, jAX, 1, True);                  { cmp rax, 1: overflows for 2^63's indefinite value alone }
        L := JccFwd(ccO);
        OAddCold(4, L, N);
        OStoreG(N, jAX);
      end;
    onCmpI:
      begin
        if ON[N].Dead then Exit;
        OCmpG(ON[N].X, ON[N].Y);
        OSetCC(OIntCC(ON[N].Imm));
        OStoreG(N, jAX);
      end;
    onCmpD:
      begin
        if ON[N].Dead then Exit;
        OLoadX(0, ON[N].X);
        OLoadX(1, ON[N].Y);
        CC := OUcomi(ON[N].Imm);
        if ON[N].Imm = ocEq then
        begin
          JB($0F); JB($94); JB($C0);           { sete al }
          JB($0F); JB($9B); JB($C1);           { setnp cl }
          JB($20); JB($C8);                    { and al, cl }
          JB($0F); JB($B6); JB($C0);           { movzx eax, al }
        end
        else if ON[N].Imm = ocNe then
        begin
          JB($0F); JB($95); JB($C0);           { setne al }
          JB($0F); JB($9A); JB($C1);           { setp cl }
          JB($08); JB($C8);                    { or al, cl }
          JB($0F); JB($B6); JB($C0);
        end
        else OSetCC(CC);
        OStoreG(N, jAX);
      end;
    onNotB:
      begin
        OLoadG(jAX, ON[N].X);
        AluRI(6, jAX, 1, False);                { xor eax, 1 }
        OStoreG(N, jAX);
      end;
    onTruthyI:
      begin
        OLoadG(jCX, ON[N].X);
        AluRR($85, jCX, jCX, False);
        OSetCC(ccNE);
        OStoreG(N, jAX);
      end;
    onTruthyD:
      begin
        OLoadX(0, ON[N].X);
        OSse($66, $57, 1, 1);                   { xorpd xmm1, xmm1 }
        OSse($66, $2E, 0, 1);                   { ucomisd: equal or unordered is falsy }
        OSetCC(ccNE);
        OStoreG(N, jAX);
      end;
    onStoreTag:
      begin
        if ON[N].Dead then Exit;
        if not OTagRaxOk or (OTagRax <> ON[N].Imm) then MovRI(jAX, QWord(ON[N].Imm));
        MovMR(jBX, ON[N].X * 8, jAX);
        OSetRax(ON[N].X);
        OTagRaxOk := True;
        OTagRax := ON[N].Imm;
      end;
    onFlush:
      begin
        OBox(ON[N].X);
        MovMR(jBX, Integer(ON[N].Imm) * 8, jAX);
        OSetRax(Integer(ON[N].Imm));
      end;
    onTAGet:
      begin
        S := OTAAddress(N, False, JitStillAt(OTACacheAt));
        D := PtrInt(@PBytes(nil)^.Data) + (OTADisp[N] shl OTAShift(ON[N].Imm));
        { a float32 element of a double node in a register: converted straight into it }
        L := 0;
        if (ON[N].Imm = taFloat32) and (ON[N].Kind = vkDbl) and OInReg(N) then L := ON[N].Loc;
        case ON[N].Imm of
          taUint8, taUint8C: SibOp(0, False, [$0F, $B6], jAX, jDX, jCX, 0, D);
          taInt8: SibOp(0, False, [$0F, $BE], jAX, jDX, jCX, 0, D);
          taInt16: SibOp(0, False, [$0F, $BF], jAX, jDX, jCX, 1, D);
          taUint16: SibOp(0, False, [$0F, $B7], jAX, jDX, jCX, 1, D);
          taInt32, taUint32: SibOp(0, False, [$8B], jAX, jDX, jCX, 2, D);
          taFloat64: SibOp($F2, False, [$0F, $10], 0, jDX, jCX, 3, D);
        else
          if L <> 0 then SibOp($F3, False, [$0F, $5A], L, jDX, jCX, 2, D)   { cvtss2sd xmmL, [element] }
          else
          begin
            SibOp($F3, False, [$0F, $10], 0, jDX, jCX, 2, D);
            JB($F3); JB($0F); JB($5A); JB($C0);           { cvtss2sd xmm0, xmm0 }
          end;
        end;
        if ON[N].Imm = taUint32 then
        begin
          AluRR($85, jAX, jAX, False);
          OJccGuardFb(ccS, N, ofbOverflow);                { 2^31 and up: not an int }
        end;
        if ON[N].Kind = vkDbl then OStoreX(N, L) else OStoreG(N, jAX);
        if S >= 0 then begin OTACacheX := ON[N].X; OTACacheS := S; OTACacheAt := JitLen; end;
      end;
    onTASet:
      begin
        S := OTAAddress(N, True, JitStillAt(OTACacheAt));
        D := PtrInt(@PBytes(nil)^.Data) + (OTADisp[N] shl OTAShift(ON[N].Imm));
        case ON[N].Imm of
          taFloat64:
            begin
              OLoadX(0, ON[N].Y);
              SibOp($F2, False, [$0F, $11], 0, jDX, jCX, 3, D);
            end;
          taFloat32:
            begin
              { cvtsd2ss xmm0 from the double where it is: a register, its spill slot, or (a constant) xmm0 }
              if OIsConst(ON[N].Y) then
              begin
                OLoadX(0, ON[N].Y);
                JB($F2); JB($0F); JB($5A); JB($C0);
              end
              else if OInReg(ON[N].Y) then OSse($F2, $5A, 0, ON[ON[N].Y].Loc)
              else OSseM($F2, $5A, 0, jSP, OSlot(ON[N].Y));
              SibOp($F3, False, [$0F, $11], 0, jDX, jCX, 2, D);
            end;
        else
          begin
            OLoadG(jAX, ON[N].Y);
            case ON[N].Imm of
              taUint8, taInt8: SibOp(0, False, [$88], jAX, jDX, jCX, 0, D);
              taInt16, taUint16: SibOp($66, False, [$89], jAX, jDX, jCX, 1, D);
            else SibOp(0, False, [$89], jAX, jDX, jCX, 2, D);
            end;
          end;
        end;
        if S >= 0 then begin OTACacheX := ON[N].X; OTACacheS := S; OTACacheAt := JitLen; end;
      end;
    onPropGet:
      begin
        IC := OPropIC[ON[N].PC];
        if OPropAcc[ON[N].PC] <> nil then
        begin
          { a folded getter (OAccFold): the holder of its shape, its accessor's getter still a function of the
            template (once per entry into a quiet loop), then the receiver's slot }
          Quiet := OOnceBit(N, LE, OnceM);
          if Quiet then begin TestBMI(jSP, LE, OnceM); LU := JccFwd(ccNE); end;
          OPropHolder(N, @IC^.Poly0);
          OSlotLoad(IC^.Poly0.Slot);
          AluRR($31, jAX, jR13, True);
          MovRM(jAX, jAX, PtrInt(@PAccessor(nil)^.Getter));
          AluRR($31, jAX, jR13, True);
          OTestTagMask;
          OJccGuardFb(ccNE, N, ofbProp);
          CmpBMI(jAX, 4, ckObject);
          OJccGuardFb(ccNE, N, ofbProp);
          CmpBMI(jAX, PtrInt(@PObj(nil)^.OKind), okFunction);
          OJccGuardFb(ccNE, N, ofbProp);
          MovRI(jCX, QWord(PtrUInt(OPropAcc[ON[N].PC])));
          CmpRM(jCX, jAX, PtrInt(@PObj(nil)^.Native));
          OJccGuardFb(ccNE, N, ofbProp);
          if Quiet then begin OOrBMI(jSP, LE, OnceM); PatchHere(LU); end;
          OPropReceiver(N, True);
          OSlotLoad(Integer(ON[N].Imm and $FFFFFFFF));
        end
        else if OPropNat[ON[N].PC] = 1 then
        begin
          { a DataView's byteLength (ODVLenFold): the holder of its shape, its accessor's getter still the
            built-in, then DVP_ByteLength's common case: a fixed length (an int) of a view over a fixed, unshared,
            attached buffer whose length (an int) holds it past the view's offset }
          Quiet := OOnceBit(N, LE, OnceM);
          if Quiet then begin TestBMI(jSP, LE, OnceM); LU := JccFwd(ccNE); end;
          OPropHolder(N, @IC^.Poly0);
          OSlotLoad(IC^.Poly0.Slot);
          AluRR($31, jAX, jR13, True);
          MovRM(jAX, jAX, PtrInt(@PAccessor(nil)^.Getter));
          AluRR($31, jAX, jR13, True);
          OTestTagMask;
          OJccGuardFb(ccNE, N, ofbProp);
          CmpBMI(jAX, 4, ckObject);
          OJccGuardFb(ccNE, N, ofbProp);
          CmpBMI(jAX, PtrInt(@PObj(nil)^.OKind), okNative);
          OJccGuardFb(ccNE, N, ofbProp);
          MovRI(jCX, QWord(PtrUInt(JitDVByteLengthFn)));
          CmpRM(jCX, jAX, PtrInt(@PObj(nil)^.Native));
          OJccGuardFb(ccNE, N, ofbProp);
          if Quiet then begin OOrBMI(jSP, LE, OnceM); PatchHere(LU); end;
          OPropReceiver(N, True);
          ODVLength(N);
          MovMR(jSP, OScratch, jCX);
          Mov32RM(jDX, jAX, PtrInt(@PObj(nil)^.Pad));
          AluRR($01, jDX, jCX, True);
          MovRM(jAX, jAX, PtrInt(@PObj(nil)^.Aux1));
          AluRR($31, jAX, jR13, True);
          TestBMI(jAX, PtrInt(@PObj(nil)^.OFlags), bfShared or bfResizable or bfDetached);
          OJccGuardFb(ccNE, N, ofbProp);
          ODVBufLen(N);
          MovRM(jAX, jSP, OScratch);
          MovRI(jCX, TAG_INT);
          AluRR($09, jAX, jCX, True);
        end
        else if (ON[N].Imm and PROP_POLY) <> 0 then OPropPolyGet(N, IC)
        else if (OICEntry(IC, (ON[N].Imm shr 44) and 7)^.Depth > 0) and (OPropAcc[ON[N].PC] = nil) and
                (ON[N].Kind = vkNone) and (OOnceCallee[ON[N].PC] >= 0) and OOnceBitAt(ON[N].PC, LE, OnceM) then
        begin
          { an inlined call's callee from a prototype, in a loop that stores nothing: read on the loop's first pass
            (its holders checked), from the guard's cell after it }
          OPropReceiver(N, True);
          OCalleeOnceBegin(N, LE, OnceM, LU);
          if OHoldChk[ON[N].PC] then OHolderLoad(@IC^.Poly0)
          else OPropHolder(N, OICEntry(IC, (ON[N].Imm shr 44) and 7));
          OPropSlotLoad(N, OICEntry(IC, (ON[N].Imm shr 44) and 7));
          OCalleeOnceEnd(N, LE, OnceM, LU, -1);
        end
        else
        begin
          OPropReceiver(N, True);
          if OHoldChk[ON[N].PC] then OHolderLoad(@IC^.Poly0)
          else if (OICEntry(IC, (ON[N].Imm shr 44) and 7)^.Depth > 0) and OOnceBit(N, LE, OnceM) then
          begin
            { in a quiet loop: the holders checked on the loop's first pass, only loaded after it }
            TestBMI(jSP, LE, OnceM);
            LU := JccFwd(ccE);
            OHolderLoad(OICEntry(IC, (ON[N].Imm shr 44) and 7));
            LH := JmpFwd;
            PatchHere(LU);
            OPropHolder(N, OICEntry(IC, (ON[N].Imm shr 44) and 7));
            OOrBMI(jSP, LE, OnceM);
            PatchHere(LH);
          end
          else OPropHolder(N, OICEntry(IC, (ON[N].Imm shr 44) and 7));
          OPropSlotLoad(N, OICEntry(IC, (ON[N].Imm shr 44) and 7));
        end;
        if ON[N].Kind = vkNone then
        begin
          MovMR(jBX, ON[N].Y * 8, jAX);
          OSetRax(ON[N].Y);
        end
        else
        begin
          { the value unboxed as the speculated kind (onUnbox's checks and feedback) }
          TagOf(jDX, jAX);
          AluRI(7, jDX, TAG_INT_HI, False);
          if ON[N].Kind = vkInt then
          begin
            L := JccFwd(ccE);
            MovRI(jCX, DOUBLE_LIMIT);
            AluRR($39, jAX, jCX, True);
            OJccGuardFb(ccB, N, ofbUnboxDbl);
            OJccGuardFb(-1, N, ofbUnboxNo);
            PatchHere(L);
            OStoreG(N, jAX);
          end
          else
          begin
            L := JccFwd(ccNE);
            Cvt32ToX(0, jAX);
            CC := JmpFwd;
            PatchHere(L);
            MovRI(jCX, DOUBLE_LIMIT);
            AluRR($39, jAX, jCX, True);
            OJccGuardFb(ccAE, N, ofbUnboxNo);
            MovqXR(0, jAX);
            PatchHere(CC);
            OStoreX(N, 0);
          end;
        end;
      end;
    onPropSet:
      if ((ON[N].Imm and (PROP_KNOWN or PROP_YOUNG)) = (PROP_KNOWN or PROP_YOUNG)) and
         (((ON[N].Imm and PROP_ICCHK) = 0) or OAddByEpoch(ON[N].PC)) then
      begin
        { a store into a young object of a known shape: nothing to check but the prototype epoch, no barrier. The
          object in R (rdx under a boxed value in rax, else rax; the register an earlier such store left it in),
          a constant value straight }
        VK := OPropSetConst(N, D);
        if (ON[N].Y >= 0) and not VK then OBox(ON[N].Y);
        if (OUntagReg = ON[N].Reg) and JitStillAt(OUntagAt) then R := OUntagR   { (no boxing code since) }
        else
        begin
          if (ON[N].Y >= 0) and not VK then R := jDX else R := jAX;
          if R = jAX then OLdTag(ON[N].Reg) else MovRM(R, jBX, ON[N].Reg * 8);
          AluRR($31, R, jR13, True);
        end;
        if (ON[N].Imm and PROP_ICCHK) <> 0 then OEpochCheck(N);
        if ((ON[N].Imm and PROP_ADD) <> 0) and not OAddDefers(N) then
        begin
          MovRI(jCX, JitPin(OPropNew[ON[N].PC]));
          MovMR(R, PtrInt(@PObj(nil)^.Shape), jCX);
        end;
        if VK then
        begin
          MovRI(jCX, QWord(D));
          MovMR(R, PtrInt(@PObj(nil)^.Slots) + Integer(ON[N].Imm and $FFFFFFFF) * 8, jCX);
        end
        else if ON[N].Y >= 0 then
          MovMR(R, PtrInt(@PObj(nil)^.Slots) + Integer(ON[N].Imm and $FFFFFFFF) * 8, jAX)
        else
        begin
          MovRM(jCX, jBX, (-1 - ON[N].Y) * 8);
          MovMR(R, PtrInt(@PObj(nil)^.Slots) + Integer(ON[N].Imm and $FFFFFFFF) * 8, jCX);
        end;
        OUntagReg := ON[N].Reg; OUntagR := R; OUntagAt := JitLen;
      end
      else
      begin
        { a constant value: into rcx where it is stored }
        VK := OPropSetConst(N, D);
        if (ON[N].Y >= 0) and not VK then
        begin
          OBox(ON[N].Y);
          MovMR(jSP, OScratch, jAX);
        end;
        { an add an okPlain receiver alone may take (OPropAddsOkPlain) that must also check extensibility checks both
          in one test (TestPlainExtensible); a receiver of a known shape already untagged in rax needs nothing }
        Plain := OPropAddsOkPlain(OOpOf(OIns(ON[N].PC)), ON[N].PC);
        if ((ON[N].Imm and PROP_KNOWN) = 0) or (OUntagReg <> ON[N].Reg) or not JitStillAt(OUntagAt) or (OUntagR <> jAX) then
          OPropReceiver(N, Plain and ((ON[N].Imm and PROP_EXT) = 0));
        if (ON[N].Imm and PROP_EXT) <> 0 then
        begin
          if Plain then TestPlainExtensible(jAX) else TestBMI(jAX, PtrInt(@PObj(nil)^.OFlags), 8);
          OJccGuardFb(ccNE, N, ofbProp);
        end;
        if ((ON[N].Imm and PROP_ICCHK) <> 0) and OAddByEpoch(ON[N].PC) then
        begin
          { no prototype changed since the IC cached the transition at the compile's epoch (Goccia.Core's
            ProtoChanged bumps it before it forgets add transitions; a class field's define reads no prototype, and
            its transition's shapes retire only with an object's): one check for a run of adds }
          OEpochCheck(N);
        end
        else if (ON[N].Imm and PROP_ICCHK) <> 0 then
        begin
          { the store's IC still adds the property this way (Goccia.Core's ProtoChanged forgets add transitions) }
          MovRI(jCX, QWord(PtrUInt(@OPropIC[ON[N].PC]^.NewShape)));
          MovRM(jCX, jCX, 0);
          MovRI(jDX, JitPin(OPropNew[ON[N].PC]));
          AluRR($39, jCX, jDX, True);
          OJccGuardFb(ccNE, N, ofbProp);
        end;
        if ((ON[N].Imm and (PROP_YOUNG or PROP_INL)) = 0) and ((ON[N].Imm and PROP_ADD) <> 0) then OPropInline(N);
        { (a run of adds to a young object with no check between them: only the last one's shape, which holds the
          others' properties) }
        if ((ON[N].Imm and PROP_ADD) <> 0) and not OAddDefers(N) then
        begin
          MovRI(jCX, JitPin(OPropNew[ON[N].PC]));
          MovMR(jAX, PtrInt(@PObj(nil)^.Shape), jCX);
        end;
        if VK then MovRI(jCX, QWord(D))
        else if ON[N].Y >= 0 then MovRM(jCX, jSP, OScratch) else MovRM(jCX, jBX, (-1 - ON[N].Y) * 8);
        if ((ON[N].Imm and (PROP_YOUNG or PROP_INL)) = 0) and ((ON[N].Imm and PROP_ADD) = 0) then
        begin
          { an own store: an inline slot, or past the inline capacity the overflow store's (a cold fragment) }
          MovzxWRM(jDX, jAX, PtrInt(@PObj(nil)^.InlineCap));
          AluRI(7, jDX, Integer(ON[N].Imm and $FFFFFFFF), False);
          L := JccFwd(ccBE);
          MovMR(jAX, PtrInt(@PObj(nil)^.Slots) + Integer(ON[N].Imm and $FFFFFFFF) * 8, jCX);
          OAddCold(2, L, Integer(ON[N].Imm and $FFFFFFFF));
        end
        else MovMR(jAX, PtrInt(@PObj(nil)^.Slots) + Integer(ON[N].Imm and $FFFFFFFF) * 8, jCX);
        if (ON[N].Y < 0) and ((ON[N].Imm and PROP_YOUNG) = 0) then
        begin
          MovRR(jDX, jAX);
          MovRR(jAX, jCX);
          OBarrier;
        end;
        if (ON[N].Imm and PROP_YOUNG) <> 0 then begin OUntagReg := ON[N].Reg; OUntagR := jAX; OUntagAt := JitLen; end;
      end;
    onNewObj:
      begin
        { a bump of the nursery's top (full: the exit, whose baseline code collects), then the object's
          header and fields as Goccia.Core's NewObject writes them }
        L := 64 + Integer(ON[N].Imm) * 8;
        MovRVar(jAX, JitVarNurseryTop);
        LeaRM(jCX, jAX, L);
        MovRVar(jDX, JitVarNurseryLimit);
        AluRR($39, jCX, jDX, True);
        OJccGuardFb(ccA, N, OFB_EXIT);
        MovVarR(JitVarNurseryTop, jCX);
        MovRI(jDX, QWord(Cardinal(L)) or (QWord(ckObject) shl 32));
        MovMR(jAX, 0, jDX);
        MovRI(jDX, JitPin(OPropShape[ON[N].PC]));
        MovMR(jAX, PtrInt(@PObj(nil)^.Shape), jDX);
        AluRR($31, jDX, jDX, False);
        MovMR(jAX, PtrInt(@PObj(nil)^.Elements), jDX);
        MovMR(jAX, PtrInt(@PObj(nil)^.Overflow), jDX);
        MovMR(jAX, PtrInt(@PObj(nil)^.Native), jDX);
        MovRI(jDX, QWord(Cardinal(ON[N].Imm)) or (QWord(okPlain) shl 16));
        MovMR(jAX, PtrInt(@PObj(nil)^.InlineCap), jDX);
        MovRI(jDX, VUndefined);
        MovMR(jAX, PtrInt(@PObj(nil)^.Aux1), jDX);
        MovMR(jAX, PtrInt(@PObj(nil)^.Aux2), jDX);
        for L := 0 to Integer(ON[N].Imm) - 1 do MovMR(jAX, PtrInt(@PObj(nil)^.Slots) + L * 8, jDX);
        AluRR($31, jAX, jR13, True);
        MovMR(jBX, ON[N].Reg * 8, jAX);
        OSetRax(ON[N].Reg);
      end;
    onEntryHolder: OPropHolder(N, OHoldE[Integer(ON[N].Imm and $FFFFFFFF)], ofbElem);
    onFactCheck:
      begin
        L := Integer(ON[N].Imm and $FFFFFFFF);
        OLdTag(OFChk[L].R);
        AluRR($31, jAX, jR13, True);
        OTestTagMask;
        OJccGuardFb(ccNE, N, ofbElem);
        CmpBMI(jAX, 4, ckObject);
        OJccGuardFb(ccNE, N, ofbElem);
        MovRI(jCX, JitPin(OFChk[L].Shape));
        CmpRM(jCX, jAX, PtrInt(@PObj(nil)^.Shape));
        OJccGuardFb(ccNE, N, ofbElem);
        if OFChk[L].Kind <> 255 then
        begin
          CmpBMI(jAX, PtrInt(@PObj(nil)^.OKind), OFChk[L].Kind);
          OJccGuardFb(ccNE, N, ofbElem);
        end;
        if OFChk[L].Cap > 0 then
        begin
          MovzxWRM(jCX, jAX, PtrInt(@PObj(nil)^.InlineCap));
          AluRI(7, jCX, OFChk[L].Cap, False);
          OJccGuardFb(ccB, N, ofbElem);
        end;
      end;
    onEntryShape:
      begin
        R := Integer(ON[N].Imm and $FFFFFFFF);
        OLdTag(R);
        AluRR($31, jAX, jR13, True);
        OTestTagMask;
        OJccGuardFb(ccNE, N, ofbElem);
        CmpBMI(jAX, 4, ckObject);
        OJccGuardFb(ccNE, N, ofbElem);
        MovRI(jCX, JitPin(OShapeChk[R]));
        CmpRM(jCX, jAX, PtrInt(@PObj(nil)^.Shape));
        OJccGuardFb(ccNE, N, ofbElem);
        CmpBMI(jAX, PtrInt(@PObj(nil)^.OKind), OShapeChkKind[R]);
        OJccGuardFb(ccNE, N, ofbElem);
        MovzxWRM(jCX, jAX, PtrInt(@PObj(nil)^.InlineCap));
        AluRI(7, jCX, OShapeChkCap[R], False);
        OJccGuardFb(ccB, N, ofbElem);
      end;
    onElemRecv:
      begin
        OLdTag(Integer(ON[N].Imm));
        AluRR($31, jAX, jR13, True);
        OTestTagMask;
        OJccGuard(ccNE, N);
        CmpBMI(jAX, 4, ckObject);
        OJccGuard(ccNE, N);
        if (ON[N].Imm shr 32) <> 0 then
        begin
          { a typed array of the kind every access on it speculates }
          CmpBMI(jAX, PtrInt(@PObj(nil)^.OKind), okTypedArray);
          OJccGuard(ccNE, N);
          MovzxBRM(jDX, jAX, PtrInt(@PObj(nil)^.OFlags));
          ShiftRI(5, jDX, 4, False);
          AluRI(7, jDX, Integer(ON[N].Imm shr 32) - 1, False);
          OJccGuard(ccNE, N);
          R := Integer(ON[N].Imm and $FFFFFFFF);
          if (R < Length(OTASlot)) and (OTASlot[R] >= 0) then
          begin
            { its length and elements' address for the region's accesses; a buffer whose bytes are not to be
              used directly, or a length-tracking view, gets length 0: every access then leaves the region }
            S := OTASlot[R] * 8;
            Mov32RM(jDX, jAX, PtrInt(@PObj(nil)^.Aux2));
            MovRM(jCX, jAX, PtrInt(@PObj(nil)^.Aux1));
            AluRR($31, jCX, jR13, True);
            if OElemTAW[R] then TestBMI(jCX, PtrInt(@PObj(nil)^.OFlags), bfNoCellWrite)
            else TestBMI(jCX, PtrInt(@PObj(nil)^.OFlags), bfNoCellRead);
            L := JccFwd(ccNE);
            AluRR($85, jDX, jDX, False);
            L2 := JccFwd(ccS);
            MovRM(jCX, jCX, PtrInt(@PObj(nil)^.Aux1));
            AluRR($31, jCX, jR13, True);
            Mov32RM(jAX, jAX, PtrInt(@PObj(nil)^.Pad));
            AluRR($01, jCX, jAX, True);
            MovMR(jSP, S + 8, jCX);
            L3 := JmpFwd;
            PatchHere(L); PatchHere(L2);
            AluRR($31, jDX, jDX, False);
            PatchHere(L3);
            MovMR(jSP, S, jDX);
          end;
        end;
      end;
    onLoopOnce:
      begin
        AluRR($31, jAX, jAX, False);
        MovMR(jSP, OLoopOnce[Integer(ON[N].Imm)].Slot * 8, jAX);
      end;
    onTACache:
      begin
        { OLTC[Imm]'s view: an object, a typed array of its kind whose buffer's bytes can be used directly and whose
          length is fixed (else length 0: every access in the loop leaves the region) }
        C := Integer(ON[N].Imm);
        if OLTC[C].Slot < 0 then Exit;
        S := OLTC[C].Slot * 8;
        OLdTag(OLTC[C].R);
        AluRR($31, jAX, jR13, True);
        OTestTagMask;
        L := JccFwd(ccNE);
        CmpBMI(jAX, 4, ckObject);
        L2 := JccFwd(ccNE);
        CmpBMI(jAX, PtrInt(@PObj(nil)^.OKind), okTypedArray);
        L3 := JccFwd(ccNE);
        MovzxBRM(jDX, jAX, PtrInt(@PObj(nil)^.OFlags));
        ShiftRI(5, jDX, 4, False);
        AluRI(7, jDX, OLTC[C].Kind, False);
        L4 := JccFwd(ccNE);
        Mov32RM(jDX, jAX, PtrInt(@PObj(nil)^.Aux2));
        MovRM(jCX, jAX, PtrInt(@PObj(nil)^.Aux1));
        AluRR($31, jCX, jR13, True);
        if OLTC[C].W then TestBMI(jCX, PtrInt(@PObj(nil)^.OFlags), bfNoCellWrite)
        else TestBMI(jCX, PtrInt(@PObj(nil)^.OFlags), bfNoCellRead);
        L5 := JccFwd(ccNE);
        AluRR($85, jDX, jDX, False);
        L6 := JccFwd(ccS);
        MovRM(jCX, jCX, PtrInt(@PObj(nil)^.Aux1));
        AluRR($31, jCX, jR13, True);
        Mov32RM(jAX, jAX, PtrInt(@PObj(nil)^.Pad));
        AluRR($01, jCX, jAX, True);
        MovMR(jSP, S + 8, jCX);
        L7 := JmpFwd;
        PatchHere(L); PatchHere(L2); PatchHere(L3); PatchHere(L4); PatchHere(L5); PatchHere(L6);
        AluRR($31, jDX, jDX, False);
        PatchHere(L7);
        MovMR(jSP, S, jDX);
      end;
    onVAddChk:
      if OAddByEpoch(ON[N].PC) then OEpochCheck(N)
      else
      begin
        MovRI(jCX, QWord(PtrUInt(@OPropIC[ON[N].PC]^.NewShape)));
        MovRM(jCX, jCX, 0);
        MovRI(jDX, JitPin(OPropNew[ON[N].PC]));
        AluRR($39, jCX, jDX, True);
        OJccGuardFb(ccNE, N, ofbProp);
      end;
    onCheckHole:
      begin
        OLdTag(Integer(ON[N].Imm));
        MovRI(jCX, VHole);
        AluRR($39, jAX, jCX, True);
        OJccGuardFb(ccE, N, ofbProp);
      end;
    onUpvSet:
      begin
        { the value tagged in rcx (OBox uses rcx: first), then the frame's closure's upvalue array (Aux2) and its cell
          in rax; open: into the register it is open on, closed: into its value (as the baseline's opSetUpv), the
          write barrier only for a register's value (a node's boxed number cannot point into the nursery) }
        if ON[N].Y >= 0 then begin OBox(ON[N].Y); MovRR(jCX, jAX); end
        else MovRM(jCX, jBX, (-1 - ON[N].Y) * 8);
        MovRM(jAX, jR12, PtrInt(@PFrame(nil)^.Closure));
        MovRI(jDX, PTR_MASK);
        AluRR($21, jAX, jDX, True);
        MovRM(jAX, jAX, PtrInt(@PObj(nil)^.Aux2));
        AluRR($21, jAX, jDX, True);
        MovRM(jAX, jAX, PtrInt(@PValueArray(nil)^.Data) + Integer(ON[N].Imm) * 8);
        AluRR($21, jAX, jDX, True);
        MovRM(jDX, jAX, PtrInt(@PUpval(nil)^.StackIndex));
        AluRR($85, jDX, jDX, True);
        L := JccFwd(ccS);
        MovRVar(jAX, JitVarVStack);
        MovMRIdx(jAX, jDX, 0, jCX);
        CC := JmpFwd;
        PatchHere(L);
        MovMR(jAX, PtrInt(@PUpval(nil)^.Value), jCX);
        if ON[N].Y < 0 then
        begin
          MovRR(jDX, jAX);
          MovRR(jAX, jCX);
          OBarrier;
        end;
        PatchHere(CC);
      end;
    onUpvGet:
      begin
        { the closure's upvalue array (Aux2), its cell, then the register it is open on or its value (as the
          baseline's opGetUpv) }
        { (an inlined call's callee in a loop that stores nothing, from a closed cell: from the guard's cell after
          the loop's first pass; an open cell's register can change) }
        Quiet := OCalleeOnceBegin(N, LE, OnceM, LU);
        if ON[N].X >= 0 then OLdTag(ON[N].X) else MovRM(jAX, jR12, PtrInt(@PFrame(nil)^.Closure));
        MovRI(jDX, PTR_MASK);
        AluRR($21, jAX, jDX, True);
        MovRM(jAX, jAX, PtrInt(@PObj(nil)^.Aux2));
        AluRR($21, jAX, jDX, True);
        MovRM(jAX, jAX, PtrInt(@PValueArray(nil)^.Data) + Integer(ON[N].Imm) * 8);
        AluRR($21, jAX, jDX, True);
        MovRM(jCX, jAX, PtrInt(@PUpval(nil)^.StackIndex));
        AluRR($85, jCX, jCX, True);
        L := JccFwd(ccS);
        MovRVar(jDX, JitVarVStack);
        MovRMIdx(jAX, jDX, jCX, 0);
        CC := JmpFwd;
        PatchHere(L);
        MovRM(jAX, jAX, PtrInt(@PUpval(nil)^.Value));
        if Quiet then OCalleeOnceEnd(N, LE, OnceM, LU, CC) else PatchHere(CC);
        MovMR(jBX, ON[N].Y * 8, jAX);
        OSetRax(ON[N].Y);
      end;
    onGlobalGet:
      begin
        { (an inlined call's callee in a loop that stores nothing: from the guard's cell after the loop's first
          pass) }
        Quiet := OCalleeOnceBegin(N, LE, OnceM, LU);
        MovRVar(jAX, JitVarGlobalObj);
        AluRR($31, jAX, jR13, True);
        MovRI(jCX, JitPin(OPropShape[ON[N].PC]));
        CmpRM(jCX, jAX, PtrInt(@PObj(nil)^.Shape));
        OJccGuardFb(ccNE, N, ofbProp);
        D := Integer(ON[N].Imm and $FFFFFFFF);
        if D < Integer(ON[N].Imm shr 32) then MovRM(jAX, jAX, PtrInt(@PObj(nil)^.Slots) + D * 8)
        else
        begin
          MovRM(jAX, jAX, PtrInt(@PObj(nil)^.Overflow));
          MovRM(jAX, jAX, PtrInt(@PValueArray(nil)^.Data) + (D - Integer(ON[N].Imm shr 32)) * 8);
        end;
        if Quiet then OCalleeOnceEnd(N, LE, OnceM, LU, -1);
        MovMR(jBX, ON[N].Y * 8, jAX);
        OSetRax(ON[N].Y);
      end;
    onInlGuard:
      begin
        if OSites[ON[N].Imm].Cell <> nil then
        begin
          { the callee: the closure it was (another one: the template's checks next time); read from its cell once
            its read's once bit is set (OOnceCallee) }
          LU := -1;
          Quiet := OOnceFastFor(N);
          if not Quiet and (OOnceGuardW[ON[N].PC] >= 0) and OOnceBitAt(OOnceGuardW[ON[N].PC], LE, OnceM) then
          begin
            TestBMI(jSP, LE, OnceM);
            LU := JccFwd(ccNE);
          end;
          OLdTag(ON[N].Reg);
          MovRI(jCX, QWord(PtrUInt(OSites[ON[N].Imm].Cell)));
          CmpRM(jAX, jCX, 0);
          OJccGuardFb(ccNE, N, ofbTagCmp);
          if Quiet then
          begin
            { (its read's path for the bit set: here, past the compare) }
            LU := JmpFwd;
            OOnceFastPath;
            PatchHere(LU);
            OSetRax(ON[N].Reg);
          end
          else if LU >= 0 then PatchHere(LU);
        end
        else if not ODispatched(ON[N].PC) then
        begin
          { the callee: a function of the inlined template (as JitCallStub checks one); in a quiet loop that reads it
            from its own closure, once per entry into the loop (OLoopOnceSet: the guard's once bit) }
          OLdTag(ON[N].Reg);
          AluRR($31, jAX, jR13, True);
          LU := -1;
          Quiet := not OSites[ON[N].Imm].IsNew and OOnceBitAt(ON[N].PC, LE, OnceM);
          if Quiet then
          begin
            TestBMI(jSP, LE, OnceM);
            LU := JccFwd(ccNE);
          end;
          OTestTagMask;
          OJccGuardFb(ccNE, N, ofbProp);
          CmpBMI(jAX, 4, ckObject);
          OJccGuardFb(ccNE, N, ofbProp);
          CmpBMI(jAX, PtrInt(@PObj(nil)^.OKind), okFunction);
          OJccGuardFb(ccNE, N, ofbProp);
          { a class constructor (OFlags bit 0) only through new }
          if not OSites[ON[N].Imm].IsNew then
          begin
            TestBMI(jAX, PtrInt(@PObj(nil)^.OFlags), 1);
            OJccGuardFb(ccNE, N, ofbProp);
          end;
          MovRI(jCX, QWord(PtrUInt(OSites[ON[N].Imm].Tc)));
          CmpRM(jCX, jAX, PtrInt(@PObj(nil)^.Native));
          OJccGuardFb(ccNE, N, ofbProp);
          if Quiet then
          begin
            OOrBMI(jSP, LE, OnceM);
            PatchHere(LU);
          end;
        end;
        if OSites[ON[N].Imm].IsNew and (OSites[ON[N].Imm].Cell <> nil) then
        begin
          { the constructor the cell holds (InlineOne): with its shape, its prototype and field initializer are the
            ones it had }
          AluRR($31, jAX, jR13, True);
          MovRI(jCX, JitPin(OSites[ON[N].Imm].Tc^.CtorFnShape));
          CmpRM(jCX, jAX, PtrInt(@PObj(nil)^.Shape));
          OJccGuardFb(ccNE, N, ofbProp);
          if OSites[ON[N].Imm].FiSite >= 0 then
          begin
            if OSites[ON[N].Imm].Tc^.FISlot < OSites[ON[N].Imm].FnCap then
              MovRM(jCX, jAX, PtrInt(@PObj(nil)^.Slots) + OSites[ON[N].Imm].Tc^.FISlot * 8)
            else
            begin
              MovRM(jCX, jAX, PtrInt(@PObj(nil)^.Overflow));
              MovRM(jCX, jCX, PtrInt(@PValueArray(nil)^.Data) +
                (OSites[ON[N].Imm].Tc^.FISlot - OSites[ON[N].Imm].FnCap) * 8);
            end;
            MovMR(jBX, OSites[OSites[ON[N].Imm].FiSite].A * 8, jCX);
          end;
        end
        else if OSites[ON[N].Imm].IsNew then
        begin
          { a constructor: XFastNew's caches hold (its shape, its prototype the new object's shape's) }
          MovRI(jCX, JitPin(OSites[ON[N].Imm].Tc^.CtorFnShape));
          CmpRM(jCX, jAX, PtrInt(@PObj(nil)^.Shape));
          OJccGuardFb(ccNE, N, ofbProp);
          MovzxWRM(jCX, jAX, PtrInt(@PObj(nil)^.InlineCap));
          AluRI(7, jCX, OSites[ON[N].Imm].Tc^.CtorProtoSlot, False);
          OJccGuardFb(ccBE, N, ofbProp);
          MovRM(jCX, jAX, PtrInt(@PObj(nil)^.Slots) + OSites[ON[N].Imm].Tc^.CtorProtoSlot * 8);
          MovRI(jDX, JitPin(OSites[ON[N].Imm].Tc^.CtorRootShape));
          CmpRM(jCX, jDX, PtrInt(@PShape(nil)^.Proto));
          OJccGuardFb(ccNE, N, ofbProp);
          if OSites[ON[N].Imm].FiSite >= 0 then
          begin
            { its field initializer's closure (an inline slot of the constructor's shape) into its register }
            MovzxWRM(jCX, jAX, PtrInt(@PObj(nil)^.InlineCap));
            AluRI(7, jCX, OSites[ON[N].Imm].FnCap, False);
            OJccGuardFb(ccNE, N, ofbProp);
            if OSites[ON[N].Imm].Tc^.FISlot < OSites[ON[N].Imm].FnCap then
              MovRM(jCX, jAX, PtrInt(@PObj(nil)^.Slots) + OSites[ON[N].Imm].Tc^.FISlot * 8)
            else
            begin
              { an overflow slot (the shape says the overflow store holds it) }
              MovRM(jCX, jAX, PtrInt(@PObj(nil)^.Overflow));
              MovRM(jCX, jCX, PtrInt(@PValueArray(nil)^.Data) +
                (OSites[ON[N].Imm].Tc^.FISlot - OSites[ON[N].Imm].FnCap) * 8);
            end;
            MovRR(jAX, jCX);
            AluRR($31, jAX, jR13, True);
            OTestTagMask;
            OJccGuardFb(ccNE, N, ofbProp);
            CmpBMI(jAX, 4, ckObject);
            OJccGuardFb(ccNE, N, ofbProp);
            CmpBMI(jAX, PtrInt(@PObj(nil)^.OKind), okFunction);
            OJccGuardFb(ccNE, N, ofbProp);
            MovRI(jDX, QWord(PtrUInt(OSites[ON[N].Imm].Tc^.FieldInit)));
            CmpRM(jDX, jAX, PtrInt(@PObj(nil)^.Native));
            OJccGuardFb(ccNE, N, ofbProp);
            MovMR(jBX, OSites[OSites[ON[N].Imm].FiSite].A * 8, jCX);
          end;
        end
        { a sloppy callee's this: an object (given none, the callee does not read it: OInlTargetOf) }
        else if not OSites[ON[N].Imm].Tc^.IsStrict and (OSites[ON[N].Imm].Flag = 0) and not ON[N].Dead then
        begin
          MovRM(jAX, jBX, (ON[N].Reg + 1) * 8);
          AluRR($31, jAX, jR13, True);
          OTestTagMask;
          OJccGuardFb(ccNE, N, ofbProp);
          CmpBMI(jAX, 4, ckObject);
          OJccGuardFb(ccNE, N, ofbProp);
        end;
      end;
    onRoom:
      begin
        D := 0;
        for C := 0 to OSiteCount - 1 do
          if (OSites[C].Parent < 0) and (OSiteTop[C] > D) then D := OSiteTop[C];
        Mov32RM(jAX, jR12, PtrInt(@PFrame(nil)^.Base));
        AluRI(7, jAX, Integer(STACK_MAX - D), False);
        OJccGuardFb(ccGE, N, OFB_EXIT);
        Mov32RVar(jAX, JitVarFrameTop);
        AluRI(7, jAX, FRAME_MAX - 4 - OPT_INLINE_DEPTH, False);
        OJccGuardFb(ccGE, N, OFB_EXIT);
      end;
    onMath:
      begin
        { the callee: the native function the feedback named }
        OLdTag(ON[N].Reg);
        AluRR($31, jAX, jR13, True);
        OTestTagMask;
        OJccGuardFb(ccNE, N, ofbProp);
        CmpBMI(jAX, 4, ckObject);
        OJccGuardFb(ccNE, N, ofbProp);
        CmpBMI(jAX, PtrInt(@PObj(nil)^.OKind), okNative);
        OJccGuardFb(ccNE, N, ofbProp);
        MovRI(jCX, QWord(PtrUInt(OptMathFns[ON[N].Imm])));
        CmpRM(jCX, jAX, PtrInt(@PObj(nil)^.Native));
        OJccGuardFb(ccNE, N, ofbProp);
        OLoadX(0, ON[N].X);
        if OMathArgc(ON[N].Imm) = 2 then OLoadX(1, ON[N].Y);
        case ON[N].Imm of
          0: begin JB($F2); JB($0F); JB($51); JB($C0); end;                       { sqrtsd xmm0, xmm0 }
          1: begin JB($66); JB($0F); JB($3A); JB($0B); JB($C0); JB(9); end;       { roundsd xmm0, xmm0, floor }
          2: begin JB($66); JB($0F); JB($3A); JB($0B); JB($C0); JB(10); end;      { roundsd xmm0, xmm0, ceil }
          3:
            begin
              MovRI(jAX, QWord($7FFFFFFFFFFFFFFF));
              MovqXR(1, jAX);
              JB($66); JB($0F); JB($54); JB($C1);                                 { andpd xmm0, xmm1 }
            end;
          5, 6:
            begin
              { Math.max / Math.min of xmm0 and xmm1: either a NaN, their sum (the NaN, as it was boxed); unequal,
                the greater (lesser) one; equal, both bits ANDed (ORed: max(+0, -0) is +0, min -0) }
              OSse($66, $2E, 0, 1);                                               { ucomisd xmm0, xmm1 }
              JB($7A); JB(16);                                                    { jp nan }
              if ON[N].Imm = 5 then begin JB($77); JB(18); JB($72); JB(6); end    { ja done; jb other }
              else begin JB($72); JB(18); JB($77); JB(6); end;                    { jb done; ja other }
              if ON[N].Imm = 5 then begin JB($66); JB($0F); JB($54); JB($C1); end { andpd xmm0, xmm1 }
              else begin JB($66); JB($0F); JB($56); JB($C1); end;                 { orpd xmm0, xmm1 }
              JB($EB); JB(10);                                                    { jmp done }
              JB($F2); JB($0F); JB($10); JB($C1);                                 { other: movsd xmm0, xmm1 }
              JB($EB); JB(4);                                                     { jmp done }
              JB($F2); JB($0F); JB($58); JB($C1);                                 { nan: addsd xmm0, xmm1 }
            end;
        else begin JB($66); JB($0F); JB($3A); JB($0B); JB($C0); JB(11); end;      { roundsd xmm0, xmm0, trunc }
        end;
        OStoreX(N, 0);
      end;
    onDVF64:
      begin
        { the callee: the built-in the feedback named }
        OLdTag(ON[N].Reg);
        AluRR($31, jAX, jR13, True);
        OTestTagMask;
        OJccGuardFb(ccNE, N, ofbProp);
        CmpBMI(jAX, 4, ckObject);
        OJccGuardFb(ccNE, N, ofbProp);
        CmpBMI(jAX, PtrInt(@PObj(nil)^.OKind), okNative);
        OJccGuardFb(ccNE, N, ofbProp);
        if (ON[N].Imm and 3) = 1 then MovRI(jCX, QWord(PtrUInt(JitDVGetF64Fn)))
        else MovRI(jCX, QWord(PtrUInt(JitDVSetF64Fn)));
        CmpRM(jCX, jAX, PtrInt(@PObj(nil)^.Native));
        OJccGuardFb(ccNE, N, ofbProp);
        { this: a DataView (DVAccessFast's case: a fixed length over a fixed, unshared, mutable buffer of its own
          bytes, the view inside it) }
        MovRM(jAX, jBX, (ON[N].Reg + 1) * 8);
        AluRR($31, jAX, jR13, True);
        OTestTagMask;
        OJccGuardFb(ccNE, N, ofbProp);
        CmpBMI(jAX, 4, ckObject);
        OJccGuardFb(ccNE, N, ofbProp);
        CmpBMI(jAX, PtrInt(@PObj(nil)^.OKind), okDataView);
        OJccGuardFb(ccNE, N, ofbProp);
        ODVLength(N);
        MovMR(jSP, OScratch, jCX);
        Mov32RM(jDX, jAX, PtrInt(@PObj(nil)^.Pad));
        AluRR($01, jDX, jCX, True);
        MovRM(jAX, jAX, PtrInt(@PObj(nil)^.Aux1));
        AluRR($31, jAX, jR13, True);
        TestBMI(jAX, PtrInt(@PObj(nil)^.OFlags), bfShared or bfResizable or bfDetached or bfImmutable or bfExternal);
        OJccGuardFb(ccNE, N, ofbProp);
        ODVBufLen(N);
        { the index (rdx): its eight bytes inside the view }
        MovRM(jCX, jSP, OScratch);
        OLoadG(jDX, ON[N].X);
        AluRR($85, jDX, jDX, False);
        OJccGuardFb(ccS, N, ofbProp);
        AluRI(5, jCX, 8, True);
        OJccGuardFb(ccS, N, ofbProp);
        AluRR($39, jDX, jCX, True);
        OJccGuardFb(ccA, N, ofbProp);
        { littleEndian: true, false or undefined (rcx), else the call's }
        MovRM(jCX, jBX, (ON[N].Imm shr 8) * 8);
        MovRI(jAX, VFalse);
        AluRR($39, jCX, jAX, True);
        L := JccFwd(ccE);
        MovRI(jAX, VUndefined);
        AluRR($39, jCX, jAX, True);
        CC := JccFwd(ccE);
        MovRI(jAX, VTrue);
        AluRR($39, jCX, jAX, True);
        OJccGuardFb(ccNE, N, ofbProp);
        PatchHere(L); PatchHere(CC);
        { the element's address less the bytes' header (rdx): the buffer's bytes + the view's offset + the index }
        MovRM(jAX, jBX, (ON[N].Reg + 1) * 8);
        AluRR($31, jAX, jR13, True);
        Mov32RM(jCX, jAX, PtrInt(@PObj(nil)^.Pad));
        AluRR($01, jDX, jCX, True);
        MovRM(jAX, jAX, PtrInt(@PObj(nil)^.Aux1));
        AluRR($31, jAX, jR13, True);
        MovRM(jAX, jAX, PtrInt(@PObj(nil)^.Aux1));
        AluRR($31, jAX, jR13, True);
        AluRR($01, jDX, jAX, True);
        { littleEndian true: the bytes as they are; else swapped }
        if (ON[N].Imm and 3) = 2 then OLoadX(0, ON[N].Y);
        MovRM(jCX, jBX, (ON[N].Imm shr 8) * 8);
        MovRI(jAX, VTrue);
        AluRR($39, jCX, jAX, True);
        if (ON[N].Imm and 3) = 2 then
        begin
          MovqRX(jAX, 0);
          L := JccFwd(ccE);
          JB($48); JB($0F); JB($C8);                                   { bswap rax }
          PatchHere(L);
          MovMR(jDX, PtrInt(@PBytes(nil)^.Data), jAX);
          MovRI(jAX, VUndefined);
          MovMR(jBX, ON[N].Reg * 8, jAX);
        end
        else
        begin
          MovRM(jAX, jDX, PtrInt(@PBytes(nil)^.Data));
          L := JccFwd(ccE);
          JB($48); JB($0F); JB($C8);                                   { bswap rax }
          PatchHere(L);
          { a NaN the canonical one }
          MovqXR(0, jAX);
          OSse($66, $2E, 0, 0);                                        { ucomisd xmm0, xmm0 }
          L := JccFwd(ccP xor 1);                                      { jnp }
          MovRI(jAX, CANON_NAN);
          MovqXR(0, jAX);
          PatchHere(L);
          OStoreX(N, 0);
        end;
      end;
    onLength:
      begin
        OLdTag(ON[N].Reg);
        AluRR($31, jAX, jR13, True);
        OTestTagMask;
        OJccGuardFb(ccNE, N, ofbProp);
        if ON[N].Imm = LEN_STR then
        begin
          CmpBMI(jAX, 4, ckString);
          OJccGuardFb(ccNE, N, ofbProp);
          Mov32RM(jAX, jAX, PtrInt(@PStr(nil)^.Len));
        end
        else
        begin
          CmpBMI(jAX, 4, ckObject);
          OJccGuardFb(ccNE, N, ofbProp);
          CmpBMI(jAX, PtrInt(@PObj(nil)^.OKind), okArray);
          OJccGuardFb(ccNE, N, ofbProp);
          TestBMI(jAX, PtrInt(@PObj(nil)^.OFlags), ofBigLen);
          OJccGuardFb(ccNE, N, ofbProp);
          MovRM(jAX, jAX, PtrInt(@PObj(nil)^.Elements));
          Mov32RM(jAX, jAX, PtrInt(@PValueArray(nil)^.Len));
        end;
        OStoreG(N, jAX);
      end;
    onArrGet:
      begin
        OElemReceiver(N);
        MovRM(jDX, jAX, PtrInt(@PObj(nil)^.Elements));
        AluRR($85, jDX, jDX, True);
        OJccGuardFb(ccE, N, ofbElem);
        OLoadG(jCX, ON[N].X);
        Cmp32RM(jCX, jDX, PtrInt(@PValueArray(nil)^.Len));
        OJccGuardFb(ccAE, N, ofbElem);
        JRex(False, jCX, 0, jCX); JB($8B); JModRR(jCX, jCX);
        MovRMIdx(jAX, jDX, jCX, PtrInt(@PValueArray(nil)^.Data));
        MovRI(jDX, VHole);
        AluRR($39, jAX, jDX, True);
        LH := JccFwd(ccNE);
        { a hole of an array whose prototypes are this realm's Array.prototype and Object.prototype, none with an
          index key or an element: undefined (ElemMissUndefined's answer) without the call (rcx still the index) }
        MovRM(jAX, jBX, ON[N].Reg * 8);
        AluRR($31, jAX, jR13, True);
        CmpBMI(jAX, PtrInt(@PObj(nil)^.OKind), okArray);
        LS[0] := JccFwd(ccNE);
        MovRM(jAX, jAX, PtrInt(@PObj(nil)^.Shape));
        CmpBMI(jAX, PtrInt(@PShape(nil)^.HasIndexKeys), 0);
        LS[1] := JccFwd(ccNE);
        MovRM(jAX, jAX, PtrInt(@PShape(nil)^.Proto));
        OCmpRVar(jAX, JitVarArrayProto);
        LS[2] := JccFwd(ccNE);
        for KH := 0 to 1 do
        begin
          AluRR($31, jAX, jR13, True);
          MovRM(jDX, jAX, PtrInt(@PObj(nil)^.Elements));
          AluRR($85, jDX, jDX, True);
          LE := JccFwd(ccE);
          Mov32RM(jDX, jDX, PtrInt(@PValueArray(nil)^.Len));
          AluRR($85, jDX, jDX, False);
          LS[3 + KH * 3] := JccFwd(ccNE);
          PatchHere(LE);
          MovRM(jAX, jAX, PtrInt(@PObj(nil)^.Shape));
          CmpBMI(jAX, PtrInt(@PShape(nil)^.HasIndexKeys), 0);
          LS[4 + KH * 3] := JccFwd(ccNE);
          MovRM(jAX, jAX, PtrInt(@PShape(nil)^.Proto));
          if KH = 0 then OCmpRVar(jAX, JitVarObjectProto)
          else begin MovRI(jDX, VNull); AluRR($39, jAX, jDX, True); end;
          LS[5 + KH * 3] := JccFwd(ccNE);
        end;
        MovRI(jAX, VUndefined);
        LU := JmpFwd;
        for KH := 0 to 8 do PatchHere(LS[KH]);
        { else OptHoleRead's undefined when no index-keyed property on the way can answer it, else the exit
          (rsi, rdi, r8 - r11 and xmm2 - xmm15 kept as OBarrier keeps them; rcx still the index) }
        JB($56); JB($57); JB($41); JB($50); JB($41); JB($51); JB($41); JB($52); JB($41); JB($53);
        AluRI(5, jSP, 112, True);
        for KH := 0 to 13 do OSseM($F2, $11, 2 + KH, jSP, KH * 8);
        MovRM(jDI, jBX, ON[N].Reg * 8);
        AluRR($31, jDI, jR13, True);
        JRex(False, jSI, 0, jCX); JB($8B); JModRR(jSI, jCX);   { mov esi, ecx }
        CallAbs(@OptHoleRead);
        for KH := 0 to 13 do OSseM($F2, $10, 2 + KH, jSP, KH * 8);
        AluRI(0, jSP, 112, True);
        JB($41); JB($5B); JB($41); JB($5A); JB($41); JB($59); JB($41); JB($58); JB($5F); JB($5E);
        MovRI(jDX, VHole);
        AluRR($39, jAX, jDX, True);
        OJccGuardFb(ccE, N, ofbElem);
        PatchHere(LH);
        PatchHere(LU);
        MovMR(jBX, ON[N].Y * 8, jAX);
        OSetRax(ON[N].Y);
      end;
    onArrSet:
      begin
        { the value boxed first (OBox uses rcx), parked in the scratch slot }
        if ON[N].Y >= 0 then
        begin
          OBox(ON[N].Y);
          MovMR(jSP, OScratch, jAX);
        end;
        OElemReceiver(N);
        MovRM(jDX, jAX, PtrInt(@PObj(nil)^.Elements));
        AluRR($85, jDX, jDX, True);
        OJccGuardFb(ccE, N, ofbElem);
        TestBMI(jAX, PtrInt(@PObj(nil)^.OFlags), 64);
        OJccGuardFb(ccNE, N, ofbElem);
        OLoadG(jCX, ON[N].X);
        Cmp32RM(jCX, jDX, PtrInt(@PValueArray(nil)^.Len));
        OJccGuardFb(ccAE, N, ofbElem);
        JRex(False, jCX, 0, jCX); JB($8B); JModRR(jCX, jCX);
        { rcx the cell's address }
        SibOp(0, True, [$8D], jCX, jDX, jCX, 3, PtrInt(@PValueArray(nil)^.Data));   { lea rcx, [rdx + rcx * 8 + Data] }
        MovRI(jAX, VHole);
        CmpRM(jAX, jCX, 0);
        LH := JccFwd(ccE);
        if ON[N].Y >= 0 then MovRM(jAX, jSP, OScratch) else MovRM(jAX, jBX, (-1 - ON[N].Y) * 8);
        MovMR(jCX, 0, jAX);
        { a register's value may point into the nursery (a node's boxed number cannot) }
        if ON[N].Y < 0 then OBarrier;
        { a hole: a cold fragment (OHoleStoreCold), which comes back here }
        OAddCold(3, LH, N);
      end;
    onUnbox:
      begin
        OLdTag(Integer(ON[N].Imm));
        TagOf(jDX, jAX);
        AluRI(7, jDX, TAG_INT_HI, False);
        if ON[N].Kind = vkInt then
        begin
          L := JccFwd(ccE);
          { not an int: a double asks for doubles next time, anything else for no speculation }
          MovRI(jCX, DOUBLE_LIMIT);
          AluRR($39, jAX, jCX, True);
          OJccGuardFb(ccB, N, ofbUnboxDbl);
          OJccGuardFb(-1, N, ofbUnboxNo);
          PatchHere(L);
          OStoreG(N, jAX);
        end
        else
        begin
          L := JccFwd(ccNE);
          Cvt32ToX(0, jAX);
          CC := JmpFwd;
          PatchHere(L);
          MovRI(jCX, DOUBLE_LIMIT);
          AluRR($39, jAX, jCX, True);
          OJccGuardFb(ccAE, N, ofbUnboxNo);
          MovqXR(0, jAX);
          PatchHere(CC);
          OStoreX(N, 0);
        end;
      end;
    onEmbed:
      begin
        for L := ON[N].X to ON[N].X + ON[N].Y - 1 do
        begin
          OBox(OFS[L].Node);
          MovMR(jBX, OFS[L].Reg * 8, jAX);
        end;
        { a polymorphic call's generic call (none of its dispatch's targets): counted; past OPT_MISS_LIMIT the
          regions go (as a deopt with new feedback does) and the next compile inlines the callee the frame holds
          then, a few times per template at most (a call that sees many callees keeps its generic call) }
        if (OVRole[ON[N].PC] = 5) and (OOpOf(OIns(ON[N].PC)) = opCall) then
        begin
          MovRI(jCX, QWord(PtrUInt(@OInfo^.Misses)));
          JB($83); JMem(0, jCX, 0); JB(1);                          { add dword [rcx], 1 }
          JB($81); JMem(7, jCX, 0); JD(OPT_MISS_LIMIT);             { cmp dword [rcx], LIMIT }
          L := JccFwd(ccB);
          Mov32MI(jCX, 0, 0);
          JB($83); JMem(7, jCX, 4); JB(OPT_MAX_RESPECS);            { cmp dword [rcx + 4], MAX }
          L2 := JccFwd(ccAE);
          JB($83); JMem(0, jCX, 4); JB(1);                          { add dword [rcx + 4], 1 }
          MovRI(jCX, QWord(PtrUInt(@OInfo^.Deopts)));
          JB($81); JMem(0, jCX, 0); JD(OPT_MAX_DEOPTS + 1);         { add dword [rcx], OPT_MAX_DEOPTS + 1 }
          MovRI(jCX, QWord(PtrUInt(@OInfo^.FbDrop)));
          Mov32MI(jCX, 0, 1);
          PatchHere(L2);
          PatchHere(L);
        end;
        { in an inlined callee: the frame's inline descriptor its frames' (what it calls sees them, InlinedFrame) }
        { (one that calls nothing, OEmbedQuiet: no descriptor, StackTop as it was) }
        Quiet := OEmbedQuiet(OOpOf(OIns(ON[N].PC)));
        if (OVFrame[ON[N].PC] >= 0) and not Quiet then
        begin
          MovRI(jAX, QWord(PtrUInt(OInlDesc(OVFrame[ON[N].PC]))));
          MovMR(jR12, PtrInt(@PFrame(nil)^.Inl), jAX);
        end;
        { a for-of step of the region's own code over a generator: the template the frame's iterator has now and
          its yield, for an inline copy of that generator's step (JitInlineGenStep) }
        JitIterGen := nil;
        if (OOpOf(OIns(ON[N].PC)) = opIterNext) and (OVRole[ON[N].PC] = 0) and (OSpecFr <> nil) then
        begin
          V := VStack[OSpecFr^.Base + OB_(OIns(ON[N].PC))];
          if IsObject(V) and (ObjOf(V)^.OKind = okGenerator) and IsObject(ObjOf(V)^.Aux1) and
             (ObjOf(ObjOf(V)^.Aux1)^.OKind = okFunction) then
          begin
            JitIterGen := PFuncTemplate(ObjOf(ObjOf(V)^.Aux1)^.Native);
            JitIterY := Integer(ObjOf(V)^.Pad) - 1;
          end;
        end;
        { (its once bit, OLoopOnceSet's, and its loop's slot, which its stub's step clears) }
        JitIterOnceD := -1;
        JitIterClearD := -1;
        JitIterQuiet := False;
        if (OOpOf(OIns(ON[N].PC)) = opIterNext) and OOnceBitAt(ON[N].PC, LE, OnceM) then
        begin
          JitIterOnceD := LE;
          JitIterOnceM := OnceM;
          if (OOnceClr[ON[N].PC] >= 0) and (OLoopOnce[OOnceClr[ON[N].PC]].Slot >= 0) then
          begin
            JitIterClearD := OLoopOnce[OOnceClr[ON[N].PC]].Slot * 8;
            JitIterQuiet := OLoopOnce[OOnceClr[ON[N].PC]].Quiet;
          end;
        end
        { another embed that can run code in a loop with once bits: those bits cleared first }
        else if (OOnceClr[ON[N].PC] >= 0) and (OLoopOnce[OOnceClr[ON[N].PC]].Slot >= 0) then
          Mov64MI(jSP, OLoopOnce[OOnceClr[ON[N].PC]].Slot * 8, 0);
        JitInstr(OT, ON[N].PC, OIns(ON[N].PC));
        JitIterGen := nil;
        JitIterOnceD := -1;
        JitIterClearD := -1;
        JitIterQuiet := False;
        { the continuation: where its slow blocks come back to (JmpPC to the next instruction), the descriptor
          cleared }
        JitNative[ON[N].PC + 1] := JitLen;
        if (OVFrame[ON[N].PC] >= 0) and not Quiet then Mov64MI(jR12, PtrInt(@PFrame(nil)^.Inl), 0);
        { a call it made returned StackTop to the frame's: the inlined callees' registers covered again }
        if not Quiet then ORaiseTop;
      end;
    onLoadKTag:
      begin
        if ON[N].Dead then Exit;
        MovRI(jAX, QWord(ON[N].Imm));
        MovRM(jAX, jAX, 0);
        MovMR(jBX, ON[N].X * 8, jAX);
        OSetRax(ON[N].X);
      end;
    onCopyTag:
      begin
        OLdTag(ON[N].X);
        MovMR(jBX, ON[N].Y * 8, jAX);
        OSetRax(ON[N].Y);
      end;
  end;
end;

{ ---- the moves into a successor's phis: a parallel move (a cycle broken by parking the blocked destination's value
  in rax or xmm0) ---- }

{ a location's key: a GPR its number, an XMM register 50 + its number, a spill slot 100 + its index }
function OKey(Loc, Kind: Integer): Integer; inline;
begin
  if Loc >= 100 then Result := Loc else if Kind = vkDbl then Result := 50 + Loc else Result := Loc;
end;

{ a move between keys (of one class) }
procedure OMoveKey(FromK, ToK: Integer; Dbl: Boolean);
begin
  if FromK = ToK then Exit;
  if Dbl then
  begin
    if FromK >= 100 then
    begin
      if ToK >= 100 then begin OSseM($F2, $10, 1, jSP, (FromK - 100) * 8); OSseM($F2, $11, 1, jSP, (ToK - 100) * 8); end
      else OSseM($F2, $10, ToK - 50, jSP, (FromK - 100) * 8);
    end
    else if ToK >= 100 then OSseM($F2, $11, FromK - 50, jSP, (ToK - 100) * 8)
    else OSse($F2, $10, ToK - 50, FromK - 50);
  end
  else
  begin
    if FromK >= 100 then
    begin
      if ToK >= 100 then begin MovRM(jCX, jSP, (FromK - 100) * 8); MovMR(jSP, (ToK - 100) * 8, jCX); end
      else MovRM(ToK, jSP, (FromK - 100) * 8);
    end
    else if ToK >= 100 then MovMR(jSP, (ToK - 100) * 8, FromK)
    else MovRR(ToK, FromK);
  end;
end;

procedure OEdgeMoves(P, S: Integer);
var Src, Dst: array of Integer; Dbl, Done: array of Boolean; NM, K, J, Q, PIdx, Ph, Tmp: Integer;
  Progress, Blocked: Boolean;
begin
  if Length(OB[S].Phis) = 0 then Exit;
  PIdx := -1;
  for K := 0 to High(OB[S].Preds) do if OB[S].Preds[K] = P then begin PIdx := K; Break; end;
  if PIdx < 0 then Exit;
  NM := Length(OB[S].Phis);
  SetLength(Src, NM); SetLength(Dst, NM); SetLength(Dbl, NM); SetLength(Done, NM);
  NM := 0;
  for Ph := 0 to High(OB[S].Phis) do
  begin
    Q := OB[S].Phis[Ph];
    J := OPhiArg[ON[Q].PhiArgs + PIdx];
    if OIsConst(J) then Continue;
    Src[NM] := OKey(ON[J].Loc, ON[J].Kind);
    Dst[NM] := OKey(ON[Q].Loc, ON[Q].Kind);
    Dbl[NM] := ON[Q].Kind = vkDbl;
    Done[NM] := Src[NM] = Dst[NM];
    Inc(NM);
  end;
  repeat
    Progress := False;
    Blocked := False;
    for K := 0 to NM - 1 do
      if not Done[K] then
      begin
        Q := 0;
        for J := 0 to NM - 1 do
          if not Done[J] and (J <> K) and (Src[J] = Dst[K]) then begin Q := 1; Break; end;
        if Q = 0 then
        begin
          OMoveKey(Src[K], Dst[K], Dbl[K]);
          Done[K] := True;
          Progress := True;
        end
        else Blocked := True;
      end;
    if not Progress and Blocked then
    begin
      { a cycle: the first pending move's destination parked in the scratch register, its readers redirected }
      for K := 0 to NM - 1 do
        if not Done[K] then
        begin
          if Dbl[K] then Tmp := 50 else Tmp := jAX;
          OMoveKey(Dst[K], Tmp, Dbl[K]);
          for J := 0 to NM - 1 do
            if not Done[J] and (Src[J] = Dst[K]) then Src[J] := Tmp;
          Break;
        end;
      Progress := True;
    end;
  until not Progress;
  { the constants: their destinations are free now }
  for Ph := 0 to High(OB[S].Phis) do
  begin
    Q := OB[S].Phis[Ph];
    J := OPhiArg[ON[Q].PhiArgs + PIdx];
    if not OIsConst(J) then Continue;
    if ON[Q].Kind = vkDbl then
    begin
      if OInReg(Q) then OConstX(ON[Q].Loc, J) else begin OConstX(0, J); OStoreX(Q, 0); end;
    end
    else if OInReg(Q) then OLoadG(ON[Q].Loc, J)
    else begin OLoadG(jAX, J); MovMR(jSP, OSlot(Q), jAX); end;
  end;
end;

{ ---- boxing (the cold stubs): node V as a TValue in rax (MkNumber's int for an integral double, not -0) ---- }

procedure OBox(V: Integer);
var L1, L2, L3, L4: Integer;
begin
  { a constant: its boxed value }
  if OIsConst(V) and (ON[V].Kind in [vkInt, vkBool]) then
  begin
    if ON[V].Kind = vkInt then MovRI(jAX, TAG_INT or QWord(Cardinal(Int32(ON[V].Imm))))
    else if ON[V].Imm <> 0 then MovRI(jAX, VTrue)
    else MovRI(jAX, VFalse);
    Exit;
  end;
  case ON[V].Kind of
    vkInt:
      begin
        OLoadG(jAX, V);
        MovRI(jCX, TAG_INT);
        AluRR($09, jAX, jCX, True);
      end;
    vkBool:
      begin
        OLoadG(jCX, V);
        MovRI(jAX, VFalse);
        AluRR($85, jCX, jCX, False);
        L1 := JccFwd(ccE);
        MovRI(jAX, VTrue);
        PatchHere(L1);
      end;
  else
    begin
      OLoadX(0, V);
      CvtTX32(jCX, 0);
      Cvt32ToX(1, jCX);
      OSse($66, $2E, 0, 1);
      L1 := JccFwd(ccNE);
      L2 := JccFwd(ccP);
      AluRR($85, jCX, jCX, False);
      L3 := JccFwd(ccNE);
      MovqRX(jAX, 0);
      AluRR($85, jAX, jAX, True);
      L4 := JccFwd(ccS);                       { -0 stays a double }
      PatchHere(L3);
      JRex(False, jAX, 0, jCX); JB($8B); JModRR(jAX, jCX);
      MovRI(jCX, TAG_INT);
      AluRR($09, jAX, jCX, True);
      L3 := JmpFwd;
      { a NaN the canonical one: a typed array element's bytes may be any NaN's, whose bits would be another value's
        tag }
      PatchHere(L2);
      MovRI(jAX, CANON_NAN);
      L2 := JmpFwd;
      PatchHere(L1); PatchHere(L4);
      MovqRX(jAX, 0);
      PatchHere(L2); PatchHere(L3);
    end;
  end;
end;

function XOptInlDeopt(Fr: PFrame; D: POInlDesc; Q: Integer): Integer; forward;

{ GOCCIA_OPTLOG: each exit that records feedback, as it is taken (the template, the virtual and template PCs, the
  feedback bits) }
procedure XOptLogDeopt(T: PFuncTemplate; VPC, PC, Fb: Integer; Had: PByte);
begin
  if T^.Name <> nil then Write(ErrOutput, 'deopt ', UTF8Encode(StrToUnicode(T^.Name))) else Write(ErrOutput, 'deopt ?');
  WriteLn(ErrOutput, ' vpc ', VPC, ' pc ', PC, ' fb ', Fb, ' had ', Had^);
end;

{ the frame state written back, the stack restored, then the baseline code at PC (the interpreter when it has none);
  Feedback the bits recorded for PC (0 none: a planned exit) }
{ what new feedback weighs in deopts (past OPT_MAX_DEOPTS the regions go): all of them for a region of up to
  OPT_FB_NODES nodes, proportionally less for a bigger one, OPT_FB_MIN at least }
function OFbWeight: Integer;
begin
  if ONCount <= OPT_FB_NODES then Result := OPT_MAX_DEOPTS + 1
  else Result := Max(OPT_FB_MIN, ((OPT_MAX_DEOPTS + 1) * OPT_FB_NODES) div ONCount);
end;

const OPT_SEEN = 8;

{ an inlined call's guard failed (another closure, another template): the callee it found, for the call at PC of
  Info's template (a few per call; OInlTargets inlines them behind a test of the template) }
procedure XOptNoteCallee(Info: POptInfo; PC: Integer; V: TValue);
var E: Integer; T: Pointer;
begin
  if not IsObject(V) or (ObjOf(V)^.OKind <> okFunction) then Exit;
  T := ObjOf(V)^.Native;
  for E := 0 to High(Info^.Seen) do
    if (Info^.Seen[E].At = PC) and (Info^.Seen[E].T = T) then Exit;
  if Length(Info^.Seen) >= OPT_SEEN then Exit;
  E := Length(Info^.Seen);
  SetLength(Info^.Seen, E + 1);
  Info^.Seen[E].At := PC;
  Info^.Seen[E].T := T;
end;

{ OLeave's virtual objects (OVirtualize) made: Rec holds their count, then per object its shape, inline capacity,
  register count, registers, field count and fields' slots; Vals the fields' values in that order }
procedure XOptMat(Regs: PValue; Rec: PInt64; Vals: PValue);
var ND, D, NR, NF, K: Integer; O: PObj; V: TValue;
begin
  ND := Rec[0];
  Inc(Rec);
  for D := 1 to ND do
  begin
    O := NewObjectNoGC(PShape(PtrUInt(Rec[0])), Integer(Rec[1]), okPlain);
    V := MkPtr(O);
    NR := Integer(Rec[2]);
    for K := 0 to NR - 1 do Regs[Rec[3 + K]] := V;
    Inc(Rec, 3 + NR);
    NF := Integer(Rec[0]);
    for K := 1 to NF do
    begin
      PValue(@O^.Slots[0])[Rec[K]] := Vals^;
      Inc(Vals);
    end;
    Inc(Rec, 1 + NF);
  end;
end;

{ the virtual objects of frame state FS: their fields' values boxed into the OMatSlot spill slots, then the objects
  made (no collection: the inlined callees' registers are not yet frames') into the registers holding them }
procedure OVMaterialize(FS, FSN: Integer);
var K, L, NV, ND, D, P, NFAt: Integer; Rec: PInt64;
begin
  ND := 0; L := 1;
  for K := FS to FS + FSN - 1 do
    if OFS[K].Reg < 0 then
      if OVRegSlot(OFS[K].Reg) < 0 then
      begin
        Inc(ND);
        Inc(L, 4 + Length(OVDesc[OVRegDesc(OFS[K].Reg)].Regs));
      end
      else Inc(L);
  if ND = 0 then Exit;
  { owned by the template being compiled, as OInlDesc's descriptors are }
  K := Length(OInfo^.Descs);
  SetLength(OInfo^.Descs, K + 1);
  Rec := AllocMem(L * SizeOf(Int64));
  OInfo^.Descs[K] := Rec;
  Rec[0] := ND;
  P := 1; NV := 0; NFAt := -1;
  for K := FS to FS + FSN - 1 do
  begin
    if OFS[K].Reg >= 0 then Continue;
    D := OVRegDesc(OFS[K].Reg);
    if OVRegSlot(OFS[K].Reg) < 0 then
    begin
      Rec[P] := Int64(JitPin(OVDesc[D].Shape));
      Rec[P + 1] := OVDesc[D].Cap;
      Rec[P + 2] := Length(OVDesc[D].Regs);
      Inc(P, 3);
      for L := 0 to High(OVDesc[D].Regs) do begin Rec[P] := OVDesc[D].Regs[L]; Inc(P); end;
      NFAt := P;
      Rec[P] := 0;
      Inc(P);
    end
    else
    begin
      Rec[P] := OVRegSlot(OFS[K].Reg);
      Inc(P);
      Inc(Rec[NFAt]);
      OBox(OFS[K].Node);
      MovMR(jSP, (OMatSlot + NV) * 8, jAX);
      Inc(NV);
    end;
  end;
  MovRR(jDI, jBX);
  MovRI(jSI, QWord(PtrUInt(Rec)));
  LeaRM(jDX, jSP, OMatSlot * 8);
  CallAbs(@XOptMat);
end;

procedure OLeave(FS, FSN, PC, Feedback, EpiAt: Integer);
var K, L1, L2, L3, S, RPC, FP: Integer; Base: PtrUInt;
begin
  { (an exit from an inlined callee's embedded instruction: its descriptor cleared) }
  if (PC >= 0) and (PC <= High(OVFrame)) and (OVFrame[PC] >= 0) then
  begin
    Mov64MI(jR12, PtrInt(@PFrame(nil)^.Inl), 0);
    { the inlined frames' registers whose store was dropped and that are dead here: undefined (XOptInlDeopt's
      StackTop covers them up to the innermost frame's) }
    S := OVFrame[PC];
    L1 := 0;
    for K := OT^.MaxRegs to Min(OSites[S].A + 1 + OSites[S].Tc^.MaxRegs, ORegs) - 1 do
      if OElided[K] and not OLiveAt(PC, K) then
      begin
        if L1 = 0 then MovRI(jAX, VUndefined);
        L1 := 1;
        MovMR(jBX, K * 8, jAX);
      end;
  end;
  for K := FS to FS + FSN - 1 do
    if OFS[K].Reg >= 0 then
    begin
      OBox(OFS[K].Node);
      MovMR(jBX, OFS[K].Reg * 8, jAX);
    end;
  OVMaterialize(FS, FSN);
  { (the instruction whose feedback it is: an entry check's, the property instruction it checked for) }
  if OLeaveFbPC >= 0 then FP := OLeaveFbPC else FP := PC;
  if OptLog and (Feedback <> 0) and (FP >= 0) and (FP < OVLen) then
  begin
    MovRI(jDI, QWord(PtrUInt(OVTpl[FP])));
    MovRI(jSI, Cardinal(FP));
    MovRI(jDX, Cardinal(OVPC[FP]));
    MovRI(jCX, Cardinal(Feedback));
    MovRI(jR8, QWord(PtrUInt(OVFb[FP])));
    CallAbs(@XOptLogDeopt);
  end;
  if OLeaveNoteReg >= 0 then
  begin
    MovRI(jDI, QWord(PtrUInt(OInfo)));
    MovRI(jSI, Cardinal(OLeaveNotePC));
    MovRM(jDX, jBX, OLeaveNoteReg * 8);
    CallAbs(@XOptNoteCallee);
  end;
  if Feedback <> 0 then
  begin
    { new feedback: recorded, and it weighs OFbWeight deopts (a small region compiles again at once; a big one,
      whose compilation costs far more than its deopts, learns several things first). Feedback already recorded
      weighs as much: the region was compiled before it was learned (its speculation reads the same bits), so it
      takes the same exit each time until it goes: when it was learned after this region was compiled (from
      another region, or an earlier exit of this one), the region goes at once }
    MovRI(jAX, QWord(PtrUInt(OVFb[FP])));
    if (OFb(FP) and Feedback) = 0 then
    begin
      JB($F6); JB($00); JB(Byte(Feedback));               { test byte [rax], Feedback }
      L1 := JccFwd(ccE);
      MovRI(jCX, QWord(PtrUInt(@OInfo^.Deopts)));
      JB($81); JB($01); JD(OPT_MAX_DEOPTS);               { add dword [rcx], OPT_MAX_DEOPTS }
      PatchHere(L1);
    end;
    JB($80); JB($08); JB(Byte(Feedback));                 { or byte [rax], Feedback }
    MovRI(jAX, QWord(PtrUInt(@OInfo^.FbDrop)));
    Mov32MI(jAX, 0, 1);
    MovRI(jAX, QWord(PtrUInt(@OInfo^.Deopts)));
    JB($81); JB($00); JD(OFbWeight - 1);                  { add dword [rax], OFbWeight - 1 }
    MovRI(jAX, QWord(PtrUInt(@OInfo^.Deopts)));
    JB($FF); JB($00);                                     { inc dword [rax] }
    { past the bound: the regions go }
    JB($81); JB($38); JD(OPT_MAX_DEOPTS);                 { cmp dword [rax], OPT_MAX_DEOPTS }
    L3 := JccFwd(ccLE);
    { the baseline's table back (a function entry's region is entered from it, with no count-down of its own) and
      its count at 1: the next count-down, a dec to zero, has OptMaybe drop the regions }
    MovRI(jAX, QWord(PtrUInt(@OInfo^.Count)));
    Mov32MI(jAX, 0, 1);
    MovRI(jAX, QWord(PtrUInt(@OT^.JitTable)));
    MovRI(jCX, QWord(PtrUInt(OInfo^.BaseTable)));
    MovMR(jAX, 0, jCX);
    PatchHere(L3);
  end;
  if OBPSlot >= 0 then MovRM(jBP, jSP, OBPSlot * 8);   { the baseline's flags back }
  AluRI(0, jSP, OFrame, True);
  JB($41); JB($5F);                                       { pop r15 }
  if OVFrame[PC] >= 0 then
  begin
    { in an inlined callee: its frames run by the interpreter (XOptInlDeopt), then the caller after the call }
    S := OVFrame[PC];
    MovRR(jDI, jR12);
    MovRI(jSI, QWord(PtrUInt(OInlDesc(S))));
    MovRI(jDX, Cardinal(OVPC[PC]));
    CallAbs(@XOptInlDeopt);
    AluRR($85, jAX, jAX, False);
    L1 := JccFwd(ccE);
    MovRI(jAX, $FFFFFFFF);
    JB($E9); JD(Cardinal(EpiAt - (JitLen + 4)));
    PatchHere(L1);
    RPC := OSites[S].K + 1;
  end
  else RPC := OVPC[PC];
  Base := PPtrUInt(OInfo^.BaseTable)[RPC];
  if Base <> 0 then
  begin
    { the baseline's instruction code reads r14 as the template's ICs; the region may have used it }
    if OUsesR14 and (Length(OT^.ICs) > 0) then MovRI(jR14, QWord(PtrUInt(@OT^.ICs[0])));
    MovRI(jAX, QWord(Base));
    JB($FF); JB($E0);                                     { jmp rax }
  end
  else
  begin
    MovRI(jAX, QWord(RPC));
    JB($E9); JD(Cardinal(EpiAt - (JitLen + 4)));
  end;
end;

{ block B's tagged register's truthiness (ToBool) as the flags, NE when it holds: the booleans, undefined, null, ints,
  objects (not [[IsHTMLDDA]]), strings and doubles here; anything else the deopt. Each falsy way ends equal, as do
  true's and an object's (NE set for them by a test of rsp, which is never 0) }
procedure OTagTruthy(B, TrueBlk, FalseBlk: Integer);
var G: Integer; LT: array[0..5] of Integer; LF: array[0..6] of Integer; LI: array[0..3] of Integer;
  NT, NF, NI, LNI, LNP, LNO, LE, K: Integer;
  procedure Cmp(V: TValue); begin MovRI(jCX, V); AluRR($39, jAX, jCX, True); end;
  { true truthy; undefined, null and false falsy: straight to the false block, when it has one, as 3 - 1 below
    true's bits (unsigned, from 2^64 - 3), else each compared, the jump's flags E; every other value (the hole
    included) on to the tests after (rcx and rdx clobbered) }
  procedure Consts;
  begin
    Cmp(VTrue); LT[NT] := JccFwd(ccE); Inc(NT);
    if FalseBlk >= 0 then
    begin
      MovRR(jDX, jAX);
      AluRR($29, jDX, jCX, True);                            { sub rdx, rcx }
      AluRI(7, jDX, -3, True);
      OJmpBlock(ccAE, FalseBlk);
    end
    else
    begin
      Cmp(VFalse); LF[NF] := JccFwd(ccE); Inc(NF);
      Cmp(VUndefined); LF[NF] := JccFwd(ccE); Inc(NF);
      Cmp(VNull); LF[NF] := JccFwd(ccE); Inc(NF);
    end;
  end;
  { an int's (edx its tag): truthy unless 0 }
  procedure IntTest;
  begin
    AluRI(7, jDX, TAG_INT_HI, False);
    LNI := JccFwd(ccNE);
    { (the test's flags the result: NE when the int is not 0) }
    AluRR($85, jAX, jAX, False);
    LI[NI] := JmpFwd; Inc(NI);
    PatchHere(LNI);
  end;
begin
  G := OB[B].TermGuard;
  NT := 0; NF := 0; NI := 0;
  OLdTag(OB[B].TermX);
  if OB[B].TermCC = 2 then
  begin
    { an object (not [[IsHTMLDDA]]) truthy, undefined and null falsy, anything else the deopt }
    MovRR(jCX, jAX);
    AluRR($31, jCX, jR13, True);
    OTestTagMask(jCX);
    LNP := JccFwd(ccNE);
    CmpBMI(jCX, 4, ckObject);
    OJccGuardFb(ccNE, G, ofbTagCmp);
    TestBMI(jCX, 5, cfEmulatesUndefined);
    OJccGuardFb(ccNE, G, ofbTagCmp);
    if TrueBlk >= 0 then OJmpBlock(-1, TrueBlk) else begin LT[NT] := JmpFwd; Inc(NT); end;
    PatchHere(LNP);
    Cmp(VUndefined);
    if FalseBlk >= 0 then OJmpBlock(ccE, FalseBlk) else begin LF[NF] := JccFwd(ccE); Inc(NF); end;
    Cmp(VNull);
    if FalseBlk >= 0 then OJmpBlock(ccE, FalseBlk) else begin LF[NF] := JccFwd(ccE); Inc(NF); end;
    OJccGuardFb(-1, G, ofbTagCmp);
    if NT > 0 then
    begin
      LE := JmpFwd;
      for K := 0 to NT - 1 do PatchHere(LT[K]);
      AluRR($85, jSP, jSP, True);
      PatchHere(LE);
    end;
    for K := 0 to NF - 1 do PatchHere(LF[K]);
    Exit;
  end;
  { a register that held a pointer when the region compiled: a pointer first, else the constants and an int }
  if OB[B].TermCC = 0 then Consts;
  TagOf(jDX, jAX);
  if OB[B].TermCC = 0 then IntTest;
  AluRI(7, jDX, TAG_PTR_HI, False);
  LNP := JccFwd(ccNE);
  MovRR(jCX, jAX);
  AluRR($31, jCX, jR13, True);
  CmpBMI(jCX, 4, ckObject);
  LNO := JccFwd(ccNE);
  TestBMI(jCX, 5, cfEmulatesUndefined);
  OJccGuardFb(ccNE, G, ofbTagCmp);
  LT[NT] := JmpFwd; Inc(NT);
  PatchHere(LNO);
  CmpBMI(jCX, 4, ckString);
  OJccGuardFb(ccNE, G, ofbTagCmp);
  Mov32RM(jDX, jCX, PtrInt(@PStr(nil)^.Len));
  AluRR($85, jDX, jDX, False);
  LI[NI] := JmpFwd; Inc(NI);
  PatchHere(LNP);
  if OB[B].TermCC <> 0 then
  begin
    IntTest;
    Consts;
  end;
  MovRI(jCX, DOUBLE_LIMIT);
  AluRR($39, jAX, jCX, True);
  OJccGuardFb(ccAE, G, ofbTagCmp);
  MovqXR(0, jAX);
  OSse($66, $57, 1, 1);
  OSse($66, $2E, 0, 1);
  { (a double: equal to 0 or NaN falsy, the flags as they are) }
  if TrueBlk >= 0 then
    { the truthy values' jumps straight to the block the branch takes for them }
    for K := 0 to NT - 1 do OBlockFix(LT[K], TrueBlk)
  else
  begin
    LE := JmpFwd;
    for K := 0 to NT - 1 do PatchHere(LT[K]);
    AluRR($85, jSP, jSP, True);
    PatchHere(LE);
  end;
  for K := 0 to NF - 1 do PatchHere(LF[K]);
  for K := 0 to NI - 1 do PatchHere(LI[K]);
end;

{ block B's strict equality with a tagged operand into ecx 1 / 0 (then tested): the same bits are equal, two
  objects of different bits are not, a pointer against a non-pointer is not; a double, or two other pointers
  (strings, BigInts), StrictEquals's (every allocatable register kept around the call) }
procedure OTagCmp(B: Integer);
var LNe, LDone, LDone2, L1, L2, LSlow1, LSlow2, LSlow3, LSlow4, K: Integer;
  procedure Load(V: Integer);
  begin
    if V >= 0 then OBox(V) else MovRM(jAX, jBX, (-1 - V) * 8);
  end;
begin
  Load(OB[B].TermX);
  MovRR(jDX, jAX);
  Load(OB[B].TermY);
  MovRI(jCX, DOUBLE_LIMIT);
  AluRR($39, jDX, jCX, True);
  LSlow1 := JccFwd(ccB);
  AluRR($39, jAX, jCX, True);
  LSlow2 := JccFwd(ccB);
  AluRR($39, jDX, jAX, True);
  LNe := JccFwd(ccNE);
  MovRI(jCX, 1);
  LDone := JmpFwd;
  PatchHere(LNe);
  { different bits (no doubles): unequal unless both are pointers to strings or BigInts with equal contents, so
    a side that is not a pointer, or is an object, decides it (the left checked first, then the right) }
  MovRR(jCX, jDX);
  ShiftRI(5, jCX, 48, True);
  AluRI(7, jCX, TAG_PTR_HI, False);
  L1 := JccFwd(ccNE);
  MovRR(jCX, jDX);
  AluRR($31, jCX, jR13, True);
  CmpBMI(jCX, 4, ckObject);
  LSlow3 := JccFwd(ccE);
  MovRR(jCX, jAX);
  ShiftRI(5, jCX, 48, True);
  AluRI(7, jCX, TAG_PTR_HI, False);
  L2 := JccFwd(ccNE);
  MovRR(jCX, jAX);
  AluRR($31, jCX, jR13, True);
  CmpBMI(jCX, 4, ckObject);
  LSlow4 := JccFwd(ccNE);
  PatchHere(L1); PatchHere(L2); PatchHere(LSlow3);
  AluRR($31, jCX, jCX, False);
  LDone2 := JmpFwd;
  PatchHere(LSlow1); PatchHere(LSlow2); PatchHere(LSlow4);
  { push rsi, rdi, r8 - r11 (rsp stays aligned), xmm2 - xmm15 below them }
  JB($56); JB($57); JB($41); JB($50); JB($41); JB($51); JB($41); JB($52); JB($41); JB($53);
  AluRI(5, jSP, 112, True);
  for K := 0 to 13 do OSseM($F2, $11, 2 + K, jSP, K * 8);
  MovRR(jDI, jDX);
  MovRR(jSI, jAX);
  CallAbs(@StrictEquals);
  JB($0F); JB($B6); JB($C8);                       { movzx ecx, al }
  for K := 0 to 13 do OSseM($F2, $10, 2 + K, jSP, K * 8);
  AluRI(0, jSP, 112, True);
  JB($41); JB($5B); JB($41); JB($5A); JB($41); JB($59); JB($41); JB($58); JB($5F); JB($5E);
  PatchHere(LDone); PatchHere(LDone2);
  AluRR($85, jCX, jCX, False);
end;

{ GOCCIA_OPTDUMP=DIR (with GOCCIA_OPTLOG=1): each region's code in DIR/opt-ADDRESS.bin, for objdump -b binary }
procedure OptDump(Code: Pointer);
var F: File; Name: string;
begin
  Name := GetEnvironmentVariable('GOCCIA_OPTDUMP') + '/opt-' + IntToHex(PtrUInt(Code), 12) + '.bin';
  AssignFile(F, Name);
  Rewrite(F, 1);
  BlockWrite(F, JitBuf[0], JitLen);
  CloseFile(F);
  WriteLn(ErrOutput, 'opt dump ', Name, ' ', JitLen);
end;

{ a region whose inlined callees' registers pass its frame's (ORegs past the template's MaxRegs): a collection scans
  VStack only up to StackTop, which the frame's MaxRegs sets, so the region's entry covers its registers too; those
  StackTop did not cover become undefined (what dead frames left there is no value). Returns from the region's
  embedded calls set StackTop back to the frame's; ORaiseTop raises it again after each embed. }
procedure XOptCoverRegs(Fr: PFrame; N: Integer);
var Top, I: Integer;
begin
  Top := Fr^.Base + N;
  if Top > STACK_MAX then Top := STACK_MAX;
  for I := StackTop to Top - 1 do VStack[I] := VUndefined;
  if StackTop < Top then StackTop := Top;
end;

{ whether the region covers its inlined callees' registers (ORegs past the template's MaxRegs): only when a
  collection can come while one of them runs, in the baseline's code of an instruction embedded in an inlined
  callee. A collection comes in no other code of the region (its inline allocation exits when the nursery is full),
  and an embedded instruction of the frame's own code runs with the inlined callees' registers dead. }
function OCoverNeeded: Boolean;
var N: Integer;
begin
  Result := False;
  if ORegs <= OT^.MaxRegs then Exit;
  for N := 0 to ONCount - 1 do
    if (ON[N].Op = onEmbed) and (OVFrame[Integer(ON[N].Imm)] >= 0) then Exit(True);
end;

{ StackTop at least the frame's Base + ORegs (the region's registers: every value in them a live one, scanned
  since the entry); ecx and edx clobbered }
procedure ORaiseTop;
var L: Integer;
begin
  if not OCover then Exit;
  Mov32RM(jCX, jR12, PtrInt(@PFrame(nil)^.Base));
  AluRI(0, jCX, ORegs, False);                                      { add ecx, ORegs }
  Mov32RVar(jDX, JitVarStackTop);
  AluRR($39, jDX, jCX, False);                                      { cmp edx, ecx }
  L := JccFwd(ccGE);
  Mov32VarR(JitVarStackTop, jCX);
  PatchHere(L);
end;

{ the region's code; nil when it cannot be made }
function OEmit: Pointer;
var K, J, B, Epi, RestEpi, ThrowL, G, F: Integer; Labels: array of Integer; GuardAt, ExitAt, FbAt, DoneAt: array of Integer;
  Code: PByte; L1, L2, L3, L4, L5, L6, LE, NodeAt: Integer; OnceM: Byte; Quiet, Aligned: Boolean;
  D: Cardinal; Neg: Boolean; CC, T: Integer;
  { a jump from the block at OOrder[K] to block S, unless S is laid out next }
  procedure JmpUnlessNext(S: Integer);
  begin
    if not ((K + 1 < OOrderCount) and (OOrder[K + 1] = S)) then OJmpBlock(-1, S);
  end;
begin
  Result := nil;
  JitRewind(0);
  JitTargetRoom := JIT_TARGET_ROOM;
  OGJCount := 0;
  OBranchFixCount := 0;
  OColdCount := 0;
  SetLength(Labels, OBCount);
  { the baseline emitter's state, for the embedded instructions }
  JitFixCount := 0;
  JitDeferCount := 0;
  JitDeferJumpCount := 0;
  JitSlow := nil;
  JitSlowJump := -1;
  JitSlowCount := 0;
  JitTAEndCount := 0;
  JitInfo := nil;
  SetLength(JitNative, OVLen + 2);
  for K := 0 to OVLen + 1 do JitNative[K] := -1;
  { the entry: r15 saved, the spill frame }
  JB($41); JB($57);                                       { push r15 }
  AluRI(5, jSP, OFrame, True);
  { the tag mask, for the pointer checks (OTestTagMask) }
  MovRI(jCX, TAG_MASK);
  MovMR(jSP, OMaskSlot * 8, jCX);
  if OBPSlot >= 0 then MovMR(jSP, OBPSlot * 8, jBP);   { the baseline's flags (ebp), rbp then the region's }
  { the inlined callees' registers past the frame's covered by StackTop (XOptCoverRegs) }
  OCover := OCoverNeeded;
  { the dead stores dropped; those of registers past the frame's listed for the exits, unless StackTop covers the
    registers (each one then holds what the region's entry stored or a value written since, scanned by every
    collection or cleared by ClearDeadPastStackTop, as the template's CoverRegs reaches them) }
  SetLength(OElided, ORegs);
  for J := 0 to ORegs - 1 do OElided[J] := False;
  for J := 0 to ONCount - 1 do
    if ON[J].Dead and (ON[J].Op in [onStoreTag, onLoadKTag]) then
    begin
      F := ON[J].X;
      if F >= OT^.MaxRegs then
        if not OCover then OElided[F] := True;
    end;
  if not OCover then
    for J := OT^.MaxRegs to Min(Length(OVDropReg), ORegs) - 1 do
      if OVDropReg[J] then OElided[J] := True;
  ORaxReg := -1;
  OTACacheAt := -1;
  OOnceFastL := -1;
  OEpoch := ProtoEpoch;
  { each outermost inlined site's room: the highest register (and frame) of the callees inlined under it }
  SetLength(OSiteTop, OSiteCount);
  for J := 0 to OSiteCount - 1 do OSiteTop[J] := 0;
  for J := 0 to OSiteCount - 1 do
  begin
    G := J;
    while OSites[G].Parent >= 0 do G := OSites[G].Parent;
    if OSites[J].A + 1 + OSites[J].Room > OSiteTop[G] then OSiteTop[G] := OSites[J].A + 1 + OSites[J].Room;
  end;
  if OCover then
  begin
    if ORegs > OT^.CoverRegs then OT^.CoverRegs := ORegs;
    Mov32RM(jCX, jR12, PtrInt(@PFrame(nil)^.Base));
    AluRI(0, jCX, ORegs, False);
    Mov32RVar(jDX, JitVarStackTop);
    AluRR($39, jDX, jCX, False);
    L1 := JccFwd(ccGE);
    L3 := -1;
    if ORegs - OT^.MaxRegs <= 64 then
    begin
      { the usual entry, StackTop where the frame's push left it (Base + MaxRegs) and the registers inside
        STACK_MAX: undefined stored into them here, a store each (XOptCoverRegs did the same through a call
        and a loop on every call of the function) }
      AluRI(7, jCX, STACK_MAX, False);                              { cmp ecx, STACK_MAX }
      L2 := JccFwd(ccG);
      Mov32RM(jAX, jR12, PtrInt(@PFrame(nil)^.Base));
      AluRI(0, jAX, OT^.MaxRegs, False);
      AluRR($39, jDX, jAX, False);                                  { cmp edx, Base + MaxRegs }
      L4 := JccFwd(ccNE);
      MovRI(jAX, VUndefined);
      for J := OT^.MaxRegs to ORegs - 1 do MovMR(jBX, J * SizeOf(TValue), jAX);
      Mov32VarR(JitVarStackTop, jCX);
      L3 := JmpFwd;
      PatchHere(L2);
      PatchHere(L4);
    end;
    MovRR(jDI, jR12);
    MovRI(jSI, Cardinal(ORegs));
    CallAbs(@XOptCoverRegs);
    if L3 >= 0 then PatchHere(L3);
    PatchHere(L1);
  end;
  for K := 0 to OOrderCount - 1 do
  begin
    B := OOrder[K];
    { a loop header (a way in comes from the block itself or a later one), or another block that a jump goes to }
    Aligned := False;
    for J := 0 to High(OB[B].Preds) do
      if OB[OB[B].Preds[J]].RPO >= K then
      begin
        JitAlignLine;
        Aligned := True;
        Break;
      end;
    if not Aligned and (K > 0) and ((Length(OB[B].Preds) <> 1) or (OB[B].Preds[0] <> OOrder[K - 1])) then
      JitAlignTarget;
    Labels[B] := JitLen;
    OTagRaxOk := False;
    OEpochOk := False;
    OUntagReg := -1;
    OTACacheAt := -1;
    OCurBlk := B;
    { rax keeps the register the previous block's last node left in it only when that block falls through into
      this one, its only way in, with no code between }
    if not ((K > 0) and (Length(OB[B].Preds) = 1) and (OB[B].Preds[0] = OOrder[K - 1]) and JitStillAt(ORaxAt)) then
      ORaxReg := -1;
    for J := 0 to High(OB[B].Nodes) do
    begin
      OCurIdx := J;
      if JitStillAt(OTACacheAt) then OTACacheAt := JitLen;
      NodeAt := JitLen;
      OCode(OB[B].Nodes[J]);
      if (OTACacheAt = NodeAt) and OKeepsTACache(OB[B].Nodes[J]) then OTACacheAt := JitLen;
    end;
    { (a pending callee path carried into the next block when this one falls into it, its only way in, with no code:
      the call's jump to its guard) }
    if not ((OB[B].Term = otJmp) and not OB[B].TermPoll and (K + 1 < OOrderCount) and
            (OB[B].Succ[0] = OOrder[K + 1]) and (Length(OB[OB[B].Succ[0]].Phis) = 0) and
            (Length(OB[OB[B].Succ[0]].Preds) = 1)) then
      OOnceFlush;
    if OB[B].TermPoll then
    begin
      { cmp Interrupt, r13d (0: JitPollExit); jne: the block's exit at its back edge }
      JVar(False, $39, jR13, JitVarInterrupt, 0);
      OJccGuard(ccNE, -1 - B);
    end;
    case OB[B].Term of
      otJmp:
        begin
          OEdgeMoves(B, OB[B].Succ[0]);
          JmpUnlessNext(OB[B].Succ[0]);
        end;
      otExit: OJmpGuard(-1 - B);
      otBr:
        begin
          Neg := OB[B].TermImm <> 0;
          { the test's flags: CC holds when the test does }
          case OB[B].TermTest of
            otbCmpI:
              begin
                OCmpG(OB[B].TermX, OB[B].TermY);
                CC := OIntCC(OB[B].TermCC);
              end;
            otbCmpD:
              begin
                OLoadX(0, OB[B].TermX); OLoadX(1, OB[B].TermY);
                CC := OUcomi(OB[B].TermCC);
                if (OB[B].TermCC = ocEq) then
                begin
                  { equal and ordered: setcc into al }
                  JB($0F); JB($94); JB($C0); JB($0F); JB($9B); JB($C1); JB($20); JB($C8);
                  JB($84); JB($C0);                       { test al, al }
                  CC := ccNE;
                end;
              end;
            otbTruthyI, otbTruthyB:
              begin
                OLoadG(jCX, OB[B].TermX);
                AluRR($85, jCX, jCX, False);
                CC := ccNE;
              end;
            otbTruthyD:
              begin
                OLoadX(0, OB[B].TermX);
                OSse($66, $57, 1, 1);
                OSse($66, $2E, 0, 1);
                CC := ccNE;
              end;
            otbTruthyTag:
              begin
                { the blocks a truthy and a falsy constant take, unless their edge has moves of its own }
                if Neg then begin T := OB[B].Succ[1]; L1 := OB[B].Succ[0]; end
                else begin T := OB[B].Succ[0]; L1 := OB[B].Succ[1]; end;
                if Length(OB[T].Phis) <> 0 then T := -1;
                if Length(OB[L1].Phis) <> 0 then L1 := -1;
                OTagTruthy(B, T, L1);
                CC := ccNE;
              end;
            otbTagCmp:
              begin
                OTagCmp(B);
                CC := ccNE;
              end;
            otbTpl:
              begin
                { ecx 1 unless the register holds a function of the template; in a quiet loop that reads it from its
                  own closure, 0 once a pass found it does (OLoopOnceSet: the dispatch's once bit) }
                OLdTag(OB[B].TermX);
                AluRR($31, jAX, jR13, True);
                L6 := -1;
                Quiet := OOnceBitAt(OB[B].EndPC, LE, OnceM);
                if Quiet then
                begin
                  TestBMI(jSP, LE, OnceM);
                  L6 := JccFwd(ccNE);
                end;
                MovRI(jCX, 1);
                OTestTagMask;
                L1 := JccFwd(ccNE);
                CmpBMI(jAX, 4, ckObject);
                L2 := JccFwd(ccNE);
                CmpBMI(jAX, PtrInt(@PObj(nil)^.OKind), okFunction);
                L3 := JccFwd(ccNE);
                MovRI(jDX, QWord(PtrUInt(OVTpl[OB[B].EndPC])));
                CmpRM(jDX, jAX, PtrInt(@PObj(nil)^.Native));
                L4 := JccFwd(ccNE);
                { a call's (not a new's) target: no class constructor either, so its guard, next, has nothing
                  left to check of the callee (ODispatched) }
                L5 := -1;
                if ODispatched(OB[B].EndPC + 1) then
                begin
                  TestBMI(jAX, PtrInt(@PObj(nil)^.OFlags), 1);
                  L5 := JccFwd(ccNE);
                end;
                if Quiet then OOrBMI(jSP, LE, OnceM);
                if L6 >= 0 then PatchHere(L6);
                AluRR($31, jCX, jCX, False);
                PatchHere(L1); PatchHere(L2); PatchHere(L3); PatchHere(L4);
                if L5 >= 0 then PatchHere(L5);
                AluRR($85, jCX, jCX, False);
                CC := ccNE;
              end;
          else
            begin
              { a tagged register's undefined / null test }
              OLdTag(OB[B].TermX);
              case TOp(OB[B].TermCC) of
                opJUndef, opJNotUndef:
                  begin
                    MovRI(jCX, VUndefined);
                    AluRR($39, jAX, jCX, True);
                    CC := ccE;
                    Neg := TOp(OB[B].TermCC) = opJNotUndef;
                  end;
              else
                begin
                  { undefined or null: x or 1 = null (as the baseline tests) }
                  MovRI(jCX, VNull);
                  AluRI(1, jAX, 1, True);
                  AluRR($39, jAX, jCX, True);
                  CC := ccE;
                  Neg := TOp(OB[B].TermCC) = opJNotNullish;
                end;
              end;
            end;
          end;
          if Neg then CC := CC xor 1;
          { Succ[0] when CC holds, else Succ[1]; each edge's phi moves on its own path }
          if (Length(OB[OB[B].Succ[0]].Phis) = 0) then
          begin
            OJmpBlock(CC, OB[B].Succ[0]);
            OEdgeMoves(B, OB[B].Succ[1]);
            JmpUnlessNext(OB[B].Succ[1]);
          end
          else
          begin
            T := JccFwd(CC xor 1);
            OEdgeMoves(B, OB[B].Succ[0]);
            OJmpBlock(-1, OB[B].Succ[0]);
            PatchHere(T);
            OEdgeMoves(B, OB[B].Succ[1]);
            JmpUnlessNext(OB[B].Succ[1]);
          end;
        end;
    end;
  end;
  OEmitCold;
  { the embedded instructions' slow blocks }
  JitEmitDeferred(OT);
  { the epilogue (an exit to the interpreter: eax its PC) }
  Epi := JitLen;
  JB($41); JB($5E); JB($41); JB($5D); JB($5D); JB($41); JB($5C); JB($5B); JB($C3);
  { the embedded code's epilogue (eax its result) and throw exit: the frame and r15 first }
  RestEpi := JitLen;
  if OSiteCount > 0 then Mov64MI(jR12, PtrInt(@PFrame(nil)^.Inl), 0);
  AluRI(0, jSP, OFrame, True);
  JB($41); JB($5F);
  JB($E9); JD(Cardinal(Epi - (JitLen + 4)));
  ThrowL := JitLen;
  MovRI(jAX, $FFFFFFFF);
  JB($E9); JD(Cardinal(RestEpi - (JitLen + 4)));
  { the cold stubs: one per guard node and per exit block }
  SetLength(GuardAt, ONCount + OBCount);
  for K := 0 to High(GuardAt) do GuardAt[K] := -1;
  SetLength(FbAt, OGJCount);
  for K := 0 to OGJCount - 1 do
  begin
    G := OGJ[K].G;
    { a guard node with no frame state (FS < 0) would resume the template at PC 0: the region is not used }
    if (G >= 0) and (ON[G].FS < 0) then
    begin
      if OptLog then WriteLn(ErrOutput, 'opt: guard node ', G, ' op ', ON[G].Op, ' has no frame state');
      Exit;
    end;
    if G >= 0 then J := G else J := ONCount + (-1 - G);
    if OGJ[K].Fb <> 0 then
    begin
      { a stub per guard and feedback (a plain exit: none): the node's other jumps with that feedback share it }
      FbAt[K] := -1;
      F := K - 1;
      while (F >= 0) and (F >= K - 64) do
      begin
        if (OGJ[F].G = G) and (OGJ[F].Fb = OGJ[K].Fb) then begin FbAt[K] := FbAt[F]; Break; end;
        Dec(F);
      end;
      if FbAt[K] < 0 then
      begin
        FbAt[K] := JitLen;
        { an inlined call's guard (the template's own call, not a constructor's): the callee it found recorded }
        if (ON[G].Op = onInlGuard) and (OGJ[K].Fb in [ofbTagCmp, ofbProp]) and (OSites[ON[G].Imm].Parent < 0) and
           not OSites[ON[G].Imm].IsNew and not OSites[ON[G].Imm].IsFI then
        begin
          OLeaveNoteReg := ON[G].Reg;
          OLeaveNotePC := OSites[ON[G].Imm].K;
        end;
        if ON[G].Op in [onEntryShape, onEntryHolder, onFactCheck] then OLeaveFbPC := Integer(ON[G].Imm shr 32);
        if OGJ[K].Fb = OFB_EXIT then OLeave(ON[G].FS, ON[G].FSN, ON[G].PC, 0, Epi)
        else OLeave(ON[G].FS, ON[G].FSN, ON[G].PC, OGJ[K].Fb, Epi);
        OLeaveFbPC := -1;
        OLeaveNoteReg := -1;
      end;
      D := Cardinal(FbAt[K] - (OGJ[K].At + 4));
      PCardinal(@JitBuf[OGJ[K].At])^ := D;
      Continue;
    end;
    if GuardAt[J] < 0 then
    begin
      GuardAt[J] := JitLen;
      if G >= 0 then
      begin
        if ON[G].Op = onEntry then F := ofbEntry else F := ofbOverflow;
        OLeave(ON[G].FS, ON[G].FSN, ON[G].PC, F, Epi);
      end
      else
      begin
        B := -1 - G;
        OLeave(OB[B].TermFS, OB[B].TermFSN, OB[B].TermPC, 0, Epi);
      end;
    end;
    D := Cardinal(GuardAt[J] - (OGJ[K].At + 4));
    PCardinal(@JitBuf[OGJ[K].At])^ := D;
  end;
  { the embedded code's jumps: its exits (the frame state at the instruction written back), its epilogue and
    throw exits, its slow blocks' way back }
  SetLength(ExitAt, OVLen + 1);
  for K := 0 to OVLen do ExitAt[K] := -1;
  SetLength(DoneAt, OVLen + 1);
  for K := 0 to OVLen do DoneAt[K] := -1;
  for K := 0 to JitFixCount - 1 do
  begin
    T := JitFixes[K].Target;
    if T = JIT_EPILOGUE then J := RestEpi
    else if T = JIT_THROW then J := ThrowL
    else if T < 0 then
    begin
      F := -1 - T;
      if (F > OVLen) or (OEmbedNode[F] < 0) then Exit;
      if ExitAt[F] < 0 then
      begin
        ExitAt[F] := JitLen;
        G := OEmbedNode[F];
        OLeave(ON[G].FS, ON[G].FSN, F, 0, Epi);
      end;
      J := ExitAt[F];
    end
    else if (T >= 0) and (T <= OVLen) and (OIterDone[T] <> -1) then
    begin
      { an embedded opIterNext's done jump: the exit at its target, with the step's frame state (a target that is
        also an embedded instruction's way on, or two steps', is not told apart: no region) }
      if (OIterDone[T] < 0) or (JitNative[T] >= 0) or (OEmbedNode[OIterDone[T]] < 0) then Exit;
      if DoneAt[T] < 0 then
      begin
        DoneAt[T] := JitLen;
        G := OEmbedNode[OIterDone[T]];
        OLeave(ON[G].FS, ON[G].FSN, T, 0, Epi);
      end;
      J := DoneAt[T];
    end
    else
    begin
      if (T > OVLen + 1) or (JitNative[T] < 0) then Exit;
      J := JitNative[T];
    end;
    D := Cardinal(J - (JitFixes[K].At + 4));
    PCardinal(@JitBuf[JitFixes[K].At])^ := D;
  end;
  for K := 0 to OBranchFixCount - 1 do
  begin
    D := Cardinal(Labels[OBranchFix[K].Blk] - (OBranchFix[K].At + 4));
    PCardinal(@JitBuf[OBranchFix[K].At])^ := D;
  end;
  Code := JitPublish(False);
  if Code = nil then Exit;
  Result := Code;
  if (JitDebugFlags and 1) <> 0 then JitMapEntry(Code, JitLen, OT, 'opt');
  if OptLog and (GetEnvironmentVariable('GOCCIA_OPTDUMP') <> '') then OptDump(Code);
end;

function OInlEligible(T: PFuncTemplate; ForNew: Boolean): Boolean; forward;
function OInlOk(Op: TOp): Boolean; forward;
function OptName(T: PFuncTemplate): string; forward;

{ what register R holds at PC K of template T as its inline caches tell, with no frame (VUndefined unknown): a
  move's source, a cached global, a cached property of such a value, a prototype's cached property }
function OStaticValue(T: PFuncTemplate; Clo: PObj; K, R, Depth: Integer): TValue;
var P, E, D: Integer; I: QWord; Op: TOp; IC: PPropIC; En: PICEntry; O: PObj; V, Recv: TValue;
begin
  Result := VUndefined;
  if Depth > 4 then Exit;
  P := K - 1;
  while P >= 0 do
  begin
    I := T^.Code[P];
    Op := OOpOf(I);
    if (Op = opJmp) or OIsCondJump(Op) or (K - P > 16) then Exit;
    if ((Op = opGetMethod) and ((OA(I) = R) or (OA(I) + 1 = R))) or (OWrites(I) = R) then Break;
    Dec(P);
  end;
  if P < 0 then Exit;
  case Op of
    opMov: Result := OStaticValue(T, Clo, P, OB_(I), Depth + 1);
    opGetUpv:
      begin
        { the closure's upvalue (when the closure is known): open, its register's value }
        if (Clo = nil) or not IsPtr(Clo^.Aux2) then Exit;
        V := PValueArray(PtrOf(Clo^.Aux2))^.Data[InsUpv(I)];
        if not IsPtr(V) then Exit;
        if PUpval(PtrOf(V))^.StackIndex >= 0 then Result := VStack[PUpval(PtrOf(V))^.StackIndex]
        else Result := PUpval(PtrOf(V))^.Value;
      end;
    opGetGlobal:
      begin
        IC := @T^.ICs[OCU(I)];
        O := ObjOf(GlobalObj);
        if (IC^.Shape <> nil) and (IC^.Shape = O^.Shape) and (IC^.Slot >= 0) then Result := GetSlot(O, IC^.Slot);
      end;
    opGetProp, opGetMethod:
      begin
        if (Op = opGetMethod) and (R = OA(I) + 1) then Exit;
        IC := @T^.ICs[OCU(I)];
        if not OICOk(IC) then Exit;
        { every entry's value the same one }
        Recv := VUndefined;
        for E := 0 to IC^.PolyCount - 1 do
        begin
          En := OICEntry(IC, E);
          if En^.Depth = 0 then
          begin
            if Recv = VUndefined then Recv := OStaticValue(T, Clo, P, OB_(I), Depth + 1);
            if not IsObject(Recv) or (ObjOf(Recv)^.Shape <> En^.Shape) then Exit(VUndefined);
            V := GetSlot(ObjOf(Recv), En^.Slot);
          end
          else
          begin
            V := En^.Shape^.Proto;
            for D := 0 to En^.Depth - 1 do
            begin
              if not IsObject(V) or (ObjOf(V)^.Shape <> En^.Holder[D]) then Exit(VUndefined);
              if D < En^.Depth - 1 then V := ObjOf(V)^.Shape^.Proto;
            end;
            V := GetSlot(ObjOf(V), En^.Slot);
          end;
          if (E > 0) and (V <> Result) then Exit(VUndefined);
          Result := V;
        end;
      end;
  end;
end;

{ whether the call or new at PC K of T only makes what the code throws next (throw new Error(...)): a cold path,
  so OCallGoes does not count it against T }
function OCallThrown(T: PFuncTemplate; K: Integer): Boolean;
var P, R: Integer; I: QWord;
begin
  Result := False;
  R := OA(T^.Code[K]);
  for P := K + 1 to Min(K + 3, T^.CodeLen - 1) do
  begin
    I := T^.Code[P];
    case OOpOf(I) of
      opThrow: Exit(OA(I) = R);
      opMov: if OB_(I) = R then R := OA(I) else Exit;
    else Exit;
    end;
  end;
end;

{ whether the call at PC K of template T leaves no call behind when the tier takes it (OQuickProfitable's estimate):
  a Math native computed inline, or a callee that can be inlined whose own calls do the same (Depth inlined callers),
  apart from a call whose result it throws (OCallThrown) }
function OCallGoes(T: PFuncTemplate; Clo: PObj; K, Depth: Integer): Boolean;
var V: TValue; O: PObj; R: Integer; C: PFuncTemplate;
begin
  Result := False;
  V := OStaticValue(T, Clo, K, OA(T^.Code[K]), 0);
  if not IsObject(V) then Exit;
  O := ObjOf(V);
  if O^.OKind = okNative then
  begin
    for R := 0 to High(OptMathFns) do
      if (OptMathFns[R] <> nil) and (O^.Native = OptMathFns[R]) and (OB_(T^.Code[K]) = OMathArgc(R)) and
         (OOpOf(T^.Code[K]) = opCall) then Exit(True);
    if (OOpOf(T^.Code[K]) = opCall) and (((O^.Native = JitDVGetF64Fn) and (OB_(T^.Code[K]) = 2)) or
       ((O^.Native = JitDVSetF64Fn) and (OB_(T^.Code[K]) = 3))) then Exit(True);
    Exit;
  end;
  if (O^.OKind <> okFunction) or (((O^.OFlags and 1) <> 0) and (OOpOf(T^.Code[K]) <> opNew)) or
     (Depth >= OPT_INLINE_DEPTH) then Exit;
  { (another realm's function is not inlined: OInlTargetOf) }
  if MultiRealm and (FnRealm(O) <> CurRealm) then Exit;
  C := PFuncTemplate(O^.Native);
  if (C = OT) or (C = T) or not OInlEligible(C, OOpOf(T^.Code[K]) = opNew) then Exit;
  if (OOpOf(T^.Code[K]) = opNew) and (Pointer(O^.Shape) <> C^.CtorFnShape) then Exit;
  for R := 0 to C^.CodeLen - 1 do
    if (OOpOf(C^.Code[R]) in [opCall, opNew]) and not OCallThrown(C, R) and not OCallGoes(C, O, R, Depth + 1) then Exit;
  Result := True;
end;

{ how the call at PC K of the template counts for OQuickProfitable: 2 one OCallGoes takes (its call gone), else -2
  (an embedded call clobbers every register the region holds values in) }
function OQuickCall(K: Integer): Integer;
begin
  if OCallGoes(OT, OQClo, K, 0) then Result := OPT_INL_GAIN
  else if OQStatic and not IsObject(OStaticValue(OT, OQClo, K, OA(OT^.Code[K]), 0)) then Result := OPT_INL_GAIN
  else Result := -2;
end;

{ a first estimate before any analysis (most regions fail it): the instructions reachable from PC, the numeric
  ones (arithmetic, comparisons, numeric branches) at least as many as the others that do work }
{ a loop header PC's loop: its last back edge's PC (-1: PC is no loop header) }
function OLoopEnd(T: PFuncTemplate; PC: Integer): Integer;
var K: Integer;
begin
  Result := -1;
  if PC <= 0 then Exit;
  for K := PC to T^.CodeLen - 1 do
    if (InsOp(T^.Code[K]) = opJmp) and (K + 1 + Integer(SarInt64(Int64(T^.Code[K]), 40)) = PC) then Result := K;
end;

{ whether template T's code from PC Lo to PC Hi suspends (a generator's yield, an await): the region exits there }
function OSuspendsIn(T: PFuncTemplate; Lo, Hi: Integer): Boolean;
var K: Integer;
begin
  Result := False;
  if not (T^.IsGenerator or T^.IsAsync) then Exit;
  for K := Lo to Hi do
    if InsOp(T^.Code[K]) in [opYield, opYieldStar, opYieldStarAsync, opAwait] then Exit(True);
end;

{ the code a loop header PC's region spans: the outermost loop around it that does not suspend, Lo its header ..
  Hi its last back edge (False: PC is no loop header) }
function OLoopSpan(T: PFuncTemplate; PC: Integer; out Lo, Hi: Integer): Boolean;
var K, H, E: Integer; Grew: Boolean;
begin
  Hi := OLoopEnd(T, PC);
  Lo := PC;
  Result := Hi >= 0;
  if not Result then Exit;
  repeat
    Grew := False;
    { a back edge past Hi to a header before Lo encloses the span }
    for K := Hi + 1 to T^.CodeLen - 1 do
      if InsOp(T^.Code[K]) = opJmp then
      begin
        H := K + 1 + Integer(SarInt64(Int64(T^.Code[K]), 40));
        if (H <= Lo) and (H > 0) then
        begin
          E := OLoopEnd(T, H);
          if (E > Hi) and not OSuspendsIn(T, H, E) then begin Lo := H; Hi := E; Grew := True; Break; end;
        end;
      end;
  until not Grew;
end;

function OQuickProfitable(PC: Integer): Boolean;
var Seen: array of Boolean; Work: array of Integer; NW, P, T, Num, Other, Props, R, LBeg, LEnd: Integer; I: QWord;
  Op: TOp; Loop: Boolean;
begin
  SetLength(Seen, OT^.CodeLen + 1);
  SetLength(Work, OT^.CodeLen + 1);
  NW := 0; Work[NW] := PC; Inc(NW);
  Num := 0; Other := 0; Props := 0; Loop := False;
  { a loop's region spans the outermost loop around it (its exits leave to the baseline code) }
  if not OLoopSpan(OT, PC, LBeg, LEnd) then begin LBeg := 0; LEnd := OT^.CodeLen - 1; end;
  while NW > 0 do
  begin
    Dec(NW);
    P := Work[NW];
    while (P < OT^.CodeLen) and (P >= LBeg) and (P <= LEnd) and not Seen[P] do
    begin
      Seen[P] := True;
      I := OT^.Code[P];
      Op := OOpOf(I);
      case Op of
        opAdd, opSub, opMul, opDiv, opMod, opBitAnd, opBitOr, opBitXor, opShl, opShr, opUShr, opAddI, opSubI, opIncI,
        opBitAndI, opBitOrI, opBitXorI, opShlI, opShrI, opUShrI, opNeg, opBitNot, opLt, opLe, opGt, opGe,
        opJNLt, opJNLe, opJNGt, opJNGe: Inc(Num);
        opNop, opMov, opLoadK, opLoadI, opLoadUndef, opLoadNull, opLoadTrue, opLoadFalse, opLoadHole, opJmp, opJT,
        opJF, opJNullish, opJNotNullish, opJUndef, opJNotUndef, opJNSEq, opJSEq, opSEq, opSNe, opNot, opRet,
        opRetUndef, opToNum, opToNumeric, opGetUpv, opCheckHole: ;
        opGetProp, opSetProp, opGetLength, opGetMethod: Inc(Props);
        { an embedded call clobbers every register the region holds values in; an inlined one gains its call }
        opCall: begin R := OQuickCall(P); if R > 0 then Inc(Num, R) else Inc(Other, -R); end;
        opNew: begin R := OQuickCall(P); if R > 0 then Inc(Num, R) else Inc(Other, -R); end;
        opNewObj: Inc(Num);
        opDefProp: ;
        { a pattern with a hole asks this with a count of 0, twice at most, and only an iterator of the script's own takes
          the hole's opIterCallNext step, which leaves the region: neither says anything of the loop around the pattern.
          A `for await` loop calls next() with the same instruction }
        opJNotArrIdx: if OB_(I) <> 0 then Inc(Other);
        opIterCallNext: ;
      else Inc(Other);
      end;
      if Op in [opRet, opRetUndef, opThrow, opThrowConst, opIterCallNext] then Break;
      if (Op = opJmp) or OIsCondJump(Op) then
      begin
        T := P + 1 + OC(I);
        if T <= P then Loop := True;
        if (T >= 0) and (T < OT^.CodeLen) and not Seen[T] then begin Work[NW] := T; Inc(NW); end;
        if Op = opJmp then Break;
      end;
      Inc(P);
    end;
  end;
  { native property access pays off over a loop's iterations; a short straight-line region's entry costs more
    than it saves (an inlining candidate instead) }
  if not Loop and not OQStatic then Inc(Other, Props);
  Result := (Num > 0) and (Num >= Other);
end;

{ whether T's registers are only ever captured by its nested functions' upvalues (no arguments object, field
  initializer, direct eval or top-level lexical cells): the tier keeps those registers in VStack }
function OptCapturesOk(T: PFuncTemplate): Boolean;
var I: Integer;
begin
  Result := (T^.FieldInit = nil) and (T^.ArgsReg < 0) and not T^.TopLevel;
  if Result then
    for I := 0 to T^.CodeLen - 1 do
      if InsOp(T^.Code[I]) in [opEvalHint, opMakeGLex, opMakeModCell, opCovStmt, opCovBranch, opCovFn] then Exit(False);
end;

{ whether any region of T could pass OQuickProfitable (from PC 0 or a loop's header): a template where none can gets
  no counters, so its calls and loops pay nothing for the tier }
function OptPromising(T: PFuncTemplate): Boolean;
var K, Tg: Integer; I: QWord;
begin
  OT := T;
  OQClo := nil;
  if T^.CodeLen = 0 then Exit(False);
  { its callees are not known yet (its ICs are empty): each counts as one that inlines, OptCompile's own
    estimate decides with them known }
  OQStatic := True;
  try
    if OQuickProfitable(0) then Exit(True);
    for K := 0 to T^.CodeLen - 1 do
    begin
      I := T^.Code[K];
      if OOpOf(I) = opJmp then
      begin
        Tg := K + 1 + OC(I);
        if (Tg >= 0) and (Tg <= K) and OQuickProfitable(Tg) then Exit(True);
      end;
    end;
    Result := False;
  finally
    OQStatic := False;
  end;
end;

{ whether the region gains over the baseline code: its native number work (arithmetic, comparisons, numeric
  branches) at least its embedded instructions and unboxes, which cost about what the baseline's do plus their
  flushes; a region that is mostly the baseline's instructions is left to the baseline }
function OProfitable: Boolean;
var B, K, N, Gain, Cost, Calls, Lo, Hi, P: Integer; Loop: Boolean;
begin
  Gain := 0; Cost := 0; Loop := False; Calls := 0;
  { a loop's region: the work in the outermost loop around its header counts (what runs once after it does not) }
  if not OLoopSpan(OT, OEntry, Lo, Hi) then begin Lo := 0; Hi := MaxInt; end;
  for B := 0 to OBCount - 1 do
  begin
    P := OB[B].StartPC;
    if (P >= 0) and (P < OVLen) and (OVRole[P] <> 0) and (OVSite[P] >= 0) then P := OSites[OVSite[P]].K
    else if (P >= 0) and (P < OVLen) and (OVFrame[P] >= 0) then P := OSites[OVFrame[P]].K;
    if (P >= 0) and (P <= OT^.CodeLen) and ((P < Lo) or (P > Hi)) then Continue;
    for K := 0 to High(OB[B].Nodes) do
    begin
      N := OB[B].Nodes[K];
      case ON[N].Op of
        onAddI, onSubI, onMulI, onModI, onNegI, onAndI, onOrI, onXorI, onShlI, onShrI, onUShrI, onNotI,
        onAddD, onSubD, onMulD, onDivD, onNegD, onModID, onModTruthy, onCmpI, onCmpD, onNotB, onTAGet, onTASet,
        onArrGet, onArrSet, onLength: Inc(Gain);
        onUnbox, onFlush: Inc(Cost);
        { an inlined call: its call and return gone; an allocation or add without the baseline's helper; a Math
          native computed inline (its native call gone) }
        onInlGuard, onNewObj, onDVF64, onMath: Inc(Gain, OPT_INL_GAIN);
        onPropSet: if (ON[N].Imm and PROP_ADD) <> 0 then Inc(Gain);
        { an embedded call clobbers every register the region holds values in (they move to r15 or slots) }
        onEmbed:
          if OOpOf(OIns(ON[N].PC)) in [opCall, opNew, opGetMethod] then
          begin
            Inc(Cost, 2);
            if OOpOf(OIns(ON[N].PC)) <> opGetMethod then Inc(Calls);
          end
          { an import binding's read: the baseline's cell read, as onUpvGet's, from and into tagged registers }
          else if not (OOpOf(OIns(ON[N].PC)) in [opModGet, opModGetC, opModGetUC, opModGetU]) then Inc(Cost);
      end;
    end;
    if (OB[B].Term = otBr) and (OB[B].TermTest in [otbCmpI, otbCmpD, otbTruthyI, otbTruthyD, otbTruthyB]) then Inc(Gain);
    if OB[B].Term <> otExit then
      for K := 0 to OB[B].NSucc - 1 do
        if OB[OB[B].Succ[K]].RPO <= OB[B].RPO then Loop := True;
  end;
  { a region without a loop that makes calls: its entry and the moves around each call are paid every time, so
    it must gain twice what it costs }
  if not Loop and (Calls > 0) then Cost := Cost * 2;
  Result := (Gain > 0) and (Gain >= Cost);
  if OptLog then WriteLn(ErrOutput, 'profit ', OptName(OT), ' pc ', OEntry, ' gain ', Gain, ' cost ', Cost, ' loop ', Loop);
end;

{ the value every entry of get-IC IC finds on a prototype of its receiver shape (Depth 1 or more, each holder's
  shape the entry's), when they all find the same one; VUndefined otherwise }
function OICProtoMethod(IC: PPropIC): TValue;
var E, D: Integer; En: PICEntry; O: PObj; V: TValue;
begin
  Result := VUndefined;
  if (IC^.PolyCount < 1) or (IC^.PolyCount > 4) or ((IC^.PolyCount > 1) and (IC^.More = nil)) then Exit;
  for E := 0 to IC^.PolyCount - 1 do
  begin
    En := OICEntry(IC, E);
    if not OEntryOk(En) or (En^.Depth < 1) then Exit(VUndefined);
    V := En^.Shape^.Proto;
    for D := 0 to En^.Depth - 1 do
    begin
      if not IsObject(V) then Exit(VUndefined);
      O := ObjOf(V);
      if O^.Shape <> En^.Holder[D] then Exit(VUndefined);
      V := O^.Shape^.Proto;
    end;
    V := GetSlot(O, En^.Slot);
    if (E > 0) and (V <> Result) then Exit(VUndefined);
    Result := V;
  end;
end;

{ the slot get-IC entry E names of receiver V (of E's shape), along its prototypes as far as their shapes are E's
  holders (VUndefined when one is not) }
function OHolderSlot(V: TValue; E: PICEntry): TValue;
var O: PObj; D: Integer;
begin
  Result := VUndefined;
  O := ObjOf(V);
  for D := 0 to E^.Depth - 1 do
  begin
    if not IsObject(O^.Shape^.Proto) then Exit;
    O := ObjOf(O^.Shape^.Proto);
    if O^.Shape <> E^.Holder[D] then Exit;
  end;
  Result := GetSlot(O, E^.Slot);
end;

{ whether template T's code from PC W + 1 to PC K is entered only by falling through from W: no jump outside it
  (nor a handler) targets it }
function OSingleEntry(T: PFuncTemplate; W, K: Integer): Boolean;
var J, Tg: Integer; Op: TOp;
begin
  Result := False;
  if not T^.NoHandlers then Exit;
  for J := 0 to T^.CodeLen - 1 do
  begin
    Op := InsOp(T^.Code[J]);
    if (Op = opJmp) or OIsCondJump(Op) or (Op in [opIterNext, opIterUnpack, opAsyncIterReturn]) then
    begin
      Tg := J + 1 + Integer(SarInt64(Int64(T^.Code[J]), 40));
      if (Tg > W) and (Tg <= K) and not ((J > W) and (J < K)) then Exit;
    end;
  end;
  Result := True;
end;

{ the instruction before K that last wrote register R on every path to K (-1 none found): straight-line code, or
  past branches when the code from the writer to K is entered only through the writer }
function OWriterOfEx(K, R: Integer; out NewSite: Integer): Integer;
var P, N: Integer; I: QWord; Op: TOp; Rd: array[0..63] of Integer; NR, WF, WT: Integer; Crossed: Boolean;
  function Found(W: Integer): Integer;
  begin
    if Crossed and ((OVTpl[W] <> OVTpl[K]) or (OVFrame[W] <> OVFrame[K]) or
       not OSingleEntry(OVTpl[K], OVPC[W], OVPC[K])) then Result := -1
    else Result := W;
  end;
begin
  Result := -1;
  NewSite := -1;
  P := K - 1;
  N := 0;
  Crossed := False;
  while (P >= 0) and (N < 32) do
  begin
    I := OIns(P);
    Op := OOpOf(I);
    if OVRole[P] = 1 then
    begin
      { an inlined call's guard: the registers as the caller set them up before its call }
      if Crossed then Exit;
      P := OSites[OVSite[P]].VCall - 1;
      Inc(N);
      Continue;
    end;
    if OVRole[P] = 3 then
    begin
      { an inlined call: the callee writes its result register and its frame's (an inlined new's result: its
        site, NewSite) }
      if R >= OSites[OVSite[P]].A then
      begin
        if (R = OSites[OVSite[P]].A) and (OVSite[P] >= 0) and OSites[OVSite[P]].IsNew and (Found(P) >= 0) then
          NewSite := OVSite[P];
        Exit;
      end;
      Dec(P);
      Inc(N);
      Continue;
    end;
    if (Op = opJmp) or OIsCondJump(Op) then
    begin
      Crossed := True;
      Dec(P);
      Inc(N);
      Continue;
    end;
    if (Op = opGetMethod) and ((OA(I) = R) or (OA(I) + 1 = R)) then Exit(Found(P));
    if OWrites(I) = R then Exit(Found(P));
    if OEmbedSets(I, Rd, NR, WF, WT) and (WF >= 0) and (R >= WF) and (R <= WT) then Exit;
    Dec(P);
    Inc(N);
  end;
end;

function OWriterOf(K, R: Integer): Integer;
var S: Integer;
begin
  Result := OWriterOfEx(K, R, S);
end;

{ the method a get IC names for receivers whose prototype is Proto (an inlined new's object: its class's
  prototype), along those receivers' prototypes, when every such entry agrees (VUndefined when none does, or one
  is the receiver's own property) }
function OICMethodForProto(IC: PPropIC; Proto: TValue): TValue;
var E, D: Integer; En: PICEntry; O: PObj; V: TValue;
begin
  Result := VUndefined;
  if (IC^.PolyCount < 1) or (IC^.PolyCount > 4) or ((IC^.PolyCount > 1) and (IC^.More = nil)) then Exit;
  for E := 0 to IC^.PolyCount - 1 do
  begin
    En := OICEntry(IC, E);
    if not OEntryOk(En) or (En^.Shape^.Proto <> Proto) then Continue;
    if En^.Depth < 1 then Exit(VUndefined);
    V := Proto;
    O := nil;
    for D := 0 to En^.Depth - 1 do
    begin
      if not IsObject(V) then Exit(VUndefined);
      O := ObjOf(V);
      if O^.Shape <> En^.Holder[D] then Exit(VUndefined);
      V := O^.Shape^.Proto;
    end;
    V := GetSlot(O, En^.Slot);
    if (Result <> VUndefined) and (V <> Result) then Exit(VUndefined);
    Result := V;
  end;
end;

{ whether inline site S's callee code may write register R, for R from its this up 64 registers (any other, or
  a callee whose code is not all in place yet: True). The mask is built once from its own instructions: the calls
  inlined in it come after them and write only from their callee register up, which the call instruction (or the
  role-3 jump that replaces it) already marks; an instruction the scan does not know writes every register }
function OSiteWrites(S, R: Integer): Boolean;
var P, NR, WF, WT, B, J: Integer; I: QWord; W: QWord; Rd: array[0..63] of Integer;
  procedure Mark(F, T: Integer);
  begin
    if F < B then F := B;
    if T > B + 63 then T := B + 63;
    if T < F then Exit;
    if T - F = 63 then W := High(QWord)
    else W := W or (((QWord(1) shl (T - F + 1)) - 1) shl (F - B));
  end;
begin
  Result := True;
  if OSites[S].BodyEnd < 0 then Exit;
  B := OSites[S].A + 1;
  if not OSites[S].WrKnown then
  begin
    W := 0;
    for P := OSites[S].Guard + 1 to OSites[S].BodyEnd - 1 do
    begin
      if OVFrame[P] <> S then Continue;
      I := OIns(P);
      if OVRole[P] = 3 then Mark(OSites[OVSite[P]].A, B + 63)
      else if (OOpOf(I) in [opJmp, opNop]) or OIsCondJump(OOpOf(I)) then Continue
      else if not OEmbedSets(I, Rd, NR, WF, WT) then begin W := High(QWord); Break; end
      else if WF >= 0 then Mark(WF, WT);
    end;
    OSites[S].Wr := W;
    OSites[S].WrKnown := True;
  end;
  J := R - B;
  Result := (J < 0) or (J > 63) or (((OSites[S].Wr shr J) and 1) <> 0);
end;

{ what register R holds at instruction K, as far as the frame now and the inline caches tell: the value of a
  move's source, of a cached own data property of such a value, of a cached global, else the register's value
  now (Depth bounds the walk). A speculation only: the code checks what it relies on }
{ the inline site of the new whose result register R holds at virtual PC K (through moves), else -1 }
function ONewSiteOf(K, R: Integer): Integer;
var S, J, W, F: Integer;
begin
  Result := -1;
  { (through the moves that carry it to the call's this, and from an inlined callee's this or argument that its
    code does not write to what its call site passes, as OSpecValue follows them) }
  for J := 0 to 7 do
  begin
    W := OWriterOfEx(K, R, S);
    if W >= 0 then
    begin
      if OOpOf(OIns(W)) <> opMov then Exit;
      K := W;
      R := OB_(OIns(W));
      Continue;
    end;
    if S >= 0 then Exit(S);
    F := OVFrame[K];
    if (F < 0) or (OSites[F].VCall < 0) or (R <= OSites[F].A) or (R > OSites[F].A + 1 + OSites[F].Tc^.NumParams) or
       OSiteWrites(F, R) then Exit;
    K := OSites[F].VCall;
  end;
end;

{ the method get IC IC names at virtual PC K for a receiver in register R that an inlined new just made (new
  Color(...).limit(): its class's prototype's method, of any length, which the inlined call's guard checks), else
  VUndefined }
function ONewProtoMethod(K, R: Integer; IC: PPropIC): TValue;
var S: Integer; T: PFuncTemplate;
begin
  Result := VUndefined;
  S := ONewSiteOf(K, R);
  if S < 0 then Exit;
  T := OSites[S].Tc;
  if (T = nil) or (T^.CtorRootShape = nil) then Exit;
  Result := OICMethodForProto(IC, PShape(T^.CtorRootShape)^.Proto);
end;

function OSpecValue(Fr: PFrame; K, R, Depth: Integer): TValue;
var P, D, S: Integer; I: QWord; IC: PPropIC; O: PObj; V: TValue;
begin
  Result := VStack[Fr^.Base + R];
  if Depth > 4 then Exit;
  P := OWriterOf(K, R);
  if P < 0 then
  begin
    { an inlined callee's this or argument (the walk back stops at the callee's loops), when nothing in it writes
      that register: what its call site passes (this.score(x) in a loop of an inlined heap method) }
    S := OVFrame[K];
    if (S >= 0) and (OSites[S].VCall >= 0) and (R > OSites[S].A) and
       (R <= OSites[S].A + 1 + OSites[S].Tc^.NumParams) and not OSiteWrites(S, R) then
    begin
      D := R - (OSites[S].A + 1);
      if (D <= High(OSites[S].PV)) and ((OSites[S].PVKnown and (1 shl D)) <> 0) then Exit(OSites[S].PV[D]);
      Result := OSpecValue(Fr, OSites[S].VCall, R, Depth + 1);
      { (kept from a query that had the whole depth bound to spend) }
      if (D <= High(OSites[S].PV)) and (Depth = 0) then
      begin
        OSites[S].PV[D] := Result;
        OSites[S].PVKnown := OSites[S].PVKnown or (1 shl D);
      end;
    end;
    Exit;
  end;
  I := OIns(P);
  case OOpOf(I) of
    opMov: Result := OSpecValue(Fr, P, OB_(I), Depth + 1);
    opGetProp:
      begin
        IC := @OVTpl[P]^.ICs[OCU(I)];
        V := OSpecValue(Fr, P, OB_(I), Depth + 1);
        if IsObject(V) then
        begin
          D := OEntryFor(IC, ObjOf(V)^.Shape);
          if D >= 0 then Exit(OHolderSlot(V, OICEntry(IC, D)));
          if (ObjOf(V)^.Shape = IC^.Poly0.Shape) and (OAccFold(IC) <> nil) then
            { a trivial getter's (OAccFold): the receiver's property it returns }
            Exit(GetSlot(ObjOf(V), OAccFold(IC)^.TrivGetIC^.Poly0.Slot));
        end;
        { the receiver not known (deeper than the walk goes: this.data.getFloat64(...) in a method inlined in a
          loop over its receivers): the data property every entry names on the prototypes, a native method, when
          they agree (what reads it as a callee checks it), or a function of a short template (a small method:
          Havlak's, CD's and raytrace's). A longer one is not taken: compiling the larger regions that inline it
          costs more than the calls save (DeltaBlue) }
        V := OICProtoMethod(IC);
        if IsObject(V) and ((ObjOf(V)^.OKind = okNative) or ((ObjOf(V)^.OKind = okFunction) and
           (PFuncTemplate(ObjOf(V)^.Native)^.CodeLen <= OPT_PROTO_TPL_MAX))) then Result := V
        else if IsObject(V) and (ObjOf(V)^.OKind = okFunction) then
        begin
          { a longer one when an inlined new made the receiver: its class's }
          V := ONewProtoMethod(P, OB_(I), IC);
          if V <> VUndefined then Result := V;
        end;
      end;
    opGetGlobal:
      begin
        IC := @OVTpl[P]^.ICs[OCU(I)];
        O := ObjOf(GlobalObj);
        if (IC^.Shape = nil) or (IC^.Shape <> O^.Shape) then Exit;
        Result := GetSlot(O, IC^.Slot);
      end;
    opGetUpv:
      begin
        { the frame's closure's upvalue now (open: its register's value); an inlined callee's closure as its call
          site speculates it }
        if OVFrame[P] >= 0 then
        begin
          if OSites[OVFrame[P]].VCall < 0 then Exit;
          V := OSpecValue(Fr, OSites[OVFrame[P]].VCall, OSites[OVFrame[P]].A, Depth + 1);
        end
        else V := Fr^.Closure;
        if not IsObject(V) or not IsPtr(ObjOf(V)^.Aux2) then Exit;
        V := PValueArray(PtrOf(ObjOf(V)^.Aux2))^.Data[InsUpv(I)];
        if not IsPtr(V) then Exit;
        if PUpval(PtrOf(V))^.StackIndex >= 0 then Result := VStack[PUpval(PtrOf(V))^.StackIndex]
        else Result := PUpval(PtrOf(V))^.Value;
      end;
    opGetMethod:
      begin
        { this: the receiver; the method: the cached data property along the receiver's prototypes }
        V := OSpecValue(Fr, P, OB_(I), Depth + 1);
        if R = OA(I) + 1 then begin Result := V; Exit; end;
        IC := @OVTpl[P]^.ICs[OCU(I)];
        if IsObject(V) then D := OEntryFor(IC, ObjOf(V)^.Shape) else D := -1;
        if D >= 0 then Result := OHolderSlot(V, OICEntry(IC, D))
        else
        begin
          { the receiver not known (a call's result: dst.dot(w) after dst := Vector.subtract(...)): the method every
            entry names on the prototypes, when they agree (the inlined call's guard checks the callee) }
          V := OICProtoMethod(IC);
          if V = VUndefined then V := ONewProtoMethod(P, OB_(I), IC);
          if V <> VUndefined then Result := V;
        end;
      end;
  end;
end;

{ whether register R tested for truthiness at K is likely a pointer: not a boolean an operator gave, and its value as
  OSpecValue speculates it, or, read from an array's elements, the first element that array holds now (the frame's
  own value of an inlined callee's register may be one of another call) }
function OTruthyPtr(K, R: Integer): Boolean;
var V: TValue; P, J, N: Integer; I: QWord; A: PValueArray;
begin
  Result := False;
  if OSpecFr = nil then Exit;
  P := OWriterOf(K, R);
  N := 0;
  while (P >= 0) and (OOpOf(OIns(P)) = opMov) and (N < 4) do
  begin
    P := OWriterOf(P, OB_(OIns(P)));
    Inc(N);
  end;
  if (P >= 0) and (OOpOf(OIns(P)) in [opNot, opEq, opNe, opSEq, opSNe, opLt, opLe, opGt, opGe, opIn, opInstanceof]) then
    Exit;
  V := OSpecValue(OSpecFr, K, R, 0);
  if IsPtr(V) then Exit(True);
  if (P < 0) or (OOpOf(OIns(P)) <> opGetElem) then Exit;
  I := OIns(P);
  V := OSpecValue(OSpecFr, P, OB_(I), 0);
  if not IsObject(V) or (ObjOf(V)^.Elements = nil) then Exit;
  A := ObjOf(V)^.Elements;
  N := A^.Len;
  if N > 16 then N := 16;
  for J := 0 to N - 1 do
    if A^.Data[J] <> VHole then Exit(IsPtr(A^.Data[J]));
end;

{ the native call instruction K calls as far as OSpecValue tells (nil none) }
function OCallNative(Fr: PFrame; K: Integer): Pointer;
var V: TValue;
begin
  Result := nil;
  V := OSpecValue(Fr, K, OA(OIns(K)), 0);
  if IsObject(V) and (ObjOf(V)^.OKind = okNative) then Result := ObjOf(V)^.Native;
end;

{ an instruction with the given fields }
function OMk(Op: TOp; A, B: Integer; C: Int64): QWord;
begin
  Result := QWord(Ord(Op)) or (QWord(A and $FFFF) shl 8) or (QWord(B and $FFFF) shl 24) or ((QWord(C) and $FFFFFF) shl 40);
end;

{ the instructions an inlined callee may have (each one the tier takes natively, or the call is not inlined; a
  call only inlined in turn or a Math native's) }
function OInlOk(Op: TOp): Boolean;
begin
  case Op of
    opNop, opMov, opLoadK, opLoadI, opLoadUndef, opLoadNull, opLoadTrue, opLoadFalse, opLoadHole,
    opAdd, opSub, opMul, opDiv, opMod, opPow, opBitAnd, opBitOr, opBitXor, opShl, opShr, opUShr,
    opAddI, opSubI, opIncI, opBitAndI, opBitOrI, opBitXorI, opShlI, opShrI, opUShrI,
    opNeg, opBitNot, opNot, opToNum, opToNumeric, opEq, opNe, opSEq, opSNe, opLt, opLe, opGt, opGe,
    opJmp, opJT, opJF, opJNullish, opJNotNullish, opJUndef, opJNotUndef, opJNLt, opJNLe, opJNGt, opJNGe,
    opJNSEq, opJSEq, opGetProp, opSetProp, opGetElem, opSetElem, opGetLength, opGetGlobal, opGetMethod, opRet,
    opRetUndef, opCall, opNew, opNewObj, opDefProp, opDefField, opGetUpv, opCheckHole, opTypeof, opThrow,
    opThrowConst: Result := True;
  else Result := False;
  end;
end;

{ callee instruction I inlined: its registers Off up (its frame's place), a jump's offset for the two virtual
  instructions each callee instruction takes }
function ORemap(I: QWord; Off: Integer): QWord;
var Op: TOp; A, B, CU, C: Integer;
begin
  Op := OOpOf(I); A := OA(I); B := OB_(I); CU := OCU(I); C := OC(I);
  case Op of
    opMov, opNeg, opBitNot, opNot, opToNum, opToNumeric, opAddI, opSubI, opIncI, opBitAndI, opBitOrI, opBitXorI,
    opShlI, opShrI, opUShrI, opGetProp, opGetLength, opSetProp, opGetMethod, opTypeof: Result := OMk(Op, A + Off, B + Off, CU);
    opThrow: Result := OMk(Op, A + Off, B, CU);
    opAdd, opSub, opMul, opDiv, opMod, opPow, opBitAnd, opBitOr, opBitXor, opShl, opShr, opUShr, opEq, opNe, opSEq,
    opSNe, opLt, opLe, opGt, opGe, opGetElem, opSetElem: Result := OMk(Op, A + Off, B + Off, CU + Off);
    opLoadK, opLoadI, opLoadUndef, opLoadNull, opLoadTrue, opLoadFalse, opLoadHole, opGetGlobal, opCall, opNew, opNewObj,
    opGetUpv:
      Result := OMk(Op, A + Off, B, CU);
    opDefProp, opDefField: Result := OMk(Op, A + Off, B + Off, CU);
    opJmp: Result := OMk(Op, A, B, 2 * C + 1);
    opJT, opJF, opJNullish, opJNotNullish, opJUndef, opJNotUndef: Result := OMk(Op, A + Off, B, 2 * C + 1);
    opCheckHole: Result := OMk(Op, A + Off, B, CU);
    opJNLt, opJNLe, opJNGt, opJNGe, opJNSEq, opJSEq: Result := OMk(Op, A + Off, B + Off, 2 * C + 1);
  else Result := I;
  end;
end;

{ cpuid leaf 1's ecx (bit 19: SSE4.1, roundsd; 27: OSXSAVE; 28: AVX) }
function OCpuidEcx1: Cardinal; assembler; nostackframe;
asm
  pushq %rbx
  movl $1, %eax
  cpuid
  movl %ecx, %eax
  popq %rbx
end;

{ XCR0's low half (bits 1 and 2: the OS saves XMM and YMM state); only with OSXSAVE }
function OXcr0: Cardinal; assembler; nostackframe;
asm
  xorl %ecx, %ecx
  xgetbv
end;

{ the OptMathFns entry the call at virtual PC K calls, as its inline caches name it (-1 none) }
function OMathIndex(Fr: PFrame; K: Integer): Integer;
var Code: Pointer; R: Integer;
begin
  Result := -1;
  if (OOpOf(OIns(K)) <> opCall) or ((OFb(K) and ofbProp) <> 0) then Exit;
  Code := OCallNative(Fr, K);
  if Code = nil then Exit;
  for R := 0 to High(OptMathFns) do
    if (OptMathFns[R] <> nil) and (Code = OptMathFns[R]) and (OB_(OIns(K)) = OMathArgc(R)) and
       ((OSse41 = 1) or (R in [0, 3, 5, 6])) then Exit(R);
end;

{ the call at virtual PC K as its inline caches name its callee: 1 DataView.prototype.getFloat64 given an index and
  littleEndian, 2 setFloat64 given an index, a value and littleEndian (onDVF64), else 0 }
function ODVIndex(Fr: PFrame; K: Integer): Integer;
var Code: Pointer;
begin
  Result := 0;
  if (OOpOf(OIns(K)) <> opCall) or ((OFb(K) and ofbProp) <> 0) then Exit;
  Code := OCallNative(Fr, K);
  if Code = nil then Exit;
  if (Code = JitDVGetF64Fn) and (OB_(OIns(K)) = 2) then Result := 1
  else if (Code = JitDVSetF64Fn) and (OB_(OIns(K)) = 3) then Result := 2;
end;

{ whether template T can be inlined at all: a plain function small enough whose every instruction the tier
  takes natively }
function OInlEligible(T: PFuncTemplate; ForNew: Boolean): Boolean;
var Q: Integer;
begin
  Result := False;
  { (an arrow reads its this, arguments and new.target through upvalues, never its frame's this register: inlined
    like a strict function, but never as a constructor) }
  if (T^.CodeLen = 0) or (T^.CodeLen > OPT_INLINE_MAX) or not T^.FastCall or T^.IsGenerator or
     T^.IsAsync or (T^.IsArrow and ForNew) or T^.IsDerived or not T^.NoCaptures or not T^.NoHandlers or
     (T^.ArgsReg >= 0) or (T^.RestReg >= 0) or T^.TopLevel then Exit;
  if (T^.FieldInit <> nil) and not ForNew then Exit;
  if ForNew and (T^.FieldInit <> nil) then
  begin
    { a field initializer inlined too: XPushFieldInit's cache of where the constructor holds it, no calls }
    if (T^.FIShape <> T^.CtorFnShape) or (T^.FISlot < 0) or (T^.FieldInit = T) or
       not OInlEligible(T^.FieldInit, False) then Exit;
    for Q := 0 to T^.FieldInit^.CodeLen - 1 do
      if InsOp(T^.FieldInit^.Code[Q]) in [opCall, opNew] then Exit;
  end;
  if ForNew then
  begin
    { a base constructor whose new object XFastNew's caches describe, returning that object }
    if (T^.IsMethod and not T^.IsClassCtor) or (T^.CtorRootShape = nil) or (T^.CtorFnShape = nil) or
       PShape(T^.CtorRootShape)^.IsDict or (Max(4, T^.ExpectedProps) > 16) then Exit;
    for Q := 0 to T^.CodeLen - 1 do
      if (InsOp(T^.Code[Q]) = opRet) and (InsA(T^.Code[Q]) <> 0) then Exit;
  end
  else if T^.IsClassCtor then Exit;
  { a bytecode file's code with instructions that trust a register's kind: those run checked, in the interpreter }
  if T^.Trusting or ((T^.FieldInit <> nil) and T^.FieldInit^.Trusting) then Exit;
  for Q := 0 to T^.CodeLen - 1 do
    if not OInlOk(InsOp(T^.Code[Q])) then Exit;
  Result := True;
end;

{ the template the call at virtual PC K (made by inlined site Par's callee, -1 the template's own code) calls when
  it can be inlined there (nil none): the target OSpecValue names, a plain function small enough whose every
  instruction the tier takes natively, not one of the calls it is inlined in }
{ the template the call at virtual PC K (made by inlined site Par's callee, -1 the template's own code) runs when
  its callee is V and it can be inlined there (nil none) }
{ whether template T's code may read its this (register 0): the instructions an inlined callee has (OInlOk), each
  operand that is a register read checked; any other instruction counts as one that does }
function OReadsThis(T: PFuncTemplate): Boolean;
var K, J: Integer; I: QWord;
begin
  Result := True;
  for K := 0 to T^.CodeLen - 1 do
  begin
    I := T^.Code[K];
    case OOpOf(I) of
      opNop, opLoadK, opLoadI, opLoadUndef, opLoadNull, opLoadTrue, opLoadFalse, opLoadHole, opJmp, opGetGlobal,
      opGetUpv, opRetUndef, opThrowConst, opNewObj: ;
      opMov, opNeg, opBitNot, opNot, opToNum, opToNumeric, opAddI, opSubI, opIncI, opBitAndI, opBitOrI, opBitXorI,
      opShlI, opShrI, opUShrI, opGetProp, opGetLength, opGetMethod, opTypeof:
        if OB_(I) = 0 then Exit;
      opAdd, opSub, opMul, opDiv, opMod, opPow, opBitAnd, opBitOr, opBitXor, opShl, opShr, opUShr, opEq, opNe, opSEq,
      opSNe, opLt, opLe, opGt, opGe, opGetElem:
        if (OB_(I) = 0) or (OCU(I) = 0) then Exit;
      opJT, opJF, opJNullish, opJNotNullish, opJUndef, opJNotUndef, opCheckHole, opRet, opThrow:
        if OA(I) = 0 then Exit;
      opJNLt, opJNLe, opJNGt, opJNGe, opJNSEq, opJSEq, opSetProp, opDefProp, opDefField:
        if (OA(I) = 0) or (OB_(I) = 0) then Exit;
      opSetElem:
        if (OA(I) = 0) or (OB_(I) = 0) or (OCU(I) = 0) then Exit;
      opCall, opNew:
        for J := OA(I) to OA(I) + 1 + OB_(I) do if J = 0 then Exit;
    else Exit;
    end;
  end;
  Result := False;
end;

{ ---- the closures inlined calls' guards compare with: weak cells outside the heap, never moved (machine code
  holds their addresses) and freed with the engine once that code is unmapped (OptReleaseCells). A collection updates
  a closure that moved out of the nursery and puts OPT_CELL_DEAD in place of one that died, which no register ever
  holds (a guard on it always fails) ---- }

const
  OPT_CELL_CHUNK = 256;
  OPT_CELLS_MAX = 16384;
  OPT_CELL_DEAD = TAG_PTR or 8;

type
  TOptCellChunk = array[0..OPT_CELL_CHUNK - 1] of TValue;
  POptCellChunk = ^TOptCellChunk;

threadvar
  { the engine's cells, the first OptCellCount of these chunks (OptReleaseCells frees them) }
  OptCellChunks: array of POptCellChunk;
  OptCellCount: Integer;

{ frees the engine's closure cells, once the machine code that holds their addresses is unmapped }
procedure OptReleaseCells;
var I: Integer;
begin
  for I := 0 to High(OptCellChunks) do Dispose(OptCellChunks[I]);
  OptCellChunks := nil;
  OptCellCount := 0;
end;

procedure OptCellsHook;
var C: Integer; P: Pointer; Cell: PValue;
begin
  for C := 0 to OptCellCount - 1 do
  begin
    Cell := @OptCellChunks[C div OPT_CELL_CHUNK]^[C mod OPT_CELL_CHUNK];
    if Cell^ = OPT_CELL_DEAD then Continue;
    P := PtrOf(Cell^);
    if GCSurvives(P) then Cell^ := MkPtr(P) else Cell^ := OPT_CELL_DEAD;
  end;
end;

{ a cell holding closure V (one already made for it, else a new one); nil past OPT_CELLS_MAX }
function OptCellFor(V: TValue): PValue;
var C: Integer; Chunk: POptCellChunk;
begin
  for C := 0 to OptCellCount - 1 do
    if OptCellChunks[C div OPT_CELL_CHUNK]^[C mod OPT_CELL_CHUNK] = V then
      Exit(@OptCellChunks[C div OPT_CELL_CHUNK]^[C mod OPT_CELL_CHUNK]);
  if OptCellCount >= OPT_CELLS_MAX then Exit(nil);
  if OptCellCount = 0 then AddGCFinalizeHook(@OptCellsHook);
  if OptCellCount div OPT_CELL_CHUNK >= Length(OptCellChunks) then
  begin
    New(Chunk);
    try
      SetLength(OptCellChunks, Length(OptCellChunks) + 1);
    except
      Dispose(Chunk);
      raise;
    end;
    OptCellChunks[High(OptCellChunks)] := Chunk;
  end;
  Result := @OptCellChunks[OptCellCount div OPT_CELL_CHUNK]^[OptCellCount mod OPT_CELL_CHUNK];
  Result^ := V;
  Inc(OptCellCount);
end;

function OInlTargetOf(K, Par: Integer; V: TValue): PFuncTemplate;
var I: QWord; A, P: Integer; O: PObj; T: PFuncTemplate;
begin
  Result := nil;
  I := OIns(K);
  A := OA(I);
  if not IsObject(V) then Exit;
  O := ObjOf(V);
  { (a class constructor only through new) }
  if (O^.OKind <> okFunction) or (((O^.OFlags and 1) <> 0) and (OOpOf(I) <> opNew)) then Exit;
  { an inlined body runs in the region's realm, the current one: another realm's function is the baseline's call
    (which leaves it to the interpreter). The guard's template is one realm's: each realm has its own templates }
  if MultiRealm and (FnRealm(O) <> CurRealm) then Exit;
  T := PFuncTemplate(O^.Native);
  { (an inlined constructor allocates its this inline, past AllocCell: not under GCStress, whose collections and
    GCStressAt's countdown run in AllocCell, as NewObj's inline allocation is not) }
  if (T = OT) or not OInlEligible(T, OOpOf(I) = opNew) or ((OOpOf(I) = opNew) and ((OptAlloc = 0) or GCStress)) then
    Exit;
  if OOpOf(I) = opNew then
  begin
    { the constructor's prototype as its caches have it, in an inline slot }
    if (Pointer(O^.Shape) <> T^.CtorFnShape) or (T^.CtorProtoSlot < 0) or (T^.CtorProtoSlot >= O^.InlineCap) or
       (PShape(T^.CtorRootShape)^.Proto <> GetSlot(O, T^.CtorProtoSlot)) then Exit;
    { its field initializer's closure where XPushFieldInit's cache says, in an inline slot }
    if T^.FieldInit <> nil then
    begin
      if (T^.FISlot >= O^.InlineCap) and
         ((O^.Overflow = nil) or (T^.FISlot - O^.InlineCap >= Integer(O^.Overflow^.Len))) then Exit;
      V := GetSlot(O, T^.FISlot);
      if not IsObject(V) or (ObjOf(V)^.OKind <> okFunction) or (ObjOf(V)^.Native <> Pointer(T^.FieldInit)) then Exit;
    end;
  end;
  P := Par;
  while P >= 0 do
  begin
    if OSites[P].Tc = T then Exit;
    P := OSites[P].Parent;
  end;
  { a sloppy callee given no this would get the global object: only one that never reads its this }
  if (OOpOf(I) = opCall) and not T^.IsStrict and ((OCU(I) and 1) <> 0) and OReadsThis(T) then Exit;
  if A + 1 + T^.MaxRegs > 30000 then Exit;
  Result := T;
end;

function OInlTarget(Fr: PFrame; K, Par: Integer): PFuncTemplate;
var W: Integer;
begin
  Result := nil;
  if (OFb(K) and ofbProp) <> 0 then Exit;
  Result := OInlTargetOf(K, Par, OSpecValue(Fr, K, OA(OIns(K)), 0));
  { an arrow read from a property is each object's own closure (Richards' this.fn(...), a different task's
    function on each call): its guard would fail and drop the region, twice, before the call stays a call }
  if (Result <> nil) and Result^.IsArrow then
  begin
    W := OWriterOf(K, OA(OIns(K)));
    if (W >= 0) and (OOpOf(OIns(W)) in [opGetProp, opGetMethod, opGetElem]) then Result := nil;
  end;
end;

{ whether a callee template an inline guard recorded (XOptNoteCallee) can be inlined at the template's own call K
  (OInlTargetOf's checks that need no closure) }
function OSeenOk(K: Integer; T: PFuncTemplate): Boolean;
var I: QWord;
begin
  I := OIns(K);
  Result := (T <> nil) and (T <> OT) and not T^.IsClassCtor and OInlEligible(T, False) and
    not (not T^.IsStrict and ((OCU(I) and 1) <> 0) and OReadsThis(T)) and (OA(I) + 1 + T^.MaxRegs <= 30000);
end;

{ the templates a method call at virtual PC K runs as its method's polymorphic inline cache tells, each from a
  prototype and inlinable (up to three, N 0 when the cache is not polymorphic or names none) }
procedure OInlTargets(K, Par: Integer; var Ts: array of PFuncTemplate; out N: Integer);
var W, E, D, J: Integer; I: QWord; IC: PPropIC; En: PICEntry; V: TValue; T: PFuncTemplate; Dup: Boolean;
begin
  N := 0;
  { (a failed guard here leaves its target in the cache: the dispatch takes it) }
  if OOpOf(OIns(K)) <> opCall then Exit;
  { the template's own call whose template guard failed too (ofbProp): the callee the frame holds and those its
    guards found (XOptNoteCallee), each behind a test of its template; any other callee the baseline's call }
  if (Par < 0) and (OVRole[K] = 0) and ((OFb(K) and ofbProp) <> 0) and not MultiRealm then
  begin
    T := OInlTargetOf(K, Par, OSpecValue(OSpecFr, K, OA(OIns(K)), 0));
    if T <> nil then begin Ts[0] := T; N := 1; end;
    for E := 0 to High(OInfo^.Seen) do
    begin
      if (OInfo^.Seen[E].At <> K) or (N > High(Ts)) then Continue;
      T := PFuncTemplate(OInfo^.Seen[E].T);
      if not OSeenOk(K, T) then Continue;
      Dup := False;
      for J := 0 to N - 1 do if Ts[J] = T then Dup := True;
      if Dup then Continue;
      Ts[N] := T;
      Inc(N);
    end;
    Exit;
  end;
  W := OWriterOf(K, OA(OIns(K)));
  if W < 0 then Exit;
  I := OIns(W);
  if not (OOpOf(I) in [opGetMethod, opGetProp]) or ((OOpOf(I) = opGetMethod) and (OA(I) <> OA(OIns(K)))) then Exit;
  IC := @OVTpl[W]^.ICs[OCU(I)];
  if (IC^.PolyCount < 2) or (IC^.PolyCount > 4) or (IC^.More = nil) then Exit;
  for E := 0 to IC^.PolyCount - 1 do
  begin
    En := OICEntry(IC, E);
    if (En^.Depth = 0) or not OEntryOk(En) then Continue;
    V := En^.Shape^.Proto;
    Dup := False;
    for D := 0 to En^.Depth - 1 do
    begin
      if not IsObject(V) or (ObjOf(V)^.Shape <> En^.Holder[D]) then begin Dup := True; Break; end;
      if D < En^.Depth - 1 then V := ObjOf(V)^.Shape^.Proto;
    end;
    if Dup then Continue;
    T := OInlTargetOf(K, Par, GetSlot(ObjOf(V), En^.Slot));
    if T = nil then Continue;
    for J := 0 to N - 1 do if Ts[J] = T then Dup := True;
    if Dup or (N > High(Ts)) then Continue;
    Ts[N] := T;
    Inc(N);
  end;
end;

{ whether instruction K uses an inline cache that has never been filled: it has not run (a cold path, an exit
  there a deopt only if it ever does) }
function OColdIC(K: Integer): Boolean;
var IC: PPropIC;
begin
  Result := False;
  case OOpOf(OIns(K)) of
    opGetProp, opGetMethod, opGetLength, opSetProp, opGetGlobal, opDefField:
      begin
        IC := @OVTpl[K]^.ICs[OCU(OIns(K))];
        Result := (IC^.Shape = nil) and (IC^.PolyCount = 0) and (IC^.Poly0.Shape = nil) and (IC^.NewShape = nil);
      end;
  end;
end;

{ the region's virtual instructions: the template's own, then each inlined call's (the call a jump to them): its
  guard, its callee's registers past its arguments undefined (as JitCallStub sets them), the callee's code (two
  virtual instructions each: a return a move into the call's register and a jump back after the call), then the
  calls that callee makes, inlined the same way (each one inlined, or a Math native's, or the outer call is
  not inlined) }
procedure OBuildStream(Fr: PFrame);
var K, Total: Integer; Sig: PtrUInt;
  procedure Add(Code: QWord; Tpl: PFuncTemplate; Pc: Integer; F: PByte; Role: Byte; Site, Frame: Integer);
  begin
    if OVLen >= Length(OVCode) then
    begin
      SetLength(OVCode, OVLen * 2 + 64); SetLength(OVTpl, OVLen * 2 + 64); SetLength(OVPC, OVLen * 2 + 64);
      SetLength(OVFb, OVLen * 2 + 64); SetLength(OVRole, OVLen * 2 + 64); SetLength(OVSite, OVLen * 2 + 64);
      SetLength(OVFrame, OVLen * 2 + 64);
    end;
    OVCode[OVLen] := Code; OVTpl[OVLen] := Tpl; OVPC[OVLen] := Pc; OVFb[OVLen] := F;
    OVRole[OVLen] := Role; OVSite[OVLen] := Site; OVFrame[OVLen] := Frame;
    Inc(OVLen);
  end;
  { the call at virtual PC VC (made by site Par's callee) inlined: True, or False with nothing added }
  function InlineAt(VC, Par: Integer): Boolean; forward;
  { the call at virtual PC VC (made by site Par's callee) inlined as a call of T: its site S, or False with nothing
    added }
  function InlineOne(VC, Par: Integer; T: PFuncTemplate; out S: Integer; Thread: Boolean): Boolean;
  var R, S2, Off, Argc, Flag, Len0, Sites0, Total0, FbBase, FiFb, AFi, Ret, NFix, J: Integer; I: QWord; V: TValue;
    FI: PFuncTemplate; Sig0: PtrUInt; Fix: array of Integer;
    { site S's callee T's code at Off (two virtual instructions each): a return a move into register Off - 1 (a
      constructor's: its this) and a jump to Ret (-1: to a place patched later, listed in Fix), then the calls
      it makes inlined in turn (False: one that must be cannot) }
    function Body(S: Integer; T: PFuncTemplate; Off, Ret, FbBase: Integer): Boolean;
    var Q, Bb, V: Integer; I: QWord;
      procedure Back(Q, V: Integer);
      begin
        if Ret >= 0 then Add(OMk(opJmp, 0, 0, Ret - (V + 2)), T, Q, OTplFb(T) + Q, 2, S, S)
        else
        begin
          if NFix >= Length(Fix) then SetLength(Fix, NFix * 2 + 8);
          Fix[NFix] := OVLen;
          Inc(NFix);
          Add(OMk(opJmp, 0, 0, 0), T, Q, OTplFb(T) + Q, 2, S, S);
        end;
      end;
    begin
      Result := False;
      Bb := OVLen;
      for Q := 0 to T^.CodeLen - 1 do
      begin
        I := T^.Code[Q];
        V := Bb + 2 * Q;
        case OOpOf(I) of
          opRet:
            begin
              Add(OMk(opMov, Off - 1, OA(I) + Off, 0), T, Q, OTplFb(T) + Q, 2, S, S);
              Back(Q, V);
            end;
          opRetUndef:
            begin
              if OSites[S].IsNew then Add(OMk(opMov, Off - 1, Off, 0), T, Q, OTplFb(T) + Q, 2, S, S)
              else Add(OMk(opLoadUndef, Off - 1, 0, 0), T, Q, OTplFb(T) + Q, 2, S, S);
              Back(Q, V);
            end;
        else
          begin
            Add(ORemap(I, Off), T, Q, OTplFb(T) + Q, 2, S, S);
            Add(OMk(opNop, 0, 0, 0), T, Q, OTplFb(T) + Q, 2, S, S);
          end;
        end;
      end;
      if Off + T^.MaxRegs > ORegs then ORegs := Off + T^.MaxRegs;
      OSites[S].BodyEnd := OVLen;
      { the callee's calls: each inlined in turn, or a Math native's, or the baseline's call embedded (whose callee
        sees the inlined frames through the frame's inline descriptor, InlinedFrameCount) }
      for Q := 0 to T^.CodeLen - 1 do
        if (OOpOf(T^.Code[Q]) in [opCall, opNew]) and (OMathIndex(Fr, Bb + 2 * Q) < 0) then InlineAt(Bb + 2 * Q, S);
      Result := True;
    end;
    procedure NewSite(out S: Integer);
    begin
      if OSiteCount >= Length(OSites) then SetLength(OSites, OSiteCount * 2 + 8);
      S := OSiteCount;
      Inc(OSiteCount);
      OSites[S].D := nil; OSites[S].IsNew := False; OSites[S].IsFI := False; OSites[S].FiSite := -1;
      OSites[S].Cell := nil; OSites[S].WrKnown := False; OSites[S].PVKnown := 0; OSites[S].BodyEnd := -1;
    end;
    procedure Undo;
    begin
      OVLen := Len0; OSiteCount := Sites0; Total := Total0; Sig := Sig0;
    end;
  begin
    Result := False;
    NFix := 0;
    S := -1;
    if Total + T^.CodeLen + 1 > OPT_INLINE_TOTAL then Exit;
    Len0 := OVLen; Sites0 := OSiteCount; Total0 := Total; Sig0 := Sig;
    FbBase := Total;
    Inc(Total, T^.CodeLen + 1);
    Sig := Sig * 31 + PtrUInt(T) + PtrUInt(FbBase);
    I := OIns(VC);
    Argc := OB_(I);
    if OOpOf(I) = opNew then Flag := 0 else Flag := OCU(I) and 1;
    Off := OA(I) + 1;
    if Par < 0 then Ret := VC + 1 else Ret := VC + 2;
    NewSite(S);
    OSites[S].VCall := VC; OSites[S].A := OA(I); OSites[S].Argc := Argc; OSites[S].Flag := Flag;
    OSites[S].Tc := T; OSites[S].Parent := Par; OSites[S].Q := OVPC[VC]; OSites[S].Ret := Ret;
    OSites[S].IsNew := OOpOf(I) = opNew;
    { a call whose callee was one closure of T so far (no failed guard of it said otherwise): the guard compares
      with that closure }
    if (OFb(VC) and ofbTagCmp) = 0 then
    begin
      V := OSpecValue(Fr, VC, OA(I), 0);
      if not OSites[S].IsNew then
      begin
        if IsObject(V) and (ObjOf(V)^.OKind = okFunction) and (ObjOf(V)^.Native = Pointer(T)) and
          ((ObjOf(V)^.OFlags and 1) = 0) then OSites[S].Cell := OptCellFor(V);
      end
      { a constructor too, when its prototype is a read-only, non-configurable data property in an inline slot
        (a class's): that closure keeping its shape keeps its prototype and its field initializer (an internal
        read-only slot), so its guard checks only the closure and its shape }
      else if IsObject(V) and (ObjOf(V)^.OKind = okFunction) and (ObjOf(V)^.Native = Pointer(T)) and
        (Pointer(ObjOf(V)^.Shape) = T^.CtorFnShape) and (T^.CtorProtoSlot >= 0) and
        (T^.CtorProtoSlot < ObjOf(V)^.InlineCap) and (T^.CtorProtoSlot < ObjOf(V)^.Shape^.Count) and
        ((ObjOf(V)^.Shape^.PFlags[T^.CtorProtoSlot] and (pfWritable or pfConfigurable or pfAccessor)) = 0) and
        (PShape(T^.CtorRootShape)^.Proto = GetSlot(ObjOf(V), T^.CtorProtoSlot)) then
        OSites[S].Cell := OptCellFor(V);
    end;
    OSites[S].Room := 1 + T^.MaxRegs;
    if Par < 0 then begin OSites[S].K := VC; OSites[S].Depth := 0; end
    else begin OSites[S].K := OSites[Par].K; OSites[S].Depth := OSites[Par].Depth + 1; end;
    OSites[S].Guard := OVLen;
    { the guard: the call as its caller makes it (a failed guard resumes there) }
    Add(I, OVTpl[VC], OVPC[VC], OVFb[VC], 1, S, OVFrame[VC]);
    if Flag = 1 then Add(OMk(opLoadUndef, Off, 0, 0), T, 0, OTplFb(T), 2, S, S);
    for R := 1 + Min(Argc, T^.NumParams) to T^.MaxRegs - 1 do
      Add(OMk(opLoadUndef, Off + R, 0, 0), T, 0, OTplFb(T), 2, S, S);
    if OSites[S].IsNew and (T^.FieldInit <> nil) then
    begin
      { (the constructor object's inline capacity: where its field initializer's slot is) }
      OSites[S].FnCap := ObjOf(OSpecValue(Fr, VC, OA(OIns(VC)), 0))^.InlineCap;
      { the class's field initializer first, on this (as XPushFieldInit runs it: a frame of its own above the
        constructor's registers and arguments, the constructor at PC 0 after it); its closure put in register
        AFi by the constructor's guard }
      FI := T^.FieldInit;
      if (OSites[S].Depth + 1 >= OPT_INLINE_DEPTH) or (Total + FI^.CodeLen + 1 > OPT_INLINE_TOTAL) then
      begin
        Undo;
        Exit;
      end;
      FiFb := Total;
      Inc(Total, FI^.CodeLen + 1);
      Sig := Sig * 31 + PtrUInt(FI) + PtrUInt(FiFb);
      AFi := Off + Max(T^.MaxRegs, Argc + 1);
      OSites[S].Room := (AFi - OSites[S].A) + 1 + FI^.MaxRegs;
      NewSite(S2);
      OSites[S2].VCall := -1; OSites[S2].A := AFi; OSites[S2].Argc := 0; OSites[S2].Flag := 0;
      OSites[S2].Tc := FI; OSites[S2].Parent := S; OSites[S2].Q := -1; OSites[S2].Ret := -1;
      OSites[S2].IsFI := True; OSites[S2].Room := 1 + FI^.MaxRegs;
      OSites[S2].K := OSites[S].K; OSites[S2].Depth := OSites[S].Depth + 1;
      OSites[S2].Guard := OVLen;
      OSites[S].FiSite := S2;
      Add(OMk(opNop, 0, 0, 0), T, 0, OTplFb(T), 1, S2, S);
      Add(OMk(opMov, AFi + 1, Off, 0), FI, 0, OTplFb(FI), 2, S2, S2);
      for R := 1 to FI^.MaxRegs - 1 do Add(OMk(opLoadUndef, AFi + 1 + R, 0, 0), FI, 0, OTplFb(FI), 2, S2, S2);
      if not Body(S2, FI, AFi + 1, -1, FiFb) then begin Undo; Exit; end;
      { its returns: to the constructor's code }
      for J := 0 to NFix - 1 do OVCode[Fix[J]] := OMk(opJmp, 0, 0, OVLen - (Fix[J] + 1));
    end;
    { a polymorphic call's target (Thread) whose result the region's own next instruction tests (a jump-if on the
      call's register): its returns to a copy of that test, then on after it, so the test reads the callee's
      value (a boolean, a compare) and not the join's tagged register that the baseline's call also writes. Its
      jump forward only (a copy at the stream's end has no poll: role 5, as the baseline call's jump back) }
    J := -1;
    if Thread and (Par < 0) and not OSites[S].IsNew and (VC + 1 < OT^.CodeLen) and (OVRole[VC + 1] = 0) and
       (OOpOf(OVCode[VC + 1]) in [opJT, opJF]) and (OA(OVCode[VC + 1]) = OA(I)) and
       (OC(OVCode[VC + 1]) > 0) and (VC + 2 + OC(OVCode[VC + 1]) <= OT^.CodeLen) then
      J := VC + 2 + OC(OVCode[VC + 1]);
    if J >= 0 then
    begin
      NFix := 0;
      if not Body(S, T, Off, -1, FbBase) then begin Undo; Exit; end;
      for R := 0 to NFix - 1 do OVCode[Fix[R]] := OMk(opJmp, 0, 0, OVLen - (Fix[R] + 1));
      Add(OMk(OOpOf(OVCode[VC + 1]), OA(OVCode[VC + 1]), 0, J - (OVLen + 1)), OVTpl[VC + 1], OVPC[VC + 1],
        OVFb[VC + 1], 5, -1, OVFrame[VC + 1]);
      Add(OMk(opJmp, 0, 0, (VC + 2) - (OVLen + 1)), OVTpl[VC + 1], OVPC[VC + 1], OVFb[VC + 1], 5, -1,
        OVFrame[VC + 1]);
    end
    else if not Body(S, T, Off, Ret, FbBase) then begin Undo; Exit; end;
    Result := True;
  end;
  { the call at virtual PC VC (made by site Par's callee) inlined: True, or False with nothing added. A polymorphic
    method call: each of its targets' code after a dispatch on the callee's template (the last one's guard the
    deopt) }
  function InlineAt(VC, Par: Integer): Boolean;
  var Ts: array[0..2] of PFuncTemplate; N, J, S, First, D, Len0, Sites0, Total0: Integer; T: PFuncTemplate;
    Sig0: PtrUInt;
  begin
    Result := False;
    if (Par >= 0) and (OSites[Par].Depth + 1 >= OPT_INLINE_DEPTH) then Exit;
    OInlTargets(VC, Par, Ts, N);
    First := OVLen;
    if N = 0 then
    begin
      T := OInlTarget(Fr, VC, Par);
      if (T = nil) or not InlineOne(VC, Par, T, S, False) then Exit;
    end
    else
    begin
      { each target's code after a test of the callee's template, then any other callee: the baseline's call
        (a copy of the call, role 5, embedded) }
      Len0 := OVLen; Sites0 := OSiteCount; Total0 := Total; Sig0 := Sig;
      S := -1;
      for J := 0 to N - 1 do
      begin
        D := OVLen;
        Add(OMk(opJNotUndef, OA(OIns(VC)), 0, 0), Ts[J], OVPC[VC], OVFb[VC], 4, -1, OVFrame[VC]);
        if not InlineOne(VC, Par, Ts[J], S, True) then
        begin
          OVLen := Len0; OSiteCount := Sites0; Total := Total0; Sig := Sig0;
          Exit;
        end;
        { not this target: the next one }
        OVCode[D] := OMk(opJNotUndef, OA(OIns(VC)), 0, OVLen - (D + 1));
      end;
      Add(OIns(VC), OVTpl[VC], OVPC[VC], OVFb[VC], 5, -1, OVFrame[VC]);
      if Par < 0 then Add(OMk(opJmp, 0, 0, (VC + 1) - (OVLen + 1)), OVTpl[VC], OVPC[VC], OVFb[VC], 5, -1, OVFrame[VC])
      else Add(OMk(opJmp, 0, 0, (VC + 2) - (OVLen + 1)), OVTpl[VC], OVPC[VC], OVFb[VC], 5, -1, OVFrame[VC]);
    end;
    { the call: a jump to the guard (or the dispatch) }
    OVCode[VC] := OMk(opJmp, 0, 0, First - (VC + 1));
    OVRole[VC] := 3;
    OVSite[VC] := S;
    Result := True;
  end;
begin
  if OptInline < 0 then
    if GetEnvironmentVariable('GOCCIA_OPTINLINE') = '0' then OptInline := 0 else OptInline := 1;
  if OptAlloc < 0 then
    if GetEnvironmentVariable('GOCCIA_OPTALLOC') = '0' then OptAlloc := 0 else OptAlloc := 1;
  OVLen := 0;
  OSiteCount := 0;
  for K := 0 to OT^.CodeLen do
    if K < OT^.CodeLen then Add(OT^.Code[K], OT, K, @OInfo^.Feedback[K], 0, -1, -1)
    else Add(0, OT, K, @OInfo^.Feedback[K], 0, -1, -1);
  if OptInline = 1 then
    for K := 0 to OT^.CodeLen - 1 do
    begin
      if not (OOpOf(OT^.Code[K]) in [opCall, opNew]) or OInlBan[K] then Continue;
      { (the callees' feedback is each callee template's own, OTplFb) }
      Total := 0;
      Sig := 0;
      if not InlineAt(K, -1) then Continue;
    end;
  { the end }
  Add(0, OT, OT^.CodeLen, @OInfo^.Feedback[OT^.CodeLen], 0, -1, -1);
  Dec(OVLen);
end;

{ site S's deopt descriptor (made once per compilation, kept with the code) }
function OInlDesc(S: Integer): POInlDesc;
var Ch: array[0..OPT_INLINE_DEPTH - 1] of Integer; N, P, J, L: Integer;
begin
  if OSites[S].D <> nil then Exit(POInlDesc(OSites[S].D));
  N := 0;
  P := S;
  while P >= 0 do
  begin
    Ch[N] := P;
    Inc(N);
    P := OSites[P].Parent;
  end;
  { owned by the template being compiled, whether or not the region is installed }
  L := Length(OInfo^.Descs);
  SetLength(OInfo^.Descs, L + 1);
  Result := AllocMem(SizeOf(TOInlDesc));
  OInfo^.Descs[L] := Result;
  Result^.N := N;
  Result^.NextPC := OSites[S].K + 1;
  for J := 0 to N - 1 do
  begin
    P := Ch[N - 1 - J];
    Result^.Lv[J].A := OSites[P].A;
    Result^.Lv[J].Argc := OSites[P].Argc;
    Result^.Lv[J].T := OSites[P].Tc;
    Result^.Lv[J].Kind := Ord(OSites[P].IsNew);
    if J < N - 1 then Result^.Lv[J].PC := OSites[Ch[N - 2 - J]].Q + 1 else Result^.Lv[J].PC := 0;
  end;
  OSites[S].D := Result;
end;

{ an inlined callee's guard failed or exit taken at its instruction Q (the frame state already in VStack): its
  frames, and those of the inlined callees that called it, made as JitCallStub makes them (each one's result
  written to its caller's register on return) and run by the interpreter to the outermost one's return (as
  XJitCallPost), the result in the call's register; 0 goes on (in the caller after the call), -1 a throw }
function XOptInlDeopt(Fr: PFrame; D: POInlDesc; Q: Integer): Integer;
var NF: PFrame; Base, J, Stop: Integer; V: TValue;
begin
  Fr^.PC := D^.NextPC;
  Stop := FrameTop;
  Base := 0;
  for J := 0 to D^.N - 1 do
  begin
    Base := Fr^.Base + D^.Lv[J].A + 1;
    NF := @Frames[FrameTop];
    NF^.Closure := VStack[Base - 1];
    { a constructor's frame (Kind 1): its new.target the constructor }
    if D^.Lv[J].Kind = 1 then NF^.NewTarget := NF^.Closure else NF^.NewTarget := VUndefined;
    NF^.Tpl := D^.Lv[J].T;
    NF^.Base := Base;
    if J = D^.N - 1 then NF^.PC := Q else NF^.PC := D^.Lv[J].PC;
    NF^.RetIdx := Base - 1;
    NF^.Argc := D^.Lv[J].Argc;
    NF^.Kind := D^.Lv[J].Kind;
    Inc(FrameTop);
  end;
  if StackTop < Base + D^.Lv[D^.N - 1].T^.MaxRegs then StackTop := Base + D^.Lv[D^.N - 1].T^.MaxRegs;   { (never below the caller's registers) }
  if not Execute(Stop, V) then
  begin
    StackTop := Fr^.Base + Fr^.Tpl^.MaxRegs;
    Exit(-1);
  end;
  VStack[Fr^.Base + D^.Lv[0].A] := V;
  StackTop := Fr^.Base + Fr^.Tpl^.MaxRegs;
  Result := 0;
end;

{ the log's list of the region's embedded opcodes (GOCCIA_OPTLOG) }
function OEmbedList: string;
var K: Integer; S: string;
begin
  Result := '';
  if OEmbed = nil then Exit;
  for K := 0 to High(OEmbed) do
    if OEmbed[K] and (K < OVLen) then
    begin
      WriteStr(S, OOpOf(OIns(K)));
      Result := Result + ' ' + S + '@' + IntToStr(K);
    end;
end;

{ (GOCCIA_OPTLOG) the inlined call sites: each callee's name and its depth }
function OSiteList: string;
var S: Integer;
begin
  Result := '';
  for S := 0 to OSiteCount - 1 do
    Result := Result + ' ' + OptName(OSites[S].Tc) + '/' + IntToStr(OSites[S].Depth);
end;

{ (GOCCIA_OPTLOG) the region's exits: each exit block's instruction and virtual PC }
function OExitList: string;
var B: Integer; S: string;
begin
  Result := '';
  for B := 0 to OBCount - 1 do
    if (OB[B].Term = otExit) and (OB[B].TermPC >= 0) and (OB[B].TermPC < OVLen) then
    begin
      WriteStr(S, OOpOf(OIns(OB[B].TermPC)));
      Result := Result + ' ' + S + '@' + IntToStr(OB[B].TermPC);
    end;
end;

{ NewObj at virtual PC K allocated inline (OAllocCap), the DefProps of its literal after it (straight-line code of
  its frame, on its register) native (ODefSlot, ODefShape, ODefNew) }
procedure OAllocSpec(K: Integer);
var Cap, A, P, CI: Integer; I: QWord; Sh, NS: PShape; Key: PStr;
begin
  Cap := Max(4, OCU(OIns(K)));
  if (Cap > 16) or (64 + Cap * 8 > (NurseryLimit - NurseryStart) div 16) then Exit;
  Sh := RootShapeFor(ObjectProto);
  if (Sh = nil) or Sh^.IsDict then Exit;
  OAllocCap[K] := Cap;
  ODefShape[K] := Sh;
  A := OA(OIns(K));
  P := K + 1;
  while (P < OVLen) and (P - K < 96) do
  begin
    I := OIns(P);
    if (OVFrame[P] <> OVFrame[K]) or (OVRole[P] in [1, 3]) then Exit;
    if (OOpOf(I) = opJmp) or OIsCondJump(OOpOf(I)) then Exit;
    if (OOpOf(I) = opDefProp) and (OA(I) = A) then
    begin
      if not IsString(OVTpl[P]^.Consts[OCU(I)]) then Exit;
      Key := PStr(PtrOf(OVTpl[P]^.Consts[OCU(I)]));
      CI := ShapeLookup(Sh, Key);
      ODefShape[P] := Sh;
      if CI >= 0 then
      begin
        if (Sh^.PFlags[CI] <> pfDefault) or (CI >= Cap) then Exit;
        ODefSlot[P] := CI;
      end
      else
      begin
        NS := ShapeAdd(Sh, Key, pfDefault);
        if (NS = nil) or NS^.IsDict or (NS^.Count - 1 >= Cap) or (NS^.Count - 1 <> Sh^.Count) then Exit;
        ODefSlot[P] := NS^.Count - 1;
        ODefNew[P] := NS;
        Sh := NS;
      end;
    end
    else if (OWrites(I) = A) or ((OOpOf(I) = opGetMethod) and (OA(I) + 1 = A)) then Exit;
    Inc(P);
  end;
end;

{ the region entered at PC of frame Fr's template, compiled and installed in its JitTable; False when it cannot be }
type
  TODblShapes = array of record Sh: PShape; Slot: Integer; end;

threadvar
  { open addressing on the shape pointer and slot (retired shapes leave: JitForgetRetiredShapes): a shape whose
    number properties have all held doubles (Slot -1), or one property of it (its IC entry's slot; a prototype
    holder's slot shares the key, which only reads that property as a double too). The engine's, as its
    code mappings are: it goes with them (JitEngineDone) }
  ODblShapes: TODblShapes;
  ODblShapeCount: Integer;

function ODblShapeSlot(Sh: PShape; Slot, Mask: Integer): Integer; inline;
begin
  Result := Integer(((PtrUInt(Sh) shr 4) + PtrUInt(Slot + 1) * 40503) * 2654435761) and Mask;
end;

function ODblKeyHas(Sh: PShape; Slot: Integer): Boolean;
var J: Integer;
begin
  Result := False;
  if (Sh = nil) or (ODblShapes = nil) then Exit;
  J := ODblShapeSlot(Sh, Slot, High(ODblShapes));
  while ODblShapes[J].Sh <> nil do
  begin
    if (ODblShapes[J].Sh = Sh) and (ODblShapes[J].Slot = Slot) then Exit(True);
    J := (J + 1) and High(ODblShapes);
  end;
end;

procedure ODblKeyAdd(Sh: PShape; Slot: Integer);
var Old, New: TODblShapes; J, K: Integer;
begin
  if (Sh = nil) or ODblKeyHas(Sh, Slot) then Exit;
  if (ODblShapeCount + 1) * 2 > Length(ODblShapes) then
  begin
    SetLength(New, Max(64, Length(ODblShapes) * 2));
    Old := ODblShapes;
    ODblShapes := New;
    for K := 0 to High(Old) do
      if Old[K].Sh <> nil then
      begin
        J := ODblShapeSlot(Old[K].Sh, Old[K].Slot, High(ODblShapes));
        while ODblShapes[J].Sh <> nil do J := (J + 1) and High(ODblShapes);
        ODblShapes[J].Sh := Old[K].Sh; ODblShapes[J].Slot := Old[K].Slot;
      end;
  end;
  J := ODblShapeSlot(Sh, Slot, High(ODblShapes));
  while ODblShapes[J].Sh <> nil do J := (J + 1) and High(ODblShapes);
  ODblShapes[J].Sh := Sh; ODblShapes[J].Slot := Slot;
  Inc(ODblShapeCount);
end;

procedure ODblShapeAdd(Sh: PShape);
begin ODblKeyAdd(Sh, -1); end;

{ a double stored through store cache IC (the interpreter's cached stores and the fills of the caches, the first
  stores of a site, before the baseline compiles it; the baseline's cached stores do not check, a cost on every
  store): the slot in the shape the store leaves, which ODblEntryHas finds from every shape that extends it. A slot
  wrongly marked is only read as a double: an int still unboxes, anything else fails the unbox }
procedure JitNoteDblStore(IC: PPropIC);
var Sh: PShape;
begin
  { (a thread that compiles nothing: noted at once, so its stores do not call this again) }
  if JitInterpretOnly then
  begin
    IC^.DblNoted := 1;
    Exit;
  end;
  Sh := IC^.NewShape;
  if Sh = nil then Sh := IC^.Shape;
  if (Sh = nil) or Sh^.IsDict or (IC^.Slot < 0) or (IC^.Slot >= Sh^.Count) then Exit;
  ODblKeyAdd(Sh, IC^.Slot);
  IC^.DblNoted := 1;
end;

{ the property cache entry E reads has held doubles: every number property of its shape (a failed unbox), or its
  own slot, a double stored into it through E's shape or a shape E's extends (a store before a subclass's fields
  were added has the same slot); a prototype's property only shape-wide }
function ODblEntryHas(E: PICEntry): Boolean;
var A: PShape;
begin
  Result := False;
  if (ODblShapeCount = 0) or (E^.Shape = nil) then Exit;
  if ODblKeyHas(E^.Shape, -1) then Exit(True);
  if E^.Depth <> 0 then Exit;
  A := E^.Shape;
  while (A <> nil) and (A^.Count > E^.Slot) and not A^.IsDict do
  begin
    if ODblKeyHas(A, E^.Slot) then Exit(True);
    A := A^.Parent;
  end;
end;

{ whether register R at K was just read from a property that has held doubles (ODblEntryHas) }
function ODblRead(K, R: Integer): Boolean;
var P, E: Integer; IC: PPropIC;
begin
  Result := False;
  if ODblShapeCount = 0 then Exit;
  P := OWriterOf(K, R);
  if (P < 0) or not (OOpOf(OIns(P)) in [opGetProp, opGetMethod]) then Exit;
  IC := @OVTpl[P]^.ICs[OCU(OIns(P))];
  for E := 0 to IC^.PolyCount - 1 do
    if ODblEntryHas(OICEntry(IC, E)) then Exit(True);
end;

{ Goccia.Core's retired shapes leave what compiled code caches outside the templates: the define and private-member
  caches start over, the double shapes drop them (their records are freed, and a new shape can take an address). }
procedure JitForgetRetiredShapes;
var I, J, K: Integer; D: PDefCache; Old: array of record Sh: PShape; Slot: Integer; end;
begin
  for I := 0 to JitDefListCount - 1 do
  begin
    D := JitDefList[I];
    if ((D^.Shape <> nil) and ShapeRetired(D^.Shape)) or ((D^.NewShape <> nil) and ShapeRetired(D^.NewShape)) then
    begin
      D^.Shape := nil;
      D^.NewShape := nil;
    end;
  end;
  for I := 0 to JitPrivListCount - 1 do
    if (JitPrivList[I]^.Shape <> nil) and ShapeRetired(JitPrivList[I]^.Shape) then JitPrivList[I]^.Shape := nil;
  if ODblShapeCount = 0 then Exit;
  { the table again without them (open addressing: no entry can just be emptied). The collection goes on without memory
    for a copy: then it starts over, since it only says where unboxed doubles are worth it }
  Old := nil;
  try
    SetLength(Old, Length(ODblShapes));
  except
    on EOutOfMemory do Old := nil;
  end;
  for K := 0 to High(Old) do begin Old[K].Sh := ODblShapes[K].Sh; Old[K].Slot := ODblShapes[K].Slot; end;
  FillChar(ODblShapes[0], Length(ODblShapes) * SizeOf(ODblShapes[0]), 0);
  ODblShapeCount := 0;
  for K := 0 to High(Old) do
    if (Old[K].Sh <> nil) and not ShapeRetired(Old[K].Sh) then
    begin
      J := ODblShapeSlot(Old[K].Sh, Old[K].Slot, High(ODblShapes));
      while ODblShapes[J].Sh <> nil do J := (J + 1) and High(ODblShapes);
      ODblShapes[J].Sh := Old[K].Sh; ODblShapes[J].Slot := Old[K].Slot;
      Inc(ODblShapeCount);
    end;
end;

{ marks the shapes of property read P's cache (nothing when P is not one) }
procedure ODblShapesOf(P: Integer);
var IC: PPropIC; R: Integer;
begin
  if (P < 0) or not (OOpOf(OIns(P)) in [opGetProp, opGetMethod]) then Exit;
  IC := @OVTpl[P]^.ICs[OCU(OIns(P))];
  for R := 0 to IC^.PolyCount - 1 do ODblShapeAdd(OICEntry(IC, R)^.Shape);
end;

threadvar { thread-scratch: the compiler's, for the template it compiles }
  OQuickFailed: Boolean;   { OptCompile's False came from the first estimate (OQuickProfitable) }
  ORefused: Boolean;       { OptCompile's False came from refused memory }

{ instruction K's property guard failed before (ofbProp): whether it is taken again. A get whose cache has seen
  more shapes since, two or three (tried in turn); a full cache (four shapes) is a site with more shapes than it
  holds, whose guards would fail again on each recompile. A store whose cache is now an own store's: its failure
  may have been the add it was then (past the object's inline capacity, say), and the site may store into the
  property since (cleanNode in ai-astar adds f, g, h on a graph's first pass and then only stores them). Taken once
  per template's regions: when they go after that, the template takes no failed store again (PropRetry) }
function OPropRetry(K: Integer): Boolean;
var IC: PPropIC;
begin
  case OOpOf(OIns(K)) of
    opGetProp, opGetMethod:
      begin
        IC := @OVTpl[K]^.ICs[OCU(OIns(K))];
        Result := (IC^.PolyCount >= 2) and (IC^.PolyCount < 4);
      end;
    opSetProp:
      begin
        IC := @OVTpl[K]^.ICs[OCU(OIns(K))];
        Result := (OInfo^.PropRetry < 2) and (IC^.Shape <> nil) and not IC^.Shape^.IsDict and (IC^.Slot >= 0) and
          (IC^.NewShape = nil);
        if Result then OInfo^.PropRetry := 1;
      end;
  else Result := False;
  end;
end;

{ allocation sinking: the objects the region allocates (onNewObj) that only the region's own accesses of their
  fields reach until they die are not allocated. They are tracked through the registers that hold them (copies
  between registers), and through joins and loops where every way in holds such an object of one shape in the
  same registers: a field whose values differ there becomes a phi. A store into a field gives the field that
  value, a read of it is that value, and each exit where a register holding one is live makes it there
  (OVMaterialize) with the fields it has. One pass over the blocks in reverse postorder reads the nodes as
  OBuildSSA left them (Saved); whatever lets an object escape (a store of it, a call that reads it, a comparison,
  a parameter that a legacy arguments read can see (ParamHeld), a join or a loop's back edge that does not hold it
  as the other ways in do) excludes the allocations it came from, and the pass runs again, until one finds nothing;
  then a last pass rewrites the nodes. A register written otherwise than by the nodes it tracks (a number in OMap)
  shows in a frame state that holds it, and drops out; an embedded instruction's frame state leaves out what it
  flushes before it, so WalkBlock drops those first }
function OVirtualize: Boolean;
const
  PH_BASE = 1 shl 28;   { a check pass's stand-in for a phi it would make (PhKind its kind) }
type
  TOVObj = record Sh: PShape; Cap: Integer; F: array of Integer; Sites: QWord; end;
  TOVState = record R: array of Integer; V: array of TOVObj; end;
  { a loop header's objects: the registers of each, and its fields' phis (-1 unset) }
  TOVHead = record B: Integer; R: array of Integer; Phi: array of array of Integer; Obj: array of TOVObj; end;
var
  Saved: array of TONode; Dropped: array of Boolean; CandOf: array of Integer; CWhy: array of string;
  NC, N, J, K, B, Virt, Iter: Integer; Excl, Bads, AllC: QWord; Apply, Abort: Boolean;
  Outs: array of TOVState; Done: array of Boolean; St: TOVState;
  PhKind: array of Byte; NPh: Integer; Heads: array of TOVHead; NHeads: Integer;
  List: string; ERd: array[0..63] of Integer;

  function In_(R: Integer): Boolean;
  begin Result := (R >= 0) and (R < ORegs) and (St.R[R] >= 0); end;
  procedure W(R: Integer);
  begin if (R >= 0) and (R < ORegs) then St.R[R] := -1; end;
  procedure Bad(Sites: QWord; const Why: string);
  var C: Integer;
  begin
    for C := 0 to NC - 1 do
      if ((Sites shr C) and 1 <> 0) and ((Bads shr C) and 1 = 0) then CWhy[C] := Why;
    Bads := Bads or Sites;
    Abort := True;
  end;
  procedure BadR(R: Integer; const Why: string);
  begin
    Bad(St.V[St.R[R]].Sites, Why);
  end;
  function KindOf(V: Integer): Integer;
  begin
    if V >= PH_BASE then Result := PhKind[V - PH_BASE]
    else if V < Length(Saved) then Result := Saved[V].Kind
    else Result := ON[V].Kind;
  end;
  procedure Drop(M: Integer);
  begin
    ON[M].Op := onConst; ON[M].Kind := vkInt; ON[M].X := -1; ON[M].Y := -1; ON[M].Imm := 0;
    ON[M].FS := -1; ON[M].FSN := 0; ON[M].Dead := False;
    Dropped[M] := True;
  end;
  procedure Mutate(M, Op, Kind, X: Integer; Imm: Int64);
  begin
    Drop(M);
    Dropped[M] := False;
    ON[M].Op := Op; ON[M].Kind := Kind; ON[M].X := X; ON[M].Imm := Imm;
  end;
  function CopyState(const S: TOVState): TOVState;
  var I: Integer;
  begin
    Result.R := Copy(S.R);
    SetLength(Result.V, Length(S.V));
    for I := 0 to High(S.V) do
    begin
      Result.V[I] := S.V[I];
      Result.V[I].F := Copy(S.V[I].F);
    end;
  end;
  procedure Empty;
  var R: Integer;
  begin
    SetLength(St.R, ORegs);
    for R := 0 to ORegs - 1 do St.R[R] := -1;
    St.V := nil;
  end;
  function AddObj(const O: TOVObj): Integer;
  begin
    Result := Length(St.V);
    SetLength(St.V, Result + 1);
    St.V[Result] := O;
  end;
  { a phi of kind Kind in block B (a check pass's stand-in), its operands from the predecessors before B (Vals, by
    predecessor index; the back edges' filled in by FixBack) }
  function NewPhi(B, Kind: Integer; const Vals: array of Integer): Integer;
  var P, V: Integer;
  begin
    if not Apply then
    begin
      if NPh >= Length(PhKind) then SetLength(PhKind, NPh * 2 + 16);
      PhKind[NPh] := Kind;
      Result := PH_BASE + NPh;
      Inc(NPh);
      Exit;
    end;
    Result := ONew(onPhi, Kind, -1, -1, 0);
    ON[Result].Blk := B;
    ON[Result].Reg := -1;
    P := Length(OB[B].Phis);
    SetLength(OB[B].Phis, P + 1);
    OB[B].Phis[P] := Result;
    if OPhiArgCount + Length(OB[B].Preds) > Length(OPhiArg) then
      SetLength(OPhiArg, (OPhiArgCount + Length(OB[B].Preds)) * 2 + 256);
    ON[Result].PhiArgs := OPhiArgCount;
    Inc(OPhiArgCount, Length(OB[B].Preds));
    for P := 0 to High(OB[B].Preds) do
    begin
      V := Vals[P];
      if (V >= 0) and (KindOf(V) = vkInt) and (Kind = vkDbl) then V := OEmitNode(OB[B].Preds[P], onI2D, vkDbl, V, -1, 0);
      OPhiArg[ON[Result].PhiArgs + P] := V;
    end;
  end;
  { frame state FS (FSN entries) at PC: the registers it holds as numbers no longer objects; in Apply, a copy with
    each object a register holding it is live there }
  procedure Extend(var FS, FSN: Integer; PC: Integer);
  var Q, R, D, S, I, NR, NF, At: Integer; Has: array of Boolean;
  begin
    for Q := FS to FS + FSN - 1 do if OFS[Q].Reg >= 0 then W(OFS[Q].Reg);
    if not Apply or (Length(St.V) = 0) then Exit;
    SetLength(Has, Length(St.V));
    for I := 0 to High(Has) do Has[I] := False;
    NR := 0;
    for R := 0 to ORegs - 1 do
      if (St.R[R] >= 0) and OLiveAt(PC, R) then begin Has[St.R[R]] := True; Inc(NR); end;
    if NR = 0 then Exit;
    At := OFSCount;
    for Q := FS to FS + FSN - 1 do
    begin
      if OFSCount >= Length(OFS) then SetLength(OFS, OFSCount * 2 + 256);
      OFS[OFSCount] := OFS[Q];
      Inc(OFSCount);
    end;
    for I := 0 to High(St.V) do
      if Has[I] then
      begin
        if OVDescCount >= Length(OVDesc) then SetLength(OVDesc, OVDescCount * 2 + 16);
        D := OVDescCount;
        Inc(OVDescCount);
        OVDesc[D].Shape := St.V[I].Sh;
        OVDesc[D].Cap := St.V[I].Cap;
        OVDesc[D].Regs := nil;
        for R := 0 to ORegs - 1 do
          if (St.R[R] = I) and OLiveAt(PC, R) then
          begin
            SetLength(OVDesc[D].Regs, Length(OVDesc[D].Regs) + 1);
            OVDesc[D].Regs[High(OVDesc[D].Regs)] := R;
          end;
        if OFSCount + 1 + St.V[I].Cap > Length(OFS) then SetLength(OFS, (OFSCount + 1 + St.V[I].Cap) * 2 + 256);
        OFS[OFSCount].Reg := OVReg(D, -1); OFS[OFSCount].Node := -1; Inc(OFSCount);
        for S := 0 to St.V[I].Cap - 1 do
          if St.V[I].F[S] >= 0 then
          begin
            OFS[OFSCount].Reg := OVReg(D, S); OFS[OFSCount].Node := St.V[I].F[S]; Inc(OFSCount);
          end;
      end;
    FS := At;
    FSN := OFSCount - At;
    NF := 0;
    for Q := FS to FS + FSN - 1 do if (OFS[Q].Reg < 0) and (OVRegSlot(OFS[Q].Reg) >= 0) then Inc(NF);
    if NF > OMatMax then OMatMax := NF;
  end;
  { block B's state from its predecessors before it: each live register's object, one per tuple of the objects
    the predecessors hold in it (the same tuple in every register that holds one of them) }
  procedure Merge(B: Integer);
  var FP: array of Integer; Tup: array of array of Integer; GRegs: array of array of Integer;
    T, Vals: array of Integer; P, R, G, I, S, NG, NF, V, Kd: Integer; Back, Same: Boolean; O: TOVObj; Sites: QWord;
    procedure Head;
    var I: Integer;
    begin
      if NHeads >= Length(Heads) then SetLength(Heads, NHeads * 2 + 8);
      Heads[NHeads].B := B;
      Heads[NHeads].R := Copy(St.R);
      SetLength(Heads[NHeads].Obj, Length(St.V));
      for I := 0 to High(St.V) do
      begin
        Heads[NHeads].Obj[I] := St.V[I];
        Heads[NHeads].Obj[I].F := Copy(St.V[I].F);
      end;
      Inc(NHeads);
    end;
  begin
    Empty;
    FP := nil;
    Back := False;
    for P := 0 to High(OB[B].Preds) do
      if (OB[OB[B].Preds[P]].RPO < OB[B].RPO) and Done[OB[B].Preds[P]] then
      begin
        SetLength(FP, Length(FP) + 1);
        FP[High(FP)] := P;
      end
      else Back := True;
    NF := Length(FP);
    if NF = 0 then
    begin
      if Back then Head;
      Exit;
    end;
    NG := 0; Tup := nil; GRegs := nil;
    SetLength(T, NF);
    for R := 0 to ORegs - 1 do
    begin
      if not OLiveAt(OB[B].StartPC, R) then Continue;
      V := 0; Sites := 0;
      for P := 0 to NF - 1 do
      begin
        T[P] := Outs[OB[B].Preds[FP[P]]].R[R];
        if T[P] >= 0 then begin Inc(V); Sites := Sites or Outs[OB[B].Preds[FP[P]]].V[T[P]].Sites; end;
      end;
      if V = 0 then Continue;
      if V < NF then begin Bad(Sites, 'merge'); Exit; end;
      G := -1;
      for I := 0 to NG - 1 do
      begin
        Same := True;
        for P := 0 to NF - 1 do if Tup[I][P] <> T[P] then Same := False;
        if Same then begin G := I; Break; end;
        for P := 0 to NF - 1 do
          if Tup[I][P] = T[P] then
          begin
            Bad(Sites or Outs[OB[B].Preds[FP[P]]].V[T[P]].Sites, 'malias');
            Exit;
          end;
      end;
      if G < 0 then
      begin
        G := NG; Inc(NG);
        SetLength(Tup, NG); SetLength(GRegs, NG);
        Tup[G] := Copy(T);
        GRegs[G] := nil;
      end;
      SetLength(GRegs[G], Length(GRegs[G]) + 1);
      GRegs[G][High(GRegs[G])] := R;
    end;
    SetLength(Vals, Length(OB[B].Preds));
    for G := 0 to NG - 1 do
    begin
      O := Outs[OB[B].Preds[FP[0]]].V[Tup[G][0]];
      Sites := 0;
      for P := 0 to NF - 1 do Sites := Sites or Outs[OB[B].Preds[FP[P]]].V[Tup[G][P]].Sites;
      for P := 1 to NF - 1 do
        if (Outs[OB[B].Preds[FP[P]]].V[Tup[G][P]].Sh <> O.Sh) or (Outs[OB[B].Preds[FP[P]]].V[Tup[G][P]].Cap <> O.Cap) then
        begin
          Bad(Sites, 'mshape');
          Exit;
        end;
      O.Sites := Sites;
      O.F := Copy(O.F);
      for S := 0 to O.Cap - 1 do
      begin
        for P := 0 to High(Vals) do Vals[P] := -1;
        V := 0; Same := True; Kd := vkNone;
        for P := 0 to NF - 1 do
        begin
          Vals[FP[P]] := Outs[OB[B].Preds[FP[P]]].V[Tup[G][P]].F[S];
          if Vals[FP[P]] >= 0 then
          begin
            Inc(V);
            Kd := OKindJoin(Kd, KindOf(Vals[FP[P]]));
          end;
          if Vals[FP[P]] <> Vals[FP[0]] then Same := False;
        end;
        if V = 0 then begin O.F[S] := -1; Continue; end;
        if V < NF then begin Bad(Sites, 'munset'); Exit; end;
        if Same and not Back then begin O.F[S] := Vals[FP[0]]; Continue; end;
        if not (Kd in [vkInt, vkDbl, vkBool]) then begin Bad(Sites, 'mkind'); Exit; end;
        O.F[S] := NewPhi(B, Kd, Vals);
      end;
      I := AddObj(O);
      for R := 0 to High(GRegs[G]) do St.R[GRegs[G][R]] := I;
    end;
    if Back then Head;
  end;
  { each loop header's back edges: every live register an object there holds that object (one of the same shape,
    in the same registers, with the same fields set) at the end of the edge, and none holds one that was not; its
    fields' values the phis' operands }
  procedure FixBack;
  var H, P, Q, R, I, J2, S, V: Integer; Map: array of Integer; HO: TOVObj; PS: Integer;
  begin
    for H := 0 to NHeads - 1 do
      for P := 0 to High(OB[Heads[H].B].Preds) do
      begin
        Q := OB[Heads[H].B].Preds[P];
        if (OB[Q].RPO < OB[Heads[H].B].RPO) and Done[Q] then Continue;
        if not Done[Q] then
        begin
          for I := 0 to High(Heads[H].Obj) do Bad(Heads[H].Obj[I].Sites, 'loop');
          Continue;
        end;
        SetLength(Map, Length(Heads[H].Obj));
        for I := 0 to High(Map) do Map[I] := -2;
        for R := 0 to ORegs - 1 do
        begin
          if not OLiveAt(OB[Heads[H].B].StartPC, R) then Continue;
          I := Heads[H].R[R];
          J2 := Outs[Q].R[R];
          if I < 0 then
          begin
            if J2 >= 0 then Bad(Outs[Q].V[J2].Sites, 'loopin');
            Continue;
          end;
          if (J2 < 0) or ((Map[I] <> -2) and (Map[I] <> J2)) then
          begin
            Bad(Heads[H].Obj[I].Sites, 'loopout');
            if J2 >= 0 then Bad(Outs[Q].V[J2].Sites, 'loopout');
            Continue;
          end;
          for PS := 0 to High(Map) do
            if (PS <> I) and (Map[PS] = J2) then Bad(Heads[H].Obj[I].Sites or Outs[Q].V[J2].Sites, 'loopalias');
          Map[I] := J2;
        end;
        for I := 0 to High(Map) do
        begin
          if Map[I] < 0 then Continue;
          HO := Heads[H].Obj[I];
          if (Outs[Q].V[Map[I]].Sh <> HO.Sh) or (Outs[Q].V[Map[I]].Cap <> HO.Cap) then
          begin
            Bad(HO.Sites or Outs[Q].V[Map[I]].Sites, 'loopshape');
            Continue;
          end;
          for S := 0 to HO.Cap - 1 do
          begin
            V := Outs[Q].V[Map[I]].F[S];
            if (HO.F[S] < 0) <> (V < 0) then begin Bad(HO.Sites or Outs[Q].V[Map[I]].Sites, 'loopunset'); Break; end;
            if V < 0 then Continue;
            if not ((KindOf(V) = KindOf(HO.F[S])) or ((KindOf(V) = vkInt) and (KindOf(HO.F[S]) = vkDbl))) then
            begin
              Bad(HO.Sites or Outs[Q].V[Map[I]].Sites, 'loopkind');
              Break;
            end;
            if Apply then
            begin
              if KindOf(V) <> KindOf(HO.F[S]) then V := OEmitNode(Q, onI2D, vkDbl, V, -1, 0);
              OPhiArg[ON[HO.F[S]].PhiArgs + P] := V;
            end;
          end;
        end;
      end;
  end;
  { a parameter of T's frame at register Bs (its this) that a legacy arguments read can see holds an object, which
    stays allocated then }
  function ParamHeld(T: PFuncTemplate; Bs: Integer): Boolean;
  var R: Integer;
  begin
    Result := False;
    if not IsSloppyOrdinary(T) then Exit;
    for R := Bs + 1 to Min(Bs + T^.NumParams, ORegs - 1) do
      if In_(R) then begin BadR(R, 'param'); Exit(True); end;
  end;
  procedure WalkBlock(B: Integer);
  var J, M, K, S, R, NR, WF, WT, V, FS, FSN, I: Integer; Nd: TONode; E: PICEntry; NS: PShape; O: TOVObj;
  begin
    for J := 0 to High(OB[B].Nodes) do
    begin
      M := OB[B].Nodes[J];
      if M >= Length(Saved) then Continue;
      Nd := Saved[M];
      { (an embedded instruction's reads held as numbers are flushed into the frame before it: an exit of it, whose
        frame state leaves them out, makes no object in their registers) }
      if Nd.Op = onEmbed then for K := Nd.X to Nd.X + Nd.Y - 1 do W(OFS[K].Reg);
      if ON[M].FS >= 0 then
      begin
        FS := ON[M].FS; FSN := ON[M].FSN;
        Extend(FS, FSN, Nd.PC);
        ON[M].FS := FS; ON[M].FSN := FSN;
      end;
      case Nd.Op of
        onNewObj:
          if (CandOf[M] >= 0) and ((Excl shr CandOf[M]) and 1 = 0) then
          begin
            O.Sh := OPropShape[Nd.PC];
            O.Cap := Integer(Nd.Imm);
            SetLength(O.F, O.Cap);
            for S := 0 to O.Cap - 1 do O.F[S] := -1;
            O.Sites := QWord(1) shl CandOf[M];
            W(Nd.Reg);
            St.R[Nd.Reg] := AddObj(O);
            O.F := nil;
            if Apply then begin Drop(M); OVDropReg[Nd.Reg] := True; end;
          end
          else W(Nd.Reg);
        onCopyTag:
          if In_(Nd.X) then
          begin
            if OCaptured[Nd.Y] then begin BadR(Nd.X, 'captured'); Exit; end;
            St.R[Nd.Y] := St.R[Nd.X];
            if Apply then begin Drop(M); OVDropReg[Nd.Y] := True; end;
          end
          else W(Nd.Y);
        onStoreTag, onLoadKTag: W(Nd.X);
        onFlush: W(Integer(Nd.Imm));
        onPropGet:
          begin
            if In_(Nd.Reg) then
            begin
              I := St.R[Nd.Reg];
              if ((Nd.Imm and PROP_POLY) <> 0) or (OPropAcc[Nd.PC] <> nil) or (OPropNat[Nd.PC] <> 0) then
              begin BadR(Nd.Reg, 'get'); Exit; end;
              E := OICEntry(OPropIC[Nd.PC], (Nd.Imm shr 44) and 7);
              if (E^.Shape <> St.V[I].Sh) or (OPropShape[Nd.PC] <> St.V[I].Sh) or
                 ((E^.Depth = 0) and (OPropKind[Nd.PC] <> okPlain)) then
              begin BadR(Nd.Reg, 'gshape'); Exit; end;
              if E^.Depth > 0 then
              begin
                { a prototype's property: the receiver's shape known (its register is not read) }
                if Apply then ON[M].Imm := ON[M].Imm or PROP_KNOWN;
              end
              else
              begin
                S := Integer(Nd.Imm and $FFFFFFFF);
                if S >= St.V[I].Cap then begin BadR(Nd.Reg, 'gcap'); Exit; end;
                V := St.V[I].F[S];
                if Nd.Kind = vkNone then
                begin
                  if Apply then
                    if V >= 0 then Mutate(M, onFlush, vkNone, V, Nd.Y)
                    else Mutate(M, onStoreTag, vkNone, Nd.Y, Int64(VUndefined));
                end
                else if (V >= 0) and (KindOf(V) = Nd.Kind) then
                begin
                  if Apply then begin ORepl[M] := V; Drop(M); end;
                end
                else if (V >= 0) and (Nd.Kind = vkDbl) and (KindOf(V) = vkInt) then
                begin
                  if Apply then Mutate(M, onI2D, vkDbl, V, 0);
                end
                else begin BadR(Nd.Reg, 'gkind'); Exit; end;
              end;
            end;
            if Nd.Kind = vkNone then W(Nd.Y);
          end;
        onPropSet:
          begin
            if (Nd.Y < 0) and In_(-1 - Nd.Y) then begin BadR(-1 - Nd.Y, 'stored'); Exit; end;
            if In_(Nd.Reg) then
            begin
              I := St.R[Nd.Reg];
              if Nd.Y < 0 then begin BadR(Nd.Reg, 'settag'); Exit; end;
              if ((Nd.Imm and PROP_POLY) <> 0) or (OPropShape[Nd.PC] <> St.V[I].Sh) then
              begin BadR(Nd.Reg, 'sshape'); Exit; end;
              S := Integer(Nd.Imm and $FFFFFFFF);
              if S >= St.V[I].Cap then begin BadR(Nd.Reg, 'scap'); Exit; end;
              if (Nd.Imm and PROP_ADD) <> 0 then
              begin
                NS := OPropNew[Nd.PC];
                if (NS = nil) or NS^.IsDict then begin BadR(Nd.Reg, 'dict'); Exit; end;
                St.V[I].Sh := NS;
              end;
              St.V[I].F[S] := Nd.Y;
              if Apply then
                if (Nd.Imm and (PROP_ADD or PROP_ICCHK)) = (PROP_ADD or PROP_ICCHK) then
                begin
                  ON[M].Op := onVAddChk; ON[M].Kind := vkNone; ON[M].X := -1; ON[M].Y := -1;
                end
                else Drop(M);
            end;
          end;
        onArrSet, onUpvSet:
          begin
            if (Nd.Y < 0) and In_(-1 - Nd.Y) then begin BadR(-1 - Nd.Y, 'stored'); Exit; end;
            if (Nd.Op = onArrSet) and In_(Nd.Reg) then begin BadR(Nd.Reg, 'arr'); Exit; end;
          end;
        onArrGet:
          begin
            if In_(Nd.Reg) then begin BadR(Nd.Reg, 'arr'); Exit; end;
            W(Nd.Y);
          end;
        onUpvGet, onGlobalGet: W(Nd.Y);
        onEmbed:
          begin
            OEmbedSets(OIns(Integer(Nd.Imm)), ERd, NR, WF, WT);
            for K := 0 to NR - 1 do
              if In_(ERd[K]) then begin BadR(ERd[K], 'embed' + IntToStr(Ord(OOpOf(OIns(Integer(Nd.Imm)))))); Exit; end;
            if not OEmbedKeeps(Integer(Nd.Imm)) then
            begin
              if ParamHeld(OT, 0) then Exit;
              S := OVFrame[Integer(Nd.Imm)];
              while S >= 0 do
              begin
                if ParamHeld(OSites[S].Tc, OSites[S].A + 1) then Exit;
                S := OSites[S].Parent;
              end;
            end;
            if WF >= 0 then for R := WF to Min(WT, ORegs - 1) do W(R);
          end;
        onUnbox, onEntry, onElemRecv:
          if In_(Integer(Nd.Imm)) then begin BadR(Integer(Nd.Imm), 'unbox'); Exit; end;
        onEntryShape:
          if In_(Integer(Nd.Imm and $FFFFFFFF)) then begin BadR(Integer(Nd.Imm and $FFFFFFFF), 'entry'); Exit; end;
        onTACache:
          if In_(OLTC[Integer(Nd.Imm)].R) then begin BadR(OLTC[Integer(Nd.Imm)].R, 'ta'); Exit; end;
        onCheckHole:
          if In_(Integer(Nd.Imm)) and Apply then Drop(M);
        onFactCheck:
          begin
            K := Integer(Nd.Imm and $FFFFFFFF);
            if In_(OFChk[K].R) then
            begin
              I := St.R[OFChk[K].R];
              if (OFChk[K].Shape <> St.V[I].Sh) or not (OFChk[K].Kind in [255, okPlain]) or (OFChk[K].Cap > St.V[I].Cap) then
              begin BadR(OFChk[K].R, 'fact'); Exit; end;
              if Apply then Drop(M);
            end;
          end;
        onDVF64:
          begin
            if In_(Nd.Reg) then begin BadR(Nd.Reg, 'dv'); Exit; end;
            if In_(Nd.Reg + 1) then begin BadR(Nd.Reg + 1, 'dv'); Exit; end;
            if In_(Integer(Nd.Imm shr 8)) then begin BadR(Integer(Nd.Imm shr 8), 'dv'); Exit; end;
            if (Nd.Imm and 3) = 2 then W(Nd.Reg);
          end;
        onInlGuard:
          begin
            if In_(Nd.Reg) then begin BadR(Nd.Reg, 'op' + IntToStr(Nd.Op)); Exit; end;
            { (a constructor's puts its field initializer's closure in a register) }
            if OSites[Nd.Imm].FiSite >= 0 then W(OSites[OSites[Nd.Imm].FiSite].A);
          end;
        onTAGet, onTASet, onLength, onMath:
          if In_(Nd.Reg) then begin BadR(Nd.Reg, 'op' + IntToStr(Nd.Op)); Exit; end;
      end;
    end;
    { a register the block leaves a number in (OMap, no node writes it: a temporary such as i & 3 that held a copy of
      one before) holds none }
    if OB[B].EndMap <> nil then
      for R := 0 to ORegs - 1 do
        if OB[B].EndMap[R] >= 0 then W(R);
    if OB[B].Term = otBr then
      case OB[B].TermTest of
        otbTruthyTag, otbTpl:
          if In_(OB[B].TermX) then begin BadR(OB[B].TermX, 'test'); Exit; end;
        otbTagEq:
          { a ?. / ?? / default-value test reads the object's tag }
          if In_(OB[B].TermX) then begin BadR(OB[B].TermX, 'nullish'); Exit; end;
        otbTagCmp:
          begin
            if (OB[B].TermX < 0) and In_(-1 - OB[B].TermX) then begin BadR(-1 - OB[B].TermX, 'cmp'); Exit; end;
            if (OB[B].TermY < 0) and In_(-1 - OB[B].TermY) then begin BadR(-1 - OB[B].TermY, 'cmp'); Exit; end;
          end;
      end;
    if OTermHasFS(B) then
    begin
      FS := OB[B].TermFS; FSN := OB[B].TermFSN;
      Extend(FS, FSN, OB[B].TermPC);
      OB[B].TermFS := FS; OB[B].TermFSN := FSN;
      if (OB[B].Term = otBr) and (OB[B].TermTest in [otbTagCmp, otbTruthyTag]) then
      begin
        ON[OB[B].TermGuard].FS := FS;
        ON[OB[B].TermGuard].FSN := FSN;
      end;
    end;
  end;
  function RunPass: Boolean;
  var K, B: Integer;
  begin
    Abort := False; Bads := 0; NPh := 0; NHeads := 0;
    SetLength(Outs, OBCount);
    SetLength(Done, OBCount);
    for B := 0 to OBCount - 1 do Done[B] := False;
    for K := 0 to OOrderCount - 1 do
    begin
      B := OOrder[K];
      if Length(OB[B].Preds) = 0 then Empty
      else if (Length(OB[B].Preds) = 1) and Done[OB[B].Preds[0]] and (OB[OB[B].Preds[0]].RPO < OB[B].RPO) then
        St := CopyState(Outs[OB[B].Preds[0]])
      else Merge(B);
      if Abort then Exit(False);
      WalkBlock(B);
      if Abort then Exit(False);
      Outs[B] := St;
      St.R := nil; St.V := nil;
      Done[B] := True;
    end;
    FixBack;
    Result := not Abort;
  end;
begin
  Result := True;
  SetLength(Saved, ONCount);
  for N := 0 to ONCount - 1 do Saved[N] := ON[N];
  SetLength(Dropped, ONCount);
  SetLength(CandOf, ONCount);
  for N := 0 to ONCount - 1 do begin Dropped[N] := False; CandOf[N] := -1; end;
  NC := 0;
  SetLength(CWhy, 64);
  for N := 0 to ONCount - 1 do
    if (Saved[N].Op = onNewObj) and (ON[N].Blk >= 0) and not OCaptured[Saved[N].Reg] and (NC < 64) and
       (Saved[N].Imm <= 4000) and (OPropShape[Saved[N].PC] <> nil) and not OPropShape[Saved[N].PC]^.IsDict then
    begin
      CandOf[N] := NC;
      CWhy[NC] := '';
      Inc(NC);
    end;
  if NC = 0 then Exit;
  if NC = 64 then AllC := not QWord(0) else AllC := (QWord(1) shl NC) - 1;
  Excl := 0;
  Apply := False;
  Iter := 0;
  while (Excl <> AllC) and not RunPass do
  begin
    Inc(Iter);
    if ((Bads and not Excl) = 0) or (Iter > NC) then Excl := AllC
    else Excl := Excl or Bads;
  end;
  Virt := 0;
  List := '';
  for N := 0 to ONCount - 1 do
    if CandOf[N] >= 0 then
      if (Excl shr CandOf[N]) and 1 = 0 then
      begin
        Inc(Virt);
        if OptLog then List := List + ' v' + IntToStr(Saved[N].PC);
      end
      else if OptLog then List := List + ' ' + IntToStr(Saved[N].PC) + ':' + CWhy[CandOf[N]];
  if OptLog then WriteLn(ErrOutput, 'virt ', OptName(OT), ' allocs ', NC, ' virtual ', Virt, ' passes ', Iter + 1, List);
  if Virt = 0 then Exit;
  Apply := True;
  if not RunPass then Exit(False);
  { the reads' values in their uses, the dropped nodes out of their blocks }
  K := Length(ORepl);
  if K < ONCount then
  begin
    SetLength(ORepl, ONCount);
    for N := K to ONCount - 1 do ORepl[N] := N;
  end;
  ORewriteUses;
  for B := 0 to OBCount - 1 do
  begin
    K := 0;
    for J := 0 to High(OB[B].Nodes) do
      if (OB[B].Nodes[J] >= Length(Dropped)) or not Dropped[OB[B].Nodes[J]] then
      begin
        OB[B].Nodes[K] := OB[B].Nodes[J];
        Inc(K);
      end;
    SetLength(OB[B].Nodes, K);
  end;
  for N := 0 to High(Dropped) do if Dropped[N] then ON[N].Blk := -1;
end;

{ (Tbl: nil in; the table OptCompile frees when the template did not take it) }
function OptCompileRegion(Fr: PFrame; PC: Integer; var Tbl: PPtrUInt): Boolean; noinline;
var Kinds: array of Byte; R, R1, R2, Iter, Attempt: Integer; Grew: Boolean; V: TValue; Code: Pointer; K: Integer; IC: PPropIC;
  Again: Boolean;

begin
  Result := False;
  OT := Fr^.Tpl;
  OInfo := POptInfo(OT^.Opt);
  OEntry := PC;
  OSpecFr := Fr;
  { the first estimate, before anything is built (most regions fail it) }
  if IsObject(Fr^.Closure) then OQClo := ObjOf(Fr^.Closure) else OQClo := nil;
  OQuickFailed := False;
  if not OQuickProfitable(PC) then
  begin
    OQuickFailed := True;
    OQClo := nil;
    if OptLog then WriteLn(ErrOutput, 'opt ', OptName(OT), ' pc ', PC, ' not profitable (quick)');
    Exit;
  end;
  OQClo := nil;
  SetLength(OInlBan, OT^.CodeLen + 1);
  for K := 0 to OT^.CodeLen do OInlBan[K] := False;
  Attempt := 0;
  repeat
  Again := False;
  Inc(Attempt);
  if Attempt > 6 then
  begin
    if OptLog then WriteLn(ErrOutput, 'opt ', OptName(OT), ' pc ', PC, ' given up (inlining bans)');
    Exit;
  end;
  ORegs := OT^.MaxRegs;
  OFail := False;
  OInlBanned := False;
  ONCount := 0; OFSCount := 0; OPhiArgCount := 0;
  if OSse41 < 0 then
    if (OCpuidEcx1 and (1 shl 19)) <> 0 then OSse41 := 1 else OSse41 := 0;
  if OAvx < 0 then
    if (GetEnvironmentVariable('GOCCIA_OPTAVX') <> '0') and ((OCpuidEcx1 and $18000000) = $18000000)
      and ((OXcr0 and 6) = 6) then OAvx := 1
    else OAvx := 0;
  OBuildStream(Fr);
  SetLength(OSpecMemo, (OVLen + 1) * 2);
  for K := 0 to High(OSpecMemo) do OSpecMemo[K].R := -1;
  SetLength(OExit, OVLen + 1);
  SetLength(OEmbed, OVLen + 1);
  SetLength(OEmbedNode, OVLen + 1);
  SetLength(OTypeofAtom, OVLen + 1);
  SetLength(OIterDone, OVLen + 1);
  for K := 0 to OVLen do
  begin
    OExit[K] := False; OEmbed[K] := False; OEmbedNode[K] := -1; OTypeofAtom[K] := 0; OIterDone[K] := -1;
  end;
  { each call whose inline caches name a Math native (OCallNative), with its arguments (one; max and min two):
    computed inline }
  SetLength(OMathSpec, OVLen + 1);
  SetLength(ODVSpec, OVLen + 1);
  for K := 0 to OVLen do
  begin
    OMathSpec[K] := -1;
    ODVSpec[K] := 0;
    if (K < OVLen) and (OVRole[K] in [0, 2]) then
    begin
      OMathSpec[K] := OMathIndex(Fr, K);
      ODVSpec[K] := ODVIndex(Fr, K);
    end;
  end;
  { each NewObj's object allocated inline (a plain object of a small inline capacity), and the properties of its
    literal that follow it defined natively: their shapes as Goccia.Core's AddProperty makes them }
  SetLength(OAllocCap, OVLen + 1); SetLength(ODefSlot, OVLen + 1);
  SetLength(ODefShape, OVLen + 1); SetLength(ODefNew, OVLen + 1);
  for K := 0 to OVLen do begin OAllocCap[K] := -1; ODefSlot[K] := -1; ODefShape[K] := nil; ODefNew[K] := nil; end;
  if not GCStress and not MultiRealm and (OptAlloc <> 0) then
    for K := 0 to OVLen - 1 do
      if (OOpOf(OIns(K)) = opNewObj) and (OVRole[K] in [0, 2]) then OAllocSpec(K);
  for K := 0 to OVLen - 1 do
    if not (OVRole[K] in [1, 4]) and not OStaticOk(OOpOf(OIns(K))) and (OMathSpec[K] < 0) and (ODVSpec[K] = 0) and
       { (an upvalue set of the frame's own closure: onUpvSet; an inlined callee's stays the baseline's) }
       not ((OOpOf(OIns(K)) = opSetUpv) and (OVFrame[K] < 0)) and
       not ((OOpOf(OIns(K)) = opNewObj) and (OAllocCap[K] > 0)) and
       not ((OOpOf(OIns(K)) = opDefProp) and (ODefSlot[K] >= 0)) then
    begin
      if OEmbeddable(K) then OEmbed[K] := True else OExit[K] := True;
    end;
  OExit[OT^.CodeLen] := True;
  OExit[OVLen] := True;
  { a generator's own suspensions and completion are the baseline's (the interpreter's) }
  if OT^.IsGenerator then
    for K := 0 to OVLen - 1 do
      if (OVRole[K] = 0) and (OVTpl[K] = OT) and
         (OOpOf(OIns(K)) in [opYield, opYieldStar, opAwait, opRet, opRetUndef]) then
      begin
        OExit[K] := True;
        OEmbed[K] := False;
      end;
  { a loop's region ends at the header of a loop of the template's own code outside the outermost loop that holds
    its own (a loop before or after that nest: the baseline runs on into it, and its back edge enters its own
    region); a rebuild after the function's later loops warmed up would otherwise take them all in, one region the
    size of the function compiled again for each loop. Loops in the same nest stay in (a sibling inner loop cut off
    would leave each outer iteration to the baseline) }
  if PC > 0 then
  begin
    { [R1 .. R2]: the entry loop's span, widened to each loop that encloses it }
    R1 := PC; R2 := PC;
    for K := PC to OT^.CodeLen - 1 do
      if (OOpOf(OT^.Code[K]) = opJmp) and (K + 1 + OC(OT^.Code[K]) = PC) then R2 := K;
    repeat
      Grew := False;
      for K := 0 to OT^.CodeLen - 1 do
        if (OOpOf(OT^.Code[K]) = opJmp) and (K + 1 + OC(OT^.Code[K]) <= K) and (K + 1 + OC(OT^.Code[K]) <= R1) and
           (K >= R2) and ((K + 1 + OC(OT^.Code[K]) < R1) or (K > R2)) then
        begin
          R1 := K + 1 + OC(OT^.Code[K]); R2 := K; Grew := True;
        end;
    until not Grew;
    for K := 0 to OT^.CodeLen - 1 do
      if (OOpOf(OT^.Code[K]) = opJmp) and (K + 1 + OC(OT^.Code[K]) <= K) and
         ((K < R1) or (K + 1 + OC(OT^.Code[K]) > R2)) then OExit[K + 1 + OC(OT^.Code[K])] := True;
  end;
  { the registers nested functions capture }
  SetLength(OCaptured, ORegs);
  for R := 0 to ORegs - 1 do OCaptured[R] := False;
  OCapList := nil;
  for K := 0 to High(OT^.Children) do
    for R := 0 to High(OT^.Children[K]^.Upvals) do
      if OT^.Children[K]^.Upvals[R].FromParentLocal and (OT^.Children[K]^.Upvals[R].Index < ORegs) and
         not OCaptured[OT^.Children[K]^.Upvals[R].Index] then
      begin
        OCaptured[OT^.Children[K]^.Upvals[R].Index] := True;
        SetLength(OCapList, Length(OCapList) + 1);
        OCapList[High(OCapList)] := OT^.Children[K]^.Upvals[R].Index;
      end;
  { the entry's speculation: the frame's values now (a failed entry guard: ints as doubles) }
  SetLength(Kinds, ORegs);
  for R := 0 to ORegs - 1 do
  begin
    V := VStack[Fr^.Base + R];
    if IsInt(V) then
    begin
      if (OFb(PC) and 2) <> 0 then Kinds[R] := vkDbl else Kinds[R] := vkInt;
    end
    else if V < DOUBLE_LIMIT then Kinds[R] := vkDbl
    else if (V = VTrue) or (V = VFalse) then Kinds[R] := vkBool
    else Kinds[R] := vkTag;
    if OCaptured[R] then Kinds[R] := vkTag;
  end;
  { only what the template reads from the entry on is speculated: the rest (an inlined callee's registers past the
    frame, a temporary written before it is read) holds whatever it held }
  OLiveW := (ORegs + 63) shr 6;
  if OLiveW = 0 then OLiveW := 1;
  OComputeTplLive;
  for R := 0 to ORegs - 1 do
    if (R >= OT^.MaxRegs) or ((OTplLive[PC * OLiveW + (R shr 6)] and (QWord(1) shl (R and 63))) = 0) then
      Kinds[R] := vkTag;
  { a register the template's code from PC on never reads as a number (only passes on, stores, or reads properties
    of) is not speculated: its guard would buy nothing, and a value whose kind differs between calls (babel's
    NodePath.get key, an index or a name) failed it on every other entry }
  SetLength(ONumUse, OT^.MaxRegs);
  for R := 0 to OT^.MaxRegs - 1 do ONumUse[R] := False;
  for K := PC to OT^.CodeLen - 1 do
  begin
    case OOpOf(OT^.Code[K]) of
      opGetProp, opGetLength, opGetMethod, opMov: Continue;
      opSetElem: begin R := OB_(OT^.Code[K]); if R < OT^.MaxRegs then ONumUse[R] := True; Continue; end;
    end;
    OReads(OT^.Code[K], R1, R2);
    if OOpOf(OT^.Code[K]) = opCall then R1 := -1;
    if (R1 >= 0) and (R1 < OT^.MaxRegs) then ONumUse[R1] := True;
    if (R2 >= 0) and (R2 < OT^.MaxRegs) then ONumUse[R2] := True;
  end;
  { a move's source is read as a number where its destination is }
  repeat
    Grew := False;
    for K := PC to OT^.CodeLen - 1 do
      if OOpOf(OT^.Code[K]) = opMov then
      begin
        R1 := OA(OT^.Code[K]); R2 := OB_(OT^.Code[K]);
        if (R1 < OT^.MaxRegs) and (R2 < OT^.MaxRegs) and ONumUse[R1] and not ONumUse[R2] then
        begin
          ONumUse[R2] := True;
          Grew := True;
        end;
      end;
  until not Grew;
  for R := 0 to OT^.MaxRegs - 1 do
    if (R < ORegs) and not ONumUse[R] then Kinds[R] := vkTag;
  if (OFb(PC) and 4) <> 0 then
  begin
    if OptLog then WriteLn(ErrOutput, 'opt ', OptName(OT), ' pc ', PC, ' given up (feedback)');
    Exit;
  end;
  { each element instruction's receiver speculated from the frame's value now: a typed array of a kind done
    natively, an object with an elements store, else none (an element guard that failed: none) }
  SetLength(OElemSpec, OVLen + 1);
  for K := 0 to OVLen do
  begin
    OElemSpec[K] := -1;
    if K = OVLen then Continue;
    case OOpOf(OIns(K)) of
      opGetElem: R := OB_(OIns(K));
      opSetElem: R := OA(OIns(K));
    else Continue;
    end;
    if (OFb(K) and ofbElem) <> 0 then Continue;
    V := OSpecValue(Fr, K, R, 0);
    if not IsObject(V) then
    begin
      { an inlined callee's receiver has no value in the frame yet: an elements store speculated (its guard's
        failure records the feedback that stops it) }
      if OVRole[K] = 2 then OElemSpec[K] := ELEM_ARRAY;
      Continue;
    end;
    if PObj(PtrOf(V))^.OKind = okTypedArray then
    begin
      if TAKind(PObj(PtrOf(V))) > taFloat64 then Continue;
      if (OOpOf(OIns(K)) = opSetElem) and (TAKind(PObj(PtrOf(V))) = taUint8C) then Continue;
      OElemSpec[K] := TAKind(PObj(PtrOf(V)));
    end
    else if PObj(PtrOf(V))^.Elements <> nil then OElemSpec[K] := ELEM_ARRAY;
  end;
  { each property instruction's receiver speculated from its IC: one own data property of one shape (not a
    dictionary's), its slot and shape constants in the code; a length from the receiver's value now }
  SetLength(OPropSlot, OVLen + 1);
  SetLength(OPropShape, OVLen + 1);
  SetLength(OPropKind, OVLen + 1);
  SetLength(OPropVK, OVLen + 1);
  SetLength(OPropIC, OVLen + 1);
  SetLength(OPropAcc, OVLen + 1);
  SetLength(OPropNat, OVLen + 1);
  SetLength(OPropNew, OVLen + 1);
  SetLength(OInlMax, OVLen + 1);
  for K := 0 to OVLen do OInlMax[K] := -1;
  { the receiver shapes whose number properties have held doubles: a property read whose unbox as an int failed
    marks the shapes of its cache (ODblShapes), and every number property of those shapes is read as a double }
  for K := 0 to OVLen - 1 do
    if (OFb(K) and ofbUnboxDbl) <> 0 then
    begin
      if OOpOf(OIns(K)) in [opGetProp, opGetMethod] then ODblShapesOf(K)
      else if ONumConsumer(OOpOf(OIns(K))) then
      begin
        { an arithmetic unbox that failed on a property just read: that read's shapes }
        if OOpOf(OIns(K)) in [opJNLt, opJNLe, opJNGt, opJNGe] then
        begin
          ODblShapesOf(OWriterOf(K, OA(OIns(K))));
          ODblShapesOf(OWriterOf(K, OB_(OIns(K))));
        end
        else
        begin
          ODblShapesOf(OWriterOf(K, OB_(OIns(K))));
          if not (OOpOf(OIns(K)) in [opAddI, opSubI, opIncI, opBitAndI, opBitOrI, opBitXorI, opShlI, opShrI, opUShrI,
          opNeg, opBitNot, opToNum, opToNumeric]) then ODblShapesOf(OWriterOf(K, OCU(OIns(K))));
        end;
      end;
    end;
  for K := 0 to OVLen do
  begin
    OPropSlot[K] := -1; OPropShape[K] := nil; OPropKind[K] := 0; OPropVK[K] := vkTag; OPropIC[K] := nil;
    OPropNew[K] := nil; OPropAcc[K] := nil; OPropNat[K] := 0;
    if K = OVLen then Continue;
    { a guard that failed: not again, unless the cache has seen more shapes since (tried in turn). A full cache
      (four shapes) is a site with more shapes than it holds: its guards would fail again on each recompile }
    if ((OFb(K) and ofbProp) <> 0) and not OPropRetry(K) then Continue;
    case OOpOf(OIns(K)) of
      opGetProp, opGetMethod:
        begin
          IC := @OVTpl[K]^.ICs[OCU(OIns(K))];
          { one shape (its slot and shape constants in the code), or two to four (tried in turn) }
          if OICOk(IC) then
          begin
            OPropIC[K] := IC;
            if IC^.PolyCount = 1 then
            begin
              OPropSlot[K] := IC^.Poly0.Slot;
              OPropShape[K] := IC^.Poly0.Shape;
              OPropKind[K] := IC^.Poly0.Kind;
            end
            else OPropSlot[K] := 0;
            { a number now (the receiver as OSpecValue tells it): unboxed, as OSpec allows }
            V := OSpecValue(Fr, K, OB_(OIns(K)), 0);
            if IsObject(V) then
            begin
              R := OEntryFor(IC, ObjOf(V)^.Shape);
              if R >= 0 then
              begin
                V := OHolderSlot(V, OICEntry(IC, R));
                if IsInt(V) and (OSpec(K) <> vkNone) then
                begin
                  if ODblEntryHas(OICEntry(IC, R)) then OPropVK[K] := vkDbl else OPropVK[K] := OSpec(K);
                end
                else if (V < DOUBLE_LIMIT) and (OSpec(K) <> vkNone) then OPropVK[K] := vkDbl;
              end;
            end
            else if (IC^.PolyCount = 1) and (IC^.Poly0.Depth = 0) and (OSpec(K) <> vkNone) and
              (OOpOf(OIns(K)) = opGetProp) then
            begin
              { the receiver not known now (a loop's object, or one an inlined new made here: new Color(...).limit()'s
                this): a double when the slot has held one; of an inlined new's object, a number as its guards'
                feedback says (a failed unbox makes either tagged) }
              if ODblEntryHas(@IC^.Poly0) then OPropVK[K] := vkDbl
              else if ONewSiteOf(K, OB_(OIns(K))) >= 0 then OPropVK[K] := OSpec(K);
            end;
          end
          else if OOpOf(OIns(K)) = opGetProp then
          begin
            { a trivial getter's read: the receiver's own data property it returns }
            OPropAcc[K] := OAccFold(IC);
            if OPropAcc[K] <> nil then
            begin
              OPropIC[K] := IC;
              OPropSlot[K] := OPropAcc[K]^.TrivGetIC^.Poly0.Slot;
              OPropShape[K] := IC^.Poly0.Shape;
              OPropKind[K] := IC^.Poly0.Kind;
            end
            else if ODVLenFold(IC) then
            begin
              { a DataView's byteLength: an int }
              OPropIC[K] := IC;
              OPropNat[K] := 1;
              OPropSlot[K] := 0;
              OPropShape[K] := IC^.Poly0.Shape;
              OPropKind[K] := IC^.Poly0.Kind;
              if OSpec(K) <> vkNone then OPropVK[K] := vkInt;
            end;
          end;
        end;
      opNewObj: OPropShape[K] := ODefShape[K];
      opNew:
        if (OVRole[K] = 1) and OSites[OVSite[K]].IsNew then
        begin
          OPropShape[K] := PShape(OSites[OVSite[K]].Tc^.CtorRootShape);
          OAllocCap[K] := Max(4, OSites[OVSite[K]].Tc^.ExpectedProps);
        end;
      opDefProp:
        if ODefSlot[K] >= 0 then
        begin
          OPropSlot[K] := ODefSlot[K];
          OPropShape[K] := ODefShape[K];
          OPropNew[K] := ODefNew[K];
        end;
      opDefField:
        begin
          { a class field's cached add transition (as the baseline's), for an okPlain receiver only: the node checks
            the kind as well as the shape (OPropReceiver) }
          IC := @OVTpl[K]^.ICs[OCU(OIns(K))];
          if (IC^.Shape <> nil) and not IC^.Shape^.IsDict and (IC^.NewShape <> nil) and not IC^.NewShape^.IsDict and
             (IC^.Slot >= 0) and (IC^.NewShape^.Count - 1 = IC^.Slot) then
          begin
            OPropSlot[K] := IC^.Slot;
            OPropShape[K] := IC^.Shape;
            OPropKind[K] := okPlain;
            OPropNew[K] := IC^.NewShape;
            OPropIC[K] := IC;
          end;
        end;
      opSetProp:
        begin
          { an own store, or an add transition (checked still cached: a prototype change forgets it; for an okPlain
            receiver only, as the baseline's: the node checks the kind as well as the shape, OPropReceiver) }
          IC := @OVTpl[K]^.ICs[OCU(OIns(K))];
          if (IC^.Shape <> nil) and not IC^.Shape^.IsDict and (IC^.Slot >= 0) and
             ((IC^.NewShape = nil) or (not IC^.NewShape^.IsDict and (IC^.NewShape^.Count - 1 = IC^.Slot))) then
          begin
            OPropSlot[K] := IC^.Slot;
            OPropShape[K] := IC^.Shape;
            if IC^.NewShape <> nil then OPropKind[K] := okPlain;
            OPropNew[K] := IC^.NewShape;
            OPropIC[K] := IC;
          end;
        end;
      opGetGlobal:
        begin
          { the global object's own data property (as JH_GetGlobal's cache) }
          IC := @OVTpl[K]^.ICs[OCU(OIns(K))];
          if (IC^.Shape <> nil) and (IC^.Slot >= 0) then
          begin
            OPropSlot[K] := IC^.Slot;
            OPropShape[K] := IC^.Shape;
          end;
        end;
      opGetLength:
        begin
          V := OSpecValue(Fr, K, OB_(OIns(K)), 0);
          if IsString(V) then OPropSlot[K] := LEN_STR
          else if IsObject(V) then
          begin
            if (PObj(PtrOf(V))^.OKind = okArray) and ((PObj(PtrOf(V))^.OFlags and ofBigLen) = 0) and
               (PObj(PtrOf(V))^.Elements <> nil) then OPropSlot[K] := LEN_ARRAY
          end
          { an inlined callee's receiver has no value in the frame yet: an array speculated (guarded) }
          else if OVRole[K] = 2 then OPropSlot[K] := LEN_ARRAY;
        end;
    end;
  end;
  { PC 0, a loop's header (a backward jump's target) or a generator's first resumption (after its opGenStart) }
  if (PC <> 0) and (OOpOf(OT^.Code[PC - 1]) <> opGenStart) then
  begin
    R := -1;
    for K := PC to OT^.CodeLen - 1 do
      if (OOpOf(OT^.Code[K]) = opJmp) and (K + 1 + OC(OT^.Code[K]) = PC) then begin R := K; Break; end;
    if R < 0 then Exit;
  end;
  Iter := 0;
  repeat
    Inc(Iter);
    if Iter > 12 then
    begin
      if OptLog then WriteLn(ErrOutput, 'opt ', OptName(OT), ' pc ', PC, ' given up (kinds do not settle)');
      Exit;
    end;
    OB := nil;
    if not OBuildBlocks then Exit;
    if OInferKinds(Kinds) then Break;
    if OInlBanned then begin Again := True; Break; end;
  until False;
  if Again then Continue;
  { an inlined callee instruction the tier did not take: that call is not inlined }
  for K := OT^.CodeLen + 1 to OVLen - 1 do
    if (OVRole[K] = 2) and ((OExit[K] and not (OOpOf(OIns(K)) in [opThrow, opThrowConst]) and not OColdIC(K)) or
       (OEmbed[K] and not (OOpOf(OIns(K)) in OINL_EMBED))) and
       not OInlBan[OSites[OVSite[K]].K] then
    begin
      if OptLog then WriteLn(ErrOutput, 'ban at ', K, ' op ', OOpOf(OIns(K)), ' exit ', OExit[K]);
      OInlBan[OSites[OVSite[K]].K] := True;
      Again := True;
    end;
  until not Again;
  OComputeLiveness;
  { an entry register live but of an unknown kind stays tagged }
  for R := 0 to ORegs - 1 do
    if OB[0].InKinds[R] = vkNone then OB[0].InKinds[R] := vkTag;
  if not OBuildSSA then Exit;
  OVDescCount := 0;
  OMatMax := 0;
  SetLength(OVDropReg, ORegs);
  for R := 0 to ORegs - 1 do OVDropReg[R] := False;
  if OptVirt < 0 then
    if GetEnvironmentVariable('GOCCIA_OPTVIRT') = '0' then OptVirt := 0 else OptVirt := 1;
  if (OptVirt = 1) and OT^.NoHandlers and not OVirtualize then Exit;
  if not OProfitable then Exit;
  OTruncAdds;
  OModTruthy;
  OTAGroups;
  OAllocate;
  { (before the code: published, that stays until the engine ends) }
  if OInfo^.Table = nil then Tbl := GetMem(OT^.CodeLen * SizeOf(PtrUInt));
  Code := OEmit;
  if Code = nil then Exit;
  { installed: the template's table with this entry }
  if OInfo^.Table = nil then
  begin
    Move(OInfo^.BaseTable^, Tbl^, OT^.CodeLen * SizeOf(PtrUInt));
    OInfo^.Table := Tbl;
    Tbl := nil;
  end;
  OInfo^.Table[PC] := PtrUInt(Code);
  OT^.JitTable := OInfo^.Table;
  { this engine's counted or frame-bounded runs stay in the interpreter (JitBlockedNow) }
  OptInstalled := True;
  Result := True;
end;

function OptCompile(Fr: PFrame; PC: Integer): Boolean;
var Tbl: PPtrUInt; Info: POptInfo; Descs, Defs, Privs, K: Integer;
begin
  Result := False;
  ORefused := False;
  Info := POptInfo(Fr^.Tpl^.Opt);
  Descs := Length(Info^.Descs);
  Defs := JitDefListCount;
  Privs := JitPrivListCount;
  Tbl := nil;
  try
    Result := OptCompileRegion(Fr, PC, Tbl);
  except
    on EOutOfMemory do
    begin
      { as JitCompile: the baseline's code runs on. (The descriptors' array keeps its length: making it shorter can
        take memory) }
      JitTablesFree;
      for K := Descs to High(Info^.Descs) do
      begin
        FreeMem(Info^.Descs[K]);
        Info^.Descs[K] := nil;
      end;
      ORefused := True;
    end;
  end;
  if Tbl <> nil then FreeMem(Tbl);
  if not Result then JitDropCaches(Defs, Privs);
end;

procedure OptReadNoEmbed;
var S: string; P, V: Integer;
begin
  S := GetEnvironmentVariable('GOCCIA_OPTNOEMBED') + ',';
  while S <> ',' do
  begin
    P := Pos(',', S);
    V := StrToIntDef(Copy(S, 1, P - 1), -1);
    if V = 999 then FillChar(OptNoEmbed, SizeOf(OptNoEmbed), 1)
    else if (V >= 0) and (V < 256) then OptNoEmbed[V] := True;
    Delete(S, 1, P);
    if S = '' then Break;
  end;
end;

function OptName(T: PFuncTemplate): string;
begin
  if T^.Name <> nil then Result := string(StrToUnicode(T^.Name)) else Result := '?';
end;

{ XJitRun's hook: the template's region at PC optimized when its counter ran out (PC 0 or a loop header); too
  many deopts first drop the optimized code }
{ whether a region can start at PC of T: its first instruction or a loop's header (a backward jump's target) }
function OIsEntry(T: PFuncTemplate; PC: Integer): Boolean;
var K: Integer;
begin
  if PC = 0 then Exit(True);
  { a generator's first resumption (the instruction after its opGenStart): XJitGenStart asks there }
  if OOpOf(T^.Code[PC - 1]) = opGenStart then Exit(True);
  for K := PC to T^.CodeLen - 1 do
    if (OOpOf(T^.Code[K]) = opJmp) and (K + 1 + OC(T^.Code[K]) = PC) then Exit(True);
  Result := False;
end;

{ the header of the innermost loop of T around PC (a backward jump at or past PC to at or before it), -1 none }
function OLoopAround(T: PFuncTemplate; PC: Integer): Integer;
var K, H: Integer;
begin
  Result := -1;
  for K := PC to T^.CodeLen - 1 do
    if (OOpOf(T^.Code[K]) = opJmp) and (OC(T^.Code[K]) < 0) then
    begin
      H := K + 1 + OC(T^.Code[K]);
      if (H <= PC) and (H > Result) then Result := H;
    end;
end;

{ whether the loop at header PC still has calls that have not run: a method whose inline cache is empty, or a
  callee not compiled yet (lazily compiled bodies: no code to inline) }
function OLoopCold(Fr: PFrame; T: PFuncTemplate; PC: Integer): Boolean;
var Lo, Hi, K, P: Integer; I, W: QWord; IC: PPropIC; V: TValue; Clo: PObj;
begin
  Result := False;
  if not OLoopSpan(T, PC, Lo, Hi) then Exit;
  if IsObject(Fr^.Closure) then Clo := ObjOf(Fr^.Closure) else Clo := nil;
  for K := Lo to Hi do
  begin
    I := T^.Code[K];
    if not (OOpOf(I) in [opCall, opNew]) then Continue;
    { the callee register's writer just before (a method or property read) }
    for P := K - 1 downto Max(Lo, K - 8) do
    begin
      W := T^.Code[P];
      if (OOpOf(W) in [opGetMethod, opGetProp]) and (OA(W) = OA(I)) then
      begin
        IC := @T^.ICs[OCU(W)];
        if (IC^.PolyCount = 0) and (IC^.Poly0.Shape = nil) then Exit(True);
        Break;
      end;
      if OWrites(W) = OA(I) then Break;
    end;
    V := OStaticValue(T, Clo, K, OA(I), 0);
    if IsObject(V) and (ObjOf(V)^.OKind = okFunction) and (PFuncTemplate(ObjOf(V)^.Native)^.CodeLen = 0) then
      Exit(True);
  end;
end;

{ whether template T calls a function it read from an upvalue (the callee then differs between its closures: a
  filter's callback), as far as the instructions before the call in its straight-line run show }
function OHasUpvCall(T: PFuncTemplate): Boolean;
var K, J, R: Integer;
begin
  Result := False;
  for K := 0 to T^.CodeLen - 1 do
  begin
    if InsOp(T^.Code[K]) <> opCall then Continue;
    R := Integer((T^.Code[K] shr 8) and $FFFF);
    J := K - 1;
    while (J >= 0) and (K - J <= 16) do
    begin
      if InsOp(T^.Code[J]) in [opJmp, opJT, opJF, opRet, opRetUndef, opYield] then Break;
      if Integer((T^.Code[J] shr 8) and $FFFF) = R then
      begin
        if InsOp(T^.Code[J]) = opGetUpv then Exit(True);
        if InsOp(T^.Code[J]) <> opMov then Break;
        R := Integer((T^.Code[J] shr 24) and $FFFF);
      end;
      Dec(J);
    end;
  end;
end;

procedure OptMaybe(Fr: PFrame; PC: Integer); noinline;
var Info: POptInfo; T: PFuncTemplate; Again: Boolean;
begin
  { no region under an instruction count or a frame bound, which its code does not keep (ADR 0276): a template
    compiled in an earlier, uncounted run on the same engine still asks here, from XJitRun and XJitGenStart }
  if InstrCounted or (FrameLimitBase <> FRAME_MAX) then Exit;
  Again := False;
  T := Fr^.Tpl;
  Info := POptInfo(T^.Opt);
  if Info^.Capped then
  begin
    { past the cap: the counter asks again only after 2^31 count-downs, and a region's code that still runs in a
      frame may count deopts, which no longer drop anything }
    Info^.Count := High(Integer);
    Info^.Deopts := 0;
    Exit;
  end;
  if Info^.Deopts > OPT_MAX_DEOPTS then
  begin
    { the speculation failed too often: back to the baseline's own table (its blocks' leaders, as JitCompile left
      it), and each region may be tried again (with the recorded feedback). The optimized table goes: compiled code
      reads it through Info^.Table at each use and XJitRun reads JitTable again after this call, so nothing holds
      it. Dropped and not freed, every template that deopted past the bound kept one until the process ended. The
      regions' code and BaseTable stay, as their code addresses BaseTable directly. }
    if (Info^.Table <> nil) and (Info^.Table <> Info^.BaseTable) then FreeMem(Info^.Table);
    T^.JitTable := Info^.LeadTable;
    Info^.Table := nil;
    Info^.Deopts := 0;
    { new feedback (bounded: bits are only ever set) is not a failed recompile, but a template keeps a cap }
    if (Info^.FbDrop <> 0) and (Info^.FbDrops < 64) then Inc(Info^.FbDrops) else Inc(Info^.Recompiles);
    Info^.FbDrop := 0;
    if Info^.PropRetry = 1 then Info^.PropRetry := 2;
    FillChar(Info^.Tried[0], Length(Info^.Tried), 0);
    if OptLog then WriteLn(ErrOutput, 'opt ', PtrUInt(T) and $FFFFFF, ' dropped after deopts, recompiles ', Info^.Recompiles,
      ' feedback drops ', Info^.FbDrops);
    { (marked, not dropped: T^.Opt nil left the record, BaseTable and Tried unowned until the process ended) }
    if Info^.Recompiles > 4 then
    begin
      Info^.Capped := True;
      Info^.Count := High(Integer);
      Exit;
    end;
  end;
  if Info^.Count > 0 then Exit;
  { a generator's entry: its region would end at its opGenStart; the count stays run out for XJitGenStart, which
    asks at the body's first resumption with the frame as the body starts (a compiled opGenStart: not async) }
  if (PC = 0) and T^.IsGenerator and not T^.IsAsync then Exit;
  { not a region's entry (the count ran out where the interpreter came back in, after a call): asked again at the
    next count-down point, no attempt counted }
  if not OIsEntry(T, PC) then
  begin
    { the innermost loop around PC (a call in its body brings the interpreter back in after the call): its region
      compiled from the frame now, entered at the next back edge's count-down }
    PC := OLoopAround(T, PC);
    if (PC < 0) or (Info^.Tried[PC] in [1, 2]) then
    begin
      Info^.Count := OPT_HOT shl Min(Info^.Fails, 20);
      Exit;
    end;
    Again := True;
  end;
  { the next run: longer after each region that was not optimized (a template without one stops asking) }
  Info^.Count := OPT_HOT shl Min(Info^.Fails, 20);
  if Info^.Tried[PC] in [1, 2] then
  begin
    Inc(Info^.Fails);
    Exit;
  end;
  { a loop whose calls have not all run yet: asked again soon (Tried 10 .. 12 the times postponed) }
  if (Info^.Tried[PC] < 13) and OLoopCold(Fr, T, PC) then
  begin
    if Info^.Tried[PC] < 10 then Info^.Tried[PC] := 10 else Inc(Info^.Tried[PC]);
    Info^.Count := OPT_HOT div 4;
    if OptLog then WriteLn(ErrOutput, 'opt ', OptName(T), ' pc ', PC, ' postponed (calls not run yet)');
    Exit;
  end;
  if JitNoPlace or ((OptMax >= 0) and (OptCompiles >= OptMax)) then Exit;
  Inc(OptCompiles);
  if OptCompile(Fr, PC) then
  begin
    Info^.Tried[PC] := 1;
    if Again then Info^.Count := 1;
  end
  else
  begin
    { a first estimate that failed for the callees this frame's calls have, a callee read from an upvalue among
      them: asked again a few times, each after a longer count, since the template's other closures may call ones
      the tier inlines }
    if OQuickFailed and not ORefused and OHasUpvCall(T) and (Info^.Tried[PC] < 20 + OPT_QUICK_RETRIES) then
    begin
      if Info^.Tried[PC] < 20 then Info^.Tried[PC] := 20 else Inc(Info^.Tried[PC]);
    end
    { (refused memory says nothing about the region) }
    else if not ORefused then Info^.Tried[PC] := 2;
    Inc(Info^.Fails);
    Info^.Count := OPT_HOT shl Min(Info^.Fails, 20);
  end;
  if OptLog and ORefused then
  begin
    { (the tables that the line below reads are gone) }
    WriteLn(ErrOutput, 'opt ', OptName(T), ' pc ', PC, ' refused memory');
    Flush(ErrOutput);
    Exit;
  end;
  if OptLog then
    WriteLn(ErrOutput, 'opt ', OptName(T), ' pc ', PC, ' len ', T^.CodeLen, ' ok ', Info^.Tried[PC] = 1,
      ' nodes ', ONCount, ' blocks ', OBCount, ' spills ', OSpills, ' recompiles ', Info^.Recompiles, ' bytes ', JitLen,
      ' loop views ', OLTCCount, ' quiet loops ', OLoopOnceCount, ' inlined ', OSiteCount, OSiteList, ' embeds', OEmbedList, ' exits', OExitList);
  if OptLog then Flush(ErrOutput);
end;

function InlinedFrameCount(I: Integer): Integer;
begin
  if Frames[I].Inl = nil then Result := 0 else Result := POInlDesc(Frames[I].Inl)^.N;
end;

procedure InlinedFrame(I, J: Integer; out Closure: TValue; out Tpl: PFuncTemplate; out Base, Argc: Integer);
var D: POInlDesc;
begin
  D := POInlDesc(Frames[I].Inl);
  Base := Frames[I].Base + D^.Lv[J].A + 1;
  Closure := VStack[Base - 1];
  Tpl := D^.Lv[J].T;
  Argc := D^.Lv[J].Argc;
end;
