{ ---------------- the baseline JIT (x86-64): a template's fast paths as straight-line machine code ----------------

  The frame stays the interpreter's: the registers live in the value stack and no machine register holds a value
  across instructions, so the code can stop before any instruction and the interpreter carry on there. Every guard
  that fails jumps to its instruction's exit, which returns that instruction's PC; the instruction then runs in
  FastLoop or Execute. Calls, returns, allocation and anything that can throw stay the interpreter's. FastLoop
  enters the code at a frame's first instruction, on a return into a compiled frame and at a backward jump; the
  code runs until an instruction it does not take, in the same frame.

  Machine registers: rbx the frame's registers (R), r12 the frame record, ebp the flags; rax, rcx, rdx, rsi,
  rdi, r8-r11 and xmm0-1 are scratch. The value stack and the nursery's bounds are this thread's threadvars: the
  code belongs to the thread that compiled it, so it reads and writes them by their distance from the instruction
  (JVar), in a program and in a library alike (ADR 0399). Entry: rdi R, rsi the instruction's code, rdx Fr, ecx the
  flags (the System V order FPC uses). }

{$IFDEF GOCCIA_JIT}
type
  { the code at Target (an instruction's entry, from JitTable) for frame Fr; Flags 1: XJitCall's frame }
  TJitFn = function(R: PValue; Target: Pointer; Fr: PFrame; Flags: Integer): Integer;
  TJitFix = record
    At: Integer;        { the rel32 field }
    Target: Integer;    { >= 0 a bytecode PC's code; < 0 the exit of PC -1 - Target }
    Refund: Integer;    { the instruction count units the jump gives back first (FixRefund): the instructions of
                          its block charged ahead that will not run from its target }
  end;

const
  jAX = 0; jCX = 1; jDX = 2; jBX = 3; jSP = 4; jBP = 5; jSI = 6; jDI = 7;
  jR8 = 8; jR9 = 9; jR10 = 10; jR11 = 11; jR12 = 12; jR13 = 13; jR14 = 14; jR15 = 15;
  ccO = 0; ccB = 2; ccAE = 3; ccE = 4; ccNE = 5; ccBE = 6; ccA = 7; ccS = 8; ccNS = 9; ccP = $A; ccL = $C; ccGE = $D;
  ccLE = $E; ccG = $F;
  JIT_MAX_CODE_BYTES = 4 * 1024 * 1024;
  JIT_PAGE = 4096;
  { how far a mapping's start may be from the thread's variables (a displacement reaches 2 GB: the rest is the code's
    own length and the variables'), and the places tried for one (JitMapNear) }
  JIT_NEAR = Int64(2000) * 1024 * 1024;
  JIT_NEAR_STEP = 32 * 1024 * 1024;
  JIT_NEAR_STEPS = 60;
  { membarrier(2) commands (linux/membarrier.h) }
  MEMBARRIER_CMD_QUERY = 0;
  MEMBARRIER_CMD_PRIVATE_EXPEDITED_SYNC_CORE = 1 shl 5;
  MEMBARRIER_CMD_REGISTER_PRIVATE_EXPEDITED_SYNC_CORE = 1 shl 6;

var
  JitEnabled: Integer = -1;        { -1 not read yet (GOCCIA_JIT=0 turns the JIT off), 0 off, 1 on }
  JitSyncCore: Boolean = False;    { membarrier's SYNC_CORE registered for the process (JitOn; Linux) }

threadvar { thread-scratch: the compiler's, for the template it compiles }
  JitBuf: array of Byte;           { the code being emitted }
  JitCap: Integer;                 { JitGrow's limit: past it the next JB, JD or JQ grows JitBuf }
  JitLen: Integer;
  JitTargetRoom: Integer;          { JitAlignTarget's: JIT_TARGET_ROOM in the optimizing tier's code, else 0 (JitRewind) }
  JitPadAt, JitPadEnd: Integer;    { the last no-ops it wrote in this code: from and to, -1 for none (JitStillAt) }
  { the instructions in JitBuf that name a threadvar (JVar): where their displacement is and where they end }
  JitVarRefs: array of record At, Next: Integer; end;
  JitVarRefCount: Integer;
  JitFixes: array of TJitFix;
  JitFixCount: Integer;
  JitNative: array of Integer;     { each PC's code offset }
  JitExitOf: array of Integer;     { each PC's exit stub offset (-1 none yet) }
  JitTakenAt: array of Boolean;    { each PC: compiled (an entry), or only its exit }
  JitLoopHead: array of Boolean;   { each PC: a back edge's target }
  JitHeadEntry: array of Integer;  { each loop header: its entry through the optimized table (code offset, -1 none) }
  JitTaken: Boolean;               { JitInstr compiled the instruction (False: its code is only its exit) }
  { the instruction count (JitCompile): the baseline code charges a block of instructions at its first (its leader)
    as the interpreter charges them one by one, and gives back what was charged ahead where the code leaves the
    block early (an exit, a throw, a helper that runs script code) }
  JitCharging: Boolean;            { JitCompile's emission (not the optimizing tier's, which reuses JitInstr) }
  JitCurPC: Integer;               { the instruction whose code is being emitted, or -1 }
  JitLeader: array of Boolean;     { each PC (and CodeLen): a block's first instruction, which charges the block }
  JitBlockEnd: array of Integer;   { each PC: its block's last instruction }
  JitUncharged: Integer;           { the units of the block past JitCurPC given back for now (a helper's call) }
  JitExitR: array of Integer;      { each PC's exit stub that gives back JitExitRN[PC] units (-1 none yet) }
  JitExitRN: array of Integer;
  JitFixDest: array of Integer;    { each fix's destination (JitCompile) }
  { the charges' cold blocks (JitCompile): the jl's rel32, where the code goes on, the units, the instruction the
    interpreter runs when the charge is refused }
  JitChargeFails: array of record At, Resume, N, PC: Integer; OutOfLine: Boolean; end;
  JitChargeInline: Boolean;        { the charges sit inline (compiled during a counted run) or out of line }
  JitChargeFailCount: Integer;

type
  { a fix of a generator's direct step (JitEmitDirect): its Target as AddFix's, PC the instruction it is in }
  TJitDFix = record
    At, Target, PC: Integer;
  end;
  { a yield whose step has a direct copy: Disp the resume entry's jump to its entry (patched once emitted) }
  TJitDYield = record
    Y, Disp: Integer;
  end;

const
  JIT_DIRECT_LIMIT = 4096;         { a direct step's bail counter past which its yield resumes the usual way }
  JIT_DIRECT_BAIL = 64;            { what a bail adds to it (a step done takes 1 off) }

var
  JitDirectEnv: Integer = -1;      { GOCCIA_JITDIRECT=0 turns the direct steps off (-1 not read yet) }

threadvar { thread-scratch: the compiler's, for the template it compiles }
  JitDirect: Boolean;              { emitting a generator's direct step: AddFix's fixes go to JitDFix }
  JitDFix: array of TJitDFix;
  JitDFixCount: Integer;
  JitDCurPC: Integer;
  JitDYield: array of TJitDYield;  { the template's yields with a direct step (JitDirectYields) }
  JitDYCount: Integer;
  JitDNormalAt: Integer;           { the resume entry past its dispatch to the direct steps }
  { the generator template the optimizing tier saw an embedded opIterNext step (nil: none) and its yield there, for
    JitInstr's inline copy of that step (JitInlineGenStep); that copy's jumps to the stub's step and to the code
    after the instruction }
  JitIterGen: PFuncTemplate;
  JitIterY: Integer;
  { that step's once bit (the optimizing tier's OLoopOnce, its byte's offset from rsp, -1 none, and its mask): set,
    its loop wrote neither the iterator's register nor its next's since a pass checked what cannot change about
    them (a generator, its next the intrinsic one, its template JitIterGen's), and the step checks the rest only }
  JitIterOnceD: Integer;
  JitIterOnceM: Byte;
  { its loop's whole once slot (offset from rsp, -1 none), cleared before the stub's step runs a generator's code;
    with JitIterQuiet (a loop that stores nothing else, OLoopOnceSet's Quiet) the bit also stands for the checks of
    what only code can change: the generator's state, the realm flag and the bail counter }
  JitIterClearD: Integer;
  JitIterQuiet: Boolean;
  JitIGFix, JitIGAft: array of Integer;
  JitIGFixN, JitIGAftN: Integer;
  { JitTypedDirect's last typed step: whether a run of it that ends at a yield leaves the step's entry checks true
    for the next run (every yield it reaches is Y's, where each register the entry checks holds an int) }
  JitTDOnceOk: Boolean;

type
  TJitCodeMapping = record
    Address: Pointer;
    Size: PtrUInt;
  end;

threadvar
  JitCodeMappings: array of TJitCodeMapping;
  JitCodeMappingCount: Integer;
  { the sealed mapping of code nothing runs any more (ReleaseScriptCode), Size its pages' bytes: the next template's
    code that fits takes it, instead of a new mapping (nil Address: none) }
  JitSpareCode: TJitCodeMapping;
  JitCompiled: Boolean;            { the engine compiled something: it counts in JitEngines }
  JitPlaceTried: Boolean;          { JitHasPlace looked for a place }
  JitNoPlace: Boolean;             { there is no place for code, or it may not be executable: the engine compiles
                                     nothing more }

threadvar { thread-scratch: a wish: after an engine that left another one, the system picks the place }
  JitNextCode: Pointer;            { where the thread's next code is asked for, past its last (JitMapNear; nil: no
                                     place found yet) }

threadvar
  { thread-owned: the thread's engines that compiled; with the last one go what they share (JitCompilerDone) }
  JitEngines: Integer;
  { thread-owned: the shared stubs' mappings }
  JitStubMappings: array[0..7] of TJitCodeMapping;
  { thread-owned: how many of them there are }
  JitStubMappingCount: Integer;

const
  JIT_HOT = 20;                    { a template's entries before it is compiled (GOCCIA_JIT_HOT overrides) }
  JIT_LINE = 64;                   { a cache line's bytes: a compiled loop's header starts at one (JitAlignLine) }
  JIT_TARGET_ROOM = 16;            { another jump target with this many bytes or fewer left in its line starts at the
                                     next one, in the optimizing tier (JitAlignTarget) }
  JIT_MAX_DEPTH = 256;             { code activations nested on the native stack where its bounds are unknown }
  JIT_STACK_MARGIN = 256 * 1024;   { native stack kept free below compiled code, above NativeStackLimit; less on a
                                     small stack (NativeStackShare) }
  JIT_UNKNOWN_STACK = 192 * 1024;  { where the stack's bounds are unknown: the native stack compiled code may take
                                     below the frame that first set the thread's bounds up }

threadvar { thread-scratch: the compiler's, for the template it compiles }
  JitPairPC: Integer;                  { the baseline's opIterNext that JH_IterNextPair steps (JitPairPattern) }
  JitSlowJump: Integer;                { >= 0: the instruction is a compare-and-jump to that PC (JH_JumpCmp) }
  JitSlow: Pointer;                    { the helper the instruction's failed guards call (nil: they exit) }
  JitSlowList: array of Integer;
  JitSlowCount: Integer;
  { the cold blocks JitCompile emits past the code: instruction PC (I), its helper, its jump target (or -1), the
    forward jumps to the block JitDeferJumps[First .. First + Count - 1]. Kind 0: the helper (the failed guards'
    slow block); 1: ICGetHit for R[A] (rax the object, rsi the IC), else the helper; 2 / 3: a typed array's
    element load into R[A] / store of R[V] (EmitTAElem: rax the object, rcx the index), else the helper }
  JitDefer: array of record PC: Integer; I: QWord; H: Pointer; Jump, First, Count, Kind, A, V: Integer; end;
  JitDeferCount: Integer;
  JitDeferJumps: array of Integer;
  JitDeferJumpCount: Integer;
  { JitYieldLive's liveness of the template being compiled (JitYieldLiveT; nil: none yet), per PC }
  JitYieldLiveOf: array of QWord;
  JitYieldLiveT: PFuncTemplate;

{ JitBuf's room past JitLen: at least 8 bytes, so one check covers a dword or a qword }
procedure JitGrow; noinline;
begin
  SetLength(JitBuf, JitLen * 2 + 4096);
  JitCap := Length(JitBuf) - 8;
end;

procedure JB(X: Byte); inline;
begin
  if JitLen >= JitCap then JitGrow;
  JitBuf[JitLen] := X;
  Inc(JitLen);
end;

procedure JD(X: Cardinal); inline;
begin
  if JitLen >= JitCap then JitGrow;
  PCardinal(@JitBuf[JitLen])^ := X;
  Inc(JitLen, 4);
end;

procedure JQ(X: QWord);
begin
  if JitLen >= JitCap then JitGrow;
  PQWord(@JitBuf[JitLen])^ := X;
  Inc(JitLen, 8);
end;

{ a REX prefix when W or a register past r7 needs one }
procedure JRex(W: Boolean; Reg, Index, Base: Integer);
var B: Byte;
begin
  B := $40;
  if W then B := B or 8;
  if Reg >= 8 then B := B or 4;
  if Index >= 8 then B := B or 2;
  if Base >= 8 then B := B or 1;
  if B <> $40 then JB(B);
end;

{ ModRM (and SIB) for [Base + Disp32] }
{ the ModRM byte (Reg, RM), the SIB byte when Sib >= 0, then the displacement in its shortest form: none for 0
  (unless the base is rbp or r13, whose mod 00 means no base), a byte for -128 .. 127, else 32 bits }
procedure JModDisp(Reg, RM, Base, Disp, Sib: Integer);
var Md: Integer;
begin
  if (Disp = 0) and ((Base and 7) <> 5) then Md := $00
  else if (Disp >= -128) and (Disp <= 127) then Md := $40
  else Md := $80;
  JB(Md or ((Reg and 7) shl 3) or RM);
  if Sib >= 0 then JB(Sib);
  if Md = $40 then JB(Byte(Disp and $FF))
  else if Md = $80 then JD(Cardinal(Disp));
end;

procedure JMem(Reg, Base, Disp: Integer);
begin
  if (Base and 7) = 4 then JModDisp(Reg, 4, Base, Disp, $24)
  else JModDisp(Reg, Base and 7, Base, Disp, -1);
end;

{ [Base + Index * 8 + Disp] (Index not rsp) }
procedure JMemIdx(Reg, Base, Index, Disp: Integer);
begin
  JModDisp(Reg, 4, Base, Disp, $C0 or ((Index and 7) shl 3) or (Base and 7));
end;

procedure JModRR(Reg, RM: Integer);
begin
  JB($C0 or ((Reg and 7) shl 3) or (RM and 7));
end;

procedure MovRM(Dst, Base, Disp: Integer);          { mov Dst, [Base + Disp] (64-bit) }
begin JRex(True, Dst, 0, Base); JB($8B); JMem(Dst, Base, Disp); end;

procedure MovMR(Base, Disp, Src: Integer);          { mov [Base + Disp], Src }
begin JRex(True, Src, 0, Base); JB($89); JMem(Src, Base, Disp); end;

procedure MovRMIdx(Dst, Base, Index, Disp: Integer);
begin JRex(True, Dst, Index, Base); JB($8B); JMemIdx(Dst, Base, Index, Disp); end;

procedure MovMRIdx(Base, Index, Disp, Src: Integer);
begin JRex(True, Src, Index, Base); JB($89); JMemIdx(Src, Base, Index, Disp); end;

procedure Mov32RM(Dst, Base, Disp: Integer);        { mov Dst32, [Base + Disp] (zero-extends) }
begin JRex(False, Dst, 0, Base); JB($8B); JMem(Dst, Base, Disp); end;

procedure MovzxBRM(Dst, Base, Disp: Integer);       { movzx Dst32, byte [Base + Disp] }
begin JRex(False, Dst, 0, Base); JB($0F); JB($B6); JMem(Dst, Base, Disp); end;

procedure MovzxWRM(Dst, Base, Disp: Integer);       { movzx Dst32, word [Base + Disp] }
begin JRex(False, Dst, 0, Base); JB($0F); JB($B7); JMem(Dst, Base, Disp); end;

{ a shape's address for machine code to compare with: its record is pinned (Goccia.Core TShape.Pinned), so code that
  reads its prototype through it never reads a freed record }
function JitPin(S: Pointer): QWord;
begin
  if S <> nil then PShape(S)^.Pinned := True;
  Result := QWord(PtrUInt(S));
end;

procedure MovRI(Dst: Integer; Imm: QWord);          { mov Dst, Imm (32-bit form when it zero-extends) }
begin
  if Imm <= $FFFFFFFF then
  begin
    JRex(False, 0, 0, Dst); JB($B8 + (Dst and 7)); JD(Cardinal(Imm));
  end
  else
  begin
    JRex(True, 0, 0, Dst); JB($B8 + (Dst and 7)); JQ(Imm);
  end;
end;

procedure MovRR(Dst, Src: Integer);                 { mov Dst, Src (64-bit) }
begin JRex(True, Src, 0, Dst); JB($89); JModRR(Src, Dst); end;

{ Op Dst, Src: $01 add, $09 or, $21 and, $29 sub, $31 xor, $39 cmp, $85 test }
procedure AluRR(Op: Byte; Dst, Src: Integer; W: Boolean);
begin JRex(W, Src, 0, Dst); JB(Op); JModRR(Src, Dst); end;

{ /N Dst, Imm (8 bits sign-extended when it fits, else 32): 0 add, 1 or, 4 and, 5 sub, 6 xor, 7 cmp }
procedure AluRI(N, Dst, Imm: Integer; W: Boolean);
begin
  JRex(W, 0, 0, Dst);
  if (Imm >= -128) and (Imm <= 127) then begin JB($83); JModRR(N, Dst); JB(Byte(Imm and $FF)); end
  else begin JB($81); JModRR(N, Dst); JD(Cardinal(Imm)); end;
end;

procedure Cmp32RM(Reg, Base, Disp: Integer);        { cmp Reg32, [Base + Disp] }
begin JRex(False, Reg, 0, Base); JB($3B); JMem(Reg, Base, Disp); end;

procedure CmpRM(Reg, Base, Disp: Integer);          { cmp Reg, [Base + Disp] (64-bit) }
begin JRex(True, Reg, 0, Base); JB($3B); JMem(Reg, Base, Disp); end;

{ /N Dst, Count: 4 shl, 5 shr, 7 sar }
procedure ShiftRI(N, Dst, Count: Integer; W: Boolean);
begin JRex(W, 0, 0, Dst); JB($C1); JModRR(N, Dst); JB(Count); end;

procedure Imul32(Dst, Src: Integer);                { imul Dst32, Src32 }
begin JRex(False, Dst, 0, Src); JB($0F); JB($AF); JModRR(Dst, Src); end;

{ the units a jump from JitCurPC's code to Target gives back: its block's instructions past it, charged at the
  block's leader, less those a helper's call has given back for now (JitUncharged), and the instruction itself
  when the jump is its own exit (the interpreter runs it, and charges it, again) }
function FixRefund(Target: Integer): Integer;
begin
  Result := 0;
  if not JitCharging or (JitCurPC < 0) then Exit;
  Result := JitBlockEnd[JitCurPC] - JitCurPC - JitUncharged;
  if (Target < 0) and (-1 - Target = JitCurPC) then Inc(Result);
end;

procedure AddFix(Target: Integer);
begin
  if JitDirect then
  begin
    if JitDFixCount >= Length(JitDFix) then SetLength(JitDFix, JitDFixCount * 2 + 64);
    JitDFix[JitDFixCount].At := JitLen;
    JitDFix[JitDFixCount].Target := Target;
    JitDFix[JitDFixCount].PC := JitDCurPC;
    Inc(JitDFixCount);
    JD(0);
    Exit;
  end;
  if JitFixCount >= Length(JitFixes) then SetLength(JitFixes, JitFixCount * 2 + 256);
  JitFixes[JitFixCount].At := JitLen;
  JitFixes[JitFixCount].Target := Target;
  JitFixes[JitFixCount].Refund := FixRefund(Target);
  Inc(JitFixCount);
  JD(0);
end;

procedure JccPC(CC, PC: Integer);                   { jcc to PC's code }
begin JB($0F); JB($80 or CC); AddFix(PC); end;

procedure JmpPC(PC: Integer);
begin JB($E9); AddFix(PC); end;

const
  JIT_EPILOGUE = MaxInt;           { a fix's Target: the epilogue (eax already the result) }
  JIT_THROW = MaxInt - 1;          { a fix's Target: the shared throw exit (eax -1, then the epilogue) }

procedure JmpEpilogue;
begin JB($E9); AddFix(JIT_EPILOGUE); end;

procedure JccThrow(CC: Integer);                    { jcc to the code's throw exit: it returns -1 }
begin JB($0F); JB($80 or CC); AddFix(JIT_THROW); end;

procedure JitAlignTarget; forward;
function JccFwd(CC: Integer): Integer; forward;
function JmpFwd: Integer; forward;
procedure PatchHere(At: Integer); forward;

{ whether no code but a jump target's no-ops (JitAlignTarget) was emitted since position At; never for -1, which a
  caller keeps for no position }
function JitStillAt(At: Integer): Boolean; inline;
begin
  Result := (At = JitLen) or ((At = JitPadAt) and (JitPadEnd = JitLen));
end;

procedure AddSlow(At: Integer);                     { a forward jump to the instruction's slow block }
begin
  if JitSlowCount >= Length(JitSlowList) then SetLength(JitSlowList, JitSlowCount * 2 + 16);
  JitSlowList[JitSlowCount] := At;
  Inc(JitSlowCount);
end;

procedure JccExit(CC, PC: Integer);                 { jcc to PC's exit: the interpreter runs PC }
begin
  if JitSlow <> nil then
  begin
    { the instruction's slow path (its helper) instead }
    if JitSlowCount >= Length(JitSlowList) then SetLength(JitSlowList, JitSlowCount * 2 + 16);
    JitSlowList[JitSlowCount] := JccFwd(CC);
    Inc(JitSlowCount);
    Exit;
  end;
  JB($0F); JB($80 or CC); AddFix(-1 - PC);
end;

procedure JmpExit(PC: Integer);
begin JB($E9); AddFix(-1 - PC); end;

function JccFwd(CC: Integer): Integer;              { a forward jcc within the instruction; PatchHere ends it }
begin JB($0F); JB($80 or CC); Result := JitLen; JD(0); end;

function JmpFwd: Integer;
begin JB($E9); Result := JitLen; JD(0); end;

procedure PatchHere(At: Integer);
var D: Cardinal;
begin
  JitAlignTarget;
  D := Cardinal(JitLen - (At + 4));
  JitBuf[At] := D and $FF; JitBuf[At + 1] := (D shr 8) and $FF;
  JitBuf[At + 2] := (D shr 16) and $FF; JitBuf[At + 3] := D shr 24;
end;

procedure CallAbs(Addr: Pointer);                   { call Addr (through rax) }
begin MovRI(jAX, QWord(PtrUInt(Addr))); JB($FF); JB($D0); end;

procedure MovqXR(X, R: Integer);                    { movq xmmX, R }
begin JB($66); JRex(True, X, 0, R); JB($0F); JB($6E); JModRR(X, R); end;

procedure MovqRX(R, X: Integer);                    { movq R, xmmX }
begin JB($66); JRex(True, X, 0, R); JB($0F); JB($7E); JModRR(X, R); end;

procedure SseRR(Prefix, Op: Byte; Dst, Src: Integer);   { addsd F2 58, subsd F2 5C, mulsd F2 59, ucomisd 66 2E }
begin JB(Prefix); JB($0F); JB(Op); JModRR(Dst, Src); end;

procedure Cvt32ToX(X, R: Integer);                  { cvtsi2sd xmmX, R32 }
begin JB($F2); JRex(False, X, 0, R); JB($0F); JB($2A); JModRR(X, R); end;

var
  JitVarVStack, JitVarNurseryStart, JitVarNurseryLimit, JitVarNurseryEnd, JitVarNurseryTop, JitVarArrayIterNext, JitVarGenNext, JitVarGlobalObj, JitVarGLexCells: PtrInt;   { threadvars, as offsets from JitVarBase }
  JitVarFrames, JitVarFrameTop, JitVarStackTop, JitVarJitDepth, JitVarJitDepthMax, JitVarStackFloor: PtrInt;
  JitVarFrameLimit, JitVarGenYielded, JitVarGenStepRet: PtrInt;
  JitVarCurNewTarget, JitVarNativeData, JitVarNativeSelf, JitVarMegaICTab, JitVarInterrupt, JitVarGCEpoch: PtrInt;
  JitVarArrayProto, JitVarObjectProto, JitVarHandlers, JitVarHandlerTop, JitVarOpenUpvals, JitVarOpenCount: PtrInt;
  JitVarInstrCounted, JitVarCoverageOn, JitVarProfileOn, JitVarFunctionProto, JitVarHIFPShape: PtrInt;
  JitVarGeneratorProto, JitVarIteratorProto, JitVarIterSelf, JitVarGIShapeGP, JitVarGIShapeIP, JitVarGISlotGP, JitVarGISlotIP,
    JitVarGIOkGP, JitVarGIOkIP, JitVarMapIterNext: PtrInt;
  { opGetIter's Map case: %Map.prototype%, %MapIteratorPrototype%, Map.prototype[@@iterator], MapSetIntrinsicIter's
    cached lookups of that and of the iterator prototype's next (shape, version, slot), the iterator's root shape }
  JitVarMapProto, JitVarMapIterProto, JitVarMapIterFn, JitVarMSIShape0, JitVarMSIShape1, JitVarMSIVer0, JitVarMSIVer1,
    JitVarMSISlot0, JitVarMSISlot1, JitVarMapIterShape: PtrInt;
  JitVarInstrLeft, JitVarFrameLimitBase, JitVarMultiRealm: PtrInt;

{ what the JitVar offsets count from: the running thread's block of threadvars, by one of them. The offsets are the
  same on every thread }
function JitVarBase: PtrUInt; inline;
begin
  Result := PtrUInt(@VStack);
end;

{ no-ops up to the next cache line's start, where a loop's header goes: a short loop's speed depends on where its
  instructions fall in the lines, and without this any change to the code before a loop could move it (ADR 0399). The
  code is mapped from a page's start (JitMapNear), so a line of JitBuf is one in memory too }
procedure JitAlignLine;
const
  Nops: array[1..9, 0..8] of Byte = (
    ($90, 0, 0, 0, 0, 0, 0, 0, 0), ($66, $90, 0, 0, 0, 0, 0, 0, 0), ($0F, $1F, $00, 0, 0, 0, 0, 0, 0),
    ($0F, $1F, $40, 0, 0, 0, 0, 0, 0), ($0F, $1F, $44, 0, 0, 0, 0, 0, 0), ($66, $0F, $1F, $44, 0, 0, 0, 0, 0),
    ($0F, $1F, $80, 0, 0, 0, 0, 0, 0), ($0F, $1F, $84, 0, 0, 0, 0, 0, 0), ($66, $0F, $1F, $84, 0, 0, 0, 0, 0));
var Left, Len, K: Integer;
begin
  Left := (-JitLen) and (JIT_LINE - 1);
  while Left > 0 do
  begin
    Len := Left;
    if Len > High(Nops) then Len := High(Nops);
    for K := 0 to Len - 1 do JB(Nops[Len, K]);
    Dec(Left, Len);
  end;
end;

{ another jump's target goes here: at the next cache line's start when little of this one is left (JitTargetRoom).
  A jump to a line's last bytes brings in an instruction or two and then needs the next line as well, and which
  targets fall there changes with every byte of code before them (ADR 0399) }
procedure JitAlignTarget;
var Left: Integer;
begin
  Left := (-JitLen) and (JIT_LINE - 1);
  if (Left = 0) or (Left > JitTargetRoom) then Exit;
  JitPadAt := JitLen;
  JitAlignLine;
  JitPadEnd := JitLen;
end;

{ opcode Op with the threadvar at Disp as its memory operand and Reg (or the opcode's extension) as its register;
  Imm the bytes of an immediate the caller emits after it. The code runs on the thread that compiles it only, so it
  names that thread's variable by its distance from the instruction (rip-relative), which JitPublish fills in }
procedure JVar(W: Boolean; Op: Byte; Reg, Disp, Imm: Integer);
begin
  JRex(W, Reg, 0, 0); JB(Op); JB($05 or ((Reg and 7) shl 3));
  if JitVarRefCount >= Length(JitVarRefs) then SetLength(JitVarRefs, JitVarRefCount * 2 + 64);
  JitVarRefs[JitVarRefCount].At := JitLen;
  JitVarRefs[JitVarRefCount].Next := JitLen + 4 + Imm;
  Inc(JitVarRefCount);
  JD(Cardinal(Disp));
end;

{ the code emitted from Start on is dropped; 0 starts another code, the baseline's or a stub's unless OEmit says }
procedure JitRewind(Start: Integer);
begin
  JitLen := Start;
  JitPadAt := -1;
  JitPadEnd := -1;
  if Start = 0 then JitTargetRoom := 0;
  while (JitVarRefCount > 0) and (JitVarRefs[JitVarRefCount - 1].At >= Start) do Dec(JitVarRefCount);
end;

{ mov Dst, the threadvar at Disp }
procedure MovRVar(Dst, Disp: Integer);
begin
  JVar(True, $8B, Dst, Disp, 0);
end;

{ mov Dst32, the threadvar at Disp }
procedure Mov32RVar(Dst, Disp: Integer);
begin
  JVar(False, $8B, Dst, Disp, 0);
end;

{ movsxd Dst, the dword threadvar at Disp }
procedure MovsxdRVar(Dst, Disp: Integer);
begin
  JVar(True, $63, Dst, Disp, 0);
end;

{ mov the threadvar at Disp, Src }
procedure MovVarR(Disp, Src: Integer);
begin
  JVar(True, $89, Src, Disp, 0);
end;

{ mov the threadvar at Disp, Src32 }
procedure Mov32VarR(Disp, Src: Integer);
begin
  JVar(False, $89, Src, Disp, 0);
end;

{ cmp the byte threadvar at Disp, Value }
procedure CmpVar8I(Disp: Integer; Value: Byte);
begin
  JVar(False, $80, 7, Disp, 1); JB(Value);
end;

{ mov the byte threadvar at Disp, Value }
procedure MovVar8I(Disp: Integer; Value: Byte);
begin
  JVar(False, $C6, 0, Disp, 1); JB(Value);
end;

{ op the dword threadvar at Disp, Value (an imm8; Ext the operation: 0 add, 5 sub, 7 cmp) }
procedure AluVar32I(Ext, Disp: Integer; Value: ShortInt);
begin
  JVar(False, $83, Ext, Disp, 1); JB(Byte(Value));
end;

{ a back edge's poll of a spent limit (Interrupt: a timeout, the memory limit): set, the exit to PC, where the
  interpreter's back edge aborts the run. Compared with r13, the pointer tag of a template's code, whose low half is
  zero: no constant in the instruction, which with a RIP-relative operand takes two places in the cache of decoded
  instructions of an Intel Sandy Bridge }
procedure JitPollExit(PC: Integer);
begin
  JVar(False, $39, jR13, JitVarInterrupt, 0);                                { cmp Interrupt, r13d }
  JB($0F); JB($85); AddFix(-1 - PC);                                         { jne: the exit at PC }
end;

{ cmp InstrCounted, 0: ZF clear in an instruction-counted run. With a constant, not with r13 as JitCharge: the call stubs
  use this, where r13 is &R[A] }
procedure JitCmpInstrCounted;
begin
  CmpVar8I(JitVarInstrCounted, 0);
end;

{ cmp FrameLimitBase, FRAME_MAX: ZF clear under a frame bound (MaxFrames) }
procedure JitCmpFrameBound;
begin
  JVar(False, $81, 7, JitVarFrameLimitBase, 4); JD(Cardinal(FRAME_MAX));
end;

{ sub InstrLeft, N (N 1 .. 127) }
procedure JitSubInstrLeft(N: Integer);
begin
  JVar(True, $83, 5, JitVarInstrLeft, 1); JB(Byte(N));
end;

{ add InstrLeft, N (N 1 .. 127) }
procedure JitAddInstrLeft(N: Integer);
begin
  JVar(True, $83, 0, JitVarInstrLeft, 1); JB(Byte(N));
end;

{ the charge of N instructions from PC on (1 .. 127), as the interpreter's before it runs each (ChargeInstruction):
  N units off InstrLeft, and with too few left the cold block (JitCompile), where JitChargeSlow charges them as the
  interpreter would, or the exit to PC when the cap refuses one }
procedure JitCharge(PC, N: Integer);
var Past: Integer;
begin
  Past := 0;
  { nothing counted (InstrCounted False): no charge, and no read-modify-write of InstrLeft on the way. The charge
    sits on the path the code was compiled for: inline when compiled during a counted run, else out of line with
    the uncounted path falling through }
  JVar(False, $38, jR13, JitVarInstrCounted, 0);                     { cmp InstrCounted, r13b (0: JitPollExit) }
  if JitChargeFailCount >= Length(JitChargeFails) then SetLength(JitChargeFails, JitChargeFailCount * 2 + 64);
  JitChargeFails[JitChargeFailCount].OutOfLine := not JitChargeInline;
  if JitChargeInline then
  begin
    JB($74); JB(0); Past := JitLen;                                  { je: past the charge }
    JitSubInstrLeft(N);
    JB($0F); JB($8C);                                                { jl: the cold block }
  end
  else
  begin
    JB($0F); JB($85);                                                { jne: the charge, out of line }
  end;
  JitChargeFails[JitChargeFailCount].At := JitLen;
  JD(0);
  if JitChargeInline then JitBuf[Past - 1] := Byte(JitLen - Past);
  JitChargeFails[JitChargeFailCount].Resume := JitLen;
  JitChargeFails[JitChargeFailCount].N := N;
  JitChargeFails[JitChargeFailCount].PC := PC;
  Inc(JitChargeFailCount);
end;

{ whether an instruction may sit inside a block, its leader charging it ahead: its code runs no script code and
  charges no native work (its helpers, JH_Arith and JH_Compare, which may call valueOf or toString, run with the
  rest of the block given back), and it leaves only to the next instruction, its own exit or a throw }
function JitBatchOp(Op: TOp): Boolean;
begin
  Result := Op in [opNop, opMov, opLoadI, opLoadUndef, opLoadNull, opLoadTrue, opLoadFalse, opLoadHole, opLoadK,
    opCheckHole, opGetUpv, opSetUpv, opAddI, opSubI, opIncI, opAdd, opSub, opMul, opBitAndI, opBitOrI, opBitXorI,
    opShlI, opShrI, opShr, opUShr, opUShrI, opBitAnd, opBitOr, opBitXor, opShl, opDiv, opMod, opNeg, opBitNot,
    opToNum, opToNumeric, opSEq, opSNe, opEq, opNe, opLt, opLe, opGt, opGe, opNot];
end;

const
  JIT_BLOCK_MAX = 127;             { a block's instructions at most (JitCharge's imm8) }

{ T's blocks from JitLeader (PC 0, the entry, jump and handler targets, and the instruction past one that is not a
  JitBatchOp already marked): a leader every JIT_BLOCK_MAX instructions at least, and each PC's block end }
procedure JitBlocks(T: PFuncTemplate);
var PC, Run: Integer;
begin
  Run := 0;
  for PC := 0 to T^.CodeLen - 1 do
  begin
    if JitLeader[PC] or (Run = JIT_BLOCK_MAX) then
    begin
      JitLeader[PC] := True;
      Run := 0;
    end;
    Inc(Run);
  end;
  JitLeader[T^.CodeLen] := True;
  for PC := T^.CodeLen - 1 downto 0 do
    if JitLeader[PC + 1] then JitBlockEnd[PC] := PC else JitBlockEnd[PC] := JitBlockEnd[PC + 1];
end;

{ cmp Reg32, the threadvar at Disp }
procedure Cmp32RVar(Reg, Disp: Integer);
begin
  JVar(False, $3B, Reg, Disp, 0);
end;

{ whether a frame pushed at FrameTop Reg32 (the stubs' r9) passes the frame bound FramesFull checks (FrameTop <
  FrameLimit - 2; FrameLimit 0 once a limit is spent or the run is aborted): Scratch32 = Reg + 2, then the signed
  compare; the caller's jge is its refusal }
procedure JitCmpFrameLimit(Reg, Scratch: Integer);
begin
  JRex(False, Scratch, 0, Reg); JB($8D); JMem(Scratch, Reg, 2);      { lea Scratch32, [Reg + 2] }
  Cmp32RVar(Scratch, JitVarFrameLimit);
end;

{ whether instruction I jumps backward (a loop's back edge, which the interpreter polls) }
function OIsCondJump(Op: TOp): Boolean; forward;

{ whether generator T's back edge at PC to the loop header H suspends on some path around the loop but can also be
  reached from H without passing a yield, an await or a yield* (an iteration that suspends nothing: a filter's
  continue). Such a back edge goes into the loop's region; one that only follows a suspension (each iteration
  suspends, as a range's does) keeps the count-down, since each step would enter and leave the region }
function JitQuietBackEdge(T: PFuncTemplate; H, PC: Integer): Boolean;
var Seen: array of Boolean; Work: array of Integer; NW, P, C, K, Hi: Integer; I: QWord; Susp: Boolean;
begin
  Result := False;
  { the loop: H up to its last back edge }
  Hi := PC;
  for K := PC to T^.CodeLen - 1 do
    if (InsOp(T^.Code[K]) = opJmp) and (K + 1 + Integer(SarInt64(Int64(T^.Code[K]), 40)) = H) then Hi := K;
  Susp := False;
  for K := H to Hi do
    if InsOp(T^.Code[K]) in [opYield, opYieldStar, opYieldStarAsync, opAwait] then Susp := True;
  if not Susp then Exit;
  SetLength(Seen, PC - H + 1);
  for K := 0 to PC - H do Seen[K] := False;
  SetLength(Work, 2 * (PC - H + 1) + 2);
  Work[0] := H; NW := 1;
  while NW > 0 do
  begin
    Dec(NW);
    P := Work[NW];
    if (P < H) or (P > PC) or Seen[P - H] then Continue;
    Seen[P - H] := True;
    if P = PC then Exit(True);
    I := T^.Code[P];
    C := Integer(SarInt64(Int64(I), 40));
    case InsOp(I) of
      opYield, opYieldStar, opYieldStarAsync, opAwait, opRet, opRetUndef, opThrow, opThrowConst: ;
      opJmp: begin Work[NW] := P + 1 + C; Inc(NW); end;
    else
      begin
        Work[NW] := P + 1; Inc(NW);
        if OIsCondJump(InsOp(I)) or (InsOp(I) = opIterNext) then begin Work[NW] := P + 1 + C; Inc(NW); end;
      end;
    end;
  end;
end;

function JitBackJump(I: QWord): Boolean;
begin
  Result := (TOp(I and $FF) in [opJmp, opJT, opJF, opJNullish, opJNotNullish, opJUndef, opJNotUndef, opJNLt, opJNLe,
    opJNGt, opJNGe, opJSEq, opJNSEq, opJNotArrIdx]) and (SarInt64(Int64(I), 40) < 0);
end;

procedure CmpBMI(Base, Disp: Integer; Imm: Byte);      { cmp byte [Base + Disp], Imm }
begin JRex(False, 0, 0, Base); JB($80); JMem(7, Base, Disp); JB(Imm); end;

procedure TestBMI(Base, Disp: Integer; Imm: Byte);     { test byte [Base + Disp], Imm }
begin JRex(False, 0, 0, Base); JB($F6); JMem(0, Base, Disp); JB(Imm); end;

procedure TestDMI(Base, Disp: Integer; Imm: Cardinal); { test dword [Base + Disp], Imm }
begin JRex(False, 0, 0, Base); JB($F7); JMem(0, Base, Disp); JD(Imm); end;

const
  { the dword at an object's OKind holds OKind in its low byte and OFlags in the next (TObj is packed): under this mask
    it is zero only for an okPlain object (okPlain is 0) that is extensible (OFlags 8 clear), so one test checks both }
  PLAIN_EXTENSIBLE_MASK = $FF or (8 shl 8);
{$if okPlain <> 0}
  {$error PLAIN_EXTENSIBLE_MASK needs okPlain to be 0}
{$endif}

{ test whether the object in Base is an extensible okPlain object: ZF set when it is }
procedure TestPlainExtensible(Base: Integer);
begin TestDMI(Base, PtrInt(@PObj(nil)^.OKind), PLAIN_EXTENSIBLE_MASK); end;

procedure MovsxdRM(Dst, Base, Disp: Integer);          { movsxd Dst, dword [Base + Disp] }
begin JRex(True, Dst, 0, Base); JB($63); JMem(Dst, Base, Disp); end;

procedure Mov32MR(Base, Disp, Src: Integer);           { mov dword [Base + Disp], Src32 }
begin JRex(False, Src, 0, Base); JB($89); JMem(Src, Base, Disp); end;

procedure Mov32MI(Base, Disp: Integer; Imm: Cardinal);  { mov dword [Base + Disp], Imm }
begin JRex(False, 0, 0, Base); JB($C7); JMem(0, Base, Disp); JD(Imm); end;

procedure Mov64MI(Base, Disp: Integer; Imm: Integer);   { mov qword [Base + Disp], Imm (sign-extended) }
begin JRex(True, 0, 0, Base); JB($C7); JMem(0, Base, Disp); JD(Cardinal(Imm)); end;

procedure Mov8MI(Base, Disp: Integer; Imm: Byte);       { mov byte [Base + Disp], Imm }
begin JRex(False, 0, 0, Base); JB($C6); JMem(0, Base, Disp); JB(Imm); end;

procedure LeaRM(Dst, Base, Disp: Integer);              { lea Dst, [Base + Disp] }
begin JRex(True, Dst, 0, Base); JB($8D); JMem(Dst, Base, Disp); end;

procedure ImulRRI(Dst, Src, Imm: Integer);              { imul Dst, Src, Imm32 (64-bit) }
begin JRex(True, Dst, 0, Src); JB($69); JModRR(Dst, Src); JD(Cardinal(Imm)); end;

{ Rd := the top 16 bits of Rs }
procedure TagOf(Rd, Rs: Integer);
begin
  MovRR(Rd, Rs);
  ShiftRI(5, Rd, 48, True);
end;

{ the value in V (rax or rcx) to xmmX: an int converted, a double as it is, anything else PC's exit }
procedure ToXmm(X, V, PC: Integer);
var NotInt, Done: Integer;
begin
  TagOf(jDX, V);
  AluRI(7, jDX, TAG_INT_HI, False);
  NotInt := JccFwd(ccNE);
  Cvt32ToX(X, V);
  Done := JmpFwd;
  PatchHere(NotInt);
  MovRI(jR8, DOUBLE_LIMIT);
  AluRR($39, V, jR8, True);
  JccExit(ccAE, PC);
  MovqXR(X, V);
  PatchHere(Done);
end;

{ cvttsd2si R64, xmmX }
procedure CvtTX64(R, X: Integer);
begin JB($F2); JRex(True, R, 0, X); JB($0F); JB($2C); JModRR(R, X); end;

{ cvttsd2si R32, xmmX }
procedure CvtTX32(R, X: Integer);
begin JB($F2); JRex(False, R, 0, X); JB($0F); JB($2C); JModRR(R, X); end;

{ the value in V (rax or rcx) as an int32 in V's low half (QuickInt32: an int, or a double of magnitude below 2^53
  truncated); anything else PC's slow path. Uses rdx, r8, xmm0-2 }
procedure ToInt32Of(V, PC: Integer);
var IsIntL, Done: Integer;
begin
  TagOf(jDX, V);
  AluRI(7, jDX, TAG_INT_HI, False);
  IsIntL := JccFwd(ccE);
  MovRI(jR8, DOUBLE_LIMIT);
  AluRR($39, V, jR8, True);
  JccExit(ccAE, PC);
  MovqXR(0, V);
  MovRI(jR8, $4340000000000000);   { 2^53 }
  MovqXR(1, jR8);
  SseRR($66, $2E, 0, 1);
  JccExit(ccAE, PC);
  JccExit(ccP, PC);
  MovRI(jR8, $C340000000000000);   { -2^53 }
  MovqXR(2, jR8);
  SseRR($66, $2E, 0, 2);
  JccExit(ccBE, PC);
  CvtTX64(V, 0);
  Done := JmpFwd;
  PatchHere(IsIntL);
  PatchHere(Done);
end;


{ xmm0 to a Number in rax (MkArith: the canonical NaN), stored in R[A] }
procedure StoreArith(A: Integer);
var L: Integer;
begin
  MovqRX(jAX, 0);
  MovRI(jCX, QWord($FFF8000000000000));
  AluRR($39, jAX, jCX, True);
  L := JccFwd(ccNE);
  MovRI(jAX, CANON_NAN);
  PatchHere(L);
  MovMR(jBX, A * 8, jAX);
end;

{ the int32 in eax as an int value in R[A] }
procedure StoreInt(A: Integer);
begin
  MovRI(jCX, TAG_INT);
  AluRR($09, jAX, jCX, True);
  MovMR(jBX, A * 8, jAX);
end;

{ xmm0 to a Number in R[A] as MkNumber makes it: an int when it is one (not -0), a NaN the canonical one (an element's
  bytes may be any NaN's, whose bits would be another value's tag), else the double }
procedure StoreNumber(A: Integer);
var NotInt, L_NAN, L_NZ, L_NEG, L_DBL, L_END: Integer;
begin
  CvtTX32(jCX, 0);
  Cvt32ToX(1, jCX);
  SseRR($66, $2E, 0, 1);
  L_NAN := JccFwd(ccP);
  NotInt := JccFwd(ccNE);
  { 0: -0 stays a double }
  AluRR($85, jCX, jCX, False);
  L_NZ := JccFwd(ccNE);
  MovqRX(jAX, 0);
  AluRR($85, jAX, jAX, True);
  L_NEG := JccFwd(ccS);
  PatchHere(L_NZ);
  JRex(False, jAX, 0, jCX); JB($8B); JModRR(jAX, jCX);   { mov eax, ecx }
  StoreInt(A);
  L_END := JmpFwd;
  PatchHere(L_NAN);
  MovRI(jAX, CANON_NAN);
  L_DBL := JmpFwd;
  PatchHere(NotInt); PatchHere(L_NEG);
  MovqRX(jAX, 0);
  PatchHere(L_DBL);
  MovMR(jBX, A * 8, jAX);
  PatchHere(L_END);
end;

{ the int test of the value in V: not an int goes to the returned forward jump }
function IfNotInt(V: Integer): Integer;
begin
  TagOf(jDX, V);
  AluRI(7, jDX, TAG_INT_HI, False);
  Result := JccFwd(ccNE);
end;

{ Op [Base + Index * 2^Scale + Disp] with Reg (Prefix 0: none; a mandatory prefix goes before REX) }
procedure SibOp(Prefix: Byte; W: Boolean; const Ops: array of Byte; Reg, Base, Index, Scale, Disp: Integer);
var K: Integer;
begin
  if Prefix <> 0 then JB(Prefix);
  JRex(W, Reg, Index, Base);
  for K := 0 to High(Ops) do JB(Ops[K]);
  JModDisp(Reg, 4, Base, Disp, (Scale shl 6) or ((Index and 7) shl 3) or (Base and 7));
end;

{ strict equality of two pointer values of different bits, rax and rcx (FastLoop's case): edx 1 equal, 0 not.
  Two strings differ by length, by computed hashes, or as different atoms, and are the same atom's text equal;
  a string against any other cell differs, and so does any pair but two BigInts. Two BigInts and two strings
  without the atoms to tell are PC's slow path }
procedure EmitPtrPairEq(PC: Integer);
var LA, LN1, LN2, LN3, LN4, LH1, LH2, LH3, LE: Integer;
begin
  MovRR(jR8, jAX); AluRR($31, jR8, jR13, True);
  MovRR(jR9, jCX); AluRR($31, jR9, jR13, True);
  MovzxBRM(jR10, jR8, 4);
  MovzxBRM(jR11, jR9, 4);
  AluRR($31, jDX, jDX, False);
  AluRI(7, jR10, ckString, False);
  LA := JccFwd(ccNE);
  AluRI(7, jR11, ckString, False);
  LN1 := JccFwd(ccNE);
  Mov32RM(jR10, jR8, PtrInt(@PStr(nil)^.Len));
  Cmp32RM(jR10, jR9, PtrInt(@PStr(nil)^.Len));
  LN2 := JccFwd(ccNE);
  { both hashes computed and different: not equal }
  Mov32RM(jR10, jR8, PtrInt(@PStr(nil)^.Hash));
  AluRR($85, jR10, jR10, False);
  LH1 := JccFwd(ccE);
  Mov32RM(jR11, jR9, PtrInt(@PStr(nil)^.Hash));
  AluRR($85, jR11, jR11, False);
  LH2 := JccFwd(ccE);
  AluRR($39, jR10, jR11, False);
  LN3 := JccFwd(ccNE);
  PatchHere(LH1);
  PatchHere(LH2);
  { both atoms known: equal exactly when they are the same atom }
  MovRM(jR10, jR8, PtrInt(@PStr(nil)^.Atom));
  AluRR($85, jR10, jR10, True);
  JccExit(ccE, PC);
  MovRM(jR11, jR9, PtrInt(@PStr(nil)^.Atom));
  AluRR($85, jR11, jR11, True);
  JccExit(ccE, PC);
  AluRR($39, jR10, jR11, True);
  LH3 := JccFwd(ccNE);
  MovRI(jDX, 1);
  LE := JmpFwd;
  PatchHere(LA);
  { not a string: two BigInts are the slow path's, anything else differs }
  AluRI(7, jR10, 9, False);
  LN4 := JccFwd(ccNE);
  AluRI(7, jR11, 9, False);
  JccExit(ccE, PC);
  PatchHere(LN1);
  PatchHere(LN2);
  PatchHere(LN3);
  PatchHere(LN4);
  PatchHere(LH3);
  PatchHere(LE);
end;

{ a typed array's element (FastLoop's case: an ordinary buffer, the view's length, a kind done without a call),
  rax the object, rcx the index (an int value); a load into R[A], a store of R[V]. Anything else is PC's slow
  path. The forward jumps in JitTAEnds (JitTAEndCount of them) end the instruction: the caller patches them }
threadvar { thread-scratch: the compiler's, for the template it compiles }
  JitTAEnds: array[0..15] of Integer;
  JitTAEndCount: Integer;

procedure EmitTAElem(Store: Boolean; A, V, PC: Integer);
var K, LNext, DataOff: Integer;
  procedure Kind(Ta: Integer);
  begin
    AluRI(7, jR10, Ta, False);
    LNext := JccFwd(ccNE);
  end;
  procedure Done;
  begin
    JitTAEnds[JitTAEndCount] := JmpFwd;
    Inc(JitTAEndCount);
    PatchHere(LNext);
  end;
begin
  JitTAEndCount := 0;
  DataOff := PtrInt(@PBytes(nil)^.Data);
  MovzxBRM(jDX, jAX, PtrInt(@PObj(nil)^.OKind));
  AluRI(7, jDX, okTypedArray, False);
  JccExit(ccNE, PC);
  { the index: 0 <= index < the view's length (a length past the int32 range is the slow path's) }
  Mov32RM(jDX, jAX, PtrInt(@PObj(nil)^.Aux2));
  AluRR($85, jDX, jDX, False);
  JccExit(ccS, PC);
  AluRR($39, jCX, jDX, False);
  JccExit(ccAE, PC);
  JRex(False, jCX, 0, jCX); JB($8B); JModRR(jCX, jCX);   { mov ecx, ecx }
  { the buffer: ordinary, its bytes at the view's offset in r11 }
  MovRM(jR11, jAX, PtrInt(@PObj(nil)^.Aux1));
  MovRI(jR9, PTR_MASK);
  AluRR($21, jR11, jR9, True);
  if Store then TestBMI(jR11, PtrInt(@PObj(nil)^.OFlags), bfNoCellWrite)
  else TestBMI(jR11, PtrInt(@PObj(nil)^.OFlags), bfNoCellRead);
  JccExit(ccNE, PC);
  MovRM(jR11, jR11, PtrInt(@PObj(nil)^.Aux1));
  AluRR($21, jR11, jR9, True);
  Mov32RM(jR9, jAX, PtrInt(@PObj(nil)^.Pad));
  AluRR($01, jR11, jR9, True);
  MovzxBRM(jR10, jAX, PtrInt(@PObj(nil)^.OFlags));
  ShiftRI(5, jR10, 4, False);
  if not Store then
  begin
    Kind(taUint8); SibOp(0, False, [$0F, $B6], jAX, jR11, jCX, 0, DataOff); StoreInt(A); Done;
    Kind(taUint8C); SibOp(0, False, [$0F, $B6], jAX, jR11, jCX, 0, DataOff); StoreInt(A); Done;
    Kind(taInt8); SibOp(0, False, [$0F, $BE], jAX, jR11, jCX, 0, DataOff); StoreInt(A); Done;
    Kind(taInt16); SibOp(0, False, [$0F, $BF], jAX, jR11, jCX, 1, DataOff); StoreInt(A); Done;
    Kind(taUint16); SibOp(0, False, [$0F, $B7], jAX, jR11, jCX, 1, DataOff); StoreInt(A); Done;
    Kind(taInt32); SibOp(0, False, [$8B], jAX, jR11, jCX, 2, DataOff); StoreInt(A); Done;
    Kind(taFloat64); SibOp($F2, False, [$0F, $10], 0, jR11, jCX, 3, DataOff); StoreNumber(A); Done;
    Kind(taFloat32);
    SibOp($F3, False, [$0F, $10], 0, jR11, jCX, 2, DataOff);
    JB($F3); JB($0F); JB($5A); JB($C0);              { cvtss2sd xmm0, xmm0 }
    StoreNumber(A);
    Done;
  end
  else
  begin
    MovRM(jSI, jBX, V * 8);
    { an int into an integer kind }
    TagOf(jDX, jSI);
    AluRI(7, jDX, TAG_INT_HI, False);
    LNext := JccFwd(ccNE);
    K := LNext;
    Kind(taUint8); SibOp(0, False, [$88], jSI, jR11, jCX, 0, DataOff); Done;
    Kind(taInt8); SibOp(0, False, [$88], jSI, jR11, jCX, 0, DataOff); Done;
    Kind(taInt16); SibOp($66, False, [$89], jSI, jR11, jCX, 1, DataOff); Done;
    Kind(taUint16); SibOp($66, False, [$89], jSI, jR11, jCX, 1, DataOff); Done;
    Kind(taInt32); SibOp(0, False, [$89], jSI, jR11, jCX, 2, DataOff); Done;
    Kind(taUint32); SibOp(0, False, [$89], jSI, jR11, jCX, 2, DataOff); Done;
    PatchHere(K);
    { a Number (an int or a double) into a float kind }
    ToXmm(0, jSI, PC);
    Kind(taFloat64); SibOp($F2, False, [$0F, $11], 0, jR11, jCX, 3, DataOff); Done;
    Kind(taFloat32);
    JB($F2); JB($0F); JB($5A); JB($C0);              { cvtsd2ss xmm0, xmm0 }
    SibOp($F3, False, [$0F, $11], 0, jR11, jCX, 2, DataOff);
    Done;
  end;
  { another kind: the slow path }
  if JitSlow <> nil then AddSlow(JmpFwd) else JmpExit(PC);
end;

procedure PatchTAEnds;
var K: Integer;
begin
  for K := 0 to JitTAEndCount - 1 do PatchHere(JitTAEnds[K]);
  JitTAEndCount := 0;
end;

{ a pointer in V to its cell in V (the tag test first: not a pointer is PC's exit) }
procedure UntagPtr(V, PC: Integer);
begin
  { xor with r13 (the pointer tag) clears a pointer's tag; anything else keeps high bits }
  AluRR($31, V, jR13, True);
  MovRR(jDX, V);
  ShiftRI(5, jDX, 48, True);
  JccExit(ccNE, PC);
end;

{ rax := the value of Fr^.Closure's upvalue K: the register it is open on, or its value (opGetUpv's read) }
procedure EmitUpvalRead(K: Integer);
var L1, L2: Integer;
begin
  MovRM(jAX, jR12, PtrInt(@PFrame(nil)^.Closure));
  MovRI(jDX, PTR_MASK);
  AluRR($21, jAX, jDX, True);
  MovRM(jAX, jAX, PtrInt(@PObj(nil)^.Aux2));
  AluRR($21, jAX, jDX, True);
  MovRM(jAX, jAX, PtrInt(@PValueArray(nil)^.Data) + K * 8);
  AluRR($21, jAX, jDX, True);
  MovRM(jCX, jAX, PtrInt(@PUpval(nil)^.StackIndex));
  AluRR($85, jCX, jCX, True);
  L1 := JccFwd(ccS);
  MovRVar(jDX, JitVarVStack);
  MovRMIdx(jAX, jDX, jCX, 0);
  L2 := JmpFwd;
  PatchHere(L1);
  MovRM(jAX, jAX, PtrInt(@PUpval(nil)^.Value));
  PatchHere(L2);
end;

{ rax holds a module's cell table (the compiler's, okModCells): rax := the value of its slot Slot's cell; no cell or
  the hole (its TDZ) goes to the interpreter at PC, and so does an immutable binding's cell (UPVAL_CONST) when
  ToCache, whose read fills a cache there (opModGetC's and opModGetUC's read past an empty cache; opModGetU has no
  cache) }
procedure EmitModSlotRead(Slot, PC: Integer; ToCache: Boolean);
var L1, L2: Integer;
begin
  AluRR($31, jAX, jR13, True);
  MovRM(jAX, jAX, PtrInt(@PObj(nil)^.Aux1));
  AluRR($31, jAX, jR13, True);
  MovRM(jAX, jAX, PtrInt(@PValueArray(nil)^.Data) + Slot * 8);
  UntagPtr(jAX, PC);
  if ToCache then
  begin
    MovzxWRM(jDX, jAX, PtrInt(@PUpval(nil)^.Hdr.Extra));
    AluRI(4, jDX, UPVAL_CONST, False);
    JccExit(ccNE, PC);
  end;
  MovRI(jR11, VHole);
  MovRM(jCX, jAX, PtrInt(@PUpval(nil)^.StackIndex));
  AluRR($85, jCX, jCX, True);
  L1 := JccFwd(ccS);
  MovRVar(jDX, JitVarVStack);
  MovRMIdx(jAX, jDX, jCX, 0);
  L2 := JmpFwd;
  PatchHere(L1);
  MovRM(jAX, jAX, PtrInt(@PUpval(nil)^.Value));
  PatchHere(L2);
  AluRR($39, jAX, jR11, True);
  JccExit(ccE, PC);
end;

{ the barrier's call for the container in rdi: Remember, or under heap verification RememberStored, which first tests
  the stored value (in Val, tagged or its bare address). Chosen as the code is emitted, so that code emitted without
  verification carries no test of it }
procedure CallRemember(Val: Integer);
begin
  if GCVerify then
  begin
    MovRR(jSI, Val);
    CallAbs(@RememberStored);
  end
  else CallAbs(@Remember);
end;

{ the write barrier after a store of V (in Val) into the container cell in Cell (rdi-safe registers): an old cell
  not yet remembered that now points into the nursery is remembered }
procedure Barrier(Cell, Val: Integer);
var L1, L2, L3, L4: Integer;
begin
  MovzxBRM(jDX, Cell, 5);   { Hdr.Flags }
  AluRI(4, jDX, cfOld or cfRemembered, False);
  AluRI(7, jDX, cfOld, False);
  L1 := JccFwd(ccNE);
  TagOf(jDX, Val);
  AluRI(7, jDX, TAG_PTR_HI, False);
  L2 := JccFwd(ccNE);
  MovRR(jDX, Val);
  AluRR($31, jDX, jR13, True);   { the cell address }
  MovRVar(jR8, JitVarNurseryStart);
  AluRR($39, jDX, jR8, True);
  L3 := JccFwd(ccB);
  MovRVar(jR8, JitVarNurseryEnd);
  AluRR($39, jDX, jR8, True);
  L4 := JccFwd(ccAE);
  MovRR(jDI, Cell);
  CallRemember(Val);
  PatchHere(L1); PatchHere(L2); PatchHere(L3); PatchHere(L4);
end;

const
  OPT_HOT = 1000;                  { a template's function entries and loop iterations in baseline code before its
                                     region is optimized (Goccia.Opt.inc) }
  OPT_MAX_DEOPTS = 200;
  { feedback bits the baseline's opJT / opJF set at its instruction: an object tested, undefined or null tested (the
    optimizing tier tests a pointer first where only the first was seen) }
  OPT_FB_TRUTHY_PTR = 64;
  OPT_FB_TRUTHY_NULLISH = 128;
  { the bit the baseline's add, subtract, multiply and number compares set where they took their double path (a
    double operand): the optimizing tier then reads those operands as doubles from its first compilation instead of
    deopting and recompiling the region. Not its ofbUnboxDbl, which also marks the shapes of the property read
    feeding the instruction as holding doubles in every number property; the tier sets bit 64 (its ofbElem, like the
    truthiness bits) only at property and element instructions, so at these it is free }
  OPT_FB_DOUBLE = 64;

{ template T's feedback bytes (TFuncTemplate.OptFb), made zeroed on first use: one set per template, shared by its
  own regions and every region that inlines it, so what one learns the others speculate with }
function OTplFb(T: PFuncTemplate): PByte;
begin
  if T^.OptFb = nil then T^.OptFb := AllocMem(T^.CodeLen + 1);
  Result := T^.OptFb;
end;

{ the baseline's double path at T's instruction PC recorded (OPT_FB_DOUBLE). It clobbers rdx and the flags, so it
  comes before the compare or the arithmetic whose flags the code reads. Only T's own instructions: a region embeds
  an inlined callee's instruction at a virtual PC past T's code (and its feedback bytes, CodeLen + 1 of them) }
procedure MarkDouble(T: PFuncTemplate; PC: Integer);
begin
  if PC >= T^.CodeLen then Exit;
  MovRI(jDX, QWord(PtrUInt(OTplFb(T) + PC)));
  JB($80); JB($0A); JB(OPT_FB_DOUBLE);   { or byte [rdx], OPT_FB_DOUBLE }
end;

type
  { a callee an inlined call's guard found: At the call's PC, T the callee's template }
  TOptSeen = record
    At: Integer;
    T: Pointer;
  end;
  { a template's optimizing tier state (Goccia.Opt.inc) }
  POptInfo = ^TOptInfo;
  TOptInfo = record
    Count: Integer;                { counts down at the baseline code's PC 0 and back edges }
    Deopts, Recompiles: Integer;
    FbDrop: Integer;               { 1: a deopt recorded new feedback, so the regions go now (not a recompile) }
    FbDrops: Integer;
    PropRetry: Integer;            { 1: a compile took again a property store whose guard had failed (OPropRetry);
                                     2: the regions went since, so no store is taken again }
    Misses, Respecs: Integer;      { calls a dispatch's targets missed (its generic call), and the regions dropped
                                     for them (each recompile inlines the callee the frame holds then) }
    Fails: Integer;                { regions not optimized: each one makes the counter's next run longer }
    BaseTable: PPtrUInt;           { the baseline code's entry per instruction }
    LeadTable: PPtrUInt;           { the baseline's entries at its blocks' leaders only (JitCompile): the template's
                                     JitTable while no region is installed }
    Table: PPtrUInt;               { BaseTable with the optimized regions' entries, nil when none }
    Tried: array of Byte;          { per region entry: 1 optimized, 2 not }
    Feedback: PByte;               { per instruction: the guards that failed there (the template's OptFb) }
    Seen: array of TOptSeen;       { the callees an inlined call's guard found instead (XOptNoteCallee): a few; the
                                     region's dispatch inlines them }
    Descs: array of Pointer;       { the inlined calls' deopt descriptors and the exits' records of objects to
                                     materialize its compilations made (OInlDesc, OVMaterialize): code that may still
                                     run holds them, so they go with the template (FreeTemplateJitState) }
    Capped: Boolean;               { dropped past the recompile cap: no region is tried again. The record stays, as
                                     the baseline code addresses its Count, Table and Deopts }
  end;

var
  OptEnabled: Integer = 1;         { GOCCIA_OPT=0 turns the optimizing tier off }
  JitHot: Integer = JIT_HOT;

threadvar
  { the shared stubs, which name the thread's variables as compiled code does: built with the thread's first compiled
    template, freed after its last engine that compiled (JitCompilerFree) }
  { thread-owned: JitBuildCallStub's code, opCall's call, shared by every call site }
  JitCallStub: Pointer;
  { thread-owned: its second entry: rax the callee, an object that is not a plain function (untagged) }
  JitCallStubObj: Pointer;
  { thread-owned: JitBuildICGetHit's code: ICGetHit (rdi O, rsi the IC, rdx Dst; al the result) }
  JitICGetHitCode: Pointer;
  { thread-owned: its second entry: KeyedMegaGet's cache hit (rdi O, rsi the key's atom, rdx Dst) }
  JitKeyedGetCode: Pointer;
  { thread-owned: its third entry, a call site's after JitEnter's call (eax not -2; ecx A, edx Argc and the this flag):
    -3 the stub's, else XJitCallPost (0 goes on, -1 a throw) }
  JitCallPost: Pointer;
  { thread-owned: JitBuildNewStub's code: opNew's, shared by every new site }
  JitNewStub: Pointer;
  { thread-owned: JitBuildGetterStub's code: opGetProp's cold get, shared by every get site }
  JitGetterStub: Pointer;
  { thread-owned: JitBuildGenStepStub's code: JitGenStep's fast resume, shared by every for-of site }
  JitGenStepStub: Pointer;

threadvar { thread-scratch: the compiler's, for the template it compiles }
  JitCallColdJ: array[0..1] of Integer;   { (JitEmitDeferred: opCall's cold block's ways in 22 and 21, to its end) }

{$IFDEF GOCCIA_JITSTATS}
var
  JitExits, JitNestedExits, JitNoEntry: array[0..255] of Int64;   { GOCCIA_JITSTATS: where the code stops, by opcode }
  JitEntries, JitFallbacks, JitCompiles, JitCodeBytes: Int64;
  JitOpBytes, JitOpCount: array[0..255] of Int64;
{$ENDIF}

threadvar
  JitDepth: Integer;               { native calls of compiled code in progress (XJitCall) }
  { the thread's bounds on them (JitThreadInit): JitDepth below JitDepthMax (0 until set: no code runs), rsp above
    JitStackFloor (where the stack's bounds are unknown, JIT_UNKNOWN_STACK below the frame that set it, and
    JitDepthMax is JIT_MAX_DEPTH). The call and new stubs' activations count only against the floor }
  JitDepthMax: Integer;
  JitStackFloor: PtrUInt;
  { a JitGenStep that ended its generator (1): the generator's return value, read at once by a compiled yield*; a
    body suspended with an inner result object (-8): that object, read at once by the consumer's JitGenStepRaw }
  GenStepRet: TValue;

procedure JitThreadInit; noinline;
var L: PtrUInt;
begin
  L := NativeStackLimit;
  if L <> 0 then
  begin
    JitStackFloor := L + NativeStackShare(JIT_STACK_MARGIN);
    JitDepthMax := MaxInt;
  end
  else
  begin
    { the call and new stubs bound their nesting by the floor alone: one well below this frame }
    if PtrUInt(@L) > JIT_UNKNOWN_STACK then JitStackFloor := PtrUInt(@L) - JIT_UNKNOWN_STACK
    else JitStackFloor := 0;
    JitDepthMax := JIT_MAX_DEPTH;
  end;
end;

{ no further native activation of compiled code: the thread's depth bound or its native stack floor reached }
function JitTooDeep: Boolean; inline;
var Marker: Byte;
begin
  Result := (JitDepth >= JitDepthMax) or (PtrUInt(@Marker) < JitStackFloor);
end;

{ compiled code's charge of Units instructions that InstrLeft does not hold (its cold block gave them back): as the
  interpreter charges them one by one (ChargeInstruction). True: charged, the code goes on. False: the cap refused one
  of them, or a shared budget's next reserve is due; InstrLeft then holds the units the instructions before it were
  charged, so the interpreter, which runs them from where the code exits, charges each again, reserves at the
  instruction that needs it and aborts the run at the refused one, as it would have. Nothing counted (the uncounted InstrLeft run down, as a thread's first engine
  before its limits): the counter starts again }
function JitChargeSlow(Units: PtrInt): Boolean;
var Done: PtrInt; Left: Int64;
begin
  if not InstrCounted then
  begin
    InstrLeft := INSTR_UNCOUNTED;
    Exit(True);
  end;
  Done := 0;
  while Done < Units do
  begin
    Left := InstrLeft;
    if Left > 0 then
    begin
      if Left > Units - Done then Left := Units - Done;
      InstrLeft := InstrLeft - Left;
      Inc(Done, Left);
      Continue;
    end;
    if SharedInstructionBudget <> nil then
    begin
      { a shared budget's next reserve: a refusal is for good (the budget stays spent for every engine sharing it),
        and the block's later instructions may never run (an earlier one throws), so the interpreter makes it, at
        the instruction that needs it }
      if Left = 0 then InstrLeft := Done;
      Exit(False);
    end;
    if not ChargeInstructionsSlow(1) then
    begin
      if Done > 0 then InstrLeft := Done;
      Exit(False);
    end;
    Inc(Done);
  end;
  Result := True;
end;

procedure JitCompile(T: PFuncTemplate); forward;
procedure JitCompilerStart; forward;
procedure XJitRet(Fr: PFrame; V: TValue); forward;
function OptPromising(T: PFuncTemplate): Boolean; forward;
function OReadsThis(T: PFuncTemplate): Boolean; forward;
function JitYieldLive(T: PFuncTemplate; PC: Integer): QWord; forward;
function JitInlineGenStep(G: PFuncTemplate; Y, A: Integer; Tpl, CtrChk: Boolean; OnceAt: PInteger): Boolean;
  forward;
function JitIterCtr(G: PFuncTemplate; Y: Integer): PInteger; forward;
function JitTplLive(T: PFuncTemplate; PC: Integer): QWord; forward;
function OptCapturesOk(T: PFuncTemplate): Boolean; forward;

{ a derived class constructor's compiled return of V in frame Fr (10.2.2 [[Construct]] steps 10-12 for XJitNew's
  Kind 1 frame, as Execute's opRet): an object result, else undefined gives this, which super() must have bound.
  The code runs in one realm only, so the errors are this realm's. False: a throw pending (the frame still
  pushed, as Execute's) }
function XJitRetCtor(Fr: PFrame; V: TValue): Boolean;
begin
  if (Fr^.Kind = 1) and not IsObject(V) then
  begin
    if V <> VUndefined then
    begin
      ThrowTypeError('Derived constructors may only return object or undefined');
      Exit(False);
    end;
    V := VStack[Fr^.Base];
    if V = VHole then
    begin
      ThrowError('ReferenceError', 'Must call super constructor in derived class before accessing ''this'' or returning from derived constructor');
      Exit(False);
    end;
  end;
  XJitRet(Fr, V);
  Result := True;
end;

{ a compiled frame Fr returns V (the code of a frame XJitCall pushed): as FastLoop's opRet for a call }
procedure XJitRet(Fr: PFrame; V: TValue);
var CF: PFrame;
begin
  { a construction (XJitNew's frame, a base constructor): an object result, else this (10.2.2 steps 10-12) }
  if (Fr^.Kind = 1) and not IsObject(V) then V := VStack[Fr^.Base];
  CloseUpvals(Fr^.Base);
  if not Fr^.Tpl^.NoHandlers then
    while (HandlerTop > 0) and (Handlers[HandlerTop - 1].Frame >= FrameTop - 1) do Dec(HandlerTop);
  Dec(FrameTop);
  VStack[Fr^.RetIdx] := V;
  { (a host's CallValue has no frame below: it restores StackTop itself) }
  if FrameTop > 0 then
  begin
    CF := @Frames[FrameTop - 1];
    StackTop := CF^.Base + CF^.Tpl^.MaxRegs;
  end;
end;

{ the stub's native call collected: VStack[Lo .. Top) (the caller's registers past the call's arguments, which the
  collection did not scan) undefined, as ClearDeadAfterNative does }
procedure XJitClearDead(Lo, Top: Integer);
begin
  if Top > Lo then FillQWord(VStack[Lo], Top - Lo, VUndefined);
end;

{ XJitCall's call of generator function R[A] (template T) whose code starts at its opGenStart (no defaults or
  destructuring of parameters before it): the generator made here, without a frame or Execute, suspended at its
  start with what that frame's registers would hold (its this, as PushBytecodeFrame binds it, and its
  parameters; the rest undefined), into R[A]. False: not this case, nothing done }
function XJitGenCreate(Fr: PFrame; A, Argc, ThisFlag: Integer; T: PFuncTemplate): Boolean;
var V: TValue; E: PValueArray; G, O: PObj; Live, MR, N, J: Integer; R: PValue;
begin
  Result := False;
  { (at the frame bound the interpreter's call throws: ADR 0276) }
  if (T^.Lazy <> nil) or (T^.CodeLen = 0) or InstrCounted or CoverageOn or ProfileOn or ProfilingAny or FramesFull then
    Exit;
  if T^.IsAsync or (T^.RestReg >= 0) or (T^.ArgsReg >= 0) or (TOp(T^.Code[T^.EntryPC] and $FF) <> opGenStart) then
  begin
    T^.GenNoDirect := True;
    Exit;
  end;
  R := @VStack[Fr^.Base];
  if ThisFlag <> 0 then R[A + 1] := VUndefined;
  if not T^.IsStrict and not T^.IsArrow then
  begin
    { OrdinaryCallBindThis: undefined or null the global object; a primitive boxed (PushBytecodeFrameFull's) }
    if (R[A + 1] = VUndefined) or (R[A + 1] = VNull) then R[A + 1] := GlobalObj
    else if not IsObject(R[A + 1]) then Exit;
  end;
  MR := T^.MaxRegs;
  Live := Integer(T^.Code[T^.EntryPC] shr 40);
  if (Live <= 0) or (Live > MR) then Live := MR;
  { the caller's registers through the arguments stay scanned while this allocates }
  if StackTop < Fr^.Base + A + 2 + Argc then StackTop := Fr^.Base + A + 2 + Argc;
  { the prototype property through new's and instanceof's cache of its slot (CacheProtoSlot) }
  O := ObjOf(R[A]);
  if Pointer(O^.Shape) = T^.CtorFnShape then V := GetSlot(O, T^.CtorProtoSlot)
  else
  begin
    V := FunctionPrototypeOf(R[A]);
    CacheProtoSlot(ObjOf(R[A]));
  end;
  if not IsObject(V) then V := GeneratorProto;
  if (T^.GenRootShape = nil) or (PShape(T^.GenRootShape)^.Proto <> V) then
  begin
    PushRoot(V);
    T^.GenRootShape := RootShapeFor(V);
    V := RootAt(TempTop - 1);
    PopRoots(1);
  end;
  { both cells in one nursery bump (NewGeneratorPair: the registers undefined, the words past them written below or,
    past Len, by a suspension), else one at a time }
  E := NewGeneratorPair(PShape(T^.GenRootShape), MR + 4 + T^.GenHandlerRoom, MR);
  if E <> nil then G := PObj(PByte(E) + E^.Hdr.Size)
  else
  begin
    PushRoot(V);
    E := NewValueArray(MR + 4 + T^.GenHandlerRoom);
    PushRoot(MkPtr(E));
    if (T^.GenRootShape = nil) or (PShape(T^.GenRootShape)^.Proto <> RootAt(TempTop - 2)) then
      T^.GenRootShape := RootShapeFor(RootAt(TempTop - 2));
    G := NewObject(PShape(T^.GenRootShape), 0, okGenerator);
    E := PValueArray(PtrOf(RootAt(TempTop - 1)));
    PopRoots(2);
  end;
  G^.Aux1 := R[A];
  G^.Aux2 := MkPtr(E);
  { SaveSuspension's state at the start: this and the parameters, the rest undefined (NewValueArray's) }
  E^.Len := MR + 4;
  N := Min(Argc, T^.NumParams) + 1;
  if N > Live then N := Live;
  for J := 0 to N - 1 do E^.Data[J] := R[A + 1 + J];
  E^.Data[MR] := MkInt(-1);
  E^.Data[MR + 1] := MkInt(Live);
  E^.Data[MR + 2] := MkInt(0);
  E^.Data[MR + 3] := MkInt(0);
  if (E^.Hdr.Flags and (cfOld or cfRemembered)) = cfOld then Remember(@E^.Hdr);
  G^.Pad := T^.EntryPC + 1;
  G^.OFlags := 0;   { suspended at its start }
  R[A] := MkPtr(G);
  StackTop := Fr^.Base + Fr^.Tpl^.MaxRegs;
  T^.GenLive := Live;
  T^.GenFast := T^.IsStrict;
  Result := True;
end;

{ the call stub's call of generator function R[A] (an okFunction the stub checked, its template a generator), without
  XJitCall: XJitGenCreate's case, 0 done (the generator in R[A]), 1 not taken (nothing changed: XJitCall's) }
function XJitGenCall(Fr: PFrame; A, Argc, ThisFlag: Integer): Integer;
begin
  if MultiRealm or JitTooDeep then Exit(1);
  if XJitGenCreate(Fr, A, Argc, ThisFlag, PFuncTemplate(ObjOf(VStack[Fr^.Base + A])^.Native)) then Result := 0
  else Result := 1;
end;

{ JH_GetIter's plain object: its @@iterator read through the megamorphic get cache; a bytecode generator method that
  starts at its opGenStart (XJitGenCreate's case, called with the object as this and no arguments) made here,
  suspended at its start, without the call's frame or a nested Execute; any other method called as
  GetIteratorRec does. Handled False: the cache did not answer, nothing done (GetIteratorRec's). False: a throw }
function JitGetIterPlain(V: TValue; var It, NextM: TValue; var Handled: Boolean): Boolean;
var F, P: TValue; Done: Boolean; T: PFuncTemplate; G: PObj; E: PValueArray; MR, Live: Integer;
begin
  Handled := False;
  PushRoot(V);
  Result := KeyedMegaGet(ObjOf(V), V, SymKey(SymIterator), F, Done);
  V := RootAt(TempTop - 1);
  if not Done then
  begin
    PopRoots(1);
    Exit(True);
  end;
  Handled := True;
  if not Result then begin PopRoots(1); Exit; end;
  if IsObject(F) and (ObjOf(F)^.OKind = okFunction) then
  begin
    T := PFuncTemplate(ObjOf(F)^.Native);
    if T^.IsGenerator and not T^.IsAsync and (T^.Lazy = nil) and (T^.CodeLen > 0) and (T^.RestReg < 0) and
       (T^.ArgsReg < 0) and not (InstrCounted or CoverageOn or ProfileOn or ProfilingAny or FramesFull) and
       (TOp(T^.Code[T^.EntryPC] and $FF) = opGenStart) then
    begin
      MR := T^.MaxRegs;
      Live := Integer(T^.Code[T^.EntryPC] shr 40);
      if (Live <= 0) or (Live > MR) then Live := MR;
      PushRoot(F);
      P := FunctionPrototypeOf(F);
      if not IsObject(P) then P := GeneratorProto;
      PushRoot(P);
      E := NewValueArray(MR + 4 + T^.GenHandlerRoom);
      PushRoot(MkPtr(E));
      if (T^.GenRootShape = nil) or (PShape(T^.GenRootShape)^.Proto <> RootAt(TempTop - 2)) then
        T^.GenRootShape := RootShapeFor(RootAt(TempTop - 2));
      G := NewObject(PShape(T^.GenRootShape), 0, okGenerator);
      E := PValueArray(PtrOf(RootAt(TempTop - 1)));
      F := RootAt(TempTop - 3);
      V := RootAt(TempTop - 4);
      PopRoots(4);
      G^.Aux1 := F;
      G^.Aux2 := MkPtr(E);
      { SaveSuspension's state at the start: this (the object), the rest undefined (NewValueArray's) }
      E^.Len := MR + 4;
      E^.Data[0] := V;
      E^.Data[MR] := MkInt(-1);
      E^.Data[MR + 1] := MkInt(Live);
      E^.Data[MR + 2] := MkInt(0);
      E^.Data[MR + 3] := MkInt(0);
      if (E^.Hdr.Flags and (cfOld or cfRemembered)) = cfOld then Remember(@E^.Hdr);
      G^.Pad := T^.EntryPC + 1;
      G^.OFlags := 0;   { suspended at its start }
      It := MkPtr(G);
      if GenIterationIntact(G) then
      begin
        NextM := GenNextFn;
        Exit(True);
      end;
      PushRoot(It);
      Result := GetV(It, AtomNext, NextM);
      It := RootAt(TempTop - 1);
      PopRoots(1);
      Exit;
    end;
  end;
  { GetIteratorRec's rest }
  if not IsCallable(F) then
  begin
    PopRoots(1);
    Exit(ThrowNotIterable(V, ''));
  end;
  if not CallValue(F, RootAt(TempTop - 1), nil, 0, It) then begin PopRoots(1); Exit(False); end;
  PopRoots(1);
  if not IsObject(It) then Exit(ThrowTypeError('iterator is not an object'));
  PushRoot(It);
  Result := GetV(It, AtomNext, NextM);
  It := RootAt(TempTop - 1);
  PopRoots(1);
end;

{ compiled code's opGenStart (the instruction before PC) in a frame XJitCall pushed, its parameters evaluated: the
  generator made as the interpreter's opGenStart makes it (the function's prototype property, else the intrinsic),
  suspended at its start (SaveSuspension, which pops the frame), into the frame's RetIdx; XJitCall restores the
  caller's StackTop. Not for an async generator }
procedure OptMaybe(Fr: PFrame; PC: Integer); noinline; forward;

procedure XJitGenStart(Fr: PFrame; PC: Integer);
var V: TValue; E: PValueArray; O: PObj; Tpl: PFuncTemplate;
begin
  Tpl := Fr^.Tpl;
  Fr^.PC := PC;
  { the template's count ran out at its entry (OptMaybe leaves a generator's for here): a region at the body's
    first resumption, compiled from the frame before anything is allocated }
  if (Tpl^.Opt <> nil) and (POptInfo(Tpl^.Opt)^.Count <= 0) then OptMaybe(Fr, PC);
  V := FunctionPrototypeOf(Fr^.Closure);
  if not IsObject(V) then V := GeneratorProto;
  PushRoot(V);
  E := NewValueArray(Tpl^.MaxRegs + 4 + Tpl^.GenHandlerRoom);
  PushRoot(MkPtr(E));
  if (Tpl^.GenRootShape = nil) or (PShape(Tpl^.GenRootShape)^.Proto <> RootAt(TempTop - 2)) then
    Tpl^.GenRootShape := RootShapeFor(RootAt(TempTop - 2));
  O := NewObject(PShape(Tpl^.GenRootShape), 0, okGenerator);
  O^.Aux1 := Fr^.Closure;
  O^.Aux2 := RootAt(TempTop - 1);
  O^.OFlags := 0;
  PopRoots(2);
  Fr^.NewTarget := MkPtr(O);
  SaveSuspension(Fr, Tpl, @VStack[Fr^.Base], -1, PC, Integer(Tpl^.Code[PC - 1] shr 40));
  GenYielded := False;
  V := Fr^.NewTarget;
  SetKindFlags(ObjOf(V), 0);   { suspended at its start }
  VStack[Fr^.RetIdx] := V;
end;

{ compiled code's call (opCall A, Argc arguments, ThisFlag its this-is-undefined bit) of a compiled bytecode
  function: the frame as FastLoop's opCall pushes it, then the callee's code called here, returning into the
  caller's code. 0 done (the result in R[A]), 1 not taken (nothing changed: the interpreter makes the call),
  -1 a throw pending (the frames above the caller gone). A callee whose code stops early is finished by a nested
  Execute; one that throws out of a nested call is handed to it with the throw. Fr^.PC is past the call.
  Never 1 once the registers have shifted down a place (f.call, uncurryThis(f)), here or in XJitUncurry: the
  interpreter would run the instruction again on the shifted registers (#4001). So a native callee is called however
  deep the thread is: it adds no compiled frame, and a function it calls back asks how deep the thread is itself
  (CallValue's ReentryTooDeep). What the shift's own checks found is not asked again (the limit timer's thread may
  have dropped the frame bound since) }
{ the interpreter's checkpoint after a native call (Execute's and FastLoop's opCall): a cancellation the native
  requested or that arrived while it ran ends the run before the next call. 0 goes on, -1 the abort's throw }
function XJitAfterNative: Integer;
begin
  Result := 0;
  if (Interrupt <> 0) and RunAbortRequested then
  begin
    XAbort(1);
    Result := -1;
  end;
end;

function XJitCall(Fr: PFrame; A, Argc, ThisFlag: Integer): Integer;
label LRun;
var VA, VB, V, This: TValue; O, O2: PObj; T: PFuncTemplate; Base, J, Res: Integer; NF: PFrame; R: PValue; Shifted: Boolean;
begin
  if MultiRealm then Exit(1);
  Shifted := False;
  R := @VStack[Fr^.Base];
  VA := R[A];
  if not IsObject(VA) then Exit(1);
  O := ObjOf(VA);
  if (O^.OKind = okBound) and XUncurriedNative(O) then
  begin
    { uncurryThis(f)(t, ...args) for a native f (as FastLoop's opCall): the registers shift down a place, f the
      callee and t its this }
    VB := PValueArray(PtrOf(O^.Aux2))^.Data[0];
    R[A] := VB;
    if Argc = 0 then R[A + 1] := VUndefined
    else
    begin
      for J := 0 to Argc - 1 do R[A + 1 + J] := R[A + 2 + J];
      Dec(Argc);
    end;
    ThisFlag := 0;
    VA := VB;
    O := ObjOf(VB);
  end
  else if (O^.OKind = okNative) and (O^.Native = FuncCallNative) then
  begin
    { f.call(t, ...args) (as FastLoop's opCall): the registers shift down a place, f the callee; every
      condition that would leave the call to the interpreter is checked before the shift }
    if ThisFlag <> 0 then R[A + 1] := VUndefined;
    VB := R[A + 1];
    if not IsObject(VB) then Exit(1);
    O2 := ObjOf(VB);
    if O2^.OKind = okNative then
    begin
      if O2^.Native = FuncCallNative then Exit(1);
    end
    else
    begin
      if (O2^.OKind <> okFunction) or ((O2^.OFlags and 1) <> 0) then Exit(1);
      T := PFuncTemplate(O2^.Native);
      if T^.IsAsync or T^.IsGenerator or (T^.JitState <> 1) or (PPtrUInt(T^.JitTable)[0] = 0) then Exit(1);
      if (Fr^.Base + A + 1 + T^.MaxRegs >= STACK_MAX) or FramesFull or JitTooDeep then Exit(1);
      if T^.FastCall and not T^.IsStrict and not T^.IsArrow then
      begin
        if Argc = 0 then This := VUndefined else This := R[A + 2];
        if not IsObject(This) and (This <> VUndefined) and (This <> VNull) then Exit(1);
      end;
    end;
    R[A] := VB;
    if Argc = 0 then R[A + 1] := VUndefined
    else
    begin
      for J := 0 to Argc - 1 do R[A + 1 + J] := R[A + 2 + J];
      Dec(Argc);
    end;
    ThisFlag := 0;
    Shifted := True;
    VA := VB;
    O := O2;
  end;
  if (O^.OKind = okNative) and (O^.Native <> FuncCallNative) then
  begin
    { a native function, as FastLoop's opCall calls it, with its checkpoint after: a cancellation the native
      requested or that arrived while it ran ends the run before the next call }
    if not XFastNative(O, R, A, (QWord(Argc) shl 24) or (QWord(ThisFlag) shl 40), Fr) then Exit(-1);
    Exit(XJitAfterNative);
  end;
  if not Shifted and JitTooDeep then Exit(1);
  if (O^.OKind <> okFunction) or ((O^.OFlags and 1) <> 0) then Exit(1);
  T := PFuncTemplate(O^.Native);
  if T^.IsAsync or T^.IsGenerator then
  begin
    { a generator function's call runs its prologue to opGenStart, which makes the generator and suspends it (a
      nested Execute, its result the generator); an async function's starts it as Execute's opCall does
      (SuspendNewGenerator, AsyncStartHook): either way the result in R[A], and the caller's code goes on }
    if T^.IsGenerator and XJitGenCreate(Fr, A, Argc, ThisFlag, T) then Exit(0);
    Base := Fr^.Base + A + 1;
    if (Base + T^.MaxRegs + 4 >= STACK_MAX) or FramesFull then Exit(1);
    if ThisFlag <> 0 then R[A + 1] := VUndefined;
    if StackTop < Base + 1 + Argc then StackTop := Base + 1 + Argc;
    if not PushBytecodeFrame(O, R[A + 1], @R[A + 2], Argc, Base - 1, 0, VUndefined) then
    begin
      StackTop := Fr^.Base + Fr^.Tpl^.MaxRegs;
      Exit(-1);
    end;
    if T^.IsGenerator then
    begin
      { a compiled prologue (defaults, destructuring) runs here, its opGenStart XJitGenStart }
      NF := @Frames[FrameTop - 1];
      if not T^.IsAsync and (T^.JitState = 1) and (PPtrUInt(T^.JitTable)[NF^.PC] <> 0) then goto LRun;
      if not Execute(FrameTop - 1, V) then
      begin
        StackTop := Fr^.Base + Fr^.Tpl^.MaxRegs;
        Exit(-1);
      end;
    end
    else
    begin
      { StackTop stays where the push left it while the body starts: lowered to this frame's MaxRegs it would let the
        body's frame land on, and a collection in it skip, an optimized region's inlined callees' registers past
        MaxRegs that are live across this call }
      V := SuspendNewGenerator;
      V := CallAsyncStartHook(V);
    end;
    VStack[Base - 1] := V;
    StackTop := Fr^.Base + Fr^.Tpl^.MaxRegs;
    Exit(0);
  end;
  if T^.JitState <> 1 then
  begin
    if T^.JitState = 0 then
    begin
      Inc(T^.JitCount);
      if T^.JitCount >= JitHot then JitCompile(T);
    end;
    if T^.JitState <> 1 then Exit(1);
  end;
  if PPtrUInt(T^.JitTable)[0] = 0 then Exit(1);
  Base := Fr^.Base + A + 1;
  if not Shifted and ((Base + T^.MaxRegs >= STACK_MAX) or FramesFull) then Exit(1);
  if ThisFlag <> 0 then R[A + 1] := VUndefined;
  if T^.FastCall then
  begin
    if not T^.IsStrict and not T^.IsArrow then
    begin
      { a primitive this is boxed by the interpreter's call }
      V := R[A + 1];
      if IsObject(V) then
      else if (V = VUndefined) or (V = VNull) then R[A + 1] := GlobalObj
      else Exit(1);
    end;
    if Argc < T^.NumParams then J := Argc + 1 else J := T^.NumParams + 1;
    if J < T^.MaxRegs then FillUndef(@VStack[Base + J], T^.MaxRegs - J);
    NF := @Frames[FrameTop];
    NF^.Closure := VA;
    NF^.NewTarget := VUndefined;
    NF^.Tpl := T;
    NF^.Base := Base;
    NF^.PC := 0;
    NF^.RetIdx := Base - 1;
    NF^.Argc := Argc;
    NF^.Kind := 0;
    Inc(FrameTop);
    if StackTop < Base + T^.MaxRegs then StackTop := Base + T^.MaxRegs;   { (never below the caller's registers: a collection scans them) }
  end
  else
  begin
    { a rest parameter or an arguments object: PushBytecodeFrame's work (it can collect and throw) }
    if StackTop < Base + 1 + Argc then StackTop := Base + 1 + Argc;
    if not PushBytecodeFrame(O, R[A + 1], @R[A + 2], Argc, Base - 1, 0, VUndefined) then Exit(-1);
    NF := @Frames[FrameTop - 1];
    if PPtrUInt(T^.JitTable)[NF^.PC] = 0 then
    begin
      { its first instruction is not the code's: the interpreter runs the frame }
      if not Execute(FrameTop - 1, V) then
      begin
        StackTop := Fr^.Base + Fr^.Tpl^.MaxRegs;
        Exit(-1);
      end;
      VStack[Base - 1] := V;
      StackTop := Fr^.Base + Fr^.Tpl^.MaxRegs;
      Exit(0);
    end;
  end;
LRun:
  Inc(JitDepth);
  Res := TJitFn(T^.Jit)(@VStack[NF^.Base], Pointer(PPtrUInt(T^.JitTable)[NF^.PC]), NF, 1);
  Dec(JitDepth);
  {$IFDEF GOCCIA_JITSTATS}if Res >= 0 then Inc(JitNestedExits[T^.Code[Res] and $FF]);{$ENDIF}
  if Res = -2 then
  begin
    { returned (XJitRet or the code's inline return, which leaves StackTop to the caller) }
    StackTop := Fr^.Base + Fr^.Tpl^.MaxRegs;
    Exit(0);
  end;
  {$IFDEF GOCCIA_JITSTATS}Inc(JitFallbacks);{$ENDIF}
  { the rest of the callee (from its PC, or its pending throw) in a nested Execute }
  if Res = -1 then InjectThrow := True else NF^.PC := Res;
  if not Execute(FrameTop - 1, V) then
  begin
    StackTop := Fr^.Base + Fr^.Tpl^.MaxRegs;
    Exit(-1);
  end;
  VStack[Base - 1] := V;
  StackTop := Fr^.Base + Fr^.Tpl^.MaxRegs;
  Result := 0;
end;

{ CallValue's frame (the newest, Kind 0, just pushed): its compiled code run natively, the result read from its
  RetIdx. False: not run (no code at its PC, the JIT off): the caller runs Execute. True: Ok and Res are the call's
  (a stop part way or a throw finished by a nested Execute) }
function JitRunPushed(var Res: TValue; var Ok: Boolean): Boolean;
var NF: PFrame; T: PFuncTemplate; R: Integer; RetIdx: Integer;
begin
  if (JitEnabled <> 1) or JitBlocked or MultiRealm then Exit(False);
  if JitDepthMax = 0 then JitThreadInit;
  if JitTooDeep then Exit(False);
  NF := @Frames[FrameTop - 1];
  T := NF^.Tpl;
  if T^.IsGenerator then Exit(False);
  if T^.JitState <> 1 then
  begin
    if T^.JitState = 0 then
    begin
      Inc(T^.JitCount);
      if T^.JitCount >= JitHot then JitCompile(T);
    end;
    if T^.JitState <> 1 then Exit(False);
  end;
  if (NF^.Kind <> 0) or (PPtrUInt(T^.JitTable)[NF^.PC] = 0) then Exit(False);
  RetIdx := NF^.RetIdx;
  Inc(JitDepth);
  R := TJitFn(T^.Jit)(@VStack[NF^.Base], Pointer(PPtrUInt(T^.JitTable)[NF^.PC]), NF, 1);
  Dec(JitDepth);
  if R = -2 then
  begin
    Res := VStack[RetIdx];
    Ok := True;
    Exit(True);
  end;
  if R = -1 then InjectThrow := True else NF^.PC := R;
  Ok := Execute(FrameTop - 1, Res);
  Result := True;
end;

{ CallValue of a compiled bytecode function (a callback or a getter called from a native): the frame as
  PushBytecodeFrame's fast path pushes it, then the code as JitRunPushed runs it, in one step without the checks
  that cannot fail here. False: not taken, nothing changed (CallValue's general path follows) }
function JitCallFast(O: PObj; This: TValue; Args: PValue; Argc: Integer; var Res: TValue; var Ok: Boolean): Boolean;
var T: PFuncTemplate; Base, I, SavedTop, R: Integer; Entry: PtrUInt; NF: PFrame;
begin
  Result := False;
  T := PFuncTemplate(O^.Native);
  if (JitEnabled <> 1) or JitBlocked or MultiRealm or (T^.JitState <> 1) or not T^.FastCall or T^.IsGenerator or T^.IsAsync or
     (T^.Lazy <> nil) or (T^.RestReg >= 0) or (T^.ArgsReg >= 0) then Exit;
  { a non-strict function's undefined or null this is the global object; another primitive is boxed (the general
    path's) }
  if not T^.IsStrict and not T^.IsArrow then
    if (This = VUndefined) or (This = VNull) then This := GlobalObj
    else if not IsObject(This) then Exit;
  if JitDepthMax = 0 then JitThreadInit;
  if JitTooDeep then Exit;
  Entry := PPtrUInt(T^.JitTable)[T^.EntryPC];
  if Entry = 0 then Exit;
  SavedTop := StackTop;
  Base := StackTop;
  if (Base + Argc + 2 >= STACK_MAX) or (Base + T^.MaxRegs + 2 >= STACK_MAX) or FramesFull then Exit;
  { (the arguments may be in the value stack: Move copies overlapping ranges) }
  VStack[Base] := This;
  if Args <> nil then Move(Args^, VStack[Base + 1], Argc * SizeOf(TValue));
  I := Min(Argc, T^.NumParams) + 1;
  if I < T^.MaxRegs then FillUndef(@VStack[Base + I], T^.MaxRegs - I);
  if Base + T^.MaxRegs > Base + Argc + 1 then StackTop := Base + T^.MaxRegs else StackTop := Base + Argc + 1;
  NF := @Frames[FrameTop];
  NF^.Closure := MkPtr(O);
  NF^.NewTarget := VUndefined;
  NF^.Tpl := T;
  NF^.Base := Base;
  NF^.PC := T^.EntryPC;
  NF^.RetIdx := Base;
  NF^.Argc := Argc;
  NF^.Kind := 0;
  Inc(FrameTop);
  Inc(JitDepth);
  R := TJitFn(T^.Jit)(@VStack[Base], Pointer(Entry), NF, 1);
  Dec(JitDepth);
  if R = -2 then
  begin
    Res := VStack[Base];
    Ok := True;
  end
  else
  begin
    if R = -1 then InjectThrow := True else NF^.PC := R;
    Ok := Execute(FrameTop - 1, Res);
  end;
  StackTop := SavedTop;
  Result := True;
end;

{ the inline call's callee (the newest frame) stopped part way (Res its PC) or threw (-1): finished by a nested
  Execute, its result in R[A]. 0, or -1 a throw pending }
{ the baseline JIT's call stub's shift for uncurryThis(f) with a native f (R the call's R[A], ArgcFlags its Argc with
  the undefined-this flag at bit 16): f moved to R[0], the first argument to R[1] as its this, the rest down a place;
  the new Argc returned (no flag), or -1, nothing changed, for any other callee or with more than one realm. What
  follows the shift, the stub's own call of f or XJitCall's, makes the call at any depth }
function XJitUncurry(R: PValue; ArgcFlags: PtrInt): PtrInt;
var O: PObj; Argc, J: Integer;
begin
  { with realms XJitCall gives the call back to the interpreter, which runs the instruction again: on the registers as
    they were }
  if MultiRealm then Exit(-1);
  O := ObjOf(R[0]);
  if (O^.OKind <> okBound) or not XUncurriedNative(O) then Exit(-1);
  Argc := ArgcFlags and $FFFF;
  R[0] := PValueArray(PtrOf(O^.Aux2))^.Data[0];
  if Argc = 0 then
  begin
    R[1] := VUndefined;
    Exit(0);
  end;
  for J := 0 to Argc - 1 do R[1 + J] := R[2 + J];
  Result := Argc - 1;
end;

function XJitCallPost(Fr: PFrame; A, Res: Integer): Integer;
var V: TValue;
begin
  {$IFDEF GOCCIA_JITSTATS}Inc(JitFallbacks);{$ENDIF}
  if Res = -1 then InjectThrow := True else Frames[FrameTop - 1].PC := Res;
  if not Execute(FrameTop - 1, V) then
  begin
    StackTop := Fr^.Base + Fr^.Tpl^.MaxRegs;
    Exit(-1);
  end;
  VStack[Fr^.Base + A] := V;
  StackTop := Fr^.Base + Fr^.Tpl^.MaxRegs;
  Result := 0;
end;

{ compiled code's new (opNew A, Argc arguments at A + 2): a built-in constructor through Construct; a compiled base
  constructor whose prototype caches hold (as XFastNew) with this allocated, its field initializer run first (as
  Construct does) and its frame (Kind 1) run natively. 0 done (the object in R[A]), 1 the interpreter's (nothing
  changed), -1 a throw pending. Fr^.PC is past the instruction. }
{ XJitNew's field initializer for constructor T (its closure in R[A], this in R[A + 1], Argc arguments from
  R[A + 2]): the initializer's compiled code called in a frame of its own above the constructor's registers
  (XPushFieldInit's place). 1 done, -1 a throw pending, 0 not taken (RunFieldInit's: only the constructor's
  registers past its arguments were set undefined, as its frame would set them) }
function XJitFieldInit(Fr: PFrame; A: Integer; T: PFuncTemplate; Argc: Integer): Integer;
var C, V: TValue; O: PObj; FT: PFuncTemplate; CI, Base, Res, SavedTop: Integer; NF: PFrame;
begin
  Result := 0;
  { the constructor's registers past its arguments, which its frame sets undefined when it is pushed after the
    fields (the interpreter pushes it first): what the caller's registers there held is dead, and the initializers,
    run here or by RunFieldInit, can collect }
  if T^.MaxRegs > Argc + 1 then FillUndef(@VStack[Fr^.Base + A + 2 + Argc], T^.MaxRegs - Argc - 1);
  C := VStack[Fr^.Base + A];
  O := ObjOf(C);
  if Pointer(O^.Shape) <> T^.FIShape then
  begin
    { XPushFieldInit's cache of where the constructor holds its initializer, filled here too }
    if O^.Shape^.IsDict then Exit;
    T^.FIShape := O^.Shape;
    T^.FISlot := ShapeLookup(O^.Shape, AtomFieldInit);
  end;
  CI := T^.FISlot;
  if CI < 0 then Exit;
  V := GetSlot(O, CI);
  if not IsObject(V) or (ObjOf(V)^.OKind <> okFunction) then Exit;
  FT := PFuncTemplate(ObjOf(V)^.Native);
  if (FT^.JitState <> 1) or not FT^.FastCall or FT^.IsGenerator or (PPtrUInt(FT^.JitTable)[0] = 0) then Exit;
  { (past the constructor's registers and arguments, as XPushFieldInit places it) }
  Base := Max(Fr^.Base + A + 1 + T^.MaxRegs, StackTop) + 1;
  if (Base + FT^.MaxRegs >= STACK_MAX) or (FrameTop >= FrameLimit - 3) or JitTooDeep then Exit;
  VStack[Base] := VStack[Fr^.Base + A + 1];
  if FT^.MaxRegs > 1 then FillUndef(@VStack[Base + 1], FT^.MaxRegs - 1);
  NF := @Frames[FrameTop];
  NF^.Closure := V;
  NF^.NewTarget := VUndefined;
  NF^.Tpl := FT;
  NF^.Base := Base;
  NF^.PC := 0;
  NF^.RetIdx := Base - 1;
  NF^.Argc := 0;
  NF^.Kind := 0;
  Inc(FrameTop);
  { the slots between StackTop and the frame, which nothing wrote: no frame reached them, so a collection did not
    clear what a dead frame left there (ClearDeadPastStackTop) }
  if StackTop < Base then FillUndef(@VStack[StackTop], Base - StackTop);
  SavedTop := StackTop;
  if StackTop < Base + FT^.MaxRegs then StackTop := Base + FT^.MaxRegs;   { (never below the caller's registers: a collection scans them) }
  Inc(JitDepth);
  Res := TJitFn(FT^.Jit)(@VStack[Base], Pointer(PPtrUInt(FT^.JitTable)[0]), NF, 1);
  Dec(JitDepth);
  if Res <> -2 then
  begin
    if Res = -1 then InjectThrow := True else NF^.PC := Res;
    if not Execute(FrameTop - 1, V) then
    begin
      StackTop := SavedTop;
      Exit(-1);
    end;
  end;
  { the initializer's registers are dead once it returned: the stack top back where it was, so they are not
    roots while the constructor runs }
  StackTop := SavedTop;
  Result := 1;
end;

function XJitNew(Fr: PFrame; A, Argc: Integer): Integer;
var VA, V: TValue; O: PObj; T: PFuncTemplate; Base, J, Res: Integer; NF: PFrame; R: PValue;
begin
  if MultiRealm or JitTooDeep then Exit(1);
  R := @VStack[Fr^.Base];
  VA := R[A];
  if not IsObject(VA) then Exit(1);
  O := ObjOf(VA);
  Base := Fr^.Base + A + 1;
  if StackTop < Base + 1 + Argc then StackTop := Base + 1 + Argc;
  if (O^.OKind = okNative) and ((O^.OFlags and 32) <> 0) then
  begin
    { new Array(...): with one realm, new.target is %Array% itself, so Array_Ctor's result already has the prototype
      GetPrototypeFromConstructor gives (ES2026 23.1.1.1 step 2: %Array.prototype%), and its native runs as a plain
      native call (XFastNative) without Construct }
    if O^.Native = ArrayCtorNative then
    begin
      if not XFastNative(O, R, A, (QWord(Argc) shl 24) or (QWord(1) shl 40), Fr) then Exit(-1);
      StackTop := Fr^.Base + Fr^.Tpl^.MaxRegs;
      Exit(0);
    end;
    V := VUndefined;
    if not ConstructInPlace(VA, @R[A + 2], Argc, VA, V) then Exit(-1);
    VStack[Base - 1] := V;
    StackTop := Fr^.Base + Fr^.Tpl^.MaxRegs;
    Exit(0);
  end;
  if O^.OKind <> okFunction then Exit(1);
  T := PFuncTemplate(O^.Native);
  if T^.IsDerived and T^.IsClassCtor and (T^.CodeLen = 3) and (T^.RestReg >= 0) and
     (TOp(T^.Code[1] and $FF) = opSuperCallV) and (TOp(T^.Code[2] and $FF) = opRetUndef) then
  begin
    { a derived class's implicit constructor, super(...args) (10.2.1.4 step 4: the parent constructed with these
      arguments, not iterated, and this new.target), then the fields. It runs none of the constructor's
      instructions and pushes no frame for it, so a counted or frame-bounded run leaves it to the interpreter }
    if InstrCounted or (FrameLimitBase <> FRAME_MAX) then Exit(1);
    V := O^.Shape^.Proto;
    if not IsConstructorV(V) then Exit(1);
    if not ConstructInPlace(V, @R[A + 2], Argc, VA, V) then
    begin
      StackTop := Fr^.Base + Fr^.Tpl^.MaxRegs;
      Exit(-1);
    end;
    { the object in this's register while the fields are defined (adding one can collect and move it), then
      the result }
    VStack[Base] := V;
    if not RunFieldInit(VStack[Base - 1], V) then
    begin
      StackTop := Fr^.Base + Fr^.Tpl^.MaxRegs;
      Exit(-1);
    end;
    VStack[Base - 1] := VStack[Base];
    StackTop := Fr^.Base + Fr^.Tpl^.MaxRegs;
    Exit(0);
  end;
  if T^.IsArrow or (T^.IsMethod and not T^.IsClassCtor) or T^.IsGenerator or T^.IsAsync or not T^.FastCall or
     (T^.IsDerived and not T^.IsClassCtor) then Exit(1);
  if T^.JitState <> 1 then
  begin
    if T^.JitState = 0 then
    begin
      Inc(T^.JitCount);
      if T^.JitCount >= JitHot then JitCompile(T);
    end;
    if T^.JitState <> 1 then Exit(1);
  end;
  if PPtrUInt(T^.JitTable)[0] = 0 then Exit(1);
  if T^.IsDerived then
  begin
    { a derived class constructor: this unbound until its super() (which runs the fields) }
    if (Base + T^.MaxRegs >= STACK_MAX) or FramesFull then Exit(1);
    R[A + 1] := VHole;
  end
  else
  begin
    if (Pointer(O^.Shape) <> T^.CtorFnShape) or (T^.CtorRootShape = nil) or
       (PShape(T^.CtorRootShape)^.Proto <> GetSlot(O, T^.CtorProtoSlot)) then Exit(1);
    if (Base + T^.MaxRegs >= STACK_MAX) or FramesFull then Exit(1);
    { the fields run below before the constructor's frame is pushed, so under a frame bound they would see one frame
      fewer than the interpreter's: such a run leaves the construction to it }
    if Assigned(T^.FieldInit) and (FrameLimitBase <> FRAME_MAX) then Exit(1);
    R[A + 1] := MkPtr(NewObject(PShape(T^.CtorRootShape), Max(4, T^.ExpectedProps), okPlain));
    if Assigned(T^.FieldInit) then
    begin
      { 10.2.2 step 6.b: the instance fields before the body (a compiled initializer called here) }
      R := @VStack[Fr^.Base];
      Res := XJitFieldInit(Fr, A, T, Argc);
      if Res = 0 then
        if not RunFieldInit(R[A], R[A + 1]) then Res := -1 else Res := 1;
      if Res < 0 then
      begin
        StackTop := Fr^.Base + Fr^.Tpl^.MaxRegs;
        Exit(-1);
      end;
    end;
  end;
  R := @VStack[Fr^.Base];
  VA := R[A];
  if Argc < T^.NumParams then J := Argc + 1 else J := T^.NumParams + 1;
  if J < T^.MaxRegs then FillUndef(@VStack[Base + J], T^.MaxRegs - J);
  NF := @Frames[FrameTop];
  NF^.Closure := VA;
  NF^.NewTarget := VA;
  NF^.Tpl := T;
  NF^.Base := Base;
  NF^.PC := 0;
  NF^.RetIdx := Base - 1;
  NF^.Argc := Argc;
  NF^.Kind := 1;
  Inc(FrameTop);
  if StackTop < Base + T^.MaxRegs then StackTop := Base + T^.MaxRegs;   { (never below the caller's registers: a collection scans them) }
  Inc(JitDepth);
  Res := TJitFn(T^.Jit)(@VStack[Base], Pointer(PPtrUInt(T^.JitTable)[0]), NF, 1);
  Dec(JitDepth);
  if Res = -2 then
  begin
    StackTop := Fr^.Base + Fr^.Tpl^.MaxRegs;
    Exit(0);
  end;
  {$IFDEF GOCCIA_JITSTATS}Inc(JitFallbacks);{$ENDIF}
  if Res = -1 then InjectThrow := True else NF^.PC := Res;
  if not Execute(FrameTop - 1, V) then
  begin
    StackTop := Fr^.Base + Fr^.Tpl^.MaxRegs;
    Exit(-1);
  end;
  VStack[Base - 1] := V;
  StackTop := Fr^.Base + Fr^.Tpl^.MaxRegs;
  Result := 0;
end;

{ ---- the code's slow paths (Spike A): an instruction's whole semantics, as Execute's, for a guard that failed or
  an instruction without inline code. Fr is the running frame, its PC already past the instruction; I the
  instruction. False: a throw pending ---- }

{ JH_GetProp's object receiver O (VB) past its IC's data entries }
function JH_GetPropObj(Fr: PFrame; I: QWord; R: PValue; A: Integer; VB: TValue; IC: PPropIC; O: PObj): Boolean;
var J: Integer; V: TValue;
begin
  if (TOp(I and $FF) = opGetLength) and (O^.OKind = okArray) and ((O^.OFlags and ofBigLen) = 0) then
  begin
    R[A] := MkInt(O^.Elements^.Len);
    Exit(True);
  end;
  if (TOp(I and $FF) = opGetLength) and (O^.OKind = okTypedArray) and (O^.Shape^.Count = 0) and TAProtoPristine(O) then
  begin
    R[A] := MkInt(TALength(O));
    Exit(True);
  end;
  J := ICAccGet(IC, O, VB, V);
  if J = 0 then Exit(False);
  if J = 1 then begin VStack[Fr^.Base + A] := V; Exit(True); end;
  if not ICGetMiss(IC, O, VB, V) then Exit(False);
  VStack[Fr^.Base + A] := V;
  Result := True;
end;

{ opGetProp's cold get once ICGetHit found no entry (an object receiver): JH_GetPropObj, without JH_GetProp's
  second search of the entries. A getter in the cache that the call stub calls inline (a compiled bytecode
  function it takes without the runtime) is left to the code instead: the getter in R[MaxRegs] and the receiver
  in R[MaxRegs + 1] (free slots above the frame's registers), 2 returned. 1 done, 0 a throw pending }
function JH_GetPropAcc(Fr: PFrame; I: QWord): Integer;
var R: PValue; A, M: Integer; VB, G, V: TValue; IC: PPropIC; O: PObj; T: PFuncTemplate;
begin
  R := @VStack[Fr^.Base];
  A := (I shr 8) and $FFFF;
  VB := R[(I shr 24) and $FFFF];
  IC := @Fr^.Tpl^.ICs[I shr 40];
  O := PObj(PtrUInt(VB and PTR_MASK));
  { (JH_GetPropObj's steps for opGetProp, the cache's entries searched once) }
  if not ICAccGetter(IC, O, G) then
  begin
    if not ICGetMiss(IC, O, VB, V) then Exit(0);
    VStack[Fr^.Base + A] := V;
    Exit(1);
  end;
  if G = VUndefined then
  begin
    R[A] := VUndefined;
    Exit(1);
  end;
  M := Fr^.Tpl^.MaxRegs;
  if IsObject(G) and (ObjOf(G)^.OKind = okFunction) and ((ObjOf(G)^.OFlags and 1) = 0) and not MultiRealm and
     (Fr^.Base + M + 2 < STACK_MAX) then
  begin
    T := PFuncTemplate(ObjOf(G)^.Native);
    if (T^.JitState = 1) and ((T^.JitCallKind and 1) <> 0) and (PPtrUInt(T^.JitTable)[T^.EntryPC] <> 0) then
    begin
      R[M] := G;
      R[M + 1] := VB;
      Exit(2);
    end;
  end
  else if IsObject(G) and (ObjOf(G)^.OKind = okNative) and (ObjOf(G)^.Native <> FuncCallNative) and not MultiRealm and
     (Fr^.Base + M + 2 < STACK_MAX) then
  begin
    { a native getter (a DataView's byteLength): the call stub's call of a native, as compiled code calls a native
      method, without CallValue's }
    R[M] := G;
    R[M + 1] := VB;
    AccessorGetKey := IC^.Key;
    Exit(2);
  end;
  AccessorGetKey := IC^.Key;
  if not CallValue(G, VB, nil, 0, V) then Exit(0);
  VStack[Fr^.Base + A] := V;
  Result := 1;
end;

function JH_GetProp(Fr: PFrame; I: QWord): Boolean;
var R: PValue; A: Integer; VB, V: TValue; IC: PPropIC; O: PObj;
begin
  R := @VStack[Fr^.Base];
  A := (I shr 8) and $FFFF;
  VB := R[(I shr 24) and $FFFF];
  IC := @Fr^.Tpl^.ICs[I shr 40];
  if (VB shr 48) = TAG_PTR_HI then
  begin
    O := PObj(PtrUInt(VB and PTR_MASK));
    if O^.Hdr.Kind = ckObject then
    begin
      if ICGet(IC, O, R[A]) then Exit(True);
      Exit(JH_GetPropObj(Fr, I, R, A, VB, IC, O));
    end
    else if O^.Hdr.Kind = ckString then
    begin
      if TOp(I and $FF) = opGetLength then
      begin
        R[A] := MkInt(PStr(O)^.Len);
        Exit(True);
      end;
      O := ObjOf(StringProto);
      if O^.Shape = IC^.Shape then
      begin
        R[A] := GetSlot(O, IC^.Slot);
        Exit(True);
      end;
      ICFillString(IC);
    end;
  end;
  if not GetV(VB, IC^.Key, V) then Exit(False);
  VStack[Fr^.Base + A] := V;
  Result := True;
end;

function JH_SetProp(Fr: PFrame; I: QWord): Boolean;
var R: PValue; A: Integer;
begin
  R := @VStack[Fr^.Base];
  A := (I shr 8) and $FFFF;
  Result := XSetPropSlow(@Fr^.Tpl^.ICs[I shr 40], @R[A], R[(I shr 24) and $FFFF], Fr^.Tpl^.IsStrict);
end;

{ FastLoop's typed-array element read and write (an ordinary buffer, the view's length, a kind done without a
  call): False leaves it to the general path }
function JitTAGet(O: PObj; CI: Integer; var V: TValue): Boolean; inline;
var P: PByte;
begin
  Result := False;
  if (CI < 0) or ((ObjOf(O^.Aux1)^.OFlags and bfNoCellRead) <> 0) or
     (CI >= Int32(UInt32(O^.Aux2))) then Exit;
  P := @PBytes(PtrOf(ObjOf(O^.Aux1)^.Aux1))^.Data[0] + O^.Pad;
  case O^.OFlags shr 4 of
    taInt8: V := MkInt(PShortInt(P)[CI]);
    taUint8, taUint8C: V := MkInt(P[CI]);
    taInt16: V := MkInt(PSmallInt(P)[CI]);
    taUint16: V := MkInt(PWord(P)[CI]);
    taInt32: V := MkInt(PLongInt(P)[CI]);
    taUint32: V := MkNumber(PLongWord(P)[CI]);
    taFloat32: V := MkNumber(PSingle(P)[CI]);
    taFloat64: V := MkNumber(PDouble(P)[CI]);
  else Exit;
  end;
  Result := True;
end;

function JitTASet(O: PObj; CI: Integer; V: TValue): Boolean; inline;
var P: PByte;
begin
  Result := False;
  if (CI < 0) or ((ObjOf(O^.Aux1)^.OFlags and bfNoCellWrite) <> 0) or
     (CI >= Int32(UInt32(O^.Aux2))) then Exit;
  P := @PBytes(PtrOf(ObjOf(O^.Aux1)^.Aux1))^.Data[0] + O^.Pad;
  if IsInt(V) then
    case O^.OFlags shr 4 of
      taInt8, taUint8: P[CI] := Byte(IntOf(V));
      taInt16, taUint16: PWord(P)[CI] := Word(IntOf(V));
      taInt32, taUint32: PLongWord(P)[CI] := LongWord(IntOf(V));
      taFloat32: PSingle(P)[CI] := IntOf(V);
      taFloat64: PDouble(P)[CI] := IntOf(V);
    else Exit;
    end
  else if IsDouble(V) then
    case O^.OFlags shr 4 of
      taFloat32: PSingle(P)[CI] := DoubleOf(V);
      taFloat64: PDouble(P)[CI] := DoubleOf(V);
    else Exit;
    end
  else Exit;
  Result := True;
end;

function JH_GetElem(Fr: PFrame; I: QWord): Boolean;
var R: PValue; A, CI: Integer; VA, VB, V: TValue; O: PObj; E: PValueArray; Key: PStr; Done: Boolean;
begin
  R := @VStack[Fr^.Base];
  A := (I shr 8) and $FFFF;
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
      Exit(True);
    end;
    if (O^.OKind = okTypedArray) and JitTAGet(O, CI, V) then
    begin
      R[A] := V;
      Exit(True);
    end;
  end
  else if IsString(VB) and IsObject(VA) then
  begin
    { a name as the key (babel's t.ALIAS_KEYS[type]): the megamorphic get cache. A text with no atom is missing
      unless an object on the chain sees keys by their text (ToReadKey's test), and makes no atom (#3634) }
    if not FindAtomChecked(StrOf(VB), Key) then Exit(False);
    if Key <> nil then
    begin
      Result := KeyedMegaGet(ObjOf(VA), VA, Key, V, Done);
      if Done then
      begin
        if Result then VStack[Fr^.Base + A] := V;
        Exit;
      end;
    end
    else if KeyHeldNowhere(VA, StrOf(VB), False) then
    begin
      VStack[Fr^.Base + A] := VUndefined;
      Exit(True);
    end;
  end
  else if IsObject(VA) and IsPtr(VB) and (PCell(PtrOf(VB))^.Kind = ckSymbol) then
  begin
    { a symbol as the key (data[Symbol.asyncIterator]): its key (ToPropKey's) through the same cache }
    Result := KeyedMegaGet(ObjOf(VA), VA, PStr(PPointer(PByte(PtrOf(VB)) + 16)^), V, Done);
    if Done then
    begin
      if Result then VStack[Fr^.Base + A] := V;
      Exit;
    end;
  end;
  if not GetElemV(VA, VB, V) then Exit(False);
  VStack[Fr^.Base + A] := V;
  Result := True;
end;

function JH_SetElem(Fr: PFrame; I: QWord): Boolean;
var R: PValue; A, CI: Integer; VA, VB, V: TValue; O: PObj; E: PValueArray;
begin
  R := @VStack[Fr^.Base];
  A := (I shr 8) and $FFFF;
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
      Exit(True);
    end;
    { a hole below the length (new Array(n), a longer length): SetElemVS's dense store, with the append's check
      of the prototypes }
    if (E <> nil) and (CI >= 0) and (CI < Integer(E^.Len)) and (CI < ArrayDenseMax) and ((O^.OFlags and 64) = 0) and
       (O^.OKind = okArray) and AppendProtosPlain(O) then
    begin
      E^.Data[CI] := V;
      WriteBarrier(@E^.Hdr, V);
      Exit(True);
    end;
    if (E <> nil) and (CI = Integer(E^.Len)) and (CI < Integer(E^.Cap)) and ((O^.OFlags and 64) = 0) and
       (O^.OKind = okArray) and AppendProtosPlain(O) then
    begin
      E^.Data[CI] := V;
      WriteBarrier(@E^.Hdr, V);
      E^.Len := CI + 1;
      Exit(True);
    end;
    if (O^.OKind = okTypedArray) and JitTASet(O, CI, V) then Exit(True);
  end;
  Result := SetElemVS(VA, VB, V, Fr^.Tpl^.IsStrict);
end;

function JH_GetGlobal(Fr: PFrame; I: QWord): Boolean;
var R: PValue; A, CI: Integer; IC: PPropIC; O: PObj; V: TValue;
begin
  R := @VStack[Fr^.Base];
  A := (I shr 8) and $FFFF;
  IC := @Fr^.Tpl^.ICs[I shr 40];
  O := ObjOf(GlobalObj);
  if O^.Shape = IC^.Shape then R[A] := GetSlot(O, IC^.Slot)
  else
  begin
    CI := GLexFind(IC^.Key);
    if CI >= 0 then
    begin
      IC^.Shape := nil;
      IC^.Depth := -2 - CI;
      if not GLexGet(CI, V) then Exit(False);
      R := @VStack[Fr^.Base];
      R[A] := V;
      if TOp(I and $FF) = opTypeofGlobal then R[A] := TypeofValue(R[A]);
      Exit(True);
    end;
    CI := ShapeLookup(O^.Shape, IC^.Key);
    if CI < 0 then
    begin
      if not XGlobalGetInherited(IC^.Key, TOp(I and $FF) = opTypeofGlobal, Fr^.Tpl^.IsStrict, V) then Exit(False);
      VStack[Fr^.Base + A] := V;
      Exit(True);
    end;
    if (O^.Shape^.PFlags[CI] and pfAccessor) = 0 then
    begin
      IC^.Shape := O^.Shape; IC^.Slot := CI;
      R[A] := GetSlot(O, CI);
    end
    else
    begin
      if not GetV(GlobalObj, IC^.Key, V) then Exit(False);
      VStack[Fr^.Base + A] := V;
    end;
  end;
  if TOp(I and $FF) = opTypeofGlobal then VStack[Fr^.Base + A] := TypeofValue(VStack[Fr^.Base + A]);
  Result := True;
end;

{ opSetGlobal (the interpreter's): a global lexical binding that is not const has its index cached in the IC
  (Shape nil, Depth -2 - the index), which the code reads }
function JH_SetGlobal(Fr: PFrame; I: QWord): Boolean;
var A, CI: Integer; IC: PPropIC; O: PObj;
begin
  A := (I shr 8) and $FFFF;
  IC := @Fr^.Tpl^.ICs[I shr 40];
  O := ObjOf(GlobalObj);
  if O^.Shape = IC^.Shape then
  begin
    SetSlot(O, IC^.Slot, VStack[Fr^.Base + A]);
    Exit(True);
  end;
  CI := GLexFind(IC^.Key);
  if CI >= 0 then
  begin
    { (a const binding's store throws, and a strict-types typed one's is checked: neither is cached) }
    if not GLexConst[CI] and (GLexTypes[CI] = 0) then
    begin
      IC^.Shape := nil;
      IC^.Depth := -2 - CI;
    end;
    Exit(GLexSet(CI, VStack[Fr^.Base + A]));
  end;
  CI := ShapeLookup(O^.Shape, IC^.Key);
  { (a strict-types typed var's property is never cached: its store is checked in SetVS) }
  if (CI >= 0) and ((O^.Shape^.PFlags[CI] and (pfAccessor or pfWritable)) = pfWritable) and
     (GlobalVarType(IC^.Key) = 0) then
  begin
    IC^.Shape := O^.Shape; IC^.Slot := CI;
    SetSlot(O, CI, VStack[Fr^.Base + A]);
    Exit(True);
  end;
  if CI < 0 then
    Exit(XGlobalSetInherited(IC^.Key, VStack[Fr^.Base + A], (I shr 24) and $FFFF = 1, Fr^.Tpl^.IsStrict));
  Result := SetVS(GlobalObj, IC^.Key, VStack[Fr^.Base + A], Fr^.Tpl^.IsStrict);
end;

function JH_HasGlobalRef(Fr: PFrame; I: QWord): Boolean;
var Found: Boolean;
begin
  Result := XHasGlobalRef(Fr^.Tpl^.ICs[I shr 40].Key, Found);
  if Result then VStack[Fr^.Base + (I shr 8) and $FFFF] := MkBool(Found);
end;

function JH_SetGlobalRef(Fr: PFrame; I: QWord): Boolean;
begin
  Result := XSetGlobalRef(@Fr^.Tpl^.ICs[I shr 40], VStack[Fr^.Base + (I shr 8) and $FFFF],
    VStack[Fr^.Base + (I shr 24) and $FFFF] = VTrue, Fr^.Tpl^.IsStrict);
end;

function JH_Compare(Fr: PFrame; I: QWord): Boolean;
var R: PValue; A, Cmp: Integer; VA, VB: TValue; Bool: Boolean;
begin
  R := @VStack[Fr^.Base];
  A := (I shr 8) and $FFFF;
  VA := R[(I shr 24) and $FFFF];
  VB := R[I shr 40];
  case TOp(I and $FF) of
    opSEq:
      begin
        Cmp := SEqFastStatus(VA, VB);
        if Cmp < 0 then Exit(PollDeadlineLimits);
        R[A] := MkBool(Cmp <> 0);
        Exit(True);
      end;
    opSNe:
      begin
        Cmp := SEqFastStatus(VA, VB);
        if Cmp < 0 then Exit(PollDeadlineLimits);
        R[A] := MkBool(Cmp = 0);
        Exit(True);
      end;
    opEq, opNe:
      begin
        if not LooseEquals(VA, VB, Bool) then Exit(False);
        if TOp(I and $FF) = opNe then Bool := not Bool;
        VStack[Fr^.Base + A] := MkBool(Bool);
        Exit(True);
      end;
  end;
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
    if not CompareSlow(VA, VB, Cmp) then Exit(False);
    case TOp(I and $FF) of
      opLt: Bool := Cmp = -1;
      opLe: Bool := (Cmp = -1) or (Cmp = 0);
      opGt: Bool := Cmp = 1;
    else Bool := (Cmp = 1) or (Cmp = 0);
    end;
  end;
  VStack[Fr^.Base + A] := MkBool(Bool);
  Result := True;
end;

type
  { a compiled opDefProp's cache: a receiver of Shape gets the property in Slot, its shape NewShape (nil: Shape's
    own property, written over) }
  PDefCache = ^TDefCache;
  TDefCache = record
    Shape, NewShape: PShape;
    Slot: Integer;
  end;

  { a private member site's cache (opGetPriv, opSetPriv): the receiver's shape, the private name (a key atom:
    permanent), its slot (a data property; for a store, a writable one) }
  PPrivCache = ^TPrivCache;
  TPrivCache = record
    Shape: PShape;
    Key: TValue;
    Slot: Integer;
  end;

threadvar { thread-scratch: the compiler's, for the template it compiles }
  JitDefCaches: array of PDefCache;   { the compiling template's (DeferCold's V an index here) }
  JitDefCacheCount: Integer;

threadvar
  { every define and private-member cache the thread's compiled code has, for JitForgetRetiredShapes (Goccia.Core
    retires shapes and frees their records) and JitEngineDone (the code goes, so do they). The engine's, as
    its code mappings are }
  JitDefList: array of PDefCache;
  JitPrivList: array of PPrivCache;
  JitDefListCount, JitPrivListCount: Integer;

function JitNewDefCache: PDefCache;
begin
  if JitDefListCount >= Length(JitDefList) then SetLength(JitDefList, JitDefListCount * 2 + 64);
  Result := AllocMem(SizeOf(TDefCache));
  JitDefList[JitDefListCount] := Result;
  Inc(JitDefListCount);
end;

function JitNewPrivCache: PPrivCache;
begin
  if JitPrivListCount >= Length(JitPrivList) then SetLength(JitPrivList, JitPrivListCount * 2 + 64);
  Result := AllocMem(SizeOf(TPrivCache));
  JitPrivList[JitPrivListCount] := Result;
  Inc(JitPrivListCount);
end;

{ compiled code's opDefProp past its cache (XFastDefProp), then its cache: a plain data property added by one
  transition, or written over }
function JH_DefPropC(Fr: PFrame; I: QWord; C: PDefCache): Boolean;
var R: PValue; A, CI: Integer; Key: PStr; Old, NS: PShape; O: PObj;
begin
  R := @VStack[Fr^.Base];
  A := (I shr 8) and $FFFF;
  Key := PStr(PtrOf(Fr^.Tpl^.Consts[I shr 40]));
  Old := nil; CI := -1;
  if IsObject(R[A]) then
  begin
    Old := ObjOf(R[A])^.Shape;
    CI := ShapeLookup(Old, Key);
  end;
  Result := XFastDefProp(R[A], Key, R[(I shr 24) and $FFFF]);
  if not Result or (Old = nil) or Old^.IsDict or not IsObject(R[A]) then Exit;
  O := ObjOf(R[A]);
  NS := O^.Shape;
  if NS^.IsDict then Exit;
  if CI >= 0 then
  begin
    if (NS = Old) and (Old^.PFlags[CI] = pfDefault) then
    begin
      C^.Shape := Old; C^.NewShape := nil; C^.Slot := CI;
    end;
  end
  else if (NS^.Parent = Old) and (NS^.Count = Old^.Count + 1) and (NS^.Keys[NS^.Count - 1] = Key) and
     (NS^.PFlags[NS^.Count - 1] = pfDefault) then
  begin
    C^.Shape := Old; C^.NewShape := NS; C^.Slot := NS^.Count - 1;
  end;
end;

function JH_Alloc(Fr: PFrame; I: QWord): Boolean;
var R: PValue; A: Integer;
begin
  R := @VStack[Fr^.Base];
  A := (I shr 8) and $FFFF;
  case TOp(I and $FF) of
    opClosure: XFastClosure(Fr, R, A, I shr 40);
    opNewObj: XFastNewObj(R, A, I shr 40);
    opDefProp: Exit(XFastDefProp(R[A], PStr(PtrOf(Fr^.Tpl^.Consts[I shr 40])), R[(I shr 24) and $FFFF]));
    opNot: R[A] := MkBool(not ToBool(R[(I shr 24) and $FFFF]));
    opTypeof: R[A] := TypeofValue(R[(I shr 24) and $FFFF]);
  end;
  Result := True;
end;

function JH_ToBool(V: TValue): Boolean;
begin
  Result := ToBool(V);
end;

{ opTry as Execute's: a handler of the frame (Fr^.PC already past the instruction), its target the try's offset from
  there. A throw from the compiled code leaves it with -1 and its frame in place: the interpreter's unwinding finds
  this handler and goes on at its target }
function JH_Try(Fr: PFrame; I: QWord): Boolean;
begin
  if HandlerTop >= Length(Handlers) then SetLength(Handlers, HandlerTop * 2 + 64);
  Handlers[HandlerTop].Frame := FrameTop - 1;
  Handlers[HandlerTop].PC := Fr^.PC + SarInt64(Int64(I), 40);
  Handlers[HandlerTop].ExcIdx := Fr^.Base + Integer((I shr 8) and $FFFF);
  Handlers[HandlerTop].Kind := (I shr 24) and $FFFF;
  Inc(HandlerTop);
  Result := True;
end;

{ opIterClose as Execute's: an iterator record left open (a destructuring's, a loop's break) closed, its register
  cleared first; a done record (undefined) has nothing to close }
function JH_IterClose(Fr: PFrame; I: QWord): Boolean;
var A: Integer; V: TValue;
begin
  A := (I shr 8) and $FFFF;
  V := VStack[Fr^.Base + A];
  if not IsObject(V) then Exit(True);
  VStack[Fr^.Base + A] := VUndefined;
  Result := IteratorCloseV(V, False);
end;

{ the call of helper H (Fr, I) for instruction PC; a False result returns -1 (the throw pending) }
procedure EmitHelper(H: Pointer; PC: Integer; I: QWord);
begin
  JRex(False, 0, 0, jR12); JB($C7); JMem(0, jR12, PtrInt(@PFrame(nil)^.PC)); JD(Cardinal(PC + 1));
  MovRR(jDI, jR12);
  MovRI(jSI, I);
  CallAbs(H);
  JB($84); JB($C0);                                { test al, al }
  JccThrow(ccE);
end;

{ opGetPriv / opSetPriv past the site's cache C: a data property found by the shape (for a store, a writable one)
  fills it; anything else PrivateGet's or PrivateSet's }
function JH_PrivC(Fr: PFrame; I: QWord; C: PPrivCache): Boolean;
var R: PValue; A, B, K, CI: Integer; O: PObj; V: TValue;
begin
  R := @VStack[Fr^.Base];
  A := (I shr 8) and $FFFF;
  B := (I shr 24) and $FFFF;
  K := I shr 40;
  if TOp(I and $FF) = opGetPriv then
  begin
    if IsObject(R[B]) and IsPtr(R[K]) then
    begin
      O := ObjOf(R[B]);
      CI := ShapeLookup(O^.Shape, PStr(PtrOf(R[K])));
      if (CI >= 0) and ((O^.Shape^.PFlags[CI] and pfAccessor) = 0) then
      begin
        C^.Shape := O^.Shape; C^.Key := R[K]; C^.Slot := CI;
        R[A] := GetSlot(O, CI);
        Exit(True);
      end;
    end;
    if not PrivateGet(R[B], PStr(PtrOf(R[K])), V) then Exit(False);
    VStack[Fr^.Base + A] := V;
    Exit(True);
  end;
  if IsObject(R[A]) and IsPtr(R[K]) then
  begin
    O := ObjOf(R[A]);
    CI := ShapeLookup(O^.Shape, PStr(PtrOf(R[K])));
    if (CI >= 0) and ((O^.Shape^.PFlags[CI] and (pfAccessor or pfWritable)) = pfWritable) then
    begin
      C^.Shape := O^.Shape; C^.Key := R[K]; C^.Slot := CI;
      SetSlot(O, CI, R[B]);
      Exit(True);
    end;
  end;
  Result := PrivateSet(R[A], PStr(PtrOf(R[K])), R[B]);
end;

function JH_Arith(Fr: PFrame; I: QWord): Boolean;
var R: PValue; A, CI, NP: Integer; VA, VB, V: TValue; Sum: Int64; D: Double; Op: TOp;
begin
  R := @VStack[Fr^.Base];
  A := (I shr 8) and $FFFF;
  Op := TOp(I and $FF);
  VA := R[(I shr 24) and $FFFF];
  { C is a register only for the two-operand instructions (the immediates' and unary ones' C is not) }
  case Op of
    opAdd, opSub, opMul, opDiv, opMod, opShr, opUShr, opBitAnd, opBitOr, opBitXor, opShl, opPow: VB := R[I shr 40];
  else VB := VUndefined;
  end;
  case Op of
    opAdd:
      if IsInt(VA) and IsInt(VB) then
      begin
        Sum := Int64(IntOf(VA)) + Int64(IntOf(VB));
        if (Sum >= -2147483648) and (Sum <= 2147483647) then R[A] := MkInt(Int32(Sum)) else R[A] := MkDouble(Sum);
      end
      else if IsNumber(VA) and IsNumber(VB) then R[A] := MkDouble(NumOf(VA) + NumOf(VB))
      else if IsString(VA) and IsString(VB) then
      begin
        if not ConcatStringsValue(StrOf(VA), StrOf(VB), V) then Exit(False);
        R[A] := V;
      end
      else
      begin
        if not AddNumbersSlow(VA, VB, V) then Exit(False);
        VStack[Fr^.Base + A] := V;
      end;
    opAddI, opSubI, opIncI:
      begin
        CI := SarInt64(Int64(I), 40);
        if IsInt(VA) then
        begin
          Sum := Int64(IntOf(VA)) + CI;
          if (Sum >= -2147483648) and (Sum <= 2147483647) then R[A] := MkInt(Int32(Sum)) else R[A] := MkDouble(Sum);
        end
        else if VA < DOUBLE_LIMIT then R[A] := MkDouble(PDouble(@VA)^ + CI)
        else
        begin
          if not XAddImmSlow(Op, VA, CI, V) then Exit(False);
          VStack[Fr^.Base + A] := V;
        end;
      end;
    opSub, opMul:
      if IsInt(VA) and IsInt(VB) then
      begin
        if Op = opSub then Sum := Int64(IntOf(VA)) - Int64(IntOf(VB)) else Sum := Int64(IntOf(VA)) * Int64(IntOf(VB));
        if (Sum >= -2147483648) and (Sum <= 2147483647) and not ((Sum = 0) and (Op = opMul) and
           ((IntOf(VA) < 0) or (IntOf(VB) < 0))) then R[A] := MkInt(Int32(Sum))
        else if Op = opSub then R[A] := MkDouble(Sum)
        else R[A] := MkDouble(Double(IntOf(VA)) * Double(IntOf(VB)));
      end
      else if IsNumber(VA) and IsNumber(VB) then
      begin
        if Op = opSub then R[A] := MkDouble(NumOf(VA) - NumOf(VB)) else R[A] := MkDouble(NumOf(VA) * NumOf(VB));
      end
      else
      begin
        if not ArithSlow(Op, VA, VB, V) then Exit(False);
        VStack[Fr^.Base + A] := V;
      end;
    opDiv:
      if IsNumber(VA) and IsNumber(VB) then R[A] := MkNumber(NumOf(VA) / NumOf(VB))
      else
      begin
        if not ArithSlow(opDiv, VA, VB, V) then Exit(False);
        VStack[Fr^.Base + A] := V;
      end;
    opMod:
      if IsInt(VA) and IsInt(VB) and (IntOf(VB) > 0) and (IntOf(VA) >= 0) then R[A] := MkInt(IntOf(VA) mod IntOf(VB))
      else if IsNumber(VA) and IsNumber(VB) then R[A] := MkNumber(NumberRemainder(NumOf(VA), NumOf(VB)))
      else
      begin
        if not ArithSlow(opMod, VA, VB, V) then Exit(False);
        VStack[Fr^.Base + A] := V;
      end;
    opBitAndI, opBitOrI, opBitXorI, opShlI, opShrI, opUShrI:
      begin
        if not XBitImm(Op, VA, Int32(SarInt64(Int64(I), 40)), V) then Exit(False);
        VStack[Fr^.Base + A] := V;
      end;
    opPow:
      if IsNumber(VA) and IsNumber(VB) then R[A] := MkNumber(NumberExponentiation(NumOf(VA), NumOf(VB)))
      else
      begin
        if not ArithSlow(opPow, VA, VB, V) then Exit(False);
        VStack[Fr^.Base + A] := V;
      end;
    opShr, opUShr:
      if QuickInt32(VA, CI) and QuickInt32(VB, NP) then
      begin
        if Op = opShr then R[A] := MkInt(SarLongint(CI, NP and 31)) else R[A] := MkNumber(UInt32(CI) shr (NP and 31));
      end
      else
      begin
        if not ArithSlow(Op, VA, VB, V) then Exit(False);
        VStack[Fr^.Base + A] := V;
      end;
    opBitAnd, opBitOr, opBitXor, opShl:
      if QuickInt32(VA, CI) and QuickInt32(VB, NP) then
        case Op of
          opBitAnd: R[A] := MkInt(CI and NP);
          opBitOr: R[A] := MkInt(CI or NP);
          opBitXor: R[A] := MkInt(CI xor NP);
        else R[A] := MkInt(Int32(UInt32(CI) shl (NP and 31)));
        end
      else
      begin
        if not ArithSlow(Op, VA, VB, V) then Exit(False);
        VStack[Fr^.Base + A] := V;
      end;
    opNeg:
      if IsInt(VA) and (IntOf(VA) <> 0) and (IntOf(VA) <> Low(Int32)) then R[A] := MkInt(-IntOf(VA))
      else if IsBigInt(VA) then R[A] := XBigNegate(VA)
      else
      begin
        if not ToNumericV(VA, V) then Exit(False);
        if IsBigInt(V) then V := XBigNegate(V) else V := MkDouble(-NumOf(V));
        VStack[Fr^.Base + A] := V;
      end;
    opBitNot:
      if IsInt(VA) then R[A] := MkInt(not IntOf(VA))
      else
      begin
        if not ToNumericV(VA, V) then Exit(False);
        if IsBigInt(V) then V := XBigAddInt(XBigNegate(V), -1)
        else if not ArithSlow(opBitXor, V, MkInt(-1), V) then Exit(False);
        VStack[Fr^.Base + A] := V;
      end;
    opToNum, opToNumeric:
      if IsNumber(VA) then R[A] := VA
      else if Op = opToNumeric then
      begin
        if not ToNumericV(VA, V) then Exit(False);
        VStack[Fr^.Base + A] := V;
      end
      else
      begin
        if not ToNumberV(VA, D) then Exit(False);
        VStack[Fr^.Base + A] := MkNumber(D);
      end;
  end;
  Result := True;
end;

{ opCheckThis's throw: a derived constructor's this before super() }
function JH_CheckThis(Fr: PFrame; I: QWord): Boolean;
begin
  Result := ThrowError('ReferenceError', 'Must call super constructor in derived class before accessing ''this'' or returning from derived constructor');
end;

{ opSuperCall / opSuperCallV (Execute's case, without its frame push): 13.3.7.1 SuperCall, the parent constructed
  with this frame's new.target, this bound, then the fields }
function JH_SuperCall(Fr: PFrame; I: QWord): Boolean;
var R: PValue; A, Argc, J: Integer; O: PObj; V, VA: TValue;
begin
  R := @VStack[Fr^.Base];
  A := (I shr 8) and $FFFF;
  if TOp(I and $FF) = opSuperCallV then
  begin
    O := ObjOf(R[A + 2]);
    Argc := ArrayLen(O);
    if Fr^.Base + A + 2 + Argc + 4 >= STACK_MAX then Exit(ThrowError('RangeError', 'Maximum call stack size exceeded'));
    for J := 0 to Argc - 1 do
    begin
      V := O^.Elements^.Data[J];
      if V = VHole then V := VUndefined;
      R[A + 2 + J] := V;
    end;
  end
  else Argc := (I shr 24) and $FFFF;
  if (I shr 40) = 1 then VA := R[A + 1] else VA := ObjOf(Fr^.Closure)^.Shape^.Proto;
  if not IsConstructorV(VA) then Exit(ThrowTypeError('Super constructor is not a constructor'));
  StackTop := Max(StackTop, Fr^.Base + A + 2 + Argc);
  if not Construct(VA, @R[A + 2], Argc, Fr^.NewTarget, V) then Exit(False);
  StackTop := Fr^.Base + Fr^.Tpl^.MaxRegs;
  R := @VStack[Fr^.Base];
  if R[0] <> VHole then Exit(ThrowError('ReferenceError', 'Super constructor may only be called once'));
  R[0] := V;
  R[A] := V;
  SuperCallDone(Fr, A);
  Result := RunFieldInit(Fr^.Closure, V);
end;

{ opDefField / opDefFieldC / opDefEnumMember (Execute's case): a class field's CreateDataPropertyOrThrow, an enum
  member's define; opDefField and opDefEnumMember cache the add transition, which an enum that is already some
  object's prototype does not take (its read-only member is AddProperty's, which tells the prototype caches), and
  which a bytecode file's enum member never takes or fills }
function JH_DefField(Fr: PFrame; I: QWord): Boolean;
var R: PValue; A: Integer; IC: PPropIC; Key: PStr; O: PObj; V, VB: TValue;
begin
  R := @VStack[Fr^.Base];
  A := (I shr 8) and $FFFF;
  { a bytecode file's receiver may be no object (the inline path's checks send that here) }
  if Fr^.Tpl^.Loaded and not IsObject(R[A]) then Exit(XBadOperand);
  if (TOp(I and $FF) = opDefEnumMember) and Fr^.Tpl^.Loaded then
    Exit(DefineEnumMemberOrThrow(R[A], Fr^.Tpl^.ICs[I shr 40].Key, R[(I shr 24) and $FFFF]));
  if TOp(I and $FF) <> opDefFieldC then
  begin
    IC := @Fr^.Tpl^.ICs[I shr 40];
    Key := IC^.Key;
    O := ObjOf(R[A]);
    { only an okPlain receiver takes the cached transition (Execute's case says why) }
    if (O^.Shape = IC^.Shape) and (O^.OKind = okPlain) and (IC^.NewShape <> nil) and (IC^.Slot < O^.InlineCap) and
       ((O^.OFlags and 8) = 0) and ((O^.Hdr.Extra = 0) or (TOp(I and $FF) = opDefField)) then
    begin
      V := R[(I shr 24) and $FFFF];
      if (V < DOUBLE_LIMIT) and (IC^.DblNoted = 0) then JitNoteDblStore(IC);
      O^.Shape := IC^.NewShape;
      O^.Slots[IC^.Slot] := V;
      WriteBarrier(@O^.Hdr, V);
      Exit(True);
    end;
    VB := MkPtr(O^.Shape);
    if TOp(I and $FF) = opDefField then
    begin
      if not CreateDataPropOrThrow(R[A], Key, R[(I shr 24) and $FFFF]) then Exit(False);
    end
    else if not DefineEnumMemberOrThrow(R[A], Key, R[(I shr 24) and $FFFF]) then Exit(False);
    O := ObjOf(VStack[Fr^.Base + A]);
    if (O^.OKind = okPlain) and not O^.Shape^.IsDict and (O^.Shape^.Parent = PShape(PtrOf(VB))) and
       (O^.Shape^.Count > 0) and (O^.Shape^.Keys[O^.Shape^.Count - 1] = Key) then
    begin
      CacheAddTransition(IC, O^.Shape);
      V := VStack[Fr^.Base + ((I shr 24) and $FFFF)];
      if (V < DOUBLE_LIMIT) and (IC^.DblNoted = 0) then JitNoteDblStore(IC);
    end;
    Exit(True);
  end;
  Result := XDefFieldC(Fr^.Base, A, (I shr 24) and $FFFF, I shr 40);
end;

{ instanceof's walks, cached by the receiver's shape and the prototype looked for: valid while no prototype changed
  (ProtoEpoch; not when AddICUnsafe says it would not be bumped) and no collection moved or freed an object (a
  prototype's address could be another object's after one). Each engine has a table of its own, made at its first
  store and freed with it (JitFreeInstOf): another engine can put its shapes and prototypes at the same addresses }
type
  TInstOfEntry = record Shape: Pointer; Target: TValue; Epoch, Minor, Major: Integer; Res: Integer; end;
  TInstOfCache = array[0..1023] of TInstOfEntry;
threadvar
  InstOfCache: ^TInstOfCache;

procedure JitFreeInstOf;
begin
  if InstOfCache <> nil then FreeMem(InstOfCache);
  InstOfCache := nil;
end;

{ (the walk and the store on their own: AddICUnsafe is a threadvar, which inlined loads FPC miscompiles) }
function CachedProtoChainMiss(O: PObj; Target: TValue; Slot: PtrUInt): Integer; noinline;
var P: ^TInstOfEntry;
begin
  Result := FastProtoChainHas(O, Target);
  if (Result <> 2) and not AddICUnsafe then
  begin
    if InstOfCache = nil then InstOfCache := AllocMem(SizeOf(TInstOfCache));
    P := @InstOfCache^[Slot];
    P^.Shape := O^.Shape; P^.Target := Target; P^.Epoch := ProtoEpoch;
    P^.Minor := GCMinorCount; P^.Major := GCMajorCount; P^.Res := Result;
  end;
end;

function CachedProtoChainHas(O: PObj; Target: TValue): Integer; inline;
var E: ^TInstOfEntry; Table: Pointer; Slot: PtrUInt;
begin
  Slot := ((PtrUInt(O^.Shape) shr 4) xor (PtrUInt(Target) shr 3)) and 1023;
  Table := InstOfCache;
  if Table <> nil then
  begin
    E := Table;
    Inc(E, Slot);
    if (E^.Shape = Pointer(O^.Shape)) and (E^.Target = Target) and (E^.Epoch = ProtoEpoch) and
       (E^.Minor = GCMinorCount) and (E^.Major = GCMajorCount) then Exit(E^.Res);
  end;
  Result := CachedProtoChainMiss(O, Target, Slot);
end;

{ opSetFnName (the interpreter's case: the function in R[A] named after the key in R[B], C's prefix: 1 get, 2 set),
  on its own for SetFnNameFromKey's string temporaries }
function JH_SetFnName(Fr: PFrame; I: QWord): Boolean;
var A: Integer; Key: PStr;
begin
  A := Fr^.Base + Integer((I shr 8) and $FFFF);
  if Fr^.Tpl^.Loaded and not OpdDefineTarget(VStack[A], AtomName) then
  begin
    XBadOperand;
    Exit(False);
  end;
  if not ToPropKey(VStack[Fr^.Base + Integer((I shr 24) and $FFFF)], Key) then Exit(False);
  case I shr 40 of
    1: Result := SetFnNameFromKey(VStack[A], Key, 'get');
    2: Result := SetFnNameFromKey(VStack[A], Key, 'set');
  else
    Result := SetFnNameFromKey(VStack[A], Key, '');
  end;
end;

{ opDefPropC (the interpreter's case: a computed key's data property on the object literal in R[A], the key in
  R[B] and the value in R[C]; an integer key on an array literal is its element) }
function JH_DefPropComputed(Fr: PFrame; I: QWord): Boolean;
var A: Integer; VB: TValue; Key: PStr;
begin
  A := Fr^.Base + Integer((I shr 8) and $FFFF);
  VB := VStack[Fr^.Base + Integer((I shr 24) and $FFFF)];
  if IsInt(VB) and (ObjOf(VStack[A])^.OKind = okArray) then
    Exit(SetElemV(VStack[A], VB, VStack[Fr^.Base + Integer(I shr 40)]));
  if not ToPropKey(VB, Key) then Exit(False);
  Result := DefineOwnChecked(VStack[A], Key, VStack[Fr^.Base + Integer(I shr 40)], pfDefault);
end;

{ GetIter (JH_Misc's case on its own: JH_Misc's string temporaries give each of its calls an exception frame) }
function JH_GetIter(Fr: PFrame; I: QWord): Boolean;
var V, It, NextM: TValue; A: Integer; Handled: Boolean;
begin
  V := VStack[Fr^.Base + Integer((I shr 24) and $FFFF)];
  { a generator or a Map or Set with the intrinsics in place first (GetIteratorRec's cases, without its others) }
  if IsObject(V) and (ObjOf(V)^.OKind = okGenerator) and GenIterationIntact(ObjOf(V)) then
  begin
    It := V;
    NextM := GenNextFn;
  end
  else if IsObject(V) and (ObjOf(V)^.OKind in [okMap, okSet]) and CallMapSetIterHook(V, It, NextM) then
  else if IsObject(V) and (ObjOf(V)^.OKind = okPlain) and not MultiRealm then
  begin
    if not JitGetIterPlain(V, It, NextM, Handled) then Exit(False);
    if not Handled and not GetIteratorRec(V, It, NextM) then Exit(False);
  end
  else if not GetIteratorRec(V, It, NextM) then Exit(False);
  A := Fr^.Base + Integer((I shr 8) and $FFFF);
  VStack[A] := It;
  VStack[A + 1] := NextM;
  Result := True;
end;

{ instanceof (JH_Misc's case on its own, so the hot path keeps its locals in registers): FastLoop's guarded
  prototype-chain walk for a bytecode constructor, else InstanceOf }
function JH_InstanceOf(Fr: PFrame; I: QWord): Boolean;
var R: PValue; V, VB: TValue; O: PObj; Tpl: PFuncTemplate; J: Integer; Bool: Boolean;
begin
  R := @VStack[Fr^.Base];
  V := R[I shr 40];
  VB := R[(I shr 24) and $FFFF];
  if IsObject(V) and not MultiRealm then
  begin
    O := ObjOf(V);
    Tpl := PFuncTemplate(O^.Native);
    if (O^.OKind = okFunction) and (Pointer(O^.Shape) = Tpl^.NoHIShape) and (Pointer(O^.Shape) = Tpl^.CtorFnShape) and
       (ObjOf(FunctionProto)^.Shape = HIFPShape) then
    begin
      V := GetSlot(O, Tpl^.CtorProtoSlot);
      if IsObject(V) then
      begin
        if not IsObject(VB) then begin R[(I shr 8) and $FFFF] := VFalse; Exit(True); end;
        J := CachedProtoChainHas(ObjOf(VB), V);
        if J <> 2 then begin R[(I shr 8) and $FFFF] := MkBool(J = 1); Exit(True); end;
      end;
    end
    else if O^.OKind = okNative then
    begin
      { a native constructor (Promise, Map): its prototype property through the cached slot, the same walk; the
        fill checks Function.prototype's @@hasInstance again when its shape moved }
      if (O^.Shape <> INShape) or (ObjOf(FunctionProto)^.Shape <> HIFPShape) or
         (HIFPShape^.Version <> HIFPVer) then NativeInstOfFill(O);
      if O^.Shape = INShape then
      begin
        V := GetSlot(O, INSlot);
        if IsObject(V) then
        begin
          if not IsObject(VB) then begin R[(I shr 8) and $FFFF] := VFalse; Exit(True); end;
          J := CachedProtoChainHas(ObjOf(VB), V);
          if J <> 2 then begin R[(I shr 8) and $FFFF] := MkBool(J = 1); Exit(True); end;
        end;
      end;
    end;
  end;
  if not InstanceOf(VB, R[I shr 40], Bool) then Exit(False);
  VStack[Fr^.Base + Integer((I shr 8) and $FFFF)] := MkBool(Bool);
  Result := True;
end;

function JH_Misc(Fr: PFrame; I: QWord): Boolean;
var R: PValue; A, B, C, J: Integer; V, VB: TValue; O: PObj; Bool: Boolean; Idx: Int64; Key: PStr; U: PUpval;
begin
  R := @VStack[Fr^.Base];
  A := (I shr 8) and $FFFF;
  B := (I shr 24) and $FFFF;
  C := I shr 40;
  case TOp(I and $FF) of
    opInstanceof:
      begin
        { FastLoop's case: a bytecode function whose shape InstanceOf verified and whose prototype slot is cached,
          walked without proxies }
        V := R[C];
        if IsObject(V) and not MultiRealm then
        begin
          O := ObjOf(V);
          if (O^.OKind = okFunction) and (Pointer(O^.Shape) = PFuncTemplate(O^.Native)^.NoHIShape) and
             (Pointer(O^.Shape) = PFuncTemplate(O^.Native)^.CtorFnShape) and
             (ObjOf(FunctionProto)^.Shape = HIFPShape) then
          begin
            V := GetSlot(O, PFuncTemplate(O^.Native)^.CtorProtoSlot);
            if IsObject(V) then
            begin
              if not IsObject(R[B]) then begin R[A] := VFalse; Exit(True); end;
              J := FastProtoChainHas(ObjOf(R[B]), V);
              if J <> 2 then begin R[A] := MkBool(J = 1); Exit(True); end;
            end;
          end;
        end;
        if not InstanceOf(R[B], R[C], Bool) then Exit(False);
        VStack[Fr^.Base + A] := MkBool(Bool);
      end;
    opIn:
      begin
        if not IsObject(R[C]) then
          Exit(ThrowTypeError('Cannot use ''in'' operator to search for a key in a non-object'));
        O := ObjOf(R[C]);
        Bool := False;
        if IndexFromValue(R[B], Idx) and (O^.Elements <> nil) and (Idx < O^.Elements^.Len) and
           (O^.Elements^.Data[Idx] <> VHole) then Bool := True
        else
        begin
          if not ToReadKey(R[C], R[B], False, Key) then Exit(False);
          { Key nil: held nowhere (Bool stays False) }
          if (Key <> nil) and not HasPropertyV(VStack[Fr^.Base + C], Key, Bool) then Exit(False);
        end;
        VStack[Fr^.Base + A] := MkBool(Bool);
      end;
    opNewArr:
      begin
        O := NewArray(B, Max(B, 4));
        R := @VStack[Fr^.Base];
        if (O^.Elements^.Hdr.Flags and cfOld) <> 0 then
          for J := 0 to B - 1 do ValueArrayStore(O^.Elements, J, R[C + J])
        else
          for J := 0 to B - 1 do O^.Elements^.Data[J] := R[C + J];
        R[A] := MkPtr(O);
      end;
    opGetIter:
      begin
        if not GetIteratorRec(R[B], V, VB) then Exit(False);
        VStack[Fr^.Base + A] := V;
        VStack[Fr^.Base + A + 1] := VB;
      end;
    opForIn:
      begin
        if not ForInKeys(R[B], V, VB) then Exit(False);
        VStack[Fr^.Base + A] := V;
        VStack[Fr^.Base + C] := VB;
        VStack[Fr^.Base + A + 1] := ArrayIterNextFnOf;
      end;
    { reserved first, as the interpreter's (#3655) }
    opArrPush: if not ArrayPushChecked(ObjOf(R[A]), R[B]) then Exit(False);
    opArrHole: if not ArrayPushChecked(ObjOf(R[A]), VHole) then Exit(False);
    opClose:
      begin
        CloseUpvals(Fr^.Base + A);
        for J := A to B - 1 do VStack[Fr^.Base + J] := VUndefined;
      end;
    opToStr:
      if not IsString(R[B]) then
      begin
        if not ToStringV(R[B], V) then Exit(False);
        VStack[Fr^.Base + A] := V;
      end
      else R[A] := R[B];
    opRegExp:
      begin
        if not Assigned(RegExpCreateHook) then Exit(ThrowError('SyntaxError', 'RegExp is not available'));
        if not CallRegExpCreateHook(PStr(PtrOf(Fr^.Tpl^.Consts[C])), B, V) then Exit(False);
        VStack[Fr^.Base + A] := V;
      end;
    opGetPriv:
      begin
        if not PrivateGet(R[B], PStr(PtrOf(R[C])), V) then Exit(False);
        VStack[Fr^.Base + A] := V;
      end;
    opSetPriv: if not PrivateSet(R[A], PStr(PtrOf(R[C])), R[B]) then Exit(False);
    opPrivIn:
      begin
        { the interpreter's message (Goccia.VM opPrivIn) }
        if not IsObject(R[B]) then
          Exit(ThrowTypeError('Cannot use ''in'' operator to search for ''' + StrToUnicode(PStr(PtrOf(R[C]))) +
            ''' in ' + ValueDisplayText(R[B])));
        if ShapeLookup(ObjOf(R[B])^.Shape, PStr(PtrOf(R[C]))) >= 0 then R[A] := VTrue else R[A] := VFalse;
      end;
    opSetUpv:
      begin
        U := PUpval(PtrOf(PValueArray(PtrOf(ObjOf(Fr^.Closure)^.Aux2))^.Data[InsUpv(I)]));
        if U^.StackIndex >= 0 then VStack[U^.StackIndex] := R[A]
        else
        begin
          U^.Value := R[A];
          WriteBarrier(@U^.Hdr, R[A]);
        end;
      end;
  end;
  Result := True;
end;

{ a compare-and-jump's slow path: 1 jump, 0 not, -1 a throw pending }
function JH_JumpCmp(Fr: PFrame; I: QWord): Integer;
var R: PValue; VA, VB: TValue; Cmp: Integer; Bool: Boolean;
begin
  R := @VStack[Fr^.Base];
  VA := R[(I shr 8) and $FFFF];
  VB := R[(I shr 24) and $FFFF];
  case TOp(I and $FF) of
    opJSEq:
      begin
        Cmp := SEqFastStatus(VA, VB);
        if Cmp < 0 then if not PollDeadlineLimits then Exit(-1);
        Exit(Cmp);
      end;
    opJNSEq:
      begin
        Cmp := SEqFastStatus(VA, VB);
        if Cmp < 0 then if not PollDeadlineLimits then Exit(-1);
        Exit(Ord(Cmp = 0));
      end;
  end;
  if IsNumber(VA) and IsNumber(VB) then
    case TOp(I and $FF) of
      opJNLt: Bool := NumOf(VA) < NumOf(VB);
      opJNLe: Bool := NumOf(VA) <= NumOf(VB);
      opJNGt: Bool := NumOf(VA) > NumOf(VB);
    else Bool := NumOf(VA) >= NumOf(VB);
    end
  else
  begin
    if not CompareSlow(VA, VB, Cmp) then Exit(-1);
    case TOp(I and $FF) of
      opJNLt: Bool := Cmp = -1;
      opJNLe: Bool := (Cmp = -1) or (Cmp = 0);
      opJNGt: Bool := Cmp = 1;
    else Bool := (Cmp = 1) or (Cmp = 0);
    end;
  end;
  Result := Ord(not Bool);
end;

{ opIterNext over a suspended generator with the intrinsic next (FastLoop's Kind 4 case), its body compiled:
  resumed inline (XGenInline) and its code run here; a yield is suspended here (as FastLoop's opYield), a return
  completes it (XGenInlineReturn). Any other stop finishes the step as GeneratorResume does: the frame becomes
  Kind 3 and a nested Execute runs it to its next yield, its return or its throw. 1 done (the jump), 0 the value
  in the consumer's R[A], -1 a throw pending, 2 not taken (nothing changed: IteratorStepRec's) }
{ N values from Src to Dst, and N undefineds from Dst (a generator's registers: FPC's loops reload and spill per
  value, about seven instructions each). Four values a step through two 16-byte moves (the buffers do not overlap),
  then the last three or fewer one at a time }
procedure CopyValues(Dst, Src: PValue; N: NativeInt); assembler; nostackframe;
asm
  cmpq $4, %rdx
  jl .Ltail
.Lquads:
  movups (%rsi), %xmm0
  movups 16(%rsi), %xmm1
  movups %xmm0, (%rdi)
  movups %xmm1, 16(%rdi)
  addq $32, %rsi
  addq $32, %rdi
  subq $4, %rdx
  cmpq $4, %rdx
  jge .Lquads
.Ltail:
  testq %rdx, %rdx
  jle .Ldone
.Lone:
  movq (%rsi), %rax
  movq %rax, (%rdi)
  addq $8, %rsi
  addq $8, %rdi
  decq %rdx
  jne .Lone
.Ldone:
end;

procedure FillValues(Dst: PValue; N: NativeInt; V: TValue); assembler; nostackframe;
asm
  testq %rsi, %rsi
  jle .Ldone
.Lloop:
  movq %rdx, (%rdi)
  addq $8, %rdi
  decq %rsi
  jne .Lloop
.Ldone:
end;

{ SaveSuspension's case without handlers or open upvalues on frame GF (the newest) and a state array big enough
  (nothing allocates): the live registers into it, the yielded value into the consumer's register, the frame
  popped. False: SaveSuspension's (nothing changed). Inline in JitGenStepRest, its one caller: the step's own call
  and register saves cost as much as its body }
function JitGenSuspendFast(GF: PFrame; T: PFuncTemplate; Ins: QWord; Res: Integer): Boolean; inline;
var O: PObj; E: PValueArray; Live, ResumeCode, MR: Integer; R: PValue; V: TValue;
begin
  Result := False;
  if (HandlerTop > 0) and (Handlers[HandlerTop - 1].Frame = FrameTop - 1) then Exit;
  if (OpenCount > 0) and (PUpval(PtrOf(OpenUpvals[OpenCount - 1]))^.StackIndex >= GF^.Base) then Exit;
  O := ObjOf(GF^.NewTarget);
  E := PValueArray(PtrOf(O^.Aux2));
  MR := T^.MaxRegs;
  if Integer(E^.Cap) < MR + 4 then Exit;
  Live := Integer(Ins shr 40);
  ResumeCode := Integer((Ins shr 8) and $FFFF);
  if (Live <= 0) or (Live > MR) then Live := MR;
  if ResumeCode >= Live then Live := ResumeCode + 1;
  if Live > MR then Live := MR;
  R := @VStack[GF^.Base];
  V := R[(Ins shr 24) and $FFFF];
  E^.Len := MR + 4;
  CopyValues(@E^.Data[0], R, Live);
  E^.Data[MR] := MkInt(ResumeCode);
  E^.Data[MR + 1] := MkInt(Live);
  E^.Data[MR + 2] := MkInt(0);
  E^.Data[MR + 3] := MkInt(0);
  if (E^.Hdr.Flags and (cfOld or cfRemembered)) = cfOld then Remember(@E^.Hdr);
  O^.Pad := Res + 1;
  SetKindFlags(O, 1);
  Dec(FrameTop);
  VStack[GF^.RetIdx] := V;
  Result := True;
end;

{ SaveSuspension's case without open upvalues on frame GF (the newest) and a state array big enough (nothing
  allocates): a yield inside a try (a for-of's iterator record is one), whose handlers are saved as SaveSuspension
  saves them and taken off the handler stack, or a compiled yield*'s step (ResumeCode <= -2), with or without
  handlers. V, the value handed out, goes into the consumer's register. Apart from JitGenSuspendFast, which keeps
  its short path for a yield outside a try; False leaves the suspension to SaveSuspension (nothing changed) }
function JitGenSuspendHandlers(GF: PFrame; T: PFuncTemplate; ResumeCode, ResumePC, Live: Integer; V: TValue): Boolean;
  noinline;
var O: PObj; E: PValueArray; N, J, NP, MR: Integer; R: PValue;
begin
  Result := False;
  if (OpenCount > 0) and (PUpval(PtrOf(OpenUpvals[OpenCount - 1]))^.StackIndex >= GF^.Base) then Exit;
  MR := T^.MaxRegs;
  if (Live <= 0) or (Live > MR) then Live := MR;
  NP := 0;
  while (HandlerTop - 1 - NP >= 0) and (Handlers[HandlerTop - 1 - NP].Frame = FrameTop - 1) do
  begin
    if Handlers[HandlerTop - 1 - NP].ExcIdx - GF^.Base >= Live then Live := Handlers[HandlerTop - 1 - NP].ExcIdx - GF^.Base + 1;
    Inc(NP);
  end;
  O := ObjOf(GF^.NewTarget);
  E := PValueArray(PtrOf(O^.Aux2));
  N := MR + 4 + NP * 2;
  if Integer(E^.Cap) < N then Exit;
  if ResumeCode >= Live then Live := ResumeCode + 1
  else if (ResumeCode <= -2) and (-ResumeCode > Live) then Live := -ResumeCode;
  if Live > MR then Live := MR;
  R := @VStack[GF^.Base];
  E^.Len := N;
  CopyValues(@E^.Data[0], R, Live);
  E^.Data[MR] := MkInt(ResumeCode);
  E^.Data[MR + 1] := MkInt(Live);
  E^.Data[MR + 2] := MkInt(NP);
  for J := 0 to NP - 1 do
  begin
    E^.Data[MR + 3 + J * 2] := MkInt(Handlers[HandlerTop - NP + J].PC or (Handlers[HandlerTop - NP + J].Kind shl 28));
    E^.Data[MR + 4 + J * 2] := MkInt(Handlers[HandlerTop - NP + J].ExcIdx - GF^.Base);
  end;
  E^.Data[MR + 3 + NP * 2] := MkInt(0);
  if (E^.Hdr.Flags and (cfOld or cfRemembered)) = cfOld then Remember(@E^.Hdr);
  Dec(HandlerTop, NP);
  O^.Pad := ResumePC;
  SetKindFlags(O, 1);
  Dec(FrameTop);
  VStack[GF^.RetIdx] := V;
  Result := True;
end;

{ JitGenStep's resume of a suspension with handlers and no upvalues to reopen: its fast resume, then the handlers
  back on the handler stack for the new frame, as XGenInline puts them back. False leaves the resume to XGenInline }
function JitGenResumeHandlers(Fr: PFrame; A: Integer; Gen: TValue; T: PFuncTemplate; State: PValueArray): Boolean; noinline;
var G: PObj; GF: PFrame; R: PValue; MR, NH, NLive, Base, J: Integer;
begin
  MR := T^.MaxRegs;
  NH := IntOf(State^.Data[MR + 2]);
  if (NH <= 0) or (IntOf(State^.Data[MR + 3 + NH * 2]) <> 0) then Exit(False);
  G := ObjOf(Gen);
  Base := StackTop;
  NLive := IntOf(State^.Data[MR + 1]);
  R := @VStack[Base];
  CopyValues(R, @State^.Data[0], NLive);
  FillValues(@R[NLive], MR - NLive, VUndefined);
  GF := @Frames[FrameTop];
  GF^.Closure := G^.Aux1;
  GF^.NewTarget := Gen;
  GF^.Tpl := T;
  GF^.Base := Base;
  GF^.PC := G^.Pad;
  GF^.RetIdx := Fr^.Base + A;
  GF^.Argc := 0;
  GF^.Kind := 4;
  Inc(FrameTop);
  for J := 0 to NH - 1 do
  begin
    if HandlerTop >= Length(Handlers) then SetLength(Handlers, HandlerTop * 2 + 64);
    Handlers[HandlerTop].Frame := FrameTop - 1;
    Handlers[HandlerTop].PC := IntOf(State^.Data[MR + 3 + J * 2]) and $0FFFFFFF;
    Handlers[HandlerTop].Kind := IntOf(State^.Data[MR + 3 + J * 2]) shr 28;
    Handlers[HandlerTop].ExcIdx := Base + IntOf(State^.Data[MR + 4 + J * 2]);
    Inc(HandlerTop);
  end;
  J := IntOf(State^.Data[MR]);
  if J >= 0 then R[J] := VUndefined
  else if J <= -2 then
  begin
    R[-J - 2] := VUndefined;
    R[-J - 1] := MkInt(0);
  end;
  if StackTop < Base + MR then StackTop := Base + MR;   { (never below the caller's registers: a collection scans them) }
  SetKindFlags(G, 2);
  GenYielded := False;
  Result := True;
end;

{ a stepped generator suspended in a yield* gives the consumer its inner iterator's result object Res as it is: a
  for-of's step reads it (IterResultRead) for JitGenStep's 0, 1 or -1. A yield* (the consumer's instruction before
  its PC, which both consumers set) reads its done only: true, its value is the yield*'s own (GenStepRet, 1); false,
  3 with Res in R[A], for the consumer's own consumer }
function JitGenStepRaw(Fr: PFrame; A, B: Integer; Res: TValue): Integer; noinline;
var V: TValue; Ok, Done: Boolean;
begin
  if (Fr^.Tpl <> nil) and (Fr^.PC > 0) and (TOp(Fr^.Tpl^.Code[Fr^.PC - 1] and $FF) = opYieldStar) then
  begin
    PushRoot(Res);
    Ok := GetV(Res, AtomDone, V);
    Done := Ok and ToBool(V);
    if Done then Ok := GetV(RootAt(TempTop - 1), AtomValue, V);
    Res := RootAt(TempTop - 1);
    PopRoots(1);
    if Ok and not Done then
    begin
      VStack[Fr^.Base + A] := Res;
      Exit(3);
    end;
  end
  else
  begin
    Ok := IterResultRead(Res, V, Done);
    if Ok and not Done then
    begin
      VStack[Fr^.Base + A] := V;
      Exit(0);
    end;
  end;
  VStack[Fr^.Base + B] := VUndefined;
  GenStepRet := V;
  if Ok then Result := 1 else Result := -1;
end;

{ JitGenStepAfter's other cases: a suspension at an opYield the compiled body exited to, or the rest of the step
  in the interpreter }
function JitGenStepRest(Fr: PFrame; A, B: Integer; GF: PFrame; T: PFuncTemplate; Res, SavedTop: Integer): Integer;
  noinline;
var G: PObj; J: Integer; Ins: QWord; V, Gv, Gen: TValue; Ok: Boolean;
begin
  if Res >= 0 then
  begin
    Ins := T^.Code[Res];
    { a yield the code exits at is run here, not by the interpreter (a return is JitGenStepAfter's): charged here
      as the interpreter charges it; with no local unit left, the interpreter runs it (its charge takes a shared
      budget's next reserve, or aborts the run where it would have) }
    if (TOp(Ins and $FF) = opYield) and (InstrLeft > 0) then
    begin
      Dec(InstrLeft);
      { (the suspension allocates: the frame's PC past the yield, as every helper that can collect) }
      GF^.PC := Res + 1;
      if JitGenSuspendFast(GF, T, Ins, Res) or
         JitGenSuspendHandlers(GF, T, Integer((Ins shr 8) and $FFFF), Res + 1, Integer(Ins shr 40),
           VStack[GF^.Base + Integer((Ins shr 24) and $FFFF)]) then
      begin
        StackTop := SavedTop;
        Exit(0);
      end;
      { suspended, its value in the consumer's register }
      PushRoot(VStack[GF^.Base + Integer((Ins shr 24) and $FFFF)]);
      J := GF^.RetIdx;
      SaveSuspension(GF, T, @VStack[GF^.Base], Integer((Ins shr 8) and $FFFF), Res + 1, Integer(Ins shr 40));
      GenYielded := False;
      VStack[J] := RootAt(TempTop - 1);
      PopRoots(1);
      StackTop := SavedTop;
      Exit(0);
    end;
    GF^.PC := Res;
  end
  else if Res = -8 then
  begin
    { suspended by the code's own opYieldStar, its inner result in GenStepRet (JitYieldStarSuspendRaw) }
    StackTop := SavedTop;
    Exit(JitGenStepRaw(Fr, A, B, GenStepRet));
  end
  else InjectThrow := True;
  { the rest of the step as GeneratorResume's: a Kind 3 frame in a nested Execute }
  GF^.Kind := 3;
  GF^.RetIdx := GF^.Base;
  GenYielded := False;
  GenYieldRaw := False;
  { the generator as the frame holds it: the compiled body may have allocated, and a collection moves the object
    (it updates the frame's NewTarget, not this function's copy) }
  Gen := GF^.NewTarget;
  PushRoot(Gen);
  Ok := Execute(FrameTop - 1, V);
  Gv := RootAt(TempTop - 1);
  PopRoots(1);
  StackTop := SavedTop;
  G := ObjOf(Gv);
  if not Ok then
  begin
    SetKindFlags(G, 3);
    VStack[Fr^.Base + B] := VUndefined;   { an abrupt next() leaves the iterator done (7.4.8): it is not closed }
    if IsRetComp(Pending) then
    begin
      Pending := VUndefined;
      GenYieldRaw := False;
      GenStepRet := VUndefined;
      Exit(1);
    end;
    Exit(-1);
  end;
  if not GenYielded then
  begin
    SetKindFlags(G, 3);
    VStack[Fr^.Base + B] := VUndefined;
    GenStepRet := V;
    Exit(1);
  end;
  GenYielded := False;
  if GenYieldRaw then
  begin
    GenYieldRaw := False;
    Exit(JitGenStepRaw(Fr, A, B, V));
  end;
  VStack[Fr^.Base + A] := V;
  Result := 0;
end;

{ JitGenStep's step once the compiled body returned Res other than its own suspension's: its completion (an opRet
  or opRetUndef it exited to) here, in a frame small enough that a generator's end costs little; anything else
  JitGenStepRest's }
function JitGenStepAfter(Fr: PFrame; A, B: Integer; GF: PFrame; T: PFuncTemplate; Res, SavedTop: Integer): Integer;
  noinline;
var Ins: QWord;
begin
  if Res >= 0 then
  begin
    Ins := T^.Code[Res];
    { (charged here as JitGenStepRest charges it; with no local unit left, the interpreter runs it) }
    if ((TOp(Ins and $FF) = opRet) or (TOp(Ins and $FF) = opRetUndef)) and (InstrLeft > 0) then
    begin
      Dec(InstrLeft);
      { completed: done, the consumer's loop ends (XGenInlineReturn leaves its iterator done) }
      if TOp(Ins and $FF) = opRet then GenStepRet := VStack[GF^.Base + Integer((Ins shr 8) and $FFFF)]
      else GenStepRet := VUndefined;
      GF^.PC := Res + 1;
      XGenInlineReturn(GF);
      StackTop := SavedTop;
      Exit(1);
    end;
  end;
  Result := JitGenStepRest(Fr, A, B, GF, T, Res, SavedTop);
end;

{ a compiled yield*'s suspension (JitYieldStar) of the frame Fr JitGenStep runs, its inner generator's value in
  R[B + 2]: as the interpreter's opYieldStar suspends a for-of's generator, resumed at this opYieldStar (PC) with
  the received value into R[B + 2] and the mode into R[B + 3]; the value in the consumer's register.
  JitGenSuspendHandlers' short path first }
procedure JitYieldStarSuspend(Fr: PFrame; PC, B: Integer); noinline;
var T: PFuncTemplate; J: Integer; V: TValue;
begin
  T := Fr^.Tpl;
  if JitGenSuspendHandlers(Fr, T, -(B + 2) - 2, PC, Integer(T^.Code[PC] shr 40), VStack[Fr^.Base + B + 2]) then
  begin
    GenYielded := False;
    Exit;
  end;
  J := Fr^.RetIdx;
  V := VStack[Fr^.Base + B + 2];
  SuspendKeep(Fr, T, @VStack[Fr^.Base], -(B + 2) - 2, PC, Integer(T^.Code[PC] shr 40), V);
  GenYielded := False;
  VStack[J] := V;
end;

{ JitYieldStarSuspend for an inner result object in R[B + 2] (JitGenStepRaw's 3): kept in GenStepRet for the
  consumer's own JitGenStepRaw, which runs next }
procedure JitYieldStarSuspendRaw(Fr: PFrame; PC, B: Integer); noinline;
var T: PFuncTemplate; V: TValue;
begin
  T := Fr^.Tpl;
  V := VStack[Fr^.Base + B + 2];
  SuspendKeep(Fr, T, @VStack[Fr^.Base], -(B + 2) - 2, PC, Integer(T^.Code[PC] shr 40), V);
  GenYielded := False;
  GenStepRet := V;
end;

{ a compiled consumer's step of generator Gen (opIterNext's, JH_IterNext's), its value into R[A] of frame Fr: 0
  stepped, 1 done (R[B] the done record), -1 a throw, 2 not stepped (the caller's slow path), 3 a yield*'s step
  whose inner result goes on as it is (JitGenStepRaw). JitGenStepStub is its common case in machine code }
function JitGenStep(Fr: PFrame; A, B: Integer; Gen: TValue): Integer;
var G: PObj; T: PFuncTemplate; GF: PFrame; Res, SavedTop, J, Base, NLive, MR: Integer; State: PValueArray;
  R: PValue;
begin
  G := ObjOf(Gen);
  T := PFuncTemplate(ObjOf(G^.Aux1)^.Native);
  if T^.JitState <> 1 then
  begin
    if T^.JitState = 0 then
    begin
      Inc(T^.JitCount);
      if T^.JitCount >= JitHot then JitCompile(T);
    end;
    if T^.JitState <> 1 then Exit(2);
  end;
  MR := T^.MaxRegs;
  SavedTop := StackTop;
  if (PPtrUInt(T^.JitTable)[G^.Pad] = 0) or JitTooDeep or
     (SavedTop + MR + 4 >= STACK_MAX) or FramesFull then Exit(2);
  State := PValueArray(PtrOf(G^.Aux2));
  if (IntOf(State^.Data[MR + 2]) = 0) and (IntOf(State^.Data[MR + 3]) = 0) then
  begin
    { XGenInline's resume without handlers or upvalues to restore, its copies as loops }
    Base := SavedTop;
    NLive := IntOf(State^.Data[MR + 1]);
    R := @VStack[Base];
    CopyValues(R, @State^.Data[0], NLive);
    if NLive < MR then FillValues(@R[NLive], MR - NLive, VUndefined);
    GF := @Frames[FrameTop];
    GF^.Closure := G^.Aux1;
    GF^.NewTarget := Gen;
    GF^.Tpl := T;
    GF^.Base := Base;
    GF^.PC := G^.Pad;
    GF^.RetIdx := Fr^.Base + A;
    GF^.Argc := 0;
    GF^.Kind := 4;
    Inc(FrameTop);
    J := IntOf(State^.Data[MR]);
    if J >= 0 then R[J] := VUndefined
    else if J <= -2 then
    begin
      { a yield*'s step: next() with undefined, as XGenInline's }
      R[-J - 2] := VUndefined;
      R[-J - 1] := MkInt(0);
    end;
    StackTop := Base + MR;   { (Base is the old top: never below the caller's registers, which a collection scans) }
    SetKindFlags(G, 2);
    GenYielded := False;
  end
  else if JitGenResumeHandlers(Fr, A, Gen, T, State) then GF := @Frames[FrameTop - 1]
  else
  begin
    if not XGenInline(Gen, Fr^.Base + A) then Exit(-1);
    GF := @Frames[FrameTop - 1];
  end;
  Inc(JitDepth);
  Res := TJitFn(T^.Jit)(@VStack[GF^.Base], Pointer(PPtrUInt(T^.JitTable)[GF^.PC]), GF, 2);
  Dec(JitDepth);
  if Res = -5 then
  begin
    { suspended by the code's own opYield (JitYieldFast): JitGenSuspendFast's work done }
    StackTop := SavedTop;
    Exit(0);
  end;
  Result := JitGenStepAfter(Fr, A, B, GF, T, Res, SavedTop);
end;

{ opIterNext's slow path (Execute's, a suspended generator resumed through GeneratorResume): 1 done (the jump),
  0 the value in R[A], -1 a throw pending }
function JH_IterNext(Fr: PFrame; I: QWord): Integer;
var A, B, CI: Integer; VA, VB, V: TValue; O: PObj; Done: Boolean;
begin
  A := (I shr 8) and $FFFF;
  B := (I shr 24) and $FFFF;
  VB := VStack[Fr^.Base + B];
  { a done iterator record: no next() call, the value stays as it is }
  if not IsObject(VB) then Exit(1);
  O := ObjOf(VB);
  if (O^.OKind = okIterator) and (O^.OFlags = 0) and (VStack[Fr^.Base + B + 1] = ArrayIterNextFnOf) then
  begin
    VA := O^.Aux1;
    if VA = VUndefined then
    begin
      VStack[Fr^.Base + B] := VUndefined;
      Exit(1);
    end;
    CI := IntOf(O^.Aux2);
    if (ObjOf(VA)^.Elements <> nil) and ((ObjOf(VA)^.OFlags and 64) = 0) and
       (ObjOf(VA)^.OKind in [okArray, okArguments]) and (CI >= Integer(ObjOf(VA)^.Elements^.Len)) then
    begin
      O^.Aux1 := VUndefined;
      VStack[Fr^.Base + B] := VUndefined;
      Exit(1);
    end;
  end;
  if (O^.OKind = okGenerator) and (O^.OFlags <= 1) and (VStack[Fr^.Base + B + 1] = GenNextFn) and
     not MultiRealm then
  begin
    Result := JitGenStep(Fr, A, B, VB);
    if Result <> 2 then Exit;
  end;
  if not IteratorStepRec(VB, VStack[Fr^.Base + B + 1], V, Done) then
  begin
    VStack[Fr^.Base + B] := VUndefined;   { an abrupt next() leaves the iterator done (7.4.8): it is not closed }
    Exit(-1);
  end;
  if Done then
  begin
    VStack[Fr^.Base + B] := VUndefined;
    Exit(1);
  end;
  VStack[Fr^.Base + A] := V;
  Result := 0;
end;

{ opIterNext at PC followed by the destructuring of its value into two registers (opJNotArrIdx A 2; R[t] := 0;
  R[k] := R[A][R[t]]; R[t] := 1; R[v] := R[A][R[t]]), the registers distinct, and neither R[A] nor R[t] read from
  PC + 6 on (T's liveness, its handlers' and captures' reads included): JH_IterNextPair may step it, leaving R[A]
  as it was }
function JitPairPattern(T: PFuncTemplate; PC: Integer): Boolean;
var J: QWord; A, B, TR, KR, VR, X, Y: Integer; Regs: array[0..5] of Integer;
begin
  Result := False;
  if (PC + 6 >= T^.CodeLen) or (T^.MaxRegs > 64) then Exit;
  A := InsA(T^.Code[PC]);
  B := InsB(T^.Code[PC]);
  J := T^.Code[PC + 1];
  if (InsOp(J) <> opJNotArrIdx) or (InsA(J) <> A) or (InsB(J) <> 2) then Exit;
  J := T^.Code[PC + 2];
  if (InsOp(J) <> opLoadI) or (InsC(J) <> 0) then Exit;
  TR := InsA(J);
  J := T^.Code[PC + 3];
  if (InsOp(J) <> opGetElem) or (InsB(J) <> A) or (InsC(J) <> TR) then Exit;
  KR := InsA(J);
  J := T^.Code[PC + 4];
  if (InsOp(J) <> opLoadI) or (InsA(J) <> TR) or (InsC(J) <> 1) then Exit;
  J := T^.Code[PC + 5];
  if (InsOp(J) <> opGetElem) or (InsB(J) <> A) or (InsC(J) <> TR) then Exit;
  VR := InsA(J);
  Regs[0] := A; Regs[1] := B; Regs[2] := B + 1; Regs[3] := TR; Regs[4] := KR; Regs[5] := VR;
  for X := 0 to 5 do
  begin
    if Regs[X] >= T^.MaxRegs then Exit;
    for Y := X + 1 to 5 do
      if Regs[X] = Regs[Y] then Exit;
  end;
  Result := (JitTplLive(T, PC + 6) and ((QWord(1) shl A) or (QWord(1) shl TR))) = 0;
end;

{ JitPairPattern's opIterNext (Fr^.PC its PC + 1, EmitJumpHelper's): a Map's entries iterator with the intrinsic
  next steps (done as JH_IterNext's, the destructuring's intrinsics not asked); while destructuring a fresh pair
  would read its two elements (ArrDestrOk's intrinsics in place) the entry goes into the destructuring's registers
  without making the pair: 3, on at the opIterNext's PC + 6 (R[t] 1, as the destructuring leaves it); else the
  pair the intrinsic step makes, in R[A] for the destructuring (0, as JH_IterNext's); anything else JH_IterNext's }
function JH_IterNextPair(Fr: PFrame; I: QWord): Integer;
var B, J, PC: Integer; R: PValue; O, P: PObj; E: PValueArray;
begin
  B := (I shr 24) and $FFFF;
  R := @VStack[Fr^.Base];
  { (a counted run's step is the generic one: the destructuring's instructions run and are charged one by one) }
  if InstrCounted or not IsObject(R[B]) then Exit(JH_IterNext(Fr, I));
  O := ObjOf(R[B]);
  if (O^.OKind <> okIterator) or (KindFlags(O) <> 7) or (R[B + 1] <> MapIterNextFn) then Exit(JH_IterNext(Fr, I));
  if (O^.Aux1 = VUndefined) or not MapIterAdvance(O, E, J) then
  begin
    R[B] := VUndefined;
    Exit(1);
  end;
  if not ArrDestrIntact then
  begin
    { (IteratorStepImpl's pair: the list read again after the allocation, which may move it) }
    P := NewArray(2, 2);
    O := ObjOf(VStack[Fr^.Base + B]);
    E := PValueArray(PtrOf(O^.Aux2));
    P^.Elements^.Data[0] := E^.Data[J];
    P^.Elements^.Data[1] := E^.Data[J + 1];
    VStack[Fr^.Base + Integer((I shr 8) and $FFFF)] := MkPtr(P);
    Exit(0);
  end;
  PC := Fr^.PC;
  R[InsA(Fr^.Tpl^.Code[PC + 1])] := MkInt(1);
  R[InsA(Fr^.Tpl^.Code[PC + 2])] := E^.Data[J];
  R[InsA(Fr^.Tpl^.Code[PC + 4])] := E^.Data[J + 1];
  Result := 3;
end;

{ the call of the jump helper JitSlow (JH_JumpCmp, JH_IterNext) for instruction PC: jumps to Target, falls
  through, or returns -1; with Pair >= 0 (JH_IterNextPair's), 3 jumps to Pair }
procedure EmitJumpHelper(PC: Integer; I: QWord; Target: Integer; Pair: Integer = -1);
var L: Integer;
begin
  JRex(False, 0, 0, jR12); JB($C7); JMem(0, jR12, PtrInt(@PFrame(nil)^.PC)); JD(Cardinal(PC + 1));
  MovRR(jDI, jR12);
  MovRI(jSI, I);
  CallAbs(JitSlow);
  if Pair >= 0 then
  begin
    AluRI(7, jAX, 3, False);
    JccPC(ccE, Pair);
  end;
  AluRR($85, jAX, jAX, False);
  JccThrow(ccS);
  JccPC(ccNE, Target);
end;

function JitICGetHit(O: PObj; IC: PPropIC; Dst: PValue): Boolean;
begin
  Result := ICGetHit(O, IC, Dst);
end;

threadvar { thread-scratch: the compiler's, for the template it compiles }
  JitInfo: POptInfo;   { the template being compiled's optimizing tier state (nil: none) }

{ the optimizing tier's counter (a function entry, a loop's back edge to PC): when it runs out, the exit to PC, where
  XJitRun optimizes the region }
procedure JitCountDown(PC: Integer);
begin
  MovRI(jAX, QWord(PtrUInt(@JitInfo^.Count)));
  JB($FF); JB($08);                                { dec dword [rax] }
  JB($0F); JB($84); AddFix(-1 - PC);               { jz: the exit at PC }
end;

{ a back edge's count-down to loop header H: run out, an optimized region at H (the template's optimized table's
  entry differs from H's own code) goes on there with the count started again, else the exit at H }
procedure JitCountDownLoop(H: Integer);
var L1, L2, L3, L4: Integer;
begin
  MovRI(jAX, QWord(PtrUInt(@JitInfo^.Count)));
  JB($FF); JB($08);                                { dec dword [rax] }
  L1 := JccFwd(ccNE);
  MovRI(jCX, QWord(PtrUInt(@JitInfo^.Table)));
  MovRM(jCX, jCX, 0);
  AluRR($85, jCX, jCX, True);
  L2 := JccFwd(ccE);
  { (a region that deopted past the bound: the exit, where OptMaybe drops it) }
  MovRI(jDX, QWord(PtrUInt(@JitInfo^.Deopts)));
  JB($81); JB($3A); JD(OPT_MAX_DEOPTS);            { cmp dword [rdx], OPT_MAX_DEOPTS }
  L3 := JccFwd(ccG);
  MovRM(jCX, jCX, H * 8);
  JB($48); JB($8D); JB($15); AddFix(H);            { lea rdx, [rip + H's code] }
  AluRR($39, jCX, jDX, True);
  L4 := JccFwd(ccE);
  Mov32MI(jAX, 0, OPT_HOT);
  JB($FF); JB($E1);                                { jmp rcx }
  PatchHere(L2); PatchHere(L3); PatchHere(L4);
  JB($E9); AddFix(-1 - H);                         { the exit at H }
  PatchHere(L1);
end;

{ a cold block of Kind (JitDefer) for instruction PC (I), entered by the forward jump At; its helper is JitSlow }
procedure DeferCold(Kind, PC: Integer; I: QWord; A, V: Integer; const At: array of Integer);
var K: Integer;
begin
  if JitDeferCount >= Length(JitDefer) then SetLength(JitDefer, JitDeferCount * 2 + 64);
  JitDefer[JitDeferCount].PC := PC;
  JitDefer[JitDeferCount].I := I;
  JitDefer[JitDeferCount].H := JitSlow;
  JitDefer[JitDeferCount].Jump := -1;
  JitDefer[JitDeferCount].First := JitDeferJumpCount;
  JitDefer[JitDeferCount].Count := Length(At);
  JitDefer[JitDeferCount].Kind := Kind;
  JitDefer[JitDeferCount].A := A;
  JitDefer[JitDeferCount].V := V;
  Inc(JitDeferCount);
  if JitDeferJumpCount + Length(At) > Length(JitDeferJumps) then
    SetLength(JitDeferJumps, (JitDeferJumpCount + Length(At)) * 2 + 256);
  for K := 0 to High(At) do JitDeferJumps[JitDeferJumpCount + K] := At[K];
  Inc(JitDeferJumpCount, Length(At));
end;

{ the forward jump At (its rel32 already emitted) to PC's code }
procedure JmpFixTo(At, PC: Integer);
begin
  if JitFixCount >= Length(JitFixes) then SetLength(JitFixes, JitFixCount * 2 + 256);
  JitFixes[JitFixCount].At := At;
  JitFixes[JitFixCount].Target := PC;
  JitFixes[JitFixCount].Refund := FixRefund(PC);
  Inc(JitFixCount);
end;

{ the code of instruction PC (I), or its exit when the JIT does not take it }
procedure JitInstr(T: PFuncTemplate; PC: Integer; I: QWord); forward;

threadvar { thread-scratch: the compiler's, for the template it compiles }
  JitStarFail: array[0..3] of Integer;   { JitSuspendCode's failed checks for yield* (Star), patched by its caller }
  JitStarFailCount: Integer;

{ opYield in a frame JitGenStep runs (ebp bit 1): JitGenSuspendFast's suspension in the code, its live
  registers copied unrolled (their count is the instruction's), the frame's handlers saved as
  JitGenSuspendHandlers saves them, then -5 to JitGenStep. Anything those leave to SaveSuspension (an open upvalue
  in the frame, a state array too small, one old and not remembered) exits to the instruction as before, and
  nothing has changed by then. JitSuspendCode emits that suspension for the frame at PC, with Live, ResumeCode
  and VR as SaveSuspension takes them, resumed at ResumePC (JitYieldFast is its opYield). Star: a yield*'s, emitted after its inner generator stepped, so a failed check cannot
  go back to the instruction: it jumps to JitStarFail's jumps (the caller's JitYieldStarSuspend), every register
  below Live is kept, and GenYielded is cleared as JitYieldStarSuspend clears it. False: nothing emitted (too many
  registers to copy unrolled) }
function JitSuspendCode(T: PFuncTemplate; PC, Live, ResumeCode, VR, ResumePC: Integer; Star: Boolean): Boolean;
var MR, LiveH, K, L1, L2, L3: Integer; Mask: QWord; UndefIn: Boolean;

  procedure Fail(CC: Integer);
  begin
    if Star then
    begin
      JitStarFail[JitStarFailCount] := JccFwd(CC);
      Inc(JitStarFailCount);
    end
    else JccExit(CC, PC);
  end;

begin
  MR := T^.MaxRegs;
  JitStarFailCount := 0;
  if (Live <= 0) or (Live > MR) then Live := MR;
  if ResumeCode >= Live then Live := ResumeCode + 1
  else if (ResumeCode <= -2) and (-ResumeCode > Live) then Live := -ResumeCode;
  if Live > MR then Live := MR;
  { past the live registers, the registers the template's handlers name (their ExcIdx), as SaveSuspension keeps
    them: a resumption that copies only the live ones (JitGenResumeHandlers) leaves the rest undefined }
  LiveH := Live;
  if not T^.NoHandlers then
    for K := 0 to T^.CodeLen - 1 do
      if (InsOp(T^.Code[K]) = opTry) and (Integer((T^.Code[K] shr 8) and $FFFF) >= LiveH) then
        LiveH := Integer((T^.Code[K] shr 8) and $FFFF) + 1;
  if LiveH > MR then LiveH := MR;
  if (LiveH > 32) or (VR >= MR) then Exit(False);
  if not Star then
  begin
    JB($F7); JB($C5); JD(2);                                 { test ebp, 2 }
    JccExit(ccE, PC);
  end;
  { the frame's own handlers (the newest ones whose Frame is FrameTop - 1), which the suspension saves: r11 their
    count NP, r8 the first one's index (HandlerTop - NP), r9 Handlers. None in a template without opTry }
  if not T^.NoHandlers then
  begin
    Mov32RVar(jR8, JitVarHandlerTop);
    MovRVar(jR9, JitVarHandlers);
    Mov32RVar(jR10, JitVarFrameTop);
    AluRI(5, jR10, 1, False);
    AluRR($31, jR11, jR11, False);
    L1 := JitLen;
    AluRR($85, jR8, jR8, False);
    L2 := JccFwd(ccLE);
    MovRR(jAX, jR8);
    ShiftRI(4, jAX, 4, True);                                   { shl rax, 4: SizeOf(THandler) }
    AluRR($01, jAX, jR9, True);
    Mov32RM(jDX, jAX, -SizeOf(THandler));                       { its Frame (the first field) }
    AluRR($39, jDX, jR10, False);
    L3 := JccFwd(ccNE);
    AluRI(5, jR8, 1, False);
    AluRI(0, jR11, 1, False);
    JB($E9); JD(Cardinal(L1 - (JitLen + 4)));                  { jmp the next one }
    PatchHere(L2); PatchHere(L3);
  end;
  { an open upvalue in the frame (the newest has the highest stack index): none in a template that cannot capture
    its registers }
  if not T^.NoCaptures then
  begin
    Mov32RVar(jAX, JitVarOpenCount);
    AluRR($85, jAX, jAX, False);
    L1 := JccFwd(ccLE);
    MovRVar(jCX, JitVarOpenUpvals);
    ShiftRI(4, jAX, 3, True);                                   { shl rax, 3 }
    AluRR($01, jCX, jAX, True);
    MovRM(jDX, jCX, -8);
    AluRR($31, jDX, jR13, True);
    MovRM(jDX, jDX, PtrInt(@PUpval(nil)^.StackIndex));
    MovsxdRM(jAX, jR12, PtrInt(@PFrame(nil)^.Base));
    AluRR($39, jDX, jAX, True);
    Fail(ccGE);
    PatchHere(L1);
  end;
  { the generator (rax) and its state array (rcx): room for the registers and the four trailing words, and no
    write barrier owed (an old array not yet remembered goes the slow way, which remembers it) }
  MovRM(jAX, jR12, PtrInt(@PFrame(nil)^.NewTarget));
  AluRR($31, jAX, jR13, True);
  MovRM(jCX, jAX, PtrInt(@PObj(nil)^.Aux2));
  AluRR($31, jCX, jR13, True);
  { (its length: MR + 4, and two words for each handler) }
  if T^.NoHandlers then MovRI(jDX, MR + 4)
  else
  begin
    LeaRM(jDX, jR11, 0);
    AluRR($01, jDX, jDX, False);
    AluRI(0, jDX, MR + 4, False);
  end;
  Cmp32RM(jDX, jCX, PtrInt(@PValueArray(nil)^.Cap));
  Fail(ccA);
  MovzxBRM(jSI, jCX, PtrInt(@PValueArray(nil)^.Hdr.Flags));
  AluRI(4, jSI, cfOld or cfRemembered, False);
  AluRI(7, jSI, cfOld, False);
  Fail(ccE);
  { the suspension: nothing exits from here on }
  Mov32MR(jCX, PtrInt(@PValueArray(nil)^.Len), jDX);
  { of the first Live registers, those read after the resumption (JitYieldLive); the others undefined, so the
    suspended generator keeps nothing alive that no code reads (an earlier suspension's value, as XGenInline's
    clearing intends); then the handlers' registers past them }
  if Star then Mask := not QWord(0) else Mask := JitYieldLive(T, PC);
  UndefIn := False;
  for K := 0 to LiveH - 1 do
    if (K >= Live) or (((Mask shr K) and 1) <> 0) then
    begin
      MovRM(jDX, jBX, K * 8);
      MovMR(jCX, PtrInt(@PValueArray(nil)^.Data) + K * 8, jDX);
    end
    else
    begin
      if not UndefIn then begin MovRI(jSI, VUndefined); UndefIn := True; end;
      MovMR(jCX, PtrInt(@PValueArray(nil)^.Data) + K * 8, jSI);
    end;
  MovRI(jDX, MkInt(ResumeCode));
  MovMR(jCX, PtrInt(@PValueArray(nil)^.Data) + MR * 8, jDX);
  MovRI(jDX, MkInt(LiveH));
  MovMR(jCX, PtrInt(@PValueArray(nil)^.Data) + (MR + 1) * 8, jDX);
  if T^.NoHandlers then
  begin
    MovRI(jDX, MkInt(0));
    MovMR(jCX, PtrInt(@PValueArray(nil)^.Data) + (MR + 2) * 8, jDX);
    MovMR(jCX, PtrInt(@PValueArray(nil)^.Data) + (MR + 3) * 8, jDX);
  end
  else
  begin
    { NP, then each handler as SaveSuspension saves it (its PC | Kind shl 28, its ExcIdx - Base), then no
      upvalues; the handlers off the handler stack }
    MovRI(jDX, TAG_INT);
    AluRR($09, jDX, jR11, True);
    MovMR(jCX, PtrInt(@PValueArray(nil)^.Data) + (MR + 2) * 8, jDX);
    MovRR(jSI, jR8);
    ShiftRI(4, jSI, 4, True);
    AluRR($01, jSI, jR9, True);                                  { rsi: Handlers[HandlerTop - NP] }
    LeaRM(jDI, jCX, PtrInt(@PValueArray(nil)^.Data) + (MR + 3) * 8);
    MovRR(jR10, jR11);
    AluRR($85, jR10, jR10, True);
    L1 := JccFwd(ccLE);
    L2 := JitLen;
    Mov32RM(jDX, jSI, PtrInt(@THandler(nil^).PC));
    Mov32RM(jR9, jSI, PtrInt(@THandler(nil^).Kind));
    ShiftRI(4, jR9, 28, False);
    AluRR($09, jDX, jR9, False);
    MovRI(jR9, TAG_INT);
    AluRR($09, jDX, jR9, True);
    MovMR(jDI, 0, jDX);
    Mov32RM(jDX, jSI, PtrInt(@THandler(nil^).ExcIdx));
    Mov32RM(jR9, jR12, PtrInt(@PFrame(nil)^.Base));
    AluRR($29, jDX, jR9, False);
    MovRI(jR9, TAG_INT);
    AluRR($09, jDX, jR9, True);
    MovMR(jDI, 8, jDX);
    AluRI(0, jSI, SizeOf(THandler), True);
    AluRI(0, jDI, 16, True);
    AluRI(5, jR10, 1, True);
    JB($0F); JB($8F); JD(Cardinal(L2 - (JitLen + 4)));         { jg the next handler }
    PatchHere(L1);
    MovRI(jDX, MkInt(0));
    MovMR(jDI, 0, jDX);
    Mov32RVar(jDX, JitVarHandlerTop);
    AluRR($29, jDX, jR11, False);
    Mov32VarR(JitVarHandlerTop, jDX);
  end;
  Mov32MI(jAX, PtrInt(@PObj(nil)^.Pad), ResumePC);
  MovzxBRM(jDX, jAX, PtrInt(@PObj(nil)^.OFlags));
  AluRI(4, jDX, ofObjectBits, False);
  AluRI(1, jDX, 1, False);
  JB($88); JMem(jDX, jAX, PtrInt(@PObj(nil)^.OFlags));    { mov [rax + OFlags], dl }
  Mov32RVar(jDX, JitVarFrameTop);
  AluRI(5, jDX, 1, False);
  Mov32VarR(JitVarFrameTop, jDX);
  MovRM(jSI, jBX, VR * 8);
  MovsxdRM(jDX, jR12, PtrInt(@PFrame(nil)^.RetIdx));
  MovRVar(jAX, JitVarVStack);
  MovMRIdx(jAX, jDX, 0, jSI);
  if Star then
  begin
    MovVar8I(JitVarGenYielded, 0);
  end;
  MovRI(jAX, $FFFFFFFB);                                      { -5: suspended }
  JmpEpilogue;
  Result := True;
end;

procedure JitYieldFast(T: PFuncTemplate; PC: Integer; I: QWord);
begin
  if not JitSuspendCode(T, PC, Integer(I shr 40), Integer((I shr 8) and $FFFF), Integer((I shr 24) and $FFFF), PC + 1,
    False) then JmpExit(PC);
end;

{ a step of yield* (opYieldStar) in a frame JitGenStep runs (ebp bit 1), its common case: next() with undefined on
  a suspended generator whose next is the intrinsic one, in one realm. The inner generator stepped as a compiled
  for-of steps it (JitGenStepStub), its value into R[B + 2]: done, R[A] its return value (GenStepRet) and on; a
  value, the frame suspended at this instruction as the interpreter's opYieldStar suspends a for-of's generator
  (JitYieldStarSuspend), and -5 to JitGenStep; an inner result object to go on as it is (3), the same with -8
  (JitYieldStarSuspendRaw). Not stepped (2): the instruction's exit, nothing changed; a throw: the throw exit }
procedure JitYieldStar(T: PFuncTemplate; PC: Integer; I: QWord);
var A, B, L1, LRaw, K: Integer;
begin
  A := (I shr 8) and $FFFF;
  B := (I shr 24) and $FFFF;
  if (B + 3 >= T^.MaxRegs) or (A >= T^.MaxRegs) then
  begin
    JmpExit(PC);
    JitTaken := False;
    Exit;
  end;
  JB($F7); JB($C5); JD(2);                                   { test ebp, 2 }
  JccExit(ccE, PC);
  MovRM(jAX, jBX, (B + 3) * 8);
  MovRI(jCX, MkInt(0));
  AluRR($39, jAX, jCX, True);
  JccExit(ccNE, PC);
  MovRM(jAX, jBX, (B + 2) * 8);
  MovRI(jCX, VUndefined);
  AluRR($39, jAX, jCX, True);
  JccExit(ccNE, PC);
  MovRM(jCX, jBX, (B + 1) * 8);
  MovRVar(jDX, JitVarGenNext);
  AluRR($39, jCX, jDX, True);
  JccExit(ccNE, PC);
  MovRM(jAX, jBX, B * 8);
  TagOf(jDX, jAX);
  AluRI(7, jDX, TAG_PTR_HI, False);
  JccExit(ccNE, PC);
  AluRR($31, jAX, jR13, True);
  CmpBMI(jAX, 4, ckObject);
  JccExit(ccNE, PC);
  CmpBMI(jAX, PtrInt(@PObj(nil)^.OKind), okGenerator);
  JccExit(ccNE, PC);
  MovzxBRM(jDX, jAX, PtrInt(@PObj(nil)^.OFlags));
  AluRI(7, jDX, 1, False);
  JccExit(ccA, PC);
  CmpVar8I(JitVarMultiRealm, 0);
  JccExit(ccNE, PC);
  JRex(False, 0, 0, jR12); JB($C7); JMem(0, jR12, PtrInt(@PFrame(nil)^.PC)); JD(Cardinal(PC + 1));
  MovRR(jDI, jR12);
  MovRI(jSI, Cardinal(B + 2));
  MovRI(jDX, Cardinal(B));
  MovRM(jCX, jBX, B * 8);
  if JitGenStepStub <> nil then CallAbs(JitGenStepStub) else CallAbs(@JitGenStep);
  AluRI(7, jAX, 2, False);
  JccExit(ccE, PC);
  LRaw := JccFwd(ccG);
  AluRR($85, jAX, jAX, False);
  JccThrow(ccS);
  L1 := JccFwd(ccNE);
  { the suspension in the code (JitSuspendCode), its failed checks and a template it cannot take to
    JitYieldStarSuspend }
  if JitSuspendCode(T, PC, Integer(I shr 40), -(B + 2) - 2, B + 2, PC, True) then
    for K := 0 to JitStarFailCount - 1 do PatchHere(JitStarFail[K]);
  MovRR(jDI, jR12);
  MovRI(jSI, Cardinal(PC));
  MovRI(jDX, Cardinal(B));
  CallAbs(@JitYieldStarSuspend);
  MovRI(jAX, $FFFFFFFB);                                      { -5: suspended }
  JmpEpilogue;
  PatchHere(LRaw);
  MovRR(jDI, jR12);
  MovRI(jSI, Cardinal(PC));
  MovRI(jDX, Cardinal(B));
  CallAbs(@JitYieldStarSuspendRaw);
  MovRI(jAX, $FFFFFFF8);                                      { -8: suspended, the inner result in GenStepRet }
  JmpEpilogue;
  PatchHere(L1);
  MovRVar(jAX, JitVarGenStepRet);
  MovMR(jBX, A * 8, jAX);
end;

procedure JitInstr0(T: PFuncTemplate; PC: Integer; I: QWord);
var Saved: Pointer; A, B, C: Integer; CU: Cardinal; Op: TOp; L1, L2, L3, L4, L5, L6, LS, LA: Integer; IC: PPropIC; CC: Integer;
  JmpFixFalse, JmpFixFalse2, JmpFixTrue, JmpFixTrue2: Integer;
  JNum1, JNum2, JUnd1, JUnd2, JObj1, JObj2, JBool1, JBool2, JStr, JFn: Integer;
  LF: array[0..5] of Integer; LT: array[0..3] of Integer; K: Integer;
  LMap, LMapC, LDn0, LDn1, LFound, LLoop, KR, VR, TR, NAft, LFast, LFull, LNoTpl, LJ, LCtr, StepAt, OnceAt: Integer; Once, InlOk, Quiet: Boolean;
  Ctr: PInteger;
begin
  Op := TOp(I and $FF);
  A := (I shr 8) and $FFFF;
  B := (I shr 24) and $FFFF;
  C := Integer(SarInt64(Int64(I), 40));
  CU := I shr 40;
  { a bytecode file's code (TFuncTemplate.Loaded): an instruction that trusts a register's kind runs in the
    interpreter, which checks it }
  if T^.Loaded and (Op in [opArrPush, opArrHole, opArrSpread, opCallV, opNewV, opSuperCallV, opObjSpread,
    opCopyDataProps, opDefProp, opDefPropC, opDefMethod, opDefMethodC, opDefGetter, opDefSetter, opDefGetterC,
    opDefSetterC, opDefFieldC, opSetProtoLit, opSetFnName, opSetHome, opClassSetup, opClassField,
    opSuperCallUp, opGetPriv, opSetPriv, opDefPrivField, opAddPriv, opPrivIn, opModGet, opModGetC, opModGetUC,
    opModGetU, opMakeModCell]) then
  begin
    JmpExit(PC);
    JitTaken := False;
    Exit;
  end;
  case Op of
    opNop: ;
    opMov:
      begin
        MovRM(jAX, jBX, B * 8);
        MovMR(jBX, A * 8, jAX);
      end;
    opLoadI: begin MovRI(jAX, TAG_INT or QWord(UInt32(C))); MovMR(jBX, A * 8, jAX); end;
    opLoadUndef: begin MovRI(jAX, VUndefined); MovMR(jBX, A * 8, jAX); end;
    opLoadNull: begin MovRI(jAX, VNull); MovMR(jBX, A * 8, jAX); end;
    opLoadTrue: begin MovRI(jAX, VTrue); MovMR(jBX, A * 8, jAX); end;
    opLoadFalse: begin MovRI(jAX, VFalse); MovMR(jBX, A * 8, jAX); end;
    opLoadHole: begin MovRI(jAX, VHole); MovMR(jBX, A * 8, jAX); end;
    opLoadK:
      begin
        MovRI(jCX, QWord(PtrUInt(@T^.Consts[CU])));
        MovRM(jAX, jCX, 0);
        MovMR(jBX, A * 8, jAX);
      end;
    opCheckHole:
      begin
        MovRM(jAX, jBX, A * 8);
        MovRI(jCX, VHole);
        AluRR($39, jAX, jCX, True);
        JccExit(ccE, PC);
      end;
    opGetUpv:
      begin
        { Fr^.Closure's upvalue array (Aux2), its cell, then the register it is open on or its value }
        EmitUpvalRead(InsUpv(I));
        MovMR(jBX, A * 8, jAX);
      end;
    opModGetC:
      begin
        { an import read through its cache register R[C shr 12]: the cache when it holds a value; else the read of
          slot C and $FFF of the table R[B], as opModGet's, of a binding that is not immutable (one that is goes to
          the interpreter, which fills the cache; its TDZ is the interpreter's ReferenceError) }
        MovRM(jAX, jBX, PtrInt(CU shr 12) * 8);
        MovRI(jCX, VHole);
        AluRR($39, jAX, jCX, True);
        L3 := JccFwd(ccNE);
        MovRM(jAX, jBX, B * 8);
        EmitModSlotRead(PtrInt(CU and $FFF), PC, True);
        PatchHere(L3);
        MovMR(jBX, A * 8, jAX);
      end;
    opModGetUC:
      begin
        { opModGetC in a nested function: the cache is upvalue B, the table upvalue C shr 12 }
        EmitUpvalRead(B);
        MovRI(jCX, VHole);
        AluRR($39, jAX, jCX, True);
        L3 := JccFwd(ccNE);
        EmitUpvalRead(PtrInt(CU shr 12));
        EmitModSlotRead(PtrInt(CU and $FFF), PC, True);
        PatchHere(L3);
        MovMR(jBX, A * 8, jAX);
      end;
    opModGetU:
      begin
        { opModGet of the table upvalue B }
        EmitUpvalRead(B);
        EmitModSlotRead(PtrInt(CU), PC, False);
        MovMR(jBX, A * 8, jAX);
      end;
    opModGet:
      begin
        { an import binding: the cell table R[B] (the compiler's; a bytecode file's code exits above), its slots
          (Aux1, a value array), its slot C, then the register the cell is open on or its value; no cell yet, or
          the hole (its TDZ), is the interpreter's ReferenceError }
        MovRM(jAX, jBX, B * 8);
        EmitModSlotRead(PtrInt(CU), PC, False);
        MovMR(jBX, A * 8, jAX);
      end;
    opSetUpv:
      begin
        { Fr^.Closure's cell: R[A] into the register it is open on, or into its value (the write barrier) }
        MovRM(jAX, jR12, PtrInt(@PFrame(nil)^.Closure));
        MovRI(jDX, PTR_MASK);
        AluRR($21, jAX, jDX, True);
        MovRM(jAX, jAX, PtrInt(@PObj(nil)^.Aux2));
        AluRR($21, jAX, jDX, True);
        MovRM(jAX, jAX, PtrInt(@PValueArray(nil)^.Data) + InsUpv(I) * 8);
        AluRR($21, jAX, jDX, True);
        MovRM(jCX, jBX, A * 8);
        MovRM(jDX, jAX, PtrInt(@PUpval(nil)^.StackIndex));
        AluRR($85, jDX, jDX, True);
        L1 := JccFwd(ccS);
        MovRVar(jR8, JitVarVStack);
        MovMRIdx(jR8, jDX, 0, jCX);
        L2 := JmpFwd;
        PatchHere(L1);
        MovMR(jAX, PtrInt(@PUpval(nil)^.Value), jCX);
        Barrier(jAX, jCX);
        PatchHere(L2);
      end;
    opJmp:
      begin
        if (C < 0) and (JitInfo <> nil) then JitCountDownLoop(PC + 1 + C);
        { a generator's loop that suspends: its region exits at each suspension, so a back edge from an iteration
          that suspended nothing goes in through the header's entry (the region, when there is one) }
        if (C < 0) and (JitInfo <> nil) and T^.IsGenerator and (PC + 1 + C > 0) and
           (JitHeadEntry[PC + 1 + C] >= 0) and JitQuietBackEdge(T, PC + 1 + C, PC) then
        begin
          JB($E9); JD(Cardinal(JitHeadEntry[PC + 1 + C] - (JitLen + 4)));
        end
        else JmpPC(PC + 1 + C);
      end;
    opJT, opJF:
      begin
        { true, false, undefined, null and ints decided here; anything else is the interpreter's ToBool. An object
          and undefined or null mark the template's feedback (OPT_FB_TRUTHY_PTR, OPT_FB_TRUTHY_NULLISH) }
        MovRM(jAX, jBX, A * 8);
        MovRI(jCX, VTrue);
        AluRR($39, jAX, jCX, True);
        if Op = opJT then JccPC(ccE, PC + 1 + C) else L1 := JccFwd(ccE);
        MovRI(jCX, VFalse);
        AluRR($39, jAX, jCX, True);
        if Op = opJF then JccPC(ccE, PC + 1 + C) else L1 := JccFwd(ccE);
        MovRI(jCX, VUndefined);
        AluRR($39, jAX, jCX, True);
        L2 := JccFwd(ccE);
        MovRI(jCX, VNull);
        AluRR($39, jAX, jCX, True);
        L3 := JccFwd(ccE);
        TagOf(jDX, jAX);
        AluRI(7, jDX, TAG_INT_HI, False);
        L4 := JccFwd(ccE);
        { an object (not [[IsHTMLDDA]]) is true, a string by its length }
        AluRI(7, jDX, TAG_PTR_HI, False);
        L5 := JccFwd(ccNE);
        MovRR(jCX, jAX);
        AluRR($31, jCX, jR13, True);
        CmpBMI(jCX, 4, ckObject);
        L6 := JccFwd(ccNE);
        TestBMI(jCX, 5, cfEmulatesUndefined);
        LS := JccFwd(ccNE);
        MovRI(jCX, QWord(PtrUInt(OTplFb(T) + PC)));
        JB($80); JB($09); JB(OPT_FB_TRUTHY_PTR);   { or byte [rcx], OPT_FB_TRUTHY_PTR }
        if Op = opJT then JmpPC(PC + 1 + C) else LA := JmpFwd;
        PatchHere(L6);
        CmpBMI(jCX, 4, ckString);
        L6 := JccFwd(ccNE);
        Mov32RM(jDX, jCX, PtrInt(@PStr(nil)^.Len));
        AluRR($85, jDX, jDX, False);
        if Op = opJT then JccPC(ccNE, PC + 1 + C) else JccPC(ccE, PC + 1 + C);
        CC := JmpFwd;
        { anything else: ToBool (it calls nothing) }
        PatchHere(L5); PatchHere(L6); PatchHere(LS);
        MovRR(jDI, jAX);
        CallAbs(@JH_ToBool);
        JB($84); JB($C0);                        { test al, al }
        if Op = opJT then JccPC(ccNE, PC + 1 + C) else JccPC(ccE, PC + 1 + C);
        L5 := JmpFwd;
        PatchHere(L4);
        AluRR($85, jAX, jAX, False);
        if Op = opJT then JccPC(ccNE, PC + 1 + C) else JccPC(ccE, PC + 1 + C);
        L4 := JmpFwd;
        { undefined and null: marked, then falsy }
        PatchHere(L2); PatchHere(L3);
        MovRI(jCX, QWord(PtrUInt(OTplFb(T) + PC)));
        JB($80); JB($09); JB(OPT_FB_TRUTHY_NULLISH);   { or byte [rcx], OPT_FB_TRUTHY_NULLISH }
        if Op = opJF then JmpPC(PC + 1 + C);
        PatchHere(L4);
        PatchHere(CC);
        PatchHere(L5);
        if Op = opJF then PatchHere(LA);
        { JT: the falsy values fall through here; JF: true does }
        PatchHere(L1);
      end;
    opAddI, opSubI, opIncI:
      begin
        MovRM(jAX, jBX, B * 8);
        L1 := IfNotInt(jAX);
        AluRI(0, jAX, C, False);
        JccExit(ccO, PC);
        StoreInt(A);
        L2 := JmpFwd;
        PatchHere(L1);
        MovRI(jR8, DOUBLE_LIMIT);
        AluRR($39, jAX, jR8, True);
        JccExit(ccAE, PC);
        MarkDouble(T, PC);
        MovqXR(0, jAX);
        MovRI(jCX, QWord(UInt32(C)));
        Cvt32ToX(1, jCX);
        SseRR($F2, $58, 0, 1);
        StoreArith(A);
        PatchHere(L2);
      end;
    opAdd, opSub, opMul:
      begin
        MovRM(jAX, jBX, B * 8);
        MovRM(jCX, jBX, CU * 8);
        L1 := IfNotInt(jAX);
        TagOf(jDX, jCX);
        AluRI(7, jDX, TAG_INT_HI, False);
        L2 := JccFwd(ccNE);
        case Op of
          opAdd: AluRR($01, jAX, jCX, False);
          opSub: AluRR($29, jAX, jCX, False);
        else
          begin
            MovRR(jSI, jAX);
            Imul32(jAX, jCX);
          end;
        end;
        JccExit(ccO, PC);
        if Op = opMul then
        begin
          { a zero product of a negative operand is -0: the interpreter's }
          AluRR($85, jAX, jAX, False);
          L3 := JccFwd(ccNE);
          AluRR($09, jSI, jCX, False);
          JccExit(ccS, PC);
          PatchHere(L3);
        end;
        StoreInt(A);
        L4 := JmpFwd;
        PatchHere(L1);
        PatchHere(L2);
        ToXmm(0, jAX, PC);
        ToXmm(1, jCX, PC);
        MarkDouble(T, PC);
        case Op of
          opAdd: SseRR($F2, $58, 0, 1);
          opSub: SseRR($F2, $5C, 0, 1);
        else SseRR($F2, $59, 0, 1);
        end;
        StoreArith(A);
        PatchHere(L4);
      end;
    opBitAndI, opBitOrI, opBitXorI, opShlI, opShrI:
      begin
        MovRM(jAX, jBX, B * 8);
        ToInt32Of(jAX, PC);
        case Op of
          opBitAndI: AluRI(4, jAX, C, False);
          opBitOrI: AluRI(1, jAX, C, False);
          opBitXorI: AluRI(6, jAX, C, False);
          opShlI: ShiftRI(4, jAX, C and 31, False);
        else ShiftRI(7, jAX, C and 31, False);
        end;
        StoreInt(A);
      end;
    opJNLt, opJNLe, opJNGt, opJNGe:
      begin
        MovRM(jAX, jBX, A * 8);
        MovRM(jCX, jBX, B * 8);
        L1 := IfNotInt(jAX);
        TagOf(jDX, jCX);
        AluRI(7, jDX, TAG_INT_HI, False);
        L2 := JccFwd(ccNE);
        AluRR($39, jAX, jCX, False);
        case Op of
          opJNLt: CC := ccGE;
          opJNLe: CC := ccG;
          opJNGt: CC := ccLE;
        else CC := ccL;
        end;
        JccPC(CC, PC + 1 + C);
        L3 := JmpFwd;
        PatchHere(L1);
        PatchHere(L2);
        ToXmm(0, jAX, PC);
        ToXmm(1, jCX, PC);
        MarkDouble(T, PC);
        { a < b is b above a (unordered sets CF: false), a <= b is b above or equal; the jump is the negation }
        case Op of
          opJNLt: begin SseRR($66, $2E, 1, 0); JccPC(ccBE, PC + 1 + C); end;
          opJNLe: begin SseRR($66, $2E, 1, 0); JccPC(ccB, PC + 1 + C); end;
          opJNGt: begin SseRR($66, $2E, 0, 1); JccPC(ccBE, PC + 1 + C); end;
        else begin SseRR($66, $2E, 0, 1); JccPC(ccB, PC + 1 + C); end;
        end;
        PatchHere(L3);
      end;
    opJNSEq, opJSEq:
      begin
        { equal bits: equal, but for a NaN; different bits: two pointers (strings, BigInts) or a double are the
          interpreter's, anything else differs }
        MovRM(jAX, jBX, A * 8);
        MovRM(jCX, jBX, B * 8);
        AluRR($39, jAX, jCX, True);
        L1 := JccFwd(ccNE);
        MovRI(jR8, DOUBLE_LIMIT);
        AluRR($39, jAX, jR8, True);
        L2 := JccFwd(ccAE);
        MovqXR(0, jAX);
        SseRR($66, $2E, 0, 0);
        L3 := JccFwd(ccP);
        PatchHere(L2);
        { equal }
        if Op = opJSEq then JmpPC(PC + 1 + C) else L4 := JmpFwd;
        { different bits }
        PatchHere(L1);
        TagOf(jDX, jAX);
        AluRI(7, jDX, TAG_PTR_HI, False);
        L2 := JccFwd(ccNE);
        TagOf(jDX, jCX);
        AluRI(7, jDX, TAG_PTR_HI, False);
        LS := JccFwd(ccNE);
        EmitPtrPairEq(PC);
        AluRR($85, jDX, jDX, False);
        { JSEq: equal jumps, not equal goes on; JNSEq: not equal jumps, equal goes on }
        if Op = opJSEq then JccPC(ccNE, PC + 1 + C) else JccPC(ccE, PC + 1 + C);
        L6 := JmpFwd;
        PatchHere(LS);
        PatchHere(L2);
        MovRI(jR8, DOUBLE_LIMIT);
        AluRR($39, jAX, jR8, True);
        JccExit(ccB, PC);
        AluRR($39, jCX, jR8, True);
        JccExit(ccB, PC);
        { not equal }
        PatchHere(L3);
        if Op = opJNSEq then
        begin
          JmpPC(PC + 1 + C);
          PatchHere(L4);
        end;
        PatchHere(L6);
      end;
    opGetElem:
      begin
        MovRM(jCX, jBX, CU * 8);
        TagOf(jDX, jCX);
        AluRI(7, jDX, TAG_INT_HI, False);
        { a key not an int: a name's, cold (JitKeyedGetCode, then the helper) }
        if JitKeyedGetCode <> nil then L2 := JccFwd(ccNE) else begin L2 := -1; JccExit(ccNE, PC); end;
        MovRM(jAX, jBX, B * 8);
        UntagPtr(jAX, PC);
        MovzxBRM(jDX, jAX, 4);
        AluRI(7, jDX, ckObject, False);
        JccExit(ccNE, PC);
        MovRM(jDX, jAX, PtrInt(@PObj(nil)^.Elements));
        AluRR($85, jDX, jDX, True);
        L1 := JccFwd(ccE);
        Cmp32RM(jCX, jDX, PtrInt(@PValueArray(nil)^.Len));
        JccExit(ccAE, PC);
        JRex(False, jCX, 0, jCX); JB($8B); JModRR(jCX, jCX);   { mov ecx, ecx: zero-extended index }
        MovRMIdx(jAX, jDX, jCX, PtrInt(@PValueArray(nil)^.Data));
        MovRI(jCX, VHole);
        AluRR($39, jAX, jCX, True);
        JccExit(ccE, PC);
        MovMR(jBX, A * 8, jAX);
        { no elements: a typed array's, cold }
        DeferCold(2, PC, I, A, 0, [L1]);
        if L2 >= 0 then DeferCold(23, PC, I, A, 0, [L2]);
      end;
    opSetElem:
      begin
        MovRM(jCX, jBX, B * 8);
        TagOf(jDX, jCX);
        AluRI(7, jDX, TAG_INT_HI, False);
        JccExit(ccNE, PC);
        MovRM(jAX, jBX, A * 8);
        UntagPtr(jAX, PC);
        MovzxBRM(jDX, jAX, 4);
        AluRI(7, jDX, ckObject, False);
        JccExit(ccNE, PC);
        { no elements: a typed array's (its OFlags hold the element kind, not the frozen bit) }
        MovRM(jSI, jAX, PtrInt(@PObj(nil)^.Elements));
        AluRR($85, jSI, jSI, True);
        LA := JccFwd(ccE);
        MovzxBRM(jDX, jAX, PtrInt(@PObj(nil)^.OFlags));
        AluRI(4, jDX, 64, False);
        JccExit(ccNE, PC);
        Cmp32RM(jCX, jSI, PtrInt(@PValueArray(nil)^.Len));
        JccExit(ccAE, PC);
        JRex(False, jCX, 0, jCX); JB($8B); JModRR(jCX, jCX);
        MovRMIdx(jAX, jSI, jCX, PtrInt(@PValueArray(nil)^.Data));
        MovRI(jDX, VHole);
        AluRR($39, jAX, jDX, True);
        JccExit(ccE, PC);
        MovRM(jAX, jBX, CU * 8);
        MovMRIdx(jSI, jCX, PtrInt(@PValueArray(nil)^.Data), jAX);
        Barrier(jSI, jAX);
        DeferCold(3, PC, I, 0, CU, [LA]);
      end;
    opGetProp, opGetLength:
      begin
        IC := @T^.ICs[CU];
        MovRM(jAX, jBX, B * 8);
        UntagPtr(jAX, PC);
        MovzxBRM(jDX, jAX, 4);
        LS := -1; LA := -1;
        if Op = opGetLength then
        begin
          { a string's length, an array's without a length past its elements }
          AluRI(7, jDX, ckString, False);
          L1 := JccFwd(ccNE);
          Mov32RM(jAX, jAX, PtrInt(@PStr(nil)^.Len));
          StoreInt(A);
          LS := JmpFwd;
          PatchHere(L1);
          AluRI(7, jDX, ckObject, False);
          JccExit(ccNE, PC);
          MovzxBRM(jDX, jAX, PtrInt(@PObj(nil)^.OKind));
          AluRI(7, jDX, okArray, False);
          L3 := JccFwd(ccNE);
          MovzxBRM(jDX, jAX, PtrInt(@PObj(nil)^.OFlags));
          AluRI(4, jDX, ofBigLen, False);
          L4 := JccFwd(ccNE);
          MovRM(jAX, jAX, PtrInt(@PObj(nil)^.Elements));
          Mov32RM(jAX, jAX, PtrInt(@PValueArray(nil)^.Len));
          StoreInt(A);
          LA := JmpFwd;
          PatchHere(L3); PatchHere(L4);
        end
        else
        begin
          CmpBMI(jAX, 4, ckObject);
          JccExit(ccNE, PC);
        end;
        { IC^.Poly0: the receiver's shape, its kind (Kind, Depth, VerMask and Acc as one 32-bit word: an own
          data property), an inline slot }
        LeaRM(jSI, jR14, PtrInt(PtrUInt(IC) - PtrUInt(@T^.ICs[0])));
        MovRM(jDX, jSI, PtrInt(@PPropIC(nil)^.Poly0.Shape));
        CmpRM(jDX, jAX, PtrInt(@PObj(nil)^.Shape));
        L3 := JccFwd(ccNE);
        MovzxBRM(jDX, jAX, PtrInt(@PObj(nil)^.OKind));
        Cmp32RM(jDX, jSI, PtrInt(@PPropIC(nil)^.Poly0.Kind));
        L4 := JccFwd(ccNE);
        Mov32RM(jDX, jSI, PtrInt(@PPropIC(nil)^.Poly0.Slot));
        MovzxWRM(jCX, jAX, PtrInt(@PObj(nil)^.InlineCap));
        AluRR($39, jDX, jCX, False);
        CC := JccFwd(ccAE);
        MovRMIdx(jAX, jAX, jDX, PtrInt(@PObj(nil)^.Slots));
        MovMR(jBX, A * 8, jAX);
        { the rest of the cache (ICGetHit): cold; an overflow slot of the cached shape: a cold block of its own }
        DeferCold(1, PC, I, A, 0, [L3]);
        DeferCold(6, PC, I, A, 0, [L4]);
        DeferCold(4, PC, I, A, 0, [CC]);
        if LS >= 0 then PatchHere(LS);
        if LA >= 0 then PatchHere(LA);
      end;
    opSetProp:
      begin
        { a cached store into an inline slot of the cached shape (an add transition included) }
        IC := @T^.ICs[CU];
        MovRM(jAX, jBX, A * 8);
        UntagPtr(jAX, PC);
        MovzxBRM(jDX, jAX, 4);
        AluRI(7, jDX, ckObject, False);
        JccExit(ccNE, PC);
        LeaRM(jSI, jR14, PtrInt(PtrUInt(IC) - PtrUInt(@T^.ICs[0])));
        MovRM(jDX, jSI, PtrInt(@PPropIC(nil)^.Shape));
        CmpRM(jDX, jAX, PtrInt(@PObj(nil)^.Shape));
        JccExit(ccNE, PC);
        Mov32RM(jDX, jSI, PtrInt(@PPropIC(nil)^.Slot));
        MovzxWRM(jCX, jAX, PtrInt(@PObj(nil)^.InlineCap));
        AluRR($39, jDX, jCX, False);
        L2 := JccFwd(ccAE);
        MovRM(jCX, jSI, PtrInt(@PPropIC(nil)^.NewShape));
        AluRR($85, jCX, jCX, True);
        L1 := JccFwd(ccE);
        { an add transition: an object that is not extensible, or of a kind other than okPlain, may have the cached
          shape (XSetPropSlow's) }
        TestPlainExtensible(jAX);
        JccExit(ccNE, PC);
        MovMR(jAX, PtrInt(@PObj(nil)^.Shape), jCX);
        PatchHere(L1);
        MovRM(jCX, jBX, B * 8);
        MovMRIdx(jAX, jDX, PtrInt(@PObj(nil)^.Slots), jCX);
        Barrier(jAX, jCX);
        { an overflow slot of the cached shape (an own store; an add transition the helper's): cold }
        DeferCold(5, PC, I, A, B, [L2]);
      end;
    opDefField:
      begin
        { a class field's cached add transition: an extensible okPlain object (Execute's case says why only that
          kind) with the cached shape and an inline slot }
        IC := @T^.ICs[CU];
        MovRM(jAX, jBX, A * 8);
        UntagPtr(jAX, PC);
        CmpBMI(jAX, 4, ckObject);
        JccExit(ccNE, PC);
        CmpBMI(jAX, PtrInt(@PObj(nil)^.OKind), okPlain);
        JccExit(ccNE, PC);
        LeaRM(jSI, jR14, PtrInt(PtrUInt(IC) - PtrUInt(@T^.ICs[0])));
        MovRM(jDX, jSI, PtrInt(@PPropIC(nil)^.Shape));
        CmpRM(jDX, jAX, PtrInt(@PObj(nil)^.Shape));
        JccExit(ccNE, PC);
        MovRM(jCX, jSI, PtrInt(@PPropIC(nil)^.NewShape));
        AluRR($85, jCX, jCX, True);
        JccExit(ccE, PC);
        TestBMI(jAX, PtrInt(@PObj(nil)^.OFlags), 8);
        JccExit(ccNE, PC);
        Mov32RM(jDX, jSI, PtrInt(@PPropIC(nil)^.Slot));
        MovzxWRM(jR8, jAX, PtrInt(@PObj(nil)^.InlineCap));
        AluRR($39, jDX, jR8, False);
        JccExit(ccAE, PC);
        MovMR(jAX, PtrInt(@PObj(nil)^.Shape), jCX);
        MovRM(jCX, jBX, B * 8);
        MovMRIdx(jAX, jDX, PtrInt(@PObj(nil)^.Slots), jCX);
        Barrier(jAX, jCX);
      end;
    { an enum member's define is the helper's too: its cached add transition needs the helper's check that the enum
      is no object's prototype yet }
    opDefFieldC, opDefEnumMember: EmitHelper(@JH_DefField, PC, I);
    opSuperCall, opSuperCallV:
      begin
        { under a frame bound, the interpreter's (XSuperPush pushes the parent's frame, then its fields' frame above
          it; Construct here runs the fields first, a frame shallower) }
        JitCmpFrameBound;
        JccExit(ccNE, PC);
        EmitHelper(@JH_SuperCall, PC, I);
      end;
    opLoadCallee:
      begin
        MovRM(jAX, jR12, PtrInt(@PFrame(nil)^.Closure));
        MovMR(jBX, A * 8, jAX);
      end;
    opArgCount:
      begin
        Mov32RM(jAX, jR12, PtrInt(@PFrame(nil)^.Argc));
        AluRI(4, jAX, FRAME_ARGC, False);
        StoreInt(A);
      end;
    opTry:
      begin
        { JH_Try's handler pushed here while Handlers has room for it (HandlerTop <= its high, at [Handlers - 8]):
          its frame FrameTop - 1, its target PC + 1 plus the offset, R[A] for the exception, its kind; a nil or
          full array to JH_Try, which grows it }
        Mov32RVar(jAX, JitVarHandlerTop);
        MovRVar(jCX, JitVarHandlers);
        AluRR($85, jCX, jCX, True);
        JccExit(ccE, PC);
        CmpRM(jAX, jCX, -SizeOf(SizeInt));
        JccExit(ccG, PC);
        MovRR(jDX, jAX);
        ShiftRI(4, jDX, 4, True);                                   { shl rdx, 4: SizeOf(THandler) }
        AluRR($01, jDX, jCX, True);
        Mov32RVar(jSI, JitVarFrameTop);
        AluRI(5, jSI, 1, False);
        Mov32MR(jDX, PtrInt(@THandler(nil^).Frame), jSI);
        Mov32MI(jDX, PtrInt(@THandler(nil^).PC), Cardinal(PC + 1 + Integer(SarInt64(Int64(I), 40))));
        Mov32RM(jSI, jR12, PtrInt(@PFrame(nil)^.Base));
        AluRI(0, jSI, A, False);
        Mov32MR(jDX, PtrInt(@THandler(nil^).ExcIdx), jSI);
        Mov32MI(jDX, PtrInt(@THandler(nil^).Kind), Cardinal((I shr 24) and $FFFF));
        AluRI(0, jAX, 1, False);
        Mov32VarR(JitVarHandlerTop, jAX);
      end;
    opEndTry:
      begin
        { JH_EndTry's: the newest handler off the stack }
        Mov32RVar(jAX, JitVarHandlerTop);
        AluRI(5, jAX, 1, False);
        Mov32VarR(JitVarHandlerTop, jAX);
      end;
    opIterClose: EmitHelper(@JH_IterClose, PC, I);
    opCheckThis:
      begin
        { R[A] the hole: the ReferenceError (cold) }
        MovRM(jAX, jBX, A * 8);
        MovRI(jCX, VHole);
        AluRR($39, jAX, jCX, True);
        L1 := JccFwd(ccNE);
        EmitHelper(@JH_CheckThis, PC, I);
        PatchHere(L1);
      end;
    opCall:
      begin
        { a call in tail position (bit 41) once the frames are past the tail-call floor: the interpreter's, which
          reuses the frame. The floor is TailFloorNow's: TAIL_FLOOR, or half the frame bound under a smaller one }
        if (I shr 41) and 1 <> 0 then
        begin
          Mov32RVar(jDX, JitVarFrameTop);
          Mov32RVar(jCX, JitVarFrameLimitBase);
          AluRI(5, jCX, 3, False);                                     { sub ecx, 3 }
          AluRI(7, jCX, 2 * TAIL_FLOOR, False);
          L1 := JccFwd(ccL);
          MovRI(jCX, TAIL_FLOOR);
          L2 := JmpFwd;
          PatchHere(L1);
          ShiftRI(7, jCX, 1, False);                                   { sar ecx, 1 }
          PatchHere(L2);
          AluRR($39, jDX, jCX, False);                                 { cmp edx, ecx }
          JccExit(ccG, PC);
        end;
        { a compiled function's JitEnter, called here: the callee an object, a function, not a class constructor,
          its template's JitEnter set. Returned (-2): StackTop this frame's again. Anything else cold: JitEnter
          could not (-3) or the callee's other function kinds, the call stub's; the callee stopped part way or
          threw, XJitCallPost }
        Mov32MI(jR12, PtrInt(@PFrame(nil)^.PC), Cardinal(PC + 1));
        MovRI(jCX, Cardinal(A));
        MovRI(jSI, Cardinal(B) or ((CU and 1) shl 16));
        MovRM(jAX, jBX, A * 8);
        TagOf(jDX, jAX);
        AluRI(7, jDX, TAG_PTR_HI, False);
        L1 := JccFwd(ccNE);
        AluRR($31, jAX, jR13, True);                                  { the object }
        CmpBMI(jAX, 4, ckObject); L2 := JccFwd(ccNE);
        CmpBMI(jAX, PtrInt(@PObj(nil)^.OKind), okFunction); L3 := JccFwd(ccNE);
        TestBMI(jAX, PtrInt(@PObj(nil)^.OFlags), 1); L4 := JccFwd(ccNE);
        MovRM(jAX, jAX, PtrInt(@PObj(nil)^.Native));
        MovRM(jAX, jAX, PtrInt(@PFuncTemplate(nil)^.JitEnter));
        AluRR($85, jAX, jAX, True); L5 := JccFwd(ccE);
        LeaRM(jDI, jBX, A * 8);
        JB($FF); JB($D0);                                             { call rax }
        AluRI(7, jAX, -2, False);
        L6 := JccFwd(ccNE);
        MovRM(jDX, jR12, PtrInt(@PFrame(nil)^.Tpl));
        Mov32RM(jCX, jDX, PtrInt(@PFuncTemplate(nil)^.MaxRegs));
        JRex(False, jCX, 0, jR12); JB($03); JMem(jCX, jR12, PtrInt(@PFrame(nil)^.Base));   { add ecx, Base }
        Mov32VarR(JitVarStackTop, jCX);
        { (one cold block with three ways in, emitted in this order: 22, 21, then 20 with their common end) }
        DeferCold(22, PC, I, A, 0, [L3]);
        DeferCold(21, PC, I, A, 0, [L6]);
        DeferCold(20, PC, I, A, 0, [L1, L2, L4, L5]);
      end;
    opGetMethod:
      begin
        { this := the receiver (R[A + 1]), then opGetProp's code on it }
        MovRM(jAX, jBX, B * 8);
        MovMR(jBX, (A + 1) * 8, jAX);
        JitInstr(T, PC, (I and $FFFFFF0000FFFF00) or (QWord(A + 1) shl 24) or QWord(Ord(opGetProp)));
      end;
    opSEq, opSNe, opEq, opNe:
      begin
        { equal bits: equal, but for a NaN; different bits: two ints or a pointer against a non-pointer differ
          (strictly), the nullish pair is loosely equal; two pointers, a double, or a loose pair needing
          conversion are JH_Compare's }
        MovRM(jAX, jBX, B * 8);
        MovRM(jCX, jBX, CU * 8);
        AluRR($39, jAX, jCX, True);
        L1 := JccFwd(ccNE);
        MovRI(jR8, DOUBLE_LIMIT);
        AluRR($39, jAX, jR8, True);
        L2 := JccFwd(ccAE);
        MovqXR(0, jAX);
        SseRR($66, $2E, 0, 0);
        L3 := JccFwd(ccP);
        PatchHere(L2);
        { equal }
        if (Op = opSEq) or (Op = opEq) then MovRI(jAX, VTrue) else MovRI(jAX, VFalse);
        L4 := JmpFwd;
        PatchHere(L1);
        L5 := -1;
        L6 := -1;
        if (Op = opSEq) or (Op = opSNe) then
        begin
          TagOf(jDX, jAX);
          AluRI(7, jDX, TAG_PTR_HI, False);
          L2 := JccFwd(ccNE);
          TagOf(jDX, jCX);
          AluRI(7, jDX, TAG_PTR_HI, False);
          LS := JccFwd(ccNE);
          EmitPtrPairEq(PC);
          AluRR($85, jDX, jDX, False);
          L5 := JccFwd(ccE);
          if Op = opSEq then MovRI(jAX, VTrue) else MovRI(jAX, VFalse);
          L6 := JmpFwd;
          PatchHere(LS);
          PatchHere(L2);
          MovRI(jR8, DOUBLE_LIMIT);
          AluRR($39, jAX, jR8, True);
          JccExit(ccB, PC);
          AluRR($39, jCX, jR8, True);
          JccExit(ccB, PC);
        end
        else
        begin
          { a nullish: equal to the other nullish; a pointer (an [[IsHTMLDDA]] object) is the helper's; else not }
          MovRI(jR8, VNull);
          MovRR(jDX, jAX);
          AluRI(1, jDX, 1, True);
          AluRR($39, jDX, jR8, True);
          L2 := JccFwd(ccNE);
          MovRR(jDX, jCX);
          AluRI(1, jDX, 1, True);
          AluRR($39, jDX, jR8, True);
          LS := JccFwd(ccE);
          TagOf(jDX, jCX);
          AluRI(7, jDX, TAG_PTR_HI, False);
          JccExit(ccE, PC);
          LA := JmpFwd;
          PatchHere(L2);
          MovRR(jDX, jCX);
          AluRI(1, jDX, 1, True);
          AluRR($39, jDX, jR8, True);
          L2 := JccFwd(ccNE);
          TagOf(jDX, jAX);
          AluRI(7, jDX, TAG_PTR_HI, False);
          JccExit(ccE, PC);
          L1 := JmpFwd;
          PatchHere(L2);
          { two ints differ; anything else is the helper's }
          TagOf(jDX, jAX);
          AluRI(7, jDX, TAG_INT_HI, False);
          JccExit(ccNE, PC);
          TagOf(jDX, jCX);
          AluRI(7, jDX, TAG_INT_HI, False);
          JccExit(ccNE, PC);
          PatchHere(L1);
          PatchHere(LA);
          L1 := JmpFwd;
          PatchHere(LS);
          if Op = opEq then MovRI(jAX, VTrue) else MovRI(jAX, VFalse);
          L2 := JmpFwd;
          PatchHere(L1);
          PatchHere(L3);
          if Op = opEq then MovRI(jAX, VFalse) else MovRI(jAX, VTrue);
          PatchHere(L2);
          PatchHere(L4);
          MovMR(jBX, A * 8, jAX);
          Exit;
        end;
        { not equal }
        PatchHere(L3);
        if L5 >= 0 then PatchHere(L5);
        if Op = opSEq then MovRI(jAX, VFalse) else MovRI(jAX, VTrue);
        PatchHere(L4);
        if L6 >= 0 then PatchHere(L6);
        MovMR(jBX, A * 8, jAX);
      end;
    opLt, opLe, opGt, opGe:
      begin
        MovRM(jAX, jBX, B * 8);
        MovRM(jCX, jBX, CU * 8);
        L1 := IfNotInt(jAX);
        TagOf(jDX, jCX);
        AluRI(7, jDX, TAG_INT_HI, False);
        L2 := JccFwd(ccNE);
        AluRR($39, jAX, jCX, False);
        case Op of
          opLt: CC := ccL;
          opLe: CC := ccLE;
          opGt: CC := ccG;
        else CC := ccGE;
        end;
        L3 := JccFwd(CC);
        L4 := JmpFwd;
        PatchHere(L1);
        PatchHere(L2);
        ToXmm(0, jAX, PC);
        ToXmm(1, jCX, PC);
        MarkDouble(T, PC);
        { a < b is b above a (unordered clears neither CF nor ZF: false), a <= b is b above or equal }
        case Op of
          opLt: begin SseRR($66, $2E, 1, 0); CC := ccA; end;
          opLe: begin SseRR($66, $2E, 1, 0); CC := ccAE; end;
          opGt: begin SseRR($66, $2E, 0, 1); CC := ccA; end;
        else begin SseRR($66, $2E, 0, 1); CC := ccAE; end;
        end;
        L1 := JccFwd(CC);
        PatchHere(L4);
        MovRI(jAX, VFalse);
        L2 := JmpFwd;
        PatchHere(L1);
        PatchHere(L3);
        MovRI(jAX, VTrue);
        PatchHere(L2);
        MovMR(jBX, A * 8, jAX);
      end;
    opToNum, opToNumeric:
      begin
        { a number as it is; anything else JH_Arith's }
        MovRM(jAX, jBX, B * 8);
        TagOf(jDX, jAX);
        AluRI(7, jDX, TAG_INT_HI, False);
        L1 := JccFwd(ccE);
        MovRI(jCX, DOUBLE_LIMIT);
        AluRR($39, jAX, jCX, True);
        JccExit(ccAE, PC);
        PatchHere(L1);
        MovMR(jBX, A * 8, jAX);
      end;
    opNeg, opBitNot:
      begin
        { an int (Neg: not 0, which gives -0, nor the int32 minimum); anything else JH_Arith's }
        MovRM(jAX, jBX, B * 8);
        TagOf(jDX, jAX);
        AluRI(7, jDX, TAG_INT_HI, False);
        JccExit(ccNE, PC);
        if Op = opNeg then
        begin
          AluRR($85, jAX, jAX, False);
          JccExit(ccE, PC);
          JB($F7); JB($D8);                     { neg eax }
          JccExit(ccO, PC);
        end
        else begin JB($F7); JB($D0); end;       { not eax }
        JRex(False, jAX, 0, jAX); JB($8B); JModRR(jAX, jAX);   { mov eax, eax: the upper half clear }
        StoreInt(A);
      end;
    opShr, opUShr, opUShrI:
      begin
        { two ints (>>> one whose result is an int32); anything else JH_Arith's }
        MovRM(jAX, jBX, B * 8);
        TagOf(jDX, jAX);
        AluRI(7, jDX, TAG_INT_HI, False);
        JccExit(ccNE, PC);
        if Op <> opUShrI then
        begin
          MovRM(jCX, jBX, CU * 8);
          TagOf(jDX, jCX);
          AluRI(7, jDX, TAG_INT_HI, False);
          JccExit(ccNE, PC);
          JB($D3);
          if Op = opShr then JB($F8) else JB($E8);    { sar / shr eax, cl }
        end
        else ShiftRI(5, jAX, C and 31, False);
        if Op <> opShr then
        begin
          AluRR($85, jAX, jAX, False);
          JccExit(ccS, PC);
        end;
        JRex(False, jAX, 0, jAX); JB($8B); JModRR(jAX, jAX);
        StoreInt(A);
      end;
    opPow:
      EmitHelper(@JH_Arith, PC, I);
    opInstanceof:
      begin
        { JH_InstanceOf's first case in line: a bytecode function (C) whose shape has no own @@hasInstance and caches
          its prototype slot, Function.prototype's @@hasInstance the intrinsic one, one realm; the prototype an
          object, then B's prototype chain walked four steps (a proxy, a longer chain and every failed guard the
          helper, which also caches the walk) }
        MovRM(jAX, jBX, C * 8);
        AluRR($31, jAX, jR13, True);
        MovRR(jDX, jAX);
        ShiftRI(5, jDX, 48, True);
        JccExit(ccNE, PC);
        CmpBMI(jAX, 4, ckObject); JccExit(ccNE, PC);
        CmpBMI(jAX, PtrInt(@PObj(nil)^.OKind), okFunction); JccExit(ccNE, PC);
        MovRM(jSI, jAX, PtrInt(@PObj(nil)^.Native));
        MovRM(jDX, jAX, PtrInt(@PObj(nil)^.Shape));
        CmpRM(jDX, jSI, PtrInt(@PFuncTemplate(nil)^.NoHIShape)); JccExit(ccNE, PC);
        CmpRM(jDX, jSI, PtrInt(@PFuncTemplate(nil)^.CtorFnShape)); JccExit(ccNE, PC);
        MovRVar(jCX, JitVarFunctionProto);
        AluRR($31, jCX, jR13, True);
        MovRM(jCX, jCX, PtrInt(@PObj(nil)^.Shape));
        MovRVar(jDX, JitVarHIFPShape);
        AluRR($39, jCX, jDX, True); JccExit(ccNE, PC);
        CmpVar8I(JitVarMultiRealm, 0); JccExit(ccNE, PC);
        Mov32RM(jDX, jSI, PtrInt(@PFuncTemplate(nil)^.CtorProtoSlot));
        MovzxWRM(jCX, jAX, PtrInt(@PObj(nil)^.InlineCap));
        AluRR($39, jDX, jCX, False); JccExit(ccAE, PC);
        MovRMIdx(jSI, jAX, jDX, PtrInt(@PObj(nil)^.Slots));       { the prototype (tagged) }
        MovRR(jAX, jSI);
        AluRR($31, jAX, jR13, True);
        MovRR(jDX, jAX);
        ShiftRI(5, jDX, 48, True);
        JccExit(ccNE, PC);
        CmpBMI(jAX, 4, ckObject); JccExit(ccNE, PC);
        { B: not an object, false }
        MovRM(jAX, jBX, B * 8);
        AluRR($31, jAX, jR13, True);
        MovRR(jDX, jAX);
        ShiftRI(5, jDX, 48, True);
        LF[0] := JccFwd(ccNE);
        CmpBMI(jAX, 4, ckObject); LF[1] := JccFwd(ccNE);
        for K := 0 to 3 do
        begin
          CmpBMI(jAX, PtrInt(@PObj(nil)^.OKind), okProxy); JccExit(ccE, PC);
          MovRM(jDX, jAX, PtrInt(@PObj(nil)^.Shape));
          MovRM(jDX, jDX, PtrInt(@PShape(nil)^.Proto));
          AluRR($39, jDX, jSI, True); LT[K] := JccFwd(ccE);
          AluRR($31, jDX, jR13, True);
          MovRR(jAX, jDX);
          ShiftRI(5, jAX, 48, True);
          LF[K + 2] := JccFwd(ccNE);
          MovRR(jAX, jDX);
        end;
        if JitSlow <> nil then AddSlow(JmpFwd) else JmpExit(PC);
        for K := 0 to 5 do PatchHere(LF[K]);
        MovRI(jAX, VFalse);
        MovMR(jBX, A * 8, jAX);
        L1 := JmpFwd;
        for K := 0 to 3 do PatchHere(LT[K]);
        MovRI(jAX, VTrue);
        MovMR(jBX, A * 8, jAX);
        PatchHere(L1);
      end;
    opSetFnName: EmitHelper(@JH_SetFnName, PC, I);
    opDefPropC: EmitHelper(@JH_DefPropComputed, PC, I);
    opGetIter:
      begin
        { JH_GetIter's generator case in line (GenIterationIntact's checks): the generator's shape with no own
          properties, not a dictionary, its prototype an object with no own properties whose prototype is
          %GeneratorPrototype%; that prototype's next and %IteratorPrototype%'s @@iterator the intrinsics, through
          GenIterationIntact's cached slots (another shape, a slot past the inline ones, one realm or anything
          else the helper, which also caches them) }
        MovRM(jAX, jBX, B * 8);
        AluRR($31, jAX, jR13, True);
        MovRR(jDX, jAX);
        ShiftRI(5, jDX, 48, True);
        JccExit(ccNE, PC);
        CmpBMI(jAX, 4, ckObject); JccExit(ccNE, PC);
        CmpVar8I(JitVarMultiRealm, 0); JccExit(ccNE, PC);
        CmpBMI(jAX, PtrInt(@PObj(nil)^.OKind), okGenerator);
        LMap := JccFwd(ccNE);
        { the generator's shape, then its prototype's }
        for K := 0 to 1 do
        begin
          MovRM(jDX, jAX, PtrInt(@PObj(nil)^.Shape));
          Mov32RM(jCX, jDX, PtrInt(@PShape(nil)^.Count));
          AluRR($85, jCX, jCX, False); JccExit(ccNE, PC);
          CmpBMI(jDX, PtrInt(@PShape(nil)^.IsDict), 0); JccExit(ccNE, PC);
          MovRM(jAX, jDX, PtrInt(@PShape(nil)^.Proto));
          if K = 0 then
          begin
            AluRR($31, jAX, jR13, True);
            MovRR(jCX, jAX);
            ShiftRI(5, jCX, 48, True);
            JccExit(ccNE, PC);
            CmpBMI(jAX, 4, ckObject); JccExit(ccNE, PC);
          end
          else
          begin
            MovRVar(jCX, JitVarGeneratorProto);
            AluRR($39, jAX, jCX, True); JccExit(ccNE, PC);
          end;
        end;
        { %GeneratorPrototype%.next, then %IteratorPrototype%[@@iterator] }
        for K := 0 to 1 do
        begin
          if K = 0 then MovRVar(jAX, JitVarGeneratorProto) else MovRVar(jAX, JitVarIteratorProto);
          AluRR($31, jAX, jR13, True);
          MovRM(jDX, jAX, PtrInt(@PObj(nil)^.Shape));
          CmpBMI(jDX, PtrInt(@PShape(nil)^.IsDict), 0); JccExit(ccNE, PC);
          MovRVar(jCX, IfThen(K = 0, JitVarGIShapeGP, JitVarGIShapeIP));
          AluRR($39, jDX, jCX, True); JccExit(ccNE, PC);
          Mov32RVar(jCX, IfThen(K = 0, JitVarGIOkGP, JitVarGIOkIP));
          AluRI(4, jCX, $FF, False); JccExit(ccE, PC);
          Mov32RVar(jDX, IfThen(K = 0, JitVarGISlotGP, JitVarGISlotIP));
          MovzxWRM(jCX, jAX, PtrInt(@PObj(nil)^.InlineCap));
          AluRR($39, jDX, jCX, False); JccExit(ccAE, PC);
          MovRMIdx(jCX, jAX, jDX, PtrInt(@PObj(nil)^.Slots));
          MovRVar(jDX, IfThen(K = 0, JitVarGenNext, JitVarIterSelf));
          AluRR($39, jCX, jDX, True); JccExit(ccNE, PC);
        end;
        { the generator itself, its next the intrinsic }
        MovRM(jAX, jBX, B * 8);
        MovRVar(jDX, JitVarGenNext);
        MovMR(jBX, A * 8, jAX);
        MovMR(jBX, (A + 1) * 8, jDX);
        LDn0 := JmpFwd;
        PatchHere(LMap);
        { MapSetIntrinsicIter's Map case in line: a Map (rax) whose shape has no own properties and is not a
          dictionary, its prototype %Map.prototype%; that prototype's @@iterator and %MapIteratorPrototype%'s next
          data properties holding the intrinsics, through MapSetIntrinsicIter's cached lookups (another shape or
          version, a missing key or anything else the helper, which also caches them); the
          iterator's root shape made. The iterator (MapIterInit's, kind 7 entries) bumped from the nursery
          (full: the helper) }
        if GCStress or CountObjects then JmpExit(PC)
        else
        begin
          CmpBMI(jAX, PtrInt(@PObj(nil)^.OKind), okMap); JccExit(ccNE, PC);
          MovRM(jDX, jAX, PtrInt(@PObj(nil)^.Shape));
          Mov32RM(jCX, jDX, PtrInt(@PShape(nil)^.Count));
          AluRR($85, jCX, jCX, False); JccExit(ccNE, PC);
          CmpBMI(jDX, PtrInt(@PShape(nil)^.IsDict), 0); JccExit(ccNE, PC);
          MovRM(jCX, jDX, PtrInt(@PShape(nil)^.Proto));
          MovRVar(jSI, JitVarMapProto);
          AluRR($39, jCX, jSI, True); JccExit(ccNE, PC);
          { Map.prototype[@@iterator], then %MapIteratorPrototype%.next }
          for K := 0 to 1 do
          begin
            MovRVar(jSI, IfThen(K = 0, JitVarMapProto, JitVarMapIterProto));
            AluRR($31, jSI, jR13, True);
            MovRM(jDX, jSI, PtrInt(@PObj(nil)^.Shape));
            MovRVar(jCX, IfThen(K = 0, JitVarMSIShape0, JitVarMSIShape1));
            AluRR($39, jDX, jCX, True); JccExit(ccNE, PC);
            Mov32RM(jCX, jDX, PtrInt(@PShape(nil)^.Version));
            Mov32RVar(jR8, IfThen(K = 0, JitVarMSIVer0, JitVarMSIVer1));
            AluRR($39, jCX, jR8, False); JccExit(ccNE, PC);
            { the slot (a missing key's -1 the helper), its value inline or in the overflow (GetSlot's;
              Map.prototype's @@iterator is past its inline slots). An accessor's slot holds its accessor cell,
              never the intrinsic, so the value's test is the helper's data-property test too }
            MovsxdRVar(jCX, IfThen(K = 0, JitVarMSISlot0, JitVarMSISlot1));
            AluRR($85, jCX, jCX, True); JccExit(ccS, PC);
            MovzxWRM(jR8, jSI, PtrInt(@PObj(nil)^.InlineCap));
            AluRR($39, jCX, jR8, True);
            L1 := JccFwd(ccB);
            AluRR($29, jCX, jR8, True);                             { sub rcx, r8 }
            MovRM(jDX, jSI, PtrInt(@PObj(nil)^.Overflow));
            MovRMIdx(jR8, jDX, jCX, PtrInt(@PValueArray(nil)^.Data));
            L2 := JmpFwd;
            PatchHere(L1);
            MovRMIdx(jR8, jSI, jCX, PtrInt(@PObj(nil)^.Slots));
            PatchHere(L2);
            MovRVar(jCX, IfThen(K = 0, JitVarMapIterFn, JitVarMapIterNext));
            AluRR($39, jR8, jCX, True); JccExit(ccNE, PC);
          end;
          MovRVar(jR9, JitVarMapIterShape);
          AluRR($85, jR9, jR9, True); JccExit(ccE, PC);
          MovRM(jCX, jR9, PtrInt(@PShape(nil)^.Proto));
          MovRVar(jDX, JitVarMapIterProto);
          AluRR($39, jCX, jDX, True); JccExit(ccNE, PC);
          MovRVar(jDI, JitVarNurseryTop);
          LeaRM(jCX, jDI, SizeOf(TObj) - SizeOf(TValue));
          MovRVar(jDX, JitVarNurseryLimit);
          AluRR($39, jCX, jDX, True); JccExit(ccA, PC);
          MovVarR(JitVarNurseryTop, jCX);
          { NewObject's fields: no inline slots }
          MovRI(jDX, QWord(Cardinal(SizeOf(TObj) - SizeOf(TValue))) or (QWord(ckObject) shl 32));
          MovMR(jDI, 0, jDX);
          MovMR(jDI, PtrInt(@PObj(nil)^.Shape), jR9);
          AluRR($31, jDX, jDX, False);
          MovMR(jDI, PtrInt(@PObj(nil)^.Elements), jDX);
          MovMR(jDI, PtrInt(@PObj(nil)^.Overflow), jDX);
          MovMR(jDI, PtrInt(@PObj(nil)^.Native), jDX);
          { MapIterInit's: the map, its entry list (marked iterated), index 0, the map's clear count, kind 7 }
          MovRM(jDX, jBX, B * 8);
          MovMR(jDI, PtrInt(@PObj(nil)^.Aux1), jDX);
          MovRM(jCX, jAX, PtrInt(@PObj(nil)^.Aux1));
          MovMR(jDI, PtrInt(@PObj(nil)^.Aux2), jCX);
          AluRR($31, jCX, jR13, True);
          JRex(False, 0, 0, jCX); JB($80); JMem(1, jCX, PtrInt(@PValueArray(nil)^.Hdr.Extra)); JB(MEL_ITERATED);   { or byte [rcx + Extra], 1 }
          Mov32RM(jDX, jAX, PtrInt(@PObj(nil)^.Pad));
          ShiftRI(4, jDX, 32, True);
          MovRI(jCX, (QWord(okIterator) shl 16) or (QWord(7) shl 24));
          AluRR($09, jDX, jCX, True);
          MovMR(jDI, PtrInt(@PObj(nil)^.InlineCap), jDX);
          AluRR($31, jDI, jR13, True);
          MovMR(jBX, A * 8, jDI);
          MovRVar(jDX, JitVarMapIterNext);
          MovMR(jBX, (A + 1) * 8, jDX);
        end;
        PatchHere(LDn0);
      end;
    opForIn, opIn, opArrPush, opArrHole, opClose, opToStr, opRegExp, opPrivIn:
      EmitHelper(@JH_Misc, PC, I);
    opGetPriv, opSetPriv:
      begin
        { the site's cache (TPrivCache): the receiver's shape and the private name, an inline or an overflow slot;
          else JH_PrivC, which fills it }
        LA := Ord(Op = opGetPriv);
        MovRI(jSI, QWord(PtrUInt(JitNewPrivCache)));
        MovRM(jAX, jBX, IfThen(LA = 1, B, A) * 8);
        AluRR($31, jAX, jR13, True);
        MovRR(jDX, jAX);
        ShiftRI(5, jDX, 48, True);
        L1 := JccFwd(ccNE);
        CmpBMI(jAX, 4, ckObject);
        L2 := JccFwd(ccNE);
        MovRM(jDX, jSI, PtrInt(@PPrivCache(nil)^.Shape));
        CmpRM(jDX, jAX, PtrInt(@PObj(nil)^.Shape));
        L3 := JccFwd(ccNE);
        MovRM(jDX, jBX, CU * 8);
        CmpRM(jDX, jSI, PtrInt(@PPrivCache(nil)^.Key));
        L4 := JccFwd(ccNE);
        Mov32RM(jDX, jSI, PtrInt(@PPrivCache(nil)^.Slot));
        MovzxWRM(jCX, jAX, PtrInt(@PObj(nil)^.InlineCap));
        AluRR($39, jDX, jCX, False);
        L5 := JccFwd(ccAE);
        if LA = 1 then
        begin
          MovRMIdx(jAX, jAX, jDX, PtrInt(@PObj(nil)^.Slots));
          MovMR(jBX, A * 8, jAX);
        end
        else
        begin
          MovRM(jCX, jBX, B * 8);
          MovMRIdx(jAX, jDX, PtrInt(@PObj(nil)^.Slots), jCX);
          Barrier(jAX, jCX);
        end;
        L6 := JmpFwd;
        PatchHere(L5);
        AluRR($29, jDX, jCX, False);                               { sub edx, ecx: the overflow index }
        MovRM(jAX, jAX, PtrInt(@PObj(nil)^.Overflow));
        if LA = 1 then
        begin
          MovRMIdx(jAX, jAX, jDX, PtrInt(@PValueArray(nil)^.Data));
          MovMR(jBX, A * 8, jAX);
        end
        else
        begin
          MovRM(jCX, jBX, B * 8);
          MovMRIdx(jAX, jDX, PtrInt(@PValueArray(nil)^.Data), jCX);
          Barrier(jAX, jCX);
        end;
        LS := JmpFwd;
        PatchHere(L1); PatchHere(L2); PatchHere(L3); PatchHere(L4);
        JRex(False, 0, 0, jR12); JB($C7); JMem(0, jR12, PtrInt(@PFrame(nil)^.PC)); JD(Cardinal(PC + 1));
        MovRR(jDI, jR12);
        MovRR(jDX, jSI);
        MovRI(jSI, I);
        CallAbs(@JH_PrivC);
        JB($84); JB($C0);                                          { test al, al }
        JccThrow(ccE);
        PatchHere(L6); PatchHere(LS);
      end;
    opNewArr:
      if GCStress or (B > 12) or (EmptyShapeForArray = nil) then EmitHelper(@JH_Misc, PC, I)
      else
      begin
        { an array literal of B elements (R[C] up), as NewArray makes it: the array object (no inline slots) and
          its elements (capacity Max(B, 4), length B, the rest undefined) bumped from the nursery together (full,
          or more than one realm: JH_Misc's, cold) }
        CC := Max(B, 4);
        CmpVar8I(JitVarMultiRealm, 0);
        L1 := JccFwd(ccNE);
        MovRVar(jAX, JitVarNurseryTop);
        LeaRM(jCX, jAX, 64 + 16 + CC * 8);
        MovRVar(jDX, JitVarNurseryLimit);
        AluRR($39, jCX, jDX, True);
        L2 := JccFwd(ccA);
        MovVarR(JitVarNurseryTop, jCX);
        { the object }
        MovRI(jDX, QWord(Cardinal(64)) or (QWord(ckObject) shl 32));
        MovMR(jAX, 0, jDX);
        MovRI(jDX, JitPin(EmptyShapeForArray));
        MovMR(jAX, PtrInt(@PObj(nil)^.Shape), jDX);
        LeaRM(jDX, jAX, 64);
        MovMR(jAX, PtrInt(@PObj(nil)^.Elements), jDX);
        AluRR($31, jDX, jDX, False);
        MovMR(jAX, PtrInt(@PObj(nil)^.Overflow), jDX);
        MovMR(jAX, PtrInt(@PObj(nil)^.Native), jDX);
        MovRI(jDX, QWord(okArray) shl 16);
        MovMR(jAX, PtrInt(@PObj(nil)^.InlineCap), jDX);
        MovRI(jDX, VUndefined);
        MovMR(jAX, PtrInt(@PObj(nil)^.Aux1), jDX);
        MovMR(jAX, PtrInt(@PObj(nil)^.Aux2), jDX);
        { its elements }
        MovRI(jDX, QWord(Cardinal(16 + CC * 8)) or (QWord(ckValueArray) shl 32));
        MovMR(jAX, 64, jDX);
        MovRI(jDX, QWord(Cardinal(CC)) or (QWord(Cardinal(B)) shl 32));
        MovMR(jAX, 64 + PtrInt(@PValueArray(nil)^.Cap), jDX);
        for L3 := 0 to B - 1 do
        begin
          MovRM(jDX, jBX, (C + L3) * 8);
          MovMR(jAX, 64 + PtrInt(@PValueArray(nil)^.Data) + L3 * 8, jDX);
        end;
        if B < CC then
        begin
          MovRI(jDX, VUndefined);
          for L3 := B to CC - 1 do MovMR(jAX, 64 + PtrInt(@PValueArray(nil)^.Data) + L3 * 8, jDX);
        end;
        AluRR($31, jAX, jR13, True);
        MovMR(jBX, A * 8, jAX);
        Saved := JitSlow;
        JitSlow := @JH_Misc;
        DeferCold(7, PC, I, A, 0, [L1, L2]);
        JitSlow := Saved;
      end;
    opBitAnd, opBitOr, opBitXor, opShl:
      begin
        MovRM(jAX, jBX, B * 8);
        ToInt32Of(jAX, PC);
        MovRR(jR9, jAX);
        MovRM(jCX, jBX, CU * 8);
        ToInt32Of(jCX, PC);
        MovRR(jAX, jR9);
        case Op of
          opBitAnd: AluRR($21, jAX, jCX, False);
          opBitOr: AluRR($09, jAX, jCX, False);
          opBitXor: AluRR($31, jAX, jCX, False);
        else begin JB($D3); JB($E0); end;                  { shl eax, cl }
        end;
        JRex(False, jAX, 0, jAX); JB($8B); JModRR(jAX, jAX); { mov eax, eax }
        StoreInt(A);
      end;
    opDiv:
      begin
        MovRM(jAX, jBX, B * 8);
        MovRM(jCX, jBX, CU * 8);
        ToXmm(0, jAX, PC);
        ToXmm(1, jCX, PC);
        SseRR($F2, $5E, 0, 1);                              { divsd }
        StoreNumber(A);
      end;
    opMod:
      begin
        { a non-negative int by a positive one; the rest JH_Arith's }
        MovRM(jAX, jBX, B * 8);
        MovRM(jCX, jBX, CU * 8);
        TagOf(jDX, jAX);
        AluRI(7, jDX, TAG_INT_HI, False);
        JccExit(ccNE, PC);
        TagOf(jDX, jCX);
        AluRI(7, jDX, TAG_INT_HI, False);
        JccExit(ccNE, PC);
        AluRR($85, jAX, jAX, False);
        JccExit(ccS, PC);
        AluRR($85, jCX, jCX, False);
        JccExit(ccLE, PC);
        AluRR($31, jDX, jDX, False);                        { xor edx, edx }
        JB($F7); JB($F1);                                   { div ecx }
        JRex(False, jAX, 0, jDX); JB($8B); JModRR(jAX, jDX);  { mov eax, edx }
        StoreInt(A);
      end;
    opJNotArrIdx:
      begin
        { ArrDestrOk reads and calls nothing that runs code or allocates }
        MovRM(jDI, jBX, A * 8);
        MovRI(jSI, B);
        CallAbs(@ArrDestrOk);
        JB($84); JB($C0);                                { test al, al }
        JccPC(ccE, PC + 1 + C);
      end;
    opJUndef, opJNotUndef, opJNullish, opJNotNullish:
      begin
        MovRM(jAX, jBX, A * 8);
        MovRI(jCX, VUndefined);
        AluRR($39, jAX, jCX, True);
        case Op of
          opJUndef: JccPC(ccE, PC + 1 + C);
          opJNotUndef: JccPC(ccNE, PC + 1 + C);
          opJNullish:
            begin
              JccPC(ccE, PC + 1 + C);
              MovRI(jCX, VNull);
              AluRR($39, jAX, jCX, True);
              JccPC(ccE, PC + 1 + C);
            end;
        else
          begin
            L1 := JccFwd(ccE);
            MovRI(jCX, VNull);
            AluRR($39, jAX, jCX, True);
            JccPC(ccNE, PC + 1 + C);
            PatchHere(L1);
          end;
        end;
      end;
    opHasGlobalRef:
      begin
        { an own property of the global object in the shape the cache holds; anything else the helper's }
        IC := @T^.ICs[CU];
        LeaRM(jSI, jR14, PtrInt(PtrUInt(IC) - PtrUInt(@T^.ICs[0])));
        MovRVar(jAX, JitVarGlobalObj);
        AluRR($31, jAX, jR13, True);
        MovRM(jDX, jSI, PtrInt(@PPropIC(nil)^.Shape));
        CmpRM(jDX, jAX, PtrInt(@PObj(nil)^.Shape));
        JccExit(ccNE, PC);
        MovRI(jAX, VTrue);
        MovMR(jBX, A * 8, jAX);
      end;
    opGetGlobal, opSetGlobal, opSetGlobalRef:
      begin
        if Op = opSetGlobalRef then
        begin
          { a name opHasGlobalRef did not find is the helper's }
          MovRI(jAX, VTrue);
          CmpRM(jAX, jBX, B * 8);
          JccExit(ccNE, PC);
        end;
        { a data property of the global object in the IC's shape (an inline or an overflow slot), or a global
          lexical binding whose index the IC holds (Shape nil, Depth -2 - the index; a store's only when not
          const) outside its TDZ (its cell made, the value not the hole); anything else the helper's }
        IC := @T^.ICs[CU];
        LeaRM(jSI, jR14, PtrInt(PtrUInt(IC) - PtrUInt(@T^.ICs[0])));
        MovRVar(jAX, JitVarGlobalObj);
        AluRR($31, jAX, jR13, True);
        MovRM(jDX, jSI, PtrInt(@PPropIC(nil)^.Shape));
        CmpRM(jDX, jAX, PtrInt(@PObj(nil)^.Shape));
        L1 := JccFwd(ccNE);
        Mov32RM(jDX, jSI, PtrInt(@PPropIC(nil)^.Slot));
        MovzxWRM(jCX, jAX, PtrInt(@PObj(nil)^.InlineCap));
        AluRR($39, jDX, jCX, False);
        L2 := JccFwd(ccAE);
        if Op = opGetGlobal then MovRMIdx(jAX, jAX, jDX, PtrInt(@PObj(nil)^.Slots))
        else
        begin
          MovRM(jCX, jBX, A * 8);
          MovMRIdx(jAX, jDX, PtrInt(@PObj(nil)^.Slots), jCX);
          Barrier(jAX, jCX);
        end;
        L3 := JmpFwd;
        PatchHere(L2);
        AluRR($29, jDX, jCX, False);                               { sub edx, ecx: the overflow index }
        MovRM(jAX, jAX, PtrInt(@PObj(nil)^.Overflow));
        if Op = opGetGlobal then MovRMIdx(jAX, jAX, jDX, PtrInt(@PValueArray(nil)^.Data))
        else
        begin
          MovRM(jCX, jBX, A * 8);
          MovMRIdx(jAX, jDX, PtrInt(@PValueArray(nil)^.Data), jCX);
          Barrier(jAX, jCX);
        end;
        L4 := JmpFwd;
        PatchHere(L1);
        Mov32RM(jDX, jSI, PtrInt(@PPropIC(nil)^.Depth));
        AluRI(7, jDX, -2, False);
        JccExit(ccG, PC);
        CmpVar8I(JitVarMultiRealm, 0);
        JccExit(ccNE, PC);
        JRex(False, 0, 0, jDX); JB($F7); JModRR(3, jDX);           { neg edx: the index + 2 }
        MovRVar(jCX, JitVarGLexCells);
        MovRMIdx(jAX, jCX, jDX, -16);
        MovRI(jCX, VUndefined);
        AluRR($39, jAX, jCX, True);
        JccExit(ccE, PC);
        AluRR($31, jAX, jR13, True);                               { the cell }
        MovRI(jR11, VHole);
        MovRM(jDX, jAX, PtrInt(@PUpval(nil)^.StackIndex));
        AluRR($85, jDX, jDX, True);
        L5 := JccFwd(ccS);
        MovRVar(jR8, JitVarVStack);
        MovRMIdx(jR10, jR8, jDX, 0);
        AluRR($39, jR10, jR11, True);
        JccExit(ccE, PC);
        if Op = opGetGlobal then MovRR(jAX, jR10)
        else
        begin
          MovRM(jCX, jBX, A * 8);
          MovMRIdx(jR8, jDX, 0, jCX);
        end;
        L6 := JmpFwd;
        PatchHere(L5);
        MovRM(jR10, jAX, PtrInt(@PUpval(nil)^.Value));
        AluRR($39, jR10, jR11, True);
        JccExit(ccE, PC);
        if Op = opGetGlobal then MovRR(jAX, jR10)
        else
        begin
          MovRM(jCX, jBX, A * 8);
          MovMR(jAX, PtrInt(@PUpval(nil)^.Value), jCX);
          Barrier(jAX, jCX);
        end;
        PatchHere(L3); PatchHere(L4); PatchHere(L6);
        if Op = opGetGlobal then MovMR(jBX, A * 8, jAX);
      end;
    opTypeofGlobal: EmitHelper(@JH_GetGlobal, PC, I);
    opClosure: EmitHelper(@JH_Alloc, PC, I);
    opTypeof:
      begin
        { the result's atom (atoms never move): numbers, undefined (and the hole), null, booleans, strings,
          objects by kind here; a proxy, an [[IsHTMLDDA]] object, a symbol or a BigInt JH_Alloc's (cold) }
        MovRM(jAX, jBX, B * 8);
        MovRI(jCX, DOUBLE_LIMIT); AluRR($39, jAX, jCX, True); JNum1 := JccFwd(ccB);
        TagOf(jDX, jAX);
        AluRI(7, jDX, TAG_INT_HI, False); JNum2 := JccFwd(ccE);
        MovRI(jCX, VUndefined); AluRR($39, jAX, jCX, True); JUnd1 := JccFwd(ccE);
        MovRI(jCX, VHole); AluRR($39, jAX, jCX, True); JUnd2 := JccFwd(ccE);
        MovRI(jCX, VNull); AluRR($39, jAX, jCX, True); JObj1 := JccFwd(ccE);
        MovRI(jCX, VTrue); AluRR($39, jAX, jCX, True); JBool1 := JccFwd(ccE);
        MovRI(jCX, VFalse); AluRR($39, jAX, jCX, True); JBool2 := JccFwd(ccE);
        AluRI(7, jDX, TAG_PTR_HI, False); L1 := JccFwd(ccNE);
        AluRR($31, jAX, jR13, True);
        CmpBMI(jAX, 4, ckString); JStr := JccFwd(ccE);
        CmpBMI(jAX, 4, ckObject); L2 := JccFwd(ccNE);
        TestBMI(jAX, 5, cfEmulatesUndefined); L3 := JccFwd(ccNE);
        MovzxBRM(jDX, jAX, PtrInt(@PObj(nil)^.OKind));
        AluRI(7, jDX, okProxy, False); L4 := JccFwd(ccE);
        AluRI(5, jDX, okFunction, False);                         { sub edx, okFunction }
        AluRI(7, jDX, okBound - okFunction, False); JFn := JccFwd(ccBE);
        JObj2 := JmpFwd;
        { the rest: JH_Alloc }
        Saved := JitSlow;
        JitSlow := @JH_Alloc;
        DeferCold(7, PC, I, A, 0, [L1, L2, L3, L4]);
        JitSlow := Saved;
        PatchHere(JNum1); PatchHere(JNum2); MovRI(jAX, TypeofValue(MkInt(0))); LS := JmpFwd;
        PatchHere(JUnd1); PatchHere(JUnd2); MovRI(jAX, TypeofValue(VUndefined)); LA := JmpFwd;
        PatchHere(JObj1); PatchHere(JObj2); MovRI(jAX, TypeofValue(VNull)); CC := JmpFwd;
        PatchHere(JBool1); PatchHere(JBool2); MovRI(jAX, TypeofValue(VTrue)); L5 := JmpFwd;
        PatchHere(JStr); MovRI(jAX, TypeofValue(MkPtr(AtomOf('a')))); L6 := JmpFwd;
        PatchHere(JFn); MovRI(jAX, TypeofValue(FunctionProto));
        PatchHere(LS); PatchHere(LA); PatchHere(CC); PatchHere(L5); PatchHere(L6);
        MovMR(jBX, A * 8, jAX);
      end;
    opNewObj:
      if GCStress or MultiRealm or (Max(4, Integer(CU)) > 16) or (RootShapeFor(ObjectProto) = nil) then
        EmitHelper(@JH_Alloc, PC, I)
      else
      begin
        { a plain object of Max(4, N) inline slots and the object prototype's root shape, bumped from the
          nursery (full, or more than one realm: JH_Alloc's, cold) }
        C := Max(4, Integer(CU));
        CmpVar8I(JitVarMultiRealm, 0);
        L1 := JccFwd(ccNE);
        MovRVar(jAX, JitVarNurseryTop);
        LeaRM(jCX, jAX, 64 + C * 8);
        MovRVar(jDX, JitVarNurseryLimit);
        AluRR($39, jCX, jDX, True);
        L2 := JccFwd(ccA);
        MovVarR(JitVarNurseryTop, jCX);
        MovRI(jDX, QWord(Cardinal(64 + C * 8)) or (QWord(ckObject) shl 32));
        MovMR(jAX, 0, jDX);
        MovRI(jDX, JitPin(RootShapeFor(ObjectProto)));
        MovMR(jAX, PtrInt(@PObj(nil)^.Shape), jDX);
        AluRR($31, jDX, jDX, False);
        MovMR(jAX, PtrInt(@PObj(nil)^.Elements), jDX);
        MovMR(jAX, PtrInt(@PObj(nil)^.Overflow), jDX);
        MovMR(jAX, PtrInt(@PObj(nil)^.Native), jDX);
        MovRI(jDX, QWord(Cardinal(C)) or (QWord(okPlain) shl 16));
        MovMR(jAX, PtrInt(@PObj(nil)^.InlineCap), jDX);
        MovRI(jDX, VUndefined);
        MovMR(jAX, PtrInt(@PObj(nil)^.Aux1), jDX);
        MovMR(jAX, PtrInt(@PObj(nil)^.Aux2), jDX);
        for L3 := 0 to C - 1 do MovMR(jAX, PtrInt(@PObj(nil)^.Slots) + L3 * 8, jDX);
        AluRR($31, jAX, jR13, True);
        MovMR(jBX, A * 8, jAX);
        Saved := JitSlow;
        JitSlow := @JH_Alloc;
        DeferCold(7, PC, I, A, 0, [L1, L2]);
        JitSlow := Saved;
      end;
    opDefProp:
      begin
        { the site's cache (TDefCache): the receiver's shape, an inline slot, the new shape; else JH_DefPropC
          (cold), which fills it }
        if JitDefCacheCount >= Length(JitDefCaches) then SetLength(JitDefCaches, JitDefCacheCount * 2 + 16);
        JitDefCaches[JitDefCacheCount] := JitNewDefCache;
        MovRM(jAX, jBX, A * 8);
        AluRR($31, jAX, jR13, True);
        MovRR(jDX, jAX);
        ShiftRI(5, jDX, 48, True);
        L1 := JccFwd(ccNE);
        MovRI(jSI, QWord(PtrUInt(JitDefCaches[JitDefCacheCount])));
        MovRM(jDX, jSI, PtrInt(@PDefCache(nil)^.Shape));
        CmpRM(jDX, jAX, PtrInt(@PObj(nil)^.Shape));
        L2 := JccFwd(ccNE);
        Mov32RM(jDX, jSI, PtrInt(@PDefCache(nil)^.Slot));
        MovzxWRM(jCX, jAX, PtrInt(@PObj(nil)^.InlineCap));
        AluRR($39, jDX, jCX, False);
        L3 := JccFwd(ccAE);
        MovRM(jCX, jSI, PtrInt(@PDefCache(nil)^.NewShape));
        AluRR($85, jCX, jCX, True);
        L4 := JccFwd(ccE);
        MovMR(jAX, PtrInt(@PObj(nil)^.Shape), jCX);
        PatchHere(L4);
        MovRM(jCX, jBX, B * 8);
        MovMRIdx(jAX, jDX, PtrInt(@PObj(nil)^.Slots), jCX);
        Barrier(jAX, jCX);
        DeferCold(8, PC, I, A, JitDefCacheCount, [L1, L2, L3]);
        Inc(JitDefCacheCount);
      end;
    opNot:
      begin
        { true, false, undefined, null, ints, objects (not [[IsHTMLDDA]]) and strings decided here; anything else
          ToBool's (it calls nothing) }
        MovRM(jAX, jBX, B * 8);
        MovRI(jCX, VFalse); AluRR($39, jAX, jCX, True); L1 := JccFwd(ccE);
        MovRI(jCX, VTrue); AluRR($39, jAX, jCX, True); L2 := JccFwd(ccE);
        MovRI(jCX, VUndefined); AluRR($39, jAX, jCX, True); L3 := JccFwd(ccE);
        MovRI(jCX, VNull); AluRR($39, jAX, jCX, True); L4 := JccFwd(ccE);
        TagOf(jDX, jAX);
        AluRI(7, jDX, TAG_INT_HI, False);
        L5 := JccFwd(ccNE);
        AluRR($85, jAX, jAX, False);
        L6 := JccFwd(ccE);                                   { 0: !0 is true }
        LS := JmpFwd;                                        { else false }
        PatchHere(L5);
        AluRI(7, jDX, TAG_PTR_HI, False);
        L5 := JccFwd(ccNE);
        MovRR(jCX, jAX);
        AluRR($31, jCX, jR13, True);
        CmpBMI(jCX, 4, ckObject);
        LA := JccFwd(ccNE);
        TestBMI(jCX, 5, cfEmulatesUndefined);
        CC := JccFwd(ccNE);
        JmpFixFalse := JmpFwd;                               { an object: false }
        PatchHere(LA);
        CmpBMI(jCX, 4, ckString);
        LA := JccFwd(ccNE);
        Mov32RM(jDX, jCX, PtrInt(@PStr(nil)^.Len));
        AluRR($85, jDX, jDX, False);
        JmpFixTrue := JccFwd(ccE);                           { the empty string: true }
        JmpFixFalse2 := JmpFwd;
        PatchHere(L5); PatchHere(LA); PatchHere(CC);
        MovRR(jDI, jAX);
        CallAbs(@JH_ToBool);
        JB($84); JB($C0);                                    { test al, al }
        JmpFixTrue2 := JccFwd(ccE);
        { false }
        PatchHere(L2); PatchHere(LS); PatchHere(JmpFixFalse); PatchHere(JmpFixFalse2);
        MovRI(jAX, VFalse);
        L5 := JmpFwd;
        PatchHere(L1); PatchHere(L3); PatchHere(L4); PatchHere(L6); PatchHere(JmpFixTrue); PatchHere(JmpFixTrue2);
        MovRI(jAX, VTrue);
        PatchHere(L5);
        MovMR(jBX, A * 8, jAX);
      end;
    opIterNext:
      begin
        { an array iterator's step (as FastLoop's): the element in R[A], the index on; a generator with the
          intrinsic next is JitGenStep's, as JH_IterNext's; the end of the array or a hole are the interpreter's }
        { with its once bit set (JitIterOnceD), a generator's: past what cannot change about it }
        Once := (JitIterOnceD >= 0) and (JitPairPC <> PC);
        Quiet := Once and JitIterQuiet and (JitIterClearD >= 0);
        LFast := -1;
        LNoTpl := -1;
        LCtr := -1;
        Ctr := nil;
        if Quiet and (JitIterGen <> nil) then Ctr := JitIterCtr(JitIterGen, JitIterY);
        if Once then
        begin
          TestBMI(jSP, JitIterOnceD, JitIterOnceM);
          LFull := JccFwd(ccE);
          MovRM(jAX, jBX, B * 8);
          AluRR($31, jAX, jR13, True);
          LFast := JmpFwd;
          PatchHere(LFull);
        end;
        MovRM(jAX, jBX, B * 8);
        UntagPtr(jAX, PC);
        MovzxBRM(jDX, jAX, 4);
        AluRI(7, jDX, ckObject, False);
        JccExit(ccNE, PC);
        MovzxBRM(jDX, jAX, PtrInt(@PObj(nil)^.OKind));
        AluRI(7, jDX, okIterator, False);
        L5 := JccFwd(ccNE);
        if JitPairPC = PC then
        begin
          { JH_IterNextPair's step in line: a Map's entries iterator (kind 7) with the intrinsic next, no clear since
            its last step and its list not moved; past the end the iterator let go and the jump taken, else
            ArrDestrIntact (the destructuring's intrinsics) asked and the entry put into the destructuring's
            registers, on at PC + 6. Anything else, or ArrDestrIntact false, the helper's, before any write but
            the iterator's own index moved to the entry found, where its next step finds it again }
          MovzxBRM(jDX, jAX, PtrInt(@PObj(nil)^.OFlags));
          AluRI(7, jDX, 7, False);
          LMap := JccFwd(ccNE);
          { a counted run's step is the generic one: the destructuring's instructions run and are charged one by one }
          JitCmpInstrCounted;
          LMapC := JccFwd(ccNE);
          MovRM(jCX, jBX, (B + 1) * 8);
          MovRVar(jDX, JitVarMapIterNext);
          AluRR($39, jCX, jDX, True);
          JccExit(ccNE, PC);
          MovRM(jCX, jAX, PtrInt(@PObj(nil)^.Aux1));
          MovRI(jDX, VUndefined);
          AluRR($39, jCX, jDX, True);
          LDn0 := JccFwd(ccE);
          AluRR($31, jCX, jR13, True);                                  { the Map }
          Mov32RM(jDX, jAX, PtrInt(@PObj(nil)^.Pad));
          Cmp32RM(jDX, jCX, PtrInt(@PObj(nil)^.Pad));
          JccExit(ccNE, PC);
          MovRM(jSI, jAX, PtrInt(@PObj(nil)^.Aux2));
          AluRR($31, jSI, jR13, True);                                  { its entries }
          TestBMI(jSI, PtrInt(@PValueArray(nil)^.Hdr.Extra), MEL_FORWARD);
          JccExit(ccNE, PC);
          Mov32RM(jDX, jAX, PtrInt(@PObj(nil)^.Native));                { the index }
          MovRI(jR8, VHole);
          LLoop := JitLen;
          Cmp32RM(jDX, jSI, PtrInt(@PValueArray(nil)^.Len));
          LDn1 := JccFwd(ccGE);
          MovRMIdx(jDI, jSI, jDX, PtrInt(@PValueArray(nil)^.Data));
          AluRR($39, jDI, jR8, True);
          LFound := JccFwd(ccNE);
          AluRI(0, jDX, 2, False);
          JB($E9); JD(Cardinal(LLoop - (JitLen + 4)));                  { jmp the loop }
          PatchHere(LFound);
          MovMR(jAX, PtrInt(@PObj(nil)^.Native), jDX);
          CallAbs(@ArrDestrIntact);
          JB($84); JB($C0);                                             { test al, al }
          JccExit(ccE, PC);
          MovRM(jAX, jBX, B * 8);
          AluRR($31, jAX, jR13, True);
          Mov32RM(jDX, jAX, PtrInt(@PObj(nil)^.Native));
          MovRM(jSI, jAX, PtrInt(@PObj(nil)^.Aux2));
          AluRR($31, jSI, jR13, True);
          MovRR(jCX, jDX);
          AluRI(0, jCX, 2, True);
          MovMR(jAX, PtrInt(@PObj(nil)^.Native), jCX);
          TR := InsA(T^.Code[PC + 2]); KR := InsA(T^.Code[PC + 3]); VR := InsA(T^.Code[PC + 5]);
          MovRMIdx(jDI, jSI, jDX, PtrInt(@PValueArray(nil)^.Data));
          MovMR(jBX, KR * 8, jDI);
          MovRMIdx(jDI, jSI, jDX, PtrInt(@PValueArray(nil)^.Data) + 8);
          MovMR(jBX, VR * 8, jDI);
          MovRI(jDI, TAG_INT or 1);
          MovMR(jBX, TR * 8, jDI);
          JmpPC(PC + 6);
          { done: the iterator holds neither the Map nor its list, R[B] undefined, the loop's exit }
          PatchHere(LDn0); PatchHere(LDn1);
          MovRI(jDX, VUndefined);
          MovMR(jAX, PtrInt(@PObj(nil)^.Aux1), jDX);
          MovMR(jAX, PtrInt(@PObj(nil)^.Aux2), jDX);
          Mov64MI(jAX, PtrInt(@PObj(nil)^.Native), 0);
          MovMR(jBX, B * 8, jDX);
          JmpPC(PC + 1 + C);
          PatchHere(LMap); PatchHere(LMapC);
        end;
        MovzxBRM(jDX, jAX, PtrInt(@PObj(nil)^.OFlags));
        AluRR($85, jDX, jDX, False);
        JccExit(ccNE, PC);
        MovRM(jCX, jBX, (B + 1) * 8);
        MovRVar(jDX, JitVarArrayIterNext);
        AluRR($39, jCX, jDX, True);
        JccExit(ccNE, PC);
        MovRM(jCX, jAX, PtrInt(@PObj(nil)^.Aux1));
        UntagPtr(jCX, PC);
        MovzxBRM(jDX, jCX, 4);
        AluRI(7, jDX, ckObject, False);
        JccExit(ccNE, PC);
        MovzxBRM(jDX, jCX, PtrInt(@PObj(nil)^.OFlags));
        AluRI(4, jDX, 64, False);
        JccExit(ccNE, PC);
        MovzxBRM(jDX, jCX, PtrInt(@PObj(nil)^.OKind));
        AluRI(7, jDX, okArray, False);
        L1 := JccFwd(ccE);
        AluRI(7, jDX, okArguments, False);
        JccExit(ccNE, PC);
        PatchHere(L1);
        MovRM(jSI, jCX, PtrInt(@PObj(nil)^.Elements));
        AluRR($85, jSI, jSI, True);
        JccExit(ccE, PC);
        Mov32RM(jDX, jAX, PtrInt(@PObj(nil)^.Aux2));        { the index (an int) }
        Cmp32RM(jDX, jSI, PtrInt(@PValueArray(nil)^.Len));
        JccExit(ccAE, PC);
        MovRMIdx(jDI, jSI, jDX, PtrInt(@PValueArray(nil)^.Data));
        MovRI(jCX, VHole);
        AluRR($39, jDI, jCX, True);
        JccExit(ccE, PC);
        MovMR(jBX, A * 8, jDI);
        AluRI(0, jDX, 1, False);
        MovRI(jCX, TAG_INT);
        AluRR($09, jDX, jCX, True);
        MovMR(jAX, PtrInt(@PObj(nil)^.Aux2), jDX);
        L6 := JmpFwd;
        { the generator (JH_IterNext's test): JitGenStep's 0 the value in R[A], 1 done (the jump), -1 a throw, 2
          not stepped (the helper's) }
        PatchHere(L5);
        AluRI(7, jDX, okGenerator, False);
        JccExit(ccNE, PC);
        if Once then
        begin
          { what cannot change: its next, its template (JitIterGen's, else LNoTpl), then the bit set }
          MovRM(jCX, jBX, (B + 1) * 8);
          MovRVar(jDX, JitVarGenNext);
          AluRR($39, jCX, jDX, True);
          JccExit(ccNE, PC);
          if JitIterGen <> nil then
          begin
            MovRI(jR11, PTR_MASK);
            MovRM(jCX, jAX, PtrInt(@PObj(nil)^.Aux1));
            AluRR($21, jCX, jR11, True);
            MovRM(jCX, jCX, PtrInt(@PObj(nil)^.Native));
            MovRI(jDX, QWord(PtrUInt(JitIterGen)));
            AluRR($39, jCX, jDX, True);
            LNoTpl := JccFwd(ccNE);
          end;
          { (a quiet loop's: the generator's state, the realm flag and the bail counter too; LCtr past the limit,
            the stub's step) }
          if Quiet then
          begin
            MovzxBRM(jDX, jAX, PtrInt(@PObj(nil)^.OFlags));
            AluRI(7, jDX, 1, False);
            JccExit(ccA, PC);
            CmpVar8I(JitVarMultiRealm, 0);
            JccExit(ccNE, PC);
            if Ctr <> nil then
            begin
              MovRI(jCX, QWord(PtrUInt(Ctr)));
              JB($81); JMem(7, jCX, 0); JD(JIT_DIRECT_LIMIT);                 { cmp dword [rcx], LIMIT }
              LCtr := JccFwd(ccAE);
            end;
          end;
          JRex(False, 0, 0, jSP); JB($80); JMem(1, jSP, JitIterOnceD); JB(JitIterOnceM);   { or byte [rsp + D], M }
          { (a quiet loop's goes to the step's copy with no checks when it has one, below) }
          if not Quiet then PatchHere(LFast);
        end;
        if not Quiet then
        begin
          MovzxBRM(jDX, jAX, PtrInt(@PObj(nil)^.OFlags));
          AluRI(7, jDX, 1, False);
          JccExit(ccA, PC);
          if not Once then
          begin
            MovRM(jCX, jBX, (B + 1) * 8);
            MovRVar(jDX, JitVarGenNext);
            AluRR($39, jCX, jDX, True);
            JccExit(ccNE, PC);
          end;
          CmpVar8I(JitVarMultiRealm, 0);
          JccExit(ccNE, PC);
        end;
        { a generator of the template the optimizing tier saw here: its step inline (JitInlineGenStep), the stub's
          step for anything else }
        NAft := 0;
        StepAt := JitLen;
        OnceAt := -1;
        if Quiet then
          InlOk := (JitIterGen <> nil) and JitInlineGenStep(JitIterGen, JitIterY, A, False, False, @OnceAt)
        else
          InlOk := (JitIterGen <> nil) and JitInlineGenStep(JitIterGen, JitIterY, A, not Once, True, nil);
        if Quiet then
          if InlOk and (OnceAt >= 0) then PCardinal(@JitBuf[LFast])^ := Cardinal(OnceAt - (LFast + 4))
          else PCardinal(@JitBuf[LFast])^ := Cardinal(StepAt - (LFast + 4));
        { another template (no bit set): the checks it skipped, then the stub's step }
        if LNoTpl >= 0 then
        begin
          LJ := JmpFwd;
          PatchHere(LNoTpl);
          MovzxBRM(jDX, jAX, PtrInt(@PObj(nil)^.OFlags));
          AluRI(7, jDX, 1, False);
          JccExit(ccA, PC);
          CmpVar8I(JitVarMultiRealm, 0);
          JccExit(ccNE, PC);
          PatchHere(LJ);
        end;
        if InlOk then
        begin
          for K := 0 to JitIGFixN - 1 do PatchHere(JitIGFix[K]);
          NAft := JitIGAftN;
        end;
        if LCtr >= 0 then PatchHere(LCtr);
        { (the stub's step can run any code: its loop's once bits checked again after it) }
        if JitIterClearD >= 0 then Mov64MI(jSP, JitIterClearD, 0);
        JRex(False, 0, 0, jR12); JB($C7); JMem(0, jR12, PtrInt(@PFrame(nil)^.PC)); JD(Cardinal(PC + 1));
        MovRR(jDI, jR12);
        MovRI(jSI, Cardinal(A));
        MovRI(jDX, Cardinal(B));
        MovRM(jCX, jBX, B * 8);
        if JitGenStepStub <> nil then CallAbs(JitGenStepStub) else CallAbs(@JitGenStep);
        AluRI(7, jAX, 2, False);
        JccExit(ccE, PC);
        AluRR($85, jAX, jAX, False);
        JccThrow(ccS);
        JccPC(ccNE, PC + 1 + C);
        PatchHere(L6);
        for K := 0 to NAft - 1 do PatchHere(JitIGAft[K]);
      end;
    opNew:
      begin
        { Fr^.PC past it, then JitNewStub (XJitNew past its fast case): 0 done, 1 the interpreter's, -1 a throw }
        JRex(False, 0, 0, jR12); JB($C7); JMem(0, jR12, PtrInt(@PFrame(nil)^.PC)); JD(Cardinal(PC + 1));
        MovRI(jCX, Cardinal(A));
        MovRI(jDX, Cardinal(B));
        CallAbs(JitNewStub);
        AluRR($85, jAX, jAX, False);
        L1 := JccFwd(ccE);
        AluRI(7, jAX, 1, False);
        JccExit(ccE, PC);
        JccThrow(ccNE);
        PatchHere(L1);
      end;
    opRet, opRetUndef:
      begin
        { a generator's completion is the interpreter's }
        if T^.IsGenerator then
        begin
          JmpExit(PC);
          JitTaken := False;
          Exit;
        end;
        { only in a frame XJitCall pushed (ebp bit 0): XJitRet, then -2 to it; otherwise the interpreter's }
        JB($F7); JB($C5); JD(1);                { test ebp, 1 }
        JccExit(ccE, PC);
        if Op = opRet then MovRM(jSI, jBX, A * 8) else MovRI(jSI, VUndefined);
        if T^.IsDerived and T^.IsClassCtor then
        begin
          { (its throw allocates the error: the frame's PC past the return, as every helper that can collect) }
          Mov32MI(jR12, PtrInt(@PFrame(nil)^.PC), Cardinal(PC + 1));
          MovRR(jDI, jR12);
          CallAbs(@XJitRetCtor);
          JB($84); JB($C0);                     { test al, al }
          JccThrow(ccE);
        end
        else if T^.NoCaptures and T^.NoHandlers then
        begin
          { nothing to close, no handler of its own: the return inline (the caller restores StackTop) }
          CmpBMI(jR12, PtrInt(@PFrame(nil)^.Kind), 1);
          L1 := JccFwd(ccNE);
          TagOf(jDX, jSI);
          AluRI(7, jDX, TAG_PTR_HI, False);
          L2 := JccFwd(ccNE);
          MovRR(jCX, jSI);
          AluRR($31, jCX, jR13, True);
          CmpBMI(jCX, 4, ckObject);
          L3 := JccFwd(ccE);
          PatchHere(L2);
          MovRM(jSI, jBX, 0);              { a construction's non-object result: this }
          PatchHere(L3);
          PatchHere(L1);
          Mov32RVar(jCX, JitVarFrameTop);
          AluRI(5, jCX, 1, False);
          Mov32VarR(JitVarFrameTop, jCX);
          MovsxdRM(jDX, jR12, PtrInt(@PFrame(nil)^.RetIdx));
          MovRVar(jAX, JitVarVStack);
          MovMRIdx(jAX, jDX, 0, jSI);
        end
        else
        begin
          MovRR(jDI, jR12);
          CallAbs(@XJitRet);
        end;
        MovRI(jAX, $FFFFFFFE);
        JmpEpilogue;
      end;
    opGenStart:
      begin
        { in a frame XJitCall pushed (ebp bit 0): XJitGenStart, then -2 to it (the generator in RetIdx, the frame
          gone); otherwise the interpreter's. No entry here: the interpreter makes the generator itself }
        if not T^.IsAsync then
        begin
          JB($F7); JB($C5); JD(1);              { test ebp, 1 }
          JccExit(ccE, PC);
          MovRR(jDI, jR12);
          MovRI(jSI, Cardinal(PC + 1));
          CallAbs(@XJitGenStart);
          MovRI(jAX, $FFFFFFFE);
          JmpEpilogue;
        end
        else JmpExit(PC);
        JitTaken := False;
      end;
    opYield:
      begin
        JitYieldFast(T, PC, I);
        JitTaken := False;
      end;
    opYieldStar:
      JitYieldStar(T, PC, I);
  else
    begin
      JmpExit(PC);
      JitTaken := False;
    end;
  end;
end;

procedure JitInstr(T: PFuncTemplate; PC: Integer; I: QWord);
var K: Integer; Saved: Pointer;
begin
  Saved := JitSlow;
  case TOp(I and $FF) of
    opGetProp, opGetLength: JitSlow := @JH_GetProp;
    opGetGlobal: JitSlow := @JH_GetGlobal;
    opSetGlobal: JitSlow := @JH_SetGlobal;
    opHasGlobalRef: JitSlow := @JH_HasGlobalRef;
    opSetGlobalRef: JitSlow := @JH_SetGlobalRef;
    opSetProp: JitSlow := @JH_SetProp;
    opDefField: JitSlow := @JH_DefField;
    opGetElem: JitSlow := @JH_GetElem;
    opSetElem: JitSlow := @JH_SetElem;
    opAdd, opSub, opMul, opAddI, opSubI, opIncI, opBitAndI, opBitOrI, opBitXorI, opShlI, opShrI, opBitAnd, opBitOr,
    opBitXor, opShl, opDiv, opMod, opToNum, opToNumeric, opNeg, opBitNot, opShr, opUShr, opUShrI:
      JitSlow := @JH_Arith;
    opSEq, opSNe, opEq, opNe, opLt, opLe, opGt, opGe: JitSlow := @JH_Compare;
    opInstanceof: JitSlow := @JH_InstanceOf;
    opGetIter: JitSlow := @JH_GetIter;
    opTry: JitSlow := @JH_Try;
    opIterNext:
      begin
        if JitPairPC = PC then JitSlow := @JH_IterNextPair else JitSlow := @JH_IterNext;
        JitSlowJump := PC + 1 + Integer(SarInt64(Int64(I), 40));
      end;
    opJNLt, opJNLe, opJNGt, opJNGe, opJNSEq, opJSEq:
      begin
        JitSlow := @JH_JumpCmp;
        JitSlowJump := PC + 1 + Integer(SarInt64(Int64(I), 40));
      end;
  else JitSlow := nil;
  end;
  JitSlowCount := 0;
  JitInstr0(T, PC, I);
  if JitSlowCount > 0 then
  begin
    { the failed guards' block (the helper, then on to the next instruction), emitted past the code so the
      fast paths stay together }
    if JitDeferCount >= Length(JitDefer) then SetLength(JitDefer, JitDeferCount * 2 + 64);
    JitDefer[JitDeferCount].PC := PC;
    JitDefer[JitDeferCount].I := I;
    JitDefer[JitDeferCount].H := JitSlow;
    JitDefer[JitDeferCount].Jump := JitSlowJump;
    JitDefer[JitDeferCount].First := JitDeferJumpCount;
    JitDefer[JitDeferCount].Count := JitSlowCount;
    { (24: JH_IterNextPair's, its 3 on at PC + 6) }
    if (JitPairPC = PC) and (TOp(I and $FF) = opIterNext) then JitDefer[JitDeferCount].Kind := 24
    else JitDefer[JitDeferCount].Kind := 0;
    Inc(JitDeferCount);
    if JitDeferJumpCount + JitSlowCount > Length(JitDeferJumps) then
      SetLength(JitDeferJumps, (JitDeferJumpCount + JitSlowCount) * 2 + 256);
    for K := 0 to JitSlowCount - 1 do JitDeferJumps[JitDeferJumpCount + K] := JitSlowList[K];
    Inc(JitDeferJumpCount, JitSlowCount);
  end;
  JitSlowCount := 0;
  JitSlowJump := -1;
  JitSlow := Saved;
end;

{ CPUID: a core-serializing instruction (it discards the instructions this core fetched before it) }
procedure JitSerializeCore; assembler; nostackframe;
asm
  pushq %rbx
  xorl %eax, %eax
  cpuid
  popq %rbx
end;

{ Size writable bytes where code can name the thread's variables: within a signed 32-bit displacement of them. nil when
  there is no such place, and then the engine asks for none again (JitNoPlace). The kernel takes an address as a wish:
  it gives another one when that place is taken, which serves as well when it is near }
function JitMapNear(Size: PtrUInt): Pointer;
var Vars, Wish: PtrUInt; Step: Integer;
begin
  Result := nil;
  if JitNoPlace then Exit;
  Vars := JitVarBase;
  Wish := PtrUInt(JitNextCode);
  { past the last code; then down from the variables, where a stack or the program's heap does not grow; then up }
  for Step := 0 to 2 * JIT_NEAR_STEPS do
  begin
    if Step > 0 then
      if Step <= JIT_NEAR_STEPS then
      begin
        if Vars <= PtrUInt(Step + 1) * JIT_NEAR_STEP then Continue;
        Wish := (Vars - PtrUInt(Step) * JIT_NEAR_STEP) and not PtrUInt(JIT_PAGE - 1);
      end
      else Wish := (Vars + PtrUInt(Step - JIT_NEAR_STEPS) * JIT_NEAR_STEP) and not PtrUInt(JIT_PAGE - 1)
    else if Wish = 0 then Continue;
    { Linux may add execute permission to PROT_READ when READ_IMPLIES_EXEC is set. The copy needs only write. }
    Result := Fpmmap(Pointer(Wish), Size, PROT_WRITE, MAP_PRIVATE or MAP_ANONYMOUS, -1, 0);
    if Result = MAP_FAILED then Break;
    if Abs(PtrInt(PtrUInt(Result) - Vars)) <= JIT_NEAR then
    begin
      JitNextCode := Pointer((PtrUInt(Result) + Size + JIT_PAGE - 1) and not PtrUInt(JIT_PAGE - 1));
      Exit;
    end;
    Fpmunmap(Result, Size);
  end;
  JitNextCode := nil;
  JitNoPlace := True;
  Result := nil;
end;

{ makes the Size bytes at Code executable and read-only; False where the system does not allow that }
function JitSeal(Code: Pointer; Size: PtrUInt): Boolean;
begin
  Result := Fpmprotect(Code, Size, PROT_READ or PROT_EXEC) = 0;
end;

{ whether the engine has compiled code, or a place for the first of it }
function JitHasPlace: Boolean;
var Place: Pointer;
begin
  if (JitCodeMappingCount = 0) and not JitPlaceTried then
  begin
    JitPlaceTried := True;
    Place := JitMapNear(JIT_PAGE);
    if Place <> nil then
    begin
      if not JitSeal(Place, JIT_PAGE) then JitNoPlace := True;
      Fpmunmap(Place, JIT_PAGE);
      JitNextCode := Place;
    end;
  end;
  Result := (JitCodeMappingCount > 0) or not JitNoPlace;
end;

{ Each publication owns a mapping: fresh pages, or the spare that code nothing runs any more left (ReleaseScriptCode).
  The emitter writes into non-executable pages, seals them read-execute, then exposes the entry. A compiled template
  belongs to this engine, a shared stub to the thread (JitCompilerDone). Keep the existing core serialization before
  exposing a newly published entry, including between CPU cores. }
function JitPublish(AShared: Boolean): PByte;
var Code: Pointer; Size: PtrUInt; MappingIndex, MappingCapacity, K: Integer; Mapping: TJitCodeMapping; P: PLongInt;
begin
  Result := nil;
  if (JitLen <= 0) or (JitLen > JIT_MAX_CODE_BYTES) then Exit;
  if AShared and (JitStubMappingCount > High(JitStubMappings)) then Exit;
  Code := nil;
  Size := JitLen;
  { not a shared stub's: the stubs are the thread's and outlive this engine, which unmaps its spare when it ends }
  if not AShared and (JitSpareCode.Address <> nil) and (PtrUInt(JitLen) <= JitSpareCode.Size) then
  begin
    { write-only again: a page is never writable and executable at once }
    Code := JitSpareCode.Address;
    Size := JitSpareCode.Size;
    JitSpareCode.Address := nil;
    if Fpmprotect(Code, Size, PROT_WRITE) <> 0 then
    begin
      Fpmunmap(Code, Size);
      Code := nil;
      Size := JitLen;
    end;
  end;
  if Code = nil then Code := JitMapNear(Size);
  if Code = nil then Exit;
  { each threadvar's distance from the end of the instruction that names it }
  for K := 0 to JitVarRefCount - 1 do
  begin
    P := PLongInt(@JitBuf[JitVarRefs[K].At]);
    P^ := LongInt(PtrInt(JitVarBase) + P^ - PtrInt(PtrUInt(Code)) - JitVarRefs[K].Next);
  end;
  JitVarRefCount := 0;
  try
    Move(JitBuf[0], Code^, JitLen);
    if not JitSeal(Code, Size) then
    begin
      JitNoPlace := True;
      Exit;
    end;
    Mapping.Address := Code;
    Mapping.Size := Size;
    if AShared then
    begin
      JitStubMappings[JitStubMappingCount] := Mapping;
      Inc(JitStubMappingCount);
    end
    else
    begin
      MappingIndex := JitCodeMappingCount;
      MappingCapacity := Length(JitCodeMappings);
      if MappingIndex = MappingCapacity then SetLength(JitCodeMappings, MappingCapacity * 2 + 32);
      JitCodeMappings[MappingIndex] := Mapping;
      JitCodeMappingCount := MappingIndex + 1;
    end;
    JitSerializeCore;
    if JitSyncCore then Do_SysCall(syscall_nr_membarrier, MEMBARRIER_CMD_PRIVATE_EXPEDITED_SYNC_CORE, 0, 0);
    Result := Code;
  finally
    if Result = nil then Fpmunmap(Code, Size);
  end;
end;

{ compiles T (JitState 1, Jit and JitTable set) or marks it not compiled (2) }
{ opCall's code, shared: rbx R, r12 the frame (its PC already past the call), ecx A, edx Argc | this flag
  shl 16. A compiled bytecode callee that takes FastCall's frame is called inline: the checks, the registers past
  the arguments undefined, the frame record, then its code. Anything else is XJitCall's. eax: 0 go on, 1 the
  interpreter runs the call, -1 a throw. Keeps rbx, r12, rbp (and r13 - r15, its own) }
procedure JitBuildCallStub;
var Slow: array[0..47] of Integer; NSlow, K, L1, L2, L3, LRet0, LRet1, LRet2, LRet3, LRet4, LNat, LNatDone: Integer;
  LGen, LNatOk, LNatThrow, LNatAt, LUnc: Integer;
  LG1, LG2, LG3, LThisDone, LThisDone2, LGenFn, LGenCall: Integer; P: PByte;
  GS: array[0..23] of Integer; NGS: Integer;
  Gen: array[0..95] of Integer; NGen: Integer; Done: array[0..15] of Integer; NDone: Integer;
  procedure AddS(L: Integer); begin Slow[NSlow] := L; Inc(NSlow); end;
  procedure AddG(L: Integer); begin Gen[NGen] := L; Inc(NGen); end;     { to the general native call }
  procedure AddD(L: Integer); begin Done[NDone] := L; Inc(NDone); end;  { done: eax 0, the result in R[A] }
  { V (a register other than rdx) not a pointer to a cell of kind Ck: the general native call; else V the cell }
  procedure GenIfNotCell(V: Integer; Ck: Byte);
  begin
    TagOf(jDX, V);
    AluRI(7, jDX, TAG_PTR_HI, False); AddG(JccFwd(ccNE));
    MovRI(jDX, PTR_MASK);
    AluRR($21, V, jDX, True);
    CmpBMI(V, 4, Ck); AddG(JccFwd(ccNE));
  end;
  { V (a register other than rdx) not an int: the general native call }
  procedure GenIfNotInt(V: Integer);
  begin
    TagOf(jDX, V);
    AluRI(7, jDX, TAG_INT_HI, False); AddG(JccFwd(ccNE));
  end;
  { DataView.prototype.getFloat64 / setFloat64 (Fn, rax the callee) as DVAccessFast's case: this a DataView of a
    fixed length over a fixed, unshared, mutable buffer of its own bytes (an int length), an int index whose eight
    bytes are inside the view, (set) a Number value, littleEndian true, false or missing; anything else the general
    native call, before anything is written }
  { rsi (the native's code) not Fn: the returned forward jump }
  function IfNotNative(Fn: Pointer): Integer;
  begin
    if PtrUInt(Fn) <= $7FFFFFFF then AluRI(7, jSI, Integer(PtrUInt(Fn)), True)
    else begin MovRI(jDX, QWord(PtrUInt(Fn))); AluRR($39, jSI, jDX, True); end;
    Result := JccFwd(ccNE);
  end;
  procedure EmitDVF64(Fn: Pointer; IsSet: Boolean);
  var LNext, L1, L2, L3: Integer; LEArg: Integer;
  begin
    LNext := IfNotNative(Fn);
    JB($41); JB($0F); JB($B7); JB($F6);                            { movzx esi, r14w: Argc }
    AluRI(7, jSI, Ord(IsSet) + 1, False); AddG(JccFwd(ccB));
    if IsSet then
    begin
      { the value, as a double in xmm0 }
      MovRM(jCX, jR13, 24);
      TagOf(jDX, jCX);
      AluRI(7, jDX, TAG_INT_HI, False); L1 := JccFwd(ccNE);
      Cvt32ToX(0, jCX);
      L2 := JmpFwd;
      PatchHere(L1);
      MovRI(jDX, DOUBLE_LIMIT);
      AluRR($39, jCX, jDX, True); AddG(JccFwd(ccAE));
      MovqXR(0, jCX);
      PatchHere(L2);
    end;
    { this: given (a call with no receiver leaves its register unwritten), a DataView (rcx) }
    JB($41); JB($F7); JB($C6); JD($10000);                           { test r14d, $10000: this given }
    AddG(JccFwd(ccNE));
    MovRM(jCX, jR13, 8);
    GenIfNotCell(jCX, ckObject);
    CmpBMI(jCX, PtrInt(@PObj(nil)^.OKind), okDataView); AddG(JccFwd(ccNE));
    { the index: an int >= 0 (rdx, zero-extended) }
    MovRM(jR8, jR13, 16);
    GenIfNotInt(jR8);
    AluRR($85, jR8, jR8, False); AddG(JccFwd(ccS));
    JRex(False, jR8, 0, jR8); JB($89); JModRR(jR8, jR8);           { mov r8d, r8d }
    MovRR(jDX, jR8);
    { the view's length: an int >= 0 (r8), the index's eight bytes inside it }
    MovRM(jR8, jCX, PtrInt(@PObj(nil)^.Aux2));
    MovRR(jR9, jR8); ShiftRI(5, jR9, 48, True);
    AluRI(7, jR9, TAG_INT_HI, False); AddG(JccFwd(ccNE));
    AluRR($85, jR8, jR8, False); AddG(JccFwd(ccS));
    JRex(False, jR8, 0, jR8); JB($89); JModRR(jR8, jR8);           { mov r8d, r8d }
    LeaRM(jR9, jDX, 8);
    AluRR($39, jR9, jR8, True); AddG(JccFwd(ccA));                 { cmp r9, r8: index + 8 > the length }
    { the buffer (r10): its flags clear, its length an int, the view's offset + length inside it }
    MovRM(jR10, jCX, PtrInt(@PObj(nil)^.Aux1));
    MovRI(jR11, PTR_MASK);
    AluRR($21, jR10, jR11, True);
    TestBMI(jR10, PtrInt(@PObj(nil)^.OFlags), bfShared or bfResizable or bfDetached or bfImmutable or bfExternal);
    AddG(JccFwd(ccNE));
    MovRM(jR11, jR10, PtrInt(@PObj(nil)^.Aux2));
    MovRR(jR9, jR11); ShiftRI(5, jR9, 48, True);
    AluRI(7, jR9, TAG_INT_HI, False); AddG(JccFwd(ccNE));
    JRex(False, jR11, 0, jR11); JB($89); JModRR(jR11, jR11);       { mov r11d, r11d }
    Mov32RM(jR9, jCX, PtrInt(@PObj(nil)^.Pad));
    AluRR($01, jR9, jR8, True);
    AluRR($39, jR9, jR11, True); AddG(JccFwd(ccA));                { cmp r9, r11: offset + length > the buffer's }
    { littleEndian (r9): edi 1 for true, 0 for false or missing }
    MovRI(jR9, VUndefined);
    LEArg := Ord(IsSet) + 2;
    AluRI(7, jSI, LEArg, False); L1 := JccFwd(ccB);
    MovRM(jR9, jR13, 8 + LEArg * 8);
    PatchHere(L1);
    AluRR($31, jDI, jDI, False);
    MovRI(jR11, VTrue);
    AluRR($39, jR9, jR11, True); L1 := JccFwd(ccNE);
    MovRI(jDI, 1);
    L2 := JmpFwd;
    PatchHere(L1);
    MovRI(jR11, VFalse);
    AluRR($39, jR9, jR11, True); L3 := JccFwd(ccE);
    MovRI(jR11, VUndefined);
    AluRR($39, jR9, jR11, True); AddG(JccFwd(ccNE));
    PatchHere(L3); PatchHere(L2);
    { the element's address (r11, less the bytes' header): the buffer's bytes + the view's offset + the index }
    MovRM(jR11, jR10, PtrInt(@PObj(nil)^.Aux1));
    MovRI(jR8, PTR_MASK);
    AluRR($21, jR11, jR8, True);
    Mov32RM(jR9, jCX, PtrInt(@PObj(nil)^.Pad));
    AluRR($01, jR11, jR9, True);
    AluRR($01, jR11, jDX, True);
    if IsSet then
    begin
      MovqRX(jAX, 0);
      AluRR($85, jDI, jDI, False); L1 := JccFwd(ccNE);
      JB($48); JB($0F); JB($C8);                                   { bswap rax }
      PatchHere(L1);
      MovMR(jR11, PtrInt(@PBytes(nil)^.Data), jAX);
      MovRI(jAX, VUndefined);
      MovMR(jR13, 0, jAX);
    end
    else
    begin
      MovRM(jAX, jR11, PtrInt(@PBytes(nil)^.Data));
      AluRR($85, jDI, jDI, False); L1 := JccFwd(ccNE);
      JB($48); JB($0F); JB($C8);                                   { bswap rax }
      PatchHere(L1);
      { MkNumber: an int when it is one (not -0), a NaN the canonical one, else the double }
      MovqXR(0, jAX);
      SseRR($66, $2E, 0, 0);                                       { ucomisd xmm0, xmm0 }
      L1 := JccFwd(ccP);
      CvtTX32(jCX, 0);
      Cvt32ToX(1, jCX);
      SseRR($66, $2E, 0, 1);
      L2 := JccFwd(ccNE);
      AluRR($85, jCX, jCX, False); L3 := JccFwd(ccNE);
      AluRR($85, jAX, jAX, True);
      LEArg := JccFwd(ccS);                                        { -0: the double }
      PatchHere(L3);
      JRex(False, jAX, 0, jCX); JB($8B); JModRR(jAX, jCX);         { mov eax, ecx }
      MovRI(jCX, TAG_INT);
      AluRR($09, jAX, jCX, True);
      L3 := JmpFwd;
      PatchHere(L1);
      MovRI(jAX, CANON_NAN);
      PatchHere(L2); PatchHere(LEArg); PatchHere(L3);
      MovMR(jR13, 0, jAX);
    end;
    AluRR($31, jAX, jAX, False);
    AddD(JmpFwd);
    PatchHere(LNext);
  end;
  { DataView.prototype.byteLength's getter (Fn, rax the callee) as DVP_ByteLength's common case: this (given) a
    DataView of a fixed length (an int) over a fixed, unshared, attached buffer whose length (an int) holds the view
    past its offset: that length; anything else the general native call }
  procedure EmitDVByteLength(Fn: Pointer);
  var LNext: Integer;
  begin
    LNext := IfNotNative(Fn);
    JB($41); JB($F7); JB($C6); JD($10000);                           { test r14d, $10000: this given }
    AddG(JccFwd(ccNE));
    MovRM(jCX, jR13, 8);
    GenIfNotCell(jCX, ckObject);
    CmpBMI(jCX, PtrInt(@PObj(nil)^.OKind), okDataView); AddG(JccFwd(ccNE));
    { the view's length (r8): an int >= 0 }
    MovRM(jR8, jCX, PtrInt(@PObj(nil)^.Aux2));
    MovRR(jR9, jR8); ShiftRI(5, jR9, 48, True);
    AluRI(7, jR9, TAG_INT_HI, False); AddG(JccFwd(ccNE));
    AluRR($85, jR8, jR8, False); AddG(JccFwd(ccS));
    JRex(False, jR8, 0, jR8); JB($89); JModRR(jR8, jR8);           { mov r8d, r8d }
    { the buffer (r10): not shared, resizable or detached, its length (r11) an int, offset + length inside it }
    MovRM(jR10, jCX, PtrInt(@PObj(nil)^.Aux1));
    MovRI(jR11, PTR_MASK);
    AluRR($21, jR10, jR11, True);
    TestBMI(jR10, PtrInt(@PObj(nil)^.OFlags), bfShared or bfResizable or bfDetached); AddG(JccFwd(ccNE));
    MovRM(jR11, jR10, PtrInt(@PObj(nil)^.Aux2));
    MovRR(jR9, jR11); ShiftRI(5, jR9, 48, True);
    AluRI(7, jR9, TAG_INT_HI, False); AddG(JccFwd(ccNE));
    JRex(False, jR11, 0, jR11); JB($89); JModRR(jR11, jR11);       { mov r11d, r11d }
    Mov32RM(jR9, jCX, PtrInt(@PObj(nil)^.Pad));
    AluRR($01, jR9, jR8, True);
    AluRR($39, jR9, jR11, True); AddG(JccFwd(ccA));                { cmp r9, r11: offset + length > the buffer's }
    MovRI(jAX, TAG_INT);
    AluRR($09, jAX, jR8, True);
    MovMR(jR13, 0, jAX);
    AluRR($31, jAX, jAX, False);
    AddD(JmpFwd);
    PatchHere(LNext);
  end;
  { Array.prototype.push of one value (Fn, rax the callee) as AP_Push's fast case: this an extensible array of
    this realm's Array.prototype, its elements and length writable, with room for one more element; Array.prototype
    (no element of its own) and Object.prototype with no index key and no element guard. The value stored, the
    length one more, the new length the result, the write barrier; anything else the general native call, before
    anything is written }
  procedure EmitArrPush(Fn: Pointer);
  var LNext, L1, L2, L3, L4: Integer;
  begin
    LNext := IfNotNative(Fn);
    JB($41); JB($81); JB($FE); JD(1);                              { cmp r14d, 1: one argument, this given }
    AddG(JccFwd(ccNE));
    CmpVar8I(JitVarMultiRealm, 0); AddG(JccFwd(ccNE));
    { this: an array (rcx) }
    MovRM(jCX, jR13, 8);
    GenIfNotCell(jCX, ckObject);
    CmpBMI(jCX, PtrInt(@PObj(nil)^.OKind), okArray); AddG(JccFwd(ccNE));
    { not extensible (8), ofElemGuard (64), ofLenReadOnly (128) }
    TestBMI(jCX, PtrInt(@PObj(nil)^.OFlags), 8 or 64 or 128); AddG(JccFwd(ccNE));
    MovRI(jR8, PTR_MASK);
    { its prototype this realm's Array.prototype (rdx) }
    MovRM(jDX, jCX, PtrInt(@PObj(nil)^.Shape));
    MovRM(jDX, jDX, PtrInt(@PShape(nil)^.Proto));
    MovRVar(jR9, JitVarArrayProto);
    AluRR($39, jDX, jR9, True); AddG(JccFwd(ccNE));
    AluRR($21, jDX, jR8, True);
    TestBMI(jDX, PtrInt(@PObj(nil)^.OFlags), 64); AddG(JccFwd(ccNE));
    MovRM(jR9, jDX, PtrInt(@PObj(nil)^.Elements));
    AluRR($85, jR9, jR9, True); L1 := JccFwd(ccE);
    Mov32RM(jR10, jR9, PtrInt(@PValueArray(nil)^.Len));
    AluRR($85, jR10, jR10, False); AddG(JccFwd(ccNE));
    PatchHere(L1);
    MovRM(jR9, jDX, PtrInt(@PObj(nil)^.Shape));
    CmpBMI(jR9, PtrInt(@PShape(nil)^.HasIndexKeys), 0); AddG(JccFwd(ccNE));
    { its prototype Object.prototype (r9) }
    MovRM(jR9, jR9, PtrInt(@PShape(nil)^.Proto));
    MovRVar(jR10, JitVarObjectProto);
    AluRR($39, jR9, jR10, True); AddG(JccFwd(ccNE));
    AluRR($21, jR9, jR8, True);
    TestBMI(jR9, PtrInt(@PObj(nil)^.OFlags), 64); AddG(JccFwd(ccNE));
    MovRM(jR9, jR9, PtrInt(@PObj(nil)^.Shape));
    CmpBMI(jR9, PtrInt(@PShape(nil)^.HasIndexKeys), 0); AddG(JccFwd(ccNE));
    { the elements (rdx), the length (r8d) below the capacity }
    MovRM(jDX, jCX, PtrInt(@PObj(nil)^.Elements));
    AluRR($85, jDX, jDX, True); AddG(JccFwd(ccE));
    Mov32RM(jR8, jDX, PtrInt(@PValueArray(nil)^.Len));
    Cmp32RM(jR8, jDX, PtrInt(@PValueArray(nil)^.Cap)); AddG(JccFwd(ccAE));
    { the value (r9) stored, the length one more, the new length the result }
    MovRM(jR9, jR13, 16);
    MovMRIdx(jDX, jR8, PtrInt(@PValueArray(nil)^.Data), jR9);
    AluRI(0, jR8, 1, False);
    Mov32MR(jDX, PtrInt(@PValueArray(nil)^.Len), jR8);
    MovRI(jAX, TAG_INT);
    AluRR($09, jAX, jR8, True);
    MovMR(jR13, 0, jAX);
    { the write barrier: old elements not yet remembered now holding a nursery cell are remembered }
    MovzxBRM(jAX, jDX, 5);
    AluRI(4, jAX, cfOld or cfRemembered, False);
    AluRI(7, jAX, cfOld, False); L1 := JccFwd(ccNE);
    TagOf(jAX, jR9);
    AluRI(7, jAX, TAG_PTR_HI, False); L2 := JccFwd(ccNE);
    MovRI(jAX, PTR_MASK);
    AluRR($21, jR9, jAX, True);
    MovRVar(jAX, JitVarNurseryStart);
    AluRR($39, jR9, jAX, True); L3 := JccFwd(ccB);
    MovRVar(jAX, JitVarNurseryEnd);
    AluRR($39, jR9, jAX, True); L4 := JccFwd(ccAE);
    MovRR(jDI, jDX);
    CallRemember(jR9);
    PatchHere(L1); PatchHere(L2); PatchHere(L3); PatchHere(L4);
    AluRR($31, jAX, jAX, False);
    AddD(JmpFwd);
    PatchHere(LNext);
  end;
  { Array.prototype.pop (Fn, rax the callee) as AP_Pop's fast case (FastArr): this an array of this realm's
    Array.prototype, its elements and length writable (no element guard, length not read-only), Array.prototype
    (no element of its own) and Object.prototype with no index key and no element guard. Empty: undefined. Else the
    last element (a hole undefined) the result, its slot undefined and the length one less, as ArraySetLength
    below the capacity (undefined needs no write barrier); anything else the general native call, before anything
    is written }
  procedure EmitArrPop(Fn: Pointer);
  var LNext, L1, L2: Integer;
  begin
    LNext := IfNotNative(Fn);
    JB($41); JB($F7); JB($C6); JD($10000);                           { test r14d, $10000: this given }
    AddG(JccFwd(ccNE));
    CmpVar8I(JitVarMultiRealm, 0); AddG(JccFwd(ccNE));
    { this: an array (rcx) }
    MovRM(jCX, jR13, 8);
    GenIfNotCell(jCX, ckObject);
    CmpBMI(jCX, PtrInt(@PObj(nil)^.OKind), okArray); AddG(JccFwd(ccNE));
    { ofElemGuard (64), ofLenReadOnly (128) }
    TestBMI(jCX, PtrInt(@PObj(nil)^.OFlags), 64 or 128); AddG(JccFwd(ccNE));
    MovRI(jR8, PTR_MASK);
    { its prototype this realm's Array.prototype (rdx) }
    MovRM(jDX, jCX, PtrInt(@PObj(nil)^.Shape));
    MovRM(jDX, jDX, PtrInt(@PShape(nil)^.Proto));
    MovRVar(jR9, JitVarArrayProto);
    AluRR($39, jDX, jR9, True); AddG(JccFwd(ccNE));
    AluRR($21, jDX, jR8, True);
    TestBMI(jDX, PtrInt(@PObj(nil)^.OFlags), 64); AddG(JccFwd(ccNE));
    MovRM(jR9, jDX, PtrInt(@PObj(nil)^.Elements));
    AluRR($85, jR9, jR9, True); L1 := JccFwd(ccE);
    Mov32RM(jR10, jR9, PtrInt(@PValueArray(nil)^.Len));
    AluRR($85, jR10, jR10, False); AddG(JccFwd(ccNE));
    PatchHere(L1);
    MovRM(jR9, jDX, PtrInt(@PObj(nil)^.Shape));
    CmpBMI(jR9, PtrInt(@PShape(nil)^.HasIndexKeys), 0); AddG(JccFwd(ccNE));
    { its prototype Object.prototype (r9) }
    MovRM(jR9, jR9, PtrInt(@PShape(nil)^.Proto));
    MovRVar(jR10, JitVarObjectProto);
    AluRR($39, jR9, jR10, True); AddG(JccFwd(ccNE));
    AluRR($21, jR9, jR8, True);
    TestBMI(jR9, PtrInt(@PObj(nil)^.OFlags), 64); AddG(JccFwd(ccNE));
    MovRM(jR9, jR9, PtrInt(@PObj(nil)^.Shape));
    CmpBMI(jR9, PtrInt(@PShape(nil)^.HasIndexKeys), 0); AddG(JccFwd(ccNE));
    { the elements (rdx), the length (r8d) }
    MovRM(jDX, jCX, PtrInt(@PObj(nil)^.Elements));
    AluRR($85, jDX, jDX, True); AddG(JccFwd(ccE));
    MovRI(jR9, VUndefined);
    Mov32RM(jR8, jDX, PtrInt(@PValueArray(nil)^.Len));
    AluRR($85, jR8, jR8, False); L1 := JccFwd(ccE);
    { the last element (rax; a hole undefined), its slot undefined, the length one less }
    AluRI(5, jR8, 1, False);
    MovRMIdx(jAX, jDX, jR8, PtrInt(@PValueArray(nil)^.Data));
    MovRI(jR10, VHole);
    AluRR($39, jAX, jR10, True); L2 := JccFwd(ccNE);
    MovRR(jAX, jR9);
    PatchHere(L2);
    MovMRIdx(jDX, jR8, PtrInt(@PValueArray(nil)^.Data), jR9);
    Mov32MR(jDX, PtrInt(@PValueArray(nil)^.Len), jR8);
    MovRR(jR9, jAX);
    PatchHere(L1);
    MovMR(jR13, 0, jR9);
    AluRR($31, jAX, jAX, False);
    AddD(JmpFwd);
    PatchHere(LNext);
  end;
begin
  JitRewind(0);
  NSlow := 0;
  NGen := 0;
  NDone := 0;
  LNatDone := -1;
  JB($41); JB($55); JB($41); JB($56); JB($41); JB($57);          { push r13; push r14; push r15: rsp aligned }
  JB($4C); JB($8D); JB($2C); JB($CB);                              { lea r13, [rbx + rcx * 8]: &R[A] }
  MovRR(jR15, jCX);                                                { r15: A }
  MovRR(jR14, jDX);                                                { r14: Argc | flag shl 16 }
  MovRM(jAX, jR13, 0);
  TagOf(jDX, jAX);
  AluRI(7, jDX, TAG_PTR_HI, False);
  AddS(JccFwd(ccNE));
  MovRI(jDX, PTR_MASK);
  AluRR($21, jAX, jDX, True);
  CmpBMI(jAX, 4, ckObject); AddS(JccFwd(ccNE));
  CmpBMI(jAX, PtrInt(@PObj(nil)^.OKind), okFunction); LNat := JccFwd(ccNE);
  TestBMI(jAX, PtrInt(@PObj(nil)^.OFlags), 1); AddS(JccFwd(ccNE));
  MovRM(jSI, jAX, PtrInt(@PObj(nil)^.Native));
  { compiled and callable inline (JitCallKind: FastCall, not a generator, JitState 1) }
  TestBMI(jSI, PtrInt(@PFuncTemplate(nil)^.JitCallKind), 1); LGenFn := JccFwd(ccE);
  { one realm: code called here runs in the caller's realm (its global object, its literals' prototypes, its
    errors' constructors), so with realms the call is XJitCall's, which leaves it to the interpreter's, which
    switches to the callee's realm (JitEnter's refusal comes here too) }
  CmpVar8I(JitVarMultiRealm, 0); AddS(JccFwd(ccNE));
  { this: a strict or arrow callee takes it as it is (undefined for the flag); a sloppy one an object, the
    global object for none, undefined or null (as XJitCall), a primitive XJitCall's (it is boxed) }
  TestBMI(jSI, PtrInt(@PFuncTemplate(nil)^.JitCallKind), 2); L1 := JccFwd(ccNE);
  L2 := -1;
  JB($41); JB($F7); JB($C6); JD($10000);                           { test r14d, $10000 }
  LG1 := JccFwd(ccNE);
  MovRM(jCX, jR13, 8);
  MovRI(jDX, VUndefined); AluRR($39, jCX, jDX, True); LG2 := JccFwd(ccE);
  MovRI(jDX, VNull); AluRR($39, jCX, jDX, True); LG3 := JccFwd(ccE);
  TagOf(jDX, jCX);
  AluRI(7, jDX, TAG_PTR_HI, False);
  AddS(JccFwd(ccNE));
  MovRI(jDX, PTR_MASK);
  AluRR($21, jCX, jDX, True);
  CmpBMI(jCX, 4, ckObject); AddS(JccFwd(ccNE));
  LThisDone := JmpFwd;
  PatchHere(LG1); PatchHere(LG2); PatchHere(LG3);
  MovRVar(jCX, JitVarGlobalObj);
  MovMR(jR13, 8, jCX);
  LThisDone2 := JmpFwd;
  PatchHere(L1);
  JB($41); JB($F7); JB($C6); JD($10000);                           { test r14d, $10000 }
  L1 := JccFwd(ccE);
  MovRI(jCX, VUndefined); MovMR(jR13, 8, jCX);
  PatchHere(L1);
  PatchHere(LThisDone); PatchHere(LThisDone2);
  MovRM(jDI, jSI, PtrInt(@PFuncTemplate(nil)^.JitTable));
  MovRM(jDI, jDI, 0);
  AluRR($85, jDI, jDI, True); AddS(JccFwd(ccE));
  MovsxdRM(jCX, jR12, PtrInt(@PFrame(nil)^.Base));
  AluRR($01, jCX, jR15, True);
  AluRI(0, jCX, 1, True);                                          { rcx: the callee's Base }
  MovsxdRM(jDX, jSI, PtrInt(@PFuncTemplate(nil)^.MaxRegs));
  JRex(True, jR8, jDX, jCX); JB($8D); JB($04 or ((jR8 and 7) shl 3)); JB(((jDX and 7) shl 3) or (jCX and 7));  { lea r8, [rcx + rdx] }
  AluRI(7, jR8, STACK_MAX - 4, True); AddS(JccFwd(ccAE));      { (the callee's fill may write 3 slots past it) }
  Mov32RVar(jR9, JitVarFrameTop);
  JitCmpFrameLimit(jR9, jR10); AddS(JccFwd(ccGE));
  MovRVar(jR11, JitVarStackFloor);
  AluRR($39, jSP, jR11, True); AddS(JccFwd(ccB));                 { cmp rsp, the floor }
  { the frame record Frames[FrameTop] }
  MovRVar(jAX, JitVarFrames);
  ImulRRI(jR10, jR9, SizeOf(TFrame));
  AluRR($01, jAX, jR10, True);
  MovRM(jR10, jR13, 0);
  MovMR(jAX, PtrInt(@PFrame(nil)^.Closure), jR10);
  MovRI(jR10, VUndefined);
  MovMR(jAX, PtrInt(@PFrame(nil)^.NewTarget), jR10);
  MovMR(jAX, PtrInt(@PFrame(nil)^.Tpl), jSI);
  Mov32MR(jAX, PtrInt(@PFrame(nil)^.Base), jCX);
  Mov32MI(jAX, PtrInt(@PFrame(nil)^.PC), 0);
  LeaRM(jR10, jCX, -1);
  Mov32MR(jAX, PtrInt(@PFrame(nil)^.RetIdx), jR10);
  MovRR(jR11, jR14);
  AluRI(4, jR11, $FFFF, False);
  Mov32MR(jAX, PtrInt(@PFrame(nil)^.Argc), jR11);
  Mov8MI(jAX, PtrInt(@PFrame(nil)^.Kind), 0);
  AluRI(0, jR9, 1, False);
  Mov32VarR(JitVarFrameTop, jR9);
  { StackTop: the callee's registers' end, never below the caller's (a collection scans those) }
  Mov32RVar(jR10, JitVarStackTop);
  AluRR($39, jR8, jR10, False);                                    { cmp r8d, r10d }
  JRex(False, jR8, 0, jR10); JB($0F); JB($4C); JModRR(jR8, jR10);  { cmovl r8d, r10d }
  Mov32VarR(JitVarStackTop, jR8);
  { the callee's code: R', its entry, the frame, nested (1) }
  MovRM(jR11, jSI, PtrInt(@PFuncTemplate(nil)^.JitCall));
  MovRR(jSI, jDI);
  LeaRM(jDI, jR13, 8);
  MovRR(jDX, jAX);
  MovRI(jCX, 1);
  JRex(False, 0, 0, jR11); JB($FF); JB($D0 or (jR11 and 7));   { call r11 }
  AluRI(7, jAX, -2, False);
  L1 := JccFwd(ccNE);
  { returned: this frame's StackTop (its Base + its template's MaxRegs) }
  MovRM(jR10, jR12, PtrInt(@PFrame(nil)^.Tpl));
  Mov32RM(jCX, jR10, PtrInt(@PFuncTemplate(nil)^.MaxRegs));
  JRex(False, jCX, 0, jR12); JB($03); JMem(jCX, jR12, PtrInt(@PFrame(nil)^.Base));   { add ecx, Base }
  Mov32VarR(JitVarStackTop, jCX);
  AluRR($31, jAX, jAX, False);
  LRet0 := JmpFwd;
  PatchHere(L1);
  { stopped part way or threw: XJitCallPost (0 goes on, else a throw) }
  MovRR(jDI, jR12);
  MovRR(jSI, jR15);
  JRex(False, jDX, 0, jAX); JB($8B); JModRR(jDX, jAX);         { mov edx, eax }
  CallAbs(@XJitCallPost);
  AluRR($85, jAX, jAX, False);
  LRet1 := JccFwd(ccE);
  MovRI(jAX, $FFFFFFFF);
  LRet2 := JmpFwd;
  { a generator function (rsi its template): XJitGenCall makes the generator (0 done), else XJitCall's }
  PatchHere(LGenFn);
  CmpBMI(jSI, PtrInt(@PFuncTemplate(nil)^.IsGenerator), 0); AddS(JccFwd(ccE));
  CmpBMI(jSI, PtrInt(@PFuncTemplate(nil)^.GenNoDirect), 0); AddS(JccFwd(ccNE));
  { a strict one XJitGenCreate made a generator of (GenFast): the generator made here as XJitGenCreate makes it, while
    nothing counts or profiles instructions or allocations, one realm, the prototype property in the function's
    cached inline slot (CtorFnShape, CtorProtoSlot), the generators' root shape of that prototype (GenRootShape) and
    both cells fitting the nursery; anything else XJitGenCall's }
  NGS := 0;
  CmpBMI(jSI, PtrInt(@PFuncTemplate(nil)^.GenFast), 0); GS[NGS] := JccFwd(ccE); Inc(NGS);
  CmpVar8I(JitVarMultiRealm, 0); GS[NGS] := JccFwd(ccNE); Inc(NGS);
  for K := 0 to 2 do
  begin
    case K of
      0: MovRI(jDX, QWord(PtrUInt(@ProfilingAny)));
      1: MovRI(jDX, QWord(PtrUInt(@GCStress)));
      2: MovRI(jDX, QWord(PtrUInt(@CountObjects)));
    end;
    CmpBMI(jDX, 0, 0); GS[NGS] := JccFwd(ccNE); Inc(NGS);
  end;
  for K := 0 to 2 do
  begin
    case K of
      0: CmpVar8I(JitVarInstrCounted, 0);
      1: CmpVar8I(JitVarCoverageOn, 0);
      2: CmpVar8I(JitVarProfileOn, 0);
    end;
    GS[NGS] := JccFwd(ccNE); Inc(NGS);
  end;
  { under a frame bound XJitGenCall's (the interpreter's call can throw there: ADR 0276) }
  JitCmpFrameBound; GS[NGS] := JccFwd(ccNE); Inc(NGS);
  { this: undefined for the flag (a strict callee takes it as it is) }
  JB($41); JB($F7); JB($C6); JD($10000);                           { test r14d, $10000 }
  L1 := JccFwd(ccE);
  MovRI(jCX, VUndefined); MovMR(jR13, 8, jCX);
  PatchHere(L1);
  { the prototype (rdx) from the function's cached inline slot, the root shape (r8) of it }
  MovRM(jDX, jSI, PtrInt(@PFuncTemplate(nil)^.CtorFnShape));
  CmpRM(jDX, jAX, PtrInt(@PObj(nil)^.Shape)); GS[NGS] := JccFwd(ccNE); Inc(NGS);
  MovsxdRM(jCX, jSI, PtrInt(@PFuncTemplate(nil)^.CtorProtoSlot));
  MovzxWRM(jDX, jAX, PtrInt(@PObj(nil)^.InlineCap));
  AluRR($39, jCX, jDX, False); GS[NGS] := JccFwd(ccAE); Inc(NGS);
  MovRMIdx(jDX, jAX, jCX, PtrInt(@PObj(nil)^.Slots));
  MovRM(jR8, jSI, PtrInt(@PFuncTemplate(nil)^.GenRootShape));
  AluRR($85, jR8, jR8, True); GS[NGS] := JccFwd(ccE); Inc(NGS);
  CmpRM(jDX, jR8, PtrInt(@PShape(nil)^.Proto)); GS[NGS] := JccFwd(ccNE); Inc(NGS);
  { r10: MaxRegs; r11: the state array's size (16 + (MaxRegs + 4 + GenHandlerRoom) * 8), not past a 16th of the
    nursery (AllocCell's young cells) }
  Mov32RM(jR10, jSI, PtrInt(@PFuncTemplate(nil)^.MaxRegs));
  Mov32RM(jR11, jSI, PtrInt(@PFuncTemplate(nil)^.GenHandlerRoom));
  AluRR($01, jR11, jR10, True);
  AluRI(0, jR11, 4, True);
  ShiftRI(4, jR11, 3, True);
  AluRI(0, jR11, 16, True);
  MovRVar(jCX, JitVarNurseryLimit);
  MovRVar(jDX, JitVarNurseryStart);
  AluRR($29, jCX, jDX, True);
  ShiftRI(5, jCX, 4, True);
  AluRR($39, jR11, jCX, True); GS[NGS] := JccFwd(ccA); Inc(NGS);
  { both cells bumped: the state array at rcx, the generator (64 bytes) at rcx + r11 }
  MovRVar(jCX, JitVarNurseryTop);
  MovRR(jR9, jCX);
  AluRR($01, jR9, jR11, True);
  AluRI(0, jR9, 64, True);
  MovRVar(jDX, JitVarNurseryLimit);
  AluRR($39, jR9, jDX, True); GS[NGS] := JccFwd(ccA); Inc(NGS);
  MovVarR(JitVarNurseryTop, jR9);
  { the state array: its header, Cap and Len (MaxRegs + 4), the registers undefined }
  MovRI(jDX, QWord(ckValueArray) shl 32);
  AluRR($09, jDX, jR11, True);
  MovMR(jCX, 0, jDX);
  MovRR(jDI, jR11);
  AluRI(5, jDI, 16, True);
  ShiftRI(5, jDI, 3, True);                                         { rdi: Cap }
  LeaRM(jDX, jR10, 4);
  ShiftRI(4, jDX, 32, True);
  AluRR($09, jDX, jDI, True);
  MovMR(jCX, PtrInt(@PValueArray(nil)^.Cap), jDX);
  { (four at a time: up to three past the registers, into the words written next, which Cap's four more hold) }
  MovRI(jDX, VUndefined);
  AluRR($31, jDI, jDI, False);
  L2 := JitLen;
  MovMRIdx(jCX, jDI, PtrInt(@PValueArray(nil)^.Data), jDX);
  MovMRIdx(jCX, jDI, PtrInt(@PValueArray(nil)^.Data) + 8, jDX);
  MovMRIdx(jCX, jDI, PtrInt(@PValueArray(nil)^.Data) + 16, jDX);
  MovMRIdx(jCX, jDI, PtrInt(@PValueArray(nil)^.Data) + 24, jDX);
  AluRI(0, jDI, 4, True);
  AluRR($39, jDI, jR10, True);
  JB($0F); JB($8C); JD(Cardinal(L2 - (JitLen + 4)));              { jl the loop }
  { past the registers: the resume code -1, the live count, no handlers, no open upvalues }
  MovRR(jDI, jR10);
  ShiftRI(4, jDI, 3, True);
  AluRR($01, jDI, jCX, True);
  MovRI(jDX, QWord(TAG_INT) or $FFFFFFFF);
  MovMR(jDI, PtrInt(@PValueArray(nil)^.Data), jDX);
  Mov32RM(jDX, jSI, PtrInt(@PFuncTemplate(nil)^.GenLive));
  MovRI(jR9, TAG_INT);
  AluRR($09, jDX, jR9, True);
  MovMR(jDI, PtrInt(@PValueArray(nil)^.Data) + 8, jDX);
  MovMR(jDI, PtrInt(@PValueArray(nil)^.Data) + 16, jR9);
  MovMR(jDI, PtrInt(@PValueArray(nil)^.Data) + 24, jR9);
  { this and the parameters: Min(Argc, NumParams) + 1 of them, at most the live count }
  JB($41); JB($0F); JB($B7); JB($D6);                              { movzx edx, r14w: Argc }
  Mov32RM(jR9, jSI, PtrInt(@PFuncTemplate(nil)^.NumParams));
  AluRR($39, jDX, jR9, True);
  L1 := JccFwd(ccLE);
  MovRR(jDX, jR9);
  PatchHere(L1);
  AluRI(0, jDX, 1, True);
  Mov32RM(jR9, jSI, PtrInt(@PFuncTemplate(nil)^.GenLive));
  AluRR($39, jDX, jR9, True);
  L1 := JccFwd(ccLE);
  MovRR(jDX, jR9);
  PatchHere(L1);
  AluRR($31, jDI, jDI, False);
  L2 := JitLen;
  MovRMIdx(jR9, jR13, jDI, 8);
  MovMRIdx(jCX, jDI, PtrInt(@PValueArray(nil)^.Data), jR9);
  AluRI(0, jDI, 1, True);
  AluRR($39, jDI, jDX, True);
  JB($0F); JB($8C); JD(Cardinal(L2 - (JitLen + 4)));              { jl the loop }
  { the generator: its header, the root shape, no elements or overflow, the function, the state array, suspended at
    its start (Pad EntryPC + 1) }
  MovRR(jDI, jCX);
  AluRR($01, jDI, jR11, True);
  MovRI(jDX, QWord(Cardinal(64)) or (QWord(ckObject) shl 32));
  MovMR(jDI, 0, jDX);
  MovMR(jDI, PtrInt(@PObj(nil)^.Shape), jR8);
  AluRR($31, jDX, jDX, False);
  MovMR(jDI, PtrInt(@PObj(nil)^.Elements), jDX);
  MovMR(jDI, PtrInt(@PObj(nil)^.Overflow), jDX);
  MovMR(jDI, PtrInt(@PObj(nil)^.Native), jDX);
  MovRM(jDX, jR13, 0);
  MovMR(jDI, PtrInt(@PObj(nil)^.Aux1), jDX);
  MovRI(jDX, QWord(TAG_PTR_HI) shl 48);
  AluRR($09, jDX, jCX, True);
  MovMR(jDI, PtrInt(@PObj(nil)^.Aux2), jDX);
  Mov32RM(jDX, jSI, PtrInt(@PFuncTemplate(nil)^.EntryPC));
  AluRI(0, jDX, 1, True);
  ShiftRI(4, jDX, 32, True);
  MovRI(jR9, QWord(okGenerator) shl 16);
  AluRR($09, jDX, jR9, True);
  MovMR(jDI, PtrInt(@PObj(nil)^.InlineCap), jDX);
  { R[A]: the generator; StackTop this frame's (Base + its template's MaxRegs) }
  MovRI(jDX, QWord(TAG_PTR_HI) shl 48);
  AluRR($09, jDX, jDI, True);
  MovMR(jR13, 0, jDX);
  MovRM(jR10, jR12, PtrInt(@PFrame(nil)^.Tpl));
  Mov32RM(jCX, jR10, PtrInt(@PFuncTemplate(nil)^.MaxRegs));
  JRex(False, jCX, 0, jR12); JB($03); JMem(jCX, jR12, PtrInt(@PFrame(nil)^.Base));   { add ecx, Base }
  Mov32VarR(JitVarStackTop, jCX);
  AluRR($31, jAX, jAX, False);
  AddD(JmpFwd);
  for K := 0 to NGS - 1 do PatchHere(GS[K]);
  MovRR(jDI, jR12);
  MovRR(jSI, jR15);
  MovRR(jDX, jR14);
  AluRI(4, jDX, $FFFF, False);
  MovRR(jCX, jR14);
  JB($C1); JB($E9); JB(16);                                        { shr ecx, 16 }
  CallAbs(@XJitGenCall);
  AluRR($85, jAX, jAX, False); AddD(JccFwd(ccE));
  AddS(JmpFwd);
  PatchHere(LNat);
  LNatAt := JitLen;
  { uncurryThis(f) for a native f (the preludes' captured prototype methods): the registers shifted by XJitUncurry,
    f the callee and the first argument its this, then f's path from the start of this one (rax f) }
  CmpBMI(jAX, PtrInt(@PObj(nil)^.OKind), okBound); LUnc := JccFwd(ccNE);
  MovRR(jDI, jR13);
  MovRR(jSI, jR14);
  CallAbs(@XJitUncurry);
  AluRI(7, jAX, -1, True); AddS(JccFwd(ccE));
  MovRR(jR14, jAX);
  MovRM(jAX, jR13, 0);
  MovRI(jDX, PTR_MASK);
  AluRR($21, jAX, jDX, True);
  JB($E9); JD(Cardinal(LNatAt - (JitLen + 4)));
  PatchHere(LUnc);
  CmpBMI(jAX, PtrInt(@PObj(nil)^.OKind), okNative); AddS(JccFwd(ccNE));
  { rsi the native's code, for the natives computed here (each match may then use rsi) }
  MovRM(jSI, jAX, PtrInt(@PObj(nil)^.Native));
  LGen := -1;
  { String.prototype.charCodeAt of a flat or sliced string's code unit at an int index inside it here (rax the
    callee); anything else XJitCall's }
  if JitCharCodeAtFn <> nil then
  begin
    LGen := IfNotNative(JitCharCodeAtFn);
    JB($41); JB($81); JB($FE); JD(1);                              { cmp r14d, 1: one argument, this given }
    AddS(JccFwd(ccNE));
    CmpVar8I(JitVarMultiRealm, 0); AddS(JccFwd(ccNE));
    { this: a string }
    MovRM(jCX, jR13, 8);
    TagOf(jDX, jCX);
    AluRI(7, jDX, TAG_PTR_HI, False); AddS(JccFwd(ccNE));
    MovRI(jDX, PTR_MASK);
    AluRR($21, jCX, jDX, True);
    CmpBMI(jCX, 4, ckString); AddS(JccFwd(ccNE));
    { the index: an int in 0 .. Len - 1 }
    MovRM(jDX, jR13, 16);
    TagOf(jR8, jDX);
    AluRI(7, jR8, TAG_INT_HI, False); AddS(JccFwd(ccNE));
    Cmp32RM(jDX, jCX, PtrInt(@PStr(nil)^.Len)); AddS(JccFwd(ccAE));   { (unsigned: a negative index fails too) }
    JB($89); JB($D2);                                              { mov edx, edx: the index without its tag }
    { flat: the characters after the header; a slice: its parent's, from its offset; a buffer's: XJitCall's }
    MovzxBRM(jR8, jCX, 5);
    AluRI(4, jR8, cfBuffered or cfSlice, False);
    L1 := JccFwd(ccE);
    AluRI(7, jR8, cfBuffered or cfSlice, False); AddS(JccFwd(ccNE));
    Mov32RM(jR8, jCX, PtrInt(@PStr(nil)^.Chars) + 8);           { the slice's offset }
    AluRR($01, jDX, jR8, False);                                   { add edx, r8d }
    MovRM(jCX, jCX, PtrInt(@PStr(nil)^.Chars));                    { the parent }
    PatchHere(L1);
    JB($0F); JB($B7); JB($44); JB($51); JB(Byte(PtrInt(@PStr(nil)^.Chars)));   { movzx eax, word [rcx + rdx*2 + Chars] }
    MovRI(jDX, TAG_INT);
    AluRR($09, jAX, jDX, True);
    MovMR(jR13, 0, jAX);
    AluRR($31, jAX, jAX, False);
    LNatDone := JmpFwd;
  end;
  { any other native (rax the callee), as XFastNative calls it, when nothing calls for XJitCall's: not
    Function.prototype.call (XJitCall's shift), one realm, no root check, no new.target pending (nothing to keep
    rooted across the call: restored as undefined), the depth and the stack within bounds. StackTop the
    arguments' end while it runs (restored after), NativeData and NativeSelf set; the result in R[A] }
  if LGen >= 0 then PatchHere(LGen);
  if JitArrPushFn <> nil then EmitArrPush(JitArrPushFn);
  if JitArrPopFn <> nil then EmitArrPop(JitArrPopFn);
  { Math.floor of an int (itself) or of a double whose floor is an int32 (an int; -0 itself); anything else the
    general native call }
  if JitFloorFn <> nil then
  begin
    LGen := IfNotNative(JitFloorFn);
    JB($66); JB($41); JB($83); JB($FE); JB(1);                    { cmp r14w, 1: an argument }
    AddG(JccFwd(ccB));
    MovRM(jCX, jR13, 16);
    TagOf(jDX, jCX);
    AluRI(7, jDX, TAG_INT_HI, False); L1 := JccFwd(ccNE);
    MovMR(jR13, 0, jCX);
    AluRR($31, jAX, jAX, False);
    AddD(JmpFwd);
    PatchHere(L1);
    MovRI(jDX, DOUBLE_LIMIT);
    AluRR($39, jCX, jDX, True); AddG(JccFwd(ccAE));
    MovqXR(0, jCX);
    CvtTX32(jDX, 0);                                               { edx: the double truncated }
    AluRI(7, jDX, -2147483647 - 1, False); AddG(JccFwd(ccE));    { out of range, NaN (or -2^31 itself) }
    Cvt32ToX(1, jDX);
    SseRR($66, $2E, 1, 0);                                         { ucomisd xmm1, xmm0 }
    L1 := JccFwd(ccBE);
    AluRI(5, jDX, 1, False);                                       { truncated up (a negative fraction): one less }
    PatchHere(L1);
    AluRR($85, jDX, jDX, False); L1 := JccFwd(ccNE);
    AluRR($85, jCX, jCX, True); L2 := JccFwd(ccNS);
    MovMR(jR13, 0, jCX);                                           { -0: itself }
    AluRR($31, jAX, jAX, False);
    AddD(JmpFwd);
    PatchHere(L1); PatchHere(L2);
    MovRI(jCX, TAG_INT);
    AluRR($09, jDX, jCX, True);
    MovMR(jR13, 0, jDX);
    AluRR($31, jAX, jAX, False);
    AddD(JmpFwd);
    PatchHere(LGen);
  end;
  if JitDVGetF64Fn <> nil then EmitDVF64(JitDVGetF64Fn, False);
  if JitDVSetF64Fn <> nil then EmitDVF64(JitDVSetF64Fn, True);
  if JitDVByteLengthFn <> nil then EmitDVByteLength(JitDVByteLengthFn);
  for K := 0 to NGen - 1 do PatchHere(Gen[K]);
  MovRI(jDX, QWord(PtrUInt(@FuncCallNative)));
  MovRM(jDX, jDX, 0);
  CmpRM(jDX, jAX, PtrInt(@PObj(nil)^.Native)); AddS(JccFwd(ccE));
  CmpVar8I(JitVarMultiRealm, 0); AddS(JccFwd(ccNE));
  MovRI(jDX, QWord(PtrUInt(@RootCheck)));
  CmpBMI(jDX, 0, 0); AddS(JccFwd(ccNE));
  MovRVar(jCX, JitVarCurNewTarget);
  MovRI(jDX, VUndefined);
  AluRR($39, jCX, jDX, True); AddS(JccFwd(ccNE));
  Mov32RVar(jCX, JitVarJitDepth);
  Mov32RVar(jDX, JitVarJitDepthMax);
  AluRR($39, jCX, jDX, False); AddS(JccFwd(ccGE));              { cmp ecx, edx: JitDepth >= JitDepthMax }
  MovRVar(jR11, JitVarStackFloor);
  AluRR($39, jSP, jR11, True); AddS(JccFwd(ccB));                 { cmp rsp, the floor }
  { this: undefined for the flag }
  JB($41); JB($F7); JB($C6); JD($10000);                           { test r14d, $10000 }
  L1 := JccFwd(ccE);
  MovRI(jCX, VUndefined); MovMR(jR13, 8, jCX);
  PatchHere(L1);
  { [rsp + 24] the StackTop to restore, [rsp + 16] the collection count, [rsp + 8] the arguments' end (StackTop
    while it runs), [rsp] the result (undefined): rsp stays 16-byte aligned }
  Mov32RVar(jCX, JitVarStackTop);
  JB($51);                                                         { push rcx }
  Mov32RVar(jCX, JitVarGCEpoch);
  JB($51);                                                         { push rcx }
  MovsxdRM(jCX, jR12, PtrInt(@PFrame(nil)^.Base));
  AluRR($01, jCX, jR15, True);
  JB($41); JB($0F); JB($B7); JB($D6);                              { movzx edx, r14w: Argc }
  AluRR($01, jCX, jDX, True);
  AluRI(0, jCX, 2, True);
  JB($51);                                                         { push rcx }
  MovRI(jDX, VUndefined);
  JB($52);                                                         { push rdx }
  Mov32VarR(JitVarStackTop, jCX);
  Mov32RM(jCX, jAX, PtrInt(@PObj(nil)^.Pad));
  AluRI(4, jCX, MAX_NATIVE_DATA, False);
  Mov32VarR(JitVarNativeData, jCX);
  MovRM(jCX, jR13, 0);
  MovVarR(JitVarNativeSelf, jCX);
  MovRM(jR11, jAX, PtrInt(@PObj(nil)^.Native));
  LeaRM(jDI, jR13, 8);                                             { the this and arguments: @R[A + 1] }
  JB($41); JB($0F); JB($B7); JB($F6);                              { movzx esi, r14w: Argc }
  MovRR(jDX, jSP);                                                 { the result }
  JRex(False, 0, 0, jR11); JB($FF); JB($D0 or (jR11 and 7));   { call r11 }
  JB($59);                                                         { pop rcx: the result }
  JB($5A);                                                         { pop rdx: the arguments' end }
  JB($5E);                                                         { pop rsi: the collection count }
  JB($5F);                                                         { pop rdi: the StackTop }
  Mov32VarR(JitVarStackTop, jDI);
  { the call collected: the caller's registers past the arguments, which it skipped, cleared (as the
    interpreter's XFastNative does, ClearDeadAfterNative): what its frames left there would otherwise stay alive
    as this frame's registers }
  Mov32RVar(jR8, JitVarGCEpoch);
  AluRR($39, jR8, jSI, False);                                     { cmp r8d, esi }
  L1 := JccFwd(ccE);
  JB($50); JB($51);                                                { push rax; push rcx }
  JRex(False, jSI, 0, jDI); JB($8B); JModRR(jSI, jDI);             { mov esi, edi: the StackTop }
  JRex(False, jDI, 0, jDX); JB($8B); JModRR(jDI, jDX);             { mov edi, edx: the arguments' end }
  CallAbs(@XJitClearDead);
  JB($59); JB($58);                                                { pop rcx; pop rax }
  PatchHere(L1);
  MovRI(jDX, VUndefined);
  MovVarR(JitVarCurNewTarget, jDX);
  JB($84); JB($C0);                                                { test al, al }
  LNatThrow := JccFwd(ccE);
  MovMR(jR13, 0, jCX);
  AluRR($31, jAX, jAX, False);
  { the interpreter's checkpoint after a native call: with Interrupt set, XJitAfterNative (0 goes on, -1 the
    cancellation's throw) }
  AluVar32I(7, JitVarInterrupt, 0);
  L1 := JccFwd(ccE);
  CallAbs(@XJitAfterNative);
  JB($89); JB($C0);                                                { mov eax, eax }
  PatchHere(L1);
  LNatOk := JmpFwd;
  PatchHere(LNatThrow);
  MovRI(jAX, $FFFFFFFF);
  LNatThrow := JmpFwd;
  { the general call: XJitCall (0 goes on, 1 the interpreter's, else a throw) }
  for K := 0 to NSlow - 1 do PatchHere(Slow[K]);
  MovRR(jDI, jR12);
  MovRR(jSI, jR15);
  MovRR(jDX, jR14);
  AluRI(4, jDX, $FFFF, False);
  MovRR(jCX, jR14);
  JB($C1); JB($E9); JB(16);                                        { shr ecx, 16 }
  CallAbs(@XJitCall);
  AluRR($85, jAX, jAX, False);
  LRet3 := JccFwd(ccE);
  AluRI(7, jAX, 1, False);
  LRet4 := JccFwd(ccE);
  MovRI(jAX, $FFFFFFFF);
  PatchHere(LRet0); PatchHere(LRet1); PatchHere(LRet2); PatchHere(LRet3); PatchHere(LRet4);
  if LNatDone >= 0 then PatchHere(LNatDone);
  for K := 0 to NDone - 1 do PatchHere(Done[K]);
  PatchHere(LNatOk); PatchHere(LNatThrow);
  JB($41); JB($5F); JB($41); JB($5E); JB($41); JB($5D); JB($C3);  { pop r15; pop r14; pop r13; ret }
  { the second entry (JitCallStubObj): as the first, with rax the callee's object (a call site's checks found it
    an object that is not a function): straight to the natives' path }
  K := JitLen;
  JB($41); JB($55); JB($41); JB($56); JB($41); JB($57);          { push r13; push r14; push r15 }
  JB($4C); JB($8D); JB($2C); JB($CB);                              { lea r13, [rbx + rcx * 8] }
  MovRR(jR15, jCX);
  MovRR(jR14, jDX);
  JB($E9); JD(Cardinal(LNatAt - (JitLen + 4)));
  { the third entry (JitCallPost): -3 the stub's (from its start: the call site's return address is the stub's),
    else XJitCallPost(r12, ecx, eax) }
  L1 := JitLen;
  AluRI(7, jAX, -3, False);
  L2 := JccFwd(ccNE);
  JB($E9); JD(Cardinal(0 - (JitLen + 4)));                       { jmp the stub's start }
  PatchHere(L2);
  MovRR(jDI, jR12);
  JRex(False, jSI, 0, jCX); JB($8B); JModRR(jSI, jCX);           { mov esi, ecx }
  JRex(False, jDX, 0, jAX); JB($8B); JModRR(jDX, jAX);           { mov edx, eax }
  MovRI(jAX, QWord(PtrUInt(@XJitCallPost)));
  JB($FF); JB($E0);                                                { jmp rax }
  P := JitPublish(True);
  if P = nil then Exit;
  JitCallStub := P;
  JitCallStubObj := P + K;
  JitCallPost := P + L1;
end;

{ opGetProp's cold get once ICGetHit found no entry, shared: rdi the frame (r12), rsi the instruction, rbx R (the
  frame's PC already past it). JH_GetPropAcc, then for a getter it leaves to the code the call stub's call of it
  (A = MaxRegs, no arguments, this given) and its result moved to R[A]. eax: 1 done, 0 a throw pending, 2 the
  interpreter's (the get again: nothing called) }
{ ICGetHit in machine code (JitICGetHitCode), for compiled code's cold property gets: the receiver's shape among
  the IC's entries (Poly0, then More's PolyCount - 1), an own data property (Kind, Depth, VerMask and Acc as one
  32-bit word: the receiver's kind, 0, 0, 0) from its inline or overflow slot, or a data property Depth prototypes
  up whose shapes are the entry's holders (and versions, for dictionaries) as ICGetHit checks them; else 0.
  Its second entry (JitKeyedGetCode) is KeyedMegaGet's cache hit for a get with a name as the key: rdi O, rsi the
  key's atom, rdx Dst; the receiver not of a kind KeyedMegaGet leaves (nor the key one that may name a typed
  array's element), the megamorphic cache's entry for (shape, key), MegaGet's walk (slot -1: absent, undefined) }
procedure JitBuildICGetHit;
var LFound, LFound2, LLoop, K, KeyedAt, LNot1, LNot2: Integer;
  Fails: array[0..63] of Integer; NF: Integer; P: PByte;
  procedure AddF(L: Integer); begin Fails[NF] := L; Inc(NF); end;
  procedure ReadSlot(Obj: Integer; Absent: Boolean);
  { the entry's (r9) slot of Obj into [rdx], eax 1 (a negative slot undefined, when Absent) }
  var LO, LA: Integer;
  begin
    Mov32RM(jCX, jR9, PtrInt(@PICEntry(nil)^.Slot));
    LA := -1;
    if Absent then
    begin
      AluRR($85, jCX, jCX, False);
      LA := JccFwd(ccS);
    end;
    MovzxWRM(jR8, Obj, PtrInt(@PObj(nil)^.InlineCap));
    AluRR($39, jCX, jR8, False);
    LO := JccFwd(ccAE);
    MovRMIdx(jAX, Obj, jCX, PtrInt(@PObj(nil)^.Slots));
    MovMR(jDX, 0, jAX);
    MovRI(jAX, 1);
    JB($C3);
    PatchHere(LO);
    AluRR($29, jCX, jR8, False);                                   { sub ecx, r8d }
    MovRM(jAX, Obj, PtrInt(@PObj(nil)^.Overflow));
    MovRMIdx(jAX, jAX, jCX, PtrInt(@PValueArray(nil)^.Data));
    MovMR(jDX, 0, jAX);
    MovRI(jAX, 1);
    JB($C3);
    if Absent then
    begin
      PatchHere(LA);
      MovRI(jAX, VUndefined);
      MovMR(jDX, 0, jAX);
      MovRI(jAX, 1);
      JB($C3);
    end;
  end;
  procedure EmitGetter;
  { the accessor in the entry's (r9) slot of r11: its getter, a compiled function the call stub calls inline (as
    JH_GetPropAcc's 2) or a native, eax 2 and rcx the getter; anything else 0 (JH_GetPropAcc's). A getter that only
    returns a property of its this (TrivGetIC) whose cache's first entry is an own data property of the receiver's
    shape: that property read here instead of the call (eax 1), unless the run is counted or frame-bounded (the
    interpreter charges the getter's instructions and pushes its frame) }
  var LO, LV, LNat, LT1, LT2, LT3, LC1, LC2: Integer;
  begin
    Mov32RM(jCX, jR9, PtrInt(@PICEntry(nil)^.Slot));
    MovzxWRM(jR8, jR11, PtrInt(@PObj(nil)^.InlineCap));
    AluRR($39, jCX, jR8, False);
    LO := JccFwd(ccAE);
    MovRMIdx(jAX, jR11, jCX, PtrInt(@PObj(nil)^.Slots));
    LV := JmpFwd;
    PatchHere(LO);
    AluRR($29, jCX, jR8, False);
    MovRM(jAX, jR11, PtrInt(@PObj(nil)^.Overflow));
    MovRMIdx(jAX, jAX, jCX, PtrInt(@PValueArray(nil)^.Data));
    PatchHere(LV);
    MovRI(jR10, PTR_MASK);
    AluRR($21, jAX, jR10, True);                                   { the accessor cell }
    MovRM(jCX, jAX, PtrInt(@PAccessor(nil)^.Getter));
    MovRR(jR8, jCX);
    ShiftRI(5, jR8, 48, True);
    AluRI(7, jR8, TAG_PTR_HI, False); AddF(JccFwd(ccNE));
    MovRR(jR8, jCX);
    AluRR($21, jR8, jR10, True);                                   { the getter's object }
    CmpBMI(jR8, 4, ckObject); AddF(JccFwd(ccNE));
    CmpBMI(jR8, PtrInt(@PObj(nil)^.OKind), okFunction); LNat := JccFwd(ccNE);
    TestBMI(jR8, PtrInt(@PObj(nil)^.OFlags), 1); AddF(JccFwd(ccNE));
    CmpVar8I(JitVarMultiRealm, 0); AddF(JccFwd(ccNE));
    MovRM(jR8, jR8, PtrInt(@PObj(nil)^.Native));                   { its template }
    JitCmpInstrCounted;
    LC1 := JccFwd(ccNE);
    JitCmpFrameBound; LC2 := JccFwd(ccNE);
    MovRM(jAX, jR8, PtrInt(@PFuncTemplate(nil)^.TrivGetIC));
    AluRR($85, jAX, jAX, True); LT1 := JccFwd(ccE);
    MovRM(jR10, jDI, PtrInt(@PObj(nil)^.Shape));
    CmpRM(jR10, jAX, PtrInt(@PPropIC(nil)^.Poly0) + PtrInt(@PICEntry(nil)^.Shape)); LT2 := JccFwd(ccNE);
    MovzxBRM(jR10, jDI, PtrInt(@PObj(nil)^.OKind));                { (rcx keeps the getter) }
    Cmp32RM(jR10, jAX, PtrInt(@PPropIC(nil)^.Poly0) + PtrInt(@PICEntry(nil)^.Kind)); LT3 := JccFwd(ccNE);
    LeaRM(jR9, jAX, PtrInt(@PPropIC(nil)^.Poly0));
    ReadSlot(jDI, False);
    PatchHere(LC1); PatchHere(LC2); PatchHere(LT1); PatchHere(LT2); PatchHere(LT3);
    CmpBMI(jR8, PtrInt(@PFuncTemplate(nil)^.JitState), 1); AddF(JccFwd(ccNE));
    TestBMI(jR8, PtrInt(@PFuncTemplate(nil)^.JitCallKind), 1); AddF(JccFwd(ccE));
    MovsxdRM(jAX, jR8, PtrInt(@PFuncTemplate(nil)^.EntryPC));
    MovRM(jR8, jR8, PtrInt(@PFuncTemplate(nil)^.JitTable));
    MovRMIdx(jAX, jR8, jAX, 0);
    AluRR($85, jAX, jAX, True); AddF(JccFwd(ccE));
    MovRI(jAX, 2);
    JB($C3);
    { a native getter (a DataView's byteLength): the call stub calls it as compiled code calls a native method; not
      Function.prototype.call, nor %ThrowTypeError% (it reads the key JH_GetPropAcc gives it), one realm }
    PatchHere(LNat);
    CmpBMI(jR8, PtrInt(@PObj(nil)^.OKind), okNative); AddF(JccFwd(ccNE));
    MovRI(jAX, QWord(PtrUInt(@FuncCallNative)));
    MovRM(jAX, jAX, 0);
    CmpRM(jAX, jR8, PtrInt(@PObj(nil)^.Native)); AddF(JccFwd(ccE));
    MovRI(jAX, QWord(PtrUInt(@ThrowerNative)));
    MovRM(jAX, jAX, 0);
    CmpRM(jAX, jR8, PtrInt(@PObj(nil)^.Native)); AddF(JccFwd(ccE));
    CmpVar8I(JitVarMultiRealm, 0); AddF(JccFwd(ccNE));
    MovRI(jAX, 2);
    JB($C3);
  end;
  procedure EmitFound(Absent: Boolean);
  { the entry r9 for receiver rdi: an own data property, or a prototype's (its walk) }
  var LProto, LWalk, LRead, LNoVer: Integer;
  begin
    MovzxBRM(jCX, jDI, PtrInt(@PObj(nil)^.OKind));
    Cmp32RM(jCX, jR9, PtrInt(@PICEntry(nil)^.Kind));
    LProto := JccFwd(ccNE);
    ReadSlot(jDI, Absent);
    { a prototype's: the kind the receiver's, no accessor, Depth hops (each object before the holder of the
      entry's version when it is a dictionary, each prototype the entry's holder) }
    PatchHere(LProto);
    JRex(False, jCX, 0, jR9); JB($3A); JMem(jCX, jR9, PtrInt(@PICEntry(nil)^.Kind));   { cmp cl, [r9 + Kind] }
    AddF(JccFwd(ccNE));
    { (an accessor's entry: the same walk, then its getter: the IC's gets only) }
    if Absent then
    begin
      CmpBMI(jR9, PtrInt(@PICEntry(nil)^.Acc), 0);
      AddF(JccFwd(ccNE));
    end;
    MovzxBRM(jR8, jR9, PtrInt(@PICEntry(nil)^.Depth));
    MovzxBRM(jR11, jR9, PtrInt(@PICEntry(nil)^.VerMask));
    MovRR(jAX, jDI);
    AluRR($31, jCX, jCX, False);
    LWalk := JitLen;
    AluRR($39, jCX, jR8, False);                                   { cmp ecx, r8d }
    LRead := JccFwd(ccGE);
    JB($41); JB($0F); JB($A3); JB($CB);                            { bt r11d, ecx }
    LNoVer := JccFwd(ccAE);
    MovRM(jR10, jAX, PtrInt(@PObj(nil)^.Shape));
    Mov32RM(jR10, jR10, PtrInt(@PShape(nil)^.Version));
    SibOp(0, False, [$3B], jR10, jR9, jCX, 2, PtrInt(@PICEntry(nil)^.Vers));   { cmp r10d, [r9 + rcx*4 + Vers] }
    AddF(JccFwd(ccNE));
    PatchHere(LNoVer);
    MovRM(jAX, jAX, PtrInt(@PObj(nil)^.Shape));
    MovRM(jAX, jAX, PtrInt(@PShape(nil)^.Proto));
    MovRI(jR10, PTR_MASK);
    AluRR($21, jAX, jR10, True);
    MovRM(jR10, jAX, PtrInt(@PObj(nil)^.Shape));
    SibOp(0, True, [$3B], jR10, jR9, jCX, 3, PtrInt(@PICEntry(nil)^.Holder));  { cmp r10, [r9 + rcx*8 + Holder] }
    AddF(JccFwd(ccNE));
    AluRI(0, jCX, 1, False);
    JB($E9); JD(Cardinal(LWalk - (JitLen + 4)));
    PatchHere(LRead);
    MovRR(jR11, jAX);
    if not Absent then
    begin
      CmpBMI(jR9, PtrInt(@PICEntry(nil)^.Acc), 0);
      LRead := JccFwd(ccNE);
      ReadSlot(jR11, False);
      PatchHere(LRead);
      EmitGetter;
    end
    else ReadSlot(jR11, Absent);
  end;
  procedure EmitMegaLookup;
  { the megamorphic cache's entry r9 for receiver rdi (its shape r10) and key rsi (an atom), as KeyedMegaGet looks:
    not for the receiver kinds it leaves, nor a key that may name a typed array's element }
  var LZero: Integer;
  begin
    MovzxBRM(jCX, jDI, PtrInt(@PObj(nil)^.OKind));
    AluRI(7, jCX, okTypedArray, False); AddF(JccFwd(ccE));
    AluRI(7, jCX, okProxy, False); AddF(JccFwd(ccE));
    AluRI(7, jCX, okModuleNS, False); AddF(JccFwd(ccE));
    AluRI(7, jCX, okArgumentsOrd, False); AddF(JccFwd(ccE));
    AluRI(7, jCX, okStringObj, False); AddF(JccFwd(ccE));
    { a key that may be a canonical numeric string (its first character '-', a digit, 'I' or 'N'): KeyedMegaGet's }
    Mov32RM(jR8, jSI, PtrInt(@PStr(nil)^.Len));
    AluRR($85, jR8, jR8, False);
    LZero := JccFwd(ccE);
    TestBMI(jSI, PtrInt(@PStr(nil)^.Hdr.Flags), cfBuffered); AddF(JccFwd(ccNE));
    MovzxWRM(jR8, jSI, PtrInt(@PStr(nil)^.Chars));
    AluRI(7, jR8, Ord('-'), False); AddF(JccFwd(ccE));
    AluRI(7, jR8, Ord('I'), False); AddF(JccFwd(ccE));
    AluRI(7, jR8, Ord('N'), False); AddF(JccFwd(ccE));
    AluRI(5, jR8, Ord('0'), False);
    AluRI(7, jR8, 9, False); AddF(JccFwd(ccBE));
    PatchHere(LZero);
    { the cache's entry for (shape, key) }
    MovRVar(jR9, JitVarMegaICTab);
    AluRR($85, jR9, jR9, True); AddF(JccFwd(ccE));
    MovRM(jR10, jDI, PtrInt(@PObj(nil)^.Shape));
    MovRR(jAX, jR10); ShiftRI(5, jAX, 4, True);
    MovRR(jR8, jSI); ShiftRI(5, jR8, 3, True);
    AluRR($31, jAX, jR8, True);
    MovRR(jR8, jSI); ShiftRI(5, jR8, 15, True);
    AluRR($31, jAX, jR8, True);
    AluRI(4, jAX, (1 shl MEGA_BITS) - 1, False);
    ImulRRI(jAX, jAX, SizeOf(TMegaEntry));
    AluRR($01, jR9, jAX, True);
    CmpRM(jSI, jR9, PtrInt(@PMegaEntry(nil)^.Key)); AddF(JccFwd(ccNE));
    LeaRM(jR9, jR9, PtrInt(@PMegaEntry(nil)^.E));
    CmpRM(jR10, jR9, PtrInt(@PICEntry(nil)^.Shape)); AddF(JccFwd(ccNE));
  end;
begin
  JitRewind(0);
  NF := 0;
  MovRM(jR10, jDI, PtrInt(@PObj(nil)^.Shape));
  LeaRM(jR9, jSI, PtrInt(@PPropIC(nil)^.Poly0));
  CmpRM(jR10, jR9, PtrInt(@PICEntry(nil)^.Shape));
  LFound := JccFwd(ccE);
  MovzxBRM(jR8, jSI, PtrInt(@PPropIC(nil)^.PolyCount));
  AluRI(5, jR8, 1, False);
  LNot1 := JccFwd(ccLE);
  MovRM(jR9, jSI, PtrInt(@PPropIC(nil)^.More));
  LLoop := JitLen;
  CmpRM(jR10, jR9, PtrInt(@PICEntry(nil)^.Shape));
  LFound2 := JccFwd(ccE);
  AluRI(0, jR9, SizeOf(TICEntry), True);
  AluRI(5, jR8, 1, False);
  JB($0F); JB($85); JD(Cardinal(LLoop - (JitLen + 4)));          { jnz the loop }
  LNot2 := JmpFwd;
  PatchHere(LFound); PatchHere(LFound2);
  EmitFound(False);
  { the receiver's shape not among the IC's entries: the megamorphic cache's entry for (shape, the IC's key), as
    ICGetMiss looks first. An absent key's is read here: the IC never holds one, so each get of a property that is not
    there would otherwise call ICGetMiss. A property's goes, in a full IC, into its next More entry as ICGetMiss's
    ICAddEntry does (runs of that shape then find it in the IC), and is read through the copy. (An IC with room takes
    the entry ICGetMiss adds, for its later gets inline) }
  PatchHere(LNot1); PatchHere(LNot2);
  MovRR(jR11, jSI);                                                { r11 the IC }
  MovRM(jSI, jSI, PtrInt(@PPropIC(nil)^.Key));
  EmitMegaLookup;
  Mov32RM(jCX, jR9, PtrInt(@PICEntry(nil)^.Slot));
  AluRR($85, jCX, jCX, False);
  LNot1 := JccFwd(ccS);                                            { an absent key's: read, not copied }
  CmpBMI(jR11, PtrInt(@PPropIC(nil)^.PolyCount), 4);
  AddF(JccFwd(ccB));
  MovzxBRM(jAX, jR11, PtrInt(@PPropIC(nil)^.PolyNext));
  MovRM(jR8, jR11, PtrInt(@PPropIC(nil)^.More));
  ImulRRI(jCX, jAX, SizeOf(TICEntry));
  AluRR($01, jR8, jCX, True);
  AluRI(5, jR8, SizeOf(TICEntry), True);                           { &More^[PolyNext] }
  for K := 0 to SizeOf(TICEntry) div 8 - 1 do
  begin
    MovRM(jCX, jR9, K * 8);
    MovMR(jR8, K * 8, jCX);
  end;
  AluRI(7, jAX, 3, False);
  LNot2 := JccFwd(ccNE);
  MovRI(jAX, 0);
  PatchHere(LNot2);
  AluRI(0, jAX, 1, False);
  JRex(False, jAX, 0, jR11); JB($88); JMem(jAX, jR11, PtrInt(@PPropIC(nil)^.PolyNext));   { mov [r11 + PolyNext], al }
  MovRR(jR9, jR8);
  PatchHere(LNot1);
  EmitFound(True);
  { the keyed get's entry }
  KeyedAt := JitLen;
  EmitMegaLookup;
  EmitFound(True);
  for K := 0 to NF - 1 do PatchHere(Fails[K]);
  AluRR($31, jAX, jAX, False);
  JB($C3);
  P := JitPublish(True);
  if P = nil then Exit;
  JitICGetHitCode := P;
  JitKeyedGetCode := P + KeyedAt;
end;

procedure JitBuildGetterStub;
var L1, L2, L3, LAcc, LCall, LSlow, LGet: Integer; P: PByte;
begin
  JitRewind(0);
  JB($56);                                                         { push rsi: the instruction (rsp aligned) }
  { al 2: the machine-code ICGetHit found a compiled getter (rcx) }
  JB($3C); JB($02);                                                { cmp al, 2 }
  LGet := JccFwd(ccE);
  LAcc := JitLen;
  CallAbs(@JH_GetPropAcc);
  AluRI(7, jAX, 2, False);
  L1 := JccFwd(ccNE);
  LCall := JitLen;
  MovRM(jAX, jR12, PtrInt(@PFrame(nil)^.Tpl));
  Mov32RM(jCX, jAX, PtrInt(@PFuncTemplate(nil)^.MaxRegs));
  AluRR($31, jDX, jDX, False);
  CallAbs(JitCallStub);
  AluRR($85, jAX, jAX, False);
  L2 := JccFwd(ccNE);
  JB($5E);                                                         { pop rsi }
  MovRR(jAX, jSI);
  ShiftRI(5, jAX, 8, True);
  AluRI(4, jAX, $FFFF, False);                                     { eax: A }
  MovRM(jCX, jR12, PtrInt(@PFrame(nil)^.Tpl));
  MovsxdRM(jCX, jCX, PtrInt(@PFuncTemplate(nil)^.MaxRegs));
  MovRMIdx(jDX, jBX, jCX, 0);
  MovMRIdx(jBX, jAX, 0, jDX);
  MovRI(jAX, 1);
  JB($C3);
  { the call stub's 1 (the interpreter's): 2; its -1 (a throw): 0 }
  PatchHere(L2);
  JB($5E);
  AluRI(7, jAX, 1, False);
  L3 := JccFwd(ccNE);
  MovRI(jAX, 2);
  JB($C3);
  PatchHere(L3);
  AluRR($31, jAX, jAX, False);
  JB($C3);
  { JH_GetPropAcc's 1 or 0 }
  PatchHere(L1);
  JB($5E);
  JB($C3);
  { the getter found (rcx, the machine-code ICGetHit's 2): the getter and the receiver at R[MaxRegs] as
    JH_GetPropAcc's 2 leaves them (with room for them, else JH_GetPropAcc), then the call }
  PatchHere(LGet);
  MovRM(jDX, jR12, PtrInt(@PFrame(nil)^.Tpl));
  MovsxdRM(jR8, jDX, PtrInt(@PFuncTemplate(nil)^.MaxRegs));
  MovsxdRM(jAX, jR12, PtrInt(@PFrame(nil)^.Base));
  AluRR($01, jAX, jR8, True);
  AluRI(7, jAX, STACK_MAX - 2, True);
  LSlow := JccFwd(ccAE);
  MovMRIdx(jBX, jR8, 0, jCX);                                      { R[M]: the getter }
  MovRR(jAX, jSI);
  ShiftRI(5, jAX, 24, True);
  AluRI(4, jAX, $FFFF, False);                                     { B }
  MovRMIdx(jAX, jBX, jAX, 0);
  MovMRIdx(jBX, jR8, 8, jAX);                                      { R[M + 1]: the receiver }
  JB($E9); JD(Cardinal(LCall - (JitLen + 4)));
  PatchHere(LSlow);
  JB($E9); JD(Cardinal(LAcc - (JitLen + 4)));
  P := JitPublish(True);
  if P = nil then Exit;
  JitGetterStub := P;
end;

{ opNew's code, shared: rbx R, r12 the frame (its PC already past the instruction), ecx A, edx Argc. A compiled
  base constructor without fields whose XFastNew caches hold (its function's shape, its prototype the root shape's)
  is run inline: this allocated in the nursery as NewObject allocates it (Max(4, ExpectedProps) inline slots, at
  most 16), the registers past the arguments undefined, the frame record (Kind 1, new.target the constructor),
  then its code (its return gives the object). Anything else is XJitNew's. eax: 0 go on, 1 the interpreter runs
  it, -1 a throw. Keeps rbx, r12, rbp (and r13 - r15, its own) }
procedure JitBuildNewStub;
var Slow: array[0..47] of Integer; NSlow, K, L1, L2, L3, LRet0, LRet1, LRet2, LRet3, LRet4, E1, E2, E3,
  LFiThrow: Integer; P: PByte;
  procedure AddS(L: Integer); begin Slow[NSlow] := L; Inc(NSlow); end;
begin
  JitRewind(0);
  NSlow := 0;
  { not a bytecode function (a built-in constructor, a proxy, not callable): straight to XJitNew }
  MovRMIdx(jAX, jBX, jCX, 0);
  TagOf(jR8, jAX);
  AluRI(7, jR8, TAG_PTR_HI, False);
  E1 := JccFwd(ccNE);
  MovRI(jR8, PTR_MASK);
  AluRR($21, jAX, jR8, True);
  CmpBMI(jAX, 4, ckObject); E2 := JccFwd(ccNE);
  CmpBMI(jAX, PtrInt(@PObj(nil)^.OKind), okFunction); E3 := JccFwd(ccNE);
  JB($41); JB($55); JB($41); JB($56); JB($41); JB($57);          { push r13; push r14; push r15: rsp aligned }
  JB($4C); JB($8D); JB($2C); JB($CB);                              { lea r13, [rbx + rcx * 8]: &R[A] }
  MovRR(jR15, jCX);                                                { r15: A }
  MovRR(jR14, jDX);                                                { r14: Argc }
  CmpVar8I(JitVarMultiRealm, 0); AddS(JccFwd(ccNE));
  MovRI(jDX, QWord(PtrUInt(@GCStress)));
  CmpBMI(jDX, 0, 0); AddS(JccFwd(ccNE));
  MovRM(jAX, jR13, 0);
  TagOf(jDX, jAX);
  AluRI(7, jDX, TAG_PTR_HI, False);
  AddS(JccFwd(ccNE));
  MovRI(jDX, PTR_MASK);
  AluRR($21, jAX, jDX, True);
  CmpBMI(jAX, 4, ckObject); AddS(JccFwd(ccNE));
  CmpBMI(jAX, PtrInt(@PObj(nil)^.OKind), okFunction); AddS(JccFwd(ccNE));
  TestBMI(jAX, PtrInt(@PObj(nil)^.OFlags), 2); AddS(JccFwd(ccNE));
  MovRM(jSI, jAX, PtrInt(@PObj(nil)^.Native));
  CmpBMI(jSI, PtrInt(@PFuncTemplate(nil)^.FastCall), 0); AddS(JccFwd(ccE));
  CmpBMI(jSI, PtrInt(@PFuncTemplate(nil)^.IsGenerator), 0); AddS(JccFwd(ccNE));
  CmpBMI(jSI, PtrInt(@PFuncTemplate(nil)^.IsAsync), 0); AddS(JccFwd(ccNE));
  CmpBMI(jSI, PtrInt(@PFuncTemplate(nil)^.IsArrow), 0); AddS(JccFwd(ccNE));
  CmpBMI(jSI, PtrInt(@PFuncTemplate(nil)^.IsDerived), 0); AddS(JccFwd(ccNE));
  CmpBMI(jSI, PtrInt(@PFuncTemplate(nil)^.IsMethod), 0); L1 := JccFwd(ccE);
  CmpBMI(jSI, PtrInt(@PFuncTemplate(nil)^.IsClassCtor), 0); AddS(JccFwd(ccE));
  PatchHere(L1);
  CmpBMI(jSI, PtrInt(@PFuncTemplate(nil)^.JitState), 1); AddS(JccFwd(ccNE));
  MovRM(jDI, jSI, PtrInt(@PFuncTemplate(nil)^.JitTable));
  MovRM(jDI, jDI, 0);
  AluRR($85, jDI, jDI, True); AddS(JccFwd(ccE));
  { XFastNew's caches: the function's shape, its prototype (an inline slot) the root shape's }
  MovRM(jDX, jSI, PtrInt(@PFuncTemplate(nil)^.CtorFnShape));
  CmpRM(jDX, jAX, PtrInt(@PObj(nil)^.Shape)); AddS(JccFwd(ccNE));
  MovRM(jR8, jSI, PtrInt(@PFuncTemplate(nil)^.CtorRootShape));
  AluRR($85, jR8, jR8, True); AddS(JccFwd(ccE));
  MovsxdRM(jCX, jSI, PtrInt(@PFuncTemplate(nil)^.CtorProtoSlot));
  MovzxWRM(jDX, jAX, PtrInt(@PObj(nil)^.InlineCap));
  AluRR($39, jCX, jDX, False); AddS(JccFwd(ccAE));
  MovRMIdx(jDX, jAX, jCX, PtrInt(@PObj(nil)^.Slots));
  CmpRM(jDX, jR8, PtrInt(@PShape(nil)^.Proto)); AddS(JccFwd(ccNE));
  { this: Max(4, ExpectedProps) inline slots (at most 16), bumped from the nursery (full: XJitNew's) }
  Mov32RM(jR10, jSI, PtrInt(@PFuncTemplate(nil)^.ExpectedProps));
  AluRI(7, jR10, 4, False); L1 := JccFwd(ccGE);
  MovRI(jR10, 4);
  PatchHere(L1);
  AluRI(7, jR10, 16, False); AddS(JccFwd(ccG));
  MovRR(jR11, jR10);
  ShiftRI(4, jR11, 3, True);
  AluRI(0, jR11, 64, True);                                        { r11: the size }
  MovRVar(jCX, JitVarNurseryTop);
  JRex(True, jDX, jR11, jCX); JB($8D); JB($04 or ((jDX and 7) shl 3)); JB(((jR11 and 7) shl 3) or (jCX and 7));  { lea rdx, [rcx + r11] }
  MovRVar(jR9, JitVarNurseryLimit);
  AluRR($39, jDX, jR9, True); AddS(JccFwd(ccA));
  MovVarR(JitVarNurseryTop, jDX);
  MovRI(jDX, QWord(ckObject) shl 32);
  AluRR($09, jDX, jR11, True);
  MovMR(jCX, 0, jDX);
  MovMR(jCX, PtrInt(@PObj(nil)^.Shape), jR8);
  AluRR($31, jDX, jDX, False);
  MovMR(jCX, PtrInt(@PObj(nil)^.Elements), jDX);
  MovMR(jCX, PtrInt(@PObj(nil)^.Overflow), jDX);
  MovMR(jCX, PtrInt(@PObj(nil)^.Native), jDX);
  MovRI(jDX, QWord(okPlain) shl 16);
  AluRR($09, jDX, jR10, True);
  MovMR(jCX, PtrInt(@PObj(nil)^.InlineCap), jDX);
  MovRI(jDX, VUndefined);
  MovMR(jCX, PtrInt(@PObj(nil)^.Aux1), jDX);
  MovMR(jCX, PtrInt(@PObj(nil)^.Aux2), jDX);
  AluRR($31, jR11, jR11, False);
  L2 := JitLen;
  MovMRIdx(jCX, jR11, PtrInt(@PObj(nil)^.Slots), jDX);
  AluRI(0, jR11, 1, True);
  AluRR($39, jR11, jR10, True);
  JB($0F); JB($8C); JD(Cardinal(L2 - (JitLen + 4)));              { jl the loop }
  MovRI(jDX, QWord(TAG_PTR_HI) shl 48);
  AluRR($09, jCX, jDX, True);
  MovMR(jR13, 8, jCX);                                             { R[A + 1]: this }
  { the class's fields first: its compiled initializer (XJitFieldInit: 1 done, 0 XJitNew's, -1 a throw); it can
    collect, so the template and the entry are read again after it }
  MovRM(jDX, jSI, PtrInt(@PFuncTemplate(nil)^.FieldInit));
  AluRR($85, jDX, jDX, True);
  L1 := JccFwd(ccE);
  { (under a frame bound XJitNew's, which leaves it to the interpreter: the fields would run below the constructor's
    frame, a frame shallower than its) }
  JitCmpFrameBound; AddS(JccFwd(ccNE));
  MovRR(jDI, jR12);
  MovRR(jSI, jR15);
  MovRM(jDX, jR13, 0);
  MovRI(jAX, PTR_MASK);
  AluRR($21, jDX, jAX, True);
  MovRM(jDX, jDX, PtrInt(@PObj(nil)^.Native));
  MovRR(jCX, jR14);
  CallAbs(@XJitFieldInit);
  AluRI(7, jAX, 1, False);
  L2 := JccFwd(ccE);
  AluRR($85, jAX, jAX, False);
  AddS(JccFwd(ccE));
  MovRI(jAX, $FFFFFFFF);
  LFiThrow := JmpFwd;
  PatchHere(L2);
  MovRM(jAX, jR13, 0);
  MovRI(jDX, PTR_MASK);
  AluRR($21, jAX, jDX, True);
  MovRM(jSI, jAX, PtrInt(@PObj(nil)^.Native));
  MovRM(jDI, jSI, PtrInt(@PFuncTemplate(nil)^.JitTable));
  MovRM(jDI, jDI, 0);
  PatchHere(L1);
  { room for the frame and its registers, the native stack }
  MovsxdRM(jCX, jR12, PtrInt(@PFrame(nil)^.Base));
  AluRR($01, jCX, jR15, True);
  AluRI(0, jCX, 1, True);                                          { rcx: the callee's Base }
  MovsxdRM(jDX, jSI, PtrInt(@PFuncTemplate(nil)^.MaxRegs));
  JRex(True, jR8, jDX, jCX); JB($8D); JB($04 or ((jR8 and 7) shl 3)); JB(((jDX and 7) shl 3) or (jCX and 7));  { lea r8, [rcx + rdx] }
  AluRI(7, jR8, STACK_MAX - 4, True); AddS(JccFwd(ccAE));      { (the callee's fill may write 3 slots past it) }
  Mov32RVar(jR9, JitVarFrameTop);
  JitCmpFrameLimit(jR9, jR10); AddS(JccFwd(ccGE));
  MovRVar(jR11, JitVarStackFloor);
  AluRR($39, jSP, jR11, True); AddS(JccFwd(ccB));                 { cmp rsp, the floor }
  { the frame record Frames[FrameTop]: Kind 1, new.target the constructor }
  MovRVar(jAX, JitVarFrames);
  ImulRRI(jR10, jR9, SizeOf(TFrame));
  AluRR($01, jAX, jR10, True);
  MovRM(jR10, jR13, 0);
  MovMR(jAX, PtrInt(@PFrame(nil)^.Closure), jR10);
  MovMR(jAX, PtrInt(@PFrame(nil)^.NewTarget), jR10);
  MovMR(jAX, PtrInt(@PFrame(nil)^.Tpl), jSI);
  Mov32MR(jAX, PtrInt(@PFrame(nil)^.Base), jCX);
  Mov32MI(jAX, PtrInt(@PFrame(nil)^.PC), 0);
  LeaRM(jR10, jCX, -1);
  Mov32MR(jAX, PtrInt(@PFrame(nil)^.RetIdx), jR10);
  Mov32MR(jAX, PtrInt(@PFrame(nil)^.Argc), jR14);
  Mov8MI(jAX, PtrInt(@PFrame(nil)^.Kind), 1);
  AluRI(0, jR9, 1, False);
  Mov32VarR(JitVarFrameTop, jR9);
  { StackTop: the callee's registers' end, never below the caller's (a collection scans those) }
  Mov32RVar(jR10, JitVarStackTop);
  AluRR($39, jR8, jR10, False);                                    { cmp r8d, r10d }
  JRex(False, jR8, 0, jR10); JB($0F); JB($4C); JModRR(jR8, jR10);  { cmovl r8d, r10d }
  Mov32VarR(JitVarStackTop, jR8);
  { the constructor's code: R', its entry, the frame, nested (1) }
  MovRM(jR11, jSI, PtrInt(@PFuncTemplate(nil)^.JitCall));
  MovRR(jSI, jDI);
  LeaRM(jDI, jR13, 8);
  MovRR(jDX, jAX);
  MovRI(jCX, 1);
  JRex(False, 0, 0, jR11); JB($FF); JB($D0 or (jR11 and 7));   { call r11 }
  AluRI(7, jAX, -2, False);
  L1 := JccFwd(ccNE);
  { returned (the object in R[A]): this frame's StackTop }
  MovRM(jR10, jR12, PtrInt(@PFrame(nil)^.Tpl));
  Mov32RM(jCX, jR10, PtrInt(@PFuncTemplate(nil)^.MaxRegs));
  JRex(False, jCX, 0, jR12); JB($03); JMem(jCX, jR12, PtrInt(@PFrame(nil)^.Base));   { add ecx, Base }
  Mov32VarR(JitVarStackTop, jCX);
  AluRR($31, jAX, jAX, False);
  LRet0 := JmpFwd;
  PatchHere(L1);
  { stopped part way or threw: XJitCallPost (0 goes on, else a throw) }
  MovRR(jDI, jR12);
  MovRR(jSI, jR15);
  JRex(False, jDX, 0, jAX); JB($8B); JModRR(jDX, jAX);         { mov edx, eax }
  CallAbs(@XJitCallPost);
  AluRR($85, jAX, jAX, False);
  LRet1 := JccFwd(ccE);
  MovRI(jAX, $FFFFFFFF);
  LRet2 := JmpFwd;
  { anything else: XJitNew (0 done, 1 the interpreter's, -1 a throw) }
  for K := 0 to NSlow - 1 do PatchHere(Slow[K]);
  MovRR(jDI, jR12);
  MovRR(jSI, jR15);
  MovRR(jDX, jR14);
  CallAbs(@XJitNew);
  AluRR($85, jAX, jAX, False);
  LRet3 := JccFwd(ccE);
  AluRI(7, jAX, 1, False);
  LRet4 := JccFwd(ccE);
  MovRI(jAX, $FFFFFFFF);
  PatchHere(LRet0); PatchHere(LRet1); PatchHere(LRet2); PatchHere(LRet3); PatchHere(LRet4); PatchHere(LFiThrow);
  JB($41); JB($5F); JB($41); JB($5E); JB($41); JB($5D); JB($C3);  { pop r15; pop r14; pop r13; ret }
  { the early way out: XJitNew(Fr, A, Argc) as a tail call (its 0 / 1 / -1 is the stub's) }
  PatchHere(E1); PatchHere(E2); PatchHere(E3);
  MovRR(jDI, jR12);
  JRex(False, jSI, 0, jCX); JB($8B); JModRR(jSI, jCX);         { mov esi, ecx }
  MovRI(jAX, QWord(PtrUInt(@XJitNew)));
  JB($FF); JB($E0);                                             { jmp rax }
  P := JitPublish(True);
  if P = nil then Exit;
  JitNewStub := P;
end;

const
  { the most registers a resume entry copies (JitEmitResume), and so a template with direct steps has }
  MAX_RESUME_REGS = 64;

{ the resume entry of generator template T's code (T^.JitResume), which JitGenStepStub calls for a generator of T
  with rdi Fr, esi A, rax the generator's object, [rsp + 8] a slot for the old StackTop and [rsp + 16] the
  generator (a slot for the frame): the generic path's resume with T's constants, its registers copied 16 bytes a
  move, then the code's own prologue and a jump to the suspension's entry. Anything the generic path would leave to
  JitGenStep, or a suspension with upvalues where T can have them, returns -6 before any change; a suspension's
  handlers go back on the handler stack (where T has opTry) when they fit without growing it. The
  code returns as from its prologue: -5 for its own suspension (JitYieldFast), else JitGenStepAfter's Res. Its
  offset in the code, -1 when T's registers are too many for the copy to be worth unrolling }
function JitEmitResume(T: PFuncTemplate): Integer;
var MR, K, L1, L2: Integer; Fail: array[0..15] of Integer; NFail: Integer;   { (at most 9 checks) }
  procedure AddF(L: Integer); begin Fail[NFail] := L; Inc(NFail); end;
  procedure Cmp32MZero(Base, Disp: Integer);                 { cmp dword [Base + Disp], 0 }
  begin JRex(False, 0, 0, Base); JB($83); JMem(7, Base, Disp); JB(0); end;
begin
  Result := -1;
  MR := T^.MaxRegs;
  if (MR <= 0) or (MR > MAX_RESUME_REGS) then Exit;
  Result := JitLen;
  { a suspension at a yield whose step has a direct copy (JitEmitDirect): that first (its jump patched there), unless
    the run is counted (a copy charges no instructions; the code's own blocks do) }
  L1 := -1; L2 := -1;
  if JitDYCount > 0 then
  begin
    JitCmpInstrCounted;
    L1 := JccFwd(ccNE);
    { nor where the generic step's frame would be refused (FramesFull: at the frame bound, or an abort that dropped
      it to 0): the normal path's checks then leave the step to JitGenStep, which throws as the interpreter does }
    Mov32RVar(jR11, JitVarFrameLimit);
    AluRI(5, jR11, 2, False);
    Mov32RVar(jR8, JitVarFrameTop);
    AluRR($39, jR8, jR11, False);
    L2 := JccFwd(ccGE);
  end;
  for K := 0 to JitDYCount - 1 do
  begin
    JB($81); JMem(7, jAX, PtrInt(@PObj(nil)^.Pad)); JD(Cardinal(JitDYield[K].Y + 1));   { cmp dword [rax + Pad] }
    JitDYield[K].Disp := JccFwd(ccE);
  end;
  if L1 >= 0 then PatchHere(L1);
  if L2 >= 0 then PatchHere(L2);
  JitDNormalAt := JitLen;
  NFail := 0;
  { the checks (nothing changed yet): an entry at its suspension (r10), room on the value stack (r9 Base, the old
    top), a free frame, the JIT depth, the machine stack (the code's prologue and the stub's pushes below rsp) }
  Mov32RM(jR10, jAX, PtrInt(@PObj(nil)^.Pad));
  MovRI(jR11, QWord(PtrUInt(T)));
  MovRM(jR11, jR11, PtrInt(@PFuncTemplate(nil)^.JitTable));
  MovRMIdx(jR10, jR11, jR10, 0);
  AluRR($85, jR10, jR10, True); AddF(JccFwd(ccE));
  Mov32RVar(jR9, JitVarStackTop);
  LeaRM(jR11, jR9, MR + 4);
  AluRI(7, jR11, STACK_MAX, True); AddF(JccFwd(ccGE));
  Mov32RVar(jR11, JitVarFrameLimit);
  AluRI(5, jR11, 2, False);
  Mov32RVar(jR8, JitVarFrameTop);
  AluRR($39, jR8, jR11, False); AddF(JccFwd(ccGE));            { FramesFull }
  Mov32RVar(jR11, JitVarJitDepth);
  Mov32RVar(jR8, JitVarJitDepthMax);
  AluRR($39, jR11, jR8, False); AddF(JccFwd(ccGE));            { JitTooDeep }
  MovRVar(jR11, JitVarStackFloor);
  LeaRM(jR8, jSP, -64);
  AluRR($39, jR8, jR11, True); AddF(JccFwd(ccB));
  { r8: the frame's RetIdx (Fr^.Base + A); rsi: the state array }
  Mov32RM(jR8, jDI, PtrInt(@PFrame(nil)^.Base));
  AluRR($01, jR8, jSI, False);
  MovRM(jSI, jAX, PtrInt(@PObj(nil)^.Aux2));
  MovRI(jR11, PTR_MASK);
  AluRR($21, jSI, jR11, True);
  { rcx: NH, the handlers to put back (word MR + 2; none where T has no opTry); no upvalues to reopen (word
    MR + 3 + NH * 2), checked where T can have them; room for the handlers on the handler stack without growing it }
  if T^.NoHandlers then AluRR($31, jCX, jCX, False)
  else
  begin
    MovsxdRM(jCX, jSI, PtrInt(@PValueArray(nil)^.Data) + (MR + 2) * 8);
    AluRR($85, jCX, jCX, True); AddF(JccFwd(ccL));
  end;
  if not T^.NoCaptures then
  begin
    MovRR(jDX, jCX);
    ShiftRI(4, jDX, 4, True);
    AluRR($01, jDX, jSI, True);
    Cmp32MZero(jDX, PtrInt(@PValueArray(nil)^.Data) + (MR + 3) * 8); AddF(JccFwd(ccNE));
  end;
  if not T^.NoHandlers then
  begin
    AluRR($85, jCX, jCX, True);
    L1 := JccFwd(ccE);
    MovRVar(jDX, JitVarHandlers);
    AluRR($85, jDX, jDX, True); AddF(JccFwd(ccE));
    Mov32RVar(jR11, JitVarHandlerTop);
    AluRR($01, jR11, jCX, True);
    AluRI(5, jR11, 1, True);
    CmpRM(jR11, jDX, -8); AddF(JccFwd(ccG));                     { the last one past High(Handlers) }
    PatchHere(L1);
  end;
  { the code's prologue: push rbx; push r12; push rbp; push r13; push r14 (the slots now [rsp + 48], [rsp + 56]);
    r13 NH until the code's registers are set }
  JB($53); JB($41); JB($54); JB($55); JB($41); JB($55); JB($41); JB($56);
  MovRR(jR13, jCX);
  { rbx: R = @VStack[Base]; its MR registers from the state array (as the generic path: past the suspension's live
    ones the array holds values the collector may see, in registers written before they are read) }
  MovRVar(jBX, JitVarVStack);
  MovRR(jDX, jR9);
  ShiftRI(4, jDX, 3, True);
  AluRR($01, jBX, jDX, True);
  for K := 0 to MR div 2 - 1 do
  begin
    JB($0F); JB($10); JMem(0, jSI, PtrInt(@PValueArray(nil)^.Data) + K * 16);   { movups xmm0, [rsi + Data + 16K] }
    JB($0F); JB($11); JMem(0, jBX, K * 16);                                     { movups [rbx + 16K], xmm0 }
  end;
  if Odd(MR) then
  begin
    MovRM(jDX, jSI, PtrInt(@PValueArray(nil)^.Data) + (MR - 1) * 8);
    MovMR(jBX, (MR - 1) * 8, jDX);
  end;
  { the resume register undefined (word MR: r, -1 none); a yield*'s code -2 - r: R[r] undefined, R[r + 1] 0 (next) }
  MovsxdRM(jR11, jSI, PtrInt(@PValueArray(nil)^.Data) + MR * 8);
  MovRI(jDX, VUndefined);
  AluRR($85, jR11, jR11, True);
  L1 := JccFwd(ccL);
  MovMRIdx(jBX, jR11, 0, jDX);
  L2 := JmpFwd;
  PatchHere(L1);
  AluRI(7, jR11, -1, True);
  L1 := JccFwd(ccE);
  JRex(True, 0, 0, jR11); JB($F7); JModRR(3, jR11);                 { neg r11: r + 2 }
  MovMRIdx(jBX, jR11, -16, jDX);
  MovRI(jDI, MkInt(0));
  MovMRIdx(jBX, jR11, -8, jDI);
  PatchHere(L1); PatchHere(L2);
  { r12: the frame Frames[FrameTop], as the generic path's }
  Mov32RVar(jCX, JitVarFrameTop);
  MovRVar(jR12, JitVarFrames);
  ImulRRI(jR11, jCX, SizeOf(TFrame));
  AluRR($01, jR12, jR11, True);
  MovRM(jR11, jAX, PtrInt(@PObj(nil)^.Aux1));
  MovMR(jR12, PtrInt(@PFrame(nil)^.Closure), jR11);
  MovRM(jR11, jSP, 56);
  MovMR(jR12, PtrInt(@PFrame(nil)^.NewTarget), jR11);
  MovRI(jR11, QWord(PtrUInt(T)));
  MovMR(jR12, PtrInt(@PFrame(nil)^.Tpl), jR11);
  Mov32MR(jR12, PtrInt(@PFrame(nil)^.Base), jR9);
  Mov32RM(jR11, jAX, PtrInt(@PObj(nil)^.Pad));
  Mov32MR(jR12, PtrInt(@PFrame(nil)^.PC), jR11);
  Mov32MR(jR12, PtrInt(@PFrame(nil)^.RetIdx), jR8);
  Mov32MI(jR12, PtrInt(@PFrame(nil)^.Argc), 0);
  Mov8MI(jR12, PtrInt(@PFrame(nil)^.Kind), 4);
  { the handlers back on the handler stack as JitGenResumeHandlers puts them, for the frame (r14 its index) }
  if not T^.NoHandlers then
  begin
    MovRR(jR14, jCX);
    AluRR($85, jR13, jR13, True);
    L1 := JccFwd(ccE);
    MovRVar(jDI, JitVarHandlers);
    Mov32RVar(jDX, JitVarHandlerTop);
    MovRR(jR11, jDX);
    AluRR($01, jR11, jR13, False);
    Mov32VarR(JitVarHandlerTop, jR11);
    ShiftRI(4, jDX, 4, True);
    AluRR($01, jDI, jDX, True);                                      { rdi: Handlers[the old HandlerTop] }
    LeaRM(jR11, jSI, PtrInt(@PValueArray(nil)^.Data) + (MR + 3) * 8);
    L2 := JitLen;
    Mov32MR(jDI, PtrInt(@THandler(nil^).Frame), jR14);
    Mov32RM(jDX, jR11, 0);
    AluRI(4, jDX, $0FFFFFFF, False);
    Mov32MR(jDI, PtrInt(@THandler(nil^).PC), jDX);
    Mov32RM(jDX, jR11, 0);
    ShiftRI(5, jDX, 28, False);
    Mov32MR(jDI, PtrInt(@THandler(nil^).Kind), jDX);
    Mov32RM(jDX, jR11, 8);
    AluRR($01, jDX, jR9, False);
    Mov32MR(jDI, PtrInt(@THandler(nil^).ExcIdx), jDX);
    AluRI(0, jDI, SizeOf(THandler), True);
    AluRI(0, jR11, 16, True);
    AluRI(5, jR13, 1, True);
    JB($0F); JB($8F); JD(Cardinal(L2 - (JitLen + 4)));                { jg the next handler }
    PatchHere(L1);
  end;
  AluRI(0, jCX, 1, False);
  Mov32VarR(JitVarFrameTop, jCX);
  { StackTop the registers' end; the generator running (SetKindFlags 2); GenYielded false; one level deeper }
  LeaRM(jCX, jR9, MR);
  Mov32VarR(JitVarStackTop, jCX);
  MovzxBRM(jCX, jAX, PtrInt(@PObj(nil)^.OFlags));
  AluRI(4, jCX, ofObjectBits, False);
  AluRI(1, jCX, 2, False);
  JB($88); JMem(jCX, jAX, PtrInt(@PObj(nil)^.OFlags));             { mov [rax + OFlags], cl }
  MovVar8I(JitVarGenYielded, 0);
  AluVar32I(0, JitVarJitDepth, 1);
  { the stub's slots: the old top, the frame }
  MovMR(jSP, 48, jR9);
  MovMR(jSP, 56, jR12);
  { the rest of the prologue (rbx R, r12 the frame, ebp 2: a generator step), then the suspension's entry }
  MovRI(jR13, QWord(TAG_PTR_HI) shl 48);
  if Length(T^.ICs) > 0 then MovRI(jR14, QWord(PtrUInt(@T^.ICs[0])));
  MovRI(jBP, 2);
  JB($41); JB($FF); JB($E2);                                         { jmp r10 }
  { not this case: -6, nothing changed }
  for K := 0 to NFail - 1 do PatchHere(Fail[K]);
  MovRI(jAX, $FFFFFFFA);
  JB($C3);
end;

{ JitGenStep's (Fr rdi, A esi, B edx, the generator rcx) common case, without its Pascal frame: a compiled body
  resumed without upvalues to reopen (its state array's upvalue word 0, its resume register -1 or more), its
  handlers back on the handler stack while it has room for them, its registers copied back from the state array,
  its frame pushed, its code called at its suspension's entry. Its own suspension (-5) is the step's 0; any other result JitGenStepAfter's; anything
  the checks leave JitGenStep's whole (a tail call) }
procedure JitBuildGenStepStub;
var Slow: array[0..15] of Integer; NSlow, K, L1, L2, LRet, LOld, LNot5, LFailed: Integer; P: PByte;
  procedure AddS(L: Integer); begin Slow[NSlow] := L; Inc(NSlow); end;
  procedure Mov32RR(Dst, Src: Integer); begin JRex(False, Dst, 0, Src); JB($8B); JModRR(Dst, Src); end;
  procedure PushAll; begin JB($53); JB($55); JB($41); JB($54); JB($41); JB($55); JB($41); JB($56); JB($41); JB($57); end;
  procedure PopAll; begin JB($41); JB($5F); JB($41); JB($5E); JB($41); JB($5D); JB($41); JB($5C); JB($5D); JB($5B); end;
begin
  JitRewind(0);
  NSlow := 0;
  { a generator whose template's code has its own resume entry (JitEmitResume): Fr, A, B and the generator saved,
    a slot for the old top, the entry called with rax the generator's object; its -5 (suspended) is 0 with
    StackTop back, its -6 (not its case) the generic path below with the arguments as they came, anything else
    JitGenStepAfter's with the frame and the old top the entry left in the slots }
  MovRI(jR11, PTR_MASK);
  MovRR(jAX, jCX);
  AluRR($21, jAX, jR11, True);
  MovRM(jR8, jAX, PtrInt(@PObj(nil)^.Aux1));
  AluRR($21, jR8, jR11, True);
  MovRM(jR8, jR8, PtrInt(@PObj(nil)^.Native));
  MovRM(jR9, jR8, PtrInt(@PFuncTemplate(nil)^.JitResume));
  AluRR($85, jR9, jR9, True);
  LOld := JccFwd(ccE);
  JB($57); JB($56); JB($52); JB($51);                                { push rdi; push rsi; push rdx; push rcx }
  AluRI(5, jSP, 8, True);                                            { [rsp] the old top, [rsp + 8] the generator }
  JB($41); JB($FF); JB($D1);                                         { call r9 }
  { -7: a direct step's yield (JitEmitDirect): suspended, nothing to undo }
  AluRI(7, jAX, -7, False);
  L1 := JccFwd(ccNE);
  AluRI(0, jSP, 40, True);
  AluRR($31, jAX, jAX, False);
  JB($C3);                                                           { ret }
  PatchHere(L1);
  AluRI(7, jAX, -5, False);
  LNot5 := JccFwd(ccNE);
  AluVar32I(5, JitVarJitDepth, 1);
  Mov32RM(jCX, jSP, 0);
  Mov32VarR(JitVarStackTop, jCX);
  AluRI(0, jSP, 40, True);
  AluRR($31, jAX, jAX, False);
  JB($C3);                                                           { ret }
  PatchHere(LNot5);
  AluRI(7, jAX, -6, False);
  LFailed := JccFwd(ccE);
  { JitGenStepAfter(Fr, A, B, the frame, its template, Res, the old top at [rsp]) }
  AluVar32I(5, JitVarJitDepth, 1);
  Mov32RR(jR9, jAX);
  MovRM(jCX, jSP, 8);
  MovRM(jR8, jCX, PtrInt(@PFrame(nil)^.Tpl));
  Mov32RM(jDX, jSP, 16);
  Mov32RM(jSI, jSP, 24);
  MovRM(jDI, jSP, 32);
  CallAbs(@JitGenStepAfter);
  AluRI(0, jSP, 40, True);
  JB($C3);                                                           { ret }
  PatchHere(LFailed);
  MovRM(jCX, jSP, 8);
  Mov32RM(jDX, jSP, 16);
  Mov32RM(jSI, jSP, 24);
  MovRM(jDI, jSP, 32);
  AluRI(0, jSP, 40, True);
  PatchHere(LOld);
  { rbx, rbp, r12 - r15 saved, rsp 16-byte aligned (its slot [rsp] JitGenStepAfter's seventh argument); r12 Fr,
    r13 A, r14 B, r15 the generator }
  PushAll;
  AluRI(5, jSP, 8, True);
  MovRR(jR12, jDI);
  Mov32RR(jR13, jSI);
  Mov32RR(jR14, jDX);
  MovRR(jR15, jCX);
  MovRI(jR11, PTR_MASK);
  MovRR(jBX, jCX);
  AluRR($21, jBX, jR11, True);                                       { rbx: G }
  MovRM(jAX, jBX, PtrInt(@PObj(nil)^.Aux1));
  AluRR($21, jAX, jR11, True);
  MovRM(jBP, jAX, PtrInt(@PObj(nil)^.Native));                       { rbp: T }
  CmpBMI(jBP, PtrInt(@PFuncTemplate(nil)^.JitState), 1); AddS(JccFwd(ccNE));
  MovRM(jR10, jBP, PtrInt(@PFuncTemplate(nil)^.JitTable));
  Mov32RM(jAX, jBX, PtrInt(@PObj(nil)^.Pad));
  MovRMIdx(jR10, jR10, jAX, 0);                                      { r10: the entry at its suspension }
  AluRR($85, jR10, jR10, True); AddS(JccFwd(ccE));
  MovsxdRM(jR8, jBP, PtrInt(@PFuncTemplate(nil)^.MaxRegs));          { r8: MR }
  Mov32RVar(jR9, JitVarStackTop);                                      { r9: Base, the old top }
  MovRR(jAX, jR9);
  AluRR($01, jAX, jR8, True);
  AluRI(0, jAX, 4, True);
  AluRI(7, jAX, STACK_MAX, True); AddS(JccFwd(ccGE));
  Mov32RVar(jAX, JitVarFrameLimit);
  AluRI(5, jAX, 2, False);
  Mov32RVar(jCX, JitVarFrameTop);
  AluRR($39, jCX, jAX, False); AddS(JccFwd(ccGE));                   { FramesFull }
  Mov32RVar(jAX, JitVarJitDepth);
  Mov32RVar(jCX, JitVarJitDepthMax);
  AluRR($39, jAX, jCX, False); AddS(JccFwd(ccGE));                   { JitTooDeep }
  MovRVar(jAX, JitVarStackFloor);
  AluRR($39, jSP, jAX, True); AddS(JccFwd(ccB));
  MovRM(jDX, jBX, PtrInt(@PObj(nil)^.Aux2));
  AluRR($21, jDX, jR11, True);                                       { rdx: the state array }
  MovRR(jSI, jR8);
  ShiftRI(4, jSI, 3, True);
  AluRR($01, jSI, jDX, True);                                        { rsi + Data: its word MR }
  MovsxdRM(jAX, jSI, PtrInt(@PValueArray(nil)^.Data) + 16);         { rax: NH, its handlers }
  AluRR($85, jAX, jAX, True); AddS(JccFwd(ccL));
  MovRR(jCX, jAX);
  ShiftRI(4, jCX, 4, True);
  AluRR($01, jCX, jSI, True);
  Mov32RM(jCX, jCX, PtrInt(@PValueArray(nil)^.Data) + 24);           { its word MR + 3 + NH * 2: upvalues }
  AluRR($85, jCX, jCX, False); AddS(JccFwd(ccNE));
  { its handlers back on the handler stack as JitGenResumeHandlers puts them (the frame FrameTop, the one it
    pushes), when they fit without growing it; nothing exits from here on. rdx the state array again after }
  AluRR($85, jAX, jAX, True);
  L1 := JccFwd(ccE);
  MovRVar(jDI, JitVarHandlers);
  AluRR($85, jDI, jDI, True); AddS(JccFwd(ccE));
  Mov32RVar(jCX, JitVarHandlerTop);
  MovRR(jR11, jCX);
  AluRR($01, jR11, jAX, True);
  AluRI(5, jR11, 1, True);
  CmpRM(jR11, jDI, -8); AddS(JccFwd(ccG));                           { the last one past High(Handlers) }
  MovRR(jDX, jCX);
  AluRR($01, jDX, jAX, False);
  Mov32VarR(JitVarHandlerTop, jDX);
  ShiftRI(4, jCX, 4, True);                                          { (SizeOf(THandler)) }
  AluRR($01, jDI, jCX, True);                                        { rdi: Handlers[HandlerTop] }
  LeaRM(jR11, jSI, PtrInt(@PValueArray(nil)^.Data) + 24);            { r11: its words MR + 3 + J * 2, MR + 4 + J * 2 }
  L2 := JitLen;
  Mov32RVar(jCX, JitVarFrameTop);
  Mov32MR(jDI, PtrInt(@THandler(nil^).Frame), jCX);
  Mov32RM(jDX, jR11, 0);
  Mov32RR(jCX, jDX);
  AluRI(4, jDX, $0FFFFFFF, False);
  Mov32MR(jDI, PtrInt(@THandler(nil^).PC), jDX);
  ShiftRI(5, jCX, 28, False);
  Mov32MR(jDI, PtrInt(@THandler(nil^).Kind), jCX);
  Mov32RM(jDX, jR11, 8);
  AluRR($01, jDX, jR9, False);
  Mov32MR(jDI, PtrInt(@THandler(nil^).ExcIdx), jDX);
  AluRI(0, jDI, SizeOf(THandler), True);
  AluRI(0, jR11, 16, True);
  AluRI(5, jAX, 1, True);
  JB($0F); JB($8F); JD(Cardinal(L2 - (JitLen + 4)));                { jg the next handler }
  MovRI(jR11, PTR_MASK);
  MovRM(jDX, jBX, PtrInt(@PObj(nil)^.Aux2));
  AluRR($21, jDX, jR11, True);
  PatchHere(L1);
  { the registers: R (rdi) = @VStack[Base], all MR of them from the state array (as CopyValues: four at a time,
    then one); r11 the resume register (word MR). Past its first NLive the array holds what the suspension did not
    save: undefined, or a value an earlier suspension saved there (live in the array, so the collector may see it
    on the stack), in a register written before it is read }
  MovRR(jCX, jR8);                                                   { rcx: MR }
  MovsxdRM(jR11, jSI, PtrInt(@PValueArray(nil)^.Data));
  LeaRM(jSI, jDX, PtrInt(@PValueArray(nil)^.Data));
  MovRVar(jAX, JitVarVStack);
  MovRR(jDI, jR9);
  ShiftRI(4, jDI, 3, True);
  AluRR($01, jDI, jAX, True);
  MovRR(jDX, jDI);
  AluRI(7, jCX, 4, True);
  L1 := JccFwd(ccL);
  L2 := JitLen;
  JB($0F); JB($10); JMem(0, jSI, 0);                                 { movups xmm0, [rsi] }
  JB($0F); JB($10); JMem(1, jSI, 16);                                { movups xmm1, [rsi + 16] }
  JB($0F); JB($11); JMem(0, jDX, 0);                                 { movups [rdx], xmm0 }
  JB($0F); JB($11); JMem(1, jDX, 16);                                { movups [rdx + 16], xmm1 }
  AluRI(0, jSI, 32, True);
  AluRI(0, jDX, 32, True);
  AluRI(5, jCX, 4, True);
  AluRI(7, jCX, 4, True);
  JB($0F); JB($8D); JD(Cardinal(L2 - (JitLen + 4)));                { jge the quads }
  PatchHere(L1);
  AluRR($85, jCX, jCX, True);
  L1 := JccFwd(ccLE);
  L2 := JitLen;
  MovRM(jAX, jSI, 0);
  MovMR(jDX, 0, jAX);
  AluRI(0, jSI, 8, True);
  AluRI(0, jDX, 8, True);
  AluRI(5, jCX, 1, True);
  JB($0F); JB($8F); JD(Cardinal(L2 - (JitLen + 4)));                { jg the rest }
  PatchHere(L1);
  MovRI(jAX, VUndefined);
  { the resume register undefined (r11, -1 none); a yield*'s code -2 - r: R[r] undefined, R[r + 1] 0 (next) }
  AluRR($85, jR11, jR11, True);
  L1 := JccFwd(ccL);
  MovMRIdx(jDI, jR11, 0, jAX);
  L2 := JmpFwd;
  PatchHere(L1);
  AluRI(7, jR11, -1, True);
  L1 := JccFwd(ccE);
  JRex(True, 0, 0, jR11); JB($F7); JModRR(3, jR11);                 { neg r11: r + 2 }
  MovMRIdx(jDI, jR11, -16, jAX);
  MovRI(jCX, MkInt(0));
  MovMRIdx(jDI, jR11, -8, jCX);
  PatchHere(L1); PatchHere(L2);
  { the frame Frames[FrameTop] (rax), as XGenInline's }
  Mov32RVar(jCX, JitVarFrameTop);
  MovRVar(jAX, JitVarFrames);
  ImulRRI(jR11, jCX, SizeOf(TFrame));
  AluRR($01, jAX, jR11, True);
  MovRM(jR11, jBX, PtrInt(@PObj(nil)^.Aux1));
  MovMR(jAX, PtrInt(@PFrame(nil)^.Closure), jR11);
  MovMR(jAX, PtrInt(@PFrame(nil)^.NewTarget), jR15);
  MovMR(jAX, PtrInt(@PFrame(nil)^.Tpl), jBP);
  Mov32MR(jAX, PtrInt(@PFrame(nil)^.Base), jR9);
  Mov32RM(jR11, jBX, PtrInt(@PObj(nil)^.Pad));
  Mov32MR(jAX, PtrInt(@PFrame(nil)^.PC), jR11);
  Mov32RM(jR11, jR12, PtrInt(@PFrame(nil)^.Base));
  AluRR($01, jR11, jR13, False);
  Mov32MR(jAX, PtrInt(@PFrame(nil)^.RetIdx), jR11);
  Mov32MI(jAX, PtrInt(@PFrame(nil)^.Argc), 0);
  Mov8MI(jAX, PtrInt(@PFrame(nil)^.Kind), 4);
  AluRI(0, jCX, 1, False);
  Mov32VarR(JitVarFrameTop, jCX);
  { StackTop the registers' end; the generator running (SetKindFlags 2); GenYielded false; one level deeper }
  MovRR(jCX, jR9);
  AluRR($01, jCX, jR8, False);
  Mov32VarR(JitVarStackTop, jCX);
  MovzxBRM(jCX, jBX, PtrInt(@PObj(nil)^.OFlags));
  AluRI(4, jCX, ofObjectBits, False);
  AluRI(1, jCX, 2, False);
  JB($88); JMem(jCX, jBX, PtrInt(@PObj(nil)^.OFlags));             { mov [rbx + OFlags], cl }
  MovVar8I(JitVarGenYielded, 0);
  Mov32RVar(jCX, JitVarJitDepth);
  AluRI(0, jCX, 1, False);
  Mov32VarR(JitVarJitDepth, jCX);
  { the body's code (R, its entry, the frame, 2: a generator step); rbx the frame and r15 Base across it }
  MovRR(jBX, jAX);
  MovRR(jR15, jR9);
  MovRR(jSI, jR10);
  MovRR(jDX, jBX);
  MovRI(jCX, 2);
  MovRM(jAX, jBP, PtrInt(@PFuncTemplate(nil)^.Jit));
  JB($FF); JB($D0);                                                  { call rax }
  Mov32RVar(jCX, JitVarJitDepth);
  AluRI(5, jCX, 1, False);
  Mov32VarR(JitVarJitDepth, jCX);
  AluRI(7, jAX, -5, False);
  L1 := JccFwd(ccNE);
  Mov32VarR(JitVarStackTop, jR15);
  AluRR($31, jAX, jAX, False);
  LRet := JmpFwd;
  { anything else: JitGenStepAfter(Fr, A, B, the frame, T, Res, Base) }
  PatchHere(L1);
  MovMR(jSP, 0, jR15);
  MovRR(jDI, jR12);
  Mov32RR(jSI, jR13);
  Mov32RR(jDX, jR14);
  MovRR(jCX, jBX);
  MovRR(jR8, jBP);
  Mov32RR(jR9, jAX);
  CallAbs(@JitGenStepAfter);
  PatchHere(LRet);
  AluRI(0, jSP, 8, True);
  PopAll;
  JB($C3);                                                           { ret }
  { not this case: JitGenStep(Fr, A, B, the generator) as a tail call }
  for K := 0 to NSlow - 1 do PatchHere(Slow[K]);
  MovRR(jDI, jR12);
  Mov32RR(jSI, jR13);
  Mov32RR(jDX, jR14);
  MovRR(jCX, jR15);
  AluRI(0, jSP, 8, True);
  PopAll;
  MovRI(jAX, QWord(PtrUInt(@JitGenStep)));
  JB($FF); JB($E0);                                                  { jmp rax }
  P := JitPublish(True);
  if P = nil then Exit;
  JitGenStepStub := P;
end;

{ the slow blocks JitInstr deferred (JitDefer), each back to the instruction after its own }
procedure JitEmitDeferred(T: PFuncTemplate);
var N, K, PC, L1, L2, L3, L4, R: Integer; Saved: Pointer; I: QWord;
begin
  Saved := JitSlow;
  for N := 0 to JitDeferCount - 1 do
  begin
    for K := JitDefer[N].First to JitDefer[N].First + JitDefer[N].Count - 1 do PatchHere(JitDeferJumps[K]);
    JitSlow := JitDefer[N].H;
    PC := JitDefer[N].PC;
    { the instruction's own exits: past its charge }
    JitCurPC := PC;
    if JitDefer[N].Kind in [20, 21, 22] then
    begin
      { opCall's cold block (ecx A and esi Argc and the this flag set before the site's checks), its ways in: 22 an
        object not a function (rax: the stub's second entry, natives), 21 the call's other results (eax:
        JitCallPost, -3 the stub's, else XJitCallPost; ecx and edx again), 20 the stub. Their end: the routine
        called (r8; ecx A, edx Argc and the flag), 0 goes on, 1 the interpreter's from PC, -1 a throw }
      JitSlow := nil;
      I := JitDefer[N].I;
      case JitDefer[N].Kind of
        22:
          begin
            MovRI(jR8, QWord(PtrUInt(JitCallStubObj)));
            JRex(False, jDX, 0, jSI); JB($8B); JModRR(jDX, jSI);     { mov edx, esi }
            JitCallColdJ[0] := JmpFwd;
          end;
        21:
          begin
            MovRI(jCX, Cardinal(JitDefer[N].A));
            MovRI(jDX, Cardinal(InsB(I)) or (((I shr 40) and 1) shl 16));
            MovRI(jR8, QWord(PtrUInt(JitCallPost)));
            JitCallColdJ[1] := JmpFwd;
          end;
        20:
          begin
            MovRI(jR8, QWord(PtrUInt(JitCallStub)));
            JRex(False, jDX, 0, jSI); JB($8B); JModRR(jDX, jSI);     { mov edx, esi }
            PatchHere(JitCallColdJ[0]);
            PatchHere(JitCallColdJ[1]);
            JRex(False, 0, 0, jR8); JB($FF); JB($D0 or (jR8 and 7));  { call r8 }
            AluRR($85, jAX, jAX, False);
            L1 := JccFwd(ccNE);
            if PC + 1 < Length(JitNative) then JmpPC(PC + 1) else JmpExit(PC);
            PatchHere(L1);
            AluRI(7, jAX, 1, False);
            JccExit(ccE, PC);
            JmpEpilogue;
          end;
      end;
      Continue;
    end;
    if JitDefer[N].Kind = 23 then
    begin
      { opGetElem with a key not an int (rcx): a string whose atom is known, of an object, JitKeyedGetCode's hit
        goes on; anything else the helper (below) }
      I := JitDefer[N].I;
      TagOf(jDX, jCX);
      AluRI(7, jDX, TAG_PTR_HI, False);
      L1 := JccFwd(ccNE);
      AluRR($31, jCX, jR13, True);
      CmpBMI(jCX, 4, ckString);
      L2 := JccFwd(ccNE);
      MovRM(jSI, jCX, PtrInt(@PStr(nil)^.Atom));
      AluRR($85, jSI, jSI, True);
      L3 := JccFwd(ccE);
      MovRM(jDI, jBX, Integer((I shr 24) and $FFFF) * 8);
      TagOf(jDX, jDI);
      AluRI(7, jDX, TAG_PTR_HI, False);
      L4 := JccFwd(ccNE);
      AluRR($31, jDI, jR13, True);
      CmpBMI(jDI, 4, ckObject);
      K := JccFwd(ccNE);
      LeaRM(jDX, jBX, JitDefer[N].A * 8);
      CallAbs(JitKeyedGetCode);
      JB($84); JB($C0);                                             { test al, al }
      JccPC(ccNE, PC + 1);
      PatchHere(L1); PatchHere(L2); PatchHere(L3); PatchHere(L4); PatchHere(K);
    end;
    case JitDefer[N].Kind of
      1, 6:
        begin
          if JitDefer[N].Kind = 6 then
          begin
            { the cached shape, not an own property (rax the object, rsi the IC, rdx its kind): a property of its
              prototype whose shape is the IC's holder (Kind, Depth 1, VerMask and Acc 0 as one 32-bit word), in
              an inline or an overflow slot }
            MovRR(jCX, jDX);
            AluRI(1, jCX, $100, False);                             { or ecx, $100: Depth 1 }
            Cmp32RM(jCX, jSI, PtrInt(@PPropIC(nil)^.Poly0.Kind));
            L1 := JccFwd(ccNE);
            MovRM(jDX, jAX, PtrInt(@PObj(nil)^.Shape));
            MovRM(jDX, jDX, PtrInt(@PShape(nil)^.Proto));
            TagOf(jCX, jDX);
            AluRI(7, jCX, TAG_PTR_HI, False);
            L2 := JccFwd(ccNE);
            AluRR($31, jDX, jR13, True);                            { the prototype }
            MovRM(jCX, jSI, PtrInt(@PPropIC(nil)^.Poly0.Holder[0]));
            CmpRM(jCX, jDX, PtrInt(@PObj(nil)^.Shape));
            L3 := JccFwd(ccNE);
            Mov32RM(jCX, jSI, PtrInt(@PPropIC(nil)^.Poly0.Slot));
            MovzxWRM(jR8, jDX, PtrInt(@PObj(nil)^.InlineCap));
            AluRR($39, jCX, jR8, False);
            L4 := JccFwd(ccAE);
            MovRMIdx(jAX, jDX, jCX, PtrInt(@PObj(nil)^.Slots));
            MovMR(jBX, JitDefer[N].A * 8, jAX);
            if PC + 1 < Length(JitNative) then JmpPC(PC + 1) else JmpExit(PC);
            PatchHere(L4);
            AluRR($29, jCX, jR8, False);                            { sub ecx, r8d }
            MovRM(jDX, jDX, PtrInt(@PObj(nil)^.Overflow));
            MovRMIdx(jAX, jDX, jCX, PtrInt(@PValueArray(nil)^.Data));
            MovMR(jBX, JitDefer[N].A * 8, jAX);
            if PC + 1 < Length(JitNative) then JmpPC(PC + 1) else JmpExit(PC);
            PatchHere(L1); PatchHere(L2); PatchHere(L3);
          end;
          { ICGetHit: its answer in R[A] goes on, else the helper (opGetProp's past the entries ICGetHit searched:
            JitGetterStub, below) }
          MovRR(jDI, jAX);
          LeaRM(jDX, jBX, JitDefer[N].A * 8);
          if JitICGetHitCode <> nil then CallAbs(JitICGetHitCode) else CallAbs(@JitICGetHit);
          JB($3C); JB($01);   { cmp al, 1: found (2: a compiled getter in rcx, opGetProp's) }
          JccPC(ccE, PC + 1);
          if TOp(JitDefer[N].I and $FF) = opGetProp then
          begin
            { JitGetterStub: done (1) goes on, a throw (0) to the throw exit, the interpreter's (2) the exit }
            JRex(False, 0, 0, jR12); JB($C7); JMem(0, jR12, PtrInt(@PFrame(nil)^.PC)); JD(Cardinal(PC + 1));
            MovRR(jDI, jR12);
            MovRI(jSI, JitDefer[N].I);
            { (al kept for the stub: ICGetHit's 2 hands it a compiled getter in rcx) }
            MovRI(jR11, QWord(PtrUInt(JitGetterStub)));
            JRex(False, 0, 0, jR11); JB($FF); JB($D0 or (jR11 and 7));   { call r11 }
            AluRI(7, jAX, 1, False);
            JccPC(ccE, PC + 1);
            AluRR($85, jAX, jAX, False);
            JccThrow(ccE);
            JmpExit(PC);
            Continue;
          end;
        end;
      8:
        begin
          { JH_DefPropC with the site's cache }
          JRex(False, 0, 0, jR12); JB($C7); JMem(0, jR12, PtrInt(@PFrame(nil)^.PC)); JD(Cardinal(PC + 1));
          MovRR(jDI, jR12);
          MovRI(jSI, JitDefer[N].I);
          MovRI(jDX, QWord(PtrUInt(JitDefCaches[JitDefer[N].V])));
          CallAbs(@JH_DefPropC);
          JB($84); JB($C0);                                         { test al, al }
          JccThrow(ccE);
          if PC + 1 < Length(JitNative) then JmpPC(PC + 1) else JmpExit(PC);
          Continue;
        end;
      4:
        begin
          { the cached own property in an overflow slot (rax the object, rdx its slot, rcx its inline capacity) }
          AluRR($29, jDX, jCX, False);                              { sub edx, ecx }
          MovRM(jAX, jAX, PtrInt(@PObj(nil)^.Overflow));
          MovRMIdx(jAX, jAX, jDX, PtrInt(@PValueArray(nil)^.Data));
          MovMR(jBX, JitDefer[N].A * 8, jAX);
          if PC + 1 < Length(JitNative) then JmpPC(PC + 1) else JmpExit(PC);
          Continue;
        end;
      5:
        begin
          { the store into the cached shape's overflow slot (rax the object, rdx its slot, rcx its inline
            capacity, rsi the IC): an own store here, an add transition the helper's }
          MovRM(jR8, jSI, PtrInt(@PPropIC(nil)^.NewShape));
          AluRR($85, jR8, jR8, True);
          L1 := JccFwd(ccNE);
          AluRR($29, jDX, jCX, False);                              { sub edx, ecx }
          MovRM(jAX, jAX, PtrInt(@PObj(nil)^.Overflow));
          MovRM(jCX, jBX, JitDefer[N].V * 8);
          MovMRIdx(jAX, jDX, PtrInt(@PValueArray(nil)^.Data), jCX);
          Barrier(jAX, jCX);                                        { (the overflow store's barrier: it is the cell) }
          if PC + 1 < Length(JitNative) then JmpPC(PC + 1) else JmpExit(PC);
          PatchHere(L1);
          { an add transition (r8 the new shape) into an overflow array with room for the slot (AddPropertyTo's case
            without an allocation): its length raised to take it, the shape, the store; anything else the helper's,
            an object that is not extensible or of a kind other than okPlain included (XSetPropSlow's) }
          TestPlainExtensible(jAX);
          L1 := JccFwd(ccNE);
          AluRR($29, jDX, jCX, False);                              { sub edx, ecx: the overflow index }
          MovRM(jR9, jAX, PtrInt(@PObj(nil)^.Overflow));
          AluRR($85, jR9, jR9, True);
          L2 := JccFwd(ccE);
          Cmp32RM(jDX, jR9, PtrInt(@PValueArray(nil)^.Cap));
          L3 := JccFwd(ccAE);
          Cmp32RM(jDX, jR9, PtrInt(@PValueArray(nil)^.Len));
          L4 := JccFwd(ccB);
          LeaRM(jR10, jDX, 1);
          Mov32MR(jR9, PtrInt(@PValueArray(nil)^.Len), jR10);
          PatchHere(L4);
          MovMR(jAX, PtrInt(@PObj(nil)^.Shape), jR8);
          MovRR(jAX, jR9);
          MovRM(jCX, jBX, JitDefer[N].V * 8);
          MovMRIdx(jAX, jDX, PtrInt(@PValueArray(nil)^.Data), jCX);
          Barrier(jAX, jCX);
          if PC + 1 < Length(JitNative) then JmpPC(PC + 1) else JmpExit(PC);
          PatchHere(L1); PatchHere(L2); PatchHere(L3);
        end;
      2, 3:
        begin
          { the typed array's element; its other kinds and failed guards the helper }
          JitSlowCount := 0;
          EmitTAElem(JitDefer[N].Kind = 3, JitDefer[N].A, JitDefer[N].V, PC);
          for K := 0 to JitTAEndCount - 1 do JmpFixTo(JitTAEnds[K], PC + 1);
          JitTAEndCount := 0;
          for K := 0 to JitSlowCount - 1 do PatchHere(JitSlowList[K]);
          JitSlowCount := 0;
        end;
    end;
    { inside a block, the helper (which may run script code: valueOf, toString) runs with the block's rest given
      back, as the interpreter has not charged it yet; then charged again, refused the exit to the next instruction }
    R := 0;
    if JitCharging and (JitDefer[N].Jump < 0) then R := JitBlockEnd[PC] - PC;
    if R > 0 then
    begin
      JitAddInstrLeft(R);
      JitUncharged := R;
    end;
    if JitDefer[N].Kind = 24 then EmitJumpHelper(PC, JitDefer[N].I, JitDefer[N].Jump, PC + 6)
    else if JitDefer[N].Jump >= 0 then EmitJumpHelper(PC, JitDefer[N].I, JitDefer[N].Jump)
    else EmitHelper(JitDefer[N].H, PC, JitDefer[N].I);
    if R > 0 then
    begin
      JitUncharged := 0;
      JitCharge(PC + 1, R);
    end;
    if PC + 1 < Length(JitNative) then JmpPC(PC + 1) else JmpExit(PC);
  end;
  JitSlow := Saved;
  JitDeferCount := 0;
  JitDeferJumpCount := 0;
  JitDefCacheCount := 0;
end;

var
  JitDebugEnv: Integer = -1;   { bit 0 GOCCIA_JITMAP set, bit 1 GOCCIA_JITDUMP set (-1 not read yet) }

{ the debug environment's flags, read once }
function JitDebugFlags: Integer; inline;
begin
  if JitDebugEnv < 0 then
    JitDebugEnv := Ord(GetEnvironmentVariable('GOCCIA_JITMAP') <> '') or (Ord(GetEnvironmentVariable('GOCCIA_JITDUMP') <> '') shl 1);
  Result := JitDebugEnv;
end;

{ GOCCIA_JITMAP=1: each compiled block's address, size and template on stderr (to name a profile's JIT addresses) }
procedure JitMapEntry(Code: Pointer; Len: Integer; T: PFuncTemplate; const Kind: string);
var Nm: string; L: Integer; F: File;
begin
  Nm := '';
  if T^.Name <> nil then Nm := UTF8Encode(StrToUnicode(T^.Name));
  if Length(T^.Lines) > 0 then L := T^.Lines[0] else L := -1;
  WriteLn(ErrOutput, 'jitmap ', HexStr(PtrUInt(Code), 16), ' ', Len, ' ', Kind, ' ', Nm, ' len ', T^.CodeLen, ' line ', L);
  { GOCCIA_JITBYTES=<name part>: the code of each matching template written to KIND-NAME-ADDR.bin in the current
    directory (objdump -D -b binary -m i386:x86-64 --adjust-vma=ADDR) }
  if (GetEnvironmentVariable('GOCCIA_JITBYTES') <> '') and (Pos(GetEnvironmentVariable('GOCCIA_JITBYTES'), Nm) > 0) then
  begin
    AssignFile(F, Kind + '-' + Nm + '-' + HexStr(PtrUInt(Code), 16) + '.bin');
    Rewrite(F, 1);
    BlockWrite(F, Code^, Len);
    CloseFile(F);
  end;
end;

{ GOCCIA_JITDUMP=<name part>: each template whose name contains it, its bytecode on stderr as it compiles }
procedure JitDumpTemplate(T: PFuncTemplate);
var I: Integer; Q: QWord; S, Nm: string;
begin
  Nm := '';
  if T^.Name <> nil then Nm := UTF8Encode(StrToUnicode(T^.Name));
  if Pos(GetEnvironmentVariable('GOCCIA_JITDUMP'), Nm) = 0 then Exit;
  WriteLn(ErrOutput, '== ', Nm, ' (params ', T^.NumParams, ', regs ', T^.MaxRegs, ', strict ', T^.IsStrict, ')');
  for I := 0 to T^.CodeLen - 1 do
  begin
    Q := T^.Code[I];
    WriteStr(S, TOp(Q and $FF));
    if InsOp(Q) in [opGetUpv, opSetUpv] then WriteLn(ErrOutput, I:4, '  ', S, ' A=', InsA(Q), ' K=', InsUpv(Q))
    else
      WriteLn(ErrOutput, I:4, '  ', S, ' A=', (Q shr 8) and $FFFF, ' B=', (Q shr 24) and $FFFF, ' C=',
        SarInt64(Int64(Q), 40));
  end;
end;

{ the registers past the arguments undefined (rdi R'; Argc in si when FromSi, else in r14w). With Argc >= NumParams
  they are NumParams + 1 to MaxRegs - 1, stored two at a time; with fewer arguments, from Argc + 1 four at a time
  (up to 3 slots past MaxRegs: the stubs' and JitEnter's stack checks leave room for them) }
procedure JitEmitFill(T: PFuncTemplate; FromSi: Boolean);
var F, K, L1, L2, L3: Integer;
begin
  F := T^.NumParams + 1;
  if F >= T^.MaxRegs then Exit;
  MovRI(jR10, VUndefined);
  MovqXR(0, jR10);
  SseRR($66, $6C, 0, 0);                       { punpcklqdq xmm0, xmm0 }
  if FromSi then begin JB($44); JB($0F); JB($B7); JB($DE); end   { movzx r11d, si: Argc }
  else begin JB($45); JB($0F); JB($B7); JB($DE); end;            { movzx r11d, r14w: Argc }
  AluRI(7, jR11, T^.NumParams, False);
  L1 := JccFwd(ccB);
  K := F;
  while K < T^.MaxRegs do
  begin
    JB($F3); JB($0F); JB($7F); JMem(0, jDI, K * 8);   { movdqu [rdi + K * 8], xmm0 }
    Inc(K, 2);
  end;
  L2 := JmpFwd;
  { fewer arguments than parameters: from Argc + 1 }
  PatchHere(L1);
  AluRI(0, jR11, 1, False);
  L3 := JitLen;
  AluRI(7, jR11, T^.MaxRegs, False);
  L1 := JccFwd(ccGE);
  SibOp($F3, False, [$0F, $7F], 0, jDI, jR11, 3, 0);          { movdqu [rdi + r11*8], xmm0 }
  SibOp($F3, False, [$0F, $7F], 0, jDI, jR11, 3, 16);         { movdqu [rdi + r11*8 + 16], xmm0 }
  AluRI(0, jR11, 4, False);
  JB($E9); JD(Cardinal(L3 - (JitLen + 4)));
  PatchHere(L1);
  PatchHere(L2);
end;

{ JitEnter (TFuncTemplate.JitEnter): compiled code's call of T, with its constants (MaxRegs, this mode, the
  template), as the call stub calls a template it takes: rdi &R[A] (the callee, this and the arguments after it),
  ecx A, esi Argc | the this flag shl 16, r12 the caller's frame, r13 the pointer tag. Every check first (eax -3
  and ret: nothing changed, the call stub's), then this, the frame record (FrameTop, StackTop never below the
  caller's), and rdi R', rdx the frame, ecx 1 (nested), rsi the entry's code for the fill and the prologue }
procedure JitEmitEnter(T: PFuncTemplate);
var Slow: array[0..15] of Integer; NSlow, K, L1, L2, L3, L4, LDone: Integer;
  procedure AddS(L: Integer); begin Slow[NSlow] := L; Inc(NSlow); end;
begin
  NSlow := 0;
  { the callee's Base (rax) and registers' end (r8), the frame index (r9), the stack, the entry's code (r10) }
  MovsxdRM(jAX, jR12, PtrInt(@PFrame(nil)^.Base));
  AluRR($01, jAX, jCX, True);
  AluRI(0, jAX, 1, True);
  LeaRM(jR8, jAX, T^.MaxRegs);
  AluRI(7, jR8, STACK_MAX - 4, True); AddS(JccFwd(ccAE));      { (the fill may write 3 slots past it) }
  Mov32RVar(jR9, JitVarFrameTop);
  JitCmpFrameLimit(jR9, jR10); AddS(JccFwd(ccGE));
  MovRVar(jR11, JitVarStackFloor);
  AluRR($39, jSP, jR11, True); AddS(JccFwd(ccB));                 { cmp rsp, the floor }
  MovRI(jR10, QWord(PtrUInt(T)));
  MovRM(jR10, jR10, PtrInt(@PFuncTemplate(nil)^.JitTable));
  MovRM(jR10, jR10, 0);
  AluRR($85, jR10, jR10, True); AddS(JccFwd(ccE));
  { one realm, as the call stub checks (with realms its -3 is the stub's, which leaves the call to XJitCall) }
  CmpVar8I(JitVarMultiRealm, 0); AddS(JccFwd(ccNE));
  { this: as given (undefined for the flag) for a strict callee, an arrow, or a sloppy one that never reads it; for
    other sloppy ones an object, the global object for none, undefined or null, a primitive the stub's (boxed) }
  if T^.IsStrict or T^.IsArrow or not OReadsThis(T) then
  begin
    JB($F7); JB($C6); JD($10000);                                 { test esi, $10000 }
    L1 := JccFwd(ccE);
    MovRI(jR11, VUndefined); MovMR(jDI, 8, jR11);
    PatchHere(L1);
  end
  else
  begin
    JB($F7); JB($C6); JD($10000);                                 { test esi, $10000 }
    L1 := JccFwd(ccNE);
    MovRM(jR11, jDI, 8);
    MovRI(jDX, VUndefined); AluRR($39, jR11, jDX, True); L2 := JccFwd(ccE);
    MovRI(jDX, VNull); AluRR($39, jR11, jDX, True); L3 := JccFwd(ccE);
    TagOf(jDX, jR11);
    AluRI(7, jDX, TAG_PTR_HI, False); AddS(JccFwd(ccNE));
    AluRR($31, jR11, jR13, True);                                  { the object }
    CmpBMI(jR11, 4, ckObject); AddS(JccFwd(ccNE));
    LDone := JmpFwd;
    PatchHere(L1); PatchHere(L2); PatchHere(L3);
    MovRVar(jR11, JitVarGlobalObj);
    MovMR(jDI, 8, jR11);
    PatchHere(LDone);
  end;
  { the frame record Frames[FrameTop] (rdx) }
  MovRVar(jDX, JitVarFrames);
  ImulRRI(jR11, jR9, SizeOf(TFrame));
  AluRR($01, jDX, jR11, True);
  MovRM(jR11, jDI, 0);
  MovMR(jDX, PtrInt(@PFrame(nil)^.Closure), jR11);
  MovRI(jR11, VUndefined);
  MovMR(jDX, PtrInt(@PFrame(nil)^.NewTarget), jR11);
  MovRI(jR11, QWord(PtrUInt(T)));
  MovMR(jDX, PtrInt(@PFrame(nil)^.Tpl), jR11);
  Mov32MR(jDX, PtrInt(@PFrame(nil)^.Base), jAX);
  Mov32MI(jDX, PtrInt(@PFrame(nil)^.PC), 0);
  LeaRM(jR11, jAX, -1);
  Mov32MR(jDX, PtrInt(@PFrame(nil)^.RetIdx), jR11);
  JB($44); JB($0F); JB($B7); JB($DE);                              { movzx r11d, si: Argc }
  Mov32MR(jDX, PtrInt(@PFrame(nil)^.Argc), jR11);
  Mov8MI(jDX, PtrInt(@PFrame(nil)^.Kind), 0);
  AluRI(0, jR9, 1, False);
  Mov32VarR(JitVarFrameTop, jR9);
  { StackTop: the callee's registers' end, never below the caller's (a collection scans those) }
  Mov32RVar(jR11, JitVarStackTop);
  AluRR($39, jR8, jR11, False);                                    { cmp r8d, r11d }
  JRex(False, jR8, 0, jR11); JB($0F); JB($4C); JModRR(jR8, jR11);  { cmovl r8d, r11d }
  Mov32VarR(JitVarStackTop, jR8);
  AluRI(0, jDI, 8, True);                                          { R' }
  MovRR(jAX, jR10);                                                { the entry's code, past the fill (rsi after) }
  L4 := JmpFwd;
  { the stub's: nothing changed }
  for K := 0 to NSlow - 1 do PatchHere(Slow[K]);
  MovRI(jAX, $FFFFFFFD);                                           { -3 }
  JB($C3);                                                         { ret }
  PatchHere(L4);
end;

{ whether the step of generator T from its yield at Y (its code from Y + 1 up to the yields it reaches) runs on its
  registers alone: moves, constants, int and double arithmetic and compares, jumps, yields whose registers are
  within MaxRegs, and returns (where the step bails). InSet: its instructions }
function JitDirectStep(T: PFuncTemplate; Y: Integer; var InSet: array of Boolean): Boolean;
var Work: array of Integer; NW, P: Integer; I: QWord;
begin
  Result := False;
  for P := 0 to T^.CodeLen - 1 do InSet[P] := False;
  SetLength(Work, 2 * T^.CodeLen + 2);
  Work[0] := Y + 1;
  NW := 1;
  while NW > 0 do
  begin
    Dec(NW);
    P := Work[NW];
    if (P < 0) or (P >= T^.CodeLen) then Exit;
    if InSet[P] then Continue;
    InSet[P] := True;
    I := T^.Code[P];
    case InsOp(I) of
      opNop, opMov, opLoadI, opLoadUndef, opLoadNull, opLoadHole, opLoadTrue, opLoadFalse, opAddI, opSubI, opIncI, opAdd, opSub,
      opMul, opLt, opLe, opGt, opGe:
        begin
          Work[NW] := P + 1;
          Inc(NW);
        end;
      opJT, opJF, opJNLt, opJNLe, opJNGt, opJNGe:
        begin
          Work[NW] := P + 1;
          Work[NW + 1] := P + 1 + Integer(SarInt64(Int64(I), 40));
          Inc(NW, 2);
        end;
      opJmp:
        begin
          Work[NW] := P + 1 + Integer(SarInt64(Int64(I), 40));
          Inc(NW);
        end;
      opYield:
        if (Integer((I shr 8) and $FFFF) >= T^.MaxRegs) or (Integer((I shr 24) and $FFFF) >= T^.MaxRegs) then Exit;
      opRet, opRetUndef: ;
    else Exit;
    end;
  end;
  Result := True;
end;

{ whether the step InSet (JitDirectStep's) holds a cycle: a loop that runs without passing a yield, whose back
  edge must poll }
function JitStepCyclic(T: PFuncTemplate; const InSet: array of Boolean): Boolean;
var Color, Stack, NextS: array of Integer; NS, P, Q, K: Integer; I: QWord;
  function Succ(P, K: Integer): Integer;
  var Op: TOp;
  begin
    Result := -1;
    I := T^.Code[P];
    Op := InsOp(I);
    case Op of
      opYield, opRet, opRetUndef: ;
      opJmp: if K = 0 then Result := P + 1 + Integer(SarInt64(Int64(I), 40));
      opJT, opJF, opJNLt, opJNLe, opJNGt, opJNGe:
        if K = 0 then Result := P + 1 else if K = 1 then Result := P + 1 + Integer(SarInt64(Int64(I), 40));
    else if K = 0 then Result := P + 1;
    end;
    if (Result >= 0) and ((Result >= T^.CodeLen) or not InSet[Result]) then Result := -1;
  end;
begin
  Result := False;
  SetLength(Color, T^.CodeLen);
  SetLength(Stack, T^.CodeLen + 1);
  SetLength(NextS, T^.CodeLen + 1);
  for P := 0 to T^.CodeLen - 1 do Color[P] := 0;
  for P := 0 to T^.CodeLen - 1 do
  begin
    if not InSet[P] or (Color[P] <> 0) then Continue;
    NS := 0; Stack[0] := P; NextS[0] := 0; Color[P] := 1; NS := 1;
    while NS > 0 do
    begin
      Q := Stack[NS - 1];
      K := NextS[NS - 1];
      if K > 1 then begin Color[Q] := 2; Dec(NS); Continue; end;
      NextS[NS - 1] := K + 1;
      Q := Succ(Q, K);
      if Q < 0 then Continue;
      if Color[Q] = 1 then Exit(True);
      if Color[Q] = 0 then begin Color[Q] := 1; Stack[NS] := Q; NextS[NS] := 0; Inc(NS); end;
    end;
  end;
end;

{ whether generator T's yields can have direct steps: GOCCIA_JITDIRECT not 0, a template whose suspensions save no
  handlers and reopen no upvalues, whose registers JitEmitResume copies }
function JitDirectEligible(T: PFuncTemplate): Boolean;
begin
  if JitDirectEnv < 0 then
    if GetEnvironmentVariable('GOCCIA_JITDIRECT') = '0' then JitDirectEnv := 0 else JitDirectEnv := 1;
  Result := (JitDirectEnv <> 0) and T^.IsGenerator and not T^.IsAsync and T^.NoHandlers and T^.NoCaptures and
    (T^.MaxRegs > 0) and (T^.MaxRegs <= MAX_RESUME_REGS);
end;

{ generator T's yields whose step has a direct copy (JitDirectStep), in JitDYield (JitDirectEligible's templates) }
procedure JitDirectYields(T: PFuncTemplate);
var Y: Integer; InSet: array of Boolean;
begin
  JitDYCount := 0;
  if not JitDirectEligible(T) then Exit;
  SetLength(InSet, T^.CodeLen);
  for Y := 0 to T^.CodeLen - 1 do
    if (InsOp(T^.Code[Y]) = opYield) and JitDirectStep(T, Y, InSet) then
    begin
      if JitDYCount >= Length(JitDYield) then SetLength(JitDYield, JitDYCount * 2 + 4);
      JitDYield[JitDYCount].Y := Y;
      JitDYield[JitDYCount].Disp := -1;
      Inc(JitDYCount);
    end;
end;

{ the direct step's callee-saved registers off the stack: pop r13; pop r12; pop rbx (its instructions use no rbp
  and no r14: no inline cache, no call, no frame) }
procedure JitDirectPop;
begin
  JB($41); JB($5D); JB($41); JB($5C); JB($5B);
end;

{ where the jump-if I at P goes when its register's boolean is Truthy }
function JitTypedIfNext(P: Integer; I: QWord; Truthy: Boolean): Integer;
begin
  if (InsOp(I) = opJT) = Truthy then Result := P + 1 + Integer(SarInt64(Int64(I), 40)) else Result := P + 1;
end;

{ a typed copy of generator T's direct step from yield Y (JitEmitDirect's: InSet its instructions, DNative the
  generic copy's code of each, Y + 1 its first): the registers its adds, subtractions and int compares read before
  the step writes them checked once to hold ints, then those instructions on ints with no tag checks (a compare a
  jump-if tests fused into it, as the generic copy fuses it; an add of an immediate too), laid out in the step's
  order. Anything else, an
  operand not known to be an int, a jump out of the step and an add's overflow jump to the generic copy at that
  instruction, which goes on from the same registers; a failed entry check to EntryFail (-1: the generic copy at
  Y + 1). Its entry, or -1 when it would type nothing (Strict: unless it types every instruction it reaches but
  the yields and returns). NoEntry: no entry checks (a copy run only while a run of it with them, JitTDOnceOk,
  holds them true) }
function JitTypedDirect(T: PFuncTemplate; Y: Integer; const InSet: array of Boolean;
  const DNative: array of Integer; EntryFail: Integer; Strict, NoEntry: Boolean): Integer;
const tUnk = 0; tInt = 1; tEntry = 3; tTrue = 4; tFalse = 5;
var MR, N, P, Q, R, K, Pass, NW, NPend, NFx, Handled, T1, T2, Nx: Integer; I: QWord; Op: TOp;
  St: array of array of Byte; Seen: array of Boolean; Work: array of Integer;
  EntryInt: array of Boolean; Cur: array of Byte; TNat, FuseF, FuseT: array of Integer;
  Pend, FxAt, FxPC: array of Integer; Typed: array of Boolean;
  function RA(I: QWord): Integer; begin Result := Integer((I shr 8) and $FFFF); end;
  function RB(I: QWord): Integer; begin Result := Integer((I shr 24) and $FFFF); end;
  function CI(I: QWord): Integer; begin Result := Integer(SarInt64(Int64(I), 40)); end;
  function Live(P, R: Integer): Boolean; begin Result := ((JitYieldLive(T, P) shr R) and 1) <> 0; end;
  { the compare at P fused with the jump-if after it (as JitEmitDirect fuses it): its false and true targets }
  procedure Fuse(P: Integer; I: QWord);
  var Q: Integer;
  begin
    FuseF[P] := -1; FuseT[P] := -1;
    Q := P + 1;
    while (Q < T^.CodeLen) and InSet[Q] and ((InsOp(T^.Code[Q]) = opNop) or
      ((InsOp(T^.Code[Q]) = opJmp) and (CI(T^.Code[Q]) >= 0))) do
      if InsOp(T^.Code[Q]) = opNop then Inc(Q) else Q := Q + 1 + CI(T^.Code[Q]);
    if not ((Q < T^.CodeLen) and InSet[Q] and (InsOp(T^.Code[Q]) in [opJT, opJF]) and (RA(T^.Code[Q]) = RA(I))) then
      Exit;
    if InsOp(T^.Code[Q]) = opJF then begin T1 := Q + 1 + CI(T^.Code[Q]); T2 := Q + 1; end
    else begin T1 := Q + 1; T2 := Q + 1 + CI(T^.Code[Q]); end;
    if (T1 <= P) or (T2 <= P) or Live(T1 - 1, RA(I)) or Live(T2 - 1, RA(I)) then Exit;
    FuseF[P] := T1; FuseT[P] := T2;
  end;
  { whether register R holds an int at P (pass 1: an entry value the entry will check) }
  function IsInt(R: Integer): Boolean;
  begin
    if (R < 0) or (R >= MR) then Exit(False);
    if (Pass = 1) and (Cur[R] = tEntry) then begin EntryInt[R] := True; Exit(True); end;
    Result := Cur[R] = tInt;
  end;
  procedure Flow(Q: Integer);
  var R: Integer; Changed: Boolean;
  begin
    if (Q < 0) or (Q >= T^.CodeLen) or not InSet[Q] then Exit;
    if not Seen[Q] then
    begin
      Seen[Q] := True;
      for R := 0 to MR - 1 do St[Q][R] := Cur[R];
      Changed := True;
    end
    else
    begin
      Changed := False;
      for R := 0 to MR - 1 do
        if St[Q][R] <> Cur[R] then
          if St[Q][R] <> tUnk then begin St[Q][R] := tUnk; Changed := True; end;
    end;
    if Changed then begin Work[NW] := Q; Inc(NW); end;
  end;
  { the typed successors of P (False: P is not typed, the generic copy's code runs it) }
  function Step(P: Integer): Boolean;
  var I: QWord; A: Integer;
  begin
    Result := False;
    I := T^.Code[P];
    A := RA(I);
    case InsOp(I) of
      opNop: begin Flow(P + 1); Result := InSet[P + 1]; end;
      opAdd, opSub:
        if IsInt(RB(I)) and IsInt(CI(I)) and (A < MR) and InSet[P + 1] then
        begin Cur[A] := tInt; Flow(P + 1); Result := True; end;
      { R[B] + C (opSubI's C the negated constant) }
      opAddI, opSubI, opIncI:
        if IsInt(RB(I)) and (A < MR) and InSet[P + 1] then
        begin Cur[A] := tInt; Flow(P + 1); Result := True; end;
      opLt, opLe, opGt, opGe:
        if IsInt(RB(I)) and IsInt(CI(I)) and (A < MR) then
        begin
          Fuse(P, I);
          if FuseF[P] >= 0 then
          begin
            if not (InSet[FuseF[P]] and InSet[FuseT[P]]) then Exit;
            Cur[A] := tUnk; Flow(FuseF[P]); Flow(FuseT[P]);
          end
          else
          begin
            if not InSet[P + 1] then Exit;
            Cur[A] := tUnk; Flow(P + 1);
          end;
          Result := True;
        end;
      opJNLt, opJNLe, opJNGt, opJNGe:
        if IsInt(A) and IsInt(RB(I)) and InSet[P + 1] and InSet[P + 1 + CI(I)] then
        begin Flow(P + 1); Flow(P + 1 + CI(I)); Result := True; end;
      opJmp:
        if InSet[P + 1 + CI(I)] then begin Flow(P + 1 + CI(I)); Result := True; end;
      opMov:
        if (A < MR) and (RB(I) < MR) and InSet[P + 1] then
        begin
          if Cur[RB(I)] = tInt then Cur[A] := tInt else Cur[A] := tUnk;
          Flow(P + 1); Result := True;
        end;
      opLoadI:
        if (A < MR) and InSet[P + 1] then begin Cur[A] := tInt; Flow(P + 1); Result := True; end;
      opLoadUndef, opLoadNull, opLoadHole:
        if (A < MR) and InSet[P + 1] then begin Cur[A] := tUnk; Flow(P + 1); Result := True; end;
      opLoadTrue, opLoadFalse:
        if (A < MR) and InSet[P + 1] then
        begin
          if InsOp(I) = opLoadTrue then Cur[A] := tTrue else Cur[A] := tFalse;
          Flow(P + 1); Result := True;
        end;
      { a jump-if on a constant (while (true)): the way it goes }
      opJT, opJF:
        if (A < MR) and (Cur[A] in [tTrue, tFalse]) then
        begin
          FuseT[P] := JitTypedIfNext(P, I, Cur[A] = tTrue);
          if not InSet[FuseT[P]] then Exit;
          Flow(FuseT[P]); Result := True;
        end;
    end;
  end;
  procedure JmpTo(At: Integer); begin JB($E9); JD(Cardinal(At - (JitLen + 4))); end;
  procedure JccTo(CC, At: Integer); begin JB($0F); JB($80 or CC); JD(Cardinal(At - (JitLen + 4))); end;
  { a jump (CC < 0: jmp) to the typed copy of Q, patched once it is placed; Q queued }
  procedure JumpTyped(CC, Q: Integer);
  begin
    if CC < 0 then JB($E9) else begin JB($0F); JB($80 or CC); end;
    if NFx >= Length(FxAt) then begin SetLength(FxAt, NFx * 2 + 16); SetLength(FxPC, NFx * 2 + 16); end;
    FxAt[NFx] := JitLen; FxPC[NFx] := Q; Inc(NFx);
    JD(0);
    if TNat[Q] < 0 then
    begin
      if NPend >= Length(Pend) then SetLength(Pend, NPend * 2 + 16);
      Pend[NPend] := Q; Inc(NPend);
    end;
  end;
  procedure Store(A: Integer); begin MovMR(jBX, A * 8, jAX); end;
begin
  Result := -1;
  MR := T^.MaxRegs;
  N := T^.CodeLen;
  if (Y + 1 >= N) or not InSet[Y + 1] then Exit;
  SetLength(St, N, MR);
  SetLength(Seen, N);
  SetLength(Work, N * (MR + 2) + 8);
  SetLength(EntryInt, MR);
  SetLength(Cur, MR);
  SetLength(FuseF, N);
  SetLength(FuseT, N);
  SetLength(Typed, N);
  for R := 0 to MR - 1 do EntryInt[R] := False;
  { pass 1: the entry values read as ints; pass 2: the types with those checked at the entry }
  for Pass := 1 to 2 do
  begin
    for P := 0 to N - 1 do begin Seen[P] := False; Typed[P] := False; FuseF[P] := -1; FuseT[P] := -1; end;
    for R := 0 to MR - 1 do if (Pass = 2) and EntryInt[R] then Cur[R] := tInt else Cur[R] := tEntry;
    NW := 0;
    Flow(Y + 1);
    while NW > 0 do
    begin
      Dec(NW);
      P := Work[NW];
      for R := 0 to MR - 1 do Cur[R] := St[P][R];
      Typed[P] := Step(P);
    end;
  end;
  Handled := 0;
  for P := 0 to N - 1 do
    if Typed[P] and (InsOp(T^.Code[P]) in [opAdd, opSub, opAddI, opSubI, opIncI, opLt, opLe, opGt, opGe, opJNLt, opJNLe, opJNGt, opJNGe]) then
      Inc(Handled);
  K := 0;
  for R := 0 to MR - 1 do if EntryInt[R] then Inc(K);
  if (Handled = 0) or not Typed[Y + 1] then Exit;
  if Strict then
    for P := 0 to N - 1 do
      if Seen[P] and not Typed[P] and not (InsOp(T^.Code[P]) in [opYield, opRet, opRetUndef]) then Exit;
  if EntryFail < 0 then EntryFail := DNative[Y + 1];
  JitTDOnceOk := True;
  for P := 0 to N - 1 do
    if Seen[P] and (InsOp(T^.Code[P]) = opYield) then
      if P <> Y then JitTDOnceOk := False
      else
        for R := 0 to MR - 1 do
          if EntryInt[R] and (St[P][R] <> tInt) then JitTDOnceOk := False;
  { the entry: each such register an int (its tag's top 16 bits), else the generic copy }
  Result := JitLen;
  for R := 0 to MR - 1 do
    if EntryInt[R] and not NoEntry then
    begin
      JB($66); JB($81); JMem(7, jBX, R * 8 + 6); JB($F9); JB($FF);    { cmp word [rbx + 8R + 6], $FFF9 }
      JccTo(ccNE, EntryFail);
    end;
  SetLength(TNat, N);
  for P := 0 to N - 1 do TNat[P] := -1;
  NPend := 0; NFx := 0;
  if Length(Pend) = 0 then SetLength(Pend, 16);
  Pend[0] := Y + 1; NPend := 1;
  while NPend > 0 do
  begin
    Dec(NPend);
    P := Pend[NPend];
    { a run of instructions in step order from P, each falling into the next while that is not placed yet }
    while (P >= 0) and (TNat[P] < 0) do
    begin
      TNat[P] := JitLen;
      I := T^.Code[P];
      Op := InsOp(I);
      Nx := -1;
      if not Typed[P] then JmpTo(DNative[P])
      else
        case Op of
          opNop: Nx := P + 1;
          opAdd, opSub:
            begin
              Mov32RM(jAX, jBX, RB(I) * 8);
              if Op = opAdd then JB($03) else JB($2B);
              JMem(jAX, jBX, CI(I) * 8);                                  { add / sub eax, [rbx + 8C] }
              JccTo(ccO, DNative[P]);
              MovRI(jCX, TAG_INT);
              AluRR($09, jAX, jCX, True);
              Store(RA(I));
              Nx := P + 1;
            end;
          opAddI, opSubI, opIncI:
            begin
              Mov32RM(jAX, jBX, RB(I) * 8);
              AluRI(0, jAX, CI(I), False);                                { add eax, C }
              JccTo(ccO, DNative[P]);
              MovRI(jCX, TAG_INT);
              AluRR($09, jAX, jCX, True);
              Store(RA(I));
              Nx := P + 1;
            end;
          opLt, opLe, opGt, opGe:
            begin
              Mov32RM(jAX, jBX, RB(I) * 8);
              JB($3B); JMem(jAX, jBX, CI(I) * 8);                         { cmp eax, [rbx + 8C] }
              if FuseF[P] >= 0 then
              begin
                case Op of
                  opLt: Q := ccGE; opLe: Q := ccG; opGt: Q := ccLE;
                else Q := ccL;
                end;
                JumpTyped(Q, FuseF[P]);
                Nx := FuseT[P];
              end
              else
              begin
                case Op of
                  opLt: Q := ccL; opLe: Q := ccLE; opGt: Q := ccG;
                else Q := ccGE;
                end;
                JB($0F); JB($90 or Q); JB($C0);                           { setcc al }
                JB($0F); JB($B6); JB($C0);                                { movzx eax, al }
                MovRI(jCX, VFalse);
                AluRR($01, jAX, jCX, True);
                Store(RA(I));
                Nx := P + 1;
              end;
            end;
          opJNLt, opJNLe, opJNGt, opJNGe:
            begin
              Mov32RM(jAX, jBX, RA(I) * 8);
              JB($3B); JMem(jAX, jBX, RB(I) * 8);                         { cmp eax, [rbx + 8B] }
              case Op of
                opJNLt: Q := ccGE; opJNLe: Q := ccG; opJNGt: Q := ccLE;
              else Q := ccL;
              end;
              JumpTyped(Q, P + 1 + CI(I));
              Nx := P + 1;
            end;
          opJmp: Nx := P + 1 + CI(I);
          opJT, opJF: Nx := FuseT[P];
          opMov:
            begin
              if Live(P, RA(I)) then begin MovRM(jAX, jBX, RB(I) * 8); Store(RA(I)); end;
              Nx := P + 1;
            end;
          opLoadI:
            begin
              if Live(P, RA(I)) then begin MovRI(jAX, TAG_INT or QWord(Cardinal(CI(I)))); Store(RA(I)); end;
              Nx := P + 1;
            end;
          opLoadUndef, opLoadNull, opLoadHole, opLoadTrue, opLoadFalse:
            begin
              if Live(P, RA(I)) then
              begin
                case Op of
                  opLoadUndef: MovRI(jAX, VUndefined);
                  opLoadNull: MovRI(jAX, VNull);
                  opLoadHole: MovRI(jAX, VHole);
                  opLoadTrue: MovRI(jAX, VTrue);
                else MovRI(jAX, VFalse);
                end;
                Store(RA(I));
              end;
              Nx := P + 1;
            end;
        end;
      if Nx < 0 then Break;
      if TNat[Nx] >= 0 then begin JmpTo(TNat[Nx]); Break; end;
      P := Nx;
    end;
  end;
  for K := 0 to NFx - 1 do
    PCardinal(@JitBuf[FxAt[K]])^ := Cardinal(TNat[FxPC[K]] - (FxAt[K] + 4));
end;

{ an inline copy of generator template G's typed direct step from its yield at Y (JitTypedDirect's, Strict) for a
  for-of's opIterNext whose value goes in R[A], rax the stepped object (untagged; checked to be a suspended
  generator whose next is the intrinsic one, in one realm). A generator of G suspended at Y, its bail counter under
  JIT_DIRECT_LIMIT: the step runs on the state array (rbx its Data, the frame's R pushed; r8 the generator) with no
  stub, frame or call. (Its stores owe no write barrier: each is an int, a constant or a copy of one of the state
  array's own registers, so a state array that is old and not remembered still holds no young pointer.) Its yield
  puts the value in R[A] and the suspension's words and PC, as the direct step's yield does, and goes to the code
  after the instruction (JitIGAft); a bail leaves the generator suspended at its PC, as the direct step's bails
  do, and anything else changes nothing; both go on to the stub's step (JitIGFix). False with nothing emitted: no
  such step (a cyclic one, one that is not typed throughout). OnceAt (not nil, with a step whose runs that yield
  keep its checks true, JitTDOnceOk): also a copy with no checks, its yield only the value in R[A], for a quiet
  loop's step whose once bit says the last step on this generator was this copy's or the other's, ending at the
  yield (anything else clears the bit); its entry there, else -1 }
{ generator G's bail counter of its direct step from yield Y (its place among G's direct yields, JitDirectYields'
  order, in G's entry table), nil when G has none }
function JitIterCtr(G: PFuncTemplate; Y: Integer): PInteger;
var P, K: Integer; InSet: array of Boolean;
begin
  Result := nil;
  if (G^.JitTable = nil) or (Y < 0) or (Y >= G^.CodeLen) or (InsOp(G^.Code[Y]) <> opYield) or
     not JitDirectEligible(G) then Exit;
  SetLength(InSet, G^.CodeLen);
  K := 0;
  for P := 0 to Y - 1 do
    if (InsOp(G^.Code[P]) = opYield) and JitDirectStep(G, P, InSet) then Inc(K);
  Result := PInteger(@PPtrUInt(G^.JitTable)[G^.CodeLen + K]);
end;

function JitInlineGenStep(G: PFuncTemplate; Y, A: Integer; Tpl, CtrChk: Boolean; OnceAt: PInteger): Boolean;
var MR, P, K, Start, Entry, BodyJmp, NoChange, RC, VR, OnceEntry: Integer; InSet: array of Boolean;
  DNative: array of Integer; I: QWord; Ctr: PInteger;
  procedure ToStub(L: Integer);
  begin
    if JitIGFixN >= Length(JitIGFix) then SetLength(JitIGFix, JitIGFixN * 2 + 16);
    JitIGFix[JitIGFixN] := L;
    Inc(JitIGFixN);
  end;
  procedure ToAfter(L: Integer);
  begin
    if JitIGAftN >= Length(JitIGAft) then SetLength(JitIGAft, JitIGAftN * 2 + 8);
    JitIGAft[JitIGAftN] := L;
    Inc(JitIGAftN);
  end;
  { onto the state array (rdx its object, rax the generator's): the frame's R pushed, rbx its Data, r8 the
    generator, the resumed yield's register undefined (a for-of's step sends nothing) where the step reads it }
  procedure Enter;
  var RC: Integer;
  begin
    JB($53);                                                                 { push rbx }
    LeaRM(jBX, jDX, PtrInt(@PValueArray(nil)^.Data));
    MovRR(jR8, jAX);
    RC := Integer((G^.Code[Y] shr 8) and $FFFF);
    if ((JitYieldLive(G, Y) shr RC) and 1) <> 0 then
    begin
      MovRI(jAX, VUndefined);
      MovMR(jBX, RC * 8, jAX);
    end;
  end;
begin
  Result := False;
  JitIGFixN := 0;
  JitIGAftN := 0;
  if OnceAt <> nil then OnceAt^ := -1;
  MR := G^.MaxRegs;
  if not JitDirectEligible(G) or (G^.Jit = nil) or (G^.JitResume = nil) or (G^.JitTable = nil) or (Y < 0) or
     (Y >= G^.CodeLen) or (InsOp(G^.Code[Y]) <> opYield) then Exit;
  SetLength(InSet, G^.CodeLen);
  Ctr := JitIterCtr(G, Y);
  if not JitDirectStep(G, Y, InSet) or JitStepCyclic(G, InSet) then Exit;
  Start := JitLen;
  { the checks, nothing changed yet (the template's already done when not Tpl) }
  MovRI(jR11, PTR_MASK);
  if Tpl then
  begin
    MovRM(jCX, jAX, PtrInt(@PObj(nil)^.Aux1));
    AluRR($21, jCX, jR11, True);
    MovRM(jCX, jCX, PtrInt(@PObj(nil)^.Native));
    MovRI(jDX, QWord(PtrUInt(G)));
    AluRR($39, jCX, jDX, True); ToStub(JccFwd(ccNE));
  end;
  JB($81); JMem(7, jAX, PtrInt(@PObj(nil)^.Pad)); JD(Cardinal(Y + 1));       { cmp dword [rax + Pad], Y + 1 }
  ToStub(JccFwd(ccNE));
  if CtrChk then
  begin
    MovRI(jCX, QWord(PtrUInt(Ctr)));
    JB($81); JMem(7, jCX, 0); JD(JIT_DIRECT_LIMIT);                           { cmp dword [rcx], LIMIT }
    ToStub(JccFwd(ccAE));
  end;
  MovRM(jDX, jAX, PtrInt(@PObj(nil)^.Aux2));
  AluRR($21, jDX, jR11, True);
  Enter;
  BodyJmp := JmpFwd;
  { a failed entry check: nothing changed }
  NoChange := JitLen;
  JB($5B);                                                                   { pop rbx }
  ToStub(JmpFwd);
  { each instruction's way out of the typed code: a yield's suspension, else a bail at it }
  SetLength(DNative, G^.CodeLen);
  for P := 0 to G^.CodeLen - 1 do
  begin
    DNative[P] := -1;
    if not InSet[P] then Continue;
    DNative[P] := JitLen;
    I := G^.Code[P];
    if InsOp(I) = opYield then
    begin
      VR := Integer((I shr 24) and $FFFF);
      RC := Integer((I shr 8) and $FFFF);
      MovRM(jSI, jBX, VR * 8);
      MovRM(jCX, jSP, 0);
      MovMR(jCX, A * 8, jSI);
      MovRI(jAX, MkInt(RC));
      MovMR(jBX, MR * 8, jAX);
      MovRI(jAX, MkInt(MR));
      MovMR(jBX, (MR + 1) * 8, jAX);
      Mov32MI(jR8, PtrInt(@PObj(nil)^.Pad), P + 1);
      { a step done: the bail counter down, not below 0 }
      MovRI(jCX, QWord(PtrUInt(Ctr)));
      JB($83); JMem(7, jCX, 0); JB(1);                                       { cmp dword [rcx], 1 }
      JB($83); JMem(2, jCX, 0); JB($FF);                                     { adc dword [rcx], -1 }
      JB($5B);                                                               { pop rbx }
      ToAfter(JmpFwd);
    end
    else
    begin
      Mov32MI(jR8, PtrInt(@PObj(nil)^.Pad), P);
      MovRI(jAX, MkInt(-1));
      MovMR(jBX, MR * 8, jAX);
      MovRI(jAX, MkInt(MR));
      MovMR(jBX, (MR + 1) * 8, jAX);
      { (a return ends the generator as it should: no count) }
      if not (InsOp(I) in [opRet, opRetUndef]) then
      begin
        MovRI(jCX, QWord(PtrUInt(Ctr)));
        JB($81); JMem(0, jCX, 0); JD(JIT_DIRECT_BAIL);                       { add dword [rcx], BAIL }
      end;
      JB($5B);                                                               { pop rbx }
      ToStub(JmpFwd);
    end;
  end;
  Entry := JitTypedDirect(G, Y, InSet, DNative, NoChange, True, False);
  if Entry < 0 then
  begin
    JitRewind(Start);
    JitIGFixN := 0;
    JitIGAftN := 0;
    Exit;
  end;
  PCardinal(@JitBuf[BodyJmp])^ := Cardinal(Entry - (BodyJmp + 4));
  Result := True;
  if (OnceAt = nil) or not JitTDOnceOk then Exit;
  { the copy with no checks: its yield (at Y, the only one it reaches) the value only, the suspension's words, its
    PC and the bail counter as the last run left them; the bails the other copy's }
  VR := Integer((G^.Code[Y] shr 24) and $FFFF);
  DNative[Y] := JitLen;
  MovRM(jSI, jBX, VR * 8);
  MovRM(jCX, jSP, 0);
  MovMR(jCX, A * 8, jSI);
  JB($5B);                                                                   { pop rbx }
  ToAfter(JmpFwd);
  OnceEntry := JitLen;
  MovRI(jR11, PTR_MASK);
  MovRM(jDX, jAX, PtrInt(@PObj(nil)^.Aux2));
  AluRR($21, jDX, jR11, True);
  Enter;
  { (its body right here: the same analysis as the other copy's, so it types the same) }
  K := JitLen;
  if JitTypedDirect(G, Y, InSet, DNative, NoChange, True, True) = K then OnceAt^ := OnceEntry;
end;

{ generator T's direct steps (JitDirectYields), past its code. The resume entry (JitEmitResume) jumps to one for a
  suspension at its yield: there the step runs on the generator's state array itself (rbx its Data, r12 the
  generator's object): no frame, no registers copied in or out. Its code is the template's own instructions
  (JitInstr0, no slow paths: each failed guard, a return, the back edge's poll, a jump out of the step) up to a
  yield, which puts the value in the stepping frame's R[A], the suspension's words and PC, and gives -7 (as
  JitYieldFast's -5, with no frame for the stub to take off). A bail at PC leaves the generator suspended there, as the step's writes left its registers
  (all of them live, no resume register), and gives -6: JitGenStepStub's usual path resumes it there. Each bail
  counts, except at a return; past JIT_DIRECT_LIMIT the yield resumes the usual way }
procedure JitEmitDirect(T: PFuncTemplate; Table: PPtrUInt);
var K, P, J, MR, RC, VR, Tg, Target, L, Q, T1, T2: Integer; InSet: array of Boolean; DNative, BailAt: array of Integer;
  I: QWord; SavedInfo: POptInfo; SavedSlow: Pointer; D: Cardinal; Ctr: PInteger; Cyclic: Boolean; JOp: TOp;
  EntryJmp: Integer;
begin
  MR := T^.MaxRegs;
  SetLength(InSet, T^.CodeLen);
  SetLength(DNative, T^.CodeLen);
  SetLength(BailAt, T^.CodeLen);
  for K := 0 to JitDYCount - 1 do
  begin
    JitDirectStep(T, JitDYield[K].Y, InSet);
    Cyclic := JitStepCyclic(T, InSet);
    for P := 0 to T^.CodeLen - 1 do
    begin
      DNative[P] := -1;
      BailAt[P] := -1;
    end;
    Ctr := PInteger(@Table[T^.CodeLen + K]);
    JitDFixCount := 0;
    { the entry (rax the generator's object, rdi Fr, esi A, as the resume entry has them): past the bail limit,
      or a state array that is old and not remembered (its stores would owe a write barrier), the usual resume }
    PatchHere(JitDYield[K].Disp);
    MovRI(jCX, QWord(PtrUInt(Ctr)));
    JB($81); JMem(7, jCX, 0); JD(JIT_DIRECT_LIMIT);                { cmp dword [rcx], LIMIT }
    JB($0F); JB($83); JD(Cardinal(JitDNormalAt - (JitLen + 4)));  { jae the usual resume }
    MovRM(jDX, jAX, PtrInt(@PObj(nil)^.Aux2));
    MovRI(jR11, PTR_MASK);
    AluRR($21, jDX, jR11, True);
    MovzxBRM(jCX, jDX, PtrInt(@PValueArray(nil)^.Hdr.Flags));
    AluRI(4, jCX, cfOld or cfRemembered, False);
    AluRI(7, jCX, cfOld, False);
    JB($0F); JB($84); JD(Cardinal(JitDNormalAt - (JitLen + 4)));  { je the usual resume }
    { push rbx; push r12; push r13; rbx the registers, r12 the generator, r13 the pointer tag }
    JB($53); JB($41); JB($54); JB($41); JB($55);
    LeaRM(jBX, jDX, PtrInt(@PValueArray(nil)^.Data));
    MovRR(jR12, jAX);
    MovRI(jR13, QWord(TAG_PTR_HI) shl 48);
    { the resumed yield's register undefined (a for-of's step sends nothing), where the code after it reads it }
    RC := Integer((T^.Code[JitDYield[K].Y] shr 8) and $FFFF);
    if ((JitYieldLive(T, JitDYield[K].Y) shr RC) and 1) <> 0 then
    begin
      MovRI(jAX, VUndefined);
      MovMR(jBX, RC * 8, jAX);
    end;
    JitDirect := True;
    SavedInfo := JitInfo;
    SavedSlow := JitSlow;
    JitInfo := nil;
    JitSlow := nil;
    JitDCurPC := JitDYield[K].Y;
    JmpPC(JitDYield[K].Y + 1);
    EntryJmp := JitDFix[JitDFixCount - 1].At;
    for P := 0 to T^.CodeLen - 1 do
    begin
      if not InSet[P] then Continue;
      DNative[P] := JitLen;
      JitDCurPC := P;
      I := T^.Code[P];
      case InsOp(I) of
        opYield:
          begin
            { the value into the stepping frame's R[A] (Fr and A in the stub's slots, past the three pushes) }
            VR := Integer((I shr 24) and $FFFF);
            RC := Integer((I shr 8) and $FFFF);
            MovRM(jSI, jBX, VR * 8);
            MovRM(jDX, jSP, 24 + 40);
            MovsxdRM(jCX, jDX, PtrInt(@PFrame(nil)^.Base));
            MovsxdRM(jDX, jSP, 24 + 32);
            AluRR($01, jCX, jDX, True);
            MovRVar(jAX, JitVarVStack);
            MovMRIdx(jAX, jCX, 0, jSI);
            { the suspension's words (as JitYieldFast's: its resume register, every register live) and its PC; its
              words for handlers and upvalues are 0 already (every suspension of a template without handlers or
              captures writes them so, and a bail leaves them) }
            MovRI(jAX, MkInt(RC));
            MovMR(jBX, MR * 8, jAX);
            MovRI(jAX, MkInt(MR));
            MovMR(jBX, (MR + 1) * 8, jAX);
            Mov32MI(jR12, PtrInt(@PObj(nil)^.Pad), P + 1);
            { a step done: the bail counter down, not below 0 (cmp sets the carry for 0 alone: adc adds 0 then) }
            MovRI(jCX, QWord(PtrUInt(Ctr)));
            JB($83); JMem(7, jCX, 0); JB(1);                         { cmp dword [rcx], 1 }
            JB($83); JMem(2, jCX, 0); JB($FF);                       { adc dword [rcx], -1 }
            JitDirectPop;
            { -7: suspended with the value in R[A], no frame pushed and StackTop untouched (the stub has nothing to
              undo) }
            MovRI(jAX, $FFFFFFF9);
            JB($C3);
          end;
        opRet, opRetUndef: JmpExit(P);
        { a constant or a move into a register nothing reads after it: nothing (a bail resumes on code that
          writes it before any read) }
        opNop, opMov, opLoadI, opLoadUndef, opLoadNull, opLoadHole, opLoadTrue, opLoadFalse:
          if ((JitYieldLive(T, P) shr ((I shr 8) and $FFFF)) and 1) <> 0 then
          begin
            JitSlowCount := 0;
            JitInstr0(T, P, I);
          end;
        opLt, opLe, opGt, opGe:
          begin
            { a compare whose boolean only a jump-if tests (through forward jumps), dead at both its targets:
              the conditional jump of the compare itself (opJNLt and the others: its int and double paths, a
              bail on anything else), its boolean never made }
            Q := P + 1;
            while (Q < T^.CodeLen) and InSet[Q] and ((InsOp(T^.Code[Q]) = opNop) or
              ((InsOp(T^.Code[Q]) = opJmp) and (SarInt64(Int64(T^.Code[Q]), 40) >= 0))) do
              if InsOp(T^.Code[Q]) = opNop then Inc(Q)
              else Q := Q + 1 + Integer(SarInt64(Int64(T^.Code[Q]), 40));
            T1 := -1; T2 := -1;
            if (Q < T^.CodeLen) and InSet[Q] and (InsOp(T^.Code[Q]) in [opJT, opJF]) and
               (Integer((T^.Code[Q] shr 8) and $FFFF) = Integer((I shr 8) and $FFFF)) then
            begin
              { T1 where the compare's false goes, T2 where its true goes }
              if InsOp(T^.Code[Q]) = opJF then
              begin T1 := Q + 1 + Integer(SarInt64(Int64(T^.Code[Q]), 40)); T2 := Q + 1; end
              else begin T1 := Q + 1; T2 := Q + 1 + Integer(SarInt64(Int64(T^.Code[Q]), 40)); end;
              if (T1 <= P) or (T2 <= P) or
                 (((JitYieldLive(T, T1 - 1) shr ((I shr 8) and $FFFF)) and 1) <> 0) or
                 (((JitYieldLive(T, T2 - 1) shr ((I shr 8) and $FFFF)) and 1) <> 0) then T1 := -1;
            end;
            JitSlowCount := 0;
            if T1 < 0 then JitInstr0(T, P, I)
            else
            begin
              case InsOp(I) of
                opLt: JOp := opJNLt;
                opLe: JOp := opJNLe;
                opGt: JOp := opJNGt;
              else JOp := opJNGe;
              end;
              JitInstr0(T, P, QWord(Ord(JOp)) or (((I shr 24) and $FFFF) shl 8) or (((I shr 40) and $FFFF) shl 24) or
                (QWord(Int64(T1 - (P + 1))) shl 40));
              JmpPC(T2);
            end;
          end;
      else
        begin
          if JitBackJump(I) and Cyclic then JitPollExit(P);
          JitSlowCount := 0;
          JitInstr0(T, P, I);
        end;
      end;
    end;
    JitDirect := False;
    JitInfo := SavedInfo;
    JitSlow := SavedSlow;
    { the fixes: a jump within the step to its copy; any other (an exit, a jump out, the epilogue) to the bail at
      its PC }
    for J := 0 to JitDFixCount - 1 do
    begin
      Tg := JitDFix[J].Target;
      if (Tg >= 0) and (Tg < T^.CodeLen) and (DNative[Tg] >= 0) then Target := DNative[Tg]
      else
      begin
        if (Tg >= 0) and (Tg < T^.CodeLen) then P := Tg
        else if (Tg < 0) and (-1 - Tg < T^.CodeLen) then P := -1 - Tg
        else P := JitDFix[J].PC;
        if BailAt[P] < 0 then
        begin
          BailAt[P] := JitLen;
          Mov32MI(jR12, PtrInt(@PObj(nil)^.Pad), P);
          MovRI(jAX, MkInt(-1));
          MovMR(jBX, MR * 8, jAX);
          MovRI(jAX, MkInt(MR));
          MovMR(jBX, (MR + 1) * 8, jAX);
          { a return ends the generator as it should: no failed guard, so no count }
          if not (InsOp(T^.Code[P]) in [opRet, opRetUndef]) then
          begin
            MovRI(jCX, QWord(PtrUInt(Ctr)));
            JB($81); JMem(0, jCX, 0); JD(JIT_DIRECT_BAIL);           { add dword [rcx], BAIL }
          end;
          JitDirectPop;
          MovRI(jAX, $FFFFFFFA);
          JB($C3);
        end;
        Target := BailAt[P];
      end;
      D := Cardinal(Target - (JitDFix[J].At + 4));
      JitBuf[JitDFix[J].At] := D and $FF; JitBuf[JitDFix[J].At + 1] := (D shr 8) and $FF;
      JitBuf[JitDFix[J].At + 2] := (D shr 16) and $FF; JitBuf[JitDFix[J].At + 3] := D shr 24;
    end;
    JitDFixCount := 0;
    { the entry into the typed copy, when the step has one (not one that loops without a yield: its back edge polls) }
    if not Cyclic then
    begin
      Target := JitTypedDirect(T, JitDYield[K].Y, InSet, DNative, -1, False, False);
      if Target >= 0 then PCardinal(@JitBuf[EntryJmp])^ := Cardinal(Target - (EntryJmp + 4));
    end;
  end;
end;

type
  { what a compile hands to its template once its code is there (JitCompile frees it when it does not come to that) }
  TJitParts = record
    Table, Base0: PPtrUInt;
    Info: POptInfo;
  end;

{ (Parts: nil in, and nil again once T has them) }
procedure JitCompileParts(T: PFuncTemplate; var Parts: TJitParts); noinline;
label LCompile;
var PC, I, Exit0, Throw0, Target, L1, L2, L3, ProlOff, F, K, LEnter, EnterOff, ResumeOff, R, Base: Integer;
  Code: PByte; Table, Base0: PPtrUInt; D: Cardinal; Again: Boolean;
  Info: POptInfo;
begin
  if ((JitDebugFlags and 2) <> 0) and not IntrinsicsInit then JitDumpTemplate(T);
  { the intrinsics' set-up (the JS preludes at start-up, a new realm's) runs once: not compiled, and the template
    stays untried for later code }
  if IntrinsicsInit then Exit;
  { an armed limit: nothing compiled (the template stays untried for a later run) }
  if JitBlocked then Exit;
  T^.JitState := 2;
  { a generator's body runs compiled, and so do its yields and returns where the code can make them
    (JitSuspendCode, JitGenStepAfter); an async body is the interpreter's }
  if (T^.Lazy <> nil) or (T^.CodeLen = 0) or T^.IsAsync or JitNoPlace then Exit;
  if not JitCompiled then JitCompilerStart;
  if JitCallStub = nil then JitBuildCallStub;
  if JitICGetHitCode = nil then JitBuildICGetHit;
  if JitNewStub = nil then JitBuildNewStub;
  if (JitGetterStub = nil) and (JitCallStub <> nil) then JitBuildGetterStub;
  if JitGenStepStub = nil then JitBuildGenStepStub;
  { Compiled call, new and getter sites require these shared stubs. }
  if (JitCallStub = nil) or (JitNewStub = nil) or (JitGetterStub = nil) then Exit;
  { the entry table, and past its CodeLen entries a bail counter (zero) for each direct step: freed with it }
  JitDirectYields(T);
  Table := GetMem((T^.CodeLen + JitDYCount) * SizeOf(PtrUInt));
  Parts.Table := Table;
  for K := 0 to JitDYCount - 1 do Table[T^.CodeLen + K] := 0;
  Info := nil;
  Base0 := nil;
  { (the optimizing tier keeps no instruction count or frame bound: none for a template compiled under them) }
  if (OptEnabled = 1) and not InstrCounted and (FrameLimitBase = FRAME_MAX) and not T^.Trusting and
     OptCapturesOk(T) and not T^.IsAsync and
     (T^.ArgsReg < 0) and (T^.RestReg < 0) and not T^.TopLevel and OptPromising(T) then
  begin
    New(Info);
    FillChar(Info^, SizeOf(TOptInfo), 0);
    Parts.Info := Info;
    Base0 := GetMem(T^.CodeLen * SizeOf(PtrUInt));
    Parts.Base0 := Base0;
    Info^.Count := OPT_HOT;
    SetLength(Info^.Tried, T^.CodeLen + 1);
    Info^.Feedback := OTplFb(T);
  end;
  JitInfo := Info;
  { the blocks' leaders: PC 0, the entry, the jumps' and handlers' targets, and the instruction past each that is
    not a JitBatchOp }
  SetLength(JitLeader, T^.CodeLen + 1);
  SetLength(JitBlockEnd, T^.CodeLen);
  for PC := 0 to T^.CodeLen do JitLeader[PC] := False;
  JitLeader[0] := True;
  if (T^.EntryPC > 0) and (T^.EntryPC < T^.CodeLen) then JitLeader[T^.EntryPC] := True;
  for PC := 0 to T^.CodeLen - 1 do
  begin
    if not JitBatchOp(InsOp(T^.Code[PC])) then JitLeader[PC + 1] := True;
    if InsOp(T^.Code[PC]) in [opJmp, opJT, opJF, opJNullish, opJNotNullish, opJUndef, opJNotUndef, opJNLt, opJNLe,
       opJNGt, opJNGe, opJSEq, opJNSEq, opJNotArrIdx, opIterNext, opTry] then
    begin
      Target := PC + 1 + Integer(SarInt64(Int64(T^.Code[PC]), 40));
      if (Target >= 0) and (Target < T^.CodeLen) then JitLeader[Target] := True;
    end;
  end;
LCompile:
  JitBlocks(T);
  JitRewind(0);
  JitFixCount := 0;
  JitYieldLiveT := nil;
  JitDeferCount := 0;
  JitDeferJumpCount := 0;
  JitChargeFailCount := 0;
  JitUncharged := 0;
  SetLength(JitNative, T^.CodeLen);
  SetLength(JitExitOf, T^.CodeLen);
  SetLength(JitExitR, T^.CodeLen);
  SetLength(JitExitRN, T^.CodeLen);
  for PC := 0 to T^.CodeLen - 1 do
  begin
    JitExitOf[PC] := -1;
    JitExitR[PC] := -1;
    JitExitRN[PC] := 0;
  end;
  JitCharging := True;
  JitChargeInline := InstrCounted;
  { the call and new stubs' entry (JitCall), for a template they call inline: the registers past the arguments
    (rdi R', r14w Argc) undefined, then the prologue. With Argc >= NumParams they are NumParams + 1 to MaxRegs - 1,
    stored two at a time; with fewer arguments, from Argc + 1 four at a time (up to 3 slots past MaxRegs: the stubs'
    stack check leaves room for them) }
  if T^.FastCall and not T^.IsGenerator then
  begin
    { JitCall: the fill (Argc in r14w), then the prologue }
    JitEmitFill(T, False);
    LEnter := JmpFwd;
    { JitEnter: the frame, the fill (Argc in si), then the prologue (rdi R', rdx the frame, ecx 1, rsi the entry) }
    EnterOff := JitLen;
    JitEmitEnter(T);
    JitEmitFill(T, True);
    MovRR(jSI, jAX);
    MovRI(jCX, 1);
    PatchHere(LEnter);
  end;
  ProlOff := JitLen;
  { prologue: the three callee-saved registers the code keeps, then the instruction's code (rsi) }
  { push rbx; push r12; push rbp; push r13; push r14: rsp 16-byte aligned for calls }
  JB($53); JB($41); JB($54); JB($55); JB($41); JB($55); JB($41); JB($56);
  MovRR(jBX, jDI); MovRR(jR12, jDX);
  MovRI(jR13, QWord(TAG_PTR_HI) shl 48);         { r13: the pointer tag }
  if Length(T^.ICs) > 0 then MovRI(jR14, QWord(PtrUInt(@T^.ICs[0])));   { r14: the template's ICs }
  JB($89); JB($CD);                              { mov ebp, ecx }
  JB($FF); JB($E6);                              { jmp rsi }
  { a generator's resume entry for JitGenStepStub (past the prologue's jump: nothing falls into it) }
  if T^.IsGenerator then ResumeOff := JitEmitResume(T) else ResumeOff := -1;
  if ResumeOff < 0 then JitDYCount := 0;
  SetLength(JitTakenAt, T^.CodeLen);
  { the loop headers (back edges' targets), each at a cache line's start (JitAlignLine). One that can have an optimized region
    (JitHeadEntry): entered from before the loop, the code goes into the region there through the template's
    optimized table, so it runs on each call, not only once a count-down ends (a back edge goes to the header's own
    code) }
  SetLength(JitLoopHead, T^.CodeLen + 1);
  SetLength(JitHeadEntry, T^.CodeLen + 1);
  for PC := 0 to T^.CodeLen do begin JitLoopHead[PC] := False; JitHeadEntry[PC] := -1; end;
  for PC := 0 to T^.CodeLen - 1 do
    if JitBackJump(T^.Code[PC]) then
    begin
      Target := PC + 1 + Integer(SarInt64(Int64(T^.Code[PC]), 40));
      JitLoopHead[Target] := True;
      if (Info <> nil) and (Target > 0) and (InsOp(T^.Code[PC]) = opJmp) then JitHeadEntry[Target] := 0;
    end;
  for PC := 0 to T^.CodeLen - 1 do
  begin
    if JitHeadEntry[PC] >= 0 then
    begin
      JitHeadEntry[PC] := JitLen;
      MovRI(jAX, QWord(PtrUInt(@Info^.Table)));
      MovRM(jAX, jAX, 0);
      AluRR($85, jAX, jAX, True);
      L1 := JccFwd(ccE);
      { (a region that deopted past the bound is not entered again: the baseline runs on, and the next back edge's
        count-down, started at 1 by that deopt, has OptMaybe drop it, as JitCountDownLoop does) }
      MovRI(jDX, QWord(PtrUInt(@Info^.Deopts)));
      JB($81); JB($3A); JD(OPT_MAX_DEOPTS);      { cmp dword [rdx], OPT_MAX_DEOPTS }
      L3 := JccFwd(ccG);
      MovRM(jAX, jAX, PC * 8);
      AluRR($85, jAX, jAX, True);
      L2 := JccFwd(ccE);
      JB($FF); JB($E0);                          { jmp rax (the baseline's own entry: the code right below) }
      PatchHere(L1); PatchHere(L2); PatchHere(L3);
    end;
    if JitLoopHead[PC] then JitAlignLine;
    JitNative[PC] := JitLen;
    JitTaken := True;
    { a block's leader charges the block (every way into compiled code enters at a leader: JitTable holds no other
      instruction); its instructions' exits give back what they do not run }
    JitCurPC := PC;
    if JitLeader[PC] then JitCharge(PC, JitBlockEnd[PC] - PC + 1);
    if (PC = 0) and (Info <> nil) then JitCountDown(0);
    if JitBackJump(T^.Code[PC]) then JitPollExit(PC);
    if (TOp(T^.Code[PC] and $FF) = opIterNext) and JitPairPattern(T, PC) then JitPairPC := PC;
    JitInstr(T, PC, T^.Code[PC]);
    JitPairPC := -1;
    {$IFDEF GOCCIA_JITSTATS}Inc(JitOpBytes[T^.Code[PC] and $FF], JitLen - JitNative[PC]); Inc(JitOpCount[T^.Code[PC] and $FF]);{$ENDIF}
    JitTakenAt[PC] := JitTaken;
    { past what JitPublish takes: the template stays interpreted (a long run-once initializer, such as a large
      literal, is not emitted to the end only to be dropped) }
    if JitLen > JIT_MAX_CODE_BYTES then Exit;
  end;
  JitCurPC := -1;
  { past the end (never reached: the last instruction is a return) }
  JmpExit(T^.CodeLen - 1);
  if JitDYCount > 0 then JitEmitDirect(T, Table);
  JitEmitDeferred(T);
  JitCurPC := -1;
  { the charges' cold blocks: the units back, then JitChargeSlow's charge; charged, on into the block, else (the cap
    refused, or a shared budget's next reserve is due) the exit at its first instruction, where the interpreter's
    charges reserve, or abort the run, where it would have }
  for I := 0 to JitChargeFailCount - 1 do
  begin
    PatchHere(JitChargeFails[I].At);
    if JitChargeFails[I].OutOfLine then
    begin
      { the charge itself, then back; too few units left, on below }
      JitSubInstrLeft(JitChargeFails[I].N);
      JB($0F); JB($8C); JD(5);                                       { jl: past the jmp }
      JB($E9); JD(Cardinal(JitChargeFails[I].Resume - (JitLen + 4)));
    end;
    JitAddInstrLeft(JitChargeFails[I].N);
    MovRI(jDI, QWord(JitChargeFails[I].N));
    CallAbs(@JitChargeSlow);
    JB($84); JB($C0);                                                { test al, al }
    JB($0F); JB($85); JD(Cardinal(JitChargeFails[I].Resume - (JitLen + 4)));   { jnz: on }
    JmpExit(JitChargeFails[I].PC);
  end;
  { the exits: eax the PC the interpreter runs; the epilogue }
  Exit0 := JitLen;
  JB($41); JB($5E); JB($41); JB($5D); JB($5D); JB($41); JB($5C); JB($5B); JB($C3);  { pop r14; pop r13; pop rbp; pop r12; pop rbx; ret }
  { the throw exit: -1 }
  Throw0 := JitLen;
  MovRI(jAX, $FFFFFFFF);
  JB($E9); JD(Cardinal(Exit0 - (JitLen + 4)));
  JitCharging := False;
  { a jump into a block past its leader comes from the block's code before it, which charged the instructions there:
    anything else would need a charge on the way, so the instruction becomes a leader and the template is compiled
    again }
  Again := False;
  for I := 0 to JitFixCount - 1 do
  begin
    Target := JitFixes[I].Target;
    if (Target >= 0) and (Target < T^.CodeLen) and not JitLeader[Target] and
       (JitFixes[I].Refund < JitBlockEnd[Target] - Target + 1) then
    begin
      JitLeader[Target] := True;
      Again := True;
    end;
  end;
  if Again then goto LCompile;
  { each jump's destination: an exit stub (eax the PC the interpreter runs), the epilogue, the throw exit or an
    instruction's code, through a stub that first gives back the units charged ahead that will not run there }
  if Length(JitFixDest) < JitFixCount then SetLength(JitFixDest, JitFixCount + 256);
  for I := 0 to JitFixCount - 1 do
  begin
    Target := JitFixes[I].Target;
    R := JitFixes[I].Refund;
    if (Target >= 0) and (Target < T^.CodeLen) and not JitLeader[Target] then
      Dec(R, JitBlockEnd[Target] - Target + 1);
    if (R < 0) or (R > JIT_BLOCK_MAX) then
    begin
      { (never: the blocks bound it) }
      Exit;
    end;
    if Target < 0 then
    begin
      PC := -1 - Target;
      if R = 0 then
      begin
        if JitExitOf[PC] < 0 then
        begin
          JitExitOf[PC] := JitLen;
          MovRI(jAX, QWord(PC));
          JB($E9); JD(Cardinal(Exit0 - (JitLen + 4)));
        end;
        JitFixDest[I] := JitExitOf[PC];
      end
      else
      begin
        if (JitExitR[PC] < 0) or (JitExitRN[PC] <> R) then
        begin
          JitExitR[PC] := JitLen;
          JitExitRN[PC] := R;
          JitAddInstrLeft(R);
          MovRI(jAX, QWord(PC));
          JB($E9); JD(Cardinal(Exit0 - (JitLen + 4)));
        end;
        JitFixDest[I] := JitExitR[PC];
      end;
    end
    else
    begin
      if Target = JIT_EPILOGUE then Base := Exit0
      else if Target = JIT_THROW then Base := Throw0
      else Base := JitNative[Target];
      if R = 0 then JitFixDest[I] := Base
      else
      begin
        JitFixDest[I] := JitLen;
        JitAddInstrLeft(R);
        JB($E9); JD(Cardinal(Base - (JitLen + 4)));
      end;
    end;
  end;
  for I := 0 to JitFixCount - 1 do
  begin
    D := Cardinal(JitFixDest[I] - (JitFixes[I].At + 4));
    JitBuf[JitFixes[I].At] := D and $FF; JitBuf[JitFixes[I].At + 1] := (D shr 8) and $FF;
    JitBuf[JitFixes[I].At + 2] := (D shr 16) and $FF; JitBuf[JitFixes[I].At + 3] := D shr 24;
  end;
  Code := JitPublish(False);
  if Code = nil then
  begin
    { no executable memory: the template stays interpreted, and nothing of this compile is kept }
    Exit;
  end;
  {$IFDEF GOCCIA_JITSTATS}Inc(JitCompiles); Inc(JitCodeBytes, JitLen);{$ENDIF}
  if (JitDebugFlags and 1) <> 0 then JitMapEntry(Code, JitLen, T, 'base');
  if ((JitDebugFlags and 2) <> 0) and (T^.Name <> nil) and
     (Pos(GetEnvironmentVariable('GOCCIA_JITDUMP'), UTF8Encode(StrToUnicode(T^.Name))) > 0) then
    for PC := 0 to T^.CodeLen - 1 do
      WriteLn(ErrOutput, 'jitpc ', HexStr(PtrUInt(Code) + PtrUInt(JitNative[PC]), 16), ' ', PC);
  { an instruction the code only exits at has no entry: FastLoop does not go in to come straight back out }
  { the template's table enters only at its blocks' leaders, where the code charges each block; the optimizing tier
    (which runs uncounted only: JitBlockedNow) embeds and deopts into the baseline at any instruction, through its
    own table of every entry }
  T^.JitComplete := True;
  for PC := 0 to T^.CodeLen - 1 do
  begin
    if JitTakenAt[PC] then
    begin
      if Base0 <> nil then Base0[PC] := PtrUInt(Code) + PtrUInt(JitNative[PC]);
      if JitLeader[PC] then Table[PC] := PtrUInt(Code) + PtrUInt(JitNative[PC]) else Table[PC] := 0;
    end
    else
    begin
      if Base0 <> nil then Base0[PC] := 0;
      Table[PC] := 0;
      T^.JitComplete := False;
    end;
  end;
  T^.JitTable := Table;
  T^.Jit := Code + ProlOff;
  if ResumeOff >= 0 then T^.JitResume := Code + ResumeOff else T^.JitResume := nil;
  if T^.FastCall and not T^.IsGenerator then
  begin
    T^.JitCall := Code;
    T^.JitEnter := Code + EnterOff;
  end;
  T^.JitCallKind := Ord(T^.FastCall and not T^.IsGenerator) or (Ord(T^.IsStrict or T^.IsArrow) shl 1);
  T^.JitState := 1;
  if Info <> nil then
  begin
    Info^.BaseTable := Base0;
    Info^.LeadTable := Table;
    T^.Opt := Info;
  end;
  Parts := Default(TJitParts);
end;

procedure JitAtRest; forward;
procedure JitTablesFree; forward;

threadvar { thread-scratch: the compiler's }
  JitRefusals: Integer;   { the compiles that were refused memory since one that was not }

{ the caches made since the lists had ADefs and APrivs of them, whose code was not installed }
procedure JitDropCaches(ADefs, APrivs: Integer);
begin
  while JitDefListCount > ADefs do
  begin
    Dec(JitDefListCount);
    FreeMem(JitDefList[JitDefListCount]);
  end;
  while JitPrivListCount > APrivs do
  begin
    Dec(JitPrivListCount);
    FreeMem(JitPrivList[JitPrivListCount]);
  end;
end;

procedure JitCompile(T: PFuncTemplate);
const MAX_WAIT_DOUBLINGS = 16;
var Parts: TJitParts; Defs, Privs: Integer;
begin
  Parts := Default(TJitParts);
  Defs := JitDefListCount;
  Privs := JitPrivListCount;
  try
    JitCompileParts(T, Parts);
    if T^.JitState = 1 then JitRefusals := 0;
  except
    on EOutOfMemory do
    begin
      { a compile can do without: T runs on in the interpreter, and is tried again after JitHot entries, twice as many
        after each further refusal. The tables that several share a length check of may differ in length now, so all
        go }
      JitTablesFree;
      T^.JitState := 0;
      T^.JitCount := Max(-MaxInt, JitHot - Int64(JitHot) shl Min(JitRefusals, MAX_WAIT_DOUBLINGS));
      Inc(JitRefusals);
    end;
  end;
  if Parts.Table = nil then Exit;
  JitDropCaches(Defs, Privs);
  FreeMem(Parts.Table);
  if Parts.Base0 <> nil then FreeMem(Parts.Base0);
  if Parts.Info <> nil then Dispose(Parts.Info);
  JitAtRest;
end;

{$I Goccia.Opt.inc}

{ whether a counted run's entry or back edge at T calls XJitRun: T compiled, or its entries reach JitHot with this
  one. A template not hot yet counts the entry here, as XJitRun would, without the call }
function JitWorthRun(T: PFuncTemplate): Boolean; inline;
begin
  if T^.JitState <> 0 then Exit(T^.JitState <> 2);
  if T^.JitCount + 1 < JitHot then
  begin
    Inc(T^.JitCount);
    Exit(False);
  end;
  Result := True;
end;

{ FastLoop's entry into frame Fr's code at PC: the PC the interpreter goes on with (compiles the template first
  when it has not been tried) }
function XJitRun(Fr: PFrame; PC: Integer): Integer; noinline;
var T: PFuncTemplate;
begin
  T := Fr^.Tpl;
  if T^.JitState = 0 then
  begin
    Inc(T^.JitCount);
    if T^.JitCount < JitHot then Exit(PC);
    JitCompile(T);
  end;
  { (OptMaybe tries no region under an instruction count or a frame bound) }
  if (T^.Opt <> nil) and ((POptInfo(T^.Opt)^.Count <= 0) or (POptInfo(T^.Opt)^.Deopts > OPT_MAX_DEOPTS)) then
    OptMaybe(Fr, PC);
  if (T^.Jit = nil) or (PPtrUInt(T^.JitTable)[PC] = 0) then
  begin
    {$IFDEF GOCCIA_JITSTATS}if T^.Jit <> nil then Inc(JitNoEntry[T^.Code[PC] and $FF]);{$ENDIF}
    Exit(PC);
  end;
  { the native stack: code entered inside code's call (XJitCall's nested Execute) counts; past the bound the
    interpreter runs the frames, which keeps a deep recursion's native depth bounded }
  if JitDepthMax = 0 then JitThreadInit;
  if JitTooDeep then Exit(PC);
  Inc(JitDepth);
  Result := TJitFn(T^.Jit)(@VStack[Fr^.Base], Pointer(PPtrUInt(T^.JitTable)[PC]), Fr, 0);
  Dec(JitDepth);
  {$IFDEF GOCCIA_JITSTATS}Inc(JitEntries); if Result >= 0 then Inc(JitExits[T^.Code[Result] and $FF]);{$ENDIF}
end;

procedure JitReadHot; noinline;
begin
  JitHot := StrToIntDef(GetEnvironmentVariable('GOCCIA_JIT_HOT'), JIT_HOT);
  if JitHot < 1 then JitHot := 1;
end;

{ the compiler's variables as they are between two compiles }
procedure JitAtRest;
begin
  JitCurPC := -1; JitPairPC := -1; JitSlowJump := -1; JitIterY := -1; JitIterOnceD := -1; JitIterClearD := -1;
  OLeaveFbPC := -1; OLeaveNoteReg := -1;
  JitCharging := False; JitDirect := False; JitIterQuiet := False;
  JitUncharged := 0; JitSlowCount := 0;
  JitSlow := nil; JitIterGen := nil; JitInfo := nil; JitYieldLiveT := nil;
end;

{ the engine's first compilation: it takes part in what the thread's engines share, and the compiler's variables that
  rest at -1 are set }
procedure JitCompilerStart; noinline;
begin
  JitCompiled := True;
  Inc(JitEngines);
  if JitEngines = 1 then JitAtRest;
end;

{ the compiler's tables, which the next compile makes anew }
procedure JitTablesFree;
begin
  JitAtRest;
  JitCap := 0;
  JitDefCaches := nil; JitSlowList := nil; JitDefer := nil; JitDeferJumps := nil; JitYieldLiveOf := nil;
  JitDFix := nil; JitDYield := nil; JitIGFix := nil; JitIGAft := nil; JitBuf := nil; JitFixes := nil;
  JitNative := nil; JitExitOf := nil; JitTakenAt := nil; JitLoopHead := nil; JitHeadEntry := nil; JitLeader := nil;
  JitBlockEnd := nil; JitExitR := nil; JitExitRN := nil; JitFixDest := nil; JitChargeFails := nil;
  JitVarRefs := nil; JitVarRefCount := 0;
  ON := nil; OB := nil; OBlockOf := nil; OExit := nil; OEmbed := nil; OTypeofAtom := nil; OEmbedNode := nil;
  OElemSpec := nil; OCaptured := nil; OCapList := nil; OPropSlot := nil; OPropShape := nil; OPropKind := nil;
  OPropVK := nil; OPropNew := nil; OAllocCap := nil; ODefSlot := nil; ODefShape := nil; ODefNew := nil;
  OFactCap := nil; OEndCap := nil; OFactInl := nil; OEndInl := nil; OSpecMemo := nil; OValId := nil; OObjVal := nil;
  OLd := nil; OEndValId := nil; OEndLd := nil; OPropIC := nil; OPropAcc := nil; OMathSpec := nil; ODVSpec := nil;
  OPropNat := nil; OInlMax := nil; OElemChecked := nil; OElemTA := nil; OElemFrom := nil; OElemTAW := nil;
  OShapeChk := nil; OShapeChkKind := nil; OShapeChkPC := nil; OShapeChkCap := nil; OHoldE := nil; OHoldPC := nil;
  OHoldChk := nil; OFChk := nil; OAsmShape := nil; OAsmKind := nil; OAsmInl := nil; OAsmFb := nil; OTASlot := nil;
  OTAKMax := nil; OTADisp := nil; OLTC := nil; OLTCOf := nil; OLoopOnce := nil; OOnceOf := nil; OOnceClr := nil;
  OOnceCallee := nil; OOnceGuardW := nil; OFactShape := nil; OFactKind := nil; OEndShape := nil; OEndKind := nil;
  OVCode := nil; OVTpl := nil; OVPC := nil; OVFb := nil; OVRole := nil; OVSite := nil; OVFrame := nil;
  OSites := nil; OInlBan := nil; OFS := nil; OPhiArg := nil; ORepl := nil; OOrder := nil; OSiteTop := nil;
  OElided := nil; OVDesc := nil; OVDropReg := nil; OLive := nil; OTplLive := nil; OHandlerLive := nil;
  OTplLiveTryPC := nil; OTplLiveCov := nil; OWritten := nil; OInTry := nil; OInlTry := nil; OIterDone := nil; ONumUse := nil; OMap := nil;
  OUpvNode := nil; OUpvEp := nil; OUpvBlk := nil; OGuards := nil; OGuardJumps := nil; OGJ := nil; OCold := nil;
  OBranchFix := nil; OHeldTag := nil; OExitLive := nil;
end;

{ what the thread's engines share: the stubs' code and the compiler's buffers }
procedure JitCompilerFree;
var I: Integer;
begin
  JitEngines := 0;
  JitCallStub := nil; JitCallStubObj := nil; JitICGetHitCode := nil; JitKeyedGetCode := nil; JitCallPost := nil;
  JitNewStub := nil; JitGetterStub := nil; JitGenStepStub := nil;
  for I := 0 to JitStubMappingCount - 1 do Fpmunmap(JitStubMappings[I].Address, JitStubMappings[I].Size);
  FillChar(JitStubMappings, SizeOf(JitStubMappings), 0);
  JitStubMappingCount := 0;
  JitNextCode := nil;
  JitTablesFree;
end;

{ the engine is gone, and with the thread's last one that compiled what they share }
procedure JitCompilerDone;
begin
  if not JitCompiled then Exit;
  JitCompiled := False;
  Dec(JitEngines);
  if JitEngines = 0 then JitCompilerFree;
end;

function JitOn: Boolean;
{$IFDEF LINUX}var Cmds: TSysResult;{$ENDIF}
begin
  { JitPublish's barrier: registered once for the process, where the kernel has it }
  {$IFDEF LINUX}
  Cmds := Do_SysCall(syscall_nr_membarrier, MEMBARRIER_CMD_QUERY, 0, 0);
  JitSyncCore := (Cmds > 0) and ((Cmds and MEMBARRIER_CMD_PRIVATE_EXPEDITED_SYNC_CORE) <> 0) and
    (Do_SysCall(syscall_nr_membarrier, MEMBARRIER_CMD_REGISTER_PRIVATE_EXPEDITED_SYNC_CORE, 0, 0) = 0);
  {$ENDIF}
  JitVarVStack := PtrInt(PtrUInt(@VStack) - JitVarBase);
  JitVarGlobalObj := PtrInt(PtrUInt(@GlobalObj) - JitVarBase);
  JitVarGLexCells := PtrInt(PtrUInt(@GLexCells) - JitVarBase);
  JitVarNurseryStart := PtrInt(PtrUInt(@NurseryStart) - JitVarBase);
  JitVarNurseryLimit := PtrInt(PtrUInt(@NurseryLimit) - JitVarBase);
  JitVarNurseryEnd := PtrInt(PtrUInt(@NurseryEnd) - JitVarBase);
  JitVarNurseryTop := PtrInt(PtrUInt(@NurseryTop) - JitVarBase);
  JitVarArrayIterNext := PtrInt(PtrUInt(@ArrayIterNextFn) - JitVarBase);
  JitVarGenNext := PtrInt(PtrUInt(@GenNextFn) - JitVarBase);
  JitVarGenStepRet := PtrInt(PtrUInt(@GenStepRet) - JitVarBase);
  JitVarFrames := PtrInt(PtrUInt(@Frames) - JitVarBase);
  JitVarFrameTop := PtrInt(PtrUInt(@FrameTop) - JitVarBase);
  JitVarStackTop := PtrInt(PtrUInt(@StackTop) - JitVarBase);
  JitVarJitDepth := PtrInt(PtrUInt(@JitDepth) - JitVarBase);
  JitVarJitDepthMax := PtrInt(PtrUInt(@JitDepthMax) - JitVarBase);
  JitVarStackFloor := PtrInt(PtrUInt(@JitStackFloor) - JitVarBase);
  JitVarFrameLimit := PtrInt(PtrUInt(@FrameLimit) - JitVarBase);
  JitVarGenYielded := PtrInt(PtrUInt(@GenYielded) - JitVarBase);
  JitVarCurNewTarget := PtrInt(PtrUInt(@CurNewTarget) - JitVarBase);
  JitVarNativeData := PtrInt(PtrUInt(@NativeData) - JitVarBase);
  JitVarNativeSelf := PtrInt(PtrUInt(@NativeSelf) - JitVarBase);
  JitVarMegaICTab := PtrInt(PtrUInt(@MegaICTab) - JitVarBase);
  JitVarInterrupt := PtrInt(PtrUInt(@Interrupt) - JitVarBase);
  JitVarGCEpoch := PtrInt(PtrUInt(@GCEpoch) - JitVarBase);
  JitVarArrayProto := PtrInt(PtrUInt(@ArrayProto) - JitVarBase);
  JitVarObjectProto := PtrInt(PtrUInt(@ObjectProto) - JitVarBase);
  JitVarHandlers := PtrInt(PtrUInt(@Handlers) - JitVarBase);
  JitVarHandlerTop := PtrInt(PtrUInt(@HandlerTop) - JitVarBase);
  JitVarOpenUpvals := PtrInt(PtrUInt(@OpenUpvals) - JitVarBase);
  JitVarOpenCount := PtrInt(PtrUInt(@OpenCount) - JitVarBase);
  JitVarInstrCounted := PtrInt(PtrUInt(@InstrCounted) - JitVarBase);
  JitVarFunctionProto := PtrInt(PtrUInt(@FunctionProto) - JitVarBase);
  JitVarHIFPShape := PtrInt(PtrUInt(@HIFPShape) - JitVarBase);
  JitVarGeneratorProto := PtrInt(PtrUInt(@GeneratorProto) - JitVarBase);
  JitVarIteratorProto := PtrInt(PtrUInt(@IteratorProto) - JitVarBase);
  JitVarIterSelf := PtrInt(PtrUInt(@IterSelfFn) - JitVarBase);
  JitVarGIShapeGP := PtrInt(PtrUInt(@GIShapeGP) - JitVarBase);
  JitVarGIShapeIP := PtrInt(PtrUInt(@GIShapeIP) - JitVarBase);
  JitVarGISlotGP := PtrInt(PtrUInt(@GISlotGP) - JitVarBase);
  JitVarGISlotIP := PtrInt(PtrUInt(@GISlotIP) - JitVarBase);
  JitVarGIOkGP := PtrInt(PtrUInt(@GIOkGP) - JitVarBase);
  JitVarGIOkIP := PtrInt(PtrUInt(@GIOkIP) - JitVarBase);
  JitVarMapIterNext := PtrInt(PtrUInt(@MapIterNextFn) - JitVarBase);
  JitVarMapProto := PtrInt(PtrUInt(@MapProto) - JitVarBase);
  JitVarMapIterProto := PtrInt(PtrUInt(@MapIterProto) - JitVarBase);
  JitVarMapIterFn := PtrInt(PtrUInt(@MapIterFnPublic) - JitVarBase);
  JitVarMSIShape0 := PtrInt(PtrUInt(@MSIShape[0]) - JitVarBase);
  JitVarMSIShape1 := JitVarMSIShape0 + SizeOf(MSIShape[0]);   { (element 1: element 0's address and a constant, not @MSIShape[1]) }
  JitVarMSIVer0 := PtrInt(PtrUInt(@MSIVer[0]) - JitVarBase);
  JitVarMSIVer1 := JitVarMSIVer0 + SizeOf(MSIVer[0]);   { (element 1: element 0's address and a constant, not @MSIVer[1]) }
  JitVarMSISlot0 := PtrInt(PtrUInt(@MSISlot[0]) - JitVarBase);
  JitVarMSISlot1 := JitVarMSISlot0 + SizeOf(MSISlot[0]);   { (element 1: element 0's address and a constant, not @MSISlot[1]) }
  JitVarMapIterShape := PtrInt(PtrUInt(@MapSetIterShapes[0]) - JitVarBase);
  JitVarCoverageOn := PtrInt(PtrUInt(@CoverageOn) - JitVarBase);
  JitVarProfileOn := PtrInt(PtrUInt(@ProfileOn) - JitVarBase);
  JitVarInstrLeft := PtrInt(PtrUInt(@InstrLeft) - JitVarBase);
  JitVarFrameLimitBase := PtrInt(PtrUInt(@FrameLimitBase) - JitVarBase);
  JitVarMultiRealm := PtrInt(PtrUInt(@MultiRealm) - JitVarBase);
  if JitEnabled < 0 then
    if GetEnvironmentVariable('GOCCIA_JIT') = '0' then JitEnabled := 0 else JitEnabled := 1;   { on unless GOCCIA_JIT=0 }
  if JitEnabled = 1 then JitReadHot;
  if GetEnvironmentVariable('GOCCIA_OPT') = '0' then OptEnabled := 0;
  OptLog := GetEnvironmentVariable('GOCCIA_OPTLOG') = '1';
  OptMax := StrToIntDef(GetEnvironmentVariable('GOCCIA_OPTMAX'), -1);
  OptReadNoEmbed;
  Result := JitEnabled = 1;
end;
{$ENDIF}

{$IFNDEF GOCCIA_JIT}
{ no JIT on this target: nothing inlined, nothing compiled }
function InlinedFrameCount(I: Integer): Integer;
begin
  Result := 0;
end;

procedure InlinedFrame(I, J: Integer; out Closure: TValue; out Tpl: PFuncTemplate; out Base, Argc: Integer);
begin
  Closure := VUndefined;
  Tpl := nil;
  Base := 0;
  Argc := 0;
end;

procedure JitForgetRetiredShapes;
begin
end;

procedure JitNoteDblStore(IC: PPropIC);
begin
  IC^.DblNoted := 1;
end;
{$ENDIF}
