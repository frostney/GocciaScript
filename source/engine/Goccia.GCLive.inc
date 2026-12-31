{ Goccia.GCLive.inc (Goccia.VM): the registers of a frame a collection keeps. A template's liveness is computed from its
  bytecode the first time a collection finds one of its frames on the stack, and kept with it (TFuncTemplate.GCLive):
  for each value of a frame's PC, the registers the frame may still read. GCClearDead sets every other register of
  each frame undefined before the roots are scanned, so a value no instruction will read again is not kept.

  A frame's PC is the instruction after the one running (each tier stores it so before anything that can collect),
  or, for a frame that has not started or was just resumed, the next one to run: a row is what the instruction before
  it may still read while it runs (what it reads, what it writes, and what is read after it), together with what is
  read from the PC on. A register an instruction writes only once nothing it runs can collect any more (TGCIns.LLo) is
  left out: until that write it holds the value the instruction replaces, a loop binding's last one, which nothing
  reads again (#3733). While an instruction calls (a frame pushed at A + 1, or a native given the registers from A + 2),
  the registers from A on belong to the call: GCClearDead stops at A. }

const
  GCK_NORMAL = 0;
  GCK_CALL = 1;   { a call: the registers from A on are the call's (Stop) }
  GCK_ALL = 2;    { not described here: every register is read }
  { the most row words a template's liveness may take (16 MiB); a larger template keeps every register }
  GCLIVE_MAX_QWORDS = 1 shl 21;
  { the most handlers times instructions it walks (each handler's cover is a pass over the code, and the fixpoint
    asks every handler at every instruction): past it, as a script of thousands of for-of loops, the template
    keeps every register rather than make a collection's first meeting with it take seconds }
  GCLIVE_MAX_COVER = 1 shl 21;
  { the most row words its fixpoint may visit, handler words included (the passes grow with loop nesting): past it,
    as a generated function of a hundred nested loops in try blocks with thousands of locals, the template keeps
    every register }
  GCLIVE_MAX_WORK = Int64(1) shl 26;
  GCLIVE_NONE = Pointer(1);

type
  TGCBoolArr = array of Boolean;
  TGCIns = record
    Kind: Integer;
    NR, NW: Integer;
    RLo, RHi: array[0..4] of Integer;
    WLo, WHi: array[0..2] of Integer;
    { the writes among those that are the last thing the instruction does, in every tier: whatever it allocates or
      calls comes first, so a collection while it runs finds the old value. A tier that writes one of these and then
      allocates loses the new value to the collection: it makes the write W's }
    NL: Integer;
    LLo, LHi: array[0..1] of Integer;
    { a write that may not happen on the way on (a done iterator, a jump): nothing it writes is known dead before it }
    Cond: Boolean;
    Stop: Integer;   { GCK_CALL: the first register of the call }
    FK: Integer;     { a register it surely writes when it goes on to the next instruction (not when it jumps or
                       throws): an iterator step's value; -1 none }
  end;

{ the liveness block: W words a row, then CodeLen + 1 stops (Int32, rounded up to whole words), then the rows }
function GCLiveW(L: Pointer): Integer; inline;
begin Result := PInteger(L)[0]; end;
function GCLiveStops(L: Pointer): PInteger; inline;
begin Result := PInteger(PByte(L) + 8); end;
function GCLiveRows(L: Pointer; N: Integer): PQWord; inline;
begin Result := PQWord(PByte(L) + 8 + (((N + 1) * 4 + 7) and not 7)); end;

{ instruction I's registers: what it reads and writes, and whether it calls }
procedure GCInsRegs(I: QWord; MaxRegs: Integer; out G: TGCIns);
var A, B, C, CS: Integer; Op: TOp;
  procedure R(Lo, Hi: Integer);
  begin
    if (Lo < 0) or (Hi < Lo) then Exit;
    if G.NR > High(G.RLo) then begin G.Kind := GCK_ALL; Exit; end;
    G.RLo[G.NR] := Lo; G.RHi[G.NR] := Hi; Inc(G.NR);
  end;
  procedure W(Lo, Hi: Integer);
  begin
    if (Lo < 0) or (Hi < Lo) then Exit;
    if G.NW > High(G.WLo) then begin G.Kind := GCK_ALL; Exit; end;
    G.WLo[G.NW] := Lo; G.WHi[G.NW] := Hi; Inc(G.NW);
  end;
  procedure WLast(Lo, Hi: Integer);
  begin
    W(Lo, Hi);
    G.LLo[G.NL] := Lo; G.LHi[G.NL] := Hi; Inc(G.NL);
  end;
begin
  G.Kind := GCK_NORMAL; G.NR := 0; G.NW := 0; G.NL := 0; G.Cond := False; G.Stop := MaxRegs; G.FK := -1;
  Op := TOp(I and $FF);
  A := (I shr 8) and $FFFF;
  B := (I shr 24) and $FFFF;
  C := Integer(I shr 40);                     { unsigned 24 bits }
  CS := Integer(SarInt64(Int64(I), 40));      { signed }
  case Op of
    opNop, opCovStmt, opCovBranch, opCovFn, opDebugger, opDeclGlobals, opTry, opEndTry, opJmp, opRetUndef,
    opThrowConst, opEvalHint: ;
    opMov: begin R(B, B); W(A, A); end;
    opLoadK, opLoadI, opLoadUndef, opLoadNull, opLoadTrue, opLoadFalse, opLoadHole, opGetUpv, opLoadHome,
    opLoadNewTarget, opGetGLex, opLoadCallee, opArgCount, opHasGlobalRef, opModGetUC, opModGetU:
      W(A, A);
    opGetGlobal, opTypeofGlobal, opNewPrivName, opNewObj, opClosure, opImportMeta, opDelGlobal, opRegExp:
      WLast(A, A);
    opSetUpv, opSetGlobal, opDefGlobalFunc, opMakeGLex, opSetGLex, opCheckThis, opThrow, opRet, opArrHole,
    opIterCheckObj, opCheckHole, opCheckType, opMapArgTypes, opJT, opJF, opJNullish, opJNotNullish, opJUndef,
    opJNotUndef, opJNotArrIdx:
      R(A, A);
    opClose: if B > A then W(A, B - 1);
    { (C = base + 1: the base it checks first) }
    opToPropKey: begin R(B, B); if C <> 0 then R(C - 1, C - 1); WLast(A, A); end;
    opGetProp, opGetLength, opTypeof, opNot, opToStr, opToNum, opToNumeric, opNeg, opBitNot,
    opAddI, opSubI, opIncI, opBitAndI, opBitOrI, opBitXorI, opShlI, opShrI, opUShrI, opSuperBase, opModGet,
    opDelProp, opWithHas, opWithGet:
      begin R(B, B); WLast(A, A); end;
    { (the receiver goes into A + 1 before the read) }
    opGetMethod: begin R(B, B); W(A + 1, A + 1); WLast(A, A); end;
    opSetProp, opDefProp, opDefField, opArrPush, opSetGlobalRef, opSetProtoLit, opSetHome, opClassField, opDefMethod,
    opDefEnumMember, opArrSpread, opSetFnName, opWithSet, opDefGetter, opDefSetter, opClassSetup, opMakeModCell:
      begin R(A, A); R(B, B); end;
    opObjSpread, opCopyDataProps: begin R(A, A); R(B, B); if C <> 0 then R(C - 1, C - 1); end;
    opGetElem, opIn, opInstanceof, opAdd, opSub, opMul, opDiv, opMod, opPow, opBitAnd, opBitOr, opBitXor, opShl,
    opShr, opUShr, opEq, opNe, opSEq, opSNe, opLt, opLe, opGt, opGe, opDelElem, opGetPriv, opPrivIn:
      begin R(B, B); R(C, C); WLast(A, A); end;
    opSetElem, opDefPropC, opDefFieldC, opSetPriv, opDefPrivField, opDefMethodC:
      begin R(A, A); R(B, B); R(C, C); end;
    opAddPriv:
      begin
        R(A, A); R(B, B);
        if (C and ADDPRIV_ACCESSOR) <> 0 then R(B + 1, B + 1);
        R(C and OPERAND_REG_MASK, C and OPERAND_REG_MASK);
      end;
    opDefGetterC, opDefSetterC: begin R(A, A); R(B, B); R(C and OPERAND_REG_MASK, C and OPERAND_REG_MASK); end;
    opJNLt, opJNLe, opJNGt, opJNGe, opJNSEq, opJSEq: begin R(A, A); R(B, B); end;
    opNewArr: begin R(C, C + B - 1); WLast(A, A); end;
    opIntrinsic: begin R(A, A + B - 1); WLast(A, A); end;
    opGetIter: begin R(B, B); WLast(A, A + 1); end;
    opGetAsyncIter: begin R(B, B); W(A, A + 1); end;
    opForIn: begin R(B, B); WLast(A, A + 1); WLast(C, C); end;
    opIterNext, opIterCallNext: begin R(B, B + 1); WLast(A, A); W(B, B); G.Cond := True; G.FK := A; end;
    opIterUnpack: begin R(A, A); W(A, A); W(B, B); G.Cond := True; G.FK := A; end;
    opAsyncIterReturn: begin R(B, B); W(A, A); G.Cond := True; end;
    opIterClose: begin R(A, A); W(A, A); G.Cond := True; end;
    opIterCloseThrow: begin R(A, A); R(B, B); W(A, A); G.Cond := True; end;
    opYield, opAwait: begin R(B, B); W(A, A); end;
    opYieldStar: begin R(B, B + 3); W(B, B + 3); W(A, A); G.Cond := True; end;
    opYieldStarAsync: begin R(B, B + 4); W(B, B + 4); W(A, A); G.Cond := True; end;
    opWithObj, opTemplateObj: begin R(A, A); W(A, A); G.Cond := True; end;
    opModGetC: begin R(B, B); R(C shr 12, C shr 12); W(A, A); W(C shr 12, C shr 12); G.Cond := True; end;
    opImport: begin R(B, B); if (C and $FFFF) <> $FFFF then R(C and $FFFF, C and $FFFF); WLast(A, A); end;
    opGetSuper: begin R(B, B); if CS < 0 then R(-1 - CS, -1 - CS); WLast(A, A); end;
    opSetSuper: begin R(A, A + 1); R(B, B); if CS < 0 then R(-1 - CS, -1 - CS); end;
    opGetSuperB, opSetSuperB:
      begin
        if Op = opSetSuperB then R(A, A);
        R(B, B + 1);
        if CS < 0 then begin R(-1 - CS, -1 - CS); W(-1 - CS, -1 - CS); end;
        if Op = opGetSuperB then W(A, A);
        G.Cond := True;
      end;
    opCall, opNew, opSuperCall:
      begin
        { the callee, this (a plain call's undefined, bit 40; new's and super()'s the VM's) and the arguments;
          super() reads its constructor from A + 1 when C is 1 }
        R(A, A);
        if ((Op = opCall) and ((C and 1) = 0)) or ((Op = opSuperCall) and (C = 1)) then R(A + 1, A + 1);
        R(A + 2, A + 1 + B);
        W(A, A + 1 + B);
        G.Kind := GCK_CALL; G.Stop := A; G.Cond := True;
      end;
    opCallV, opNewV, opSuperCallV, opSuperCallUp:
      begin
        { the callee, this and the arguments array in A + 2, unpacked into the registers from there; opSuperCallUp:
          its B arguments from A + 2, or that array when C has SUPER_UP_SPREAD, and its result in A + 2 and A }
        if (Op = opSuperCallUp) and ((C and SUPER_UP_SPREAD) = 0) then R(A, A + 1 + B) else R(A, A + 2);
        W(A, A + 2);
        G.Kind := GCK_CALL; G.Stop := A; G.Cond := True;
      end;
  else
    G.Kind := GCK_ALL;   { opGenStart, and the opcodes no compiler emits }
  end;
  if G.Stop > MaxRegs then G.Stop := MaxRegs;
end;

{ whether instruction I may go on to PC + 1 + its C (a jump or a branch), and whether it can go on to PC + 1 }
function GCJumps(Op: TOp): Boolean; inline;
begin
  Result := Op in [opJmp, opJT, opJF, opJNullish, opJNotNullish, opJUndef, opJNotUndef, opJNLt, opJNLe, opJNGt, opJNGe,
    opJNSEq, opJSEq, opJNotArrIdx, opIterNext, opIterUnpack, opAsyncIterReturn];
end;

function GCFallsThrough(Op: TOp): Boolean; inline;
begin
  Result := not (Op in [opJmp, opRet, opRetUndef, opThrow, opThrowConst]);
end;

{ the PCs of T's code each of its handlers covers (Cover[H * (CodeLen + 1) + PC], H its opTry's place among them
  in code order): what its opTry reaches before its own opEndTry, an inner try's opTry and opEndTry passed in
  pairs, and what an inner try's handler reaches, as it runs inside this one. A PC reached at two depths (code this
  does not follow): that handler covers every PC }
function GCTryCover(T: PFuncTemplate; const TryPC: array of Integer): TGCBoolArr;
var N, H, P, D, NW, Tg: Integer; I: QWord; Op: TOp; Depth, WPC, WD: array of Integer; Bad: Boolean;
  procedure Push(At, Dp: Integer);
  begin
    if (At < 0) or (At >= N) then begin Bad := True; Exit; end;
    if Depth[At] = Dp then Exit;
    if Depth[At] >= 0 then begin Bad := True; Exit; end;
    Depth[At] := Dp;
    WPC[NW] := At; WD[NW] := Dp; Inc(NW);
  end;
begin
  N := T^.CodeLen;
  SetLength(Result, Length(TryPC) * (N + 1));
  for P := 0 to High(Result) do Result[P] := False;
  SetLength(Depth, N);
  SetLength(WPC, N + 1);
  SetLength(WD, N + 1);
  for H := 0 to High(TryPC) do
  begin
    for P := 0 to N - 1 do Depth[P] := -1;
    NW := 0;
    Bad := False;
    Push(TryPC[H] + 1, 0);
    while (NW > 0) and not Bad do
    begin
      Dec(NW);
      P := WPC[NW]; D := WD[NW];
      I := T^.Code[P];
      Op := TOp(I and $FF);
      Tg := P + 1 + Integer(SarInt64(Int64(I), 40));
      case Op of
        opRet, opRetUndef, opThrow, opThrowConst: ;
        opJmp: Push(Tg, D);
        { an inner try's handler runs inside this one, at the depth of its opTry }
        opTry:
          begin
            Push(P + 1, D + 1);
            Push(Tg, D);
          end;
        opEndTry: if D > 0 then Push(P + 1, D - 1);
      else
        begin
          Push(P + 1, D);
          if GCJumps(Op) then Push(Tg, D);
        end;
      end;
    end;
    for P := 0 to N - 1 do
      Result[H * (N + 1) + P] := Bad or (Depth[P] >= 0);
  end;
end;

{ template T's liveness block (GCLIVE_NONE: every register kept) }
function GCLiveCompute(T: PFuncTemplate): Pointer;
var N, MR, Wd, PC, K, J, R, Tg: Integer; I: QWord; Op: TOp; G: TGCIns; Changed: Boolean; Work: Int64;
  Gen, Kill, Wr, LiveIn, Always, Cur, HCur, Last: array of QWord; All, Fall: array of Boolean;
  Jmp, FK: array of Integer;
  HT, HA, TryPC: array of Integer; Cov: TGCBoolArr; L: Pointer; Stops: PInteger; RowP: PQWord;
  procedure SetB(var Bits: array of QWord; Row, Lo, Hi: Integer);
  var X: Integer;
  begin
    if Lo < 0 then Lo := 0;
    if Hi >= MR then Hi := MR - 1;
    for X := Lo to Hi do Bits[Row * Wd + X shr 6] := Bits[Row * Wd + X shr 6] or (QWord(1) shl (X and 63));
  end;
  procedure OrRow(var Dst: array of QWord; const Src: array of QWord; Row: Integer);
  var X: Integer;
  begin
    if (Row < 0) or (Row > N) then begin for X := 0 to Wd - 1 do Dst[X] := not QWord(0); Exit; end;
    for X := 0 to Wd - 1 do Dst[X] := Dst[X] or Src[Row * Wd + X];
  end;
  { the handlers covering PC: what their targets read but their exception registers }
  procedure OrTryRows(P: Integer; var Dst: array of QWord);
  var Hh, X, Tg2, E: Integer; M: QWord;
  begin
    Inc(Work, Length(HT));
    for Hh := 0 to High(HT) do
      if Cov[Hh * (N + 1) + P] then
      begin
        Inc(Work, Wd);
        Tg2 := HT[Hh]; E := HA[Hh];
        if (Tg2 < 0) or (Tg2 > N) then begin for X := 0 to Wd - 1 do Dst[X] := not QWord(0); Continue; end;
        for X := 0 to Wd - 1 do
        begin
          M := LiveIn[Tg2 * Wd + X];
          if (E >= 0) and (E shr 6 = X) then M := M and not (QWord(1) shl (E and 63));
          Dst[X] := Dst[X] or M;
        end;
      end;
  end;
begin
  Result := GCLIVE_NONE;
  N := T^.CodeLen;
  MR := T^.MaxRegs;
  if (N <= 0) or (MR <= 0) then Exit;
  Wd := (MR + 63) shr 6;
  if Int64(N + 1) * Wd > GCLIVE_MAX_QWORDS then Exit;
  for PC := 0 to N - 1 do
    if TOp(T^.Code[PC] and $FF) = opEvalHint then Exit;   { a direct eval opens upvalues on any register }
  { the registers read wherever the frame is: this and the parameters, the arguments object's, rest's, home object's,
    new.target's and async promise's registers, those a closure captures or a global lexical or module binding is the
    cell of }
  SetLength(Always, Wd);
  for K := 0 to Wd - 1 do Always[K] := 0;
  SetB(Always, 0, 0, T^.NumParams);
  for K := 0 to 4 do
  begin
    case K of
      0: R := T^.ArgsReg;
      1: R := T^.RestReg;
      2: R := T^.HomeReg;
      3: R := T^.NewTargetReg;
    else R := T^.AsyncReg;
    end;
    if R >= 0 then SetB(Always, 0, R, R);
  end;
  for K := 0 to High(T^.Children) do
    if T^.Children[K] <> nil then
      for J := 0 to High(T^.Children[K]^.Upvals) do
        if T^.Children[K]^.Upvals[J].FromParentLocal then
          SetB(Always, 0, T^.Children[K]^.Upvals[J].Index, T^.Children[K]^.Upvals[J].Index);
  for PC := 0 to N - 1 do
  begin
    Op := TOp(T^.Code[PC] and $FF);
    if Op in [opMakeGLex, opMakeModCell] then
    begin
      R := (T^.Code[PC] shr 8) and $FFFF;
      SetB(Always, 0, R, R);
    end;
  end;
  { each instruction once: what it reads (Gen), writes (Wr), surely writes (Kill), where it goes on }
  SetLength(Gen, (N + 1) * Wd);
  SetLength(Kill, (N + 1) * Wd);
  SetLength(Wr, (N + 1) * Wd);
  SetLength(LiveIn, (N + 1) * Wd);
  for K := 0 to High(Gen) do begin Gen[K] := 0; Kill[K] := 0; Wr[K] := 0; LiveIn[K] := 0; end;
  SetLength(All, N + 1);
  SetLength(Fall, N + 1);
  SetLength(Jmp, N + 1);
  SetLength(FK, N + 1);
  HT := nil; HA := nil; TryPC := nil;
  for PC := 0 to N - 1 do
  begin
    I := T^.Code[PC];
    Op := TOp(I and $FF);
    GCInsRegs(I, MR, G);
    All[PC] := G.Kind = GCK_ALL;
    Fall[PC] := GCFallsThrough(Op);
    if GCJumps(Op) then Jmp[PC] := PC + 1 + Integer(SarInt64(Int64(I), 40)) else Jmp[PC] := Low(Integer);
    if Op in [opYieldStar, opYieldStarAsync] then Jmp[PC] := PC;
    if (G.FK >= 0) and (G.FK < MR) then FK[PC] := G.FK else FK[PC] := -1;
    for K := 0 to G.NR - 1 do SetB(Gen, PC, G.RLo[K], G.RHi[K]);
    for K := 0 to G.NW - 1 do
    begin
      SetB(Wr, PC, G.WLo[K], G.WHi[K]);
      if not G.Cond then SetB(Kill, PC, G.WLo[K], G.WHi[K]);
    end;
    if (Op = opTry) and not T^.NoHandlers then
    begin
      SetLength(HT, Length(HT) + 1); HT[High(HT)] := PC + 1 + Integer(SarInt64(Int64(I), 40));
      SetLength(HA, Length(HA) + 1); HA[High(HA)] := (I shr 8) and $FFFF;
      SetLength(TryPC, Length(TryPC) + 1); TryPC[High(TryPC)] := PC;
    end;
  end;
  { past the end: nothing more is read but what is always read }
  for K := 0 to Wd - 1 do LiveIn[N * Wd + K] := Always[K];
  if Int64(Length(TryPC)) * (N + 1) > GCLIVE_MAX_COVER then Exit;
  if Length(TryPC) > 0 then Cov := GCTryCover(T, TryPC) else Cov := nil;
  SetLength(Cur, Wd);
  SetLength(HCur, Wd);
  Work := 0;
  repeat
    Changed := False;
    for PC := N - 1 downto 0 do
    begin
      Inc(Work, 3 * Wd);
      if Work > GCLIVE_MAX_WORK then Exit;
      for K := 0 to Wd - 1 do begin Cur[K] := 0; HCur[K] := 0; end;
      if Fall[PC] then
      begin
        OrRow(Cur, LiveIn, PC + 1);
        { what it surely writes on the way on is not live before it on that way }
        if FK[PC] >= 0 then Cur[FK[PC] shr 6] := Cur[FK[PC] shr 6] and not (QWord(1) shl (FK[PC] and 63));
      end;
      Tg := Jmp[PC];
      if Tg <> Low(Integer) then OrRow(Cur, LiveIn, Tg);
      { a throw reaches a handler before the instruction's writes }
      if Length(HT) > 0 then OrTryRows(PC, HCur);
      for K := 0 to Wd - 1 do
      begin
        if All[PC] then Cur[K] := not QWord(0)
        else Cur[K] := (Cur[K] and not Kill[PC * Wd + K]) or Gen[PC * Wd + K] or HCur[K] or Always[K];
        if LiveIn[PC * Wd + K] <> Cur[K] then
        begin
          LiveIn[PC * Wd + K] := Cur[K];
          Changed := True;
        end;
      end;
    end;
  until not Changed;
  { the rows: row P (a frame's PC P) is what instruction P - 1 may read while it runs, with what is read from P on }
  SetLength(Last, Wd);
  L := AllocMem(8 + (((N + 1) * 4 + 7) and not 7) + (N + 1) * Wd * 8);
  PInteger(L)[0] := Wd;
  PInteger(L)[1] := N;
  Stops := GCLiveStops(L);
  RowP := GCLiveRows(L, N);
  for PC := 0 to N do
  begin
    for K := 0 to Wd - 1 do Cur[K] := LiveIn[PC * Wd + K];
    Stops[PC] := MR;
    if PC > 0 then
    begin
      J := PC - 1;
      GCInsRegs(T^.Code[J], MR, G);
      if G.Kind = GCK_ALL then
        for K := 0 to Wd - 1 do Cur[K] := not QWord(0)
      else
      begin
        { its last writes. With them left out, the row is wrong for a frame whose PC is P before instruction P stores
          its own, once instruction P - 1 has finished or a jump has reached P: nothing the frame goes on from may
          allocate a cell then. That holds where a frame is entered with its PC on the next instruction: compiled code
          or a region entered or left (compiling allocates none), a deoptimization (its objects take NewObjectNoGC), a
          compiled generator's step that bails. Two states allocate. A generator resumed at a yield*: that row keeps
          every write. A back edge to P that a spent limit stops (LBackEdge): it throws, so only the handlers that
          cover P read the frame, and the row has what they read (not always that of P - 1's handlers: P - 1 can be
          code nothing reaches) }
        for K := 0 to Wd - 1 do Last[K] := 0;
        if (PC = N) or not (TOp(T^.Code[PC] and $FF) in [opYieldStar, opYieldStarAsync]) then
        begin
          for K := 0 to G.NL - 1 do SetB(Last, 0, G.LLo[K], G.LHi[K]);
        end;
        { what it reads and writes, and what is read after it: where it goes on (a last write's old value too, on the
          way of a jump: a done iterator's step writes no value), and its handlers }
        if Fall[J] then OrRow(Cur, LiveIn, J + 1);
        for K := 0 to Wd - 1 do
          Cur[K] := ((Cur[K] or Wr[J * Wd + K]) and not Last[K]) or Gen[J * Wd + K] or Always[K];
        if Jmp[J] <> Low(Integer) then OrRow(Cur, LiveIn, Jmp[J]);
        if Length(HT) > 0 then OrTryRows(J, Cur);
        if (Length(HT) > 0) and (PC < N) then OrTryRows(PC, Cur);
        if G.Kind = GCK_CALL then Stops[PC] := G.Stop;
      end;
    end;
    for K := 0 to Wd - 1 do RowP[PC * Wd + K] := Cur[K];
  end;
  Result := L;
end;

{ template T's liveness block, made when it is first asked for; nil when there is no memory for it, so that a collection
  goes on }
function GCLiveOf(T: PFuncTemplate): Pointer; noinline;
begin
  Result := T^.GCLive;
  if Result <> nil then Exit;
  try
    Result := GCLiveCompute(T);
  except
    on EOutOfMemory do Exit(nil);
  end;
  T^.GCLive := Result;
end;

var
  GCLiveOn: Integer = -1;   { GOCCIA_GC_LIVENESS=0 turns the clearing off (a measurement aid) }

{ frame Fr's registers its PC's row does not name, undefined; Result: whether one held a pointer. A frame of the
  optimizing tier's inlined callee (Inl), or with no row for its PC, keeps them all. Only below its PC's Stop (A,
  while an instruction calls): the registers from there are the call's, and so are the caller's past the callee's
  last register, where a native puts the arguments of a call it makes once the callee lowered the stack top to its
  own end (Construct's, for the callee's super()). VS: the stack; Top: the next frame's base, or the stack top;
  Refused, set: there was no memory to work the rows out, so it keeps them all this time }
function GCClearFrame(Fr: PFrame; VS: PValue; Top: Integer; var Refused: Boolean): Boolean;
var R, P, N: Integer; T: PFuncTemplate; L: Pointer; Row: PQWord;
begin
  Result := False;
  T := Fr^.Tpl;
  if (T = nil) or (Fr^.Inl <> nil) or (T^.Lazy <> nil) then Exit;
  P := Fr^.PC;
  if (P < 0) or (P > T^.CodeLen) then Exit;
  L := T^.GCLive;
  if L = nil then L := GCLiveOf(T);
  if L = nil then
  begin
    Refused := True;
    Exit;
  end;
  if L = GCLIVE_NONE then Exit;
  N := GCLiveStops(L)[P];
  if Top - Fr^.Base < N then N := Top - Fr^.Base;
  VS := @VS[Fr^.Base];
  Row := GCLiveRows(L, PInteger(L)[1]) + P * GCLiveW(L);
  for R := 0 to N - 1 do
    if ((Row[R shr 6] shr (R and 63)) and 1) = 0 then
      if IsPtr(VS[R]) then
      begin
        VS[R] := VUndefined;
        Result := True;
      end;
end;

{ before a collection scans the stack: each frame's registers no instruction reads again, undefined. From the top
  down to the first frame an earlier collection marked (FRAME_CLEARED), that one included: it has not been popped
  since, as the push of another frame in its place would have written Argc without the mark, so the frames below it
  have not run and hold what that collection left them. A stack 100,000 deep is then walked once, not at every
  collection. Heap verification walks them all, and stops when a frame below the mark has a register to clear. A frame
  that kept its registers for lack of memory has no mark, nor has one above it: the next collection comes down to it }
procedure GCClearDead;
var F, Top, Unmarked: Integer; Fr: PFrame; VS: PValue; Marked, Below, Refused: Boolean;
begin
  if GCLiveOn < 0 then
  begin
    if GetEnvironmentVariable('GOCCIA_GC_LIVENESS') = '0' then GCLiveOn := 0 else GCLiveOn := 1;
  end;
  if GCLiveOn = 0 then Exit;
  VS := @VStack[0];
  Top := StackTop;
  Below := False;
  Unmarked := FrameTop;
  for F := FrameTop - 1 downto 0 do
  begin
    Fr := FrameAt(F);
    Marked := Fr^.Argc and FRAME_CLEARED <> 0;
    Fr^.Argc := Fr^.Argc or FRAME_CLEARED;
    Refused := False;
    if GCClearFrame(Fr, VS, Top, Refused) and Below then
    begin
      {$PUSH}{$I-}   { the finding is written with I/O checks off: a failed write cannot raise }
      BeginEngineCheckReport;
      WriteLn(ErrOutput, 'frame ', F, ' of ', FrameTop, ' ran since the collection that marked a frame above it: ',
        UTF8Encode(StrToUnicode(Fr^.Tpl^.Name)), ' pc ', Fr^.PC, ' minor ', GCMinorCount, ' major ', GCMajorCount);
      StopOnEngineCheck('cleared frame');
      {$POP}
    end;
    if Refused then Unmarked := F;
    if Marked then
    begin
      if not GCVerify then Break;
      Below := True;
    end;
    Top := Min(StackTop, Fr^.Base);
  end;
  for F := Unmarked to FrameTop - 1 do
  begin
    Fr := FrameAt(F);
    Fr^.Argc := Fr^.Argc and not FRAME_CLEARED;
  end;
end;

{ whether a collection keeps register R of a frame of T whose PC is P: compiled code that reads a register where its
  instruction does not (the optimizing tier's element receiver taken from the register it was moved from) asks first }
function GCKeepsReg(T: PFuncTemplate; P, R: Integer): Boolean;
var L: Pointer; Row: PQWord;
begin
  if GCLiveOn < 0 then
  begin
    if GetEnvironmentVariable('GOCCIA_GC_LIVENESS') = '0' then GCLiveOn := 0 else GCLiveOn := 1;
  end;
  if (GCLiveOn = 0) or (T^.Lazy <> nil) or (P < 0) or (P > T^.CodeLen) or (R < 0) then Exit(True);
  L := T^.GCLive;
  if L = nil then L := GCLiveOf(T);
  { not known: a later collection may have the memory to see that it does not }
  if L = nil then Exit(False);
  if (L = GCLIVE_NONE) or (R >= GCLiveStops(L)[P]) then Exit(True);
  Row := GCLiveRows(L, PInteger(L)[1]) + P * GCLiveW(L);
  Result := ((Row[R shr 6] shr (R and 63)) and 1) <> 0;
end;
