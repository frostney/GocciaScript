{ FastLoop (Goccia.VM), whose comment there says what it does and what it leaves to Execute. With
  GOCCIA_FASTLOOP_COUNTS defined this is FastLoopCounted: the same code for a run whose instructions are counted,
  which charges each instruction to InstrLeft before it runs, as Execute does. At one InstrLeft does not cover it
  stops and leaves the charge to Execute, whose ChargeInstruction looks at the deadline, takes the counter's next
  units or ends the run at that instruction. One text for both, so the two cannot differ in what they run }
{$IFDEF GOCCIA_FASTLOOP_COUNTS}
function FastLoopCounted(Code: PQWord; PC: Integer; R, K: PValue; ICs: PPropIC; Fr: PFrame; StopFrame: Integer): Integer;
{$ELSE}
function FastLoop(Code: PQWord; PC: Integer; R, K: PValue; ICs: PPropIC; Fr: PFrame; StopFrame: Integer): Integer;
{$ENDIF}
label LBail, LGetProp, LSetPropSlow{$IFDEF GOCCIA_FASTLOOP_COUNTS}, LSpent{$ENDIF};
var
  T: PFuncTemplate;
  Base, Argc, J: Integer;
  Changed: Boolean;
  VS: PValue;
  NS, NL: PByte;   { the nursery, which no collection moves while FastLoop runs }
  A: NativeInt;   { pointer-sized: R[A] needs no sign extension }
  CI, NP: Integer;
  VA, VB, V: TValue;
  Sum: Int64;
  O, O2: PObj;
  Ent: PICEntry;
  TA: PTypeofAtoms;
  E: PValueArray;
  IC: PPropIC;
  U: PUpval;
  P: PByte;
  Bool: Boolean;
  EnterJit: Boolean;
  IP: PQWord;   { the next instruction: a pointer, not Code[PC], saves FastLoop's spilled Code load per step }
begin
  {$IFDEF GOCCIA_JIT}
  { a compiled template's code first (it stops at an instruction it does not take). A template not tried yet counts
    each entry (XJitRun's JitCount), but one call's at most a quarter of JitHot: a few calls never make it hot, so a
    long body run once or twice (a large literal, a set-up function), entered again further on after each
    instruction FastLoop leaves to Execute, is not compiled for the rest of its calls. A later call of the template
    in the frame's slot, or a loop, enters at or before the last entry's PC: a count of its own }
  if (JitEnabled = 1) and not JitBlocked and (Fr^.Tpl^.JitState <> 2) then
  begin
    if Fr^.Tpl^.JitState = 0 then
    begin
      if (PC <= Fr^.JitEntryPC) or (Fr^.JitEntryTpl <> Fr^.Tpl) then Fr^.JitEntries := 0;
      { (a call's first entry always counts: JitHot 1 compiles at the first) }
      EnterJit := (Fr^.JitEntries = 0) or (Fr^.JitEntries < JitHot div 4);
      if EnterJit and (Fr^.JitEntries < High(Word)) then Inc(Fr^.JitEntries);
      Fr^.JitEntryPC := PC;
      Fr^.JitEntryTpl := Fr^.Tpl;
    end
    else EnterJit := True;
  end
  else EnterJit := False;
  if EnterJit then
  begin
    PC := XJitRun(Fr, PC);
    if PC < 0 then begin InjectThrow := True; Exit(-1); end;   { a throw out of a call the code made }
  end;
  {$ENDIF}
  IP := @Code[PC];
  VS := VStack;
  NS := NurseryStart;
  NL := NurseryLimit;
  Changed := False;
  while True do
  begin
    { the operands are read from the instruction in memory (A its bytes 1-2, B 3-4, C the 24 bits above): no
      register holds the instruction word }
    A := PWord(PByte(IP) + 1)^;
    Inc(IP);
    {$IFDEF GOCCIA_FASTLOOP_COUNTS}
    { ChargeInstruction's fast path. The counter stays in memory: a native or a getter called from here charges it }
    if InstrLeft <= 0 then goto LSpent;
    Dec(InstrLeft);
    {$ENDIF}
    case TOp(PByte(IP)[-8]) of
      opNop: ;
      opMov: R[A] := R[PWord(PByte(IP) - 5)^];
      opLoadK: R[A] := K[(PCardinal(PByte(IP) - 4)^ shr 8)];
      opLoadI: R[A] := MkInt(SarLongint(PLongInt(PByte(IP) - 4)^, 8));
      opLoadUndef: R[A] := VUndefined;
      opLoadNull: R[A] := VNull;
      opLoadTrue: R[A] := VTrue;
      opLoadFalse: R[A] := VFalse;
      opLoadHole: R[A] := VHole;
      opArgCount: R[A] := MkInt(Fr^.Argc and FRAME_ARGC);
      opGetUpv:
        begin
          { the index: InsUpv's 32 bits of the instruction before IP }
          U := PUpval(PtrOf(PValueArray(PtrOf(ObjOf(Fr^.Closure)^.Aux2))^.Data[PCardinal(PByte(IP) - 5)^]));
          if U^.StackIndex >= 0 then R[A] := VS[U^.StackIndex] else R[A] := U^.Value;
        end;
      { an import binding: its exporter's cell in this module's cell table R[B], entry C (Execute's opModGet);
        an entry with no cell yet or a cell holding the hole (its TDZ) is Execute's ReferenceError, and a bytecode
        file's code is Execute's, which checks the table operand }
      opModGet:
        begin
          if Fr^.Tpl^.Loaded then goto LBail;
          V := ModCellsOf(ObjOf(R[PWord(PByte(IP) - 5)^]))^.Data[PCardinal(PByte(IP) - 4)^ shr 8];
          if (V shr 48) <> TAG_PTR_HI then goto LBail;
          U := PUpval(PtrUInt(V and PTR_MASK));
          if U^.StackIndex >= 0 then V := VS[U^.StackIndex] else V := U^.Value;
          if V = VHole then goto LBail;
          R[A] := V;
        end;
      { an import read through its cache register (Execute's opModGetC, opModGetUC): a cache that holds a value
        is the read; one that holds the hole, which Execute fills or keeps, and a bytecode file's code are Execute's }
      opModGetC:
        begin
          if Fr^.Tpl^.Loaded then goto LBail;
          V := R[PCardinal(PByte(IP) - 4)^ shr 20];
          if V = VHole then goto LBail;
          R[A] := V;
        end;
      opModGetUC:
        begin
          if Fr^.Tpl^.Loaded then goto LBail;
          U := PUpval(PtrOf(PValueArray(PtrOf(ObjOf(Fr^.Closure)^.Aux2))^.Data[PWord(PByte(IP) - 5)^]));
          if U^.StackIndex >= 0 then V := VS[U^.StackIndex] else V := U^.Value;
          if V = VHole then goto LBail;
          R[A] := V;
        end;
      { opModGet of the table upvalue B (Execute's opModGetU) }
      opModGetU:
        begin
          if Fr^.Tpl^.Loaded then goto LBail;
          U := PUpval(PtrOf(PValueArray(PtrOf(ObjOf(Fr^.Closure)^.Aux2))^.Data[PWord(PByte(IP) - 5)^]));
          if U^.StackIndex >= 0 then V := VS[U^.StackIndex] else V := U^.Value;
          V := ModCellsOf(ObjOf(V))^.Data[PCardinal(PByte(IP) - 4)^ shr 8];
          if (V shr 48) <> TAG_PTR_HI then goto LBail;
          U := PUpval(PtrUInt(V and PTR_MASK));
          if U^.StackIndex >= 0 then V := VS[U^.StackIndex] else V := U^.Value;
          if V = VHole then goto LBail;
          R[A] := V;
        end;
      opSetUpv:
        begin
          U := PUpval(PtrOf(PValueArray(PtrOf(ObjOf(Fr^.Closure)^.Aux2))^.Data[PCardinal(PByte(IP) - 5)^]));
          if U^.StackIndex >= 0 then VS[U^.StackIndex] := R[A]
          else
          begin
            V := R[A];
            { a store the write barrier has to remember: an old container gets a nursery pointer }
            if ((U^.Hdr.Flags and (cfOld or cfRemembered)) = cfOld) and ((V shr 48) = TAG_PTR_HI) and
               (PByte(PtrUInt(V and PTR_MASK)) >= NS) and (PByte(PtrUInt(V and PTR_MASK)) < NL) then Remember(@U^.Hdr);
            U^.Value := V;
          end;
        end;
      opGetMethod:
        begin
          { this := the receiver, then the method as opGetProp reads it (from the receiver's register) }
          R[A + 1] := R[PWord(PByte(IP) - 5)^];
          goto LGetProp;
        end;
      opGetProp, opGetLength:
        begin
LGetProp:
          VB := R[PWord(PByte(IP) - 5)^];
          if (VB shr 48) <> TAG_PTR_HI then begin {$IFDEF GOCCIA_BAILSTATS}Inc(BailCounts[250]);{$ENDIF} goto LBail; end;
          O := PObj(PtrUInt(VB and PTR_MASK));
          if O^.Hdr.Kind = ckObject then
          begin
            if ICGetHit(O, @ICs[(PCardinal(PByte(IP) - 4)^ shr 8)], @R[A]) then Continue;
            IC := @ICs[(PCardinal(PByte(IP) - 4)^ shr 8)];
            { ICGet: the entry for the receiver's shape, then its holder through the prototypes }
            Ent := nil;
            if (IC^.Poly0.Shape = O^.Shape) and (IC^.Poly0.Kind = O^.OKind) then Ent := @IC^.Poly0
            else
              for J := 1 to IC^.PolyCount - 1 do
                if (IC^.More^[J].Shape = O^.Shape) and (IC^.More^[J].Kind = O^.OKind) then
                begin
                  Ent := @IC^.More^[J];
                  Break;
                end;
            if Ent <> nil then
            begin
              O2 := O;
              for J := 0 to Ent^.Depth - 1 do
              begin
                if ((Ent^.VerMask shr J) and 1 <> 0) and (O2^.Shape^.Version <> Ent^.Vers[J]) then
                begin
                  {$IFDEF GOCCIA_BAILSTATS}Inc(BailCounts[251]);{$ENDIF}
                  goto LBail;
                end;
                O2 := ObjOf(O2^.Shape^.Proto);
                if O2^.Shape <> Ent^.Holder[J] then
                begin
                  {$IFDEF GOCCIA_BAILSTATS}Inc(BailCounts[252]);{$ENDIF}
                  goto LBail;
                end;
              end;
              if Ent^.Acc = 0 then
              begin
                R[A] := GetSlot(O2, Ent^.Slot);
                Continue;
              end;
              { an accessor: a bytecode getter runs in a frame of its own whose result lands in R[A] (opRet's RetIdx),
                this the receiver; anything else is Execute's }
              V := PAccessor(PtrOf(GetSlot(O2, Ent^.Slot)))^.Getter;
              if V = VUndefined then begin R[A] := VUndefined; Continue; end;
              if not IsObject(V) or MultiRealmAny then goto LBail;
              O2 := ObjOf(V);
              if (O2^.OKind = okNative) and not StackOver(StackTop + 2) then
              begin
                { a built-in getter (byteLength, size): called here, its throw Execute's with the PC past this }
                Fr^.PC := Integer((PtrUInt(IP) - PtrUInt(Code)) shr 3);
                if not XFastNativeGetter(O2, VB, @R[A], IC^.Key) then
                begin
                  InjectThrow := True;
                  Exit(-1);
                end;
                Continue;
              end;
              if (O2^.OKind <> okFunction) or ((O2^.OFlags and 1) <> 0) then goto LBail;
              T := PFuncTemplate(O2^.Native);
              if T^.IsAsync or T^.IsGenerator or (T^.RestReg >= 0) or (T^.ArgsReg >= 0) or (T^.Lazy <> nil) then
                goto LBail;
              Base := StackTop;
              if StackOver(Base + T^.MaxRegs) or FramesFull then goto LBail;
              Fr^.PC := Integer((PtrUInt(IP) - PtrUInt(Code)) shr 3);
              VS[Base] := VB;
              if T^.MaxRegs > 1 then FillUndef(@VS[Base + 1], T^.MaxRegs - 1);
              J := Fr^.Base + A;
              EnsureFrameSlot;
              Fr := FrameAt(FrameTop);
              Fr^.Closure := V;
              Fr^.NewTarget := VUndefined;
              Fr^.Tpl := T;
              Fr^.Base := Base;
              Fr^.PC := T^.EntryPC;
              Fr^.RetIdx := J;
              Fr^.Argc := 0;
              Fr^.Kind := 0;
              Inc(FrameTop);
              if StackTop < Base + T^.MaxRegs then StackTop := Base + T^.MaxRegs;   { (never below the caller's registers: a collection scans them) }
              R := @VS[Base];
              Code := @T^.Code[0];
              IP := @Code[T^.EntryPC];
              K := T^.KBase;
              ICs := T^.ICBase;
              Changed := True;
              Continue;
            end;
            if (TOp(PByte(IP)[-8]) = opGetLength) and (O^.OKind = okArray) and ((O^.OFlags and ofBigLen) = 0) then
            begin
              R[A] := MkInt(O^.Elements^.Len);
              Continue;
            end;
            { the intrinsic length getter of a typed array without own properties over an ordinary buffer }
            if (TOp(PByte(IP)[-8]) = opGetLength) and (O^.OKind = okTypedArray) and (O^.Shape^.Count = 0) and
               ((ObjOf(O^.Aux1)^.OFlags and (bfShared or bfResizable or bfDetached)) = 0) and TAProtoPristine(O) then
            begin
              R[A] := MkInt(Int32(UInt32(O^.Aux2)));
              Continue;
            end;
            {$IFDEF GOCCIA_BAILSTATS}if IC^.PolyCount = 0 then Inc(BailCounts[248]) else if IC^.PolyCount < 4 then Inc(BailCounts[249]) else Inc(BailCounts[253]);{$ENDIF}
            Fr^.PC := Integer((PtrUInt(IP) - PtrUInt(Code)) shr 3);
            if not XFastGetPropMiss(IC, O, VB, @R[A]) then
            begin
              InjectThrow := True;
              Exit(-1);
            end;
            Continue;
          end;
          if O^.Hdr.Kind = ckString then
          begin
            if TOp(PByte(IP)[-8]) = opGetLength then
            begin
              R[A] := MkInt(PStr(O)^.Len);
              Continue;
            end;
            { ICFillString's cache of String.prototype's property }
            O2 := ObjOf(StringProto);
            IC := @ICs[(PCardinal(PByte(IP) - 4)^ shr 8)];
            if O2^.Shape = IC^.Shape then
            begin
              R[A] := GetSlot(O2, IC^.Slot);
              Continue;
            end;
          end;
          goto LBail;
        end;
      opClosure:
        begin
          Fr^.PC := Integer((PtrUInt(IP) - PtrUInt(Code)) shr 3);
          XFastClosure(Fr, R, A, PCardinal(PByte(IP) - 4)^ shr 8);
        end;
      opDefProp:
        begin
          { a bytecode file's code: Execute checks the receiver }
          if Fr^.Tpl^.Loaded then goto LBail;
          Fr^.PC := Integer((PtrUInt(IP) - PtrUInt(Code)) shr 3);
          XFastDefProp(R[A], PStr(PtrOf(K[PCardinal(PByte(IP) - 4)^ shr 8])), R[PWord(PByte(IP) - 5)^]);
        end;
      opNewObj:
        begin
          { an object literal's object, as Execute (a collection here is safe: no local holds a cell across
            instructions, and the PC stored first tells the collection which registers the frame still reads) }
          Fr^.PC := Integer((PtrUInt(IP) - PtrUInt(Code)) shr 3);
          XFastNewObj(R, A, PCardinal(PByte(IP) - 4)^ shr 8);
        end;
      opSetProp:
        begin
          { a cached own data store or add transition into an inline slot; anything else XSetPropSlow's }
          VA := R[A];
          IC := @ICs[(PCardinal(PByte(IP) - 4)^ shr 8)];
          if not IsObject(VA) then goto LSetPropSlow;
          O := ObjOf(VA);
          if O^.Shape <> IC^.Shape then goto LSetPropSlow;
          V := R[PWord(PByte(IP) - 5)^];
          if (V < DOUBLE_LIMIT) and (IC^.DblNoted = 0) then JitNoteDblStore(IC);
          if IC^.Slot >= O^.InlineCap then
          begin
            { a property in the overflow slots: an existing one, or an add into their spare capacity (growing them
              allocates: XSetPropSlow's) }
            E := O^.Overflow;
            if IC^.NewShape <> nil then
            begin
              if (E = nil) or (IC^.Slot - O^.InlineCap >= Integer(E^.Cap)) or ((O^.OFlags and 8) <> 0) or
                 (O^.OKind <> okPlain) then goto LSetPropSlow;
              if Integer(E^.Len) <= IC^.Slot - O^.InlineCap then E^.Len := IC^.Slot - O^.InlineCap + 1;
              O^.Shape := IC^.NewShape;
            end;
            if ((E^.Hdr.Flags and (cfOld or cfRemembered)) = cfOld) and ((V shr 48) = TAG_PTR_HI) and
               (PByte(PtrUInt(V and PTR_MASK)) >= NS) and (PByte(PtrUInt(V and PTR_MASK)) < NL) then Remember(@E^.Hdr);
            E^.Data[IC^.Slot - O^.InlineCap] := V;
            Continue;
          end;
          if IC^.NewShape <> nil then
          begin
            { an add transition: an object that is not extensible, or of a kind other than okPlain, may have the
              cached shape (XSetPropSlow's) }
            if ((O^.OFlags and 8) <> 0) or (O^.OKind <> okPlain) then goto LSetPropSlow;
            O^.Shape := IC^.NewShape;
          end;
          if ((O^.Hdr.Flags and (cfOld or cfRemembered)) = cfOld) and ((V shr 48) = TAG_PTR_HI) and
             (PByte(PtrUInt(V and PTR_MASK)) >= NS) and (PByte(PtrUInt(V and PTR_MASK)) < NL) then Remember(@O^.Hdr);
          O^.Slots[IC^.Slot] := V;
          Continue;
LSetPropSlow:
          Fr^.PC := Integer((PtrUInt(IP) - PtrUInt(Code)) shr 3);
          if not XSetPropSlow(IC, @R[A], R[PWord(PByte(IP) - 5)^], Fr^.Tpl^.IsStrict) then
          begin
            InjectThrow := True;
            Exit(-1);
          end;
        end;
      opDefField, opDefEnumMember:
        begin
          { a class field's or an enum member's cached add transition (an extensible okPlain object with the cached
            shape: Execute's case says why only that kind); a bytecode file's receiver may be no object (Execute's
            TypeError), and its enum member's define is Execute's too, which leaves the cache alone }
          if Fr^.Tpl^.Loaded and (not IsObject(R[A]) or (TOp(PByte(IP)[-8]) = opDefEnumMember)) then goto LBail;
          O := ObjOf(R[A]);
          IC := @ICs[(PCardinal(PByte(IP) - 4)^ shr 8)];
          if (O^.Shape <> IC^.Shape) or (O^.OKind <> okPlain) or (IC^.NewShape = nil) or
             (IC^.Slot >= O^.InlineCap) or ((O^.OFlags and 8) <> 0) then goto LBail;
          { an enum that is already some object's prototype (Hdr.Extra) gains a read-only property: Execute's, whose
            define tells the caches that hold an add transition below it (Goccia.Core AddProperty's ProtoChanged) }
          if (O^.Hdr.Extra <> 0) and (TOp(PByte(IP)[-8]) = opDefEnumMember) then goto LBail;
          V := R[PWord(PByte(IP) - 5)^];
          if ((O^.Hdr.Flags and (cfOld or cfRemembered)) = cfOld) and ((V shr 48) = TAG_PTR_HI) and
             (PByte(PtrUInt(V and PTR_MASK)) >= NS) and (PByte(PtrUInt(V and PTR_MASK)) < NL) then Remember(@O^.Hdr);
          O^.Shape := IC^.NewShape;
          O^.Slots[IC^.Slot] := V;
        end;
      opDefFieldC:
        begin
          { CreateDataPropertyOrThrow(R[A], R[C], R[B]): an index stored into the elements in place (DefineElemFast's
            cases), anything else through XDefFieldC; a receiver that is no object is Execute's (a bytecode file's
            TypeError) }
          VA := R[A];
          if not IsObject(VA) then goto LBail;
          VB := R[(PCardinal(PByte(IP) - 4)^ shr 8)];
          if IsInt(VB) then
          begin
            O := ObjOf(VA);
            E := O^.Elements;
            CI := IntOf(VB);
            if (E <> nil) and (CI >= 0) and ((O^.OFlags and 64) = 0) and (O^.OKind in [okPlain, okArray]) and
               (((CI < Integer(E^.Len)) and
                 ((E^.Data[CI] <> VHole) or (((O^.OFlags and 8) = 0) and not O^.Shape^.HasIndexKeys))) or
                ((CI = Integer(E^.Len)) and (CI < Integer(E^.Cap)) and (O^.OKind = okArray) and
                 ((O^.OFlags and (8 or ofBigLen)) = 0) and not O^.Shape^.HasIndexKeys)) then
            begin
              V := R[PWord(PByte(IP) - 5)^];
              if ((E^.Hdr.Flags and (cfOld or cfRemembered)) = cfOld) and ((V shr 48) = TAG_PTR_HI) and
                 (PByte(PtrUInt(V and PTR_MASK)) >= NS) and (PByte(PtrUInt(V and PTR_MASK)) < NL) then Remember(@E^.Hdr);
              E^.Data[CI] := V;
              if CI = Integer(E^.Len) then E^.Len := CI + 1;
              Continue;
            end;
          end;
          Fr^.PC := Integer((PtrUInt(IP) - PtrUInt(Code)) shr 3);
          if not XDefFieldC(Fr^.Base, A, PWord(PByte(IP) - 5)^, PCardinal(PByte(IP) - 4)^ shr 8) then
          begin
            InjectThrow := True;
            Exit(-1);
          end;
        end;
      opGetElem:
        begin
          VA := R[PWord(PByte(IP) - 5)^];
          VB := R[(PCardinal(PByte(IP) - 4)^ shr 8)];
          if not (IsInt(VB) and IsObject(VA)) then
          begin
            { a string key, a primitive base: GetElemV, as Execute (a nullish base's error is Execute's) }
            if (VA = VUndefined) or (VA = VNull) then goto LBail;
            Fr^.PC := Integer((PtrUInt(IP) - PtrUInt(Code)) shr 3);
            if not XFastGetElem(VA, VB, @R[A]) then
            begin
              InjectThrow := True;
              Exit(-1);
            end;
            Continue;
          end;
          O := ObjOf(VA);
          E := O^.Elements;
          CI := IntOf(VB);
          if (E <> nil) and (CI >= 0) and (CI < Integer(E^.Len)) and (E^.Data[CI] <> VHole) then
          begin
            R[A] := E^.Data[CI];
            Continue;
          end;
          { a hole or an index past the end of a plain object or array: undefined when no prototype has indexed
            properties }
          if (CI >= 0) and (O^.OKind in [okPlain, okArray]) and not O^.Shape^.HasIndexKeys and ElemMissUndefined(O, CI) then
          begin
            R[A] := VUndefined;
            Continue;
          end;
          { a typed array over an ordinary buffer (the length is the view's), of a kind read without a call }
          if (O^.OKind <> okTypedArray) or (CI < 0) or
             ((ObjOf(O^.Aux1)^.OFlags and bfNoCellRead) <> 0) or
             (CI >= Int32(UInt32(O^.Aux2))) then goto LBail;
          P := @PBytes(PtrOf(ObjOf(O^.Aux1)^.Aux1))^.Data[0] + O^.Pad;
          case O^.OFlags shr 4 of
            taInt8: R[A] := MkInt(PShortInt(P)[CI]);
            taUint8, taUint8C: R[A] := MkInt(P[CI]);
            taInt16: R[A] := MkInt(PSmallInt(P)[CI]);
            taUint16: R[A] := MkInt(PWord(P)[CI]);
            taInt32: R[A] := MkInt(PLongInt(P)[CI]);
            taUint32: R[A] := MkNumber(PLongWord(P)[CI]);
            taFloat32: R[A] := MkNumber(PSingle(P)[CI]);
            taFloat64: R[A] := MkNumber(PDouble(P)[CI]);
          else goto LBail;
          end;
        end;
      opSetElem:
        begin
          VA := R[A];
          VB := R[PWord(PByte(IP) - 5)^];
          V := R[(PCardinal(PByte(IP) - 4)^ shr 8)];
          if not (IsInt(VB) and IsObject(VA)) then goto LBail;
          O := ObjOf(VA);
          E := O^.Elements;
          CI := IntOf(VB);
          if (E <> nil) and (CI >= 0) and ((O^.OFlags and 64) = 0) and
             (((CI < Integer(E^.Len)) and (E^.Data[CI] <> VHole)) or
              ((CI = Integer(E^.Len)) and (CI < Integer(E^.Cap)) and (O^.OKind = okArray) and AppendProtosPlain(O))) then
          begin
            { a store the write barrier has to remember: an old container gets a nursery pointer }
            if ((E^.Hdr.Flags and (cfOld or cfRemembered)) = cfOld) and ((V shr 48) = TAG_PTR_HI) and
               (PByte(PtrUInt(V and PTR_MASK)) >= NS) and (PByte(PtrUInt(V and PTR_MASK)) < NL) then Remember(@E^.Hdr);
            E^.Data[CI] := V;
            if CI = Integer(E^.Len) then E^.Len := CI + 1;
            Continue;
          end;
          { a store into a hole of an extensible plain object or array: an add, unless a prototype has something
            at the index (a setter, a read-only element) }
          if (E <> nil) and (CI >= 0) and (CI < Integer(E^.Len)) and (E^.Data[CI] = VHole) and
             (O^.OKind in [okPlain, okArray]) and ((O^.OFlags and (8 or 64)) = 0) and not O^.Shape^.HasIndexKeys and
             ElemMissUndefined(O, CI) then
          begin
            if ((E^.Hdr.Flags and (cfOld or cfRemembered)) = cfOld) and ((V shr 48) = TAG_PTR_HI) and
               (PByte(PtrUInt(V and PTR_MASK)) >= NS) and (PByte(PtrUInt(V and PTR_MASK)) < NL) then Remember(@E^.Hdr);
            E^.Data[CI] := V;
            Continue;
          end;
          if (O^.OKind <> okTypedArray) or (CI < 0) or
             ((ObjOf(O^.Aux1)^.OFlags and bfNoCellWrite) <> 0) or
             (CI >= Int32(UInt32(O^.Aux2))) then goto LBail;
          P := @PBytes(PtrOf(ObjOf(O^.Aux1)^.Aux1))^.Data[0] + O^.Pad;
          if IsInt(V) then
            case O^.OFlags shr 4 of
              taInt8, taUint8: P[CI] := Byte(IntOf(V));
              taInt16, taUint16: PWord(P)[CI] := Word(IntOf(V));
              taInt32, taUint32: PLongWord(P)[CI] := LongWord(IntOf(V));
              taFloat32: PSingle(P)[CI] := IntOf(V);
              taFloat64: PDouble(P)[CI] := IntOf(V);
            else goto LBail;
            end
          else if IsDouble(V) then
            case O^.OFlags shr 4 of
              taFloat32: PSingle(P)[CI] := DoubleOf(V);
              taFloat64: PDouble(P)[CI] := DoubleOf(V);
            else goto LBail;
            end
          else goto LBail;
        end;
      opAdd:
        begin
          VA := R[PWord(PByte(IP) - 5)^];
          VB := R[(PCardinal(PByte(IP) - 4)^ shr 8)];
          if ((VA shr 48) = TAG_INT_HI) and ((VB shr 48) = TAG_INT_HI) then
          begin
            Sum := Int64(Int32(UInt32(VA))) + Int64(Int32(UInt32(VB)));
            if (Sum >= -2147483648) and (Sum <= 2147483647) then R[A] := TAG_INT or QWord(UInt32(Sum))
            else R[A] := MkDouble(Sum);
          end
          else if (VA < DOUBLE_LIMIT) and (VB < DOUBLE_LIMIT) then R[A] := MkArith(PDouble(@VA)^ + PDouble(@VB)^)
          else if IsNumber(VA) and IsNumber(VB) then R[A] := MkArith(NumOf(VA) + NumOf(VB))
          else goto LBail;
        end;
      opAddI, opSubI, opIncI:
        begin
          VA := R[PWord(PByte(IP) - 5)^];
          CI := SarLongint(PLongInt(PByte(IP) - 4)^, 8);
          if (VA shr 48) = TAG_INT_HI then
          begin
            Sum := Int64(Int32(UInt32(VA))) + CI;
            if (Sum >= -2147483648) and (Sum <= 2147483647) then R[A] := TAG_INT or QWord(UInt32(Sum))
            else R[A] := MkDouble(Sum);
          end
          else if VA < DOUBLE_LIMIT then R[A] := MkArith(PDouble(@VA)^ + CI)
          else goto LBail;
        end;
      { int32 operands, then two doubles (the numeric kernels' common case), then mixed numbers }
      opSub:
        begin
          VA := R[PWord(PByte(IP) - 5)^];
          VB := R[(PCardinal(PByte(IP) - 4)^ shr 8)];
          if ((VA shr 48) = TAG_INT_HI) and ((VB shr 48) = TAG_INT_HI) then
          begin
            Sum := Int64(Int32(UInt32(VA))) - Int64(Int32(UInt32(VB)));
            if (Sum >= -2147483648) and (Sum <= 2147483647) then R[A] := TAG_INT or QWord(UInt32(Sum))
            else R[A] := MkDouble(Sum);
          end
          else if (VA < DOUBLE_LIMIT) and (VB < DOUBLE_LIMIT) then R[A] := MkArith(PDouble(@VA)^ - PDouble(@VB)^)
          else if IsNumber(VA) and IsNumber(VB) then R[A] := MkArith(NumOf(VA) - NumOf(VB))
          else goto LBail;
        end;
      opMul:
        begin
          VA := R[PWord(PByte(IP) - 5)^];
          VB := R[(PCardinal(PByte(IP) - 4)^ shr 8)];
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
          else goto LBail;
        end;
      opDiv:
        begin
          VA := R[PWord(PByte(IP) - 5)^];
          VB := R[(PCardinal(PByte(IP) - 4)^ shr 8)];
          if IsNumber(VA) and IsNumber(VB) then R[A] := MkNumber(NumOf(VA) / NumOf(VB))
          else goto LBail;
        end;
      opMod:
        begin
          VA := R[PWord(PByte(IP) - 5)^];
          VB := R[(PCardinal(PByte(IP) - 4)^ shr 8)];
          if ((VA shr 48) = TAG_INT_HI) and ((VB shr 48) = TAG_INT_HI) and (Int32(UInt32(VB)) > 0) and
             (Int32(UInt32(VA)) >= 0) then
            R[A] := MkInt(Int32(UInt32(VA)) mod Int32(UInt32(VB)))
          else goto LBail;
        end;
      opShr, opUShr:
        begin
          VA := R[PWord(PByte(IP) - 5)^];
          VB := R[(PCardinal(PByte(IP) - 4)^ shr 8)];
          if QuickInt32(VA, CI) and QuickInt32(VB, NP) then
          begin
            if TOp(PByte(IP)[-8]) = opShr then R[A] := MkInt(SarLongint(CI, NP and 31))
            else R[A] := MkNumber(UInt32(CI) shr (NP and 31));
          end
          else goto LBail;
        end;
      { a TDZ check that passes stays here; the ReferenceError is Execute's }
      opCheckHole: if R[A] = VHole then goto LBail;
      { x instanceof F for a bytecode function F whose shape Execute verified (no own @@hasInstance under an intact
        Function.prototype, its prototype property's slot cached): the prototype chain walk, without proxies }
      opInstanceof:
        begin
          VB := R[(PCardinal(PByte(IP) - 4)^ shr 8)];
          if (VB shr 48) <> TAG_PTR_HI then goto LBail;
          O := PObj(PtrUInt(VB and PTR_MASK));
          if (O^.Hdr.Kind <> ckObject) or (O^.OKind <> okFunction) or MultiRealmAny then goto LBail;
          T := PFuncTemplate(O^.Native);
          if (Pointer(O^.Shape) <> T^.NoHIShape) or (Pointer(O^.Shape) <> T^.CtorFnShape) or
             (ObjOf(FunctionProto)^.Shape <> HIFPShape) then goto LBail;
          V := GetSlot(O, T^.CtorProtoSlot);
          if not IsObject(V) then goto LBail;
          VA := R[PWord(PByte(IP) - 5)^];
          if not IsObject(VA) then begin R[A] := VFalse; Continue; end;
          CI := FastProtoChainHas(ObjOf(VA), V);
          if CI = 2 then goto LBail;
          R[A] := MkBool(CI = 1);
        end;
      { a global: the global object's cached slot, or a global lexical binding's cell (Execute's IC fill) }
      opGetGlobal:
        begin
          IC := @ICs[(PCardinal(PByte(IP) - 4)^ shr 8)];
          O := ObjOf(GlobalObj);
          if O^.Shape = IC^.Shape then R[A] := GetSlot(O, IC^.Slot)
          else if IC^.Depth <= -2 then
          begin
            V := GLexCells[-2 - IC^.Depth];
            if V = VUndefined then goto LBail;
            U := PUpval(PtrOf(V));
            if U^.StackIndex >= 0 then V := VS[U^.StackIndex] else V := U^.Value;
            if V = VHole then goto LBail;
            R[A] := V;
          end
          else goto LBail;
        end;
      { an assignment's reference: a name the cache holds is there }
      opHasGlobalRef:
        if FastHasGlobal(@ICs[(PCardinal(PByte(IP) - 4)^ shr 8)]) then R[A] := VTrue else goto LBail;
      { the cached slot of the global object }
      opSetGlobal:
        if not FastSetGlobal(@ICs[(PCardinal(PByte(IP) - 4)^ shr 8)], R[A]) then goto LBail;
      { the same, where opHasGlobalRef found the name }
      opSetGlobalRef:
        if (R[PWord(PByte(IP) - 5)^] <> VTrue) or
           not FastSetGlobal(@ICs[(PCardinal(PByte(IP) - 4)^ shr 8)], R[A]) then goto LBail;
      opBitAndI, opBitOrI, opBitXorI, opShlI, opShrI, opUShrI:
        begin
          VA := R[PWord(PByte(IP) - 5)^];
          NP := Int32(SarLongint(PLongInt(PByte(IP) - 4)^, 8));
          if (VA shr 48) = TAG_INT_HI then CI := Int32(UInt32(VA))
          else if not QuickInt32(VA, CI) then
          begin
            if VA >= DOUBLE_LIMIT then goto LBail;
            CI := BigDoubleToInt32(VA);
          end;
          case TOp(PByte(IP)[-8]) of
            opBitAndI: R[A] := MkInt(CI and NP);
            opBitOrI: R[A] := MkInt(CI or NP);
            opBitXorI: R[A] := MkInt(CI xor NP);
            opShlI: R[A] := MkInt(Int32(UInt32(CI) shl (NP and 31)));
            opShrI: R[A] := MkInt(SarLongint(CI, NP and 31));
          else R[A] := MkNumber(UInt32(CI) shr (NP and 31));
          end;
        end;
      opBitAnd, opBitOr, opBitXor, opShl:
        begin
          VA := R[PWord(PByte(IP) - 5)^];
          VB := R[(PCardinal(PByte(IP) - 4)^ shr 8)];
          if not (QuickInt32(VA, CI) and QuickInt32(VB, NP)) then
            if not (NumToInt32(VA, CI) and NumToInt32(VB, NP)) then goto LBail;
          case TOp(PByte(IP)[-8]) of
            opBitAnd: R[A] := MkInt(CI and NP);
            opBitOr: R[A] := MkInt(CI or NP);
            opBitXor: R[A] := MkInt(CI xor NP);
          else R[A] := MkInt(Int32(UInt32(CI) shl (NP and 31)));
          end;
        end;
      opNeg:
        begin
          VA := R[PWord(PByte(IP) - 5)^];
          if IsInt(VA) and (IntOf(VA) <> 0) and (IntOf(VA) <> Low(Int32)) then R[A] := MkInt(-IntOf(VA))
          else if VA < DOUBLE_LIMIT then R[A] := MkDouble(-PDouble(@VA)^)
          else goto LBail;
        end;
      opBitNot:
        begin
          VA := R[PWord(PByte(IP) - 5)^];
          if IsInt(VA) then R[A] := MkInt(not IntOf(VA)) else goto LBail;
        end;
      opNot:
        begin
          R[A] := MkBool(not ToBool(R[PWord(PByte(IP) - 5)^]));
        end;
      opSEq, opSNe:
        begin
          VA := R[PWord(PByte(IP) - 5)^];
          VB := R[(PCardinal(PByte(IP) - 4)^ shr 8)];
          { StrictEquals }
          if VA = VB then Bool := not IsDouble(VA) or (PDouble(@VA)^ = PDouble(@VA)^)
          else if ((VA shr 48) = TAG_PTR_HI) and ((VB shr 48) = TAG_PTR_HI) then
          begin
            if IsString(VA) and IsString(VB) then
            begin
              if (StrOf(VA)^.Len > STR_CMP_POLL_UNITS) and (StrOf(VA)^.Len = StrOf(VB)^.Len) then goto LBail;
              Bool := FastStrEquals(StrOf(VA), StrOf(VB));
            end
            else if IsBigInt(VA) and IsBigInt(VB) then goto LBail
            else Bool := False;   { objects and symbols: the same one only }
          end
          { a double against a Number: equal by value (1 and 1.0, 0 and -0); any other pair of different bits (ints,
            the specials, a pointer and a non-pointer) differs }
          else if (VA < DOUBLE_LIMIT) or (VB < DOUBLE_LIMIT) then Bool := IsNumber(VA) and IsNumber(VB) and (NumOf(VA) = NumOf(VB))
          else Bool := False;
          if TOp(PByte(IP)[-8]) = opSNe then Bool := not Bool;
          R[A] := MkBool(Bool);
        end;
      opTypeof:
        begin
          { TypeofValue, once its atoms exist }
          TA := TypeofAtoms;
          if TA = nil then goto LBail;
          VA := R[PWord(PByte(IP) - 5)^];
          if IsNumber(VA) then R[A] := MkPtr(TA^.Num)
          else if (VA = VUndefined) or (VA = VHole) then R[A] := MkPtr(TA^.Undef)
          else if VA = VNull then R[A] := MkPtr(TA^.Obj)
          else if (VA = VTrue) or (VA = VFalse) then R[A] := MkPtr(TA^.Bool)
          else
            case PCell(PtrOf(VA))^.Kind of
              ckString: R[A] := MkPtr(TA^.Str);
              ckSymbol: R[A] := MkPtr(TA^.Sym);
              9: R[A] := MkPtr(TA^.Big);
              ckObject:
                if (PCell(PtrOf(VA))^.Flags and cfEmulatesUndefined) <> 0 then R[A] := MkPtr(TA^.Undef)   { [[IsHTMLDDA]] }
                else if IsCallable(VA) then R[A] := MkPtr(TA^.Fn) else R[A] := MkPtr(TA^.Obj);
            else R[A] := MkPtr(TA^.Undef);
            end;
        end;
      opToNum, opToNumeric:
        begin
          VA := R[PWord(PByte(IP) - 5)^];
          if not IsNumber(VA) then goto LBail;
          R[A] := VA;
        end;
      opEq, opNe:
        begin
          { LooseEquals' first cases: nullish, two numbers, two strings, the same value }
          VA := R[PWord(PByte(IP) - 5)^];
          VB := R[(PCardinal(PByte(IP) - 4)^ shr 8)];
          if (VA = VUndefined) or (VA = VNull) or (VB = VUndefined) or (VB = VNull) then
          begin
            Bool := ((VA = VUndefined) or (VA = VNull)) and ((VB = VUndefined) or (VB = VNull));
            { B.3.6.2: an [[IsHTMLDDA]] object against undefined or null }
            if not Bool and (((VA shr 48) = TAG_PTR_HI) and ((PCell(PtrUInt(VA and PTR_MASK))^.Flags and cfEmulatesUndefined) <> 0) or
               ((VB shr 48) = TAG_PTR_HI) and ((PCell(PtrUInt(VB and PTR_MASK))^.Flags and cfEmulatesUndefined) <> 0)) then
              Bool := True;
          end
          else if IsNumber(VA) and IsNumber(VB) then Bool := NumOf(VA) = NumOf(VB)
          else if IsString(VA) and IsString(VB) then
          begin
            if (StrOf(VA)^.Len > STR_CMP_POLL_UNITS) and (StrOf(VA)^.Len = StrOf(VB)^.Len) then goto LBail;
            Bool := FastStrEquals(StrOf(VA), StrOf(VB));
          end
          else if (VA = VB) and not IsBigInt(VA) then Bool := True
          else goto LBail;
          if TOp(PByte(IP)[-8]) = opNe then Bool := not Bool;
          R[A] := MkBool(Bool);
        end;
      opLt, opLe, opGt, opGe:
        begin
          VA := R[PWord(PByte(IP) - 5)^];
          VB := R[(PCardinal(PByte(IP) - 4)^ shr 8)];
          if IsInt(VA) and IsInt(VB) then
          begin
            case TOp(PByte(IP)[-8]) of
              opLt: Bool := IntOf(VA) < IntOf(VB);
              opLe: Bool := IntOf(VA) <= IntOf(VB);
              opGt: Bool := IntOf(VA) > IntOf(VB);
            else Bool := IntOf(VA) >= IntOf(VB);
            end;
          end
          else if IsNumber(VA) and IsNumber(VB) then
          begin
            case TOp(PByte(IP)[-8]) of
              opLt: Bool := NumOf(VA) < NumOf(VB);
              opLe: Bool := NumOf(VA) <= NumOf(VB);
              opGt: Bool := NumOf(VA) > NumOf(VB);
            else Bool := NumOf(VA) >= NumOf(VB);
            end;
          end
          else goto LBail;
          R[A] := MkBool(Bool);
        end;
      opJmp:
        begin
          CI := SarLongint(PLongInt(PByte(IP) - 4)^, 8);
          if CI < 0 then if Interrupt <> 0 then goto LBail;
          Inc(IP, CI);
          {$IFDEF GOCCIA_JIT}
          { a loop's back edge: into the compiled loop }
          if (JitEnabled = 1) and not JitBlocked and (CI < 0) and (Fr^.Tpl^.JitState <> 2) then
          begin
            CI := XJitRun(Fr, Integer((PtrUInt(IP) - PtrUInt(Code)) shr 3));
            if CI < 0 then begin InjectThrow := True; Exit(-1); end;
            IP := @Code[CI];
          end;
          {$ENDIF}
        end;
      { a boolean first: most conditions are comparison results }
      opJT:
        begin
          V := R[A];
          if (V = VTrue) or ((V <> VFalse) and ToBool(V)) then begin CI := SarLongint(PLongInt(PByte(IP) - 4)^, 8); if CI < 0 then if Interrupt <> 0 then goto LBail; Inc(IP, CI); end;
        end;
      opJF:
        begin
          V := R[A];
          if (V = VFalse) or ((V <> VTrue) and not ToBool(V)) then begin CI := SarLongint(PLongInt(PByte(IP) - 4)^, 8); if CI < 0 then if Interrupt <> 0 then goto LBail; Inc(IP, CI); end;
        end;
      opJNullish: if (R[A] = VUndefined) or (R[A] = VNull) then begin CI := SarLongint(PLongInt(PByte(IP) - 4)^, 8); if CI < 0 then if Interrupt <> 0 then goto LBail; Inc(IP, CI); end;
      opJNotNullish: if (R[A] <> VUndefined) and (R[A] <> VNull) then begin CI := SarLongint(PLongInt(PByte(IP) - 4)^, 8); if CI < 0 then if Interrupt <> 0 then goto LBail; Inc(IP, CI); end;
      opJUndef: if R[A] = VUndefined then begin CI := SarLongint(PLongInt(PByte(IP) - 4)^, 8); if CI < 0 then if Interrupt <> 0 then goto LBail; Inc(IP, CI); end;
      opJNotUndef: if R[A] <> VUndefined then begin CI := SarLongint(PLongInt(PByte(IP) - 4)^, 8); if CI < 0 then if Interrupt <> 0 then goto LBail; Inc(IP, CI); end;
      opJNLt, opJNLe, opJNGt, opJNGe:
        begin
          VA := R[A];
          VB := R[PWord(PByte(IP) - 5)^];
          if ((VA shr 48) = TAG_INT_HI) and ((VB shr 48) = TAG_INT_HI) then
          begin
            case TOp(PByte(IP)[-8]) of
              opJNLt: Bool := Int32(UInt32(VA)) < Int32(UInt32(VB));
              opJNLe: Bool := Int32(UInt32(VA)) <= Int32(UInt32(VB));
              opJNGt: Bool := Int32(UInt32(VA)) > Int32(UInt32(VB));
            else Bool := Int32(UInt32(VA)) >= Int32(UInt32(VB));
            end;
          end
          else if IsNumber(VA) and IsNumber(VB) then
          begin
            case TOp(PByte(IP)[-8]) of
              opJNLt: Bool := NumOf(VA) < NumOf(VB);
              opJNLe: Bool := NumOf(VA) <= NumOf(VB);
              opJNGt: Bool := NumOf(VA) > NumOf(VB);
            else Bool := NumOf(VA) >= NumOf(VB);
            end;
          end
          else goto LBail;
          if not Bool then begin CI := SarLongint(PLongInt(PByte(IP) - 4)^, 8); if CI < 0 then if Interrupt <> 0 then goto LBail; Inc(IP, CI); end;
        end;
      opJNSEq, opJSEq:
        begin
          VA := R[A];
          VB := R[PWord(PByte(IP) - 5)^];
          { StrictEquals }
          if VA = VB then Bool := not IsDouble(VA) or (PDouble(@VA)^ = PDouble(@VA)^)
          else if ((VA shr 48) = TAG_PTR_HI) and ((VB shr 48) = TAG_PTR_HI) then
          begin
            if IsString(VA) and IsString(VB) then
            begin
              if (StrOf(VA)^.Len > STR_CMP_POLL_UNITS) and (StrOf(VA)^.Len = StrOf(VB)^.Len) then goto LBail;
              Bool := FastStrEquals(StrOf(VA), StrOf(VB));
            end
            else if IsBigInt(VA) and IsBigInt(VB) then goto LBail
            else Bool := False;   { objects and symbols: the same one only }
          end
          { a double against a Number: equal by value (1 and 1.0, 0 and -0); any other pair of different bits (ints,
            the specials, a pointer and a non-pointer) differs }
          else if (VA < DOUBLE_LIMIT) or (VB < DOUBLE_LIMIT) then Bool := IsNumber(VA) and IsNumber(VB) and (NumOf(VA) = NumOf(VB))
          else Bool := False;
          if Bool = (TOp(PByte(IP)[-8]) = opJSEq) then begin CI := SarLongint(PLongInt(PByte(IP) - 4)^, 8); if CI < 0 then if Interrupt <> 0 then goto LBail; Inc(IP, CI); end;
        end;
      opCall:
        begin
          { PushBytecodeFrame's work for a function with no rest parameter or arguments object, not async and
            not a class constructor; the callee then runs here }
          VA := R[A];
          if not IsObject(VA) or MultiRealmAny then goto LBail;
          { a call in tail position once the frames are deep: Execute's, which reuses the frame }
          if ((PByte(IP)[-3] and 2) <> 0) and XTailDeep then goto LBail;
          O := ObjOf(VA);
          Argc := PWord(PByte(IP) - 5)^;
          if (PByte(IP)[-3] and 1) <> 0 then R[A + 1] := VUndefined;
          if (O^.OKind = okNative) and (O^.Native = FuncCallNative) then
          begin
            { f.call(t, ...args) with the intrinsic call (as Execute's opCall): the registers shift down a place, f
              the callee and t its this, f called here; checked before the shift (a bail after it would run the
              call again on the shifted registers) }
            if XFastCallCheck(R, A, Argc) = 0 then goto LBail;
            VA := R[A + 1];
            R[A] := VA;
            if Argc = 0 then R[A + 1] := VUndefined
            else
            begin
              for J := 0 to Argc - 1 do R[A + 1 + J] := R[A + 2 + J];
              Dec(Argc);
            end;
            O := ObjOf(VA);
            if O^.OKind = okNative then
            begin
              Fr^.PC := Integer((PtrUInt(IP) - PtrUInt(Code)) shr 3);
              { XFastNative's operands: Argc, this already in R[A + 1] }
              if not XFastNative(O, R, A, (PQWord(IP)[-1] and not ((QWord($FFFF) shl 24) or (QWord(1) shl 40))) or
                (QWord(Argc) shl 24), Fr) then
              begin
                InjectThrow := True;
                Exit(-1);
              end;
              { as for a direct native call below }
              if (Interrupt <> 0) and RunAbortRequested then
              begin
                XAbort(1);
                InjectThrow := True;
                Exit(-1);
              end;
              Continue;
            end;
          end
          else if O^.OKind = okNative then
          begin
            { a native function, called here as Execute's opCall does; its throw goes to Execute with the frame's
              PC past this call }
            Fr^.PC := Integer((PtrUInt(IP) - PtrUInt(Code)) shr 3);
            if not XFastNative(O, R, A, PQWord(IP)[-1], Fr) then
            begin
              InjectThrow := True;
              Exit(-1);
            end;
            { a cancellation the native requested or that arrived while it ran ends the run before the next call }
            if (Interrupt <> 0) and RunAbortRequested then
            begin
              XAbort(1);
              InjectThrow := True;
              Exit(-1);
            end;
            Continue;
          end;
          if (O^.OKind <> okFunction) or ((O^.OFlags and 1) <> 0) then goto LBail;
          T := PFuncTemplate(O^.Native);
          if not T^.FastCall then goto LBail;
          Base := Fr^.Base + A + 1;
          if StackOver(Base + T^.MaxRegs) or FramesFull then goto LBail;
          Fr^.PC := Integer((PtrUInt(IP) - PtrUInt(Code)) shr 3);
          R := @VS[Base];
          if not T^.IsStrict and not T^.IsArrow then
          begin
            { a primitive this: Execute's PushBytecodeFrame boxes it (no frame is pushed yet; the stack covers the
              arguments when Execute takes over) }
            V := R[0];
            if ((V shr 48) = TAG_PTR_HI) and (PCell(PtrUInt(V and PTR_MASK))^.Kind = ckObject) then
            else if (V = VUndefined) or (V = VNull) then R[0] := GlobalObj
            else
            begin
              if StackTop < Base + 1 + Argc then StackTop := Base + 1 + Argc;
              goto LBail;
            end;
          end;
          if Argc < T^.NumParams then J := Argc + 1 else J := T^.NumParams + 1;
          { the registers past the arguments start undefined (FillQWord: FastLoop's register pressure made an
            inline loop cost about seven instructions a register) }
          NP := T^.MaxRegs;
          if J < NP then FillUndef(@R[J], NP - J);
          EnsureFrameSlot;
          {$IFDEF CPUWASM}
          Fr := FrameAt(FrameTop);
          {$ELSE}
          Inc(Fr);   { the callee's frame, after the caller's at FrameTop - 1 (Frames never moves) }
          {$ENDIF}
          Fr^.Closure := VA;
          Fr^.NewTarget := VUndefined;
          Fr^.Tpl := T;
          Fr^.Base := Base;
          Fr^.PC := 0;   { EntryPC: CompactNops leaves every function starting at its first instruction }
          Fr^.RetIdx := Base - 1;
          Fr^.Argc := Argc;
          Fr^.Kind := 0;
          Inc(FrameTop);
          if StackTop < Base + T^.MaxRegs then StackTop := Base + T^.MaxRegs;   { (never below the caller's registers: a collection scans them) }
          Code := @T^.Code[0];
          IP := Code;
          K := T^.KBase;
          ICs := T^.ICBase;
          Changed := True;
          {$IFDEF GOCCIA_JIT}
          if (JitEnabled = 1) and not JitBlocked and (T^.JitState <> 2) then
          begin
            CI := XJitRun(Fr, 0);
            if CI < 0 then begin InjectThrow := True; Exit(-1); end;
            IP := @Code[CI];
          end;
          {$ENDIF}
        end;
      opSuperCall, opSuperCallV:
        begin
          { 13.3.7.1 SuperCall with a bytecode parent (XFastSuper): its frame pushed as Kind 5, or Execute's }
          if (TOp(PByte(IP)[-8]) = opSuperCallV) and Fr^.Tpl^.Loaded then goto LBail;
          Fr^.PC := Integer((PtrUInt(IP) - PtrUInt(Code)) shr 3);
          J := XFastSuper(A, PWord(PByte(IP) - 5)^, PCardinal(PByte(IP) - 4)^ shr 8, TOp(PByte(IP)[-8]) = opSuperCallV);
          if J = 0 then goto LBail;
          if J < 0 then
          begin
            InjectThrow := True;
            Exit(-1);
          end;
          Fr := FrameAt(FrameTop - 1);
          T := Fr^.Tpl;
          R := @VS[Fr^.Base];
          Code := @T^.Code[0];
          IP := @Code[Fr^.PC];
          K := T^.KBase;
          ICs := T^.ICBase;
          Changed := True;
        end;
      opNew:
        begin
          { 10.2.2 [[Construct]] (XFastNew): a frame pushed, the result of a built-in constructor in R[A], or Execute's }
          Fr^.PC := Integer((PtrUInt(IP) - PtrUInt(Code)) shr 3);
          J := XFastNew(R, A, PWord(PByte(IP) - 5)^);
          if J = 0 then goto LBail;
          if J < 0 then
          begin
            InjectThrow := True;
            Exit(-1);
          end;
          if J = 2 then
          begin
            Fr := FrameAt(FrameTop - 1);
            T := Fr^.Tpl;
            R := @VS[Fr^.Base];
            Code := @T^.Code[0];
            IP := @Code[Fr^.PC];
            K := T^.KBase;
            ICs := T^.ICBase;
            Changed := True;
          end;
        end;
      opIterNext:
        begin
          { an array iterator's step; a suspended generator with the intrinsic next resumed in a Kind 4 frame
            (as Execute's opIterNext); anything else is Execute's }
          CI := PWord(PByte(IP) - 5)^;
          VB := R[CI];
          if (VB shr 48) <> TAG_PTR_HI then goto LBail;
          O := PObj(PtrUInt(VB and PTR_MASK));
          if O^.Hdr.Kind <> ckObject then goto LBail;
          if (O^.OKind = okIterator) and (O^.OFlags = 0) and (R[CI + 1] = ArrayIterNextFn) then
          begin
            VA := O^.Aux1;
            if not IsObject(VA) then goto LBail;
            O2 := ObjOf(VA);
            if (O2^.Elements = nil) or ((O2^.OFlags and 64) <> 0) or not (O2^.OKind in [okArray, okArguments]) then
              goto LBail;
            NP := IntOf(O^.Aux2);
            if NP >= Integer(O2^.Elements^.Len) then goto LBail;
            V := O2^.Elements^.Data[NP];
            if V = VHole then goto LBail;
            R[A] := V;
            O^.Aux2 := MkInt(NP + 1);
            Continue;
          end;
          if (O^.OKind = okGenerator) and (O^.OFlags <= 1) and (R[CI + 1] = GenNextFn) and not MultiRealmAny then
          begin
            T := PFuncTemplate(ObjOf(O^.Aux1)^.Native);
            if StackOver(StackTop + T^.MaxRegs + 4) or FramesFull then goto LBail;
            Fr^.PC := Integer((PtrUInt(IP) - PtrUInt(Code)) shr 3);
            if not XGenInline(VB, Fr^.Base + A) then goto LBail;
            Fr := FrameAt(FrameTop - 1);
            T := Fr^.Tpl;
            R := @VS[Fr^.Base];
            Code := @T^.Code[0];
            IP := @Code[Fr^.PC];
            K := T^.KBase;
            ICs := T^.ICBase;
            Changed := True;
            { the generator's compiled code from its resumption }
            {$IFDEF GOCCIA_JIT}
            if (JitEnabled = 1) and not JitBlocked and (T^.JitState <> 2) then
            begin
              CI := XJitRun(Fr, Fr^.PC);
              if CI < 0 then begin InjectThrow := True; Exit(-1); end;
              IP := @Code[CI];
            end;
            {$ENDIF}
            Continue;
          end;
          goto LBail;
        end;
      opYield:
        begin
          { a for-of's Kind 4 generator yields: suspended, its value in the consumer's register (as Execute) }
          if (Fr^.Kind <> 4) or MultiRealmAny then goto LBail;
          PushRoot(R[PWord(PByte(IP) - 5)^]);
          J := Fr^.RetIdx;
          Fr^.PC := Integer((PtrUInt(IP) - PtrUInt(Code)) shr 3);
          SaveSuspension(Fr, Fr^.Tpl, R, A, Integer((PtrUInt(IP) - PtrUInt(Code)) shr 3), Integer((PCardinal(PByte(IP) - 4)^ shr 8)));
          GenYielded := False;
          VS[J] := RootAt(TempTop - 1);
          PopRoots(1);
          Fr := FrameAt(FrameTop - 1);
          T := Fr^.Tpl;
          StackTop := Fr^.Base + T^.MaxRegs;
          R := @VS[Fr^.Base];
          Code := @T^.Code[0];
          IP := @Code[Fr^.PC];
          K := T^.KBase;
          ICs := T^.ICBase;
          Changed := True;
          { the consumer's compiled code past its opIterNext }
          {$IFDEF GOCCIA_JIT}
          if (JitEnabled = 1) and not JitBlocked and (T^.JitState = 1) then
          begin
            CI := XJitRun(Fr, Fr^.PC);
            if CI < 0 then begin InjectThrow := True; Exit(-1); end;
            IP := @Code[CI];
          end;
          {$ENDIF}
          Continue;
        end;
      opRet, opRetUndef:
        begin
          { a call's or a construction's return to a bytecode caller inside this Execute }
          if (FrameTop - 1 = StopFrame) or MultiRealmAny then goto LBail;
          if TOp(PByte(IP)[-8]) = opRet then V := R[A] else V := VUndefined;
          if Fr^.Kind <> 0 then
          begin
            if Fr^.Kind = 4 then
            begin
              { a for-of's generator completes (as Execute): done, its consumer's loop ends }
              Fr^.PC := Integer((PtrUInt(IP) - PtrUInt(Code)) shr 3);
              XGenInlineReturn(Fr);
              Fr := FrameAt(FrameTop - 1);
              T := Fr^.Tpl;
              StackTop := Fr^.Base + T^.MaxRegs;
              R := @VS[Fr^.Base];
              Code := @T^.Code[0];
              IP := @Code[Fr^.PC];
              K := T^.KBase;
              ICs := T^.ICBase;
              Changed := True;
              {$IFDEF GOCCIA_JIT}
              if (JitEnabled = 1) and not JitBlocked and (T^.JitState = 1) then
              begin
                CI := XJitRun(Fr, Fr^.PC);
                if CI < 0 then begin InjectThrow := True; Exit(-1); end;
                IP := @Code[CI];
              end;
              {$ENDIF}
              Continue;
            end;
            if (Fr^.Kind <> 1) and (Fr^.Kind <> 5) then goto LBail;
            if not IsObject(V) then
            begin
              { 10.2.2 [[Construct]] steps 10-12 (Kind 1, and Kind 5's super() construction); a derived
                constructor's checks are Execute's }
              T := Fr^.Tpl;
              { a derived constructor: undefined with this bound returns this; its throws are Execute's }
              if T^.IsDerived and T^.IsClassCtor and ((V <> VUndefined) or (R[0] = VHole)) then goto LBail;
              V := R[0];
              if IsObject(V) and (T^.ExpectedProps < ObjOf(V)^.Shape^.Count) then
                if ObjOf(V)^.Shape^.Count < 64 then T^.ExpectedProps := ObjOf(V)^.Shape^.Count else T^.ExpectedProps := 64;
            end;
          end;
          { CloseUpvals, once none of the frame's upvalues needs the write barrier to remember it }
          J := OpenCount;
          { a template that cannot capture its registers has nothing open here: no scan, nothing to close }
          if not Fr^.Tpl^.NoCaptures then
          while (J > 0) and (PUpval(PtrOf(OpenUpvals[J - 1]))^.StackIndex >= Fr^.Base) do
          begin
            U := PUpval(PtrOf(OpenUpvals[J - 1]));
            VB := VS[U^.StackIndex];
            if ((U^.Hdr.Flags and (cfOld or cfRemembered)) = cfOld) and ((VB shr 48) = TAG_PTR_HI) and
               (PByte(PtrUInt(VB and PTR_MASK)) >= NS) and (PByte(PtrUInt(VB and PTR_MASK)) < NL) then goto LBail;
            Dec(J);
          end;
          while OpenCount > J do
          begin
            U := PUpval(PtrOf(OpenUpvals[OpenCount - 1]));
            U^.Value := VS[U^.StackIndex];
            U^.StackIndex := -1;
            Dec(OpenCount);
          end;
          if not Fr^.Tpl^.NoHandlers then
            while (HandlerTop > 0) and (Handlers[HandlerTop - 1].Frame >= FrameTop - 1) do Dec(HandlerTop);
          Dec(FrameTop);
          if Fr^.Kind = 5 then
          begin
            { super()'s construction: this bound in the frame that called it, its field initializers' frame
              above it (XSuperReturn); a second super() throws from that frame }
            Fr^.PC := Integer((PtrUInt(IP) - PtrUInt(Code)) shr 3);
            Fr := XSuperReturn(Fr, V);
            if Fr = nil then
            begin
              InjectThrow := True;
              Exit(-1);
            end;
          end
          else
          begin
            VS[Fr^.RetIdx] := V;
            {$IFDEF CPUWASM}
            Fr := FrameAt(FrameTop - 1);
            {$ELSE}
            Dec(Fr);   { the caller's frame: Frames never moves (allocated once, FRAME_MAX long) }
            {$ENDIF}
          end;
          T := Fr^.Tpl;
          StackTop := Fr^.Base + T^.MaxRegs;
          Code := @T^.Code[0];
          IP := @Code[Fr^.PC];
          R := @VS[Fr^.Base];
          K := T^.KBase;
          ICs := T^.ICBase;
          Changed := True;
          {$IFDEF GOCCIA_JIT}
          if (JitEnabled = 1) and not JitBlocked and (T^.JitState = 1) then
          begin
            CI := XJitRun(Fr, Fr^.PC);
            if CI < 0 then begin InjectThrow := True; Exit(-1); end;
            IP := @Code[CI];
          end;
          {$ENDIF}
        end;
    else
      goto LBail;
    end;
  end;
LBail:
  {$IFDEF GOCCIA_FASTLOOP_COUNTS}
  { not run here: Execute charges it }
  Inc(InstrLeft);
LSpent:
  {$ENDIF}
  { the instruction at PC - 1 is Execute's }
  PC := Integer((PtrUInt(IP) - PtrUInt(Code)) shr 3);
  {$IFDEF GOCCIA_BAILSTATS}Inc(BailCounts[Code[PC - 1] and $FF]);{$ENDIF}
  if Changed then
  begin
    Fr^.PC := PC - 1;
    Exit(-1);
  end;
  Result := PC - 1;
end;
