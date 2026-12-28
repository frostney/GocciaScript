program ValueChainTest;

{ Goccia.ValueChain against a plain list of the same operations, chosen by a seeded generator: append, take, drop the
  last, truncate, split, put, read by index, and both walks, on chains of none to a few thousand values. The heap
  collects at every allocation and verifies itself (GCStress, GCVerify), so a segment that moves while another is
  made, or an old segment that forgets a young value, is caught at the allocation it happens at. }

{$mode delphiunicode}{$H+}{$Q-}{$R-}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  SysUtils,
  Goccia.Core,
  Goccia.Embed,
  Goccia.ValueChain;

const
  SEEDS = 3;
  OPERATIONS = 250;

type
  TModel = array of Integer;

var
  State: UInt32;
  Failed: Boolean;
  Operations_: Integer;   { those run, for the report }
  Longest: Integer;

{ mulberry32 }
function Next: UInt32;
var T: UInt32;
begin
  State := UInt32(State + $6D2B79F5);
  T := UInt32(UInt64(State xor (State shr 15)) * UInt64(1 or State));
  T := UInt32(T + UInt32(UInt64(T xor (T shr 7)) * UInt64(61 or T))) xor T;
  Result := T xor (T shr 14);
end;

function Below(N: Integer): Integer;
begin
  Result := Next mod UInt32(N);
end;

{ a value that names Id: a young object for one in eight, else the number, which takes no allocation }
function Mark(Id: Integer): TValue;
var O: PObj;
begin
  if Id and 7 <> 0 then Exit(MkInt(Id));
  O := NewPlainObject(VNull, 0);
  O^.Aux1 := MkInt(Id);
  Result := MkPtr(O);
end;

function IdOf(V: TValue): Integer;
begin
  if V = VUndefined then Exit(-1);
  if IsInt(V) then Exit(IntOf(V));
  Result := IntOf(ObjOf(V)^.Aux1);
end;

procedure Fail(Seed: Integer; const What: string);
begin
  if not Failed then WriteLn(ErrOutput, 'FAIL seed ', Seed, ', operation ', Operations_, ': ', What);
  Failed := True;
end;

{ the chain at root Slot holds the model's values, by count, by both walks and by index }
procedure Compare(Seed, Slot: Integer; const M: TModel; const What: string);
var At: TChainPos; Found: Boolean; I: Integer; C: TValue;
begin
  C := RootAt(Slot);
  if ChainCount(C) <> Length(M) then
  begin
    Fail(Seed, Format('%s: %d values, not %d', [What, ChainCount(C), Length(M)]));
    Exit;
  end;
  if ChainIsEmpty(C) <> (Length(M) = 0) then Fail(Seed, What + ': ChainIsEmpty');
  I := 0;
  Found := ChainFirst(C, At);
  while Found do
  begin
    if (I >= Length(M)) or (IdOf(ChainAt(At)) <> M[I]) then begin Fail(Seed, What + ': the walk forward'); Exit; end;
    Inc(I);
    Found := ChainNext(At);
  end;
  if I <> Length(M) then Fail(Seed, What + ': the walk forward ended early');
  Found := ChainLast(C, At);
  while Found do
  begin
    Dec(I);
    if (I < 0) or (IdOf(ChainAt(At)) <> M[I]) then begin Fail(Seed, What + ': the walk back'); Exit; end;
    Found := ChainPrev(C, At);
  end;
  if I <> 0 then Fail(Seed, What + ': the walk back ended early');
  if Length(M) > 0 then
  begin
    I := Below(Length(M));
    if IdOf(ChainGet(C, I)) <> M[I] then Fail(Seed, What + ': ChainGet');
  end;
end;

procedure RunSeed(Seed: Integer);
var M, Tail: TModel; Slot, I, N, Id: Integer; V, Rest: TValue; At: TChainPos;
begin
  State := Seed;
  M := nil;
  Id := 0;
  Slot := TempTop;
  PushRoot(VUndefined);
  for I := 1 to OPERATIONS do
  begin
    Inc(Operations_);
    case Below(16) of
      0..5:
        begin
          { a few values, or enough to fill whole segments }
          if Below(8) = 0 then N := Below(3 * CHAIN_SEG_VALUES) else N := Below(12);
          while N > 0 do
          begin
            V := Mark(Id);
            TempRoots[Slot] := ChainAppend(RootAt(Slot), V);
            SetLength(M, Length(M) + 1);
            M[High(M)] := Id;
            Inc(Id);
            Dec(N);
          end;
          Compare(Seed, Slot, M, 'append');
        end;
      6..9:
        begin
          if Below(4) = 0 then N := Below(Length(M) + 2) else N := Below(6);
          while N > 0 do
          begin
            if ChainTake(RootAt(Slot), V, Rest) <> (Length(M) > 0) then Fail(Seed, 'take: whether there was one');
            TempRoots[Slot] := Rest;
            if Length(M) = 0 then Break;
            if IdOf(V) <> M[0] then Fail(Seed, 'take: not the oldest');
            Delete(M, 0, 1);
            Dec(N);
          end;
          Compare(Seed, Slot, M, 'take');
        end;
      10:
        if Length(M) > 0 then
        begin
          ChainDropLast(RootAt(Slot));
          SetLength(M, Length(M) - 1);
          Compare(Seed, Slot, M, 'drop the last');
        end;
      11:
        begin
          N := Below(Length(M) + 3);
          ChainTruncate(RootAt(Slot), N);
          if N < Length(M) then SetLength(M, N);
          Compare(Seed, Slot, M, 'truncate');
        end;
      12, 13:
        begin
          N := Below(Length(M) + 3) - 1;
          ChainSplit(TempRoots[Slot], N, Rest);
          PushRoot(Rest);
          if N < 0 then N := 0;
          if N > Length(M) then N := Length(M);
          Tail := Copy(M, N, Length(M) - N);
          SetLength(M, N);
          Compare(Seed, Slot, M, 'split, the first part');
          Compare(Seed, TempTop - 1, Tail, 'split, the rest');
          { go on with one of the two }
          if Below(2) = 0 then
          begin
            TempRoots[Slot] := RootAt(TempTop - 1);
            M := Copy(Tail);
          end;
          PopRoots(1);
        end;
      14:
        if Length(M) > 0 then
        begin
          V := Mark(Id);
          N := Below(Length(M));
          ChainSet(RootAt(Slot), N, V);
          M[N] := Id;
          Inc(Id);
          Compare(Seed, Slot, M, 'set');
        end;
    else
      if (Length(M) > 0) and ChainLast(RootAt(Slot), At) then
      begin
        ChainPut(At, VUndefined);
        M[High(M)] := -1;
        Compare(Seed, Slot, M, 'put');
      end;
    end;
    if Length(M) > Longest then Longest := Length(M);
    if Failed then Break;
  end;
  PopRoots(1);
end;

var
  Engine: TGocciaEngine;
  Err: UnicodeString;
  Seed: Integer;
begin
  Failed := False;
  Engine := TGocciaEngine.Create;
  try
    if not Engine.PrepareHost(Err) then
    begin
      WriteLn(ErrOutput, 'FAIL host set-up: ', Err);
      Halt(1);
    end;
    GCStress := True;
    GCVerify := True;
    try
      for Seed := 1 to SEEDS do
        if not Failed then RunSeed(Seed);
    finally
      GCStress := False;
      GCVerify := False;
    end;
  finally
    Engine.Free;
  end;
  if not Failed and (Longest < 2 * CHAIN_SEG_VALUES) then
  begin
    WriteLn(ErrOutput, 'FAIL no chain filled two full segments: ', Longest);
    Failed := True;
  end;
  if Failed then Halt(1);
  WriteLn('ok   ', Operations_, ' operations on chains of up to ', Longest, ' values');
end.
