unit Goccia.ValueChain;
{ A list of values the engine keeps for a script, in a chain of small segments: a pending promise's reactions, the
  promises rejected with no handler, a job's WeakRef targets (#3715, #3712). Appending cannot fail and never copies
  what the list holds: at most it makes one more segment, a cell small enough to start in the nursery, so the
  list's growth passes the memory limit by no more than any small cell does, and the refusal reaches the script at
  the next safe point.

  The empty chain is VUndefined, or a segment that holds nothing (kept, so a list that empties again and again makes
  no garbage). A segment is a value array: slot 0 the next segment (undefined for the newest), slot 1 the one before
  it (for the oldest, the newest), then the values, Len counting them all. Hdr.Extra is how many values were taken
  from the front of the oldest. A segment has room for twice the values of the one before it, up to CHAIN_SEG_VALUES. }
{$mode delphiunicode}{$H+}
{$I Goccia.Checks.inc}
{$POINTERMATH ON}
{$Q-}{$R-}

interface

uses
  Goccia.Core;

const
  { the values of a full-size segment: 4,088 bytes in all, so that it starts in a nursery of 64 KiB (a sixteenth of
    it, AllocCell) }
  CHAIN_SEG_VALUES = 507;

type
  { a value's place in a chain; good until something allocates }
  TChainPos = record
    Seg: PValueArray;
    I: Integer;
  end;

{ a chain that holds nothing yet, for a caller that keeps it apart from the list it grows into: appending to it
  changes it in place }
function EmptyChain: TValue;
{ V appended to Chain; the chain's value after it, for the caller to store (with a write barrier when a heap cell
  holds it). May allocate: Chain and V are kept, the caller roots what else it holds }
function ChainAppend(Chain, V: TValue): TValue;
{ ChainAppend on a root }
procedure ChainAdd(var Root: TValue; V: TValue);
function ChainCount(Chain: TValue): Integer;
function ChainIsEmpty(Chain: TValue): Boolean; inline;
{ the first value taken off Chain, which it no longer keeps alive; False when there is none. Next is the chain after
  it, for the caller to store as ChainAppend's result }
function ChainTake(Chain: TValue; out V, Next: TValue): Boolean;
{ the places from the first value on, and from the last back; False past the end }
function ChainFirst(Chain: TValue; out At: TChainPos): Boolean;
function ChainNext(var At: TChainPos): Boolean;
function ChainLast(Chain: TValue; out At: TChainPos): Boolean;
function ChainPrev(Chain: TValue; var At: TChainPos): Boolean;
{ the last place that holds V, the same value bit for bit; False when none does }
function ChainFindLast(Chain, V: TValue; out At: TChainPos): Boolean;
function ChainAt(const At: TChainPos): TValue; inline;
{ the value at At replaced }
procedure ChainPut(const At: TChainPos; V: TValue);
{ the value at index I (from 0, less than the count), or V put there: a walk of the segments before it, for a loop
  that allocates as it goes and so keeps no place }
function ChainGet(Chain: TValue; I: Integer): TValue;
procedure ChainSet(Chain: TValue; I: Integer; V: TValue);
{ the last value dropped (Chain is not empty) }
procedure ChainDropLast(Chain: TValue);
{ the values after the first Count dropped }
procedure ChainTruncate(Chain: TValue; Count: Integer);
{ the values after the first Count of the chain the root holds, moved to a chain of their own. May allocate one
  segment }
procedure ChainSplit(var Root: TValue; Count: Integer; out Rest: TValue);
{ whether V is a segment, for a slot that holds a chain or a value array of another shape, whose slot 0 is an integer }
function IsChain(V: TValue): Boolean; inline;

implementation

const
  csNext = 0; csPrev = 1; csFirst = 2;   { a segment's slots }
  CHAIN_FIRST_VALUES = 4;

function SegOf(V: TValue): PValueArray; inline;
begin
  Result := PValueArray(PtrOf(V));
end;

function IsChain(V: TValue): Boolean; inline;
begin
  Result := IsPtr(V) and (PCell(PtrOf(V))^.Kind = ckValueArray) and not IsInt(SegOf(V)^.Data[csNext]);
end;

function ChainIsEmpty(Chain: TValue): Boolean; inline;
begin
  { only the oldest segment can hold nothing, and then it is the only one }
  Result := not IsPtr(Chain) or (Integer(SegOf(Chain)^.Len) = csFirst + SegOf(Chain)^.Hdr.Extra);
end;

function NewSegment(Values: Integer): PValueArray;
begin
  Result := NewValueArray(csFirst + Values);
  Result^.Len := csFirst;
end;

function EmptyChain: TValue;
var S: PValueArray;
begin
  S := NewSegment(CHAIN_FIRST_VALUES);
  Result := MkPtr(S);
  ValueArrayStore(S, csPrev, Result);
end;

{ V in a new segment after Chain's newest one, or in a chain's first segment }
function AppendGrown(Chain, V: TValue): TValue; noinline;
var Tail, S: PValueArray; Room: Integer;
begin
  Room := CHAIN_FIRST_VALUES;
  if IsPtr(Chain) then
  begin
    Room := 2 * (Integer(SegOf(SegOf(Chain)^.Data[csPrev])^.Cap) - csFirst);
    if Room > CHAIN_SEG_VALUES then Room := CHAIN_SEG_VALUES;
  end;
  PushRoot(Chain); PushRoot(V);
  S := NewSegment(Room);
  Chain := RootAt(TempTop - 2); V := RootAt(TempTop - 1);
  PopRoots(2);
  S^.Data[csFirst] := V;
  S^.Len := csFirst + 1;
  if IsPtr(Chain) then
  begin
    Tail := SegOf(SegOf(Chain)^.Data[csPrev]);
    ValueArrayStore(S, csPrev, MkPtr(Tail));
    ValueArrayStore(Tail, csNext, MkPtr(S));
  end
  else Chain := MkPtr(S);
  ValueArrayStore(SegOf(Chain), csPrev, MkPtr(S));
  { (a segment born old under a tiny nursery starts remembered, AllocCell: V needs no barrier) }
  Result := Chain;
end;

function ChainAppend(Chain, V: TValue): TValue;
var S: PValueArray;
begin
  if IsPtr(Chain) then
  begin
    S := SegOf(SegOf(Chain)^.Data[csPrev]);
    if S^.Len < S^.Cap then
    begin
      S^.Data[S^.Len] := V;
      WriteBarrier(@S^.Hdr, V);
      Inc(S^.Len);
      Exit(Chain);
    end;
  end;
  Result := AppendGrown(Chain, V);
end;

procedure ChainAdd(var Root: TValue; V: TValue);
begin
  Root := ChainAppend(Root, V);
end;

function ChainCount(Chain: TValue): Integer;
begin
  Result := 0;
  while IsPtr(Chain) do
  begin
    Inc(Result, Integer(SegOf(Chain)^.Len) - csFirst - SegOf(Chain)^.Hdr.Extra);
    Chain := SegOf(Chain)^.Data[csNext];
  end;
end;

function ChainTake(Chain: TValue; out V, Next: TValue): Boolean;
var S: PValueArray; I: Integer;
begin
  V := VUndefined;
  Next := Chain;
  Result := not ChainIsEmpty(Chain);
  if not Result then Exit;
  S := SegOf(Chain);
  I := csFirst + S^.Hdr.Extra;
  V := S^.Data[I];
  S^.Data[I] := VUndefined;
  Inc(S^.Hdr.Extra);
  if I + 1 < Integer(S^.Len) then Exit;
  { the segment is drained: the next one is the oldest, or this one, the only one, starts again }
  if IsPtr(S^.Data[csNext]) then
  begin
    Next := S^.Data[csNext];
    ValueArrayStore(SegOf(Next), csPrev, S^.Data[csPrev]);
  end
  else
  begin
    S^.Len := csFirst;
    S^.Hdr.Extra := 0;
  end;
end;

function ChainFirst(Chain: TValue; out At: TChainPos): Boolean;
begin
  At.Seg := nil;
  At.I := 0;
  Result := not ChainIsEmpty(Chain);
  if not Result then Exit;
  At.Seg := SegOf(Chain);
  At.I := csFirst + At.Seg^.Hdr.Extra;
end;

function ChainNext(var At: TChainPos): Boolean;
begin
  Inc(At.I);
  if At.I < Integer(At.Seg^.Len) then Exit(True);
  Result := IsPtr(At.Seg^.Data[csNext]);
  if not Result then Exit;
  At.Seg := SegOf(At.Seg^.Data[csNext]);
  At.I := csFirst;
end;

function ChainLast(Chain: TValue; out At: TChainPos): Boolean;
begin
  At.Seg := nil;
  At.I := 0;
  Result := not ChainIsEmpty(Chain);
  if not Result then Exit;
  At.Seg := SegOf(SegOf(Chain)^.Data[csPrev]);
  At.I := Integer(At.Seg^.Len) - 1;
end;

function ChainPrev(Chain: TValue; var At: TChainPos): Boolean;
begin
  Dec(At.I);
  if At.I >= csFirst + At.Seg^.Hdr.Extra then Exit(True);
  Result := At.Seg <> SegOf(Chain);
  if not Result then Exit;
  At.Seg := SegOf(At.Seg^.Data[csPrev]);
  At.I := Integer(At.Seg^.Len) - 1;
end;

function ChainFindLast(Chain, V: TValue; out At: TChainPos): Boolean;
var S: PValueArray; I, First: Integer;
begin
  At.Seg := nil;
  At.I := 0;
  if not IsPtr(Chain) then Exit(False);
  S := SegOf(SegOf(Chain)^.Data[csPrev]);
  while True do
  begin
    First := csFirst + S^.Hdr.Extra;
    I := Integer(S^.Len) - 1;
    while (I >= First) and (S^.Data[I] <> V) do Dec(I);
    if I >= First then
    begin
      At.Seg := S;
      At.I := I;
      Exit(True);
    end;
    if S = SegOf(Chain) then Exit(False);
    S := SegOf(S^.Data[csPrev]);
  end;
end;

function ChainAt(const At: TChainPos): TValue; inline;
begin
  Result := At.Seg^.Data[At.I];
end;

procedure ChainPut(const At: TChainPos; V: TValue);
begin
  ValueArrayStore(At.Seg, At.I, V);
end;

{ the segment the value after the first Count is in, Count then the values before it there; the newest segment, with
  every value of it, when there are no more }
function FindSegment(Chain: TValue; var Count: Integer): PValueArray;
var N: Integer;
begin
  if Count < 0 then Count := 0;
  Result := SegOf(Chain);
  while True do
  begin
    N := Integer(Result^.Len) - csFirst - Result^.Hdr.Extra;
    if (Count < N) or not IsPtr(Result^.Data[csNext]) then Break;
    Dec(Count, N);
    Result := SegOf(Result^.Data[csNext]);
  end;
  if Count > N then Count := N;
end;

function ChainGet(Chain: TValue; I: Integer): TValue;
var S: PValueArray;
begin
  S := FindSegment(Chain, I);
  Result := S^.Data[csFirst + S^.Hdr.Extra + I];
end;

procedure ChainSet(Chain: TValue; I: Integer; V: TValue);
var S: PValueArray;
begin
  S := FindSegment(Chain, I);
  ValueArrayStore(S, csFirst + S^.Hdr.Extra + I, V);
end;

{ Chain ended after S's first Count values, which are more than none unless S is its oldest segment }
procedure EndChain(Chain: TValue; S: PValueArray; Count: Integer);
var I, N: Integer;
begin
  N := csFirst + S^.Hdr.Extra + Count;
  for I := N to Integer(S^.Len) - 1 do S^.Data[I] := VUndefined;
  S^.Len := N;
  S^.Data[csNext] := VUndefined;
  ValueArrayStore(SegOf(Chain), csPrev, MkPtr(S));
  if Count = 0 then
  begin
    S^.Len := csFirst;
    S^.Hdr.Extra := 0;
  end;
end;

{ EndChain, from the segment before S when it keeps no value of S }
procedure CutChain(Chain: TValue; S: PValueArray; Count: Integer);
begin
  if (Count = 0) and (S <> SegOf(Chain)) then
  begin
    S := SegOf(S^.Data[csPrev]);
    Count := Integer(S^.Len) - csFirst - S^.Hdr.Extra;
  end;
  EndChain(Chain, S, Count);
end;

procedure ChainDropLast(Chain: TValue);
var S: PValueArray;
begin
  S := SegOf(SegOf(Chain)^.Data[csPrev]);
  if Integer(S^.Len) > csFirst + S^.Hdr.Extra + 1 then
  begin
    { the segment keeps others }
    Dec(S^.Len);
    S^.Data[S^.Len] := VUndefined;
  end
  else CutChain(Chain, S, Integer(S^.Len) - csFirst - S^.Hdr.Extra - 1);
end;

procedure ChainTruncate(Chain: TValue; Count: Integer);
var S: PValueArray;
begin
  if not IsPtr(Chain) then Exit;
  S := FindSegment(Chain, Count);
  CutChain(Chain, S, Count);
end;

procedure ChainSplit(var Root: TValue; Count: Integer; out Rest: TValue);
var S, N, Tail: PValueArray; I, First, Kept: Integer;
begin
  Rest := VUndefined;
  if ChainIsEmpty(Root) then Exit;
  Kept := Count;
  S := FindSegment(Root, Kept);
  if (Kept = 0) and (S = SegOf(Root)) then
  begin
    Rest := Root;
    Root := VUndefined;
    Exit;
  end;
  First := csFirst + S^.Hdr.Extra + Kept;
  if First = Integer(S^.Len) then Exit;   { nothing after the first Count }
  if Kept > 0 then
  begin
    { the values of S after them go to a segment of their own }
    N := NewSegment(Integer(S^.Len) - First);
    Kept := Count;
    S := FindSegment(Root, Kept);   { (the collection the allocation ran can have moved it) }
    First := csFirst + S^.Hdr.Extra + Kept;
    for I := First to Integer(S^.Len) - 1 do N^.Data[csFirst + I - First] := S^.Data[I];
    N^.Len := csFirst + Integer(S^.Len) - First;
    N^.Data[csNext] := S^.Data[csNext];
    if IsPtr(N^.Data[csNext]) then ValueArrayStore(SegOf(N^.Data[csNext]), csPrev, MkPtr(N));
  end
  else N := S;
  Tail := SegOf(SegOf(Root)^.Data[csPrev]);
  if Tail = S then Tail := N;
  Rest := MkPtr(N);
  Count := Kept;
  if N = S then
  begin
    { S itself starts Rest: the chain ends at the segment before it }
    S := SegOf(S^.Data[csPrev]);
    Count := Integer(S^.Len) - csFirst - S^.Hdr.Extra;
  end;
  ValueArrayStore(N, csPrev, MkPtr(Tail));
  EndChain(Root, S, Count);
end;

end.
