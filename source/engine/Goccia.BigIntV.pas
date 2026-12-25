unit Goccia.BigIntV;
{ BigInt values: GC cells holding sign and 32-bit limbs; arithmetic through Goccia's TBigInteger. }
{$mode delphiunicode}{$H+}
{$I Goccia.Checks.inc}
{$MINFPCONSTPREC 64}
{$POINTERMATH ON}
{$Q-}{$R-}

interface

uses
  SysUtils, Math, Goccia.BigInteger, Goccia.Core;

const
  ckBigInt = 9;

type
  PBigCell = ^TBigCell;
  TBigCell = packed record
    Hdr: TCellHeader;
    Count: Int32;
    Negative: Int32;
    Limbs: array[0..0] of Cardinal;
  end;

function IsBigInt(V: TValue): Boolean; inline;
function BigToValue(const B: TBigInteger; Permanent: Boolean = False): TValue;
function ValueToBig(V: TValue): TBigInteger;
function BigToString(V: TValue; Radix: Integer = 10): UnicodeString;
function BigCompare(A, B: TValue): Integer;
function BigEquals(A, B: TValue): Boolean;
function BigIsZero(V: TValue): Boolean;
{ a hash of V's value: equal BigInts (BigEquals) hash alike, whatever limbs above the value's highest set one their
  cells hold }
function BigHash(V: TValue): UInt32;

implementation

function IsBigInt(V: TValue): Boolean; inline;
begin
  Result := ((V shr 48) = TAG_PTR_HI) and (PCell(PtrUInt(V and PTR_MASK))^.Kind = ckBigInt);
end;

function BigToValue(const B: TBigInteger; Permanent: Boolean): TValue;
var C: PBigCell; N, I: Integer; Size: SizeInt;
begin
  N := B.LimbCount;
  Size := SizeOf(TBigCell) - SizeOf(Cardinal) + Max(N, 1) * SizeOf(Cardinal);
  if Permanent then
  begin
    Size := (Size + 7) and not 7;
    C := GetMem(Size);
    HeapNativeCharge(Size + NATIVE_BLOCK_OVERHEAD, True);
    C^.Hdr.Size := Size;
    C^.Hdr.Kind := ckBigInt;
    C^.Hdr.Flags := cfPermanent or cfOld;
    C^.Hdr.Extra := 0;
    AddPermanentCell(C);
  end
  else
    C := PBigCell(AllocCell(Size, ckBigInt));
  C^.Count := N;
  C^.Negative := Ord(B.IsNegative);
  for I := 0 to N - 1 do C^.Limbs[I] := B.LimbAt(I);
  Result := MkPtr(C);
end;

function ValueToBig(V: TValue): TBigInteger;
var C: PBigCell; L: TLimbArray; I: Integer;
begin
  C := PBigCell(PtrOf(V));
  SetLength(L, C^.Count);
  for I := 0 to C^.Count - 1 do L[I] := C^.Limbs[I];
  Result := TBigInteger.FromLimbs(L, C^.Negative <> 0);
end;

function BigToString(V: TValue; Radix: Integer): UnicodeString;
begin
  if Radix = 10 then Result := ValueToBig(V).ToString else Result := ValueToBig(V).ToRadixString(Radix);
end;

function BigCompare(A, B: TValue): Integer;
begin
  Result := ValueToBig(A).Compare(ValueToBig(B));
end;

function BigEquals(A, B: TValue): Boolean;
begin
  Result := BigCompare(A, B) = 0;
end;

function BigIsZero(V: TValue): Boolean;
begin
  Result := PBigCell(PtrOf(V))^.Count = 0;
end;

function BigHash(V: TValue): UInt32;
var C: PBigCell; N, I: Integer; H: QWord;
begin
  C := PBigCell(PtrOf(V));
  { the value's limbs: a cell may keep zero limbs above its highest set one, which BigEquals ignores }
  N := C^.Count;
  while (N > 0) and (C^.Limbs[N - 1] = 0) do Dec(N);
  { the seed holds the limb count and the sign (a zero's sign is ignored, as BigEquals ignores it, though a cell read
    from a heap snapshot can carry one), so x and x shifted by whole limbs, or -x and a value whose low bit differs,
    start apart; mixed before each limb, so zero limbs move the hash too }
  H := (QWord(N) * 2 + 1) * QWord($9E3779B97F4A7C15);
  if (N > 0) and (C^.Negative <> 0) then H := (H xor 1) * QWord($9E3779B97F4A7C15);
  for I := 0 to N - 1 do
    H := (H xor C^.Limbs[I]) * QWord($9E3779B97F4A7C15);
  Result := UInt32(H shr 32);
end;

end.
