unit Goccia.Builtins4;
{ The remaining standard library the tooling bundles reach: number formatting, Math, URI coding,
  Date setters, eval, and a JS prelude for the parts that compose existing built-ins. }
{$mode delphiunicode}{$H+}
{$I Goccia.Checks.inc}
{$MINFPCONSTPREC 64}
{$POINTERMATH ON}
{$Q-}{$R-}

interface

procedure InitBuiltins4;

implementation

uses
  SysUtils, Math, DateUtils, Goccia.BigInteger, Goccia.Core, Goccia.Instructions, Goccia.VM, Goccia.Builtins, Goccia.Eval, Goccia.Snapshot, Goccia.Compiler,
  Goccia.FdLibm,
  Goccia.NumberBits, Goccia.ThreadState;

type
  TArgs = PValue;

threadvar
  Scratch: TValue;

function Arg(Args: TArgs; Argc, I: Integer): TValue; inline;
begin
  if I <= Argc then Result := Args[I] else Result := VUndefined;
end;

function NumArg(Args: TArgs; Argc, I: Integer; var D: Double): Boolean;
begin
  Result := ToNumberV(Arg(Args, Argc, I), D);
end;

function ThisNumber(Args: TArgs; var D: Double): Boolean;
begin
  if IsNumber(Args[0]) then begin D := NumOf(Args[0]); Exit(True); end;
  if IsObject(Args[0]) and (ObjOf(Args[0])^.OKind = okNumber) then begin D := NumOf(ObjOf(Args[0])^.Aux1); Exit(True); end;
  Result := ThrowTypeError('Number.prototype method called on incompatible receiver');
end;

{ ---------------- Number.prototype.toExponential ---------------- }

{ decimal digits and exponent of |D|: D = 0.d1d2... x 10^(E+1), digits from the shortest round trip }
procedure ShortestDigits(D: Double; out Digits: UnicodeString; out E: Integer);
var S: UnicodeString; P, I, Exp10, DotPos: Integer; Mant: UnicodeString;
begin
  S := StrToUnicode(StrOf(NumberToStr(Abs(D))));
  Exp10 := 0;
  P := Pos('e', S);
  if P > 0 then
  begin
    Exp10 := StrToInt(string(Copy(S, P + 1, MaxInt)));
    Mant := Copy(S, 1, P - 1);
  end
  else Mant := S;
  DotPos := Pos('.', Mant);
  if DotPos = 0 then DotPos := Length(Mant) + 1
  else Delete(Mant, DotPos, 1);
  { strip leading zeros, moving the point }
  I := 1;
  while (I < Length(Mant)) and (Mant[I] = '0') do Inc(I);
  Digits := Copy(Mant, I, MaxInt);
  E := DotPos - 1 - I + Exp10;   { exponent of the first digit }
  while (Length(Digits) > 1) and (Digits[Length(Digits)] = '0') do Delete(Digits, Length(Digits), 1);
end;

{ the exact decimal expansion of D > 0: D = 0.Dig x 10^(E+1), so Dig[1] is the 10^E digit }
procedure ExactDecimal(D: Double; out Dig: string; out E: Integer);
var Bits: QWord; BE: Integer; M: Int64; N: TBigInteger;
begin
  Bits := PQWord(@D)^;
  BE := Integer((Bits shr 52) and $7FF);
  M := Int64(Bits and ((QWord(1) shl 52) - 1));
  if BE = 0 then BE := -1074 else begin M := M or (Int64(1) shl 52); BE := BE - 1075; end;
  if BE >= 0 then
  begin
    N := TBigInteger.FromInt64(M).Multiply(TBigInteger.FromInt64(2).Power(TBigInteger.FromInt64(BE)));
    Dig := N.ToString;
    E := Length(Dig) - 1;
  end
  else
  begin
    N := TBigInteger.FromInt64(M).Multiply(TBigInteger.FromInt64(5).Power(TBigInteger.FromInt64(-BE)));
    Dig := N.ToString;
    E := Length(Dig) - 1 + BE;
  end;
  while (Length(Dig) > 1) and (Dig[Length(Dig)] = '0') do Delete(Dig, Length(Dig), 1);
end;

{ the first Keep digits of Dig rounded half up (the larger n on a tie); Carry when it became 10..0 }
function RoundDigits(const Dig: string; Keep: Integer; out Carry: Boolean): string;
var I: Integer; Up: Boolean;
begin
  Carry := False;
  if Keep <= 0 then
  begin
    { everything is below the kept place: 1 at that place or nothing }
    Carry := (Keep = 0) and (Dig[1] >= '5');
    Exit('');
  end;
  if Keep >= Length(Dig) then Exit(Dig + StringOfChar('0', Keep - Length(Dig)));
  Result := Copy(Dig, 1, Keep);
  Up := Dig[Keep + 1] >= '5';
  if not Up then Exit;
  I := Keep;
  while (I >= 1) and (Result[I] = '9') do begin Result[I] := '0'; Dec(I); end;
  if I >= 1 then Result[I] := Chr(Ord(Result[I]) + 1)
  else begin Result := '1' + Result; Carry := True; end;
end;

function NumProto_ToExponential(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var D, FD: Double; F, E: Integer; Digits: UnicodeString; S, Sign, ExpStr: UnicodeString; Dig, R: string; Carry: Boolean;
begin
  if not ThisNumber(Args, D) then Exit(False);
  if Arg(Args, Argc, 1) = VUndefined then F := -1
  else
  begin
    if not NumArg(Args, Argc, 1, FD) then Exit(False);
    if IsNaN(FD) then FD := 0;
    if Abs(FD) > 1000 then F := 1000 else F := Trunc(FD);   { ToIntegerOrInfinity; anything past 100 is a RangeError }
    if F = -1 then F := -2;
  end;
  if IsNaN(D) or IsInfinite(D) then begin Res := NumberToStr(D); Exit(True); end;
  if (F <> -1) and ((F < 0) or (F > 100)) then Exit(ThrowError('RangeError', 'toExponential() argument must be between 0 and 100'));
  Sign := '';
  if D < 0 then begin Sign := '-'; D := -D; end;
  if D = 0 then
  begin
    S := '0';
    if F > 0 then S := S + '.' + StringOfChar('0', F);
    Res := StrFromUnicode(Sign + S + 'e+0');
    Exit(True);
  end;
  if F = -1 then
  begin
    ShortestDigits(D, Digits, E);
    S := Digits[1];
    if Length(Digits) > 1 then S := S + '.' + Copy(Digits, 2, MaxInt);
  end
  else
  begin
    ExactDecimal(D, Dig, E);
    R := RoundDigits(Dig, F + 1, Carry);
    if Carry then begin Inc(E); R := Copy(R, 1, F + 1); end;
    S := UnicodeString(R[1]);
    if F > 0 then S := S + '.' + UnicodeString(Copy(R, 2, MaxInt));
  end;
  if E < 0 then ExpStr := 'e-' + UnicodeString(IntToStr(-E)) else ExpStr := 'e+' + UnicodeString(IntToStr(E));
  Res := StrFromUnicode(Sign + S + ExpStr);
  Result := True;
end;

{ Number.prototype.toFixed: round(x * 10^f) from the exact expansion }
function NumProto_ToFixed4(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var D, FD: Double; F, E, Keep: Integer; Dig, N: string; Carry: Boolean; Sign: UnicodeString;
begin
  if not ThisNumber(Args, D) then Exit(False);
  FD := 0;
  if Arg(Args, Argc, 1) <> VUndefined then
    if not NumArg(Args, Argc, 1, FD) then Exit(False);
  if IsNaN(FD) then FD := 0;
  if Abs(FD) > 1000 then F := 1000 else F := Trunc(FD);
  if (F < 0) or (F > 100) then Exit(ThrowError('RangeError', 'toFixed() digits argument must be between 0 and 100'));
  if IsNaN(D) or IsInfinite(D) or (Abs(D) >= 1e21) then begin Res := NumberToStr(D); Exit(True); end;
  Sign := '';
  if D < 0 then begin Sign := '-'; D := -D; end;
  if D = 0 then N := '0'
  else
  begin
    ExactDecimal(D, Dig, E);
    Keep := E + 1 + F;   { digits of round(x * 10^f) }
    N := RoundDigits(Dig, Keep, Carry);
    if Keep <= 0 then
    begin
      if Carry then N := '1' else N := '0';
    end;
  end;
  if Length(N) <= F then N := StringOfChar('0', F + 1 - Length(N)) + N;
  if F > 0 then N := Copy(N, 1, Length(N) - F) + '.' + Copy(N, Length(N) - F + 1, F);
  Res := StrFromUnicode(Sign + UnicodeString(N));
  Result := True;
end;

{ 21.1.3.5 Number.prototype.toPrecision }
function NumProto_ToPrecision(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var D, PD: Double; P, E: Integer; Dig, M: string; Carry: Boolean; Sign, S: UnicodeString;
begin
  if not ThisNumber(Args, D) then Exit(False);
  if Arg(Args, Argc, 1) = VUndefined then begin Res := NumberToStr(D); Exit(True); end;
  if not NumArg(Args, Argc, 1, PD) then Exit(False);
  if IsNaN(PD) then PD := 0;
  if Abs(PD) > 1000 then P := 1000 else P := Trunc(PD);
  if IsNaN(D) or IsInfinite(D) then begin Res := NumberToStr(D); Exit(True); end;
  if (P < 1) or (P > 100) then Exit(ThrowError('RangeError', 'toPrecision() argument must be between 1 and 100'));
  Sign := '';
  if D < 0 then begin Sign := '-'; D := -D; end;
  if D = 0 then
  begin
    M := StringOfChar('0', P);
    E := 0;
  end
  else
  begin
    ExactDecimal(D, Dig, E);
    M := RoundDigits(Dig, P, Carry);
    if Carry then begin Inc(E); M := Copy(M, 1, P); end;
  end;
  if (E < -6) or (E >= P) then
  begin
    S := UnicodeString(M[1]);
    if P > 1 then S := S + '.' + UnicodeString(Copy(M, 2, MaxInt));
    if E < 0 then S := S + 'e-' + UnicodeString(IntToStr(-E)) else S := S + 'e+' + UnicodeString(IntToStr(E));
  end
  else if E = P - 1 then S := UnicodeString(M)
  else if E >= 0 then S := UnicodeString(Copy(M, 1, E + 1) + '.' + Copy(M, E + 2, MaxInt))
  else S := '0.' + UnicodeString(StringOfChar('0', -(E + 1)) + M);
  Res := StrFromUnicode(Sign + S);
  Result := True;
end;

{ ---------------- Number.prototype.toString(radix) ---------------- }

const
  RadixDigitChars: string = '0123456789abcdefghijklmnopqrstuvwxyz';
  { 2^53: every integer below it is a Double, and so is every remainder of dividing one by a radix }
  ExactIntegerLimit = 9007199254740992.0;
  { the limbs of a natural number the shortest-digits conversion holds. Its largest value is a subnormal's scale,
    2^1075, times the radix once more while Point settles and again while a digit is made, under 1086 bits; a value
    past 2^52 is f x 2^(e+2) with e <= 971 and its scale 4 x radix^n below 2^1033. 40 limbs are 1280 bits. }
  RadixNatLimbs = 40;
  { digits ShortestRadixDigits makes: each digit multiplies the lower half-gap by the radix, and the last digit
    comes once the half-gap reaches the remainder's scale, which starts at most 2^55 x radix above it; in radix 3
    that is at most 37 digits }
  RadixDigitsMax = 64;
  { the longest text: -5e-324 in radix 2 is "-0.", 1073 zeros and "1"; PowerOfTwoRadixText starts in the middle }
  RadixTextMax = 2200;

type
  { a natural number as 32-bit limbs, least significant first; Count limbs are in use, none for zero. Not
    TBigInteger, which allocates its limbs on the heap at almost every operation: a conversion makes a few
    operations per digit, and its numbers have a fixed bound (RadixNatLimbs), so these live on the stack. }
  TRadixNat = record
    Count: Integer;
    Limbs: array[0..RadixNatLimbs - 1] of LongWord;
  end;

  { the text of a number, Chars[First] to Chars[First + Count - 1], with a free place before it for a sign }
  TRadixText = record
    First, Count: Integer;
    Chars: array[0..RadixTextMax - 1] of Char;
  end;

procedure NatSet(out A: TRadixNat; V: QWord);
begin
  A.Count := 0;
  while V <> 0 do
  begin
    A.Limbs[A.Count] := LongWord(V);
    V := V shr 32;
    Inc(A.Count);
  end;
end;

{ Copy := A, the limbs in use only }
procedure NatCopy(const A: TRadixNat; out Copy: TRadixNat);
var I: Integer;
begin
  Copy.Count := A.Count;
  for I := 0 to A.Count - 1 do Copy.Limbs[I] := A.Limbs[I];
end;

procedure NatShiftLeft(var A: TRadixNat; Bits: Integer);
var Words, Rest, I: Integer; Carry, Next: LongWord;
begin
  if A.Count = 0 then Exit;
  Words := Bits shr 5;
  Rest := Bits and 31;
  if Rest <> 0 then
  begin
    Carry := 0;
    for I := 0 to A.Count - 1 do
    begin
      Next := A.Limbs[I] shr (32 - Rest);
      A.Limbs[I] := (A.Limbs[I] shl Rest) or Carry;
      Carry := Next;
    end;
    if Carry <> 0 then
    begin
      A.Limbs[A.Count] := Carry;
      Inc(A.Count);
    end;
  end;
  if Words <> 0 then
  begin
    for I := A.Count - 1 downto 0 do A.Limbs[I + Words] := A.Limbs[I];
    for I := 0 to Words - 1 do A.Limbs[I] := 0;
    Inc(A.Count, Words);
  end;
end;

procedure NatMultiplySmall(var A: TRadixNat; M: LongWord);
var I: Integer; Product, Carry: QWord;
begin
  if M = 0 then
  begin
    A.Count := 0;
    Exit;
  end;
  Carry := 0;
  for I := 0 to A.Count - 1 do
  begin
    Product := QWord(A.Limbs[I]) * M + Carry;
    A.Limbs[I] := LongWord(Product);
    Carry := Product shr 32;
  end;
  if Carry <> 0 then
  begin
    A.Limbs[A.Count] := LongWord(Carry);
    Inc(A.Count);
  end;
end;

{ A x Radix^Exponent, in steps of the largest power of the radix that fits a limb }
procedure NatMultiplyPower(var A: TRadixNat; Radix: LongWord; Exponent: Integer);
var Step: LongWord; StepExponent, I: Integer;
begin
  Step := Radix;
  StepExponent := 1;
  while QWord(Step) * Radix <= High(LongWord) do
  begin
    Step := Step * Radix;
    Inc(StepExponent);
  end;
  while Exponent >= StepExponent do
  begin
    NatMultiplySmall(A, Step);
    Dec(Exponent, StepExponent);
  end;
  for I := 1 to Exponent do NatMultiplySmall(A, Radix);
end;

function NatCompare(const A, B: TRadixNat): Integer;
var I: Integer;
begin
  if A.Count <> B.Count then
  begin
    if A.Count < B.Count then Exit(-1);
    Exit(1);
  end;
  for I := A.Count - 1 downto 0 do
    if A.Limbs[I] <> B.Limbs[I] then
    begin
      if A.Limbs[I] < B.Limbs[I] then Exit(-1);
      Exit(1);
    end;
  Result := 0;
end;

{ Sum := A + B; Sum is neither A nor B }
procedure NatAdd(const A, B: TRadixNat; out Sum: TRadixNat);
var I, Longest: Integer; Acc: QWord;
begin
  if A.Count > B.Count then Longest := A.Count else Longest := B.Count;
  Acc := 0;
  for I := 0 to Longest - 1 do
  begin
    if I < A.Count then Acc := Acc + A.Limbs[I];
    if I < B.Count then Acc := Acc + B.Limbs[I];
    Sum.Limbs[I] := LongWord(Acc);
    Acc := Acc shr 32;
  end;
  Sum.Count := Longest;
  if Acc <> 0 then
  begin
    Sum.Limbs[Longest] := LongWord(Acc);
    Inc(Sum.Count);
  end;
end;

{ A := A - B, for A >= B }
procedure NatSubtract(var A: TRadixNat; const B: TRadixNat);
var I: Integer; Acc: Int64; Borrow: Integer;
begin
  Borrow := 0;
  for I := 0 to A.Count - 1 do
  begin
    Acc := Int64(A.Limbs[I]) - Borrow;
    if I < B.Count then Acc := Acc - B.Limbs[I];
    if Acc < 0 then
    begin
      Acc := Acc + (Int64(1) shl 32);
      Borrow := 1;
    end
    else Borrow := 0;
    A.Limbs[I] := LongWord(Acc);
  end;
  while (A.Count > 0) and (A.Limbs[A.Count - 1] = 0) do Dec(A.Count);
end;

{ A + B reaches C: A + B >= C when Inclusive, else A + B > C }
function NatSumReaches(const A, B, C: TRadixNat; Inclusive: Boolean): Boolean;
var Sum: TRadixNat; Order: Integer;
begin
  NatAdd(A, B, Sum);
  Order := NatCompare(Sum, C);
  Result := (Order > 0) or (Inclusive and (Order = 0));
end;

{ the limb at Index, 0 past either end }
function NatLimb(const A: TRadixNat; Index: Integer): Double; inline;
begin
  if (Index < 0) or (Index >= A.Count) then Result := 0 else Result := A.Limbs[Index];
end;

{ the quotient A div S, which is below 36, leaving A mod S in A. The first guess divides the leading three limbs of
  A by the leading two of S, aligned on S's top limb: dropping the rest moves each by under one part in 2^32 of
  itself, so the guess is off by at most one either way, and the subtraction settles it. }
function NatDivideDigit(var A: TRadixNat; const S: TRadixNat): Integer;
const LimbScale = 4294967296.0;
var Top: Integer; Lead, Divisor: Double; Product: TRadixNat;
begin
  if NatCompare(A, S) < 0 then Exit(0);
  Top := S.Count - 1;
  Lead := (NatLimb(A, Top + 1) * LimbScale + NatLimb(A, Top)) * LimbScale + NatLimb(A, Top - 1);
  Divisor := NatLimb(S, Top) * LimbScale + NatLimb(S, Top - 1);
  Result := Trunc(Lead / Divisor);
  NatCopy(S, Product);
  NatMultiplySmall(Product, LongWord(Result));
  while NatCompare(Product, A) > 0 do
  begin
    Dec(Result);
    NatSubtract(Product, S);
  end;
  NatSubtract(A, Product);
  while NatCompare(A, S) >= 0 do
  begin
    Inc(Result);
    NatSubtract(A, S);
  end;
end;

{ ES2026 §6.1.6.1.20 Number::toString(x, radix) step 5, with Note 2's choice among the possible last digits: the
  fewest digits s whose value s x radix^(n - k) rounds to X (to nearest, ties to even, as the conversion to a Number
  does), the closest such value to X, and an even s when two are equally close. X is finite and above zero. Digits
  receives the k digits of s and Point is n.
  This is Steele and White's free-format algorithm with exact arithmetic, as Burger and Dybvig give it ("Printing
  Floating-Point Numbers Quickly and Accurately", PLDI 1996): R / S is what is left to print, MMinus / S and
  MPlus / S the distances from X down and up to the ends of the interval of values that round to X, each scaled
  by radix^(Point - digits made). }
procedure ShortestRadixDigits(X: Double; Radix: Integer; out Digits: array of Char; out Count, Point: Integer);
var Bits, Mantissa: QWord; BiasedExponent, Exponent, Digit, Order: Integer;
  Inclusive, UnequalGaps, LowEnough, HighEnough, SumOdd: Boolean;
  R, S, MPlus, MMinus, Lifted: TRadixNat;
begin
  Bits := PQWord(@X)^;
  BiasedExponent := Integer((Bits shr 52) and $7FF);
  Mantissa := Bits and ((QWord(1) shl 52) - 1);
  if BiasedExponent = 0 then Exponent := -1074
  else
  begin
    Mantissa := Mantissa or (QWord(1) shl 52);
    Exponent := BiasedExponent - 1075;
  end;
  { X = Mantissa x 2^Exponent. A value exactly halfway to a neighbour rounds to X when Mantissa is even. }
  Inclusive := not Odd(Mantissa);
  { the gap below a power of two is half the gap above it, except below the smallest normal, where both are 2^-1074 }
  UnequalGaps := (Mantissa = QWord(1) shl 52) and (BiasedExponent > 1);
  if Exponent >= 0 then
  begin
    NatSet(R, Mantissa);
    NatShiftLeft(R, Exponent + 1 + Ord(UnequalGaps));
    NatSet(S, QWord(2) shl Ord(UnequalGaps));
    NatSet(MMinus, 1);
    NatShiftLeft(MMinus, Exponent);
    NatSet(MPlus, 1);
    NatShiftLeft(MPlus, Exponent + Ord(UnequalGaps));
  end
  else
  begin
    NatSet(R, Mantissa shl (1 + Ord(UnequalGaps)));
    NatSet(S, 1);
    NatShiftLeft(S, 1 - Exponent + Ord(UnequalGaps));
    NatSet(MMinus, 1);
    NatSet(MPlus, 1 + Ord(UnequalGaps));
  end;
  { Point starts as the n with radix^(n - 1) <= X < radix^n, so the first digit is not 0: estimated from the
    logarithm, then settled exactly. (Burger and Dybvig place it by the interval's top instead, which avoids a carry
    but, when the top reaches a power of the radix above X, leaves out the closer one-digit values below it; only a
    subnormal with a mantissa of a few bits has so wide an interval.) }
  Point := Trunc(DCeil(Ln(X) / Ln(Radix) - 1e-9));
  if Point >= 0 then NatMultiplyPower(S, Radix, Point)
  else
  begin
    NatMultiplyPower(R, Radix, -Point);
    NatMultiplyPower(MPlus, Radix, -Point);
    NatMultiplyPower(MMinus, Radix, -Point);
  end;
  while NatCompare(R, S) >= 0 do
  begin
    NatMultiplySmall(S, Radix);
    Inc(Point);
  end;
  while True do
  begin
    NatCopy(R, Lifted);
    NatMultiplySmall(Lifted, Radix);
    if NatCompare(Lifted, S) >= 0 then Break;
    NatMultiplySmall(R, Radix);
    NatMultiplySmall(MPlus, Radix);
    NatMultiplySmall(MMinus, Radix);
    Dec(Point);
  end;
  Count := 0;
  SumOdd := False;
  repeat
    NatMultiplySmall(R, Radix);
    NatMultiplySmall(MPlus, Radix);
    NatMultiplySmall(MMinus, Radix);
    Digit := NatDivideDigit(R, S);
    { LowEnough: the digits so far, ending in Digit, are a value within the interval; HighEnough: ending in
      Digit + 1, they are }
    Order := NatCompare(R, MMinus);
    LowEnough := (Order < 0) or (Inclusive and (Order = 0));
    HighEnough := NatSumReaches(R, MPlus, S, Inclusive);
    if LowEnough and HighEnough then
    begin
      { both read back to X: the closer, or on a tie the even s. In an odd radix s is even when its digit sum is;
        in an even radix, when its last digit is. }
      NatCopy(R, Lifted);
      NatShiftLeft(Lifted, 1);
      Order := NatCompare(Lifted, S);
      if (Order > 0) or ((Order = 0) and (Odd(Digit) <> (Odd(Radix) and SumOdd))) then Inc(Digit);
    end
    else if HighEnough then Inc(Digit);
    { Digit + 1 reaches the radix only as the first digit, and the value is then radix^Point: at a later digit the
      previous one, rounded up, would have been within the interval and ended the digits }
    if Digit = Radix then
    begin
      Digit := 1;
      Inc(Point);
    end;
    Digits[Count] := RadixDigitChars[Digit + 1];
    Inc(Count);
    { only an even radix has ties on the numbers that come here (2^53 and up, and below 2^-68: in an odd radix a tie
      needs X to be an odd multiple of 1/2); the digit sum is kept so the routine is the whole rule for any X }
    if Odd(Digit) then SumOdd := not SumOdd;
  until LowEnough or HighEnough;
end;

{ the text of |X| in a radix that is not a power of two, for X that is not an integer below 2^53 }
procedure ShortestRadixText(X: Double; Radix: Integer; var Text: TRadixText);
var Digits: array[0..RadixDigitsMax - 1] of Char; Count, Point, I, At: Integer;
begin
  ShortestRadixDigits(X, Radix, Digits, Count, Point);
  { ES2026 §6.1.6.1.20 step 6: radix 10 alone uses an exponent }
  Text.First := 1;
  At := 0;
  if Point >= Count then
  begin
    for I := 0 to Count - 1 do Text.Chars[1 + I] := Digits[I];
    for I := Count to Point - 1 do Text.Chars[1 + I] := '0';
    At := Point;
  end
  else if Point > 0 then
  begin
    for I := 0 to Point - 1 do Text.Chars[1 + I] := Digits[I];
    Text.Chars[1 + Point] := '.';
    for I := Point to Count - 1 do Text.Chars[2 + I] := Digits[I];
    At := Count + 1;
  end
  else
  begin
    Text.Chars[1] := '0';
    Text.Chars[2] := '.';
    for I := 1 to -Point do Text.Chars[2 + I] := '0';
    At := 2 - Point;
    for I := 0 to Count - 1 do Text.Chars[1 + At + I] := Digits[I];
    Inc(At, Count);
  end;
  Text.Count := At;
end;

{ the digits of an integer below 2^53, which are exact and so the fewest, ending before Text.Chars[EndPlace] }
procedure IntegerRadixText(N: QWord; Radix, EndPlace: Integer; var Text: TRadixText);
begin
  Text.First := EndPlace;
  repeat
    Dec(Text.First);
    Text.Chars[Text.First] := RadixDigitChars[N mod QWord(Radix) + 1];
    N := N div QWord(Radix);
  until N = 0;
  Text.Count := EndPlace - Text.First;
end;

type
  { an unsigned 128-bit number, for TryFractionRadixText }
  TRadixWide = record
    Lo, Hi: QWord;
  end;

procedure WideMultiplySmall(var A: TRadixWide; M: QWord); inline;
var Low, Middle: QWord;
begin
  Low := (A.Lo and $FFFFFFFF) * M;
  Middle := (A.Lo shr 32) * M + (Low shr 32);
  A.Lo := (Middle shl 32) or (Low and $FFFFFFFF);
  A.Hi := A.Hi * M + (Middle shr 32);
end;

function WideCompare(const A, B: TRadixWide): Integer; inline;
begin
  if A.Hi <> B.Hi then
  begin
    if A.Hi < B.Hi then Exit(-1);
    Exit(1);
  end;
  if A.Lo <> B.Lo then
  begin
    if A.Lo < B.Lo then Exit(-1);
    Exit(1);
  end;
  Result := 0;
end;

function WideAdd(const A, B: TRadixWide): TRadixWide; inline;
begin
  Result.Lo := A.Lo + B.Lo;
  Result.Hi := A.Hi + B.Hi + Ord(Result.Lo < A.Lo);
end;

function WidePower(Bit: Integer): TRadixWide; inline;
begin
  Result.Lo := 0;
  Result.Hi := 0;
  if Bit >= 64 then Result.Hi := QWord(1) shl (Bit - 64) else Result.Lo := QWord(1) shl Bit;
end;

{ Text.Chars[Last + 1] := Digit, the digit TryFractionRadixText decided on. Only the first digit can carry (Digit is
  the radix): X then rounds to radix^-Z, where Z counts the zeros written after the point, so the 1 replaces the
  last of them. With an integer part it cannot carry, since the next integer lies a whole gap from X, and below 1 it
  cannot reach 1, which is a Double of its own. }
procedure PutFractionDigit(var Text: TRadixText; var Last: Integer; var SumOdd: Boolean;
  Digit, Radix: Integer); inline;
begin
  if Digit = Radix then
  begin
    Dec(Last);
    Digit := 1;
  end;
  Inc(Last);
  Text.Chars[Last] := RadixDigitChars[Digit + 1];
  if Odd(Digit) then SumOdd := not SumOdd;
end;

{ the shortest digits of X below 2^53 with a fraction and an exponent of at least -120 (X at least 2^-68, which
  takes in all of Math.random's values in practice). Below 2^53 the integer digits are X's own: a value with fewer
  digits is a multiple of the radix, at least X's gap from X, and the values that round to X lie within half the
  gap. So this is ShortestRadixDigits on the fraction, after the integer part: the fraction is exactly an integer
  over 2^-Exponent, so the scale S is a power of two and a digit is a shift. S times the radix stays below 2^64 while
  S is at most 2^58 (an exponent of -57 and above, -56 below a power of two), and below 2^128 for the rest.
  ShortestRadixDigits and the two loops here are one algorithm: a change to the end test, the tie rule or the carry
  in one of them goes in all three. }
function TryFractionRadixText(X: Double; Radix: Integer; var Text: TRadixText): Boolean;
const
  FractionExponentMin = -120;
  { S = 2^58 times the radix 36 is below 2^64 }
  NarrowShiftMax = 58;
  { the integer digits end before this place (an integer below 2^53 has at most 34 digits, in radix 3); the point,
    at most 43 zeros after it (2^-68 in radix 3) and RadixDigitsMax digits follow }
  PointPlace = 64;
var Bits, Mantissa, Whole, Fraction, NR, NS, NPlus, NMinus: QWord; R, S, MPlus, MMinus, Half: TRadixWide;
  Exponent, Shift, Digit, Order, Last: Integer;
  Inclusive, UnequalGaps, BelowOne, LowEnough, HighEnough, SumOdd: Boolean;
begin
  Bits := PQWord(@X)^;
  Exponent := Integer((Bits shr 52) and $7FF) - 1075;
  if Exponent < FractionExponentMin then Exit(False);
  Mantissa := (Bits and ((QWord(1) shl 52) - 1)) or (QWord(1) shl 52);
  { X has a fraction, so Exponent < 0 }
  if Exponent > -64 then
  begin
    Whole := Mantissa shr -Exponent;
    Fraction := Mantissa and ((QWord(1) shl -Exponent) - 1);
  end
  else
  begin
    Whole := 0;
    Fraction := Mantissa;
  end;
  Inclusive := not Odd(Mantissa);
  UnequalGaps := Mantissa = QWord(1) shl 52;
  { R / S is the fraction, MMinus / S and MPlus / S the half-gaps below and above X }
  Shift := 1 - Exponent + Ord(UnequalGaps);
  BelowOne := Whole = 0;
  { in an odd radix, an integer's digit sum is as odd as the integer }
  SumOdd := Odd(Whole);
  { the integer digits, then the point }
  IntegerRadixText(Whole, Radix, PointPlace, Text);
  Last := PointPlace;
  Text.Chars[Last] := '.';
  if Shift <= NarrowShiftMax then
  begin
    NS := QWord(1) shl Shift;
    NR := Fraction shl (1 + Ord(UnequalGaps));
    NMinus := 1;
    { below 1, the zeros after the point, so the first digit is not 0 (as ShortestRadixDigits places Point). With an
      integer part every digit counts, zeros too, so each is tested as the last. }
    if BelowOne then
      while NR * QWord(Radix) < NS do
      begin
        NR := NR * QWord(Radix);
        NMinus := NMinus * QWord(Radix);
        Inc(Last);
        Text.Chars[Last] := '0';
      end;
    NPlus := NMinus shl Ord(UnequalGaps);
    repeat
      NR := NR * QWord(Radix);
      NMinus := NMinus * QWord(Radix);
      if UnequalGaps then NPlus := NPlus * QWord(Radix) else NPlus := NMinus;
      Digit := Integer(NR shr Shift);
      NR := NR and (NS - 1);
      LowEnough := (NR < NMinus) or (Inclusive and (NR = NMinus));
      HighEnough := (NR + NPlus > NS) or (Inclusive and (NR + NPlus = NS));
      if LowEnough and HighEnough then
      begin
        if (2 * NR > NS) or ((2 * NR = NS) and (Odd(Digit) <> (Odd(Radix) and SumOdd))) then Inc(Digit);
      end
      else if HighEnough then Inc(Digit);
      PutFractionDigit(Text, Last, SumOdd, Digit, Radix);
    until LowEnough or HighEnough;
  end
  else
  begin
    S := WidePower(Shift);
    Half := WidePower(Shift - 1);
    R.Lo := Fraction;
    R.Hi := 0;
    WideMultiplySmall(R, QWord(2) shl Ord(UnequalGaps));
    MMinus := WidePower(0);
    if BelowOne then
      while True do
      begin
        MPlus := R;
        WideMultiplySmall(MPlus, Radix);
        if WideCompare(MPlus, S) >= 0 then Break;
        R := MPlus;
        WideMultiplySmall(MMinus, Radix);
        Inc(Last);
        Text.Chars[Last] := '0';
      end;
    MPlus := MMinus;
    if UnequalGaps then MPlus := WideAdd(MMinus, MMinus);
    repeat
      WideMultiplySmall(R, Radix);
      WideMultiplySmall(MMinus, Radix);
      if UnequalGaps then WideMultiplySmall(MPlus, Radix) else MPlus := MMinus;
      if Shift >= 64 then
      begin
        Digit := Integer(R.Hi shr (Shift - 64));
        R.Hi := R.Hi and ((QWord(1) shl (Shift - 64)) - 1);
      end
      else
      begin
        Digit := Integer((R.Hi shl (64 - Shift)) or (R.Lo shr Shift));
        R.Hi := 0;
        R.Lo := R.Lo and ((QWord(1) shl Shift) - 1);
      end;
      Order := WideCompare(R, MMinus);
      LowEnough := (Order < 0) or (Inclusive and (Order = 0));
      Order := WideCompare(WideAdd(R, MPlus), S);
      HighEnough := (Order > 0) or (Inclusive and (Order = 0));
      if LowEnough and HighEnough then
      begin
        Order := WideCompare(R, Half);
        if (Order > 0) or ((Order = 0) and (Odd(Digit) <> (Odd(Radix) and SumOdd))) then Inc(Digit);
      end
      else if HighEnough then Inc(Digit);
      PutFractionDigit(Text, Last, SumOdd, Digit, Radix);
    until LowEnough or HighEnough;
  end;
  Text.Count := Last + 1 - Text.First;
  Result := True;
end;

{ the text of |X| in a radix that is a power of two. Multiplying and dividing by such a radix is exact in Double
  arithmetic, so this writes X's whole expansion, which ends at X's lowest set bit. That expansion is the only
  shortest one: a value with fewer digits is a multiple of twice that bit, at least that bit away from X, and the
  values that round to X lie within half of X's gap, which is no larger. (V8's DoubleToRadixCString, which this
  followed, also stops once the fraction left is below half the gap and rounds up past half; in such a radix
  neither can happen before the fraction is 0.) The integer digits run back from the middle of Text, the
  fraction's forward from it. }
procedure PowerOfTwoRadixText(D: Double; Radix: Integer; var Text: TRadixText);
var IntPart, Frac_, Rem: Double; Digit, IC, FC: Integer;
begin
  IC := RadixTextMax div 2;
  FC := IC;
  IntPart := WholePart(D);
  Frac_ := D - IntPart;
  if Frac_ > 0 then
  begin
    Text.Chars[FC] := '.'; Inc(FC);
    repeat
      Frac_ := Frac_ * Radix;
      Digit := Trunc(Frac_);
      Text.Chars[FC] := RadixDigitChars[Digit + 1]; Inc(FC);
      Frac_ := Frac_ - Digit;
    until Frac_ = 0;
  end;
  { the integer digits; those below the double's precision are zeros }
  while IntPart / Radix >= ExactIntegerLimit do
  begin
    IntPart := IntPart / Radix;
    Dec(IC); Text.Chars[IC] := '0';
  end;
  repeat
    Rem := IntPart - WholePart(IntPart / Radix) * Radix;
    if Rem < 0 then Rem := Rem + Radix;
    if Rem >= Radix then Rem := Rem - Radix;
    Dec(IC); Text.Chars[IC] := RadixDigitChars[Trunc(Rem) + 1];
    IntPart := (IntPart - Rem) / Radix;
  until IntPart <= 0;
  Text.First := IC;
  Text.Count := FC - IC;
end;

{ 21.1.3.6 Number.prototype.toString(radix); radix 10 is NumberToStr, any other Number::toString(x, radix) }
function NumProto_ToString4(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var D, RD, Magnitude: Double; Radix: Integer; Text: TRadixText; P: PStr;
begin
  if not ThisNumber(Args, D) then Exit(False);
  if Arg(Args, Argc, 1) = VUndefined then RD := 10
  else
  begin
    if not NumArg(Args, Argc, 1, RD) then Exit(False);
    if IsNaN(RD) then RD := 0;
    RD := WholePart(RD);
  end;
  if (RD < 2) or (RD > 36) then Exit(ThrowError('RangeError', 'toString() radix must be between 2 and 36'));
  Radix := Trunc(RD);
  if (Radix = 10) or IsNaN(D) or IsInfinite(D) or (D = 0) then begin Res := NumberToStr(D); Exit(True); end;
  Magnitude := Abs(D);
  { Trunc, not Frac: below 2^53 it is exact, and FPC's Frac and Int reload the x87 control word on every call }
  if (Magnitude < ExactIntegerLimit) and (Trunc(Magnitude) = Magnitude) then
    IntegerRadixText(QWord(Trunc(Magnitude)), Radix, RadixTextMax, Text)
  else if (Radix and (Radix - 1)) = 0 then PowerOfTwoRadixText(Magnitude, Radix, Text)
  else if (Magnitude >= ExactIntegerLimit) or not TryFractionRadixText(Magnitude, Radix, Text) then
    ShortestRadixText(Magnitude, Radix, Text);
  { every path leaves a place before its text for the sign }
  if D < 0 then
  begin
    Dec(Text.First);
    Text.Chars[Text.First] := '-';
    Inc(Text.Count);
  end;
  P := NewString(Text.Count);
  Move(Text.Chars[Text.First], StrChars(P)[0], Text.Count * SizeOf(WideChar));
  Res := MkPtr(P);
  Result := True;
end;

{ ---------------- Boolean.prototype ---------------- }

function ThisBool(Args: TArgs; var B: TValue): Boolean;
begin
  if (Args[0] = VTrue) or (Args[0] = VFalse) then begin B := Args[0]; Exit(True); end;
  if IsObject(Args[0]) and (ObjOf(Args[0])^.OKind = okBoolean) then begin B := ObjOf(Args[0])^.Aux1; Exit(True); end;
  Result := ThrowTypeError('Boolean.prototype method called on incompatible receiver');
end;

function BoolProto_ToString(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var B: TValue;
begin
  if not ThisBool(Args, B) then Exit(False);
  if B = VTrue then Res := MkPtr(AtomOf('true')) else Res := MkPtr(AtomOf('false'));
  Result := True;
end;

function BoolProto_ValueOf(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
begin
  Result := ThisBool(Args, Res);
end;

{ ---------------- Math ---------------- }

{ fdlibm's functions (Goccia.FdLibm) and fround, the same bits on every target (ADR 0323) }
function MathFn(Args: TArgs; Argc: Integer; var Res: TValue; Which: Integer): Boolean;
var X: Double;
begin
  if not NumArg(Args, Argc, 1, X) then Exit(False);
  case Which of
    0: X := FdlibmLog1p(X);
    1: X := FdlibmExpm1(X);
    2: X := FdlibmCosh(X);
    3: X := FdlibmSinh(X);
    4: X := FdlibmTanh(X);
    5: X := FdlibmAcosh(X);
    6: X := FdlibmAsinh(X);
    7: X := FdlibmAtanh(X);
    8: X := Single(X);   { fround }
  end;
  Res := MkNumber(X);
  Result := True;
end;
function M_Log1p(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := MathFn(Args, Argc, Res, 0); end;
function M_Expm1(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := MathFn(Args, Argc, Res, 1); end;
function M_Cosh(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := MathFn(Args, Argc, Res, 2); end;
function M_Sinh(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := MathFn(Args, Argc, Res, 3); end;
function M_Tanh(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := MathFn(Args, Argc, Res, 4); end;
function M_Acosh(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := MathFn(Args, Argc, Res, 5); end;
function M_Asinh(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := MathFn(Args, Argc, Res, 6); end;
function M_Atanh(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := MathFn(Args, Argc, Res, 7); end;
function M_Fround(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := MathFn(Args, Argc, Res, 8); end;

{ Math.clamp ( value, lower, upper ) (the Math.clamp proposal, which GocciaScript ships): each converted by
  ToNumber in order; NaN in any gives NaN; lower above upper is a RangeError }
function M_Clamp(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var V, Lo, Hi: Double;
begin
  if Argc < 3 then
    Exit(ThrowTypeError('Math.clamp expects at least 3 arguments but got ' + IntToStr(Argc)));
  if not NumArg(Args, Argc, 1, V) or not NumArg(Args, Argc, 2, Lo) or not NumArg(Args, Argc, 3, Hi) then Exit(False);
  if IsNaN(V) or IsNaN(Lo) or IsNaN(Hi) then begin Res := MkNumber(NaN); Exit(True); end;
  if Lo > Hi then Exit(ThrowError('RangeError', 'Invalid range in Math.clamp'));
  if V < Lo then Res := MkNumber(Lo)
  else if V > Hi then Res := MkNumber(Hi)
  else Res := MkNumber(V);
  Result := True;
end;

function ToUint32D(D: Double): UInt32;
begin
  Result := DoubleToUint32Mod(D);
end;

function M_Imul(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var A, B: Double;
begin
  if not NumArg(Args, Argc, 1, A) then Exit(False);
  if not NumArg(Args, Argc, 2, B) then Exit(False);
  Res := MkInt(Int32(UInt32(QWord(ToUint32D(A)) * QWord(ToUint32D(B)) and $FFFFFFFF)));
  Result := True;
end;

function M_Clz32(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var A: Double; U: UInt32; N: Integer;
begin
  if not NumArg(Args, Argc, 1, A) then Exit(False);
  U := ToUint32D(A);
  N := 32;
  while U <> 0 do begin U := U shr 1; Dec(N); end;
  Res := MkInt(N);
  Result := True;
end;

{ ---------------- URI coding (ECMA-262 Encode / Decode) ---------------- }

const
  URI_POLL_UNITS = 16384;
  URI_INITIAL_CAP = 65536;
  URI_HEX: array[0..15] of WideChar = (
    '0', '1', '2', '3', '4', '5', '6', '7',
    '8', '9', 'A', 'B', 'C', 'D', 'E', 'F'
  );

function IsURIUnescaped(C: Word; KeepReserved: Boolean): Boolean; inline;
begin
  if (C >= Ord('a')) and (C <= Ord('z')) then Exit(True);
  if (C >= Ord('A')) and (C <= Ord('Z')) then Exit(True);
  if (C >= Ord('0')) and (C <= Ord('9')) then Exit(True);
  case C of
    Ord('-'), Ord('_'), Ord('.'), Ord('!'), Ord('~'), Ord('*'), Ord(''''), Ord('('), Ord(')'):
      Exit(True);
    Ord(';'), Ord('/'), Ord('?'), Ord(':'), Ord('@'), Ord('&'), Ord('='), Ord('+'), Ord('$'), Ord(','), Ord('#'):
      Exit(KeepReserved);
  end;
  Result := False;
end;

function URIEnsureCap(var Out_: UnicodeString; var Cap: Integer; Need: Int64): Boolean;
var NewCap: Int64;
begin
  if Need > MAX_STRING_LENGTH then
  begin
    Out_ := '';
    Exit(ThrowError('RangeError', 'Invalid string length'));
  end;
  if Need <= Cap then Exit(True);
  NewCap := Cap;
  if NewCap < 16 then NewCap := 16;
  while NewCap < Need do NewCap := NewCap * 2;
  if NewCap > MAX_STRING_LENGTH then NewCap := MAX_STRING_LENGTH;
  Cap := Integer(NewCap);
  SetLength(Out_, Cap);
  Result := True;
end;

function URIEncodeChars(P: PWideChar; N: Integer; KeepReserved: Boolean; var Res: TValue): Boolean;
var
  I, OutLen, OutCap, PollLeft: Integer;
  CP, C2: Cardinal;
  Out_: UnicodeString;
  B0, B1, B2, B3: Byte;
  procedure PutByte(B: Byte); inline;
  begin
    Out_[OutLen + 1] := '%';
    Out_[OutLen + 2] := URI_HEX[B shr 4];
    Out_[OutLen + 3] := URI_HEX[B and $0F];
    Inc(OutLen, 3);
  end;
begin
  if N <= 0 then begin Res := MkPtr(AtomOf('')); Exit(True); end;
  OutCap := N;
  if OutCap > URI_INITIAL_CAP then OutCap := URI_INITIAL_CAP;
  SetLength(Out_, OutCap);
  OutLen := 0;
  I := 0;
  PollLeft := URI_POLL_UNITS;
  while I < N do
  begin
    CP := Ord(P[I]);
    if (CP < 128) and IsURIUnescaped(Word(CP), KeepReserved) then
    begin
      if OutLen + 1 > OutCap then
        if not URIEnsureCap(Out_, OutCap, Int64(OutLen) + 1) then Exit(False);
      Inc(OutLen);
      Out_[OutLen] := P[I];
      Inc(I);
    end
    else
    begin
      if (CP >= $DC00) and (CP <= $DFFF) then Exit(ThrowError('URIError', 'URI malformed'));
      if (CP >= $D800) and (CP <= $DBFF) then
      begin
        if (I + 1 >= N) then Exit(ThrowError('URIError', 'URI malformed'));
        C2 := Ord(P[I + 1]);
        if (C2 < $DC00) or (C2 > $DFFF) then Exit(ThrowError('URIError', 'URI malformed'));
        CP := $10000 + ((CP - $D800) shl 10) + (C2 - $DC00);
        Inc(I, 2);
      end
      else Inc(I);

      if CP <= $7F then
      begin
        if OutLen + 3 > OutCap then
          if not URIEnsureCap(Out_, OutCap, Int64(OutLen) + 3) then Exit(False);
        PutByte(Byte(CP));
      end
      else if CP <= $7FF then
      begin
        if OutLen + 6 > OutCap then
          if not URIEnsureCap(Out_, OutCap, Int64(OutLen) + 6) then Exit(False);
        B0 := $C0 or Byte(CP shr 6);
        B1 := $80 or Byte(CP and $3F);
        PutByte(B0); PutByte(B1);
      end
      else if CP <= $FFFF then
      begin
        if OutLen + 9 > OutCap then
          if not URIEnsureCap(Out_, OutCap, Int64(OutLen) + 9) then Exit(False);
        B0 := $E0 or Byte(CP shr 12);
        B1 := $80 or Byte((CP shr 6) and $3F);
        B2 := $80 or Byte(CP and $3F);
        PutByte(B0); PutByte(B1); PutByte(B2);
      end
      else
      begin
        if OutLen + 12 > OutCap then
          if not URIEnsureCap(Out_, OutCap, Int64(OutLen) + 12) then Exit(False);
        B0 := $F0 or Byte(CP shr 18);
        B1 := $80 or Byte((CP shr 12) and $3F);
        B2 := $80 or Byte((CP shr 6) and $3F);
        B3 := $80 or Byte(CP and $3F);
        PutByte(B0); PutByte(B1); PutByte(B2); PutByte(B3);
      end;
    end;
    Dec(PollLeft);
    if PollLeft = 0 then
    begin
      PollLeft := URI_POLL_UNITS;
      if not PollDeadlineLimits then Exit(False);
    end;
  end;
  Result := StrFromWideCharsChecked(PWideChar(Out_), OutLen, Res);
end;

function HexVal(C: WideChar): Integer; inline;
begin
  case C of
    '0'..'9': Result := Ord(C) - Ord('0');
    'a'..'f': Result := Ord(C) - Ord('a') + 10;
    'A'..'F': Result := Ord(C) - Ord('A') + 10;
  else Result := -1;
  end;
end;

function IsURIReservedByte(B: Integer): Boolean; inline;
begin
  case B of
    Ord(';'), Ord('/'), Ord('?'), Ord(':'), Ord('@'), Ord('&'), Ord('='), Ord('+'), Ord('$'), Ord(','), Ord('#'):
      Result := True;
  else Result := False;
  end;
end;

{ 19.2.6.5 Decode: each escape sequence is one UTF-8 encoded code point (no overlong form, no surrogate, at most
  U+10FFFF); a single byte in Keep stays escaped }
function URIDecodeChars(P: PWideChar; Len: Integer; KeepReserved: Boolean; var Res: TValue): Boolean;
var
  I, B, N, K, Start, O, OutCap, PollLeft: Integer;
  CP: Cardinal;
  Out_: UnicodeString;
  function HexAt(Pos: Integer): Integer; inline;
  var H1, H2: Integer;
  begin
    if (Pos + 2 >= Len) or (P[Pos] <> '%') then Exit(-1);
    H1 := HexVal(P[Pos + 1]);
    H2 := HexVal(P[Pos + 2]);
    if (H1 < 0) or (H2 < 0) then Exit(-1);
    Result := (H1 shl 4) or H2;
  end;
begin
  if Len <= 0 then begin Res := MkPtr(AtomOf('')); Exit(True); end;
  OutCap := Len;
  if OutCap > URI_INITIAL_CAP then OutCap := URI_INITIAL_CAP;
  SetLength(Out_, OutCap);
  O := 0;
  I := 0;
  PollLeft := URI_POLL_UNITS;
  while I < Len do
  begin
    if P[I] <> '%' then
    begin
      if O + 1 > OutCap then
        if not URIEnsureCap(Out_, OutCap, Int64(O) + 1) then Exit(False);
      Inc(O);
      Out_[O] := P[I];
      Inc(I);
    end
    else
    begin
      Start := I;
      B := HexAt(I);
      if B < 0 then Exit(ThrowError('URIError', 'URI malformed'));
      Inc(I, 3);
      if B < $80 then
      begin
        if KeepReserved and IsURIReservedByte(B) then
        begin
          if O + 3 > OutCap then
            if not URIEnsureCap(Out_, OutCap, Int64(O) + 3) then Exit(False);
          Out_[O + 1] := P[Start];
          Out_[O + 2] := P[Start + 1];
          Out_[O + 3] := P[Start + 2];
          Inc(O, 3);
        end
        else
        begin
          if O + 1 > OutCap then
            if not URIEnsureCap(Out_, OutCap, Int64(O) + 1) then Exit(False);
          Inc(O);
          Out_[O] := WideChar(B);
        end;
      end
      else
      begin
        if (B and $E0) = $C0 then begin N := 1; CP := B and $1F; end
        else if (B and $F0) = $E0 then begin N := 2; CP := B and $0F; end
        else if (B and $F8) = $F0 then begin N := 3; CP := B and $07; end
        else Exit(ThrowError('URIError', 'URI malformed'));
        for K := 1 to N do
        begin
          B := HexAt(I);
          if (B < 0) or ((B and $C0) <> $80) then Exit(ThrowError('URIError', 'URI malformed'));
          CP := (CP shl 6) or Cardinal(B and $3F);
          Inc(I, 3);
        end;
        if ((N = 1) and (CP < $80)) or ((N = 2) and (CP < $800)) or ((N = 3) and (CP < $10000)) or
           ((CP >= $D800) and (CP <= $DFFF)) or (CP > $10FFFF) then
          Exit(ThrowError('URIError', 'URI malformed'));
        if CP < $10000 then
        begin
          if O + 1 > OutCap then
            if not URIEnsureCap(Out_, OutCap, Int64(O) + 1) then Exit(False);
          Inc(O);
          Out_[O] := WideChar(CP);
        end
        else
        begin
          if O + 2 > OutCap then
            if not URIEnsureCap(Out_, OutCap, Int64(O) + 2) then Exit(False);
          Dec(CP, $10000);
          Out_[O + 1] := WideChar($D800 + (CP shr 10));
          Out_[O + 2] := WideChar($DC00 + (CP and $3FF));
          Inc(O, 2);
        end;
      end;
    end;
    Dec(PollLeft);
    if PollLeft = 0 then
    begin
      PollLeft := URI_POLL_UNITS;
      if not PollDeadlineLimits then Exit(False);
    end;
  end;
  Result := StrFromWideCharsChecked(PWideChar(Out_), O, Res);
end;

function StrArg(Args: TArgs; Argc, I: Integer; var S: UnicodeString): Boolean;
var V: TValue;
begin
  if not ToStringV(Arg(Args, Argc, I), V) then Exit(False);
  S := StrToUnicode(StrOf(V));
  Result := True;
end;

function StrArgPStr(Args: TArgs; Argc, I: Integer; var S: PStr): Boolean;
var V: TValue;
begin
  if I <= Argc then
  begin
    if IsString(Args[I]) then begin S := StrOf(Args[I]); Exit(True); end;
    if not ToStringV(Args[I], V) then Exit(False);
    Args[I] := V;
    S := StrOf(V);
    Exit(True);
  end;
  S := AtomOf('undefined');
  Result := True;
end;

function G_EncodeURIComponent(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var S: PStr;
begin
  if not StrArgPStr(Args, Argc, 1, S) then Exit(False);
  Result := URIEncodeChars(StrChars(S), S^.Len, False, Res);
end;

function G_EncodeURI(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var S: PStr;
begin
  if not StrArgPStr(Args, Argc, 1, S) then Exit(False);
  Result := URIEncodeChars(StrChars(S), S^.Len, True, Res);
end;

function G_DecodeURIComponent(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var S: PStr;
begin
  if not StrArgPStr(Args, Argc, 1, S) then Exit(False);
  Result := URIDecodeChars(StrChars(S), S^.Len, False, Res);
end;

function G_DecodeURI(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var S: PStr;
begin
  if not StrArgPStr(Args, Argc, 1, S) then Exit(False);
  Result := URIDecodeChars(StrChars(S), S^.Len, True, Res);
end;

{ ---------------- indirect eval ---------------- }

{ a direct eval in function code: compiled against its caller's bindings (goal 4), run as their closure }
function EvalInCaller(const Src: UnicodeString; Desc: TValue; var Res: TValue): Boolean;
var T: PFuncTemplate; Err: UnicodeString; Clo: TValue; Ok: Boolean;
begin
  EvalOuterDesc := StrToUnicode(StrOf(Desc));
  try
    Ok := ParseAndCompile(Src, '<eval>', True, T, Err, 4);
  finally
    EvalOuterDesc := '';
  end;
  if not Ok then Exit(ThrowCompileError('SyntaxError', Err));
  if not MakeEvalClosure(T, Desc, Clo) then Exit(False);
  Result := CallValue(Clo, VUndefined, nil, 0, Res);
  ReleaseScriptCode(T);
end;

{ where a directive goes after a hashbang comment: past its line terminator (one is added when the comment ends
  the source) }
function AfterHashbang(var Src: UnicodeString): Integer;
begin
  Result := 1;
  while (Result <= Length(Src)) and not CharInSet(Src[Result], [#10, #13]) and (Src[Result] <> #$2028) and
        (Src[Result] <> #$2029) do Inc(Result);
  if Result > Length(Src) then Src := Src + #10;
  Inc(Result);
end;

function G_Eval(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var T: PFuncTemplate; Err, Src: UnicodeString; Clo: TValue; Goal, P: Integer;
begin
  { indirect eval, and direct eval at a non-strict Script's top level, declare globals (goal 2); other direct
    evals keep their declarations to themselves until the engine gives them their caller's scope }
  Goal := TakeEvalHint;
  { the host audits the call, direct (a hint from its call site) or indirect }
  if Goal < 0 then
  begin
    if not AuditDecision(akEval, True, 'eval', 'indirect eval is enabled') then Exit(False);
    Goal := 2;
  end
  else if not AuditDecision(akEval, True, 'eval', 'direct eval is enabled') then Exit(False);
  if not IsString(Arg(Args, Argc, 1)) then begin Res := Arg(Args, Argc, 1); Exit(True); end;
  { a description of the caller's bindings: compiled in the caller's scope (goal 4); at a non-strict Script's top
    level (goal 2) the description makes the global object its variable environment }
  if IsString(EvalDesc) then
  begin
    Src := StrToUnicode(StrOf(Args[1]));
    if Goal = 1 then
    begin
      P := 1;
      if (Length(Src) >= 2) and (Src[1] = '#') and (Src[2] = '!') then P := AfterHashbang(Src);
      Insert('"use strict";', Src, P);
    end;
    EvalStrictPrefix := Goal = 1;
    try
      Exit(EvalInCaller(Src, EvalDesc, Res));
    finally
      EvalStrictPrefix := False;
    end;
  end;
  if Goal = 1 then
  begin
    { a direct eval from strict code: strict eval code, its declarations its own }
    Src := StrToUnicode(StrOf(Args[1]));
    { after a hashbang comment, which only the very start of the source may hold }
    P := 1;
    if (Length(Src) >= 2) and (Src[1] = '#') and (Src[2] = '!') then P := AfterHashbang(Src);
    Insert('"use strict";', Src, P);
    EvalStrictPrefix := True;
    try
      if not ParseAndCompile(Src, '<eval>', True, T, Err, 0) then Exit(ThrowCompileError('SyntaxError', Err));
    finally
      EvalStrictPrefix := False;
    end;
  end
  else if not ParseAndCompile(StrToUnicode(StrOf(Args[1])), '<eval>', True, T, Err, Goal) then Exit(ThrowCompileError('SyntaxError', Err));
  if not MakeScriptClosure(T, Clo) then Exit(False);
  Result := CallValue(Clo, GlobalObj, nil, 0, Res);   { indirect eval: the global environment's this }
  ReleaseScriptCode(T);
end;

{ ---------------- Date: UTC fields, setters, parse ---------------- }

const
  okDate = 18;

function DateTimeOf(T: Double): TDateTime;
begin
  Result := UnixToDateTime(Trunc(T / 1000.0), True) + (T - Trunc(T / 1000.0) * 1000.0) / 86400000.0;
end;

function MsOf(DT: TDateTime): Double;
begin
  Result := Round((DT - UnixDateDelta) * 86400000.0);
end;

function ThisDate(Args: TArgs; var T: Double): Boolean;
begin
  if not IsObject(Args[0]) or (ObjOf(Args[0])^.OKind <> okDate) then Exit(ThrowTypeError('this is not a Date object.'));
  T := NumOf(ObjOf(Args[0])^.Aux1);
  Result := True;
end;

{ MakeDate from components; months and days may overflow, as in the spec }
function MakeTime(Y, Mo, D, H, Mi, S, Ms: Double): Double;
var YY, MM: Integer; Days: Double;
begin
  if IsNaN(Y) or IsNaN(Mo) or IsNaN(D) or IsNaN(H) or IsNaN(Mi) or IsNaN(S) or IsNaN(Ms) or
     IsInfinite(Y) or IsInfinite(Mo) or IsInfinite(D) then Exit(NaN);
  YY := Trunc(Y) + Trunc(DFloor(Trunc(Mo) / 12));
  MM := Trunc(Mo) - Trunc(DFloor(Trunc(Mo) / 12)) * 12;
  if (YY < 1) or (YY > 9999) then Exit(NaN);
  Days := EncodeDate(YY, MM + 1, 1) - UnixDateDelta + Trunc(D) - 1;
  Result := Days * 86400000.0 + Trunc(H) * 3600000.0 + Trunc(Mi) * 60000.0 + Trunc(S) * 1000.0 + Trunc(Ms);
end;

function Date_UTC(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var C: array[1..7] of Double; I: Integer;
begin
  C[1] := NaN; C[2] := 0; C[3] := 1; C[4] := 0; C[5] := 0; C[6] := 0; C[7] := 0;
  for I := 1 to 7 do
    if I <= Argc then if not NumArg(Args, Argc, I, C[I]) then Exit(False);
  if (not IsNaN(C[1])) and (Trunc(C[1]) >= 0) and (Trunc(C[1]) <= 99) then C[1] := 1900 + Trunc(C[1]);
  Res := MkNumber(MakeTime(C[1], C[2], C[3], C[4], C[5], C[6], C[7]));
  Result := True;
end;

function Date_Parse(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var S: UnicodeString; DT: TDateTime;
begin
  if not StrArg(Args, Argc, 1, S) then Exit(False);
  if TryISO8601ToDate(string(S), DT, True) then Res := MkNumber(MsOf(DT)) else Res := MkDouble(NaN);
  Result := True;
end;

{ which: 0 time, 1 ms, 2 seconds, 3 minutes, 4 hours, 5 date, 6 month, 7 full year }
function DateSet(Args: TArgs; Argc: Integer; var Res: TValue; Which: Integer): Boolean;
var T, V: Double; DT: TDateTime; Y, Mo, D, H, Mi, S, Ms: Word; C: array[0..6] of Double; I, N, K: Integer;
begin
  if not ThisDate(Args, T) then Exit(False);
  if Which = 0 then
  begin
    if not NumArg(Args, Argc, 1, V) then Exit(False);
    if IsNaN(V) or (Abs(V) > 8.64e15) then V := NaN else V := Trunc(V);
  end
  else
  begin
    if IsNaN(T) then
    begin
      if Which <> 7 then begin Res := MkDouble(NaN); Exit(True); end;
      T := 0;
    end;
    DT := DateTimeOf(T);
    DecodeDateTime(DT, Y, Mo, D, H, Mi, S, Ms);
    C[0] := Y; C[1] := Mo - 1; C[2] := D; C[3] := H; C[4] := Mi; C[5] := S; C[6] := Ms;
    { the setter's first argument and the optional ones after it, from most to least significant }
    case Which of
      1: begin I := 6; N := 1; end;
      2: begin I := 5; N := 2; end;
      3: begin I := 4; N := 3; end;
      4: begin I := 3; N := 4; end;
      5: begin I := 2; N := 1; end;
      6: begin I := 1; N := 2; end;
    else begin I := 0; N := 3; end;
    end;
    for K := 0 to N - 1 do
      if (K + 1 <= Argc) and (I + K <= 6) then
        if not NumArg(Args, Argc, K + 1, C[I + K]) then Exit(False);
    V := MakeTime(C[0], C[1], C[2], C[3], C[4], C[5], C[6]);
  end;
  ObjOf(Args[0])^.Aux1 := MkNumber(V);
  Res := MkNumber(V);
  Result := True;
end;
function Date_SetTime(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := DateSet(Args, Argc, Res, 0); end;
function Date_SetMs(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := DateSet(Args, Argc, Res, 1); end;
function Date_SetSeconds(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := DateSet(Args, Argc, Res, 2); end;
function Date_SetMinutes(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := DateSet(Args, Argc, Res, 3); end;
function Date_SetHours(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := DateSet(Args, Argc, Res, 4); end;
function Date_SetDate(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := DateSet(Args, Argc, Res, 5); end;
function Date_SetMonth(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := DateSet(Args, Argc, Res, 6); end;
function Date_SetFullYear(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := DateSet(Args, Argc, Res, 7); end;

function DateGet(Args: TArgs; var Res: TValue; Which: Integer): Boolean;
var T: Double; DT: TDateTime;
const Days: array[1..7] of UnicodeString = ('Sun', 'Mon', 'Tue', 'Wed', 'Thu', 'Fri', 'Sat');
  Months: array[1..12] of UnicodeString = ('Jan', 'Feb', 'Mar', 'Apr', 'May', 'Jun', 'Jul', 'Aug', 'Sep', 'Oct', 'Nov', 'Dec');
begin
  if not ThisDate(Args, T) then Exit(False);
  if IsNaN(T) then
  begin
    if Which >= 2 then Res := StrFromUnicode('Invalid Date') else Res := MkDouble(NaN);
    Exit(True);
  end;
  DT := DateTimeOf(T);
  case Which of
    0: Res := MkInt(DayOfWeek(DT) - 1);
    1: Res := MkInt(Trunc(T) mod 1000);
    2: Res := StrFromUnicode(Days[DayOfWeek(DT)] + ', ' + UnicodeString(FormatDateTime('dd', DT)) + ' ' +
         Months[MonthOf(DT)] + ' ' + UnicodeString(FormatDateTime('yyyy hh:nn:ss', DT)) + ' GMT');
    3: Res := StrFromUnicode(Days[DayOfWeek(DT)] + ' ' + Months[MonthOf(DT)] + ' ' +
         UnicodeString(FormatDateTime('dd yyyy', DT)));
    4: Res := StrFromUnicode(UnicodeString(FormatDateTime('hh:nn:ss', DT)) + ' GMT+0000 (Coordinated Universal Time)');
    5: Res := StrFromUnicode(Days[DayOfWeek(DT)] + ' ' + Months[MonthOf(DT)] + ' ' +
         UnicodeString(FormatDateTime('dd yyyy hh:nn:ss', DT)) + ' GMT+0000 (Coordinated Universal Time)');
  end;
  Result := True;
end;
function Date_GetUTCDay(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := DateGet(Args, Res, 0); end;
function Date_GetUTCMs(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := DateGet(Args, Res, 1); end;
function Date_ToUTCString(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := DateGet(Args, Res, 2); end;
function Date_ToDateString(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := DateGet(Args, Res, 3); end;
function Date_ToTimeString(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := DateGet(Args, Res, 4); end;
function Date_ToString(Args: TArgs; Argc: Integer; var Res: TValue): Boolean; begin Result := DateGet(Args, Res, 5); end;

const
  Prelude =
    '(function (G) {'#10 +
    '  function def(o, name, fn) { Object.defineProperty(o, name, {value: fn, writable: true, configurable: true}); }'#10 +
    '  var AP = Array.prototype, OP = Object.prototype, hasOwn = OP.hasOwnProperty;'#10 +
    '  function toInt(v) { v = +v; return v !== v ? 0 : (v < 0 ? Math.ceil(v) : Math.floor(v)); }'#10 +
    '  def(Object, "groupBy", function (it, f) { var o = Object.create(null), i = 0; for (var x of it) { var k = f(x, i++); (o[k] || (o[k] = [])).push(x); } return o; });'#10 +
    '  def(AP, "at", function (i) { var n = this.length >>> 0; i = toInt(i); if (i < 0) i += n; return i < 0 || i >= n ? undefined : this[i]; });'#10 +
    '  def(AP, "keys", function () { var a = []; for (var i = 0, n = this.length >>> 0; i < n; i++) a.push(i); return a[Symbol.iterator](); });'#10 +
    '  def(AP, "entries", function () { var a = []; for (var i = 0, n = this.length >>> 0; i < n; i++) a.push([i, this[i]]); return a[Symbol.iterator](); });'#10 +
    '  function flat(src, out, depth) { for (var i = 0, n = src.length >>> 0; i < n; i++) { if (!(i in src)) continue; var v = src[i]; if (depth > 0 && Array.isArray(v)) flat(v, out, depth - 1); else out.push(v); } return out; }'#10 +
    '  def(AP, "flat", function (d) { return flat(this, [], d === undefined ? 1 : toInt(d)); });'#10 +
    '  def(AP, "flatMap", function (f, t) { var out = []; for (var i = 0, n = this.length >>> 0; i < n; i++) { if (!(i in this)) continue; var v = f.call(t, this[i], i, this); if (Array.isArray(v)) for (var j = 0; j < v.length; j++) out.push(v[j]); else out.push(v); } return out; });'#10 +
    '  def(AP, "copyWithin", function (t, s, e) { var n = this.length >>> 0; t = toInt(t); s = toInt(s); e = e === undefined ? n : toInt(e);'#10 +
    '    if (t < 0) t = Math.max(n + t, 0); else t = Math.min(t, n); if (s < 0) s = Math.max(n + s, 0); else s = Math.min(s, n); if (e < 0) e = Math.max(n + e, 0); else e = Math.min(e, n);'#10 +
    '    var c = Math.min(e - s, n - t), tmp = this.slice(s, s + c); for (var i = 0; i < c; i++) this[t + i] = tmp[i]; return this; });'#10 +
    '  def(AP, "toReversed", function () { return this.slice().reverse(); });'#10 +
    '  def(AP, "toSorted", function (f) { return this.slice().sort(f); });'#10 +
    '  def(AP, "toSpliced", function () { var a = this.slice(); a.splice.apply(a, arguments); return a; });'#10 +
    '  def(AP, "with", function (i, v) { var a = this.slice(), n = a.length; i = toInt(i); if (i < 0) i += n; if (i < 0 || i >= n) throw new RangeError("Invalid index"); a[i] = v; return a; });'#10 +
    '  def(AP, "toLocaleString", function toLocaleString(locales = undefined, options = undefined) { var a = Object(this), n = a.length >>> 0, r = "";'#10 +
    '    for (var i = 0; i < n; i++) { if (i > 0) r += ","; var x = a[i]; if (x != null) r += String(x.toLocaleString(locales, options)); } return r; });'#10 +
    '  def(Number.prototype, "toLocaleString", function () { return String(this.valueOf()); });'#10 +
    '  Object.defineProperty(Number, "MIN_VALUE", {value: 5e-324});'#10 +
    '  ["LOG10E", Math.LOG10E || 0.4342944819032518, "LOG2E", 1.4426950408889634, "SQRT1_2", 0.7071067811865476].forEach(function (v, i, a) { if (i % 2 === 0) Object.defineProperty(Math, v, {value: a[i + 1]}); });'#10 +
    '  var SP = Set.prototype;'#10 +
    '  def(SP, "union", function (o) { var r = new Set(this); for (var x of o.keys()) r.add(x); return r; });'#10 +
    '  def(SP, "intersection", function (o) { var r = new Set(); for (var x of this) if (o.has(x)) r.add(x); return r; });'#10 +
    '  def(SP, "difference", function (o) { var r = new Set(); for (var x of this) if (!o.has(x)) r.add(x); return r; });'#10 +
    '  def(SP, "symmetricDifference", function (o) { var r = new Set(this); for (var x of o.keys()) { if (this.has(x)) r.delete(x); else r.add(x); } return r; });'#10 +
    '  def(SP, "isSubsetOf", function (o) { for (var x of this) if (!o.has(x)) return false; return true; });'#10 +
    '  def(SP, "isSupersetOf", function (o) { for (var x of o.keys()) if (!this.has(x)) return false; return true; });'#10 +
    '  def(SP, "isDisjointFrom", function (o) { for (var x of this) if (o.has(x)) return false; return true; });'#10 +
    '  ["species", "toPrimitive", "isConcatSpreadable", "match", "matchAll", "replace", "search", "split", "unscopables"].forEach(function (n) {'#10 +
    '    if (!(n in Symbol)) Object.defineProperty(Symbol, n, {value: Symbol("Symbol." + n)}); });'#10 +
    '  var R = Reflect;'#10 +
    '  def(R, "defineProperty", function (o, k, d) { try { Object.defineProperty(o, k, d); return true; } catch (e) { return false; } });'#10 +
    '  def(R, "deleteProperty", function (o, k) { return delete o[k]; });'#10 +
    '  def(R, "get", function (o, k, r) { if (r === undefined || r === o) return o[k]; for (var p = o; p; p = Object.getPrototypeOf(p)) { var d = Object.getOwnPropertyDescriptor(p, k); if (d) return d.get ? d.get.call(r) : d.value; } });'#10 +
    '  def(R, "set", function (o, k, v) { o[k] = v; return true; });'#10 +
    '  def(R, "getOwnPropertyDescriptor", Object.getOwnPropertyDescriptor);'#10 +
    '  def(R, "isExtensible", Object.isExtensible);'#10 +
    '  def(R, "preventExtensions", function (o) { Object.preventExtensions(o); return true; });'#10 +
    '  def(R, "setPrototypeOf", function (o, p) { try { Object.setPrototypeOf(o, p); return true; } catch (e) { return false; } });'#10 +
    '  Object.defineProperty(G, "NaN", {value: NaN}); Object.defineProperty(G, "Infinity", {value: Infinity}); Object.defineProperty(G, "undefined", {value: undefined});'#10 +
    '})';

procedure InitBuiltins4;
var T: PFuncTemplate; Err: UnicodeString; Clo, Fn, R: TValue;
  function Lookup(Obj: TValue; const Name: UnicodeString): TValue;
  begin
    if not IsObject(Obj) or not GetV(Obj, AtomOf(Name), Result) then Result := VUndefined;
  end;
begin
  AddRoot(@Scratch);
  Scratch := Lookup(Lookup(GlobalObj, 'Number'), 'prototype');
  DefineNative(Scratch, 'toExponential', NumProto_ToExponential, 1);
  DefineNative(Scratch, 'toFixed', NumProto_ToFixed4, 1);
  DefineNative(Scratch, 'toPrecision', NumProto_ToPrecision, 1);
  DefineNative(Scratch, 'toString', NumProto_ToString4, 1);
  { 21.1.2.12 / 21.1.2.13: Number.parseFloat and Number.parseInt are the global functions }
  Scratch := Lookup(GlobalObj, 'Number');
  DefineOwn(Scratch, AtomOf('parseFloat'), Lookup(GlobalObj, 'parseFloat'), pfHidden);
  DefineOwn(Scratch, AtomOf('parseInt'), Lookup(GlobalObj, 'parseInt'), pfHidden);
  Scratch := Lookup(Lookup(GlobalObj, 'Number'), 'prototype');
  Scratch := Lookup(Lookup(GlobalObj, 'Boolean'), 'prototype');
  DefineNative(Scratch, 'toString', BoolProto_ToString, 0);
  DefineNative(Scratch, 'valueOf', BoolProto_ValueOf, 0);
  Scratch := Lookup(GlobalObj, 'Math');
  DefineNative(Scratch, 'log1p', M_Log1p, 1);
  DefineNative(Scratch, 'expm1', M_Expm1, 1);
  DefineNative(Scratch, 'cosh', M_Cosh, 1);
  DefineNative(Scratch, 'sinh', M_Sinh, 1);
  DefineNative(Scratch, 'tanh', M_Tanh, 1);
  DefineNative(Scratch, 'acosh', M_Acosh, 1);
  DefineNative(Scratch, 'asinh', M_Asinh, 1);
  DefineNative(Scratch, 'atanh', M_Atanh, 1);
  DefineNative(Scratch, 'fround', M_Fround, 1);
  DefineNative(Scratch, 'imul', M_Imul, 2);
  DefineNative(Scratch, 'clz32', M_Clz32, 1);
  DefineNative(Scratch, 'clamp', M_Clamp, 3);
  DefineNative(GlobalObj, 'encodeURIComponent', G_EncodeURIComponent, 1);
  DefineNative(GlobalObj, 'encodeURI', G_EncodeURI, 1);
  DefineNative(GlobalObj, 'decodeURIComponent', G_DecodeURIComponent, 1);
  DefineNative(GlobalObj, 'decodeURI', G_DecodeURI, 1);
  DefineNative(GlobalObj, 'eval', G_Eval, 1);
  AddRoot(@RealmEvalFn);
  RealmVals([@RealmEvalFn, @Scratch]);
  RealmEvalFn := Lookup(GlobalObj, 'eval');
  Scratch := Lookup(GlobalObj, 'Date');
  DefineNative(Scratch, 'UTC', Date_UTC, 7);
  DefineNative(Scratch, 'parse', Date_Parse, 1);
  Scratch := Lookup(Scratch, 'prototype');
  DefineNative(Scratch, 'setTime', Date_SetTime, 1);
  DefineNative(Scratch, 'setMilliseconds', Date_SetMs, 1);
  DefineNative(Scratch, 'setUTCMilliseconds', Date_SetMs, 1);
  DefineNative(Scratch, 'setSeconds', Date_SetSeconds, 2);
  DefineNative(Scratch, 'setUTCSeconds', Date_SetSeconds, 2);
  DefineNative(Scratch, 'setMinutes', Date_SetMinutes, 3);
  DefineNative(Scratch, 'setUTCMinutes', Date_SetMinutes, 3);
  DefineNative(Scratch, 'setHours', Date_SetHours, 4);
  DefineNative(Scratch, 'setUTCHours', Date_SetHours, 4);
  DefineNative(Scratch, 'setDate', Date_SetDate, 1);
  DefineNative(Scratch, 'setUTCDate', Date_SetDate, 1);
  DefineNative(Scratch, 'setMonth', Date_SetMonth, 2);
  DefineNative(Scratch, 'setUTCMonth', Date_SetMonth, 2);
  DefineNative(Scratch, 'setFullYear', Date_SetFullYear, 3);
  DefineNative(Scratch, 'setUTCFullYear', Date_SetFullYear, 3);
  DefineNative(Scratch, 'getUTCDay', Date_GetUTCDay, 0);
  DefineNative(Scratch, 'getUTCMilliseconds', Date_GetUTCMs, 0);
  DefineNative(Scratch, 'toUTCString', Date_ToUTCString, 0);
  DefineNative(Scratch, 'toGMTString', Date_ToUTCString, 0);
  DefineNative(Scratch, 'toDateString', Date_ToDateString, 0);
  DefineNative(Scratch, 'toTimeString', Date_ToTimeString, 0);
  DefineNative(Scratch, 'toString', Date_ToString, 0);
  DefineNative(Scratch, 'toLocaleString', Date_ToString, 0);
  DefineNative(Scratch, 'toLocaleDateString', Date_ToDateString, 0);
  DefineNative(Scratch, 'toLocaleTimeString', Date_ToTimeString, 0);

  if not CompilePrelude('<builtins4>', Prelude, pkBuiltins, T, Err) then
    raise Exception.Create('builtins4 prelude: ' + string(Err));
  if not MakeScriptClosure(T, Clo) then raise Exception.Create('builtins4 prelude closure');
  if not CallValue(Clo, VUndefined, nil, 0, Fn) then raise Exception.Create('builtins4 prelude run');
  Scratch := Fn;
  if not CallValue(Scratch, VUndefined, @GlobalObj, 1, R) then
  begin
    if ToStringV(Pending, R) and IsString(R) then
      raise Exception.Create('builtins4 prelude call: ' + string(StrToUnicode(StrOf(R))));
    raise Exception.Create('builtins4 prelude call');
  end;
  { the prelude created Symbol.toPrimitive if it was missing: ToPrimitive can look it up from now on }
  if GetV(GlobalObj, AtomOf('Symbol'), R) and GetV(R, AtomOf('toPrimitive'), R) and IsPtr(R) then
    ToPrimitiveKey := PStr(PPointer(PByte(PtrOf(R)) + 16)^);
end;

initialization
  {$I Goccia.Builtins4.ThreadState.inc}

end.
