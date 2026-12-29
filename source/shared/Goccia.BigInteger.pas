unit Goccia.BigInteger;

{$I Goccia.inc}
{$POINTERMATH ON}

interface

const
  { So many digits of any radix always fit an Int64: 36^12 < 2^63 }
  SHORT_DIGITS = 12;

type
  TLimbArray = array of Cardinal;

  { Asked by the operations whose time grows faster than their operands'
    size (multiplication, division, exponentiation, radix conversion) as
    they go. True stops the operation at once, and it returns a value that
    is not the one asked for: the engine that installed the check discards
    it, since it stops the program too. }
  TBigIntegerAbortCheck = function: Boolean;

  { A caller's look at its own limits while a text is read as a number. It
    stops the conversion only by raising. }
  TBigIntegerStep = procedure;

  TBigInteger = record
  private
    FLimbs: TLimbArray;
    FNegative: Boolean;

    procedure Normalize;
    class function AddMagnitudes(const AA, AB: TLimbArray): TLimbArray; static;
    class function SubMagnitudes(const ALarger, ASmaller: TLimbArray): TLimbArray; static;
    class function CompareMagnitudes(const AA, AB: TLimbArray): Integer; static;
    class procedure DivModMagnitudes(const AA, AB: TLimbArray;
      out AQuotient, ARemainder: TLimbArray); static;
    class function FromRadixText(const AText, AError: string;
      const ARadix: Integer; const AStep: TBigIntegerStep): TBigInteger; static;
  public
    class function Zero: TBigInteger; static; {$IFDEF FPC}inline;{$ENDIF}
    class function One: TBigInteger; static;
    class function NegativeOne: TBigInteger; static;
    class function FromInt64(const AValue: Int64): TBigInteger; static;
    class function FromDouble(const AValue: Double): TBigInteger; static;
    { The value of ACount digits in ARadix (2 to 36), at most SHORT_DIGITS of
      them, or -1 when one of the characters is not such a digit }
    class function ShortDigitsValue(const ADigits: PChar;
      const ACount, ARadix: Integer): Int64; static;
    { The value of ACount digits in ARadix (2 to 36), or False when one of the
      characters is not such a digit or there is none. As the operations of
      TBigIntegerAbortCheck do, it asks that check as it goes. }
    class function TryFromDigits(const ADigits: PChar;
      const ACount, ARadix: Integer; out AValue: TBigInteger): Boolean; static;
    { AStep, when given, is called as the conversion goes, about once in
      LOOK_WORK steps of its work }
    class function FromDecimalString(const AValue: string;
      const AStep: TBigIntegerStep = nil): TBigInteger; static;
    class function FromHexString(const AValue: string;
      const AStep: TBigIntegerStep = nil): TBigInteger; static;
    class function FromBinaryString(const AValue: string;
      const AStep: TBigIntegerStep = nil): TBigInteger; static;
    class function FromOctalString(const AValue: string;
      const AStep: TBigIntegerStep = nil): TBigInteger; static;
    // A value from its magnitude's 32-bit limbs, least significant first,
    // and its sign; leading zero limbs are dropped and zero is not negative.
    // The value takes ALimbs over: it is not copied unless it has leading
    // zero limbs to drop.
    class function FromLimbs(const ALimbs: TLimbArray;
      const ANegative: Boolean): TBigInteger; static;

    function IsZero: Boolean; {$IFDEF FPC}inline;{$ENDIF}
    function IsNegative: Boolean; {$IFDEF FPC}inline;{$ENDIF}
    function IsPositive: Boolean; {$IFDEF FPC}inline;{$ENDIF}
    function IsOne: Boolean;
    function IsMinusOne: Boolean;
    function BitLength: Integer;
    function GetBit(const AIndex: Integer): Boolean;

    function ToDouble: Double;
    function ToInt64: Int64;
    function ToString: string;
    function ToRadixString(const ARadix: Integer): string;
    // The magnitude's 32-bit limbs, least significant first, read in place.
    function LimbCount: Integer;
    function LimbAt(const AIndex: Integer): Cardinal;

    function Negate: TBigInteger;
    function AbsValue: TBigInteger;

    function Add(const AOther: TBigInteger): TBigInteger;
    function Subtract(const AOther: TBigInteger): TBigInteger;
    function Multiply(const AOther: TBigInteger): TBigInteger;
    function Divide(const AOther: TBigInteger): TBigInteger;
    function Modulo(const AOther: TBigInteger): TBigInteger;
    function Power(const AExponent: TBigInteger): TBigInteger;

    function BitwiseAnd(const AOther: TBigInteger): TBigInteger;
    function BitwiseOr(const AOther: TBigInteger): TBigInteger;
    function BitwiseXor(const AOther: TBigInteger): TBigInteger;
    function BitwiseNot: TBigInteger;
    function ShiftLeft(const ACount: Integer): TBigInteger;
    function ShiftRight(const ACount: Integer): TBigInteger;

    function Compare(const AOther: TBigInteger): Integer;
    function Equal(const AOther: TBigInteger): Boolean;

    function AsIntN(const ABits: Integer): TBigInteger;
    function AsUintN(const ABits: Integer): TBigInteger;
  end;

var
  { nil: operations always run to the end }
  BigIntegerAbortCheck: TBigIntegerAbortCheck = nil;

implementation

uses
  Math,
  SysUtils,

  Goccia.NumberBits;

const
  LIMB_BITS = 32;
  LIMB_BASE: UInt64 = UInt64(1) shl LIMB_BITS;
  { how many steps of a long operation's outer loop run between two asks of
    BigIntegerAbortCheck }
  ABORT_CHECK_STEPS = 16;
  { the limb steps, or digits, a product or a conversion between a text and
    limbs runs between two looks at its caller's limits }
  LOOK_WORK = 1 shl 20;
  { the shortest factors, in limbs, Karatsuba's method multiplies faster than
    row by row, and the limbs its halvings need beyond twice a factor, which
    are three and two more for each halving }
  KARATSUBA_LIMBS = 32;
  KARATSUBA_SCRATCH = 64;
  { the longest row, in limbs, a base conversion does not split }
  LEAF_LIMBS = 16;
  DIGIT_CHARS: array[0..35] of Char = '0123456789abcdefghijklmnopqrstuvwxyz';

{ True when the operation at step AStep should stop }
function AbortRequested(const AStep: Integer): Boolean; {$IFDEF FPC}inline;{$ENDIF}
begin
  Result := Assigned(BigIntegerAbortCheck) and
    (AStep mod ABORT_CHECK_STEPS = ABORT_CHECK_STEPS - 1) and
    BigIntegerAbortCheck();
end;

{ --- Internal helpers --- }

procedure TBigInteger.Normalize;
var
  Len: Integer;
begin
  Len := Length(FLimbs);
  while (Len > 0) and (FLimbs[Len - 1] = 0) do
    Dec(Len);
  SetLength(FLimbs, Len);
  if Len = 0 then
    FNegative := False;
end;

class function TBigInteger.CompareMagnitudes(const AA, AB: TLimbArray): Integer;
var
  I: Integer;
begin
  if Length(AA) <> Length(AB) then
  begin
    if Length(AA) > Length(AB) then
      Exit(1)
    else
      Exit(-1);
  end;
  for I := High(AA) downto 0 do
  begin
    if AA[I] > AB[I] then
      Exit(1);
    if AA[I] < AB[I] then
      Exit(-1);
  end;
  Result := 0;
end;

{$Q-}{$R-}
class function TBigInteger.AddMagnitudes(const AA, AB: TLimbArray): TLimbArray;
var
  MaxLen, I: Integer;
  Carry, Sum: UInt64;
  LA, LB: Cardinal;
begin
  MaxLen := Length(AA);
  if Length(AB) > MaxLen then
    MaxLen := Length(AB);
  SetLength(Result, MaxLen + 1);
  Carry := 0;
  for I := 0 to MaxLen - 1 do
  begin
    if I < Length(AA) then LA := AA[I] else LA := 0;
    if I < Length(AB) then LB := AB[I] else LB := 0;
    Sum := UInt64(LA) + UInt64(LB) + Carry;
    Result[I] := Cardinal(Sum);
    Carry := Sum shr LIMB_BITS;
  end;
  if Carry <> 0 then
    Result[MaxLen] := Cardinal(Carry)
  else
    SetLength(Result, MaxLen);
end;

class function TBigInteger.SubMagnitudes(const ALarger, ASmaller: TLimbArray): TLimbArray;
var
  I, Len: Integer;
  Borrow: Int64;
  Diff: Int64;
  LA, LB: Cardinal;
begin
  Len := Length(ALarger);
  SetLength(Result, Len);
  Borrow := 0;
  for I := 0 to Len - 1 do
  begin
    LA := ALarger[I];
    if I < Length(ASmaller) then LB := ASmaller[I] else LB := 0;
    Diff := Int64(LA) - Int64(LB) - Borrow;
    if Diff < 0 then
    begin
      Diff := Diff + Int64(LIMB_BASE);
      Borrow := 1;
    end
    else
      Borrow := 0;
    Result[I] := Cardinal(Diff);
  end;
  // Normalize trailing zeros
  Len := Length(Result);
  while (Len > 0) and (Result[Len - 1] = 0) do
    Dec(Len);
  SetLength(Result, Len);
end;

class procedure TBigInteger.DivModMagnitudes(const AA, AB: TLimbArray;
  out AQuotient, ARemainder: TLimbArray);
var
  N, M, I, J, Len: Integer;
  U, V: TLimbArray;
  QHat, RHat, P: UInt64;
  D, VNMinus1, VNMinus2: Cardinal;
  Carry: UInt64;
  T: Int64;
begin
  N := Length(AB);
  M := Length(AA) - N;

  if N = 0 then
    raise Exception.Create('Division by zero');

  // Single limb divisor - fast path
  if N = 1 then
  begin
    SetLength(AQuotient, Length(AA));
    Carry := 0;
    for I := High(AA) downto 0 do
    begin
      Carry := (Carry shl LIMB_BITS) + UInt64(AA[I]);
      AQuotient[I] := Cardinal(Carry div UInt64(AB[0]));
      Carry := Carry mod UInt64(AB[0]);
    end;
    Len := Length(AQuotient);
    while (Len > 0) and (AQuotient[Len - 1] = 0) do Dec(Len);
    SetLength(AQuotient, Len);
    if Carry <> 0 then
    begin
      SetLength(ARemainder, 1);
      ARemainder[0] := Cardinal(Carry);
    end
    else
      SetLength(ARemainder, 0);
    Exit;
  end;

  // Knuth Algorithm D
  // D1: Normalize
  D := 0;
  while (UInt64(AB[N - 1]) shl (D + 1)) < LIMB_BASE do
    Inc(D);

  SetLength(V, N);
  Carry := 0;
  for I := 0 to N - 1 do
  begin
    Carry := Carry + (UInt64(AB[I]) shl D);
    V[I] := Cardinal(Carry);
    Carry := Carry shr LIMB_BITS;
  end;

  SetLength(U, Length(AA) + 1);
  Carry := 0;
  for I := 0 to High(AA) do
  begin
    Carry := Carry + (UInt64(AA[I]) shl D);
    U[I] := Cardinal(Carry);
    Carry := Carry shr LIMB_BITS;
  end;
  U[Length(AA)] := Cardinal(Carry);

  SetLength(AQuotient, M + 1);
  VNMinus1 := V[N - 1];
  VNMinus2 := V[N - 2];

  // D2-D7: Main loop
  for J := M downto 0 do
  begin
    if AbortRequested(J) then
      Break;
    // D3: Calculate QHat
    QHat := (UInt64(U[J + N]) shl LIMB_BITS + UInt64(U[J + N - 1])) div UInt64(VNMinus1);
    RHat := (UInt64(U[J + N]) shl LIMB_BITS + UInt64(U[J + N - 1])) mod UInt64(VNMinus1);

    while (QHat >= LIMB_BASE) or (QHat * UInt64(VNMinus2) > LIMB_BASE * RHat + UInt64(U[J + N - 2])) do
    begin
      Dec(QHat);
      RHat := RHat + UInt64(VNMinus1);
      if RHat >= LIMB_BASE then
        Break;
    end;

    // D4: Multiply and subtract
    Carry := 0;
    for I := 0 to N - 1 do
    begin
      // The carry joins the product, which it cannot overflow, so that the
      // subtraction borrows one from the next limb at most.
      P := QHat * UInt64(V[I]) + Carry;
      T := Int64(U[I + J]) - Int64(Cardinal(P));
      U[I + J] := Cardinal(T);
      // The top bit of T is the borrow; a jump on it is mispredicted.
      Carry := (P shr LIMB_BITS) + (UInt64(T) shr 63);
    end;
    T := Int64(U[J + N]) - Int64(Carry);
    U[J + N] := Cardinal(T);

    AQuotient[J] := Cardinal(QHat);

    // D5-D6: Add back if negative
    if T < 0 then
    begin
      Dec(AQuotient[J]);
      Carry := 0;
      for I := 0 to N - 1 do
      begin
        Carry := Carry + UInt64(U[I + J]) + UInt64(V[I]);
        U[I + J] := Cardinal(Carry);
        Carry := Carry shr LIMB_BITS;
      end;
      U[J + N] := Cardinal(UInt64(U[J + N]) + Carry);
    end;
  end;

  // D8: Unnormalize remainder
  SetLength(ARemainder, N);
  if D > 0 then
  begin
    Carry := 0;
    for I := N - 1 downto 0 do
    begin
      Carry := (Carry shl LIMB_BITS) + UInt64(U[I]);
      ARemainder[I] := Cardinal(Carry shr D);
      Carry := Carry and (UInt64(1) shl D - 1);
    end;
  end
  else
    for I := 0 to N - 1 do
      ARemainder[I] := U[I];

  // Normalize results
  Len := Length(AQuotient);
  while (Len > 0) and (AQuotient[Len - 1] = 0) do Dec(Len);
  SetLength(AQuotient, Len);
  Len := Length(ARemainder);
  while (Len > 0) and (ARemainder[Len - 1] = 0) do Dec(Len);
  SetLength(ARemainder, Len);
end;
{$IFDEF PRODUCTION}{$Q-}{$R-}{$ELSE}{$Q+}{$R+}{$ENDIF}

{ --- Conversion between number bases --- }

{ A number is a row of limbs in some base, least significant first: the
  magnitude's own limbs are digits in base 2^32, and CHUNK-digit groups of a
  text are digits in base Radix^CHUNK. Converting one row to the other splits
  it in two, converts both halves and computes Upper * SourceBase^Half + Lower
  with the target base's own arithmetic, so it needs multiplication and no
  long division in either direction, and takes the time of a few products of
  its length. }

type
  PLimb = ^Cardinal;
  TLimbPowers = array of TLimbArray;

  { A long operation's looks at its caller's limits, one each time about
    LOOK_WORK limb steps have run }
  TLimitLook = record
    Step: TBigIntegerStep;
    AsksAbort: Boolean;
    { BigIntegerAbortCheck asked for a stop: the operation returns at once and
      its result is garbage }
    Stopped: Boolean;
    Work: Integer;
  end;

procedure LookAtLimits(var ALook: TLimitLook);
begin
  ALook.Work := 0;
  if Assigned(ALook.Step) then
    ALook.Step();
  if ALook.AsksAbort and Assigned(BigIntegerAbortCheck) and
    BigIntegerAbortCheck() then
    ALook.Stopped := True;
end;

procedure SpendWork(var ALook: TLimitLook; const AWork: Integer); {$IFDEF FPC}inline;{$ENDIF}
begin
  Inc(ALook.Work, AWork);
  if ALook.Work >= LOOK_WORK then
    LookAtLimits(ALook);
end;

procedure StartLimitLook(out ALook: TLimitLook; const AStep: TBigIntegerStep;
  const AAsksAbort: Boolean); {$IFDEF FPC}inline;{$ENDIF}
begin
  ALook.Step := AStep;
  ALook.AsksAbort := AAsksAbort;
  ALook.Stopped := False;
  ALook.Work := 0;
end;

procedure TrimLimbs(var ALimbs: TLimbArray);
var
  Len: Integer;
begin
  Len := Length(ALimbs);
  while (Len > 0) and (ALimbs[Len - 1] = 0) do
    Dec(Len);
  if Len < Length(ALimbs) then
    SetLength(ALimbs, Len);
end;

{$Q-}{$R-}
{ ADest := AX * AY in base 2^32, ADest a buffer of AXCount + AYCount limbs
  and neither factor empty }
procedure MultiplyRowsBinary(const ADest, AX: PLimb; const AXCount: Integer;
  const AY: PLimb; const AYCount: Integer; var ALook: TLimitLook);
var
  I, J: Integer;
  Factor, Product, Carry: UInt64;
begin
  { the first row starts the product and the others are added to it }
  SpendWork(ALook, AYCount);
  Factor := AX[0];
  Carry := 0;
  for J := 0 to AYCount - 1 do
  begin
    Product := Factor * AY[J] + Carry;
    ADest[J] := Cardinal(Product);
    Carry := Product shr LIMB_BITS;
  end;
  ADest[AYCount] := Cardinal(Carry);
  for I := 1 to AXCount - 1 do
  begin
    SpendWork(ALook, AYCount);
    if ALook.Stopped then
      Exit;
    Factor := AX[I];
    Carry := 0;
    for J := 0 to AYCount - 1 do
    begin
      Product := Factor * AY[J] + ADest[I + J] + Carry;
      ADest[I + J] := Cardinal(Product);
      Carry := Product shr LIMB_BITS;
    end;
    ADest[I + AYCount] := Cardinal(Carry);
  end;
end;

{ The same in a base of at most 2^31. A column's products are added up before
  one division takes the column's limb out of them; the sum stays in 64 bits
  because the square of the base is taken off it whenever it fits }
procedure MultiplyRowsInBase(const ADest, AX: PLimb; const AXCount: Integer;
  const AY: PLimb; const AYCount: Integer; const ABase: UInt64;
  var ALook: TLimitLook);
var
  Column, J, First, Last, Squares: Integer;
  Square, Sum, Quotient, Carry: UInt64;
begin
  Square := ABase * ABase;
  Carry := 0;
  for Column := 0 to AXCount + AYCount - 2 do
  begin
    First := Max(Column - AYCount + 1, 0);
    Last := Min(Column, AXCount - 1);
    SpendWork(ALook, Last - First + 1);
    if ALook.Stopped then
      Exit;
    Sum := 0;
    Squares := 0;
    for J := First to Last do
    begin
      Sum := Sum + UInt64(AX[J]) * AY[Column - J];
      if Sum >= Square then
      begin
        Sum := Sum - Square;
        Inc(Squares);
      end;
    end;
    Sum := Sum + Carry;
    Quotient := Sum div ABase;
    ADest[Column] := Cardinal(Sum - Quotient * ABase);
    Carry := Quotient + UInt64(Squares) * ABase;
  end;
  ADest[AXCount + AYCount - 1] := Cardinal(Carry);
end;

procedure MultiplyRows(const ADest, AX: PLimb; const AXCount: Integer;
  const AY: PLimb; const AYCount: Integer; const ABase: UInt64;
  var ALook: TLimitLook);
begin
  if ABase = LIMB_BASE then
    MultiplyRowsBinary(ADest, AX, AXCount, AY, AYCount, ALook)
  else
    MultiplyRowsInBase(ADest, AX, AXCount, AY, AYCount, ABase, ALook);
end;

{ ADest := |AX - AY|, True when AX < AY. AX and ADest have ACount limbs, AY has
  AYCount, no more than ACount }
function AbsoluteDifference(const ADest, AX: PLimb; const ACount: Integer;
  const AY: PLimb; const AYCount: Integer; const ABase: UInt64): Boolean;
var
  I: Integer;
  X, Y, Difference, Borrow: Int64;
begin
  Result := False;
  for I := ACount - 1 downto 0 do
  begin
    X := AX[I];
    if I < AYCount then
      Y := AY[I]
    else
      Y := 0;
    if X <> Y then
    begin
      Result := X < Y;
      Break;
    end;
  end;
  Borrow := 0;
  for I := 0 to ACount - 1 do
  begin
    X := AX[I];
    if I < AYCount then
      Y := AY[I]
    else
      Y := 0;
    if Result then
      Difference := Y - X - Borrow
    else
      Difference := X - Y - Borrow;
    Borrow := 0;
    if Difference < 0 then
    begin
      Difference := Difference + Int64(ABase);
      Borrow := 1;
    end;
    ADest[I] := Cardinal(Difference);
  end;
end;

{ ADest := ADest + AAddend; ADest is long enough for the sum }
procedure AddRow(const ADest, AAddend: PLimb; const ACount: Integer;
  const ABase: UInt64);
var
  I: Integer;
  Sum, Carry: UInt64;
begin
  Carry := 0;
  I := 0;
  while (I < ACount) or (Carry <> 0) do
  begin
    Sum := ADest[I] + Carry;
    if I < ACount then
      Sum := Sum + AAddend[I];
    Carry := 0;
    if Sum >= ABase then
    begin
      Sum := Sum - ABase;
      Carry := 1;
    end;
    ADest[I] := Cardinal(Sum);
    Inc(I);
  end;
end;

{ ADest := ADest - ASubtrahend, which is not above ADest }
procedure SubtractRow(const ADest, ASubtrahend: PLimb; const ACount: Integer;
  const ABase: UInt64);
var
  I: Integer;
  Difference, Borrow: Int64;
begin
  Borrow := 0;
  I := 0;
  while (I < ACount) or (Borrow <> 0) do
  begin
    Difference := Int64(ADest[I]) - Borrow;
    if I < ACount then
      Difference := Difference - ASubtrahend[I];
    Borrow := 0;
    if Difference < 0 then
    begin
      Difference := Difference + Int64(ABase);
      Borrow := 1;
    end;
    ADest[I] := Cardinal(Difference);
    Inc(I);
  end;
end;

{ ADest := AX * AY, ACount limbs each, by Karatsuba's method. ADest has
  2 * ACount limbs and AScratch 2 * ACount + KARATSUBA_SCRATCH }
procedure MultiplySquare(const ADest, AX, AY: PLimb; const ACount: Integer;
  const ABase: UInt64; const AScratch: PLimb; var ALook: TLimitLook);
var
  Lower, Upper, MiddleCount: Integer;
  Negative: Boolean;
  Cross, Middle: PLimb;
begin
  if ACount < KARATSUBA_LIMBS then
  begin
    MultiplyRows(ADest, AX, ACount, AY, ACount, ABase, ALook);
    Exit;
  end;
  Lower := (ACount + 1) div 2;
  Upper := ACount - Lower;
  Cross := AScratch;
  Middle := AScratch + 2 * Lower;

  { |X0 - X1| and |Y0 - Y1| stand in ADest until its own products need it }
  Negative := AbsoluteDifference(ADest, AX, Lower, AX + Lower, Upper, ABase) xor
    AbsoluteDifference(ADest + Lower, AY, Lower, AY + Lower, Upper, ABase);
  MultiplySquare(Cross, ADest, ADest + Lower, Lower, ABase, Middle, ALook);
  if ALook.Stopped then
    Exit;
  MultiplySquare(ADest, AX, AY, Lower, ABase, Middle, ALook);
  if ALook.Stopped then
    Exit;
  MultiplySquare(ADest + 2 * Lower, AX + Lower, AY + Lower, Upper, ABase,
    Middle, ALook);
  if ALook.Stopped then
    Exit;

  { X0*Y1 + X1*Y0 = X0*Y0 + X1*Y1 - (X0 - X1)*(Y0 - Y1) }
  Move(ADest^, Middle^, 2 * Lower * SizeOf(Cardinal));
  Middle[2 * Lower] := 0;
  AddRow(Middle, ADest + 2 * Lower, 2 * Upper, ABase);
  if Negative then
    AddRow(Middle, Cross, 2 * Lower, ABase)
  else
    SubtractRow(Middle, Cross, 2 * Lower, ABase);
  { its top limbs can be zero, and ADest ends where the product does }
  MiddleCount := 2 * Lower + 1;
  while (MiddleCount > 0) and (Middle[MiddleCount - 1] = 0) do
    Dec(MiddleCount);
  AddRow(ADest + Lower, Middle, MiddleCount, ABase);
end;

{ AX * AY without leading zero limbs }
function MultiplyLimbs(const AX, AY: TLimbArray; const ABase: UInt64;
  var ALook: TLimitLook): TLimbArray;
var
  Scratch, Part: TLimbArray;
  I, ShortCount, LongCount: Integer;
begin
  if Length(AX) < Length(AY) then
    Exit(MultiplyLimbs(AY, AX, ABase, ALook));
  LongCount := Length(AX);
  ShortCount := Length(AY);
  if ShortCount = 0 then
    Exit(nil);

  SetLength(Result, LongCount + ShortCount);
  if ShortCount < KARATSUBA_LIMBS then
    MultiplyRows(@Result[0], @AY[0], ShortCount, @AX[0], LongCount, ABase,
      ALook)
  else
  begin
    { the longer one in pieces of the shorter one's length }
    SetLength(Scratch, 2 * ShortCount + KARATSUBA_SCRATCH);
    SetLength(Part, 2 * ShortCount);
    FillChar(Result[0], Length(Result) * SizeOf(Cardinal), 0);
    I := 0;
    while LongCount - I >= ShortCount do
    begin
      MultiplySquare(@Part[0], @AX[I], @AY[0], ShortCount, ABase, @Scratch[0],
        ALook);
      if ALook.Stopped then
        Exit(nil);
      AddRow(@Result[I], @Part[0], 2 * ShortCount, ABase);
      Inc(I, ShortCount);
    end;
    if I < LongCount then
    begin
      Part := MultiplyLimbs(Copy(AX, I, LongCount - I), AY, ABase, ALook);
      if ALook.Stopped then
        Exit(nil);
      if Length(Part) > 0 then
        AddRow(@Result[I], @Part[0], Length(Part), ABase);
    end;
  end;
  if ALook.Stopped then
    Exit(nil);
  TrimLimbs(Result);
end;

{ A short row, limb by limb from the top }
function ConvertShortRow(const ASource: PLimb; const ACount: Integer;
  const ASourceBase, ATargetBase: UInt64; var ALook: TLimitLook): TLimbArray;
var
  I, J, Count: Integer;
  Carry, Quotient: UInt64;
begin
  { a text's base is above 2^25, so a limb of one base has less than two of
    the other }
  SetLength(Result, 2 * ACount + 1);
  Count := 0;
  for I := ACount - 1 downto 0 do
  begin
    SpendWork(ALook, Count + 1);
    Carry := ASource[I];
    if ATargetBase = LIMB_BASE then
      for J := 0 to Count - 1 do
      begin
        Carry := Carry + Result[J] * ASourceBase;
        Result[J] := Cardinal(Carry);
        Carry := Carry shr LIMB_BITS;
      end
    else
      for J := 0 to Count - 1 do
      begin
        Carry := Carry + Result[J] * ASourceBase;
        Quotient := Carry div ATargetBase;
        Result[J] := Cardinal(Carry - Quotient * ATargetBase);
        Carry := Quotient;
      end;
    while Carry <> 0 do
    begin
      Quotient := Carry div ATargetBase;
      Result[Count] := Cardinal(Carry - Quotient * ATargetBase);
      Carry := Quotient;
      Inc(Count);
    end;
  end;
  SetLength(Result, Count);
end;

{ APowers[I] is ASourceBase^(LEAF_LIMBS * 2^I) in the target base }
function ConvertRow(const ASource: PLimb; const ACount: Integer;
  const ASourceBase, ATargetBase: UInt64; const APowers: TLimbPowers;
  var ALook: TLimitLook): TLimbArray;
var
  Half, Power, Count: Integer;
  Lower: TLimbArray;
begin
  if ACount <= LEAF_LIMBS then
    Exit(ConvertShortRow(ASource, ACount, ASourceBase, ATargetBase, ALook));
  Half := LEAF_LIMBS;
  Power := 0;
  while Half * 2 < ACount do
  begin
    Half := Half * 2;
    Inc(Power);
  end;
  Result := MultiplyLimbs(
    ConvertRow(ASource + Half, ACount - Half, ASourceBase, ATargetBase,
      APowers, ALook),
    APowers[Power], ATargetBase, ALook);
  if ALook.Stopped then
    Exit;
  Lower := ConvertRow(ASource, Half, ASourceBase, ATargetBase, APowers, ALook);
  if ALook.Stopped or (Length(Lower) = 0) then
    Exit;
  Count := Max(Length(Result), Length(Lower));
  SetLength(Result, Count + 1);
  AddRow(@Result[0], @Lower[0], Length(Lower), ATargetBase);
  TrimLimbs(Result);
end;

function ConvertBase(const ASource: TLimbArray;
  const ASourceBase, ATargetBase: UInt64; var ALook: TLimitLook): TLimbArray;
var
  Powers: TLimbPowers;
  OneShifted: TLimbArray;
  Half, Count: Integer;
begin
  if Length(ASource) = 0 then
    Exit(nil);
  Half := LEAF_LIMBS;
  Count := 0;
  while Half < Length(ASource) do
  begin
    SetLength(Powers, Count + 1);
    if Count = 0 then
    begin
      SetLength(OneShifted, LEAF_LIMBS + 1);
      OneShifted[LEAF_LIMBS] := 1;
      Powers[0] := ConvertShortRow(@OneShifted[0], LEAF_LIMBS + 1, ASourceBase,
        ATargetBase, ALook);
    end
    else
      Powers[Count] := MultiplyLimbs(Powers[Count - 1], Powers[Count - 1],
        ATargetBase, ALook);
    if ALook.Stopped then
      Exit(nil);
    Inc(Count);
    Half := Half * 2;
  end;
  Result := ConvertRow(@ASource[0], Length(ASource), ASourceBase, ATargetBase,
    Powers, ALook);
end;
{$IFDEF PRODUCTION}{$Q-}{$R-}{$ELSE}{$Q+}{$R+}{$ENDIF}

{ The digits a limb-sized group of a text in ARadix holds, and the base such
  groups are digits of: the largest power of ARadix below 2^31 }
procedure GetDigitGroup(const ARadix: Integer; out ADigits: Integer;
  out ABase: UInt64);
begin
  ABase := ARadix;
  ADigits := 1;
  while ABase * UInt64(ARadix) <= High(Integer) do
  begin
    ABase := ABase * UInt64(ARadix);
    Inc(ADigits);
  end;
end;

{ The bits a digit in ARadix holds, 0 for a radix that is no power of two }
function BitsPerDigit(const ARadix: Integer): Integer;
begin
  case ARadix of
    2: Result := 1;
    4: Result := 2;
    8: Result := 3;
    16: Result := 4;
    32: Result := 5;
  else
    Result := 0;
  end;
end;

{ The value of a digit in ARadix, or -1 }
function DigitValue(const AChar: Char; const ARadix: Integer): Integer; {$IFDEF FPC}inline;{$ENDIF}
begin
  case AChar of
    '0'..'9': Result := Ord(AChar) - Ord('0');
    'a'..'z': Result := Ord(AChar) - Ord('a') + 10;
    'A'..'Z': Result := Ord(AChar) - Ord('A') + 10;
  else
    Exit(-1);
  end;
  if Result >= ARadix then
    Result := -1;
end;

{ --- Constructors --- }

class function TBigInteger.Zero: TBigInteger;
begin
  Result.FNegative := False;
  Result.FLimbs := nil;
end;

class function TBigInteger.FromLimbs(const ALimbs: TLimbArray;
  const ANegative: Boolean): TBigInteger;
begin
  Result.FLimbs := ALimbs;
  Result.FNegative := ANegative;
  if (Length(ALimbs) = 0) or (ALimbs[High(ALimbs)] = 0) then
    Result.Normalize;
end;

function TBigInteger.LimbCount: Integer;
begin
  Result := Length(FLimbs);
end;

function TBigInteger.LimbAt(const AIndex: Integer): Cardinal;
begin
  Result := FLimbs[AIndex];
end;

class function TBigInteger.One: TBigInteger;
begin
  Result.FNegative := False;
  SetLength(Result.FLimbs, 1);
  Result.FLimbs[0] := 1;
end;

class function TBigInteger.NegativeOne: TBigInteger;
begin
  Result.FNegative := True;
  SetLength(Result.FLimbs, 1);
  Result.FLimbs[0] := 1;
end;

class function TBigInteger.FromInt64(const AValue: Int64): TBigInteger;
var
  Mag: UInt64;
begin
  if AValue = 0 then
    Exit(Zero);

  Result.FNegative := AValue < 0;
  if AValue = Low(Int64) then
    Mag := UInt64(High(Int64)) + 1
  else if AValue < 0 then
    Mag := UInt64(-AValue)
  else
    Mag := UInt64(AValue);

  if Mag <= High(Cardinal) then
  begin
    SetLength(Result.FLimbs, 1);
    Result.FLimbs[0] := Cardinal(Mag);
  end
  else
  begin
    SetLength(Result.FLimbs, 2);
    {$Q-}{$R-}
    Result.FLimbs[0] := Cardinal(Mag);
    Result.FLimbs[1] := Cardinal(Mag shr LIMB_BITS);
    {$IFDEF PRODUCTION}{$Q-}{$R-}{$ELSE}{$Q+}{$R+}{$ENDIF}
  end;
end;

class function TBigInteger.FromDouble(const AValue: Double): TBigInteger;
var
  Bits, Mantissa: UInt64;
  Exponent: Integer;
begin
  if IsNaN(AValue) or IsInfinite(AValue) then
    raise Exception.Create('Cannot convert non-finite number to BigInt');

  if not IsWhole(AValue) then
    raise Exception.Create('Cannot convert non-integer to BigInt');

  if AValue = 0 then
    Exit(Zero);

  // All exact IEEE 754 integers fit in Int64 — use direct conversion to avoid
  // FPC 3.2.2 AArch64 floating-point precision bugs with FMod/LIMB_BASE arithmetic
  if (AValue >= -9007199254740992.0) and (AValue <= 9007199254740992.0) then
    Exit(FromInt64(Trunc(AValue)));

  // Above 2^53 the double's exact integer value is mantissa × 2^exponent.
  // Decompose the IEEE 754 bits directly: decimal-string round-trips (Str,
  // FormatFloat) emit at most ~17 significant digits and silently round the
  // rest, corrupting values like 9007199254740991475711 → ...992000000.
  Bits := DoubleToBits(AValue);
  Mantissa := (Bits and UInt64($000FFFFFFFFFFFFF)) or UInt64($0010000000000000);
  Exponent := Integer((Bits shr 52) and $7FF) - 1075;
  // |AValue| > 2^53 implies a normal double with Exponent > 0 here.
  Result := FromInt64(Int64(Mantissa)).ShiftLeft(Exponent);
  if AValue < 0 then
    Result := Result.Negate;
end;

{ ACount digits of ABits bits each; without a use when AValid is False }
function LimbsOfBitDigits(const ADigits: PChar;
  const ACount, ARadix, ABits: Integer; var ALook: TLimitLook;
  out AValid: Boolean): TLimbArray;
var
  I, Digit, Fill, Count: Integer;
  Pending: UInt64;
begin
  AValid := False;
  SetLength(Result, (Int64(ACount) * ABits + LIMB_BITS - 1) div LIMB_BITS);
  Pending := 0;
  Fill := 0;
  Count := 0;
  for I := ACount - 1 downto 0 do
  begin
    SpendWork(ALook, 1);
    if ALook.Stopped then
      Exit;
    Digit := DigitValue(ADigits[I], ARadix);
    if Digit < 0 then
      Exit;
    Pending := Pending or (UInt64(Digit) shl Fill);
    Inc(Fill, ABits);
    if Fill >= LIMB_BITS then
    begin
      Result[Count] := Cardinal(Pending and High(Cardinal));
      Pending := Pending shr LIMB_BITS;
      Dec(Fill, LIMB_BITS);
      Inc(Count);
    end;
  end;
  if Fill > 0 then
    Result[Count] := Cardinal(Pending);
  AValid := True;
end;

{ ACount digits as limbs in the base of GetDigitGroup; without a use when
  AValid is False }
function LimbsOfDigitGroups(const ADigits: PChar;
  const ACount, ARadix, AGroupDigits: Integer; var ALook: TLimitLook;
  out AValid: Boolean): TLimbArray;
var
  I, J, Digit, GroupEnd: Integer;
  Group: Cardinal;
begin
  AValid := False;
  SetLength(Result, (ACount - 1) div AGroupDigits + 1);
  GroupEnd := ACount;
  for I := 0 to High(Result) do
  begin
    SpendWork(ALook, AGroupDigits);
    if ALook.Stopped then
      Exit;
    Group := 0;
    for J := Max(GroupEnd - AGroupDigits, 0) to GroupEnd - 1 do
    begin
      Digit := DigitValue(ADigits[J], ARadix);
      if Digit < 0 then
        Exit;
      Group := Group * Cardinal(ARadix) + Cardinal(Digit);
    end;
    Result[I] := Group;
    Dec(GroupEnd, AGroupDigits);
  end;
  TrimLimbs(Result);
  AValid := True;
end;

function LimbsOfDigits(const ADigits: PChar; const ACount, ARadix: Integer;
  var ALook: TLimitLook; out AValid: Boolean): TLimbArray;
var
  Bits, GroupDigits: Integer;
  GroupBase: UInt64;
begin
  Bits := BitsPerDigit(ARadix);
  if Bits > 0 then
    Exit(LimbsOfBitDigits(ADigits, ACount, ARadix, Bits, ALook, AValid));
  GetDigitGroup(ARadix, GroupDigits, GroupBase);
  Result := LimbsOfDigitGroups(ADigits, ACount, ARadix, GroupDigits, ALook,
    AValid);
  if AValid and (Length(Result) > 1) then
    Result := ConvertBase(Result, GroupBase, LIMB_BASE, ALook);
end;

class function TBigInteger.ShortDigitsValue(const ADigits: PChar;
  const ACount, ARadix: Integer): Int64;
var
  I, Digit: Integer;
begin
  Result := 0;
  for I := 0 to ACount - 1 do
  begin
    Digit := DigitValue(ADigits[I], ARadix);
    if Digit < 0 then
      Exit(-1);
    Result := Result * ARadix + Digit;
  end;
end;

class function TBigInteger.TryFromDigits(const ADigits: PChar;
  const ACount, ARadix: Integer; out AValue: TBigInteger): Boolean;
var
  Look: TLimitLook;
begin
  AValue := Zero;
  if ACount <= 0 then
    Exit(False);
  StartLimitLook(Look, nil, True);
  AValue.FLimbs := LimbsOfDigits(ADigits, ACount, ARadix, Look, Result);
  Result := Result and not Look.Stopped;
  AValue.Normalize;
end;

class function TBigInteger.FromRadixText(const AText, AError: string;
  const ARadix: Integer; const AStep: TBigIntegerStep): TBigInteger;
var
  Look: TLimitLook;
  Start: Integer;
  Valid: Boolean;
begin
  Result := Zero;
  Start := 1;
  if (ARadix = 10) and (Length(AText) > 0) and
    ((AText[1] = '-') or (AText[1] = '+')) then
  begin
    Result.FNegative := AText[1] = '-';
    Start := 2;
  end;
  Valid := Start <= Length(AText);
  if Valid then
  begin
    StartLimitLook(Look, AStep, False);
    Result.FLimbs := LimbsOfDigits(@AText[Start], Length(AText) - Start + 1,
      ARadix, Look, Valid);
  end;
  if not Valid then
    raise Exception.Create(AError);
  Result.Normalize;
end;

class function TBigInteger.FromDecimalString(const AValue: string;
  const AStep: TBigIntegerStep): TBigInteger;
begin
  Result := FromRadixText(AValue, 'Invalid BigInt string', 10, AStep);
end;

class function TBigInteger.FromHexString(const AValue: string;
  const AStep: TBigIntegerStep): TBigInteger;
begin
  Result := FromRadixText(AValue, 'Invalid BigInt hex string', 16, AStep);
end;

class function TBigInteger.FromBinaryString(const AValue: string;
  const AStep: TBigIntegerStep): TBigInteger;
begin
  Result := FromRadixText(AValue, 'Invalid BigInt binary string', 2, AStep);
end;

class function TBigInteger.FromOctalString(const AValue: string;
  const AStep: TBigIntegerStep): TBigInteger;
begin
  Result := FromRadixText(AValue, 'Invalid BigInt octal string', 8, AStep);
end;

{ --- Predicates --- }

function TBigInteger.IsZero: Boolean;
begin
  Result := Length(FLimbs) = 0;
end;

function TBigInteger.IsNegative: Boolean;
begin
  Result := FNegative and (Length(FLimbs) > 0);
end;

function TBigInteger.IsPositive: Boolean;
begin
  Result := (not FNegative) and (Length(FLimbs) > 0);
end;

function TBigInteger.IsOne: Boolean;
begin
  Result := (not FNegative) and (Length(FLimbs) = 1) and (FLimbs[0] = 1);
end;

function TBigInteger.IsMinusOne: Boolean;
begin
  Result := FNegative and (Length(FLimbs) = 1) and (FLimbs[0] = 1);
end;

function TBigInteger.BitLength: Integer;
var
  TopLimb: Cardinal;
begin
  if IsZero then
    Exit(0);
  Result := (Length(FLimbs) - 1) * LIMB_BITS;
  TopLimb := FLimbs[High(FLimbs)];
  while TopLimb <> 0 do
  begin
    Inc(Result);
    TopLimb := TopLimb shr 1;
  end;
end;

function TBigInteger.GetBit(const AIndex: Integer): Boolean;
var
  LimbIndex: Integer;
begin
  LimbIndex := AIndex div LIMB_BITS;
  if LimbIndex >= Length(FLimbs) then
    Exit(False);
  {$Q-}{$R-}
  Result := (FLimbs[LimbIndex] and (Cardinal(1) shl (AIndex mod LIMB_BITS))) <> 0;
  {$IFDEF PRODUCTION}{$Q-}{$R-}{$ELSE}{$Q+}{$R+}{$ENDIF}
end;

{ --- Conversions --- }

function TBigInteger.ToDouble: Double;
var
  BitLen, Shift: Integer;
  TopLimb: Cardinal;
  Mag64, Mantissa: UInt64;
  MantissaValue: Double;
  Shifted: TBigInteger;
  RoundBit, Sticky: Boolean;
begin
  if IsZero then
    Exit(0.0);

  // Bit length of the magnitude (limbs are little-endian, top limb non-zero).
  TopLimb := FLimbs[High(FLimbs)];
  BitLen := High(FLimbs) * LIMB_BITS;
  while TopLimb > 0 do
  begin
    Inc(BitLen);
    TopLimb := TopLimb shr 1;
  end;

  if BitLen <= 63 then
  begin
    // The magnitude is known to fit Int64. Narrow it explicitly before the
    // floating conversion: Delphi Win32's UInt64 -> Double helper returns an
    // incorrect value for some small magnitudes, while Int64 -> Double uses
    // the native x87 conversion and rounds correctly.
    Mag64 := UInt64(FLimbs[0]);
    if Length(FLimbs) > 1 then
      Mag64 := Mag64 or (UInt64(FLimbs[1]) shl LIMB_BITS);
    Result := Int64(Mag64);
  end
  else
  begin
    // Round to nearest, ties to even: keep the top 53 bits as the mantissa,
    // the next bit as the round bit, and OR the rest into a sticky bit.
    // Limb-by-limb floating accumulation (the previous implementation)
    // rounds at every step and can drift several ulp.
    Shift := BitLen - 54;
    Shifted := AbsValue.ShiftRight(Shift);
    Mag64 := UInt64(Shifted.ToInt64);
    RoundBit := (Mag64 and 1) = 1;
    Mantissa := Mag64 shr 1;
    Sticky := not AbsValue.Equal(Shifted.ShiftLeft(Shift));
    if RoundBit and (Sticky or ((Mantissa and 1) = 1)) then
      Inc(Mantissa);
    // Mantissa is at most 2^53 (53 bits, or 2^53 after rounding up), so it
    // fits Int64 and converts to Double exactly. Pass Ldexp a Double: given an integer
    // argument, FPC 3.2.4 picks its Single overload and rounds the
    // mantissa to 24 bits.
    MantissaValue := Int64(Mantissa);
    Result := Ldexp(MantissaValue, Shift + 1);
  end;

  if FNegative then
    Result := -Result;
end;

function TBigInteger.ToInt64: Int64;
var
  Mag: UInt64;
begin
  if IsZero then
    Exit(0);
  {$Q-}{$R-}
  Mag := UInt64(FLimbs[0]);
  if Length(FLimbs) > 1 then
    Mag := Mag or (UInt64(FLimbs[1]) shl LIMB_BITS);
  if FNegative then
    Result := -Int64(Mag)
  else
    Result := Int64(Mag);
  {$IFDEF PRODUCTION}{$Q-}{$R-}{$ELSE}{$Q+}{$R+}{$ENDIF}
end;

function TBigInteger.ToString: string;
begin
  Result := ToRadixString(10);
end;

function TBigInteger.ToRadixString(const ARadix: Integer): string;
var
  Look: TLimitLook;
  Groups: TLimbArray;
  Bits, BitCount, GroupDigits, Fill, I, J: Integer;
  GroupBase, Pending, Quotient: UInt64;
  Group, Rest: Cardinal;
  Digits: string;
begin
  if IsZero then
    Exit('0');

  if (ARadix < 2) or (ARadix > 36) then
    raise Exception.Create('Invalid radix');

  { the digits fill a buffer from its end }
  StartLimitLook(Look, nil, True);
  Bits := BitsPerDigit(ARadix);
  {$Q-}{$R-}
  if Bits > 0 then
  begin
    BitCount := BitLength;
    SetLength(Digits, (BitCount + Bits - 1) div Bits);
    Pending := FLimbs[0];
    Fill := LIMB_BITS;
    I := 1;
    for J := Length(Digits) downto 1 do
    begin
      SpendWork(Look, 1);
      if Look.Stopped then
        Exit('');
      if (Fill < Bits) and (I < Length(FLimbs)) then
      begin
        Pending := Pending or (UInt64(FLimbs[I]) shl Fill);
        Inc(Fill, LIMB_BITS);
        Inc(I);
      end;
      Digits[J] := DIGIT_CHARS[Pending and UInt64(ARadix - 1)];
      Pending := Pending shr Bits;
      Dec(Fill, Bits);
    end;
    Fill := 0;
  end
  else if Length(FLimbs) <= 2 then
  begin
    { at most 41 digits, in radix 3 }
    SetLength(Digits, 2 * LIMB_BITS);
    Fill := Length(Digits);
    Pending := FLimbs[0];
    if Length(FLimbs) > 1 then
      Pending := Pending or (UInt64(FLimbs[1]) shl LIMB_BITS);
    while Pending > High(Cardinal) do
    begin
      Quotient := Pending div UInt64(ARadix);
      Digits[Fill] := DIGIT_CHARS[Pending - Quotient * UInt64(ARadix)];
      Dec(Fill);
      Pending := Quotient;
    end;
    Group := Cardinal(Pending);
    while Group <> 0 do
    begin
      Rest := Group div Cardinal(ARadix);
      Digits[Fill] := DIGIT_CHARS[Group - Rest * Cardinal(ARadix)];
      Dec(Fill);
      Group := Rest;
    end;
  end
  else
  begin
    GetDigitGroup(ARadix, GroupDigits, GroupBase);
    Groups := ConvertBase(FLimbs, LIMB_BASE, GroupBase, Look);
    if Look.Stopped then
      Exit('');
    SetLength(Digits, Length(Groups) * GroupDigits);
    Fill := Length(Digits);
    for I := 0 to High(Groups) do
    begin
      SpendWork(Look, GroupDigits);
      if Look.Stopped then
        Exit('');
      Group := Groups[I];
      for J := 1 to GroupDigits do
      begin
        Rest := Group div Cardinal(ARadix);
        Digits[Fill] := DIGIT_CHARS[Group - Rest * Cardinal(ARadix)];
        Dec(Fill);
        Group := Rest;
      end;
    end;
    { the top group's leading zeros }
    while Digits[Fill + 1] = '0' do
      Inc(Fill);
  end;
  {$IFDEF PRODUCTION}{$Q-}{$R-}{$ELSE}{$Q+}{$R+}{$ENDIF}

  if FNegative then
  begin
    if Fill = 0 then
      Exit('-' + Digits);
    Digits[Fill] := '-';
    Dec(Fill);
  end;
  if Fill = 0 then
    Result := Digits
  else
    Result := Copy(Digits, Fill + 1, Length(Digits) - Fill);
end;

{ --- Unary operations --- }

function TBigInteger.Negate: TBigInteger;
begin
  Result.FLimbs := Copy(FLimbs);
  if Length(FLimbs) > 0 then
    Result.FNegative := not FNegative
  else
    Result.FNegative := False;
end;

function TBigInteger.AbsValue: TBigInteger;
begin
  Result.FLimbs := Copy(FLimbs);
  Result.FNegative := False;
end;

{ --- Arithmetic --- }

function TBigInteger.Add(const AOther: TBigInteger): TBigInteger;
var
  Cmp: Integer;
begin
  if IsZero then Exit(AOther);
  if AOther.IsZero then Exit(Self);

  // Same sign: add magnitudes, keep sign
  if FNegative = AOther.FNegative then
  begin
    Result.FLimbs := AddMagnitudes(FLimbs, AOther.FLimbs);
    Result.FNegative := FNegative;
  end
  else
  begin
    // Different signs: subtract smaller from larger magnitude
    Cmp := CompareMagnitudes(FLimbs, AOther.FLimbs);
    if Cmp = 0 then
      Exit(Zero);
    if Cmp > 0 then
    begin
      Result.FLimbs := SubMagnitudes(FLimbs, AOther.FLimbs);
      Result.FNegative := FNegative;
    end
    else
    begin
      Result.FLimbs := SubMagnitudes(AOther.FLimbs, FLimbs);
      Result.FNegative := AOther.FNegative;
    end;
  end;
  Result.Normalize;
end;

function TBigInteger.Subtract(const AOther: TBigInteger): TBigInteger;
begin
  Result := Add(AOther.Negate);
end;

{ Apart from Multiply, which would otherwise clean up a temporary array after
  every short product }
procedure MultiplyLongFactors(var AProduct: TLimbArray;
  const AX, AY: TLimbArray; var ALook: TLimitLook);
begin
  AProduct := MultiplyLimbs(AX, AY, LIMB_BASE, ALook);
end;

function TBigInteger.Multiply(const AOther: TBigInteger): TBigInteger;
var
  Count, OtherCount: Integer;
  Look: TLimitLook;
  Product: UInt64;
begin
  if IsZero or AOther.IsZero then
    Exit(Zero);

  Count := Length(FLimbs);
  OtherCount := Length(AOther.FLimbs);
  if (Count = 1) and (OtherCount = 1) then
  begin
    Product := UInt64(FLimbs[0]) * AOther.FLimbs[0];
    SetLength(Result.FLimbs, 1 + Ord(Product > High(Cardinal)));
    Result.FLimbs[0] := Cardinal(Product and High(Cardinal));
    if Product > High(Cardinal) then
      Result.FLimbs[1] := Cardinal(Product shr LIMB_BITS);
    Result.FNegative := FNegative xor AOther.FNegative;
    Exit;
  end;

  StartLimitLook(Look, nil, True);
  if Min(Count, OtherCount) >= KARATSUBA_LIMBS then
    MultiplyLongFactors(Result.FLimbs, FLimbs, AOther.FLimbs, Look)
  else
  begin
    { what MultiplyLimbs does, without the arrays it may need }
    SetLength(Result.FLimbs, Count + OtherCount);
    if Count <= OtherCount then
      MultiplyRowsBinary(@Result.FLimbs[0], @FLimbs[0], Count,
        @AOther.FLimbs[0], OtherCount, Look)
    else
      MultiplyRowsBinary(@Result.FLimbs[0], @AOther.FLimbs[0], OtherCount,
        @FLimbs[0], Count, Look);
  end;
  Result.FNegative := FNegative xor AOther.FNegative;
  Result.Normalize;
end;

// ES2026 §6.1.6.2.6 BigInt::divide — truncates toward zero
function TBigInteger.Divide(const AOther: TBigInteger): TBigInteger;
var
  Q, R: TLimbArray;
begin
  if AOther.IsZero then
    raise Exception.Create('Division by zero');
  if IsZero then
    Exit(Zero);

  if CompareMagnitudes(FLimbs, AOther.FLimbs) < 0 then
    Exit(Zero);

  DivModMagnitudes(FLimbs, AOther.FLimbs, Q, R);
  Result.FLimbs := Q;
  Result.FNegative := FNegative xor AOther.FNegative;
  Result.Normalize;
end;

// ES2026 §6.1.6.2.7 BigInt::remainder — sign follows dividend
function TBigInteger.Modulo(const AOther: TBigInteger): TBigInteger;
var
  Q, R: TLimbArray;
begin
  if AOther.IsZero then
    raise Exception.Create('Division by zero');
  if IsZero then
    Exit(Zero);

  if CompareMagnitudes(FLimbs, AOther.FLimbs) < 0 then
    Exit(Self);

  DivModMagnitudes(FLimbs, AOther.FLimbs, Q, R);
  Result.FLimbs := R;
  Result.FNegative := FNegative;
  Result.Normalize;
end;

// ES2026 §6.1.6.2.8 BigInt::exponentiate
function TBigInteger.Power(const AExponent: TBigInteger): TBigInteger;
var
  Base, Exp: TBigInteger;
begin
  if AExponent.IsNegative then
    raise Exception.Create('Exponent must be positive');
  if AExponent.IsZero then
    Exit(One);
  if IsZero then
    Exit(Zero);

  Base := Self;
  Exp := AExponent;
  Result := One;

  while not Exp.IsZero do
  begin
    if Assigned(BigIntegerAbortCheck) and BigIntegerAbortCheck() then
      Break;
    if Exp.GetBit(0) then
      Result := Result.Multiply(Base);
    Exp := Exp.ShiftRight(1);
    // the base's square past the exponent's top bit is never used
    if not Exp.IsZero then
      Base := Base.Multiply(Base);
  end;
end;

{ --- Bitwise operations (two's complement semantics) --- }

// Helper: convert magnitude+sign to two's complement limbs
// For negative numbers: ~magnitude + 1 (infinite sign extension with 1s)
function ToTwosComplement(const ABI: TBigInteger; const ALen: Integer): TLimbArray;
var
  I: Integer;
  Carry: UInt64;
begin
  SetLength(Result, ALen);
  for I := 0 to ALen - 1 do
  begin
    if I < Length(ABI.FLimbs) then
      Result[I] := ABI.FLimbs[I]
    else
      Result[I] := 0;
  end;

  if ABI.FNegative then
  begin
    {$Q-}{$R-}
    // Invert all bits
    for I := 0 to ALen - 1 do
      Result[I] := not Result[I];
    // Add 1
    Carry := 1;
    for I := 0 to ALen - 1 do
    begin
      Carry := Carry + UInt64(Result[I]);
      Result[I] := Cardinal(Carry);
      Carry := Carry shr LIMB_BITS;
    end;
    {$IFDEF PRODUCTION}{$Q-}{$R-}{$ELSE}{$Q+}{$R+}{$ENDIF}
  end;
end;

function FromTwosComplement(const ALimbs: TLimbArray; const ANegative: Boolean): TBigInteger;
var
  Temp: TLimbArray;
  I, Len: Integer;
  Carry: UInt64;
begin
  if ANegative then
  begin
    SetLength(Temp, Length(ALimbs));
    {$Q-}{$R-}
    // Invert all bits
    for I := 0 to High(ALimbs) do
      Temp[I] := not ALimbs[I];
    // Add 1
    Carry := 1;
    for I := 0 to High(Temp) do
    begin
      Carry := Carry + UInt64(Temp[I]);
      Temp[I] := Cardinal(Carry);
      Carry := Carry shr LIMB_BITS;
    end;
    {$IFDEF PRODUCTION}{$Q-}{$R-}{$ELSE}{$Q+}{$R+}{$ENDIF}
    Result.FLimbs := Temp;
    Result.FNegative := True;
  end
  else
  begin
    Result.FLimbs := Copy(ALimbs);
    Result.FNegative := False;
  end;
  // Normalize
  Len := Length(Result.FLimbs);
  while (Len > 0) and (Result.FLimbs[Len - 1] = 0) do
    Dec(Len);
  SetLength(Result.FLimbs, Len);
  if Len = 0 then
    Result.FNegative := False;
end;

function TBigInteger.BitwiseAnd(const AOther: TBigInteger): TBigInteger;
var
  Len, I: Integer;
  A, B: TLimbArray;
  ResultNeg: Boolean;
  ResultLimbs: TLimbArray;
begin
  if IsZero then Exit(Zero);
  if AOther.IsZero then Exit(Zero);

  Len := Length(FLimbs);
  if Length(AOther.FLimbs) > Len then
    Len := Length(AOther.FLimbs);
  Inc(Len); // Extra limb for sign

  A := ToTwosComplement(Self, Len);
  B := ToTwosComplement(AOther, Len);

  SetLength(ResultLimbs, Len);
  {$Q-}{$R-}
  for I := 0 to Len - 1 do
    ResultLimbs[I] := A[I] and B[I];
  {$IFDEF PRODUCTION}{$Q-}{$R-}{$ELSE}{$Q+}{$R+}{$ENDIF}

  ResultNeg := FNegative and AOther.FNegative;
  Result := FromTwosComplement(ResultLimbs, ResultNeg);
end;

function TBigInteger.BitwiseOr(const AOther: TBigInteger): TBigInteger;
var
  Len, I: Integer;
  A, B: TLimbArray;
  ResultNeg: Boolean;
  ResultLimbs: TLimbArray;
begin
  if IsZero then Exit(AOther);
  if AOther.IsZero then Exit(Self);

  Len := Length(FLimbs);
  if Length(AOther.FLimbs) > Len then
    Len := Length(AOther.FLimbs);
  Inc(Len);

  A := ToTwosComplement(Self, Len);
  B := ToTwosComplement(AOther, Len);

  SetLength(ResultLimbs, Len);
  {$Q-}{$R-}
  for I := 0 to Len - 1 do
    ResultLimbs[I] := A[I] or B[I];
  {$IFDEF PRODUCTION}{$Q-}{$R-}{$ELSE}{$Q+}{$R+}{$ENDIF}

  ResultNeg := FNegative or AOther.FNegative;
  Result := FromTwosComplement(ResultLimbs, ResultNeg);
end;

function TBigInteger.BitwiseXor(const AOther: TBigInteger): TBigInteger;
var
  Len, I: Integer;
  A, B: TLimbArray;
  ResultNeg: Boolean;
  ResultLimbs: TLimbArray;
begin
  Len := Length(FLimbs);
  if Length(AOther.FLimbs) > Len then
    Len := Length(AOther.FLimbs);
  Inc(Len);

  A := ToTwosComplement(Self, Len);
  B := ToTwosComplement(AOther, Len);

  SetLength(ResultLimbs, Len);
  {$Q-}{$R-}
  for I := 0 to Len - 1 do
    ResultLimbs[I] := A[I] xor B[I];
  {$IFDEF PRODUCTION}{$Q-}{$R-}{$ELSE}{$Q+}{$R+}{$ENDIF}

  ResultNeg := FNegative xor AOther.FNegative;
  Result := FromTwosComplement(ResultLimbs, ResultNeg);
end;

// ES2026 §6.1.6.2.11 BigInt::bitwiseNOT — ~x = -(x + 1)
function TBigInteger.BitwiseNot: TBigInteger;
begin
  Result := Add(One).Negate;
end;

function TBigInteger.ShiftLeft(const ACount: Integer): TBigInteger;
var
  LimbShift, BitShift, NewLen, I: Integer;
begin
  if IsZero or (ACount = 0) then
    Exit(Self);

  if ACount < 0 then
    Exit(ShiftRight(-ACount));

  LimbShift := ACount div LIMB_BITS;
  BitShift := ACount mod LIMB_BITS;

  NewLen := Length(FLimbs) + LimbShift + 1;
  SetLength(Result.FLimbs, NewLen);
  for I := 0 to NewLen - 1 do
    Result.FLimbs[I] := 0;

  {$Q-}{$R-}
  for I := 0 to High(FLimbs) do
  begin
    Result.FLimbs[I + LimbShift] := Result.FLimbs[I + LimbShift] or
      (FLimbs[I] shl BitShift);
    if (BitShift > 0) and (I + LimbShift + 1 < NewLen) then
      Result.FLimbs[I + LimbShift + 1] := Result.FLimbs[I + LimbShift + 1] or
        (FLimbs[I] shr (LIMB_BITS - BitShift));
  end;
  {$IFDEF PRODUCTION}{$Q-}{$R-}{$ELSE}{$Q+}{$R+}{$ENDIF}

  Result.FNegative := FNegative;
  Result.Normalize;
end;

// ES2026 §6.1.6.2.10 BigInt::signedRightShift — floor division semantics
function TBigInteger.ShiftRight(const ACount: Integer): TBigInteger;
var
  LimbShift, BitShift, NewLen, I: Integer;
  RoundDown: Boolean;
begin
  if IsZero or (ACount = 0) then
    Exit(Self);

  if ACount < 0 then
    Exit(ShiftLeft(-ACount));

  LimbShift := ACount div LIMB_BITS;
  BitShift := ACount mod LIMB_BITS;

  if LimbShift >= Length(FLimbs) then
  begin
    // All bits shifted out
    if FNegative then
      Exit(NegativeOne)
    else
      Exit(Zero);
  end;

  NewLen := Length(FLimbs) - LimbShift;
  SetLength(Result.FLimbs, NewLen);

  {$Q-}{$R-}
  for I := 0 to NewLen - 1 do
  begin
    Result.FLimbs[I] := FLimbs[I + LimbShift] shr BitShift;
    if (BitShift > 0) and (I + LimbShift + 1 < Length(FLimbs)) then
      Result.FLimbs[I] := Result.FLimbs[I] or
        (FLimbs[I + LimbShift + 1] shl (LIMB_BITS - BitShift));
  end;
  {$IFDEF PRODUCTION}{$Q-}{$R-}{$ELSE}{$Q+}{$R+}{$ENDIF}

  Result.FNegative := FNegative;
  Result.Normalize;

  // For negative numbers, round toward -Infinity (floor division)
  if FNegative and (not Result.IsZero or True) then
  begin
    // Check if any shifted-out bits were set
    RoundDown := False;
    for I := 0 to LimbShift - 1 do
    begin
      if FLimbs[I] <> 0 then
      begin
        RoundDown := True;
        Break;
      end;
    end;
    if (not RoundDown) and (BitShift > 0) then
    begin
      {$Q-}{$R-}
      if (FLimbs[LimbShift] and (Cardinal(1) shl BitShift - 1)) <> 0 then
        RoundDown := True;
      {$IFDEF PRODUCTION}{$Q-}{$R-}{$ELSE}{$Q+}{$R+}{$ENDIF}
    end;
    if RoundDown then
      Result := Result.Subtract(One);
  end;
end;

{ --- Comparison --- }

function TBigInteger.Compare(const AOther: TBigInteger): Integer;
begin
  // Different signs
  if FNegative and (not AOther.FNegative) then
  begin
    if IsZero and AOther.IsZero then
      Exit(0);
    Exit(-1);
  end;
  if (not FNegative) and AOther.FNegative then
  begin
    if IsZero and AOther.IsZero then
      Exit(0);
    Exit(1);
  end;

  // Same sign
  Result := CompareMagnitudes(FLimbs, AOther.FLimbs);
  if FNegative then
    Result := -Result;
end;

function TBigInteger.Equal(const AOther: TBigInteger): Boolean;
begin
  Result := Compare(AOther) = 0;
end;

{ --- AsIntN / AsUintN --- }

// ES2026 §21.2.1 BigInt.asIntN(bits, bigint)
function TBigInteger.AsIntN(const ABits: Integer): TBigInteger;
var
  Mod2N: TBigInteger;
begin
  if ABits <= 0 then
    Exit(Zero);

  Mod2N := AsUintN(ABits);

  // If the top bit (bit ABits-1) is set, subtract 2^ABits
  if Mod2N.GetBit(ABits - 1) then
    Result := Mod2N.Subtract(One.ShiftLeft(ABits))
  else
    Result := Mod2N;
end;

// ES2026 §21.2.2 BigInt.asUintN(bits, bigint)
function TBigInteger.AsUintN(const ABits: Integer): TBigInteger;
var
  LimbCount, I, RemBits: Integer;
begin
  if ABits <= 0 then
    Exit(Zero);

  // Compute value mod 2^ABits using two's complement
  LimbCount := (ABits + LIMB_BITS - 1) div LIMB_BITS;

  // Get two's complement representation
  if FNegative then
  begin
    Result := FromTwosComplement(
      ToTwosComplement(Self, LimbCount + 1), False);
    // Truncate to LimbCount limbs
    if Length(Result.FLimbs) > LimbCount then
      SetLength(Result.FLimbs, LimbCount);
  end
  else
  begin
    Result.FNegative := False;
    SetLength(Result.FLimbs, LimbCount);
    for I := 0 to LimbCount - 1 do
    begin
      if I < Length(FLimbs) then
        Result.FLimbs[I] := FLimbs[I]
      else
        Result.FLimbs[I] := 0;
    end;
  end;

  // Mask off the top limb
  RemBits := ABits mod LIMB_BITS;
  if (RemBits > 0) and (Length(Result.FLimbs) > 0) then
  begin
    {$Q-}{$R-}
    Result.FLimbs[LimbCount - 1] := Result.FLimbs[LimbCount - 1] and
      (Cardinal(1) shl RemBits - 1);
    {$IFDEF PRODUCTION}{$Q-}{$R-}{$ELSE}{$Q+}{$R+}{$ENDIF}
  end;

  Result.Normalize;
end;

end.
