program Goccia.NumberRemainder.Test;

{$I Goccia.inc}

uses
  Math,

  TestingPascalLibrary,

  Goccia.NumberBits,
  Goccia.NumberRemainder;

type
  TNumberRemainderTests = class(TTestSuite)
  private
    procedure TestFiniteValues;
    procedure TestHugeQuotient;
    procedure TestSignedZero;
    procedure TestSpecialValues;
    procedure TestSubnormalValues;
    procedure TestMatchesDivisionBitByBit;
  public
    procedure SetupTests; override;
  end;

procedure TNumberRemainderTests.SetupTests;
begin
  Test('finite operands use truncated division semantics', TestFiniteValues);
  Test('huge quotient retains the exact binary64 remainder', TestHugeQuotient);
  Test('zero remainder preserves the dividend sign', TestSignedZero);
  Test('NaN, infinity, and zero follow Number remainder', TestSpecialValues);
  Test('subnormal inputs and outputs retain exact bits', TestSubnormalValues);
  Test('matches a division bit by bit over the whole range',
    TestMatchesDivisionBitByBit);
end;

procedure TNumberRemainderTests.TestFiniteValues;
begin
  Expect<Double>(NumberRemainder(5.5, 2.0)).ToBe(1.5);
  Expect<Double>(NumberRemainder(-5.5, 2.0)).ToBe(-1.5);
  Expect<Double>(NumberRemainder(5.5, -2.0)).ToBe(1.5);
end;

procedure TNumberRemainderTests.TestHugeQuotient;
begin
  Expect<Double>(NumberRemainder(1.0E308, 3.0)).ToBe(2.0);
end;

procedure TNumberRemainderTests.TestSignedZero;
const
  NEGATIVE_ZERO_BITS: UInt64 = UInt64(1) shl 63;
begin
  Expect<UInt64>(DoubleToBits(NumberRemainder(-4.0, 2.0))).ToBe(
    NEGATIVE_ZERO_BITS);
  Expect<UInt64>(DoubleToBits(NumberRemainder(4.0, 2.0))).ToBe(UInt64(0));
end;

procedure TNumberRemainderTests.TestSpecialValues;
begin
  Expect<Boolean>(IsNan(NumberRemainder(Infinity, 1.0))).ToBe(True);
  Expect<Boolean>(IsNan(NumberRemainder(1.0, 0.0))).ToBe(True);
  Expect<Boolean>(IsNan(NumberRemainder(NaN, 1.0))).ToBe(True);
  Expect<Double>(NumberRemainder(7.0, Infinity)).ToBe(7.0);
end;

procedure TNumberRemainderTests.TestSubnormalValues;
const
  MINIMUM_SUBNORMAL_BITS: UInt64 = 1;
  THREE_SUBNORMAL_BITS: UInt64 = 3;
begin
  Expect<UInt64>(DoubleToBits(NumberRemainder(
    BitsToDouble(THREE_SUBNORMAL_BITS),
    BitsToDouble(UInt64(2))))).ToBe(MINIMUM_SUBNORMAL_BITS);
end;

{ musl's fmod for nonzero finite operands: one bit of the quotient at a time }
function RemainderBitByBit(const ANumerator, ADenominator: Double): Double;
var
  Numerator, Denominator, Sign: UInt64;
  NumeratorExponent, DenominatorExponent: Integer;

  procedure Unpack(const ABits: UInt64; out AFraction: UInt64;
    out AExponent: Integer);
  begin
    AFraction := ABits and $000FFFFFFFFFFFFF;
    AExponent := Integer((ABits shr 52) and $7FF);
    if AExponent <> 0 then
      AFraction := AFraction or $0010000000000000
    else
    begin
      AExponent := 1;
      while (AFraction shr 52) = 0 do
      begin
        AFraction := AFraction shl 1;
        Dec(AExponent);
      end;
    end;
  end;

begin
  Sign := DoubleToBits(ANumerator) and (UInt64(1) shl 63);
  Unpack(DoubleToBits(ANumerator), Numerator, NumeratorExponent);
  Unpack(DoubleToBits(ADenominator), Denominator, DenominatorExponent);
  if NumeratorExponent < DenominatorExponent then
    Exit(ANumerator);
  while NumeratorExponent > DenominatorExponent do
  begin
    if Numerator >= Denominator then
      Numerator := Numerator - Denominator;
    Numerator := Numerator shl 1;
    Dec(NumeratorExponent);
  end;
  if Numerator >= Denominator then
    Numerator := Numerator - Denominator;
  if Numerator = 0 then
    Exit(BitsToDouble(Sign));
  while (Numerator shr 52) = 0 do
  begin
    Numerator := Numerator shl 1;
    Dec(NumeratorExponent);
  end;
  if NumeratorExponent > 0 then
    Numerator := (Numerator and $000FFFFFFFFFFFFF) or
      (UInt64(NumeratorExponent) shl 52)
  else
    Numerator := Numerator shr (1 - NumeratorExponent);
  Result := BitsToDouble(Numerator or Sign);
end;

procedure TNumberRemainderTests.TestMatchesDivisionBitByBit;
const
  PAIRS_PER_SHAPE = 40000;
var
  State: UInt64;
  Differences, Shape, I: Integer;
  Numerator, Denominator: Double;

  function NextBits: UInt64;
  begin
    State := State xor (State shl 13);
    State := State xor (State shr 7);
    State := State xor (State shl 17);
    Result := State;
  end;

  { a finite nonzero value: any at all, a small exponent (subnormals too), an
    integer, a power of two, or one near 1 }
  function Operand(const AShape: Integer): Double;
  var
    Bits: UInt64;
  begin
    repeat
      Bits := NextBits;
      case AShape of
        0:;
        1: Bits := Bits and UInt64($803FFFFFFFFFFFFF);
        2: Bits := DoubleToBits((Bits and $7FFFFFFF) - 1073741824.0);
        3: Bits := Bits and UInt64($FFF0000000000000);
        4: Bits := (Bits and UInt64($803FFFFFFFFFFFFF)) or
          UInt64($3FC0000000000000);
      end;
    until ((Bits shr 52) and $7FF <> $7FF) and (Bits shl 1 <> 0);
    Result := BitsToDouble(Bits);
  end;

begin
  State := 88172645463325252;
  Differences := 0;
  for Shape := 0 to 24 do
    for I := 1 to PAIRS_PER_SHAPE do
    begin
      Numerator := Operand(Shape div 5);
      Denominator := Operand(Shape mod 5);
      if DoubleToBits(NumberRemainder(Numerator, Denominator)) <>
        DoubleToBits(RemainderBitByBit(Numerator, Denominator)) then
        Inc(Differences);
    end;
  Expect<Integer>(Differences).ToBe(0);
end;

begin
  TestRunnerProgram.AddSuite(
    TNumberRemainderTests.Create('Goccia.NumberRemainder'));
  TestRunnerProgram.Run;

  ExitCode := TestResultToExitCode;
end.
