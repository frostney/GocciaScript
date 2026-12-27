program Goccia.NumberBits.Test;

{$I Goccia.inc}

uses
  Math,

  TestingPascalLibrary,

  Goccia.NumberBits;

type
  TNumberBitsTests = class(TTestSuite)
  private
    procedure TestRoundTrip;
    procedure TestSingleRoundTrip;
    procedure TestSignedZero;
    procedure TestCanonicalNaNPatterns;
    procedure TestWholePartKnownValues;
    procedure TestWholePartOfEveryExponent;
  public
    procedure SetupTests; override;
  end;

procedure TNumberBitsTests.SetupTests;
begin
  Test('binary64 bit conversions round-trip', TestRoundTrip);
  Test('binary32 bit conversions round-trip', TestSingleRoundTrip);
  Test('signed zero is identified by its binary64 representation',
    TestSignedZero);
  Test('canonical NaN patterns are positive quiet NaNs',
    TestCanonicalNaNPatterns);
  Test('WholePart drops the fraction and keeps the sign, NaN and the infinities',
    TestWholePartKnownValues);
  Test('WholePart and IsWhole agree with the bits of doubles of every exponent',
    TestWholePartOfEveryExponent);
end;

procedure TNumberBitsTests.TestRoundTrip;
const
  VALUE_BITS: UInt64 = UInt64($C0454000) shl 32;
begin
  Expect<UInt64>(DoubleToBits(BitsToDouble(VALUE_BITS))).ToBe(VALUE_BITS);
end;

procedure TNumberBitsTests.TestSingleRoundTrip;
const
  VALUE_BITS: UInt32 = $C22A0000;
begin
  Expect<UInt32>(SingleToBits(BitsToSingle(VALUE_BITS))).ToBe(VALUE_BITS);
end;

procedure TNumberBitsTests.TestSignedZero;
const
  NEGATIVE_ZERO_BITS: UInt64 = UInt64(1) shl 63;
begin
  Expect<Boolean>(IsNegativeZero(BitsToDouble(NEGATIVE_ZERO_BITS))).ToBe(True);
  Expect<Boolean>(IsNegativeZero(0.0)).ToBe(False);
end;

procedure TNumberBitsTests.TestCanonicalNaNPatterns;
begin
  Expect<UInt16>(CANONICAL_FLOAT16_NAN_BITS).ToBe(UInt16($7E00));
  Expect<UInt32>(CANONICAL_FLOAT32_NAN_BITS).ToBe(UInt32($7FC00000));
  Expect<UInt64>(CANONICAL_FLOAT64_NAN_BITS).ToBe(
    UInt64($7FF8000000000000));
end;

procedure TNumberBitsTests.TestWholePartKnownValues;
const
  LAST_FRACTION = 4503599627370495.5; { the largest double that has one }
  NEGATIVE_ZERO_BITS: UInt64 = UInt64(1) shl 63;
begin
  Expect<Double>(WholePart(2.75)).ToBe(2.0);
  Expect<Double>(WholePart(-2.75)).ToBe(-2.0);
  Expect<UInt64>(DoubleToBits(WholePart(0.0))).ToBe(0);
  Expect<UInt64>(DoubleToBits(WholePart(-0.5))).ToBe(NEGATIVE_ZERO_BITS);
  Expect<UInt64>(DoubleToBits(WholePart(BitsToDouble(NEGATIVE_ZERO_BITS)))).ToBe(NEGATIVE_ZERO_BITS);
  Expect<Double>(WholePart(LAST_FRACTION)).ToBe(4503599627370495.0);
  Expect<Double>(WholePart(-LAST_FRACTION)).ToBe(-4503599627370495.0);
  Expect<Double>(WholePart(1e300)).ToBe(1e300);
  Expect<UInt64>(DoubleToBits(WholePart(Infinity))).ToBe(DoubleToBits(Infinity));
  Expect<UInt64>(DoubleToBits(WholePart(NegInfinity))).ToBe(DoubleToBits(NegInfinity));
  Expect<Boolean>(IsNaN(WholePart(NaN))).ToBe(True);

  Expect<Boolean>(IsWhole(0.0)).ToBe(True);
  Expect<Boolean>(IsWhole(-3.0)).ToBe(True);
  Expect<Boolean>(IsWhole(1e300)).ToBe(True);
  Expect<Boolean>(IsWhole(-0.5)).ToBe(False);
  Expect<Boolean>(IsWhole(LAST_FRACTION)).ToBe(False);
  Expect<Boolean>(IsWhole(Infinity)).ToBe(False);
  Expect<Boolean>(IsWhole(NegInfinity)).ToBe(False);
  Expect<Boolean>(IsWhole(NaN)).ToBe(False);
end;

{ the whole part by the bits: those of the fraction cleared. Three mantissas for each exponent and sign }
procedure TNumberBitsTests.TestWholePartOfEveryExponent;
const
  MANTISSAS: array[0..2] of UInt64 = (0, $000FFFFFFFFFFFFF, $0008421084210843);
  EXPONENT_BIAS = 1023;
var
  Sign, Exponent, Index, Wrong: Integer;
  Bits, Whole: UInt64;
  Value: Double;
begin
  Wrong := 0;
  for Sign := 0 to 1 do
    for Exponent := 0 to 2046 do
      for Index := Low(MANTISSAS) to High(MANTISSAS) do
      begin
        Bits := (UInt64(Sign) shl 63) or (UInt64(Exponent) shl 52) or MANTISSAS[Index];
        if Exponent < EXPONENT_BIAS then
          Whole := UInt64(Sign) shl 63
        else if Exponent < EXPONENT_BIAS + 52 then
          Whole := Bits and not ((UInt64(1) shl (EXPONENT_BIAS + 52 - Exponent)) - 1)
        else
          Whole := Bits;
        Value := BitsToDouble(Bits);
        if (DoubleToBits(WholePart(Value)) <> Whole) or (IsWhole(Value) <> (BitsToDouble(Whole) = Value)) then
          Inc(Wrong);
      end;
  Expect<Integer>(Wrong).ToBe(0);
end;

begin
  TestRunnerProgram.AddSuite(TNumberBitsTests.Create('NumberBits'));
  TestRunnerProgram.Run;

  ExitCode := TestResultToExitCode;
end.
