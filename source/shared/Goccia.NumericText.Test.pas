program Goccia.NumericText.Test;

{$I Goccia.inc}

uses
  Classes,
  Math,
  SysUtils,

  TestingPascalLibrary,

  Goccia.AllocationCounter,
  Goccia.BigInteger,
  Goccia.NumberBits,
  Goccia.NumericText;

type
  TNumericTextTests = class(TTestSuite)
  private
    procedure TestWhitespaceAndEmpty;
    procedure TestSignedInfinity;
    procedure TestUInt64Parsing;
    procedure TestNonDecimalIntegerLiterals;
    procedure TestNonDecimalRejections;
    procedure TestDecimalLiterals;
    procedure TestDecimalRoundingBoundaries;
    procedure TestLongDecimalTruncationAndStickyRounding;
    procedure TestLargeExponentCancellationAndBounds;
    procedure TestLongDecimalStepCallback;
    procedure TestTryNumericCharsCancelCheck;
    procedure TestFastPathMatchesExactConversion;
    procedure TestShortDecimalAllocations;
    procedure TestEveryRoundingModeConvertsToNearest;
    procedure TestShortestNumberFormatting;
    procedure TestIntegerFormatting;
    procedure TestSignedZero;
    procedure TestInvalidInput;
  public
    procedure SetupTests; override;
  end;

function IsNegativeZero(const AValue: Double): Boolean;
begin
  Result := Goccia.NumberBits.IsNegativeZero(AValue);
end;

function IsPositiveZero(const AValue: Double): Boolean;
begin
  Result := (AValue = 0.0) and not Goccia.NumberBits.IsNegativeZero(AValue);
end;

procedure TNumericTextTests.SetupTests;
begin
  Test('whitespace and empty input convert to +0',
    TestWhitespaceAndEmpty);
  Test('signed Infinity converts; abbreviations do not',
    TestSignedInfinity);
  Test('unsigned 64-bit parsing uses the native RTL',
    TestUInt64Parsing);
  Test('hex, binary, and octal literals convert in either letter case',
    TestNonDecimalIntegerLiterals);
  Test('non-decimal literals reject signs, empty digits, and bad radix digits',
    TestNonDecimalRejections);
  Test('decimal literals convert and overflow to signed Infinity',
    TestDecimalLiterals);
  Test('decimal conversion rounds binary64 boundaries ties-to-even',
    TestDecimalRoundingBoundaries);
  Test('long decimals truncate past 768 significant digits with sticky rounding',
    TestLongDecimalTruncationAndStickyRounding);
  Test('exponents past 1,000,000 cancel against the digits; ones too large to cancel give signed Infinity or zero',
    TestLargeExponentCancellationAndBounds);
  Test('long decimal scan invokes and propagates step callback',
    TestLongDecimalStepCallback);
  Test('TryStringToNumberChars and TryDecimalTextToNumberChars check cancel',
    TestTryNumericCharsCancelCheck);
  Test('the fast path converts as the exact conversion does',
    TestFastPathMatchesExactConversion);
  Test('every floating-point rounding mode converts to nearest, ties to even',
    TestEveryRoundingModeConvertsToNearest);
  Test('a short decimal converts without per-digit allocations',
    TestShortDecimalAllocations);
  Test('number formatting emits ECMAScript shortest decimals',
    TestShortestNumberFormatting);
  Test('integer formatting matches the RTL across the Int64 range',
    TestIntegerFormatting);
  Test('negative-zero strings preserve -0',
    TestSignedZero);
  Test('inputs that are not StringNumericLiterals convert to NaN',
    TestInvalidInput);
end;

procedure TNumericTextTests.TestUInt64Parsing;
var
  Value: UInt64;
begin
  Expect<Boolean>(TryTextToUInt64('$FFFFFFFFFFFFFFFF', Value)).ToBe(True);
  Expect<UInt64>(Value).ToBe(High(UInt64));
  Expect<Boolean>(TryTextToUInt64('$10000000000000000', Value)).ToBe(False);
  Expect<Boolean>(TryTextToUInt64('$not-hex', Value)).ToBe(False);
end;

procedure TNumericTextTests.TestWhitespaceAndEmpty;
begin
  Expect<Boolean>(IsPositiveZero(StringToNumber(''))).ToBe(True);
  Expect<Boolean>(IsPositiveZero(StringToNumber('   '))).ToBe(True);
  Expect<Boolean>(IsPositiveZero(StringToNumber(#9#10#13' '))).ToBe(True);
  Expect<Double>(StringToNumber('  42  ')).ToBe(42.0);
  Expect<Double>(StringToNumber(#9' 42 '#10)).ToBe(42.0);
end;

procedure TNumericTextTests.TestSignedInfinity;
begin
  Expect<Boolean>(StringToNumber('Infinity') = Infinity).ToBe(True);
  Expect<Boolean>(StringToNumber('+Infinity') = Infinity).ToBe(True);
  Expect<Boolean>(StringToNumber('-Infinity') = NegInfinity).ToBe(True);
  Expect<Boolean>(IsNan(StringToNumber('Inf'))).ToBe(True);
  Expect<Boolean>(IsNan(StringToNumber('Infinityy'))).ToBe(True);
end;

procedure TNumericTextTests.TestNonDecimalIntegerLiterals;
begin
  Expect<Double>(StringToNumber('0xFF')).ToBe(255.0);
  Expect<Double>(StringToNumber('0X10')).ToBe(16.0);
  Expect<Double>(StringToNumber('0b101')).ToBe(5.0);
  Expect<Double>(StringToNumber('0B11')).ToBe(3.0);
  Expect<Double>(StringToNumber('0o17')).ToBe(15.0);
  Expect<Double>(StringToNumber('0O20')).ToBe(16.0);
  // Large hex must round to the nearest Double, not wrap a fixed-width integer.
  Expect<Double>(StringToNumber('0xABCDEF12345')).ToBe(11806310474565.0);
end;

procedure TNumericTextTests.TestNonDecimalRejections;
begin
  Expect<Boolean>(IsNan(StringToNumber('+0x10'))).ToBe(True);
  Expect<Boolean>(IsNan(StringToNumber('-0x10'))).ToBe(True);
  Expect<Boolean>(IsNan(StringToNumber('0x'))).ToBe(True);
  Expect<Boolean>(IsNan(StringToNumber('0b'))).ToBe(True);
  Expect<Boolean>(IsNan(StringToNumber('0o'))).ToBe(True);
  Expect<Boolean>(IsNan(StringToNumber('0b12'))).ToBe(True);
  Expect<Boolean>(IsNan(StringToNumber('0o18'))).ToBe(True);
end;

procedure TNumericTextTests.TestDecimalLiterals;
begin
  Expect<Double>(StringToNumber('00123')).ToBe(123.0);
  Expect<Double>(StringToNumber('.5e3')).ToBe(500.0);
  Expect<Double>(StringToNumber('5.')).ToBe(5.0);
  Expect<Double>(StringToNumber('+.5')).ToBe(0.5);
  Expect<Boolean>(StringToNumber('1e400') = Infinity).ToBe(True);
  Expect<Boolean>(StringToNumber('-1e400') = NegInfinity).ToBe(True);
end;

procedure TNumericTextTests.TestDecimalRoundingBoundaries;
begin
  Expect<UInt64>(DoubleToBits(DecimalTextToNumber('0.1'))).ToBe(
    UInt64($3FB999999999999A));
  Expect<UInt64>(DoubleToBits(DecimalTextToNumber(
    '0.30000000000000004'))).ToBe(UInt64($3FD3333333333334));
  Expect<UInt64>(DoubleToBits(DecimalTextToNumber('0.30e-143'))).ToBe(
    UInt64($2222BB017A5BA7D4));
  Expect<UInt64>(DoubleToBits(DecimalTextToNumber(
    '9007199254740993'))).ToBe(UInt64($4340000000000000));
  Expect<UInt64>(DoubleToBits(DecimalTextToNumber(
    '2.4703282292062327e-324'))).ToBe(UInt64($0000000000000000));
  Expect<UInt64>(DoubleToBits(DecimalTextToNumber(
    '2.4703282292062328e-324'))).ToBe(UInt64($0000000000000001));
  Expect<UInt64>(DoubleToBits(DecimalTextToNumber(
    '4.9406564584124654e-324'))).ToBe(UInt64($0000000000000001));
  Expect<UInt64>(DoubleToBits(DecimalTextToNumber(
    '2.2250738585072011e-308'))).ToBe(UInt64($000FFFFFFFFFFFFF));
  Expect<UInt64>(DoubleToBits(DecimalTextToNumber(
    '2.2250738585072014e-308'))).ToBe(UInt64($0010000000000000));
  Expect<UInt64>(DoubleToBits(DecimalTextToNumber(
    '1.7976931348623157e308'))).ToBe(UInt64($7FEFFFFFFFFFFFFF));
  Expect<UInt64>(DoubleToBits(DecimalTextToNumber(
    '1.7976931348623158e308'))).ToBe(UInt64($7FEFFFFFFFFFFFFF));
  Expect<UInt64>(DoubleToBits(DecimalTextToNumber(
    '1.7976931348623159e308'))).ToBe(UInt64($7FF0000000000000));
end;

procedure ExpectBitsHex(const ALabel: string; const AValue: Double;
  const AExpectedBits: UInt64);
begin
  Expect<string>(ALabel + ' -> ' + IntToHex(DoubleToBits(AValue), 16)).ToBe(
    ALabel + ' -> ' + IntToHex(AExpectedBits, 16));
end;

procedure TNumericTextTests.TestLongDecimalTruncationAndStickyRounding;
var
  SubnormalPowerOfFive, NormalUpperPowerOfTwo, OverflowPowerOfTwo,
  EvenMidpoint, OddMidpoint, OverflowMidpoint: TBigInteger;
  MinMidDigits, EvenMidDigits, OddMidDigits, OddMidBelowDigits,
  OverflowMidDigits, OverflowBelowDigits, TrailingZeros, TrailingNines,
  LongFraction, LongIntegerExponent: string;
begin
  SubnormalPowerOfFive := TBigInteger.FromInt64(5).Power(
    TBigInteger.FromInt64(1075));
  NormalUpperPowerOfTwo := TBigInteger.One.ShiftLeft(54);
  OverflowPowerOfTwo := TBigInteger.One.ShiftLeft(970);
  TrailingZeros := StringOfChar('0', 1000);
  TrailingNines := StringOfChar('9', 1000);

  // Smallest subnormal midpoint 2^-1075 (752 significant digits), in both
  // fractional form and pure integer-plus-exponent form.
  MinMidDigits := SubnormalPowerOfFive.ToString;
  ExpectBitsHex('min-mid-zeros', DecimalTextToNumber(
    MinMidDigits[1] + '.' + Copy(MinMidDigits, 2, MaxInt) + TrailingZeros +
    'e-324'), UInt64($0000000000000000));
  ExpectBitsHex('min-mid-above', DecimalTextToNumber(
    MinMidDigits[1] + '.' + Copy(MinMidDigits, 2, MaxInt) + TrailingZeros +
    '1e-324'), UInt64($0000000000000001));
  ExpectBitsHex('min-mid-int-zeros', DecimalTextToNumber(
    MinMidDigits + TrailingZeros + 'e-2075'), UInt64($0000000000000000));
  ExpectBitsHex('min-mid-int-above', DecimalTextToNumber(
    MinMidDigits + TrailingZeros + '1e-2076'), UInt64($0000000000000001));
  ExpectBitsHex('neg-min-mid-zeros', DecimalTextToNumber(
    '-' + MinMidDigits[1] + '.' + Copy(MinMidDigits, 2, MaxInt) + TrailingZeros +
    'e-324'), UInt64($8000000000000000));
  ExpectBitsHex('neg-min-mid-above', DecimalTextToNumber(
    '-' + MinMidDigits[1] + '.' + Copy(MinMidDigits, 2, MaxInt) + TrailingZeros +
    '1e-324'), UInt64($8000000000000001));

  // Maximum-length 768-digit binary64 midpoints: (2^54 - 3) * 2^-1075 (even)
  // and (2^54 - 1) * 2^-1075 (odd).
  EvenMidpoint := NormalUpperPowerOfTwo.Subtract(
    TBigInteger.FromInt64(3)).Multiply(SubnormalPowerOfFive);
  EvenMidDigits := EvenMidpoint.ToString;
  Expect<Integer>(Length(EvenMidDigits)).ToBe(768);
  ExpectBitsHex('even-768-exact', DecimalTextToNumber(
    EvenMidDigits[1] + '.' + Copy(EvenMidDigits, 2, MaxInt) + 'e-308'),
    UInt64($001FFFFFFFFFFFFE));
  ExpectBitsHex('even-768-zeros', DecimalTextToNumber(
    EvenMidDigits[1] + '.' + Copy(EvenMidDigits, 2, MaxInt) + TrailingZeros +
    'e-308'), UInt64($001FFFFFFFFFFFFE));
  ExpectBitsHex('even-768-above', DecimalTextToNumber(
    EvenMidDigits[1] + '.' + Copy(EvenMidDigits, 2, MaxInt) + TrailingZeros +
    '1e-308'), UInt64($001FFFFFFFFFFFFF));

  OddMidpoint := NormalUpperPowerOfTwo.Subtract(TBigInteger.One).Multiply(
    SubnormalPowerOfFive);
  OddMidDigits := OddMidpoint.ToString;
  OddMidBelowDigits := OddMidpoint.Subtract(TBigInteger.One).ToString;
  Expect<Integer>(Length(OddMidDigits)).ToBe(768);
  ExpectBitsHex('odd-768-exact', DecimalTextToNumber(
    OddMidDigits[1] + '.' + Copy(OddMidDigits, 2, MaxInt) + 'e-308'),
    UInt64($0020000000000000));
  ExpectBitsHex('odd-768-zeros', DecimalTextToNumber(
    OddMidDigits[1] + '.' + Copy(OddMidDigits, 2, MaxInt) + TrailingZeros +
    'e-308'), UInt64($0020000000000000));
  ExpectBitsHex('odd-768-below', DecimalTextToNumber(
    OddMidBelowDigits[1] + '.' + Copy(OddMidBelowDigits, 2, MaxInt) +
    TrailingNines + 'e-308'), UInt64($001FFFFFFFFFFFFF));

  // Overflow midpoint (2^54 - 1) * 2^970 (309 digits).
  OverflowMidpoint := NormalUpperPowerOfTwo.Subtract(TBigInteger.One).Multiply(
    OverflowPowerOfTwo);
  OverflowMidDigits := OverflowMidpoint.ToString;
  OverflowBelowDigits := OverflowMidpoint.Subtract(TBigInteger.One).ToString;
  ExpectBitsHex('overflow-zeros', DecimalTextToNumber(
    OverflowMidDigits + '.' + TrailingZeros), UInt64($7FF0000000000000));
  ExpectBitsHex('overflow-below', DecimalTextToNumber(
    OverflowBelowDigits + '.' + TrailingNines), UInt64($7FEFFFFFFFFFFFFF));

  // Cap reached in the integer part while dropped digits cross the decimal
  // point (verifies DroppedDigits - FractionDigits cancellation and sticky).
  ExpectBitsHex('min-mid-cross-dot-zeros', DecimalTextToNumber(
    MinMidDigits + TrailingZeros + '.' + TrailingZeros + 'e-2075'),
    UInt64($0000000000000000));
  ExpectBitsHex('min-mid-cross-dot-above', DecimalTextToNumber(
    MinMidDigits + TrailingZeros + '.' + TrailingZeros + '1e-2075'),
    UInt64($0000000000000001));
  ExpectBitsHex('even-768-cross-dot-zeros', DecimalTextToNumber(
    EvenMidDigits + TrailingZeros + '.' + TrailingZeros + 'e-2075'),
    UInt64($001FFFFFFFFFFFFE));
  ExpectBitsHex('even-768-cross-dot-above', DecimalTextToNumber(
    EvenMidDigits + TrailingZeros + '.' + TrailingZeros + '1e-2075'),
    UInt64($001FFFFFFFFFFFFF));

  // Trailing zeros before a distant non-zero digit remain significant.
  ExpectBitsHex('trailing-zeros-before-nonzero', DecimalTextToNumber(
    '0.5' + TrailingZeros + '1'), DoubleToBits(0.5));

  // Long trailing-zero integer that strips down into Clinger's fast path
  // produces exact 1.0 bits on both fast and exact paths.
  ExpectBitsHex('long-trailing-zeros-fast',
    DecimalTextToNumber('1' + TrailingZeros + 'e-1000'),
    UInt64($3FF0000000000000));
  ExpectBitsHex('long-trailing-zeros-exact',
    ExactDecimalTextToNumber('1' + TrailingZeros + 'e-1000'),
    UInt64($3FF0000000000000));

  // Long fractions and long integers with negative exponents match 1/9 bits.
  LongFraction := '0.' + StringOfChar('1', 50000);
  LongIntegerExponent := StringOfChar('1', 50000) + 'e-50000';
  ExpectBitsHex('long-fraction-value', DecimalTextToNumber(LongFraction),
    UInt64($3FBC71C71C71C71C));
  ExpectBitsHex('long-int-exp-value',
    DecimalTextToNumber(LongIntegerExponent),
    UInt64($3FBC71C71C71C71C));
end;

procedure TNumericTextTests.TestLargeExponentCancellationAndBounds;
const
  OVER_MILLION_ZEROS = 1000001;
  BOUNDARY_PAD_ZEROS = 1000500;
  LONG_EXPONENT_DIGITS = 5000;
var
  SubnormalPowerOfFive, NormalUpperPowerOfTwo, OverflowPowerOfTwo,
  EvenMidpoint, OddMidpoint, OverflowMidpoint: TBigInteger;
  MinMidDigits, EvenMidDigits, OddMidDigits, OddMidBelowDigits,
  OverflowMidDigits, OverflowBelowDigits, MillionZeros, BoundaryZeros,
  MillionOnes, ExponentLeadingZeros, ExponentNines, FractionCancel,
  IntegerCancel: string;
begin
  SubnormalPowerOfFive := TBigInteger.FromInt64(5).Power(
    TBigInteger.FromInt64(1075));
  NormalUpperPowerOfTwo := TBigInteger.One.ShiftLeft(54);
  OverflowPowerOfTwo := TBigInteger.One.ShiftLeft(970);

  MillionZeros := StringOfChar('0', OVER_MILLION_ZEROS);
  BoundaryZeros := StringOfChar('0', BOUNDARY_PAD_ZEROS);
  MillionOnes := StringOfChar('1', OVER_MILLION_ZEROS);
  ExponentLeadingZeros := StringOfChar('0', LONG_EXPONENT_DIGITS);
  ExponentNines := StringOfChar('9', LONG_EXPONENT_DIGITS);

  // Leading fractional zeros and trailing integer zeros cancelling exponents
  // past 1,000,000 (exact, one short, one over, negative signs, and fast vs
  // exact path parity).
  FractionCancel := '0.' + MillionZeros + '1e1000001';
  IntegerCancel := '1' + MillionZeros + 'e-1000001';
  ExpectBitsHex('frac-cancel-exact', DecimalTextToNumber(FractionCancel),
    UInt64($3FB999999999999A));
  ExpectBitsHex('frac-cancel-exact-path',
    ExactDecimalTextToNumber(FractionCancel), UInt64($3FB999999999999A));
  ExpectBitsHex('frac-cancel-over',
    DecimalTextToNumber('0.' + MillionZeros + '1e1000002'),
    UInt64($3FF0000000000000));
  ExpectBitsHex('frac-cancel-short',
    DecimalTextToNumber('0.' + MillionZeros + '1e1000000'),
    DoubleToBits(0.01));
  ExpectBitsHex('neg-frac-cancel-exact',
    DecimalTextToNumber('-' + FractionCancel), UInt64($BFB999999999999A));

  ExpectBitsHex('int-cancel-exact', DecimalTextToNumber(IntegerCancel),
    UInt64($3FF0000000000000));
  ExpectBitsHex('int-cancel-exact-path',
    ExactDecimalTextToNumber(IntegerCancel), UInt64($3FF0000000000000));
  ExpectBitsHex('int-cancel-over',
    DecimalTextToNumber('1' + MillionZeros + 'e-1000002'),
    UInt64($3FB999999999999A));
  ExpectBitsHex('int-cancel-short',
    DecimalTextToNumber('1' + MillionZeros + 'e-1000000'),
    DoubleToBits(10.0));
  ExpectBitsHex('neg-int-cancel-exact',
    DecimalTextToNumber('-' + IntegerCancel), UInt64($BFF0000000000000));

  // Dropped non-zero digits past the 768th cancelled by a negative exponent
  // past -1,000,000.
  ExpectBitsHex('dropped-ones-cancel',
    DecimalTextToNumber(MillionOnes + 'e-1000001'), UInt64($3FBC71C71C71C71C));

  // Range boundaries reached via exponents past 1,000,000: smallest subnormal,
  // +0/-0 underflow, largest finite binary64, and +/-Infinity overflow.
  MinMidDigits := SubnormalPowerOfFive.ToString;
  ExpectBitsHex('subnormal-frac-exact',
    DecimalTextToNumber('0.' + BoundaryZeros + MinMidDigits + 'e1000177'),
    UInt64($0000000000000000));
  ExpectBitsHex('subnormal-frac-sticky',
    DecimalTextToNumber('0.' + BoundaryZeros + MinMidDigits + '0001e1000177'),
    UInt64($0000000000000001));
  ExpectBitsHex('neg-subnormal-frac-exact',
    DecimalTextToNumber('-0.' + BoundaryZeros + MinMidDigits + 'e1000177'),
    UInt64($8000000000000000));
  ExpectBitsHex('neg-subnormal-frac-sticky',
    DecimalTextToNumber('-0.' + BoundaryZeros + MinMidDigits + '0001e1000177'),
    UInt64($8000000000000001));
  ExpectBitsHex('subnormal-int-exact',
    DecimalTextToNumber(MinMidDigits + BoundaryZeros + 'e-1001575'),
    UInt64($0000000000000000));
  ExpectBitsHex('subnormal-int-sticky',
    DecimalTextToNumber(MinMidDigits + BoundaryZeros + '1e-1001576'),
    UInt64($0000000000000001));

  EvenMidpoint := NormalUpperPowerOfTwo.Subtract(
    TBigInteger.FromInt64(3)).Multiply(SubnormalPowerOfFive);
  EvenMidDigits := EvenMidpoint.ToString;
  ExpectBitsHex('even-mid-int-cross-dot-exact',
    DecimalTextToNumber(EvenMidDigits + MillionZeros + '.0000e-1001076'),
    UInt64($001FFFFFFFFFFFFE));
  ExpectBitsHex('even-mid-int-cross-dot-sticky',
    DecimalTextToNumber(EvenMidDigits + MillionZeros + '.0001e-1001076'),
    UInt64($001FFFFFFFFFFFFF));

  OddMidpoint := NormalUpperPowerOfTwo.Subtract(TBigInteger.One).Multiply(
    SubnormalPowerOfFive);
  OddMidDigits := OddMidpoint.ToString;
  OddMidBelowDigits := OddMidpoint.Subtract(TBigInteger.One).ToString;
  ExpectBitsHex('odd-mid-frac-exact',
    DecimalTextToNumber('0.' + BoundaryZeros + OddMidDigits + 'e1000193'),
    UInt64($0020000000000000));
  ExpectBitsHex('odd-mid-frac-below',
    DecimalTextToNumber('0.' + BoundaryZeros + OddMidBelowDigits +
      '9999e1000193'),
    UInt64($001FFFFFFFFFFFFF));

  OverflowMidpoint := NormalUpperPowerOfTwo.Subtract(TBigInteger.One).Multiply(
    OverflowPowerOfTwo);
  OverflowMidDigits := OverflowMidpoint.ToString;
  OverflowBelowDigits := OverflowMidpoint.Subtract(TBigInteger.One).ToString;
  ExpectBitsHex('overflow-frac-exact',
    DecimalTextToNumber('0.' + BoundaryZeros + OverflowMidDigits + 'e1000809'),
    UInt64($7FF0000000000000));
  ExpectBitsHex('overflow-frac-below',
    DecimalTextToNumber('0.' + BoundaryZeros + OverflowBelowDigits +
      '9999e1000809'),
    UInt64($7FEFFFFFFFFFFFFF));
  ExpectBitsHex('neg-overflow-frac-exact',
    DecimalTextToNumber('-0.' + BoundaryZeros + OverflowMidDigits + 'e1000809'),
    UInt64($FFF0000000000000));
  ExpectBitsHex('neg-overflow-frac-below',
    DecimalTextToNumber('-0.' + BoundaryZeros + OverflowBelowDigits +
      '9999e1000809'),
    UInt64($FFEFFFFFFFFFFFFF));
  ExpectBitsHex('overflow-int-exact',
    DecimalTextToNumber(OverflowMidDigits + BoundaryZeros + 'e-1000500'),
    UInt64($7FF0000000000000));
  ExpectBitsHex('overflow-int-below',
    DecimalTextToNumber(OverflowBelowDigits + '9999' + BoundaryZeros +
      'e-1000504'),
    UInt64($7FEFFFFFFFFFFFFF));

  // Exponents with thousands of digits (leading zeros and extreme uncancelled
  // exponents) must neither mis-parse nor overflow Int64.
  ExpectBitsHex('exp-leading-zeros-pos',
    DecimalTextToNumber('0.' + MillionZeros + '1e+' + ExponentLeadingZeros +
      '1000001'),
    UInt64($3FB999999999999A));
  ExpectBitsHex('exp-leading-zeros-neg',
    DecimalTextToNumber('1' + MillionZeros + 'e-' + ExponentLeadingZeros +
      '1000001'),
    UInt64($3FF0000000000000));
  ExpectBitsHex('exp-extreme-pos',
    DecimalTextToNumber('1e100000000000000000000'),
    UInt64($7FF0000000000000));
  ExpectBitsHex('exp-extreme-neg',
    DecimalTextToNumber('1e-100000000000000000000'),
    UInt64($0000000000000000));
  ExpectBitsHex('exp-thousands-pos',
    DecimalTextToNumber('0.' + MillionZeros + '1e' + ExponentNines),
    UInt64($7FF0000000000000));
  ExpectBitsHex('exp-thousands-neg',
    DecimalTextToNumber('1' + MillionZeros + 'e-' + ExponentNines),
    UInt64($0000000000000000));
  ExpectBitsHex('neg-exp-thousands-pos',
    DecimalTextToNumber('-0.' + MillionZeros + '1e' + ExponentNines),
    UInt64($FFF0000000000000));
  ExpectBitsHex('neg-exp-thousands-neg',
    DecimalTextToNumber('-1' + MillionZeros + 'e-' + ExponentNines),
    UInt64($8000000000000000));
  // An exponent of 10^15 and its neighbours beside a million digits that
  // cancel only a part of it.
  ExpectBitsHex('exp-1e15-frac-zeros',
    DecimalTextToNumber('0.' + MillionZeros + '1e1000000000000000'),
    UInt64($7FF0000000000000));
  ExpectBitsHex('neg-exp-1e15-frac-zeros',
    DecimalTextToNumber('-0.' + MillionZeros + '1e1000000000000000'),
    UInt64($FFF0000000000000));
  ExpectBitsHex('exp-1e15-int-zeros',
    DecimalTextToNumber('1' + MillionZeros + 'e-1000000000000000'),
    UInt64($0000000000000000));
  ExpectBitsHex('neg-exp-1e15-int-zeros',
    DecimalTextToNumber('-1' + MillionZeros + 'e-1000000000000000'),
    UInt64($8000000000000000));
  ExpectBitsHex('exp-1e15-less-one-frac-zeros',
    DecimalTextToNumber('0.' + MillionZeros + '1e999999999999999'),
    UInt64($7FF0000000000000));
  ExpectBitsHex('exp-1e15-plus-one-frac-zeros',
    DecimalTextToNumber('0.' + MillionZeros + '1e1000000000000001'),
    UInt64($7FF0000000000000));
  ExpectBitsHex('exp-int64-high',
    DecimalTextToNumber('1e9223372036854775807'), UInt64($7FF0000000000000));
  ExpectBitsHex('exp-int64-low',
    DecimalTextToNumber('-1e-9223372036854775808'), UInt64($8000000000000000));
  ExpectBitsHex('zero-exp-thousands-pos',
    DecimalTextToNumber('0e' + ExponentNines), UInt64($0000000000000000));
  ExpectBitsHex('neg-zero-exp-thousands-pos',
    DecimalTextToNumber('-0e' + ExponentNines), UInt64($8000000000000000));
end;

type
  EStepAborted = class(Exception);

var
  GStepCallCount: Integer;

procedure CountDecimalStep;
begin
  Inc(GStepCallCount);
end;

procedure AbortDecimalStep;
begin
  Inc(GStepCallCount);
  raise EStepAborted.Create('step limit');
end;

procedure TNumericTextTests.TestLongDecimalStepCallback;
var
  LongFraction, LongInteger, LongExponent: string;
  Aborted: Boolean;
begin
  LongFraction := '0.' + StringOfChar('1', (1 shl 20) + 16);
  LongInteger := StringOfChar('1', (1 shl 20) + 16);
  LongExponent := '1e' + StringOfChar('0', (1 shl 20) + 16) + '5';

  GStepCallCount := 0;
  ExpectBitsHex('step-fraction-value',
    DecimalTextToNumber(LongFraction, @CountDecimalStep),
    UInt64($3FBC71C71C71C71C));
  Expect<Integer>(GStepCallCount).ToBe(1);

  GStepCallCount := 0;
  ExpectBitsHex('step-integer-value',
    DecimalTextToNumber(LongInteger, @CountDecimalStep),
    UInt64($7FF0000000000000));
  Expect<Integer>(GStepCallCount).ToBe(1);

  GStepCallCount := 0;
  ExpectBitsHex('step-exponent-value',
    DecimalTextToNumber(LongExponent, @CountDecimalStep),
    DoubleToBits(100000.0));
  Expect<Integer>(GStepCallCount).ToBe(1);

  GStepCallCount := 0;
  Aborted := False;
  try
    DecimalTextToNumber(LongFraction, @AbortDecimalStep);
  except
    on EStepAborted do
      Aborted := True;
  end;
  Expect<Boolean>(Aborted).ToBe(True);
  Expect<Integer>(GStepCallCount).ToBe(1);
end;

var
  GNumericCancelChecks: Integer;
  GNumericCancelLimit: Integer;

function NumericCancelCheck: Boolean;
begin
  Inc(GNumericCancelChecks);
  Result := (GNumericCancelLimit > 0) and
    (GNumericCancelChecks >= GNumericCancelLimit);
end;

procedure TNumericTextTests.TestTryNumericCharsCancelCheck;
var
  LongText: string;
  Value: Double;
begin
  LongText := StringOfChar(' ', 40000) + StringOfChar('0', 40000) + '42' +
    StringOfChar(' ', 40000);
  GNumericCancelChecks := 0;
  GNumericCancelLimit := 0;
  Expect<Boolean>(TryStringToNumberChars(PWideChar(LongText), Length(LongText),
    @NumericCancelCheck, Value)).ToBe(True);
  Expect<Double>(Value).ToBe(42.0);
  Expect<Boolean>(GNumericCancelChecks >= 6).ToBe(True);

  GNumericCancelChecks := 0;
  GNumericCancelLimit := 2;
  Expect<Boolean>(TryStringToNumberChars(PWideChar(LongText), Length(LongText),
    @NumericCancelCheck, Value)).ToBe(False);

  LongText := '0x' + StringOfChar('0', 40000) + '10';
  GNumericCancelChecks := 0;
  GNumericCancelLimit := 0;
  Expect<Boolean>(TryStringToNumberChars(PWideChar(LongText), Length(LongText),
    @NumericCancelCheck, Value)).ToBe(True);
  Expect<Double>(Value).ToBe(16.0);
  Expect<Boolean>(GNumericCancelChecks >= 2).ToBe(True);

  GNumericCancelChecks := 0;
  GNumericCancelLimit := 1;
  Expect<Boolean>(TryStringToNumberChars(PWideChar(LongText), Length(LongText),
    @NumericCancelCheck, Value)).ToBe(False);

  LongText := StringOfChar('0', 40000) + '1.5';
  GNumericCancelChecks := 0;
  GNumericCancelLimit := 0;
  Expect<Boolean>(TryDecimalTextToNumberChars(PWideChar(LongText),
    Length(LongText), @NumericCancelCheck, Value)).ToBe(True);
  Expect<Double>(Value).ToBe(1.5);
  Expect<Boolean>(GNumericCancelChecks >= 2).ToBe(True);

  GNumericCancelChecks := 0;
  GNumericCancelLimit := 1;
  Expect<Boolean>(TryDecimalTextToNumberChars(PWideChar(LongText),
    Length(LongText), @NumericCancelCheck, Value)).ToBe(False);
end;

procedure ExpectSameAsExact(const AText: string);
begin
  Expect<string>(AText + ' -> ' + IntToHex(DoubleToBits(
    DecimalTextToNumber(AText)), 16)).ToBe(AText + ' -> ' + IntToHex(
    DoubleToBits(ExactDecimalTextToNumber(AText)), 16));
end;

// A fixed-seed linear congruential step (Knuth's MMIX constants); the
// arithmetic wraps by design.
{$PUSH}{$Q-}{$R-}
function NextPseudoRandom(var AState: UInt64; const ABound: Integer): Integer;
begin
  AState := AState * UInt64(6364136223846793005) +
    UInt64(1442695040888963407);
  Result := Integer((AState shr 33) mod UInt64(ABound));
end;
{$POP}

procedure TNumericTextTests.TestFastPathMatchesExactConversion;
const
  BOUNDARIES: array[0..21] of string = (
    '1', '-1', '1.5', '0.1', '123.456', '-0.000001', '1e22', '1e23',
    '1e-22', '1e-23', '9007199254740992', '9007199254740993',
    '9007199254740992e22', '9007199254740992e-22', '9007199254740991e15',
    '9007199254740991e16', '1e15', '1e16', '7e15', '9999999999999999999',
    '99999999999999999999', '4.35e-20');
var
  I, DigitCount, Exponent, DigitIndex: Integer;
  State: UInt64;
  Digits: string;
begin
  for I := Low(BOUNDARIES) to High(BOUNDARIES) do
    ExpectSameAsExact(BOUNDARIES[I]);

  // Every digit count the fast path reads, and every exponent around it.
  State := 1785;
  for I := 1 to 5000 do
  begin
    DigitCount := 1 + NextPseudoRandom(State, 20);
    Exponent := NextPseudoRandom(State, 61) - 30;
    SetLength(Digits, DigitCount);
    for DigitIndex := 1 to DigitCount do
      Digits[DigitIndex] := Char(Ord('0') + NextPseudoRandom(State, 10));
    if Digits[1] = '0' then
      Digits[1] := '1';
    ExpectSameAsExact(Digits + 'e' + IntToStr(Exponent));
    ExpectSameAsExact(Copy(Digits, 1, (DigitCount + 1) div 2) + '.' +
      Copy(Digits, (DigitCount + 1) div 2 + 1, DigitCount) + 'e' +
      IntToStr(Exponent));
  end;
end;

procedure TNumericTextTests.TestShortDecimalAllocations;
var
  Value: Double;
  Allocations: Int64;
begin
  // A source literal such as `1` used to cost a BigInteger long division:
  // more than a hundred allocations for one digit.
  StartCountingAllocations;
  Value := DecimalTextToNumber('1');
  Value := Value + DecimalTextToNumber('30000');
  {$IF DEFINED(GOCCIA_CPU_X86_64) OR DEFINED(GOCCIA_CPU_AARCH64)}
  // A fraction takes the fast path only where one division rounds once.
  Value := Value + DecimalTextToNumber('1.25');
  Allocations := StopCountingAllocations;
  Expect<Double>(Value).ToBe(30002.25);
  {$ELSE}
  Allocations := StopCountingAllocations;
  Expect<Double>(Value).ToBe(30001);
  {$ENDIF}
  if Allocations > 6 then
    Fail(Format('%d allocations; expected at most 6', [Allocations]));
end;

// The conversion's result must not depend on the floating-point rounding
// mode a host left set.
procedure TNumericTextTests.TestEveryRoundingModeConvertsToNearest;
const
  INPUTS: array[0..5] of string = ('0.1', '1.25', '3.14159', '1e22',
    '123456789012345e-17', '9007199254740993');
  MODES: array[0..3] of TFPURoundingMode = (rmNearest, rmDown, rmUp,
    rmTruncate);
var
  Expected: array[0..5] of UInt64;
  Previous: TFPURoundingMode;
  I, M: Integer;
begin
  for I := 0 to High(INPUTS) do
    Expected[I] := DoubleToBits(ExactDecimalTextToNumber(INPUTS[I]));
  Previous := GetRoundMode;
  try
    for M := 0 to High(MODES) do
    begin
      SetRoundMode(MODES[M]);
      for I := 0 to High(INPUTS) do
        if DoubleToBits(DecimalTextToNumber(INPUTS[I])) <> Expected[I] then
          Fail(Format('%s under rounding mode %d', [INPUTS[I], Ord(MODES[M])]));
    end;
  finally
    SetRoundMode(Previous);
  end;
  Expect<Boolean>(True).ToBe(True);
end;

procedure TNumericTextTests.TestShortestNumberFormatting;
begin
  Expect<string>(NumberToString(BitsToDouble(
    UInt64($0000000000000001)))).ToBe('5e-324');
  Expect<string>(NumberToString(BitsToDouble(
    UInt64($000FFFFFFFFFFFFF)))).ToBe('2.225073858507201e-308');
  Expect<string>(NumberToString(BitsToDouble(
    UInt64($0010000000000000)))).ToBe('2.2250738585072014e-308');
  Expect<string>(NumberToString(BitsToDouble(
    UInt64($3FB999999999999A)))).ToBe('0.1');
  Expect<string>(NumberToString(BitsToDouble(
    UInt64($3FD3333333333334)))).ToBe('0.30000000000000004');
  Expect<string>(NumberToString(BitsToDouble(
    UInt64($4340000000000000)))).ToBe('9007199254740992');
  Expect<string>(NumberToString(BitsToDouble(
    UInt64($7FEFFFFFFFFFFFFF)))).ToBe('1.7976931348623157e+308');
  Expect<string>(NumberToString(BitsToDouble(
    UInt64($8000000000000000)))).ToBe('0');
end;

procedure TNumericTextTests.TestIntegerFormatting;
const
  BOUNDARIES: array[0..17] of Int64 = (
    0, 1, -1, 9, 10, -10, 99, 100, 2147483647, -2147483648, 2147483648,
    4294967295, 4294967296, 9007199254740991, -9007199254740991,
    999999999999999999, High(Int64), Low(Int64));
var
  I: Integer;
  Power: Int64;
begin
  Expect<string>(IntegerToString(0)).ToBe('0');
  Expect<string>(IntegerToString(-1)).ToBe('-1');
  Expect<string>(IntegerToString(1234567890)).ToBe('1234567890');
  Expect<string>(IntegerToString(High(Int64))).ToBe('9223372036854775807');
  Expect<string>(IntegerToString(Low(Int64))).ToBe('-9223372036854775808');

  for I := Low(BOUNDARIES) to High(BOUNDARIES) do
    Expect<string>(IntegerToString(BOUNDARIES[I])).ToBe(
      string(IntToStr(BOUNDARIES[I])));

  // Every digit count, on both sides of each power of ten.
  Power := 1;
  for I := 1 to 18 do
  begin
    Power := Power * 10;
    Expect<string>(IntegerToString(Power - 1)).ToBe(string(IntToStr(Power - 1)));
    Expect<string>(IntegerToString(Power)).ToBe(string(IntToStr(Power)));
    Expect<string>(IntegerToString(-Power)).ToBe(string(IntToStr(-Power)));
    Expect<string>(IntegerToString(-Power - 1)).ToBe(
      string(IntToStr(-Power - 1)));
  end;
end;

procedure TNumericTextTests.TestSignedZero;
begin
  Expect<Boolean>(IsNegativeZero(StringToNumber('-0'))).ToBe(True);
  Expect<Boolean>(IsNegativeZero(StringToNumber('-0.00'))).ToBe(True);
  Expect<Boolean>(IsPositiveZero(StringToNumber('+0'))).ToBe(True);
  Expect<Boolean>(IsPositiveZero(StringToNumber('0'))).ToBe(True);
end;

procedure TNumericTextTests.TestInvalidInput;
begin
  Expect<Boolean>(IsNan(StringToNumber('abc'))).ToBe(True);
  Expect<Boolean>(IsNan(StringToNumber('.'))).ToBe(True);
  Expect<Boolean>(IsNan(StringToNumber('+'))).ToBe(True);
  Expect<Boolean>(IsNan(StringToNumber('-'))).ToBe(True);
  Expect<Boolean>(IsNan(StringToNumber('1_000'))).ToBe(True);
  Expect<Boolean>(IsNan(StringToNumber('1,000'))).ToBe(True);
  Expect<Boolean>(IsNan(StringToNumber('1.5d'))).ToBe(True);
  Expect<Boolean>(IsNan(StringToNumber('0x1p4'))).ToBe(True);
end;

begin
  TestRunnerProgram.AddSuite(TNumericTextTests.Create('NumericText'));
  TestRunnerProgram.Run;

  ExitCode := TestResultToExitCode;
end.
