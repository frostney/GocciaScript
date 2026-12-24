unit NumericText;

{$I Shared.inc}

interface

uses
  SysUtils,

  BigInteger;

type
  TNumericCancelCheck = function: Boolean;

function CreateInvariantFormatSettings: TFormatSettings;

// Uses each compiler's native RTL name for parsing an unsigned 64-bit value.
function TryTextToUInt64(const AText: string; out AValue: UInt64): Boolean;

// Converts a grammar-valid decimal numeral to the nearest binary64 value using
// round-to-nearest, ties-to-even. Invalid decimal text returns NaN. Callers
// with a narrower grammar (source literals, JSON, TOML) validate that grammar
// before delegating the decimal value conversion here. Leading zeros (and
// trailing zeros when nothing is truncated) are stripped and at most 768
// significant digits plus one sticky digit reach the exact rational
// conversion, so conversion time is linear in the input length. AStep, when
// given, is called every 2^20 characters during the scan so a caller with
// limits of its own (a compile) can stop conversion by raising from it. Every
// other caller leaves it out.
function DecimalTextToNumber(const AText: string;
  const AStep: TBigIntegerStep = nil): Double;

// DecimalTextToNumber without Clinger's fast path: every value goes through
// the exact rational conversion after the same 768-significant-digit plus
// sticky-digit scan. The unit tests compare fast-path and exact-path results.
function ExactDecimalTextToNumber(const AText: string): Double;

// Decimal text of an integer, written as UTF-16 code units directly.
// SysUtils.IntToStr returns an AnsiString, and assigning that to a
// UnicodeString converts through the string manager on every call. Use this
// for a property key or any other text built on a hot path.
function IntegerToString(const AValue: Int64): string;

// ES2026 Number::toString for radix 10. The result is the shortest decimal
// representation that round-trips to AValue, laid out using ECMAScript's
// fixed/scientific notation thresholds.
function NumberToString(const AValue: Double): string;

// Converts a String to a Number following the ECMA-262 StringToNumber
// abstract operation and the StringNumericLiteral grammar. Returns a raw
// Double (NaN for any input that is not a StringNumericLiteral) and performs
// no value-object allocation, so runtime primitive coercion and compile-time
// constant folding can share a single implementation instead of each keeping
// its own partial parser.
function StringToNumber(const AText: string): Double;
function TryDecimalTextToNumberChars(const AChars: PWideChar;
  const ALength: Integer; const ACancel: TNumericCancelCheck;
  out ANumber: Double): Boolean;
function TryStringToNumberChars(const AChars: PWideChar;
  const ALength: Integer; const ACancel: TNumericCancelCheck;
  out ANumber: Double): Boolean;

// The value of a NonDecimalIntegerLiteral's text (0b, 0o or 0x and its
// digits, no sign, no whitespace and no separators), or NaN when it is not
// one: StringToNumber's conversion without its trim, which reads the whole
// text. AStep, when given, is called every 2^20 digits as the digits are
// checked and converted (TBigInteger's radix steps), for a caller with limits
// of its own (a compile) that stops the conversion by raising from it.
function NonDecimalIntegerTextToNumber(const AText: string;
  const AStep: TBigIntegerStep = nil): Double;

implementation

uses
  Math,

  NumberBits,
  TextSemantics;

const
  INFINITY_TEXT = 'Infinity';
  { The cap on the explicit exponent TryDecimalComponents reads. The digits of
    the text move that exponent before it is used: fraction digits lower it,
    dropped integer digits and trimmed trailing zeros raise it. The routine
    indexes the text with an Integer, so the digits move it by less than
    2^31 + 768 either way. The cap must meet two conditions. The cap minus
    that shift stays far outside the binary64 decimal order range (about
    1,100 with the stored digits), so an exponent at the cap ends as Infinity
    or zero whatever digits surround it. And the exponent is multiplied only
    while it is below the cap, so it reaches at most (cap - 1) * 10 + 9
    before it is clamped, which must stay below High(Int64); the exponent
    digits after that are skipped. 10^15 meets both; a wider text index
    needs the first one checked again. }
  DECIMAL_EXPONENT_CLAMP = Int64(1000000000000000);
  { the digits TryNonDecimalIntegerToNumber checks between two calls of its
    step (a mask: a power of two less one) }
  NON_DECIMAL_STEP_MASK = (1 shl 20) - 1;
  { the characters TryDecimalComponents reads between two calls of its step
    when the caller supplied one (a mask: a power of two less one) }
  DECIMAL_STEP_MASK = (1 shl 20) - 1;
  { Any binary64 midpoint (2m + 1) * 2^k with 0 <= m < 2^53 and
    -1075 <= k <= 970 has at most 768 significant decimal digits
    ((2^54 - 1) * 5^1075 has 768 digits; 2^-1075 has 752; integer midpoints
    up to 2^1024 have at most 309). Keeping 768 significant digits plus one
    sticky digit ('1') whenever any later non-zero digit exists preserves the
    exact ordering against every binary64 midpoint, so round-to-nearest-even
    produces the identical bit pattern while bounding exact arithmetic to a
    constant digit count. }
  MAX_SIGNIFICANT_DECIMAL_DIGITS = 768;
  DOUBLE_MINIMUM_DECIMAL_ORDER = -324;
  DOUBLE_MAXIMUM_DECIMAL_ORDER = 308;
  DOUBLE_EXPONENT_BIAS = 1023;
  DOUBLE_EXPONENT_BITS = 11;
  DOUBLE_MANTISSA_BITS = 52;
  DOUBLE_MAXIMUM_EXPONENT = 1023;
  DOUBLE_MINIMUM_NORMAL_EXPONENT = -1022;
  DOUBLE_SUBNORMAL_SHIFT = 1074;
  RYU_DOUBLE_POWER_OF_FIVE_BIT_COUNT = 125;
  RYU_POWER_OF_FIVE_TABLE_SIZE = 26;
  // Clinger's fast path: 19 digits always fit a UInt64; 2^53 is the largest
  // integer below which every integer is a binary64 value; 10^22 is the
  // largest exact binary64 power of ten (5^22 < 2^53); 10^15 is the largest
  // power of ten whose product with a significand of 1 stays below 2^53.
  FAST_PATH_MAXIMUM_DIGITS = 19;
  EXACT_DOUBLE_INTEGER_LIMIT = UInt64(1) shl 53;
  EXACT_POWER_OF_TEN_LIMIT = 22;
  EXACT_INTEGER_POWER_OF_TEN_LIMIT = 15;

type
  TRyuDecimal = record
    Mantissa: UInt64;
    Exponent: Integer;
  end;

  TUInt128Parts = record
    Low: UInt64;
    High: UInt64;
  end;

  TDecimalComponents = record
    Negative: Boolean;
    DigitCount: Integer;
    DecimalExponent: Int64;
    HasTruncatedNonZero: Boolean;
    Digits: array[0..MAX_SIGNIFICANT_DECIMAL_DIGITS] of Char;
  end;

const
  // Copyright 2018 Ulf Adams. This is a direct Pascal port of the binary64
  // shortest-conversion core from Ryu commit
  // 4c0618b0e44f7ef027ebae05d2cc7812048f7c8f, used under the Boost Software
  // License 1.0:
  //
  // Permission is hereby granted, free of charge, to any person or organization
  // obtaining a copy of the software and accompanying documentation covered by
  // this license (the "Software") to use, reproduce, display, distribute,
  // execute, and transmit the Software, and to prepare derivative works of the
  // Software, and to permit third-parties to whom the Software is furnished to
  // do so, all subject to the following:
  //
  // The copyright notices in the Software and this entire statement, including
  // the above license grant, this restriction and the following disclaimer,
  // must be included in all copies of the Software, in whole or in part, and all
  // derivative works of the Software, unless such copies or derivative works
  // are solely in the form of machine-executable object code generated by a
  // source language processor.
  //
  // THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
  // IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
  // FITNESS FOR A PARTICULAR PURPOSE, TITLE AND NON-INFRINGEMENT. IN NO EVENT
  // SHALL THE COPYRIGHT HOLDERS OR ANYONE DISTRIBUTING THE SOFTWARE BE LIABLE
  // FOR ANY DAMAGES OR OTHER LIABILITY, WHETHER IN CONTRACT, TORT OR OTHERWISE,
  // ARISING FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER
  // DEALINGS IN THE SOFTWARE.
  RYU_INVERSE_POWER_OF_FIVE_SPLIT: array[0..14] of TUInt128Parts = (
    (Low: UInt64($0000000000000001); High: UInt64($2000000000000000)),
    (Low: UInt64($52A6C95FC0655034); High: UInt64($18C240C4AECB13BB)),
    (Low: UInt64($7CA8D50071DFC806); High: UInt64($1327FC58DA0F6FF5)),
    (Low: UInt64($6520247D3556476E); High: UInt64($1DA48CE468E7C702)),
    (Low: UInt64($6139CDD76802E6E9); High: UInt64($16EF5B40C2FC7779)),
    (Low: UInt64($F951A7FF43DE8C79); High: UInt64($11BEBDF578B2F391)),
    (Low: UInt64($7BE8BEE8D6E957E8); High: UInt64($1B758D848FAC54B0)),
    (Low: UInt64($8BD3F9E999A423EA); High: UInt64($153EDA614071A3B7)),
    (Low: UInt64($0848F973CB3EE3CE); High: UInt64($10701BD527B4978C)),
    (Low: UInt64($153285EBB9EFBFA2); High: UInt64($196FBB9BB44DB44D)),
    (Low: UInt64($ADEEE7F86C07B696); High: UInt64($13AE3591F5B4D936)),
    (Low: UInt64($4D686A4EAF182222); High: UInt64($1E74404F3DAADA91)),
    (Low: UInt64($98C0A106E09EBD9F); High: UInt64($17900EA4FDA7C257)),
    (Low: UInt64($8F20E37371497D0E); High: UInt64($123B140576D820B2)),
    (Low: UInt64($B043138134743D85); High: UInt64($1C35F4275F7A29AD))
  );

  RYU_INVERSE_POWER_OF_FIVE_OFFSETS: array[0..21] of UInt32 = (
    UInt32($54544554), UInt32($04055545), UInt32($10041000), UInt32($00400414),
    UInt32($40010000), UInt32($41155555), UInt32($00000454), UInt32($00010044),
    UInt32($40000000), UInt32($44000041), UInt32($50454450), UInt32($55550054),
    UInt32($51655554), UInt32($40004000), UInt32($01000001), UInt32($00010500),
    UInt32($51515411), UInt32($05555554), UInt32($50411500), UInt32($40040000),
    UInt32($05040110), UInt32($00000000)
  );

  RYU_POWER_OF_FIVE_SPLIT: array[0..12] of TUInt128Parts = (
    (Low: UInt64($0000000000000000); High: UInt64($1000000000000000)),
    (Low: UInt64($0000000000000000); High: UInt64($14ADF4B7320334B9)),
    (Low: UInt64($0E549208B31ADB10); High: UInt64($1ABA4714957D300D)),
    (Low: UInt64($6DC6AD264D8F0866); High: UInt64($1145B7E285BF98F5)),
    (Low: UInt64($EB1DBD923D8596CA); High: UInt64($1652EFDC6018A1FC)),
    (Low: UInt64($B4C1B80B22AE923C); High: UInt64($1CDA62055B2D9D83)),
    (Low: UInt64($5BB28B4E8F7E4C30); High: UInt64($12A5568B9F52F416)),
    (Low: UInt64($F08AED437682D4FB); High: UInt64($1819651531F9E78F)),
    (Low: UInt64($B4EE134AD99BF150); High: UInt64($1F25C186A6F04C28)),
    (Low: UInt64($16499ECB70C25F03); High: UInt64($1420EB449C8842E6)),
    (Low: UInt64($85A56EAD360865B0); High: UInt64($1A03FDE214CAF085)),
    (Low: UInt64($093DB1D57999890B); High: UInt64($10CFEB353A97DAD8)),
    (Low: UInt64($CF38BB735E3F36AC); High: UInt64($15BAAF44FA52673E))
  );

  RYU_POWER_OF_FIVE_OFFSETS: array[0..20] of UInt32 = (
    UInt32($00000000), UInt32($00000000), UInt32($00000000), UInt32($00000000),
    UInt32($40000000), UInt32($59695995), UInt32($55545555), UInt32($56555515),
    UInt32($41150504), UInt32($40555410), UInt32($44555145), UInt32($44504540),
    UInt32($45555550), UInt32($40004000), UInt32($96440440), UInt32($55565565),
    UInt32($54454045), UInt32($40154151), UInt32($55559155), UInt32($51405555),
    UInt32($00000105)
  );

  RYU_SMALL_POWER_OF_FIVE: array[0..RYU_POWER_OF_FIVE_TABLE_SIZE - 1] of UInt64 = (
    UInt64($0000000000000001), UInt64($0000000000000005),
    UInt64($0000000000000019), UInt64($000000000000007D),
    UInt64($0000000000000271), UInt64($0000000000000C35),
    UInt64($0000000000003D09), UInt64($000000000001312D),
    UInt64($000000000005F5E1), UInt64($00000000001DCD65),
    UInt64($00000000009502F9), UInt64($0000000002E90EDD),
    UInt64($000000000E8D4A51), UInt64($0000000048C27395),
    UInt64($000000016BCC41E9), UInt64($000000071AFD498D),
    UInt64($0000002386F26FC1), UInt64($000000B1A2BC2EC5),
    UInt64($000003782DACE9D9), UInt64($00001158E460913D),
    UInt64($000056BC75E2D631), UInt64($0001B1AE4D6E2EF5),
    UInt64($000878678326EAC9), UInt64($002A5A058FC295ED),
    UInt64($00D3C21BCECCEDA1), UInt64($0422CA8B0A00A425)
  );

function CreateInvariantFormatSettings: TFormatSettings;
begin
  {$IFDEF FPC}
  Result := DefaultFormatSettings;
  {$ELSE}
  Result := TFormatSettings.Invariant;
  {$ENDIF}
  Result.DecimalSeparator := '.';
end;

function TryTextToUInt64(const AText: string; out AValue: UInt64): Boolean;
begin
  {$IFDEF FPC}
  Result := TryStrToQWord(AText, AValue);
  {$ELSE}
  Result := TryStrToUInt64(AText, AValue);
  {$ENDIF}
end;

{$Q-}{$R-}

function RyuDecimalLength(const AValue: UInt64): Integer;
begin
  if AValue >= UInt64(10000000000000000) then Exit(17);
  if AValue >= UInt64(1000000000000000) then Exit(16);
  if AValue >= UInt64(100000000000000) then Exit(15);
  if AValue >= UInt64(10000000000000) then Exit(14);
  if AValue >= UInt64(1000000000000) then Exit(13);
  if AValue >= UInt64(100000000000) then Exit(12);
  if AValue >= UInt64(10000000000) then Exit(11);
  if AValue >= UInt64(1000000000) then Exit(10);
  if AValue >= UInt64(100000000) then Exit(9);
  if AValue >= UInt64(10000000) then Exit(8);
  if AValue >= UInt64(1000000) then Exit(7);
  if AValue >= UInt64(100000) then Exit(6);
  if AValue >= UInt64(10000) then Exit(5);
  if AValue >= UInt64(1000) then Exit(4);
  if AValue >= UInt64(100) then Exit(3);
  if AValue >= UInt64(10) then Exit(2);
  Result := 1;
end;

function RyuPowerOfFiveBits(const AExponent: Integer): Integer; {$IFDEF FPC}inline;{$ENDIF}
begin
  Result := (UInt32(AExponent) * UInt32(1217359) shr 19) + 1;
end;

function RyuLog10PowerOfTwo(const AExponent: Integer): UInt32; {$IFDEF FPC}inline;{$ENDIF}
begin
  Result := UInt32(AExponent) * UInt32(78913) shr 18;
end;

function RyuLog10PowerOfFive(const AExponent: Integer): UInt32; {$IFDEF FPC}inline;{$ENDIF}
begin
  Result := UInt32(AExponent) * UInt32(732923) shr 20;
end;

function RyuMultiply128(const ALeft, ARight: UInt64;
  out AHigh: UInt64): UInt64;
var
  LeftLow, LeftHigh, RightLow, RightHigh: UInt32;
  ProductLowLow, ProductLowHigh, ProductHighLow, ProductHighHigh: UInt64;
  ProductLowLowLow, ProductLowLowHigh: UInt32;
  MiddleLow, MiddleHigh: UInt64;
  MiddleLowLow, MiddleLowHigh, MiddleHighLow, MiddleHighHigh: UInt32;
begin
  LeftLow := UInt32(ALeft);
  LeftHigh := UInt32(ALeft shr 32);
  RightLow := UInt32(ARight);
  RightHigh := UInt32(ARight shr 32);

  ProductLowLow := UInt64(LeftLow) * RightLow;
  ProductLowHigh := UInt64(LeftLow) * RightHigh;
  ProductHighLow := UInt64(LeftHigh) * RightLow;
  ProductHighHigh := UInt64(LeftHigh) * RightHigh;

  ProductLowLowLow := UInt32(ProductLowLow);
  ProductLowLowHigh := UInt32(ProductLowLow shr 32);

  MiddleLow := ProductHighLow + ProductLowLowHigh;
  MiddleLowLow := UInt32(MiddleLow);
  MiddleLowHigh := UInt32(MiddleLow shr 32);

  MiddleHigh := ProductLowHigh + MiddleLowLow;
  MiddleHighLow := UInt32(MiddleHigh);
  MiddleHighHigh := UInt32(MiddleHigh shr 32);

  AHigh := ProductHighHigh + MiddleLowHigh + MiddleHighHigh;
  Result := UInt64(MiddleHighLow) shl 32 or ProductLowLowLow;
end;

function RyuShiftRight128(const ALow, AHigh: UInt64;
  const ADistance: Integer): UInt64; {$IFDEF FPC}inline;{$ENDIF}
begin
  Result := AHigh shl (64 - ADistance) or ALow shr ADistance;
end;

function RyuMultiplyShift(const AMantissa: UInt64;
  const AMultiplier: TUInt128Parts; const ADistance: Integer): UInt64;
var
  HighProduct, LowProduct, HighCarry, Sum: UInt64;
begin
  LowProduct := RyuMultiply128(AMantissa, AMultiplier.High, HighProduct);
  RyuMultiply128(AMantissa, AMultiplier.Low, HighCarry);
  Sum := HighCarry + LowProduct;
  if Sum < HighCarry then
    Inc(HighProduct);
  Result := RyuShiftRight128(Sum, HighProduct, ADistance - 64);
end;

function RyuMultiplyShiftBounds(const AMantissa: UInt64;
  const AMultiplier: TUInt128Parts; const ADistance: Integer;
  out AUpper, ALower: UInt64; const ALowerShift: UInt32): UInt64;
begin
  AUpper := RyuMultiplyShift(4 * AMantissa + 2, AMultiplier, ADistance);
  ALower := RyuMultiplyShift(4 * AMantissa - 1 - ALowerShift,
    AMultiplier, ADistance);
  Result := RyuMultiplyShift(4 * AMantissa, AMultiplier, ADistance);
end;

procedure RyuComputePowerOfFive(const AExponent: UInt32;
  out AResult: TUInt128Parts);
var
  Base, BaseExponent, Offset, Delta: UInt32;
  Multiplier: TUInt128Parts;
  SmallPower, LowProduct, LowBaseProduct, HighProduct, CarryProduct,
  Sum: UInt64;
  Adjustment: UInt32;
begin
  Base := AExponent div RYU_POWER_OF_FIVE_TABLE_SIZE;
  BaseExponent := Base * RYU_POWER_OF_FIVE_TABLE_SIZE;
  Offset := AExponent - BaseExponent;
  Multiplier := RYU_POWER_OF_FIVE_SPLIT[Base];
  if Offset = 0 then
  begin
    AResult := Multiplier;
    Exit;
  end;

  SmallPower := RYU_SMALL_POWER_OF_FIVE[Offset];
  LowProduct := RyuMultiply128(SmallPower, Multiplier.High, HighProduct);
  LowBaseProduct := RyuMultiply128(SmallPower, Multiplier.Low, CarryProduct);
  Sum := CarryProduct + LowProduct;
  if Sum < CarryProduct then
    Inc(HighProduct);

  Delta := RyuPowerOfFiveBits(AExponent) - RyuPowerOfFiveBits(BaseExponent);
  Adjustment := (RYU_POWER_OF_FIVE_OFFSETS[AExponent div 16] shr
    ((AExponent mod 16) shl 1)) and 3;
  AResult.Low := RyuShiftRight128(LowBaseProduct, Sum, Delta) + Adjustment;
  AResult.High := RyuShiftRight128(Sum, HighProduct, Delta);
end;

procedure RyuComputeInversePowerOfFive(const AExponent: UInt32;
  out AResult: TUInt128Parts);
var
  Base, BaseExponent, Offset, Delta: UInt32;
  Multiplier: TUInt128Parts;
  SmallPower, LowProduct, LowBaseProduct, HighProduct, CarryProduct,
  Sum: UInt64;
  Adjustment: UInt32;
begin
  Base := (AExponent + RYU_POWER_OF_FIVE_TABLE_SIZE - 1) div
    RYU_POWER_OF_FIVE_TABLE_SIZE;
  BaseExponent := Base * RYU_POWER_OF_FIVE_TABLE_SIZE;
  Offset := BaseExponent - AExponent;
  Multiplier := RYU_INVERSE_POWER_OF_FIVE_SPLIT[Base];
  if Offset = 0 then
  begin
    AResult := Multiplier;
    Exit;
  end;

  SmallPower := RYU_SMALL_POWER_OF_FIVE[Offset];
  LowProduct := RyuMultiply128(SmallPower, Multiplier.High, HighProduct);
  LowBaseProduct := RyuMultiply128(SmallPower, Multiplier.Low - 1,
    CarryProduct);
  Sum := CarryProduct + LowProduct;
  if Sum < CarryProduct then
    Inc(HighProduct);

  Delta := RyuPowerOfFiveBits(BaseExponent) - RyuPowerOfFiveBits(AExponent);
  Adjustment := (RYU_INVERSE_POWER_OF_FIVE_OFFSETS[AExponent div 16] shr
    ((AExponent mod 16) shl 1)) and 3;
  AResult.Low := RyuShiftRight128(LowBaseProduct, Sum, Delta) + 1 +
    Adjustment;
  AResult.High := RyuShiftRight128(Sum, HighProduct, Delta);
end;

function RyuPowerOfFiveFactor(AValue: UInt64): UInt32;
const
  INVERSE_FIVE: UInt64 = UInt64($CCCCCCCCCCCCCCCD);
  MAXIMUM_DIVISIBLE_BY_FIVE: UInt64 = UInt64($3333333333333333);
begin
  Result := 0;
  repeat
    AValue := AValue * INVERSE_FIVE;
    if AValue > MAXIMUM_DIVISIBLE_BY_FIVE then
      Exit;
    Inc(Result);
  until False;
end;

function RyuIsMultipleOfPowerOfFive(const AValue: UInt64;
  const APower: UInt32): Boolean; {$IFDEF FPC}inline;{$ENDIF}
begin
  Result := RyuPowerOfFiveFactor(AValue) >= APower;
end;

function RyuIsMultipleOfPowerOfTwo(const AValue: UInt64;
  const APower: UInt32): Boolean; {$IFDEF FPC}inline;{$ENDIF}
begin
  Result := (AValue and ((UInt64(1) shl APower) - 1)) = 0;
end;

function RyuToDecimal(const AIEEEEMantissa: UInt64;
  const AIEEEExponent: UInt32): TRyuDecimal;
var
  BinaryExponent, DecimalExponent, Shift, PowerBits: Integer;
  BinaryMantissa, MovedMantissa: UInt64;
  AcceptBounds, LowerIsTrailingZeros, ValueIsTrailingZeros: Boolean;
  LowerShift, Power, MovedModFive: UInt32;
  Multiplier: TUInt128Parts;
  Value, Upper, Lower: UInt64;
  Removed, LastRemovedDigit: Integer;
  UpperDivisor, LowerDivisor, ValueDivisor: UInt64;
  LowerRemainder, ValueRemainder: UInt32;
  RoundUp: Boolean;
begin
  if AIEEEExponent = 0 then
  begin
    BinaryExponent := 1 - DOUBLE_EXPONENT_BIAS - DOUBLE_MANTISSA_BITS - 2;
    BinaryMantissa := AIEEEEMantissa;
  end
  else
  begin
    BinaryExponent := Integer(AIEEEExponent) - DOUBLE_EXPONENT_BIAS -
      DOUBLE_MANTISSA_BITS - 2;
    BinaryMantissa := UInt64(1) shl DOUBLE_MANTISSA_BITS or AIEEEEMantissa;
  end;

  AcceptBounds := (BinaryMantissa and 1) = 0;
  MovedMantissa := 4 * BinaryMantissa;
  if (AIEEEEMantissa <> 0) or (AIEEEExponent <= 1) then
    LowerShift := 1
  else
    LowerShift := 0;

  LowerIsTrailingZeros := False;
  ValueIsTrailingZeros := False;
  if BinaryExponent >= 0 then
  begin
    Power := RyuLog10PowerOfTwo(BinaryExponent);
    if BinaryExponent > 3 then
      Dec(Power);
    DecimalExponent := Integer(Power);
    PowerBits := RYU_DOUBLE_POWER_OF_FIVE_BIT_COUNT +
      RyuPowerOfFiveBits(Power) - 1;
    Shift := -BinaryExponent + Integer(Power) + PowerBits;
    RyuComputeInversePowerOfFive(Power, Multiplier);
    Value := RyuMultiplyShiftBounds(BinaryMantissa, Multiplier, Shift,
      Upper, Lower, LowerShift);

    if Power <= 21 then
    begin
      MovedModFive := UInt32(MovedMantissa) -
        5 * UInt32(MovedMantissa div 5);
      if MovedModFive = 0 then
        ValueIsTrailingZeros := RyuIsMultipleOfPowerOfFive(
          MovedMantissa, Power)
      else if AcceptBounds then
        LowerIsTrailingZeros := RyuIsMultipleOfPowerOfFive(
          MovedMantissa - 1 - LowerShift, Power)
      else if RyuIsMultipleOfPowerOfFive(MovedMantissa + 2, Power) then
        Dec(Upper);
    end;
  end
  else
  begin
    Power := RyuLog10PowerOfFive(-BinaryExponent);
    if -BinaryExponent > 1 then
      Dec(Power);
    DecimalExponent := Integer(Power) + BinaryExponent;
    Shift := -BinaryExponent - Integer(Power);
    PowerBits := RyuPowerOfFiveBits(Shift) -
      RYU_DOUBLE_POWER_OF_FIVE_BIT_COUNT;
    Shift := Integer(Power) - PowerBits;
    RyuComputePowerOfFive(UInt32(-BinaryExponent - Integer(Power)),
      Multiplier);
    Value := RyuMultiplyShiftBounds(BinaryMantissa, Multiplier, Shift,
      Upper, Lower, LowerShift);

    if Power <= 1 then
    begin
      ValueIsTrailingZeros := True;
      if AcceptBounds then
        LowerIsTrailingZeros := LowerShift = 1
      else
        Dec(Upper);
    end
    else if Power < 63 then
      ValueIsTrailingZeros := RyuIsMultipleOfPowerOfTwo(MovedMantissa,
        Power);
  end;

  Removed := 0;
  LastRemovedDigit := 0;
  if LowerIsTrailingZeros or ValueIsTrailingZeros then
  begin
    while True do
    begin
      UpperDivisor := Upper div 10;
      LowerDivisor := Lower div 10;
      if UpperDivisor <= LowerDivisor then
        Break;
      LowerRemainder := UInt32(Lower) - 10 * UInt32(LowerDivisor);
      ValueDivisor := Value div 10;
      ValueRemainder := UInt32(Value) - 10 * UInt32(ValueDivisor);
      LowerIsTrailingZeros := LowerIsTrailingZeros and
        (LowerRemainder = 0);
      ValueIsTrailingZeros := ValueIsTrailingZeros and
        (LastRemovedDigit = 0);
      LastRemovedDigit := ValueRemainder;
      Value := ValueDivisor;
      Upper := UpperDivisor;
      Lower := LowerDivisor;
      Inc(Removed);
    end;

    if LowerIsTrailingZeros then
    begin
      while True do
      begin
        LowerDivisor := Lower div 10;
        LowerRemainder := UInt32(Lower) - 10 * UInt32(LowerDivisor);
        if LowerRemainder <> 0 then
          Break;
        UpperDivisor := Upper div 10;
        ValueDivisor := Value div 10;
        ValueRemainder := UInt32(Value) - 10 * UInt32(ValueDivisor);
        ValueIsTrailingZeros := ValueIsTrailingZeros and
          (LastRemovedDigit = 0);
        LastRemovedDigit := ValueRemainder;
        Value := ValueDivisor;
        Upper := UpperDivisor;
        Lower := LowerDivisor;
        Inc(Removed);
      end;
    end;

    if ValueIsTrailingZeros and (LastRemovedDigit = 5) and
       ((Value and 1) = 0) then
      LastRemovedDigit := 4;
    Result.Mantissa := Value;
    if ((Value = Lower) and
        ((not AcceptBounds) or (not LowerIsTrailingZeros))) or
       (LastRemovedDigit >= 5) then
      Inc(Result.Mantissa);
  end
  else
  begin
    RoundUp := False;
    UpperDivisor := Upper div 100;
    LowerDivisor := Lower div 100;
    if UpperDivisor > LowerDivisor then
    begin
      ValueDivisor := Value div 100;
      ValueRemainder := UInt32(Value) - 100 * UInt32(ValueDivisor);
      RoundUp := ValueRemainder >= 50;
      Value := ValueDivisor;
      Upper := UpperDivisor;
      Lower := LowerDivisor;
      Inc(Removed, 2);
    end;

    while True do
    begin
      UpperDivisor := Upper div 10;
      LowerDivisor := Lower div 10;
      if UpperDivisor <= LowerDivisor then
        Break;
      ValueDivisor := Value div 10;
      ValueRemainder := UInt32(Value) - 10 * UInt32(ValueDivisor);
      RoundUp := ValueRemainder >= 5;
      Value := ValueDivisor;
      Upper := UpperDivisor;
      Lower := LowerDivisor;
      Inc(Removed);
    end;

    Result.Mantissa := Value;
    if (Value = Lower) or RoundUp then
      Inc(Result.Mantissa);
  end;

  Result.Exponent := DecimalExponent + Removed;
end;

function RyuSmallInteger(const AIEEEEMantissa: UInt64;
  const AIEEEExponent: UInt32; out ADecimal: TRyuDecimal): Boolean;
var
  BinaryMantissa, Mask, Fraction: UInt64;
  BinaryExponent: Integer;
begin
  BinaryMantissa := UInt64(1) shl DOUBLE_MANTISSA_BITS or AIEEEEMantissa;
  BinaryExponent := Integer(AIEEEExponent) - DOUBLE_EXPONENT_BIAS -
    DOUBLE_MANTISSA_BITS;
  if (BinaryExponent > 0) or (BinaryExponent < -DOUBLE_MANTISSA_BITS) then
    Exit(False);

  Mask := (UInt64(1) shl -BinaryExponent) - 1;
  Fraction := BinaryMantissa and Mask;
  if Fraction <> 0 then
    Exit(False);

  ADecimal.Mantissa := BinaryMantissa shr -BinaryExponent;
  ADecimal.Exponent := 0;
  Result := True;
end;

function RyuShortestDecimal(const AValue: Double): TRyuDecimal;
var
  Bits, MantissaMask: UInt64;
  IEEEExponent: UInt32;
begin
  Bits := DoubleToBits(AValue);
  MantissaMask := (UInt64(1) shl DOUBLE_MANTISSA_BITS) - 1;
  Result.Mantissa := Bits and MantissaMask;
  IEEEExponent := UInt32((Bits shr DOUBLE_MANTISSA_BITS) and
    ((UInt64(1) shl DOUBLE_EXPONENT_BITS) - 1));

  if RyuSmallInteger(Result.Mantissa, IEEEExponent, Result) then
  begin
    while (Result.Mantissa mod 10) = 0 do
    begin
      Result.Mantissa := Result.Mantissa div 10;
      Inc(Result.Exponent);
    end;
  end
  else
    Result := RyuToDecimal(Bits and MantissaMask, IEEEExponent);
end;

{$IFDEF PRODUCTION}{$Q-}{$R-}{$ELSE}{$Q+}{$R+}{$ENDIF}

procedure FormatECMAScriptDecimal(const AMantissa: string;
  const ADecimalExponent: Integer; const ANegative: Boolean;
  out AResult: string);
var
  DigitCount, DecimalPoint, ScientificExponent: Integer;
begin
  DigitCount := Length(AMantissa);
  DecimalPoint := DigitCount + ADecimalExponent;

  if (DigitCount <= DecimalPoint) and (DecimalPoint <= 21) then
    AResult := AMantissa + StringOfChar('0', DecimalPoint - DigitCount)
  else if (0 < DecimalPoint) and (DecimalPoint <= 21) then
    AResult := Copy(AMantissa, 1, DecimalPoint) + '.' +
      Copy(AMantissa, DecimalPoint + 1, DigitCount - DecimalPoint)
  else if (DecimalPoint > -6) and (DecimalPoint <= 0) then
    AResult := '0.' + StringOfChar('0', -DecimalPoint) + AMantissa
  else
  begin
    ScientificExponent := DecimalPoint - 1;
    if DigitCount = 1 then
      AResult := AMantissa
    else
      AResult := AMantissa[1] + '.' + Copy(AMantissa, 2,
        DigitCount - 1);
    if ScientificExponent >= 0 then
      AResult := AResult + 'e+' + IntegerToString(ScientificExponent)
    else
      AResult := AResult + 'e-' + IntegerToString(-ScientificExponent);
  end;

  if ANegative then
    AResult := '-' + AResult;
end;

function IntegerToString(const AValue: Int64): string;
const
  // Nineteen digits and a sign cover Low(Int64).
  BUFFER_LENGTH = 20;
var
  Buffer: array[0..BUFFER_LENGTH - 1] of Char;
  Position: Integer;
  Magnitude: UInt64;
begin
  // Negate in unsigned arithmetic so that Low(Int64) has a magnitude.
  if AValue < 0 then
    Magnitude := UInt64(-(AValue + 1)) + 1
  else
    Magnitude := UInt64(AValue);
  Position := BUFFER_LENGTH;
  repeat
    Dec(Position);
    Buffer[Position] := Char(Ord('0') + Integer(Magnitude mod 10));
    Magnitude := Magnitude div 10;
  until Magnitude = 0;
  if AValue < 0 then
  begin
    Dec(Position);
    Buffer[Position] := '-';
  end;
  SetString(Result, PChar(@Buffer[Position]), BUFFER_LENGTH - Position);
end;

// ES2026 §6.1.6.1.20 Number::toString ( x, radix ) for radix 10.
function NumberToString(const AValue: Double): string;
var
  AbsoluteValue: Double;
  Decimal: TRyuDecimal;
  Negative: Boolean;
begin
  if IsNan(AValue) then
    Exit('NaN');
  if IsInfinite(AValue) then
  begin
    if AValue < 0 then
      Exit('-Infinity');
    Exit('Infinity');
  end;
  if AValue = 0 then
    Exit('0');

  Negative := AValue < 0;
  if Negative then
    AbsoluteValue := -AValue
  else
    AbsoluteValue := AValue;
  Decimal := RyuShortestDecimal(AbsoluteValue);
  FormatECMAScriptDecimal(IntegerToString(Int64(Decimal.Mantissa)),
    Decimal.Exponent, Negative, Result);
end;

function SignedZero(const ANegative: Boolean): Double; {$IFDEF FPC}inline;{$ENDIF}
begin
  if ANegative then
    Result := BitsToDouble(UInt64(1) shl 63)
  else
    Result := 0.0;
end;

function SignedInfinity(const ANegative: Boolean): Double; {$IFDEF FPC}inline;{$ENDIF}
begin
  if ANegative then
    Result := BitsToDouble(UInt64($FFF0000000000000))
  else
    Result := BitsToDouble(UInt64($7FF0000000000000));
end;

function IsDecimalDigit(const AChar: Char): Boolean; {$IFDEF FPC}inline;{$ENDIF}
begin
  // A comparison, not `AChar in ['0'..'9']`: Char is WideChar here, and a set
  // test on a WideChar converts it to an AnsiChar through the widestring
  // manager, allocating a string per character.
  Result := (AChar >= '0') and (AChar <= '9');
end;

procedure AppendSignificantDigit(var AComponents: TDecimalComponents;
  var AStoredDigits: Integer; var ADroppedDigits: Int64;
  const AChar: Char); {$IFDEF FPC}inline;{$ENDIF}
begin
  if (AStoredDigits > 0) or (AChar <> '0') then
  begin
    if AStoredDigits < MAX_SIGNIFICANT_DECIMAL_DIGITS then
    begin
      AComponents.Digits[AStoredDigits] := AChar;
      Inc(AStoredDigits);
    end
    else
    begin
      Inc(ADroppedDigits);
      if AChar <> '0' then
        AComponents.HasTruncatedNonZero := True;
    end;
  end;
end;

function TryDecimalComponents(const AText: string;
  out AComponents: TDecimalComponents;
  const AStep: TBigIntegerStep): Boolean;
var
  Index, TextLength, StoredDigits, TrailingIndex: Integer;
  HasAnyDigit, ExponentNegative, HasExponent: Boolean;
  FractionDigits, DroppedDigits, ExponentValue: Int64;
  Character: Char;
begin
  Result := False;
  AComponents.Negative := False;
  AComponents.DigitCount := 0;
  AComponents.DecimalExponent := 0;
  AComponents.HasTruncatedNonZero := False;
  TextLength := Length(AText);
  Index := 1;
  StoredDigits := 0;
  HasAnyDigit := False;
  FractionDigits := 0;
  DroppedDigits := 0;

  if Index <= TextLength then
  begin
    if AText[Index] = '-' then
    begin
      AComponents.Negative := True;
      Inc(Index);
    end
    else if AText[Index] = '+' then
      Inc(Index);
  end;

  while Index <= TextLength do
  begin
    if ((Index and DECIMAL_STEP_MASK) = 0) and Assigned(AStep) then
      AStep();
    Character := AText[Index];
    if not IsDecimalDigit(Character) then
      Break;
    HasAnyDigit := True;
    AppendSignificantDigit(AComponents, StoredDigits, DroppedDigits, Character);
    Inc(Index);
  end;

  if (Index <= TextLength) and (AText[Index] = '.') then
  begin
    Inc(Index);
    while Index <= TextLength do
    begin
      if ((Index and DECIMAL_STEP_MASK) = 0) and Assigned(AStep) then
        AStep();
      Character := AText[Index];
      if not IsDecimalDigit(Character) then
        Break;
      HasAnyDigit := True;
      Inc(FractionDigits);
      AppendSignificantDigit(AComponents, StoredDigits, DroppedDigits,
        Character);
      Inc(Index);
    end;
  end;

  if not HasAnyDigit then
    Exit;

  ExponentValue := 0;
  ExponentNegative := False;
  HasExponent := False;
  if (Index <= TextLength) and
     ((AText[Index] = 'e') or (AText[Index] = 'E')) then
  begin
    HasExponent := True;
    Inc(Index);
    if (Index <= TextLength) and
       ((AText[Index] = '+') or (AText[Index] = '-')) then
    begin
      ExponentNegative := AText[Index] = '-';
      Inc(Index);
    end;
    if (Index > TextLength) or not IsDecimalDigit(AText[Index]) then
      Exit;
    while (Index <= TextLength) and IsDecimalDigit(AText[Index]) do
    begin
      if ((Index and DECIMAL_STEP_MASK) = 0) and Assigned(AStep) then
        AStep();
      Character := AText[Index];
      if ExponentValue < DECIMAL_EXPONENT_CLAMP then
      begin
        ExponentValue := ExponentValue * 10 + Ord(Character) - Ord('0');
        if ExponentValue > DECIMAL_EXPONENT_CLAMP then
          ExponentValue := DECIMAL_EXPONENT_CLAMP;
      end;
      Inc(Index);
    end;
  end;

  if Index <= TextLength then
    Exit;
  if StoredDigits = 0 then
    Exit(True);

  if HasExponent and ExponentNegative then
    ExponentValue := -ExponentValue;
  AComponents.DecimalExponent := ExponentValue - FractionDigits + DroppedDigits;

  if AComponents.HasTruncatedNonZero then
  begin
    AComponents.Digits[StoredDigits] := '1';
    Inc(StoredDigits);
    Dec(AComponents.DecimalExponent);
  end
  else
  begin
    TrailingIndex := StoredDigits;
    while (TrailingIndex > 1) and
          (AComponents.Digits[TrailingIndex - 1] = '0') do
    begin
      Dec(TrailingIndex);
      Inc(AComponents.DecimalExponent);
    end;
    StoredDigits := TrailingIndex;
  end;

  AComponents.DigitCount := StoredDigits;
  Result := True;
end;

function PowerOfFive(const AExponent: Integer): TBigInteger; {$IFDEF FPC}inline;{$ENDIF}
begin
  Result := TBigInteger.FromInt64(5).Power(
    TBigInteger.FromInt64(AExponent));
end;

function CompareRationalToPowerOfTwo(const ANumerator,
  ADenominator: TBigInteger; const ABinaryScale,
  APower: Integer): Integer;
var
  Shift: Integer;
begin
  Shift := ABinaryScale - APower;
  if Shift >= 0 then
    Result := ANumerator.ShiftLeft(Shift).Compare(ADenominator)
  else
    Result := ANumerator.Compare(ADenominator.ShiftLeft(-Shift));
end;

function RoundRationalToUInt64(const ANumerator,
  ADenominator: TBigInteger; const ABinaryShift: Integer): UInt64;
var
  ScaledNumerator, ScaledDenominator, Remainder,
  ShiftedDenominator: TBigInteger;
  DivisorShift, RemainderComparison: Integer;
begin
  if ABinaryShift >= 0 then
  begin
    ScaledNumerator := ANumerator.ShiftLeft(ABinaryShift);
    ScaledDenominator := ADenominator;
  end
  else
  begin
    ScaledNumerator := ANumerator;
    ScaledDenominator := ADenominator.ShiftLeft(-ABinaryShift);
  end;

  // The rounded binary64 significand has at most 54 bits. Compute that small
  // quotient by exact subtract-and-shift division instead of depending on the
  // general BigInteger Knuth divider for this semantic boundary.
  Result := 0;
  Remainder := ScaledNumerator;
  DivisorShift := Remainder.BitLength - ScaledDenominator.BitLength;
  while DivisorShift >= 0 do
  begin
    ShiftedDenominator := ScaledDenominator.ShiftLeft(DivisorShift);
    if Remainder.Compare(ShiftedDenominator) >= 0 then
    begin
      Remainder := Remainder.Subtract(ShiftedDenominator);
      Result := Result or (UInt64(1) shl DivisorShift);
    end;
    Dec(DivisorShift);
  end;

  RemainderComparison := Remainder.ShiftLeft(1).Compare(ScaledDenominator);
  if (RemainderComparison > 0) or
     ((RemainderComparison = 0) and ((Result and 1) <> 0)) then
    Inc(Result);
end;

function ExactDecimalToNumber(const ADigits: string;
  const ADecimalExponent: Integer; const ANegative: Boolean): Double;
var
  Numerator, Denominator, FivePower: TBigInteger;
  BinaryScale, BinaryExponent: Integer;
  Significand, Bits: UInt64;
begin
  Numerator := TBigInteger.FromDecimalString(ADigits);
  Denominator := TBigInteger.One;
  BinaryScale := ADecimalExponent;
  if ADecimalExponent >= 0 then
  begin
    FivePower := PowerOfFive(ADecimalExponent);
    Numerator := Numerator.Multiply(FivePower);
  end
  else
    Denominator := PowerOfFive(-ADecimalExponent);

  BinaryExponent := Numerator.BitLength - Denominator.BitLength +
    BinaryScale;
  if CompareRationalToPowerOfTwo(Numerator, Denominator, BinaryScale,
     BinaryExponent) < 0 then
    Dec(BinaryExponent);

  if BinaryExponent < DOUBLE_MINIMUM_NORMAL_EXPONENT then
  begin
    Significand := RoundRationalToUInt64(Numerator, Denominator,
      BinaryScale + DOUBLE_SUBNORMAL_SHIFT);
    if Significand = 0 then
      Exit(SignedZero(ANegative));
    Bits := Significand;
  end
  else
  begin
    Significand := RoundRationalToUInt64(Numerator, Denominator,
      BinaryScale - BinaryExponent + DOUBLE_MANTISSA_BITS);
    if Significand = (UInt64(1) shl (DOUBLE_MANTISSA_BITS + 1)) then
    begin
      Significand := Significand shr 1;
      Inc(BinaryExponent);
    end;
    if BinaryExponent > DOUBLE_MAXIMUM_EXPONENT then
      Exit(SignedInfinity(ANegative));
    Bits := UInt64(BinaryExponent + DOUBLE_EXPONENT_BIAS) shl
      DOUBLE_MANTISSA_BITS;
    Bits := Bits or (Significand -
      (UInt64(1) shl DOUBLE_MANTISSA_BITS));
  end;

  if ANegative then
    Bits := Bits or (UInt64(1) shl 63);
  Result := BitsToDouble(Bits);
end;

function HexDigitValue(const AChar: Char): Integer;
begin
  case AChar of
    '0'..'9': Result := Ord(AChar) - Ord('0');
    'a'..'f': Result := Ord(AChar) - Ord('a') + 10;
    'A'..'F': Result := Ord(AChar) - Ord('A') + 10;
  else
    Result := -1;
  end;
end;

// ES2026 §7.1.4.1 NonDecimalIntegerLiteral (BinaryIntegerLiteral,
// OctalIntegerLiteral, HexIntegerLiteral). These never carry a leading sign.
// Returns True when AText has a 0b / 0o / 0x prefix and therefore belongs to
// the non-decimal space; ANumber is then the parsed value, or NaN when the
// digits after the prefix are missing or invalid for the radix.
function TryNonDecimalIntegerToNumber(const AText: string;
  out ANumber: Double; const AStep: TBigIntegerStep): Boolean;
var
  Radix: Integer;
  Index: Integer;
  DigitValue: Integer;
  IntegerValue: TBigInteger;
  Digits: string;
begin
  Result := False;
  if (Length(AText) < 2) or (AText[1] <> '0') then
    Exit;

  case AText[2] of
    'b', 'B': Radix := 2;
    'o', 'O': Radix := 8;
    'x', 'X': Radix := 16;
  else
    Exit;
  end;

  Result := True;

  if Length(AText) < 3 then
  begin
    ANumber := NaN;
    Exit;
  end;

  for Index := 3 to Length(AText) do
  begin
    if Assigned(AStep) and ((Index and NON_DECIMAL_STEP_MASK) = 0) then
      AStep();
    DigitValue := HexDigitValue(AText[Index]);
    if (DigitValue < 0) or (DigitValue >= Radix) then
    begin
      ANumber := NaN;
      Exit;
    end;
  end;
  Digits := Copy(AText, 3, Length(AText) - 2);
  case Radix of
    2: IntegerValue := TBigInteger.FromBinaryString(Digits, AStep);
    8: IntegerValue := TBigInteger.FromOctalString(Digits, AStep);
  else
    IntegerValue := TBigInteger.FromHexString(Digits, AStep);
  end;
  ANumber := IntegerValue.ToDouble;
end;

// 10^k = 5^k * 2^k. For k <= EXACT_POWER_OF_TEN_LIMIT both factors, and so
// the product, are exact binary64 values: no step rounds. Each integer reaches
// Double by assignment, not by mixed arithmetic (docs/contributing/tooling.md,
// "Int64 to Double Conversion on FPC 3.2.2").
function ExactPowerOfTen(const AExponent: Integer): Double;
var
  PowerOfTwo: Double;
begin
  Result := RYU_SMALL_POWER_OF_FIVE[AExponent];
  PowerOfTwo := UInt64(1) shl AExponent;
  Result := Result * PowerOfTwo;
end;

// Clinger's fast path (W. D. Clinger, "How to Read Floating Point Numbers
// Accurately", PLDI 1990). A significand of at most 2^53 and a power of ten up
// to 10^22 are exact binary64 values, so a single IEEE-754 multiplication or
// division by the power rounds the exact value once, to nearest, ties to
// even: the value StringNumericValue specifies. That holds only in the
// round-to-nearest mode, and a host may run this outside the engine's
// floating-point setup, so an inexact product or quotient is taken only when
// the mode is nearest; an exact product is exact in every mode. On 32-bit
// x86 only an exact product is taken: Delphi's Win32 build computes on the
// x87 FPU, which could round twice, and FPC's i386 GetRoundMode reads the
// x87 control word, not the MXCSR that its SSE2 arithmetic rounds by.
// Anything else takes the exact rational path.
function TryFastDecimalToNumber(const AComponents: TDecimalComponents;
  out ANumber: Double): Boolean;
var
  Significand: UInt64;
  Index: Integer;
begin
  Result := False;
  ANumber := 0.0;
  if AComponents.DigitCount > FAST_PATH_MAXIMUM_DIGITS then
    Exit;
  Significand := 0;
  for Index := 0 to AComponents.DigitCount - 1 do
    Significand := Significand * 10 +
      UInt64(Ord(AComponents.Digits[Index]) - Ord('0'));
  if Significand > EXACT_DOUBLE_INTEGER_LIMIT then
    Exit;
  if (AComponents.DecimalExponent > EXACT_POWER_OF_TEN_LIMIT) or
     (AComponents.DecimalExponent < -EXACT_POWER_OF_TEN_LIMIT) then
    Exit;
  if (AComponents.DecimalExponent < 0) or
     (AComponents.DecimalExponent > EXACT_INTEGER_POWER_OF_TEN_LIMIT) or
     (Significand > EXACT_DOUBLE_INTEGER_LIMIT div
       (RYU_SMALL_POWER_OF_FIVE[AComponents.DecimalExponent] shl
         AComponents.DecimalExponent)) then
  begin
    // Inexact: one rounding, so nearest mode on a binary64 FPU only.
    {$IF DEFINED(GOCCIA_CPU_X86_64) OR DEFINED(GOCCIA_CPU_AARCH64)}
    if GetRoundMode <> rmNearest then
      Exit;
    {$ELSE}
    Exit;
    {$ENDIF}
  end;

  ANumber := Significand;
  if AComponents.DecimalExponent > 0 then
    ANumber := ANumber *
      ExactPowerOfTen(Integer(AComponents.DecimalExponent))
  else if AComponents.DecimalExponent < 0 then
    ANumber := ANumber /
      ExactPowerOfTen(Integer(-AComponents.DecimalExponent));
  if AComponents.Negative then
    ANumber := -ANumber;
  Result := True;
end;

function DecimalTextToNumberWith(const AText: string;
  const AAllowFastPath: Boolean; const AStep: TBigIntegerStep): Double;
var
  Components: TDecimalComponents;
  DecimalOrder: Int64;
  DigitsText: string;
begin
  if not TryDecimalComponents(AText, Components, AStep) then
    Exit(NaN);
  if Components.DigitCount = 0 then
    Exit(SignedZero(Components.Negative));

  if AAllowFastPath and TryFastDecimalToNumber(Components, Result) then
    Exit;

  DecimalOrder := Int64(Components.DigitCount) +
    Components.DecimalExponent - 1;
  if DecimalOrder > DOUBLE_MAXIMUM_DECIMAL_ORDER then
    Exit(SignedInfinity(Components.Negative));
  if DecimalOrder < DOUBLE_MINIMUM_DECIMAL_ORDER then
    Exit(SignedZero(Components.Negative));

  SetString(DigitsText, PChar(@Components.Digits[0]),
    Components.DigitCount);
  Result := ExactDecimalToNumber(DigitsText,
    Integer(Components.DecimalExponent), Components.Negative);
end;

// ES2026 §7.1.4.1.2 Runtime Semantics: StringNumericValue.
function DecimalTextToNumber(const AText: string;
  const AStep: TBigIntegerStep): Double;
begin
  Result := DecimalTextToNumberWith(AText, True, AStep);
end;

function ExactDecimalTextToNumber(const AText: string): Double;
begin
  Result := DecimalTextToNumberWith(AText, False, nil);
end;

function NonDecimalIntegerTextToNumber(const AText: string;
  const AStep: TBigIntegerStep): Double;
begin
  if not TryNonDecimalIntegerToNumber(AText, Result, AStep) then
    Result := NaN;
end;

// ES2026 §7.1.4.1.1 StringToNumber ( str )
function StringToNumber(const AText: string): Double;
var
  Trimmed: string;
begin
  // StringNumericLiteral allows leading and trailing ECMAScript whitespace.
  Trimmed := TrimECMAScriptWhitespace(AText);

  // StringNumericLiteral ::: [empty] evaluates to +0.
  if Trimmed = '' then
    Exit(0.0);

  // StrDecimalLiteral ::: (+ | -)? Infinity
  if Trimmed = INFINITY_TEXT then
    Exit(Infinity);
  if Trimmed = '+' + INFINITY_TEXT then
    Exit(Infinity);
  if Trimmed = '-' + INFINITY_TEXT then
    Exit(NegInfinity);

  // NonDecimalIntegerLiteral ::: 0b... | 0o... | 0x...  (no sign permitted)
  if TryNonDecimalIntegerToNumber(Trimmed, Result, nil) then
    Exit;

  // StrDecimalLiteral, or NaN when the text is not a StringNumericLiteral.
  Result := DecimalTextToNumber(Trimmed);
end;

const
  NUMERIC_CHARS_POLL_STEPS = 16384;

function TryDecimalComponentsSlice(const AChars: PWideChar;
  const AStart, ALength: Integer; const ACancel: TNumericCancelCheck;
  out AComponents: TDecimalComponents; out AValid: Boolean): Boolean;
var
  Index, StopIndex, StoredDigits, TrailingIndex, PollLeft: Integer;
  HasAnyDigit, ExponentNegative, HasExponent: Boolean;
  FractionDigits, DroppedDigits, ExponentValue: Int64;
  Character: Char;
begin
  Result := True;
  AValid := False;
  AComponents.Negative := False;
  AComponents.DigitCount := 0;
  AComponents.DecimalExponent := 0;
  AComponents.HasTruncatedNonZero := False;
  Index := AStart;
  StopIndex := AStart + ALength;
  StoredDigits := 0;
  HasAnyDigit := False;
  FractionDigits := 0;
  DroppedDigits := 0;
  PollLeft := NUMERIC_CHARS_POLL_STEPS;

  if Index < StopIndex then
  begin
    if AChars[Index] = '-' then
    begin
      AComponents.Negative := True;
      Inc(Index);
    end
    else if AChars[Index] = '+' then
      Inc(Index);
  end;

  while Index < StopIndex do
  begin
    Character := AChars[Index];
    if not IsDecimalDigit(Character) then
      Break;
    HasAnyDigit := True;
    AppendSignificantDigit(AComponents, StoredDigits, DroppedDigits, Character);
    Inc(Index);
    Dec(PollLeft);
    if PollLeft = 0 then
    begin
      PollLeft := NUMERIC_CHARS_POLL_STEPS;
      if Assigned(ACancel) and ACancel() then
        Exit(False);
    end;
  end;

  if (Index < StopIndex) and (AChars[Index] = '.') then
  begin
    Inc(Index);
    while Index < StopIndex do
    begin
      Character := AChars[Index];
      if not IsDecimalDigit(Character) then
        Break;
      HasAnyDigit := True;
      Inc(FractionDigits);
      AppendSignificantDigit(AComponents, StoredDigits, DroppedDigits,
        Character);
      Inc(Index);
      Dec(PollLeft);
      if PollLeft = 0 then
      begin
        PollLeft := NUMERIC_CHARS_POLL_STEPS;
        if Assigned(ACancel) and ACancel() then
          Exit(False);
      end;
    end;
  end;

  if not HasAnyDigit then
    Exit;

  ExponentValue := 0;
  ExponentNegative := False;
  HasExponent := False;
  if (Index < StopIndex) and
     ((AChars[Index] = 'e') or (AChars[Index] = 'E')) then
  begin
    HasExponent := True;
    Inc(Index);
    if (Index < StopIndex) and
       ((AChars[Index] = '+') or (AChars[Index] = '-')) then
    begin
      ExponentNegative := AChars[Index] = '-';
      Inc(Index);
    end;
    if (Index >= StopIndex) or not IsDecimalDigit(AChars[Index]) then
      Exit;
    while (Index < StopIndex) and IsDecimalDigit(AChars[Index]) do
    begin
      Character := AChars[Index];
      if ExponentValue < DECIMAL_EXPONENT_CLAMP then
      begin
        ExponentValue := ExponentValue * 10 + Ord(Character) - Ord('0');
        if ExponentValue > DECIMAL_EXPONENT_CLAMP then
          ExponentValue := DECIMAL_EXPONENT_CLAMP;
      end;
      Inc(Index);
      Dec(PollLeft);
      if PollLeft = 0 then
      begin
        PollLeft := NUMERIC_CHARS_POLL_STEPS;
        if Assigned(ACancel) and ACancel() then
          Exit(False);
      end;
    end;
  end;

  if Index < StopIndex then
    Exit;
  if StoredDigits = 0 then
  begin
    AValid := True;
    Exit(True);
  end;

  if HasExponent and ExponentNegative then
    ExponentValue := -ExponentValue;
  AComponents.DecimalExponent := ExponentValue - FractionDigits + DroppedDigits;

  if AComponents.HasTruncatedNonZero then
  begin
    AComponents.Digits[StoredDigits] := '1';
    Inc(StoredDigits);
    Dec(AComponents.DecimalExponent);
  end
  else
  begin
    TrailingIndex := StoredDigits;
    while (TrailingIndex > 1) and
          (AComponents.Digits[TrailingIndex - 1] = '0') do
    begin
      Dec(TrailingIndex);
      Inc(AComponents.DecimalExponent);
    end;
    StoredDigits := TrailingIndex;
  end;

  AComponents.DigitCount := StoredDigits;
  AValid := True;
end;

function TryDecimalTextToNumberSlice(const AChars: PWideChar;
  const AStart, ALength: Integer; const ACancel: TNumericCancelCheck;
  out ANumber: Double): Boolean;
var
  Components: TDecimalComponents;
  DecimalOrder: Int64;
  DigitsText: string;
  Valid: Boolean;
begin
  if not TryDecimalComponentsSlice(AChars, AStart, ALength, ACancel,
    Components, Valid) then
  begin
    ANumber := NaN;
    Exit(False);
  end;
  if not Valid then
  begin
    ANumber := NaN;
    Exit(True);
  end;
  if Components.DigitCount = 0 then
  begin
    ANumber := SignedZero(Components.Negative);
    Exit(True);
  end;
  if TryFastDecimalToNumber(Components, ANumber) then
    Exit(True);

  DecimalOrder := Int64(Components.DigitCount) +
    Components.DecimalExponent - 1;
  if DecimalOrder > DOUBLE_MAXIMUM_DECIMAL_ORDER then
  begin
    ANumber := SignedInfinity(Components.Negative);
    Exit(True);
  end;
  if DecimalOrder < DOUBLE_MINIMUM_DECIMAL_ORDER then
  begin
    ANumber := SignedZero(Components.Negative);
    Exit(True);
  end;

  SetString(DigitsText, PChar(@Components.Digits[0]),
    Components.DigitCount);
  ANumber := ExactDecimalToNumber(DigitsText,
    Integer(Components.DecimalExponent), Components.Negative);
  Result := True;
end;

function TryDecimalTextToNumberChars(const AChars: PWideChar;
  const ALength: Integer; const ACancel: TNumericCancelCheck;
  out ANumber: Double): Boolean;
begin
  Result := TryDecimalTextToNumberSlice(AChars, 0, ALength, ACancel, ANumber);
end;

function SliceEqualsInfinity(const AChars: PWideChar;
  const AStart: Integer): Boolean;
begin
  Result := (AChars[AStart] = 'I') and (AChars[AStart + 1] = 'n') and
    (AChars[AStart + 2] = 'f') and (AChars[AStart + 3] = 'i') and
    (AChars[AStart + 4] = 'n') and (AChars[AStart + 5] = 'i') and
    (AChars[AStart + 6] = 't') and (AChars[AStart + 7] = 'y');
end;

function TryNonDecimalIntegerSlice(const AChars: PWideChar;
  const AStart, ALength: Integer; const ACancel: TNumericCancelCheck;
  out ANumber: Double; out AMatched: Boolean): Boolean;
var
  Radix, MaxSignificantDigits, Index, StopIndex, DigitValue, FirstNonZero,
    SigLen, PollLeft: Integer;
  Digits: string;
  IntegerValue: TBigInteger;
begin
  Result := True;
  AMatched := False;
  ANumber := NaN;
  if (ALength < 2) or (AChars[AStart] <> '0') then
    Exit;

  case AChars[AStart + 1] of
    'b', 'B':
      begin
        Radix := 2;
        MaxSignificantDigits := 1024;
      end;
    'o', 'O':
      begin
        Radix := 8;
        MaxSignificantDigits := 342;
      end;
    'x', 'X':
      begin
        Radix := 16;
        MaxSignificantDigits := 256;
      end;
  else
    Exit;
  end;

  AMatched := True;
  if ALength < 3 then
    Exit;

  StopIndex := AStart + ALength;
  FirstNonZero := -1;
  PollLeft := NUMERIC_CHARS_POLL_STEPS;
  for Index := AStart + 2 to StopIndex - 1 do
  begin
    DigitValue := HexDigitValue(AChars[Index]);
    if (DigitValue < 0) or (DigitValue >= Radix) then
      Exit;
    if (FirstNonZero < 0) and (DigitValue <> 0) then
      FirstNonZero := Index;
    Dec(PollLeft);
    if PollLeft = 0 then
    begin
      PollLeft := NUMERIC_CHARS_POLL_STEPS;
      if Assigned(ACancel) and ACancel() then
        Exit(False);
    end;
  end;

  if FirstNonZero < 0 then
  begin
    ANumber := 0.0;
    Exit(True);
  end;

  SigLen := StopIndex - FirstNonZero;
  if SigLen > MaxSignificantDigits then
  begin
    ANumber := Infinity;
    Exit(True);
  end;

  SetString(Digits, PChar(@AChars[FirstNonZero]), SigLen);
  case Radix of
    2: IntegerValue := TBigInteger.FromBinaryString(Digits);
    8: IntegerValue := TBigInteger.FromOctalString(Digits);
  else
    IntegerValue := TBigInteger.FromHexString(Digits);
  end;
  ANumber := IntegerValue.ToDouble;
end;

function TryStringToNumberChars(const AChars: PWideChar;
  const ALength: Integer; const ACancel: TNumericCancelCheck;
  out ANumber: Double): Boolean;
var
  StartIndex, EndIndex, TrimmedLength, PollLeft: Integer;
  Matched: Boolean;
begin
  ANumber := NaN;
  StartIndex := 0;
  EndIndex := ALength - 1;
  PollLeft := NUMERIC_CHARS_POLL_STEPS;

  while (StartIndex <= EndIndex) and
        IsECMAScriptWhitespaceCodePoint(Ord(AChars[StartIndex])) do
  begin
    Inc(StartIndex);
    Dec(PollLeft);
    if PollLeft = 0 then
    begin
      PollLeft := NUMERIC_CHARS_POLL_STEPS;
      if Assigned(ACancel) and ACancel() then
        Exit(False);
    end;
  end;

  while (EndIndex >= StartIndex) and
        IsECMAScriptWhitespaceCodePoint(Ord(AChars[EndIndex])) do
  begin
    Dec(EndIndex);
    Dec(PollLeft);
    if PollLeft = 0 then
    begin
      PollLeft := NUMERIC_CHARS_POLL_STEPS;
      if Assigned(ACancel) and ACancel() then
        Exit(False);
    end;
  end;

  TrimmedLength := EndIndex - StartIndex + 1;
  if TrimmedLength <= 0 then
  begin
    ANumber := 0.0;
    Exit(True);
  end;

  if (TrimmedLength = 8) and SliceEqualsInfinity(AChars, StartIndex) then
  begin
    ANumber := Infinity;
    Exit(True);
  end;
  if TrimmedLength = 9 then
  begin
    if (AChars[StartIndex] = '+') and
       SliceEqualsInfinity(AChars, StartIndex + 1) then
    begin
      ANumber := Infinity;
      Exit(True);
    end;
    if (AChars[StartIndex] = '-') and
       SliceEqualsInfinity(AChars, StartIndex + 1) then
    begin
      ANumber := NegInfinity;
      Exit(True);
    end;
  end;

  if not TryNonDecimalIntegerSlice(AChars, StartIndex, TrimmedLength, ACancel,
    ANumber, Matched) then
    Exit(False);
  if Matched then
    Exit(True);

  Result := TryDecimalTextToNumberSlice(AChars, StartIndex, TrimmedLength,
    ACancel, ANumber);
end;

end.
