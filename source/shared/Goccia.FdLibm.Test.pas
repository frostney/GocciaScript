program Goccia.FdLibm.Test;

{ On Linux x86, compares every Goccia.FdLibm function with the system C library (glibc) over
  special values, the boundaries of fdlibm's argument reduction and a seeded
  pseudo-random sweep. A special argument or a zero, infinite or NaN result
  must match glibc bit for bit (any NaN matches any NaN); every other result
  must lie within 2 ulp of glibc's, as fdlibm lies within about 1.8 ulp of
  the true value and glibc within 1.

  glibc 2.39 is itself up to 1.6 to 2.8 ulp from the true value for cbrt,
  cosh, sinh, tanh and log10, so those five are measured against a reference
  computed in Extended precision (the x87's 64-bit significand, accurate to
  about 0.001 ulp of a double here) instead, and the distance from glibc is
  only reported. fdlibm's cosh, sinh and tanh combine exp or expm1 with
  further rounded operations and so exceed 1 ulp; their bound says so.

  glibc 2.39's cos and tan are 8 and 14 ulp from the true value at
  6381956970095103 * 2^797, the hardest number for argument reduction. So
  that number is not among the special values: a test of its own, on every
  platform, compares it with the true values' nearest Doubles. }

{$I Goccia.inc}
{ the xorshift generator and the ulp distances wrap }
{$Q-}{$R-}

uses
  Math,
  SysUtils,

  TestingPascalLibrary,

  Goccia.FdLibm,
  Goccia.NumberBits;

{ The C library comparisons need glibc and the x87's Extended precision for
  their references: Linux on x86. Elsewhere the program checks results fdlibm
  gives exactly. }
{$IF DEFINED(LINUX) AND (DEFINED(CPUX86_64) OR DEFINED(CPUI386))}
  {$DEFINE GOCCIA_FDLIBM_LIBC_REFERENCE}
{$IFEND}

{$IFDEF GOCCIA_FDLIBM_LIBC_REFERENCE}
{$IFDEF UNIX}{$LINKLIB m}{$ENDIF}

function c_sin(X: Double): Double; cdecl; external 'm' name 'sin';
function c_cos(X: Double): Double; cdecl; external 'm' name 'cos';
function c_tan(X: Double): Double; cdecl; external 'm' name 'tan';
function c_asin(X: Double): Double; cdecl; external 'm' name 'asin';
function c_acos(X: Double): Double; cdecl; external 'm' name 'acos';
function c_atan(X: Double): Double; cdecl; external 'm' name 'atan';
function c_atan2(Y, X: Double): Double; cdecl; external 'm' name 'atan2';
function c_exp(X: Double): Double; cdecl; external 'm' name 'exp';
function c_log(X: Double): Double; cdecl; external 'm' name 'log';
function c_log2(X: Double): Double; cdecl; external 'm' name 'log2';
function c_log10(X: Double): Double; cdecl; external 'm' name 'log10';
function c_cbrt(X: Double): Double; cdecl; external 'm' name 'cbrt';
function c_hypot(X, Y: Double): Double; cdecl; external 'm' name 'hypot';
function c_log1p(X: Double): Double; cdecl; external 'm' name 'log1p';
function c_expm1(X: Double): Double; cdecl; external 'm' name 'expm1';
function c_cosh(X: Double): Double; cdecl; external 'm' name 'cosh';
function c_sinh(X: Double): Double; cdecl; external 'm' name 'sinh';
function c_tanh(X: Double): Double; cdecl; external 'm' name 'tanh';
function c_acosh(X: Double): Double; cdecl; external 'm' name 'acosh';
function c_asinh(X: Double): Double; cdecl; external 'm' name 'asinh';
function c_atanh(X: Double): Double; cdecl; external 'm' name 'atanh';

type
  TUnaryFunction = function(AX: Double): Double;
  TBinaryFunction = function(AX, AY: Double): Double;
  TCUnaryFunction = function(X: Double): Double; cdecl;
  TCBinaryFunction = function(X, Y: Double): Double; cdecl;
  { the true value of a function at AX, in Extended precision }
  TExtendedReference = function(AX: Double): Extended;

  { a generator of sweep arguments }
  TArgumentKind = (akAnyFinite, akMagnitude, akUniform);

  TArgumentRange = record
    Kind: TArgumentKind;
    { akMagnitude: binary exponents MinExponent..MaxExponent }
    MinExponent, MaxExponent: Integer;
    { akUniform: Low..High }
    Low, High: Double;
    { akMagnitude, akAnyFinite: a random sign rather than positive }
    Signed: Boolean;
  end;

  TComparison = record
    Name: string;
    Count: Int64;
    ExactCount: Int64;
    MaxUlp: Int64;
    WorstArguments: string;
    WorstGot, WorstWant: Double;
    Failure: string;
    { against an Extended reference: the largest errors in ulps, fdlibm's
      and glibc's }
    HasReference: Boolean;
    MaxError, MaxGlibcError: Extended;
    WorstErrorArguments: string;
  end;

  TFdLibmTests = class(TTestSuite)
  private
    FSeed: UInt64;
    function NextRandom: UInt64;
    function RandomArgument(const ARange: TArgumentRange): Double;
    procedure Compare(var AComparison: TComparison; const AArguments: string;
      AGot, AWant: Double; ARequireExact: Boolean);
    procedure CompareWithReference(var AComparison: TComparison;
      const AArguments: string; AGot, AWant: Double; AReference: Extended;
      ARequireExact: Boolean);
    procedure CheckUnary(const AName: string; AFunction: TUnaryFunction;
      AReference: TCUnaryFunction; const ARanges: array of TArgumentRange;
      AExtendedReference: TExtendedReference = nil;
      ATolerance: Double = 1.0);
    procedure CheckBinary(const AName: string; AFunction: TBinaryFunction;
      AReference: TCBinaryFunction; const AFirstRanges,
      ASecondRanges: array of TArgumentRange; AAlwaysExact: Boolean);
    procedure Report(const AComparison: TComparison;
      ATolerance: Double = 1.0);
    procedure TestSin;
    procedure TestCos;
    procedure TestTan;
    procedure TestAsin;
    procedure TestAcos;
    procedure TestAtan;
    procedure TestAtan2;
    procedure TestExp;
    procedure TestLog;
    procedure TestLog2;
    procedure TestLog10;
    procedure TestCbrt;
    procedure TestHypot;
    procedure TestLog1p;
    procedure TestExpm1;
    procedure TestCosh;
    procedure TestSinh;
    procedure TestTanh;
    procedure TestAcosh;
    procedure TestAsinh;
    procedure TestAtanh;
  public
    procedure SetupTests; override;
  end;

const
  SWEEP_PER_RANGE = 120000;
  SWEEP_SEED: UInt64 = UInt64($9E3779B97F4A7C15);
  { fdlibm's cosh, sinh and tanh measure 1.2, 1.8 and 2.1 ulp from the true
    value; glibc 2.39's sinh and tanh are off by the same }
  COSH_SINH_TANH_BOUND = 2.5;
  { fdlibm can lie up to about 1.8 ulp from the true value (acosh) and a
    correctly rounded C library 0.5 ulp from it, so the two may lie 2 ulp
    apart (glibc 2.39 returned fdlibm's own bits for acosh; a newer glibc
    rounds it correctly) }
  LIBC_DISTANCE_BOUND = 2;

var
  { special values and the boundaries of fdlibm's argument reduction and
    thresholds, filled by FillSpecialValues }
  SpecialValues: array of Double;

function Bits(AValue: UInt64): Double;
begin
  Result := BitsToDouble(AValue);
end;

procedure AddSpecial(AValue: Double);
begin
  SetLength(SpecialValues, Length(SpecialValues) + 1);
  SpecialValues[High(SpecialValues)] := AValue;
end;

procedure AddSpecialPair(AValue: Double);
begin
  AddSpecial(AValue);
  AddSpecial(-AValue);
end;

procedure FillSpecialValues;
const
  PI_OVER_TWO = 1.5707963267948966;
var
  K: Integer;
begin
  AddSpecialPair(0.0);
  AddSpecialPair(Bits($7FF0000000000000)); { infinity }
  AddSpecial(Bits($7FF8000000000000)); { NaN }
  AddSpecial(Bits(UInt64($FFF8000000000000))); { negative NaN }
  AddSpecialPair(Bits($0000000000000001)); { smallest subnormal }
  AddSpecialPair(Bits($000FFFFFFFFFFFFF)); { largest subnormal }
  AddSpecialPair(Bits($0010000000000000)); { smallest normal }
  AddSpecialPair(Bits($7FEFFFFFFFFFFFFF)); { MaxDouble }
  AddSpecialPair(1.0);
  AddSpecialPair(Bits($3FEFFFFFFFFFFFFF)); { 1 - 2^-53 }
  AddSpecialPair(Bits($3FF0000000000001)); { 1 + 2^-52 }
  AddSpecialPair(0.5);
  AddSpecialPair(2.0);
  AddSpecialPair(3.0);
  AddSpecialPair(8.0);
  AddSpecialPair(27.0);
  AddSpecialPair(10.0);
  AddSpecialPair(100.0);
  AddSpecialPair(1e22);
  AddSpecialPair(1e300);
  AddSpecialPair(1e-300);
  AddSpecialPair(1e-310);
  AddSpecialPair(Bits($3FE921FB54442D18)); { pi/4 }
  AddSpecialPair(Bits($3FE921FB54442D19));
  AddSpecialPair(Bits($4002D97C7F3321D2)); { 3pi/4 }
  for K := 1 to 64 do
  begin
    AddSpecialPair(K * PI_OVER_TWO);
    AddSpecialPair(BitsToDouble(DoubleToBits(K * PI_OVER_TWO) + 1));
    AddSpecialPair(BitsToDouble(DoubleToBits(K * PI_OVER_TWO) - 1));
  end;
  AddSpecialPair(Bits($413921FB54442D18)); { 2^19 * pi/2 }
  AddSpecialPair(Bits($413921FB54442D19));
  AddSpecialPair(Bits($4139220000000000));
  AddSpecialPair(6381956970095103.0 * 1024.0);
  AddSpecialPair(1.4e-45);
  AddSpecialPair(Bits($3E30000000000000)); { 2^-28 }
  AddSpecialPair(Bits($3E40000000000000)); { 2^-27 }
  AddSpecialPair(Bits($3C90000000000000)); { 2^-54 }
  AddSpecialPair(Bits($3C80000000000000)); { 2^-55 }
  AddSpecialPair(Bits($3E20000000000000)); { 2^-29 }
  AddSpecialPair(Bits($41B0000000000000)); { 2^28 }
  AddSpecialPair(Bits($4410000000000000)); { 2^66 }
  AddSpecialPair(Bits($4340000000000000)); { 2^53 }
  AddSpecialPair(709.782712893384); { exp overflow threshold }
  AddSpecialPair(709.7827128933841);
  AddSpecialPair(709.78);
  AddSpecialPair(710.4758600739439); { cosh/sinh overflow threshold }
  AddSpecialPair(710.475860073944);
  AddSpecialPair(745.1332191019411); { exp underflow threshold }
  AddSpecialPair(745.1332191019412);
  AddSpecialPair(708.0);
  AddSpecialPair(22.0);
  AddSpecialPair(Bits($3FD62E42FEFA39EF)); { ln2 / 2 }
  AddSpecialPair(Bits($3FE62E42FEFA39EF)); { ln2 }
  AddSpecialPair(Bits($3FF0A2B23F3BAB73)); { 1.5 ln2 }
  AddSpecialPair(Bits($4043687A9F1AF2B1)); { 56 ln2 }
  AddSpecialPair(0.41422);
  AddSpecialPair(0.2929);
  AddSpecialPair(0.975);
  AddSpecialPair(0.4375);
  AddSpecialPair(2.4375);
  AddSpecialPair(1.1875);
  AddSpecialPair(Bits($3FF6A09E667F3BCD)); { sqrt(2) }
  AddSpecialPair(Bits($3FE6A09E667F3BCD)); { sqrt(2)/2 }
end;

function SignedUlpOrder(AValue: Double): Int64;
var
  ValueBits: UInt64;
begin
  ValueBits := DoubleToBits(AValue);
  if (ValueBits shr 63) <> 0 then
    Result := -Int64(ValueBits and $7FFFFFFFFFFFFFFF)
  else
    Result := Int64(ValueBits);
end;

function IsFiniteNonZero(AValue: Double): Boolean;
begin
  Result := not IsNan(AValue) and not IsInfinite(AValue) and (AValue <> 0);
end;

function FormatDouble(AValue: Double): string;
begin
  Result := Format('%.17g [%.16x]', [AValue, DoubleToBits(AValue)]);
end;

{ ---- Extended-precision references ---- }

const
  LN2_HIGH: Double = 6.93147180369123816490e-01; { 0x3FE62E42, 0xFEE00000 }
  LN2_LOW: Extended = 1.9082149292705878161442656807550013e-10;
  LN2_EXTENDED: Extended = 0.6931471805599453094172321214581765681;
  LN10_EXTENDED: Extended = 2.3025850929940456840179914546843642076;

{ exp(AX) with Cody and Waite's reduction: AX - k*ln2 is exact, so only the
  x87's exp of a small argument rounds }
function ExtendedExp(AX: Extended): Extended;
var
  K: Integer;
begin
  K := Round(AX / LN2_EXTENDED);
  Result := LdExp(Exp((AX - K * LN2_HIGH) - K * LN2_LOW), K);
end;

function ExtendedExpm1(AX: Extended): Extended;
var
  Term: Extended;
  N: Integer;
begin
  if Abs(AX) >= 0.5 then
    Exit(ExtendedExp(AX) - 1);
  Result := AX;
  Term := AX;
  N := 1;
  repeat
    Inc(N);
    Term := Term * AX / N;
    Result := Result + Term;
  until Abs(Term) <= Abs(Result) * 1e-22;
end;

function ReferenceCosh(AX: Double): Extended;
var
  E: Extended;
begin
  E := ExtendedExp(Abs(AX));
  Result := (E + 1 / E) / 2;
end;

function ReferenceSinh(AX: Double): Extended;
var
  E, M: Extended;
begin
  if Abs(AX) < 0.5 then
  begin
    M := ExtendedExpm1(Abs(AX));
    Result := (M + M / (M + 1)) / 2;
  end
  else
  begin
    E := ExtendedExp(Abs(AX));
    Result := (E - 1 / E) / 2;
  end;
  if AX < 0 then
    Result := -Result;
end;

function ReferenceTanh(AX: Double): Extended;
var
  M: Extended;
begin
  M := ExtendedExpm1(2 * Abs(AX));
  Result := M / (M + 2);
  if AX < 0 then
    Result := -Result;
end;

{ ln(m) = 2 atanh((m-1)/(m+1)) for m in [sqrt(1/2), sqrt(2)) }
function ReferenceLog10(AX: Double): Extended;
var
  Mantissa, S, S2, Term, LnMantissa: Extended;
  Exponent, N: Integer;
begin
  Frexp(Extended(AX), Mantissa, Exponent);
  if Mantissa < 0.70710678118654752440 then
  begin
    Mantissa := Mantissa * 2;
    Dec(Exponent);
  end;
  S := (Mantissa - 1) / (Mantissa + 1);
  S2 := S * S;
  Term := S;
  LnMantissa := S;
  N := 1;
  repeat
    Term := Term * S2;
    Inc(N, 2);
    LnMantissa := LnMantissa + Term / N;
  until Abs(Term) <= Abs(LnMantissa) * 1e-22;
  Result := (Exponent * LN2_EXTENDED + 2 * LnMantissa) / LN10_EXTENDED;
end;

{ one Newton step from glibc's result, whose error it squares }
function ReferenceCbrt(AX: Double): Extended;
var
  R: Extended;
begin
  R := c_cbrt(AX);
  Result := R - (R * R * R - AX) / (3 * R * R);
end;

{ AGot's distance from AReference in ulps of AReference's binade }
function ErrorInUlps(AGot: Double; AReference: Extended): Extended;
var
  Exponent: Integer;
begin
  Exponent := Integer((DoubleToBits(Double(AReference)) shr 52) and $7FF);
  if Exponent = 0 then
    Exponent := 1;
  Result := (AGot - AReference) / LdExp(Extended(1.0), Exponent - 1075);
end;

procedure TFdLibmTests.SetupTests;
begin
  Test('sin', TestSin);
  Test('cos', TestCos);
  Test('tan', TestTan);
  Test('asin', TestAsin);
  Test('acos', TestAcos);
  Test('atan', TestAtan);
  Test('atan2', TestAtan2);
  Test('exp', TestExp);
  Test('log', TestLog);
  Test('log2', TestLog2);
  Test('log10', TestLog10);
  Test('cbrt', TestCbrt);
  Test('hypot', TestHypot);
  Test('log1p', TestLog1p);
  Test('expm1', TestExpm1);
  Test('cosh', TestCosh);
  Test('sinh', TestSinh);
  Test('tanh', TestTanh);
  Test('acosh', TestAcosh);
  Test('asinh', TestAsinh);
  Test('atanh', TestAtanh);
end;

function TFdLibmTests.NextRandom: UInt64;
begin
  { xorshift64* }
  FSeed := FSeed xor (FSeed shr 12);
  FSeed := FSeed xor (FSeed shl 25);
  FSeed := FSeed xor (FSeed shr 27);
  Result := FSeed * UInt64($2545F4914F6CDD1D);
end;

function TFdLibmTests.RandomArgument(const ARange: TArgumentRange): Double;
var
  Raw, Exponent: UInt64;
  Span: Integer;
begin
  Raw := NextRandom;
  case ARange.Kind of
    akAnyFinite:
      begin
        repeat
          Raw := NextRandom;
        until ((Raw shr 52) and $7FF) <> $7FF;
        if not ARange.Signed then
          Raw := Raw and $7FFFFFFFFFFFFFFF;
        Result := BitsToDouble(Raw);
      end;
    akMagnitude:
      begin
        Span := ARange.MaxExponent - ARange.MinExponent + 1;
        Exponent := UInt64(Int64(ARange.MinExponent +
          Integer(NextRandom mod UInt64(Span))) + 1023);
        Result := BitsToDouble((Exponent shl 52) or
          (Raw and $000FFFFFFFFFFFFF));
        if ARange.Signed and ((NextRandom and 1) <> 0) then
          Result := -Result;
      end;
  else
    Result := ARange.Low + (ARange.High - ARange.Low) *
      ((Raw shr 11) / 9007199254740992.0);
  end;
end;

procedure TFdLibmTests.Compare(var AComparison: TComparison;
  const AArguments: string; AGot, AWant: Double; ARequireExact: Boolean);
var
  Ulp: Int64;
begin
  Inc(AComparison.Count);
  if IsNan(AGot) and IsNan(AWant) then
  begin
    Inc(AComparison.ExactCount);
    Exit;
  end;
  if ARequireExact or not IsFiniteNonZero(AWant) or
      not IsFiniteNonZero(AGot) then
  begin
    Inc(AComparison.ExactCount);
    if (DoubleToBits(AGot) <> DoubleToBits(AWant)) and
        (AComparison.Failure = '') then
      AComparison.Failure := Format('%s(%s): fdlibm %s, libm %s',
        [AComparison.Name, AArguments, FormatDouble(AGot),
        FormatDouble(AWant)]);
    Exit;
  end;
  Ulp := Abs(SignedUlpOrder(AGot) - SignedUlpOrder(AWant));
  if Ulp > AComparison.MaxUlp then
  begin
    AComparison.MaxUlp := Ulp;
    AComparison.WorstArguments := AArguments;
    AComparison.WorstGot := AGot;
    AComparison.WorstWant := AWant;
  end;
end;

procedure TFdLibmTests.CompareWithReference(var AComparison: TComparison;
  const AArguments: string; AGot, AWant: Double; AReference: Extended;
  ARequireExact: Boolean);
var
  Error: Extended;
begin
  AComparison.HasReference := True;
  Compare(AComparison, AArguments, AGot, AWant, ARequireExact);
  if ARequireExact or not IsFiniteNonZero(AWant) or
      not IsFiniteNonZero(AGot) then
    Exit;
  Error := ErrorInUlps(AGot, AReference);
  if Abs(Error) > Abs(AComparison.MaxError) then
  begin
    AComparison.MaxError := Error;
    AComparison.WorstErrorArguments := AArguments;
  end;
  Error := ErrorInUlps(AWant, AReference);
  if Abs(Error) > Abs(AComparison.MaxGlibcError) then
    AComparison.MaxGlibcError := Error;
end;

procedure TFdLibmTests.Report(const AComparison: TComparison;
  ATolerance: Double);
begin
  WriteLn(Format('    %-6s %8d inputs, %6d compared bit for bit, max %d ulp',
    [AComparison.Name, AComparison.Count, AComparison.ExactCount,
    AComparison.MaxUlp]));
  if AComparison.MaxUlp > 0 then
    WriteLn(Format('           worst at %s: fdlibm %s, libm %s',
      [AComparison.WorstArguments, FormatDouble(AComparison.WorstGot),
      FormatDouble(AComparison.WorstWant)]));
  if AComparison.HasReference then
    WriteLn(Format('           true error: fdlibm %.3f ulp at %s; glibc %.3f ulp',
      [Double(AComparison.MaxError), AComparison.WorstErrorArguments,
      Double(AComparison.MaxGlibcError)]));
  if AComparison.Failure <> '' then
    Fail(AComparison.Failure);
  if AComparison.HasReference then
  begin
    if Abs(AComparison.MaxError) > ATolerance then
      Fail(Format('%s: %.3f ulp from the true value at %s (bound %.1f)',
        [AComparison.Name, Double(AComparison.MaxError),
        AComparison.WorstErrorArguments, ATolerance]));
    Expect<Boolean>(Abs(AComparison.MaxError) <= ATolerance).ToBe(True);
    Exit;
  end;
  if AComparison.MaxUlp > LIBC_DISTANCE_BOUND then
    Fail(Format('%s: %d ulp at %s: fdlibm %s, libm %s',
      [AComparison.Name, AComparison.MaxUlp, AComparison.WorstArguments,
      FormatDouble(AComparison.WorstGot),
      FormatDouble(AComparison.WorstWant)]));
  Expect<Boolean>(AComparison.MaxUlp <= LIBC_DISTANCE_BOUND).ToBe(True);
end;

procedure TFdLibmTests.CheckUnary(const AName: string;
  AFunction: TUnaryFunction; AReference: TCUnaryFunction;
  const ARanges: array of TArgumentRange;
  AExtendedReference: TExtendedReference; ATolerance: Double);
var
  Comparison: TComparison;
  X: Double;
  I, R: Integer;
  Special: Boolean;
begin
  Comparison := Default(TComparison);
  Comparison.Name := AName;
  FSeed := SWEEP_SEED;
  for I := 0 to High(SpecialValues) do
  begin
    X := SpecialValues[I];
    Special := not IsFiniteNonZero(X);
    if Assigned(AExtendedReference) and not Special and
        IsFiniteNonZero(AReference(X)) then
      CompareWithReference(Comparison, FormatDouble(X), AFunction(X),
        AReference(X), AExtendedReference(X), False)
    else
      Compare(Comparison, FormatDouble(X), AFunction(X), AReference(X),
        Special);
  end;
  for R := 0 to High(ARanges) do
    for I := 1 to SWEEP_PER_RANGE do
    begin
      X := RandomArgument(ARanges[R]);
      if Assigned(AExtendedReference) and IsFiniteNonZero(AReference(X)) then
        CompareWithReference(Comparison, FormatDouble(X), AFunction(X),
          AReference(X), AExtendedReference(X), False)
      else
        Compare(Comparison, FormatDouble(X), AFunction(X), AReference(X),
          False);
    end;
  Report(Comparison, ATolerance);
end;

procedure TFdLibmTests.CheckBinary(const AName: string;
  AFunction: TBinaryFunction; AReference: TCBinaryFunction;
  const AFirstRanges, ASecondRanges: array of TArgumentRange;
  AAlwaysExact: Boolean);
var
  Comparison: TComparison;
  X, Y: Double;
  I, J, R: Integer;
  Special: Boolean;
begin
  Comparison := Default(TComparison);
  Comparison.Name := AName;
  FSeed := SWEEP_SEED;
  for I := 0 to High(SpecialValues) do
    for J := 0 to High(SpecialValues) do
    begin
      X := SpecialValues[I];
      Y := SpecialValues[J];
      Special := AAlwaysExact or not IsFiniteNonZero(X) or
        not IsFiniteNonZero(Y);
      Compare(Comparison, FormatDouble(X) + ', ' + FormatDouble(Y),
        AFunction(X, Y), AReference(X, Y), Special);
    end;
  for R := 0 to High(AFirstRanges) do
    for I := 1 to SWEEP_PER_RANGE do
    begin
      X := RandomArgument(AFirstRanges[R]);
      Y := RandomArgument(ASecondRanges[R]);
      Compare(Comparison, FormatDouble(X) + ', ' + FormatDouble(Y),
        AFunction(X, Y), AReference(X, Y), AAlwaysExact);
    end;
  Report(Comparison);
end;

function AnyFinite: TArgumentRange;
begin
  Result := Default(TArgumentRange);
  Result.Kind := akAnyFinite;
  Result.Signed := True;
end;

function PositiveFinite: TArgumentRange;
begin
  Result := AnyFinite;
  Result.Signed := False;
end;

function Magnitudes(AMinExponent, AMaxExponent: Integer;
  ASigned: Boolean = True): TArgumentRange;
begin
  Result := Default(TArgumentRange);
  Result.Kind := akMagnitude;
  Result.MinExponent := AMinExponent;
  Result.MaxExponent := AMaxExponent;
  Result.Signed := ASigned;
end;

function Uniform(ALow, AHigh: Double): TArgumentRange;
begin
  Result := Default(TArgumentRange);
  Result.Kind := akUniform;
  Result.Low := ALow;
  Result.High := AHigh;
end;

procedure TFdLibmTests.TestSin;
begin
  CheckUnary('sin', FdlibmSin, c_sin, [AnyFinite, Magnitudes(-30, 30),
    Uniform(-10, 10), Magnitudes(19, 60)]);
end;

procedure TFdLibmTests.TestCos;
begin
  CheckUnary('cos', FdlibmCos, c_cos, [AnyFinite, Magnitudes(-30, 30),
    Uniform(-10, 10), Magnitudes(19, 60)]);
end;

procedure TFdLibmTests.TestTan;
begin
  CheckUnary('tan', FdlibmTan, c_tan, [AnyFinite, Magnitudes(-30, 30),
    Uniform(-10, 10), Magnitudes(19, 60)]);
end;

procedure TFdLibmTests.TestAsin;
begin
  CheckUnary('asin', FdlibmAsin, c_asin, [Magnitudes(-60, -1),
    Uniform(-1, 1), Uniform(0.97, 1)]);
end;

procedure TFdLibmTests.TestAcos;
begin
  CheckUnary('acos', FdlibmAcos, c_acos, [Magnitudes(-60, -1),
    Uniform(-1, 1), Uniform(0.97, 1)]);
end;

procedure TFdLibmTests.TestAtan;
begin
  CheckUnary('atan', FdlibmAtan, c_atan, [AnyFinite, Magnitudes(-30, 70),
    Uniform(-3, 3)]);
end;

procedure TFdLibmTests.TestAtan2;
begin
  CheckBinary('atan2', FdlibmAtan2, c_atan2, [AnyFinite, Magnitudes(-30, 30),
    Uniform(-10, 10)], [AnyFinite, Magnitudes(-30, 30), Uniform(-10, 10)],
    False);
end;

procedure TFdLibmTests.TestExp;
begin
  CheckUnary('exp', FdlibmExp, c_exp, [Uniform(-750, 710),
    Magnitudes(-60, 9), Uniform(-1, 1)]);
  { e itself, as V8 returns it (Math.exp(1) === Math.E) }
  Expect<Boolean>(FdlibmExp(1.0) = Bits($4005BF0A8B145769)).ToBe(True);
end;

procedure TFdLibmTests.TestLog;
begin
  CheckUnary('log', FdlibmLog, c_log, [PositiveFinite, Uniform(0.5, 2),
    Magnitudes(-1074, 1023, False)]);
end;

procedure TFdLibmTests.TestLog2;
begin
  CheckUnary('log2', FdlibmLog2, c_log2, [PositiveFinite, Uniform(0.5, 2),
    Magnitudes(-1074, 1023, False)]);
end;

procedure TFdLibmTests.TestLog10;
begin
  CheckUnary('log10', FdlibmLog10, c_log10, [PositiveFinite, Uniform(0.5, 2),
    Magnitudes(-1074, 1023, False)], ReferenceLog10);
end;

procedure TFdLibmTests.TestCbrt;
begin
  CheckUnary('cbrt', FdlibmCbrt, c_cbrt, [AnyFinite, Magnitudes(-60, 60),
    Uniform(-10, 10)], ReferenceCbrt);
end;

procedure TFdLibmTests.TestHypot;
begin
  CheckBinary('hypot', FdlibmHypot, c_hypot, [AnyFinite, Magnitudes(-30, 30),
    Magnitudes(-1074, 1023)], [AnyFinite, Magnitudes(-30, 30),
    Magnitudes(-1074, 1023)], False);
end;

procedure TFdLibmTests.TestLog1p;
begin
  CheckUnary('log1p', FdlibmLog1p, c_log1p, [PositiveFinite,
    Uniform(-1, 1), Magnitudes(-60, -1), Uniform(-0.3, 0.42)]);
end;

procedure TFdLibmTests.TestExpm1;
begin
  CheckUnary('expm1', FdlibmExpm1, c_expm1, [Uniform(-40, 710),
    Magnitudes(-60, 5), Uniform(-1, 1)]);
end;

procedure TFdLibmTests.TestCosh;
begin
  CheckUnary('cosh', FdlibmCosh, c_cosh, [Uniform(-711, 711),
    Magnitudes(-60, 5), Uniform(-1, 1), Uniform(709.78, 710.47)], ReferenceCosh, COSH_SINH_TANH_BOUND);
end;

procedure TFdLibmTests.TestSinh;
begin
  CheckUnary('sinh', FdlibmSinh, c_sinh, [Uniform(-711, 711),
    Magnitudes(-60, 5), Uniform(-1, 1), Uniform(709.78, 710.47)], ReferenceSinh, COSH_SINH_TANH_BOUND);
end;

procedure TFdLibmTests.TestTanh;
begin
  CheckUnary('tanh', FdlibmTanh, c_tanh, [Uniform(-25, 25),
    Magnitudes(-60, 5), Uniform(-1, 1)], ReferenceTanh, COSH_SINH_TANH_BOUND);
end;

procedure TFdLibmTests.TestAcosh;
begin
  CheckUnary('acosh', FdlibmAcosh, c_acosh, [Uniform(1, 2), Uniform(1, 100),
    Magnitudes(0, 1023, False)]);
end;

procedure TFdLibmTests.TestAsinh;
begin
  CheckUnary('asinh', FdlibmAsinh, c_asinh, [AnyFinite, Magnitudes(-30, 30),
    Uniform(-3, 3)]);
end;

procedure TFdLibmTests.TestAtanh;
begin
  CheckUnary('atanh', FdlibmAtanh, c_atanh, [Uniform(-1, 1),
    Magnitudes(-60, -1), Uniform(0.99, 1)]);
end;

{$ELSE}
type
  { elsewhere: results fdlibm gives exactly, whatever the C library does }
  TFdLibmTests = class(TTestSuite)
  private
    procedure TestExactResults;
    procedure TestSpecialValues;
  public
    procedure SetupTests; override;
  end;

procedure TFdLibmTests.SetupTests;
begin
  Test('exact results', TestExactResults);
  Test('signed zeros, infinities and NaN', TestSpecialValues);
end;

procedure TFdLibmTests.TestExactResults;
begin
  Expect<Boolean>(FdlibmExp(1.0) = BitsToDouble($4005BF0A8B145769)).ToBe(True);
  Expect<Boolean>(FdlibmLog(1.0) = 0.0).ToBe(True);
  Expect<Boolean>(FdlibmLog2(8.0) = 3.0).ToBe(True);
  Expect<Boolean>(FdlibmLog10(1000.0) = 3.0).ToBe(True);
  Expect<Boolean>(FdlibmCbrt(27.0) = 3.0).ToBe(True);
  Expect<Boolean>(FdlibmHypot(3.0, 4.0) = 5.0).ToBe(True);
  { pi as a Double: the RTL's Pi is an Extended where the CPU has one (x86) }
  Expect<Boolean>(FdlibmAtan2(0.0, -1.0) = BitsToDouble($400921FB54442D18)).ToBe(True);
  Expect<Boolean>(FdlibmCos(0.0) = 1.0).ToBe(True);
end;

procedure TFdLibmTests.TestSpecialValues;
begin
  Expect<UInt64>(DoubleToBits(FdlibmSin(-0.0))).ToBe(DoubleToBits(-0.0));
  Expect<UInt64>(DoubleToBits(FdlibmTanh(-0.0))).ToBe(DoubleToBits(-0.0));
  Expect<Boolean>(IsInfinite(FdlibmExp(Infinity))).ToBe(True);
  Expect<Boolean>(FdlibmExp(NegInfinity) = 0.0).ToBe(True);
  Expect<Boolean>(FdlibmLog(0.0) = NegInfinity).ToBe(True);
  Expect<Boolean>(IsNan(FdlibmLog(-1.0))).ToBe(True);
  Expect<Boolean>(IsNan(FdlibmSin(Infinity))).ToBe(True);
end;
{$IFEND}

type
  TFdLibmReductionTests = class(TTestSuite)
  private
    procedure CheckBits(const AName: string; const AValue: Double;
      const AExpected: UInt64);
    procedure TestHardestReduction;
  public
    procedure SetupTests; override;
  end;

procedure TFdLibmReductionTests.SetupTests;
begin
  Test('sin, cos and tan of the number nearest a multiple of pi/2',
    TestHardestReduction);
end;

procedure TFdLibmReductionTests.CheckBits(const AName: string;
  const AValue: Double; const AExpected: UInt64);
begin
  Expect<string>(AName + ' ' + IntToHex(DoubleToBits(AValue), 16)).ToBe(
    AName + ' ' + IntToHex(AExpected, 16));
end;

{ No Double beyond pi/4 lies nearer to a multiple of pi/2: it is 4.7e-19 away.
  The expected values are the nearest Doubles to the true ones. }
procedure TFdLibmReductionTests.TestHardestReduction;
var
  X: Double;
begin
  { 6381956970095103 * 2^797 = 5.319372648326541e+255, in bits because FPC
    3.3.1+25 reads the decimal as the Double below it }
  X := BitsToDouble($7506AC5B262CA1FF);
  CheckBits('sin(x)', FdlibmSin(X), $3FF0000000000000);
  CheckBits('cos(x)', FdlibmCos(X), UInt64($BC214AE72E6BA22F));
  CheckBits('tan(x)', FdlibmTan(X), UInt64($C3BD9BA9A7975636));
  CheckBits('sin(-x)', FdlibmSin(-X), UInt64($BFF0000000000000));
  CheckBits('cos(-x)', FdlibmCos(-X), UInt64($BC214AE72E6BA22F));
  CheckBits('tan(-x)', FdlibmTan(-X), $43BD9BA9A7975636);
end;

begin
  { the engine's floating-point environment: IEEE results, no traps }
  SetExceptionMask([exInvalidOp, exDenormalized, exZeroDivide, exOverflow,
    exUnderflow, exPrecision]);
  {$IFDEF GOCCIA_FDLIBM_LIBC_REFERENCE}
  FillSpecialValues;
  {$ENDIF}
  TestRunnerProgram.AddSuite(TFdLibmTests.Create('FdLibm'));
  TestRunnerProgram.AddSuite(
    TFdLibmReductionTests.Create('FdLibm argument reduction'));
  TestRunnerProgram.Run;

  ExitCode := TestResultToExitCode;
end.
