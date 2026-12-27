unit Goccia.NumberBits;

{$I Goccia.inc}

interface

const
  CANONICAL_FLOAT16_NAN_BITS: UInt16 = $7E00;
  CANONICAL_FLOAT32_NAN_BITS: UInt32 = $7FC00000;
  CANONICAL_FLOAT64_NAN_BITS: UInt64 = $7FF8000000000000;

function DoubleToBits(const AValue: Double): UInt64; {$IFDEF FPC}inline;{$ENDIF}
function BitsToDouble(const ABits: UInt64): Double; {$IFDEF FPC}inline;{$ENDIF}
function SingleToBits(const AValue: Single): UInt32; {$IFDEF FPC}inline;{$ENDIF}
function BitsToSingle(const ABits: UInt32): Single; {$IFDEF FPC}inline;{$ENDIF}
function IsNegativeZero(const AValue: Double): Boolean; {$IFDEF FPC}inline;{$ENDIF}
// Int64 -> Double widening that avoids FPC Delphi-mode bit-pattern casts and
// Single-precision expression promotion on some targets.
function Int64ToDouble(const AValue: Int64): Double; {$IFDEF FPC}inline;{$ENDIF}
// AValue without its fraction, with its sign (-0.5 gives -0); a NaN or an infinity gives itself. In place of the RTL's
// Int, which on x86-64 Linux and macOS goes through the x87 unit and changes its control word twice: up to 0.1 us a
// call on some processors.
function WholePart(const AValue: Double): Double; {$IFDEF FPC}inline;{$ENDIF}
// Whether AValue is finite and has no fraction, in place of the RTL's Frac(AValue) = 0.
function IsWhole(const AValue: Double): Boolean; {$IFDEF FPC}inline;{$ENDIF}

implementation

{$IFDEF CPUX86_64}
const
  // from here on, a double has no fraction
  FRACTION_LIMIT = 4503599627370496.0;
{$ENDIF}

function Int64ToDouble(const AValue: Int64): Double;
begin
  Result := AValue;
end;

function DoubleToBits(const AValue: Double): UInt64;
begin
  Result := PUInt64(@AValue)^;
end;

function BitsToDouble(const ABits: UInt64): Double;
begin
  Result := PDouble(@ABits)^;
end;

function SingleToBits(const AValue: Single): UInt32;
begin
  Result := PUInt32(@AValue)^;
end;

function BitsToSingle(const ABits: UInt32): Single;
begin
  Result := PSingle(@ABits)^;
end;

function IsNegativeZero(const AValue: Double): Boolean;
begin
  Result := DoubleToBits(AValue) = (UInt64(1) shl 63);
end;

function WholePart(const AValue: Double): Double;
begin
  {$IFDEF CPUX86_64}
  // false for a NaN too
  if Abs(AValue) < FRACTION_LIMIT then
  begin
    Result := Trunc(AValue);
    PUInt64(@Result)^ := PUInt64(@Result)^ or (PUInt64(@AValue)^ and (UInt64(1) shl 63));
  end
  else
    Result := AValue;
  {$ELSE}
  Result := Int(AValue);
  {$ENDIF}
end;

function IsWhole(const AValue: Double): Boolean;
begin
  // an infinity less itself is a NaN
  Result := AValue - WholePart(AValue) = 0;
end;

end.
