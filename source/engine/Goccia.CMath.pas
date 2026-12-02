unit Goccia.CMath;

{$mode delphiunicode}{$H+}
{$I Goccia.Checks.inc}

{ The C library's math functions the engine computes Math, ** and % with (Goccia.Core picks pow or
  Goccia.NumberExponentiation for **), or on a host without a C math library
  (GOCCIA_NO_LIBM, HostPlatform.inc) their Pascal ports: fdlibm's (FdLibm) and musl's fmod (Goccia.NumberRemainder).
  Where it has one, the C library is used: correctly rounded or nearly so, with IEEE 754's signed zeros and
  infinities, which FPC's Math unit is neither. }

interface

{$IFDEF GOCCIA_NO_LIBM}
function c_sin(X: Double): Double; inline;
function c_cos(X: Double): Double; inline;
function c_tan(X: Double): Double; inline;
function c_asin(X: Double): Double; inline;
function c_acos(X: Double): Double; inline;
function c_atan(X: Double): Double; inline;
function c_exp(X: Double): Double; inline;
function c_log(X: Double): Double; inline;
function c_log2(X: Double): Double; inline;
function c_log10(X: Double): Double; inline;
function c_cbrt(X: Double): Double; inline;
function c_log1p(X: Double): Double; inline;
function c_expm1(X: Double): Double; inline;
function c_cosh(X: Double): Double; inline;
function c_sinh(X: Double): Double; inline;
function c_tanh(X: Double): Double; inline;
function c_acosh(X: Double): Double; inline;
function c_asinh(X: Double): Double; inline;
function c_atanh(X: Double): Double; inline;
function c_atan2(Y, X: Double): Double; inline;
function c_hypot(X, Y: Double): Double; inline;
function libm_fmod(X, Y: Double): Double; inline;
{$ELSE}
{$IFDEF UNIX}{$linklib m}{$ENDIF}
function c_sin(X: Double): Double; cdecl; external GOCCIA_LIBM name 'sin';
function c_cos(X: Double): Double; cdecl; external GOCCIA_LIBM name 'cos';
function c_tan(X: Double): Double; cdecl; external GOCCIA_LIBM name 'tan';
function c_asin(X: Double): Double; cdecl; external GOCCIA_LIBM name 'asin';
function c_acos(X: Double): Double; cdecl; external GOCCIA_LIBM name 'acos';
function c_atan(X: Double): Double; cdecl; external GOCCIA_LIBM name 'atan';
function c_exp(X: Double): Double; cdecl; external GOCCIA_LIBM name 'exp';
function c_log(X: Double): Double; cdecl; external GOCCIA_LIBM name 'log';
function c_log2(X: Double): Double; cdecl; external GOCCIA_LIBM name 'log2';
function c_log10(X: Double): Double; cdecl; external GOCCIA_LIBM name 'log10';
function c_cbrt(X: Double): Double; cdecl; external GOCCIA_LIBM name 'cbrt';
function c_log1p(X: Double): Double; cdecl; external GOCCIA_LIBM name 'log1p';
function c_expm1(X: Double): Double; cdecl; external GOCCIA_LIBM name 'expm1';
function c_cosh(X: Double): Double; cdecl; external GOCCIA_LIBM name 'cosh';
function c_sinh(X: Double): Double; cdecl; external GOCCIA_LIBM name 'sinh';
function c_tanh(X: Double): Double; cdecl; external GOCCIA_LIBM name 'tanh';
function c_acosh(X: Double): Double; cdecl; external GOCCIA_LIBM name 'acosh';
function c_asinh(X: Double): Double; cdecl; external GOCCIA_LIBM name 'asinh';
function c_atanh(X: Double): Double; cdecl; external GOCCIA_LIBM name 'atanh';
function c_atan2(Y, X: Double): Double; cdecl; external GOCCIA_LIBM name 'atan2';
function c_hypot(X, Y: Double): Double; cdecl; external GOCCIA_LIBM name 'hypot';
{ macOS's libm rounds a subnormal pow result differently: Goccia.Core takes Goccia.NumberExponentiation there }
{$IFNDEF DARWIN}
function libm_pow(X, Y: Double): Double; cdecl; external GOCCIA_LIBM name 'pow';
{$ENDIF}
function libm_fmod(X, Y: Double): Double; cdecl; external GOCCIA_LIBM name 'fmod';
{$ENDIF}

implementation

{$IFDEF GOCCIA_NO_LIBM}
uses
  FdLibm, Goccia.NumberRemainder;

function c_sin(X: Double): Double; begin Result := FdlibmSin(X); end;
function c_cos(X: Double): Double; begin Result := FdlibmCos(X); end;
function c_tan(X: Double): Double; begin Result := FdlibmTan(X); end;
function c_asin(X: Double): Double; begin Result := FdlibmAsin(X); end;
function c_acos(X: Double): Double; begin Result := FdlibmAcos(X); end;
function c_atan(X: Double): Double; begin Result := FdlibmAtan(X); end;
function c_exp(X: Double): Double; begin Result := FdlibmExp(X); end;
function c_log(X: Double): Double; begin Result := FdlibmLog(X); end;
function c_log2(X: Double): Double; begin Result := FdlibmLog2(X); end;
function c_log10(X: Double): Double; begin Result := FdlibmLog10(X); end;
function c_cbrt(X: Double): Double; begin Result := FdlibmCbrt(X); end;
function c_log1p(X: Double): Double; begin Result := FdlibmLog1p(X); end;
function c_expm1(X: Double): Double; begin Result := FdlibmExpm1(X); end;
function c_cosh(X: Double): Double; begin Result := FdlibmCosh(X); end;
function c_sinh(X: Double): Double; begin Result := FdlibmSinh(X); end;
function c_tanh(X: Double): Double; begin Result := FdlibmTanh(X); end;
function c_acosh(X: Double): Double; begin Result := FdlibmAcosh(X); end;
function c_asinh(X: Double): Double; begin Result := FdlibmAsinh(X); end;
function c_atanh(X: Double): Double; begin Result := FdlibmAtanh(X); end;
function c_atan2(Y, X: Double): Double; begin Result := FdlibmAtan2(Y, X); end;
function c_hypot(X, Y: Double): Double; begin Result := FdlibmHypot(X, Y); end;
function libm_fmod(X, Y: Double): Double; begin Result := NumberRemainder(X, Y); end;
{$ENDIF}

end.
