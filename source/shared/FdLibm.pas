unit FdLibm;

{ An Object Pascal port of fdlibm 5.3 (netlib.org/fdlibm), the C math library
  that V8's and SpiderMonkey's Math functions derive from, for the 22 double
  functions the engine takes from the C library: hosts without one, such as
  WASI, use these instead (GOCCIA_NO_LIBM in HostPlatform.inc).

  ====================================================
  Copyright (C) 1993 by Sun Microsystems, Inc. All rights reserved.

  Developed at SunSoft, a Sun Microsystems, Inc. business.
  Permission to use, copy, modify, and distribute this
  software is freely granted, provided that this notice
  is preserved.
  ====================================================

  Where these functions are not fdlibm 5.3's:
  - FdlibmLog2 ports FreeBSD msun's e_log2.c and k_log.h (fdlibm 5.3 has no
    log2), and FdlibmLog10 ports FreeBSD msun's e_log10.c, which stays within
    0.6 ulp where fdlibm 5.3's reaches 1.8. Both carry the notice above.
  - FdlibmCosh and FdlibmSinh compute exp(|x|)/2 near the overflow threshold
    with one rounding instead of fdlibm's three (LargeHalfExp).
  Elsewhere the port returns the bits fdlibm's C code does.

  The functions read and write a double's high and low 32-bit words as fdlibm
  does, and keep fdlibm's local names so each can be checked line by line
  against the C source. fdlibm relies on wrapping 32-bit integer arithmetic, so
  range and overflow checks are off here. FPC's shr is a logical shift, also
  on signed operands, so a shift of a word that can be negative goes through
  UInt32 or SarLongint. Constants are typed Double constants, so no expression
  is evaluated in Extended precision. A NaN argument comes back quieted; a
  zero divisor or an argument outside a function's domain returns its
  infinity or NaN as a constant rather than through the division fdlibm uses
  to raise the matching floating-point flag. A finite result that overflows
  or underflows comes from IEEE arithmetic, as in fdlibm, and raises no
  exception where they are masked (the engine masks them all; WebAssembly
  never traps on them). }

{$I Shared.inc}
{$R-}{$Q-}

interface

function FdlibmSin(AX: Double): Double;
function FdlibmCos(AX: Double): Double;
function FdlibmTan(AX: Double): Double;
function FdlibmAsin(AX: Double): Double;
function FdlibmAcos(AX: Double): Double;
function FdlibmAtan(AX: Double): Double;
function FdlibmAtan2(AY, AX: Double): Double;
function FdlibmExp(AX: Double): Double;
function FdlibmLog(AX: Double): Double;
function FdlibmLog2(AX: Double): Double;
function FdlibmLog10(AX: Double): Double;
function FdlibmCbrt(AX: Double): Double;
function FdlibmHypot(AX, AY: Double): Double;
function FdlibmLog1p(AX: Double): Double;
function FdlibmExpm1(AX: Double): Double;
function FdlibmCosh(AX: Double): Double;
function FdlibmSinh(AX: Double): Double;
function FdlibmTanh(AX: Double): Double;
function FdlibmAcosh(AX: Double): Double;
function FdlibmAsinh(AX: Double): Double;
function FdlibmAtanh(AX: Double): Double;
function FdlibmFmod(AX, AY: Double): Double;

implementation

uses
  NumberBits;

type
  TDoublePair = array[0..1] of Double;

const
  POSITIVE_INFINITY_BITS: UInt64 = $7FF0000000000000;
  NEGATIVE_INFINITY_BITS: UInt64 = $FFF0000000000000;
  QUIET_NAN_BIT: UInt64 = $0008000000000000;

  ONE: Double = 1.0;
  HALF: Double = 0.5;
  TWO: Double = 2.0;
  HUGE: Double = 1.0e300;
  TINY: Double = 1.0e-300;
  TWO24: Double = 1.67772160000000000000e+07; { 0x41700000, 0x00000000 }
  TWON24: Double = 5.96046447753906250000e-08; { 0x3E700000, 0x00000000 }
  TWO53: Double = 9007199254740992.0; { 0x43400000, 0x00000000 }
  TWO54: Double = 1.80143985094819840000e+16; { 0x43500000, 0x00000000 }
  TWOM54: Double = 5.55111512312578270212e-17; { 0x3C900000, 0x00000000 }

{ ---- word access ---- }

function HighWord(AValue: Double): Int32; inline;
begin
  Result := Int32(UInt32(DoubleToBits(AValue) shr 32));
end;

function LowWord(AValue: Double): UInt32; inline;
begin
  Result := UInt32(DoubleToBits(AValue) and $FFFFFFFF);
end;

function FromWords(AHigh, ALow: UInt32): Double; inline;
begin
  Result := BitsToDouble((UInt64(AHigh) shl 32) or UInt64(ALow));
end;

procedure SetHighWord(var AValue: Double; AHigh: UInt32); inline;
begin
  AValue := FromWords(AHigh, LowWord(AValue));
end;

procedure SetLowWord(var AValue: Double; ALow: UInt32); inline;
begin
  AValue := FromWords(UInt32(HighWord(AValue)), ALow);
end;

function Infinity: Double; inline;
begin
  Result := BitsToDouble(POSITIVE_INFINITY_BITS);
end;

function NegativeInfinity: Double; inline;
begin
  Result := BitsToDouble(NEGATIVE_INFINITY_BITS);
end;

function DefaultNaN: Double; inline;
begin
  Result := BitsToDouble(CANONICAL_FLOAT64_NAN_BITS);
end;

{ the NaN argument, quieted: fdlibm's x+x }
function QuietNaN(AValue: Double): Double; inline;
begin
  Result := BitsToDouble(DoubleToBits(AValue) or QUIET_NAN_BIT);
end;

function IsNaNValue(AValue: Double): Boolean; inline;
begin
  Result := (DoubleToBits(AValue) and $7FFFFFFFFFFFFFFF) >
    POSITIVE_INFINITY_BITS;
end;

function FAbs(AValue: Double): Double; inline;
begin
  Result := BitsToDouble(DoubleToBits(AValue) and $7FFFFFFFFFFFFFFF);
end;

function CopySign(AValue, ASign: Double): Double; inline;
begin
  Result := BitsToDouble((DoubleToBits(AValue) and $7FFFFFFFFFFFFFFF) or
    (DoubleToBits(ASign) and $8000000000000000));
end;

{ ---- s_scalbn.c ---- }

function ScaleBN(AX: Double; AN: Int32): Double;
var
  K, Hx: Int32;
  Lx: UInt32;
begin
  Hx := HighWord(AX);
  Lx := LowWord(AX);
  K := (Hx and $7FF00000) shr 20;
  if K = 0 then
  begin
    if (Lx or UInt32(Hx and $7FFFFFFF)) = 0 then
      Exit(AX);
    AX := AX * TWO54;
    Hx := HighWord(AX);
    K := ((Hx and $7FF00000) shr 20) - 54;
    if AN < -50000 then
      Exit(CopySign(0.0, AX));
  end;
  if K = $7FF then
    Exit(AX + AX);
  K := K + AN;
  if K > $7FE then
    Exit(CopySign(Infinity, AX));
  if K > 0 then
  begin
    SetHighWord(AX, (UInt32(Hx) and $800FFFFF) or UInt32(K shl 20));
    Exit(AX);
  end;
  if K <= -54 then
  begin
    if AN > 50000 then
      Exit(CopySign(Infinity, AX));
    Exit(CopySign(0.0, AX));
  end;
  K := K + 54;
  SetHighWord(AX, (UInt32(Hx) and $800FFFFF) or UInt32(K shl 20));
  Result := AX * TWOM54;
end;

{ ---- k_rem_pio2.c, for prec 2 (53-bit doubles: jk = jp = 4) ---- }

const
  { 396 hex digits (476 decimal) of 2/pi, 24 bits per entry }
  TWO_OVER_PI: array[0..65] of Int32 = (
    $A2F983, $6E4E44, $1529FC, $2757D1, $F534DD, $C0DB62,
    $95993C, $439041, $FE5163, $ABDEBB, $C561B7, $246E3A,
    $424DD2, $E00649, $2EEA09, $D1921C, $FE1DEB, $1CB129,
    $A73EE8, $8235F5, $2EBB44, $84E99C, $7026B4, $5F7E41,
    $3991D6, $398353, $39F49C, $845F8B, $BDF928, $3B1FF8,
    $97FFDE, $05980F, $EF2F11, $8B5A0A, $6D1F6D, $367ECF,
    $27CB09, $B74F46, $3F669E, $5FEA2D, $7527BA, $C7EBE5,
    $F17B3D, $0739F7, $8A5292, $EA6BFB, $5FB11F, $8D5D08,
    $560330, $46FC7B, $6BABF0, $CFBC20, $9AF436, $1DA9E3,
    $91615E, $E61B08, $659985, $5F14A0, $68408D, $FFD880,
    $4D7327, $310606, $1556CA, $73A8C9, $60E27B, $C08C6B);

  PI_OVER_TWO_CHUNKS: array[0..7] of Double = (
    1.57079625129699707031e+00, { 0x3FF921FB, 0x40000000 }
    7.54978941586159635335e-08, { 0x3E74442D, 0x00000000 }
    5.39030252995776476554e-15, { 0x3CF84698, 0x80000000 }
    3.28200341580791294123e-22, { 0x3B78CC51, 0x60000000 }
    1.27065575308067607349e-29, { 0x39F01B83, 0x80000000 }
    1.22933308981111328932e-36, { 0x387A2520, 0x40000000 }
    2.73370053816464559624e-44, { 0x36E38222, 0x80000000 }
    2.16741683877804819444e-51); { 0x3569F31D, 0x00000000 }

function KernelRemPio2(const AX: array of Double; var AY: TDoublePair;
  AE0, ANX: Int32): Int32;
const
  JK = 4;
  JP = 4;
var
  Jz, Jx, Jv, Carry, N, I, J, K, M, Q0, Ih: Int32;
  Z, Fw: Double;
  Iq: array[0..19] of Int32;
  F, Fq, Q: array[0..19] of Double;
  Recompute: Boolean;
begin
  { determine jx, jv, q0; note that 3 > q0 }
  Jx := ANX - 1;
  Jv := (AE0 - 3) div 24;
  if Jv < 0 then
    Jv := 0;
  Q0 := AE0 - 24 * (Jv + 1);

  { set up f[0] to f[jx+jk] where f[jx+jk] = ipio2[jv+jk] }
  J := Jv - Jx;
  M := Jx + JK;
  for I := 0 to M do
  begin
    if J < 0 then
      F[I] := 0.0
    else
      F[I] := TWO_OVER_PI[J];
    Inc(J);
  end;

  { compute q[0], q[1], ... q[jk] }
  for I := 0 to JK do
  begin
    Fw := 0.0;
    for J := 0 to Jx do
      Fw := Fw + AX[J] * F[Jx + I - J];
    Q[I] := Fw;
  end;

  Jz := JK;
  repeat
    Recompute := False;
    { distill q[] into iq[] reversingly }
    I := 0;
    J := Jz;
    Z := Q[Jz];
    while J > 0 do
    begin
      Fw := Trunc(TWON24 * Z);
      Iq[I] := Trunc(Z - TWO24 * Fw);
      Z := Q[J - 1] + Fw;
      Inc(I);
      Dec(J);
    end;

    { compute n }
    Z := ScaleBN(Z, Q0);
    Z := Z - 8.0 * Int(Z * 0.125); { trim off integer >= 8 (z >= 0) }
    N := Trunc(Z);
    Z := Z - N;
    Ih := 0;
    if Q0 > 0 then
    begin
      { need iq[jz-1] to determine n }
      I := Iq[Jz - 1] shr (24 - Q0);
      N := N + I;
      Iq[Jz - 1] := Iq[Jz - 1] - (I shl (24 - Q0));
      Ih := Iq[Jz - 1] shr (23 - Q0);
    end
    else if Q0 = 0 then
      Ih := Iq[Jz - 1] shr 23
    else if Z >= 0.5 then
      Ih := 2;

    if Ih > 0 then
    begin
      { q > 0.5 }
      N := N + 1;
      Carry := 0;
      for I := 0 to Jz - 1 do
      begin
        { compute 1-q }
        J := Iq[I];
        if Carry = 0 then
        begin
          if J <> 0 then
          begin
            Carry := 1;
            Iq[I] := $1000000 - J;
          end;
        end
        else
          Iq[I] := $FFFFFF - J;
      end;
      if Q0 > 0 then
      begin
        { rare case: chance is 1 in 12 }
        case Q0 of
          1: Iq[Jz - 1] := Iq[Jz - 1] and $7FFFFF;
          2: Iq[Jz - 1] := Iq[Jz - 1] and $3FFFFF;
        end;
      end;
      if Ih = 2 then
      begin
        Z := ONE - Z;
        if Carry <> 0 then
          Z := Z - ScaleBN(ONE, Q0);
      end;
    end;

    { check if recomputation is needed }
    if Z = 0.0 then
    begin
      J := 0;
      for I := Jz - 1 downto JK do
        J := J or Iq[I];
      if J = 0 then
      begin
        { need recomputation: k = no. of terms needed }
        K := 1;
        while Iq[JK - K] = 0 do
          Inc(K);
        { add q[jz+1] to q[jz+k] }
        for I := Jz + 1 to Jz + K do
        begin
          F[Jx + I] := TWO_OVER_PI[Jv + I];
          Fw := 0.0;
          for J := 0 to Jx do
            Fw := Fw + AX[J] * F[Jx + I - J];
          Q[I] := Fw;
        end;
        Jz := Jz + K;
        Recompute := True;
      end;
    end;
  until not Recompute;

  { chop off zero terms }
  if Z = 0.0 then
  begin
    Jz := Jz - 1;
    Q0 := Q0 - 24;
    while Iq[Jz] = 0 do
    begin
      Dec(Jz);
      Q0 := Q0 - 24;
    end;
  end
  else
  begin
    { break z into 24-bit if necessary }
    Z := ScaleBN(Z, -Q0);
    if Z >= TWO24 then
    begin
      Fw := Trunc(TWON24 * Z);
      Iq[Jz] := Trunc(Z - TWO24 * Fw);
      Jz := Jz + 1;
      Q0 := Q0 + 24;
      Iq[Jz] := Trunc(Fw);
    end
    else
      Iq[Jz] := Trunc(Z);
  end;

  { convert integer "bit" chunk to floating-point value }
  Fw := ScaleBN(ONE, Q0);
  for I := Jz downto 0 do
  begin
    Q[I] := Fw * Iq[I];
    Fw := Fw * TWON24;
  end;

  { compute PIo2[0,...,jp]*q[jz,...,0] }
  for I := Jz downto 0 do
  begin
    Fw := 0.0;
    K := 0;
    while (K <= JP) and (K <= Jz - I) do
    begin
      Fw := Fw + PI_OVER_TWO_CHUNKS[K] * Q[I + K];
      Inc(K);
    end;
    Fq[Jz - I] := Fw;
  end;

  { compress fq[] into y[] }
  Fw := 0.0;
  for I := Jz downto 0 do
    Fw := Fw + Fq[I];
  if Ih = 0 then
    AY[0] := Fw
  else
    AY[0] := -Fw;
  Fw := Fq[0] - Fw;
  for I := 1 to Jz do
    Fw := Fw + Fq[I];
  if Ih = 0 then
    AY[1] := Fw
  else
    AY[1] := -Fw;
  Result := N and 7;
end;

{ ---- e_rem_pio2.c ---- }

const
  NPIO2_HW: array[0..31] of Int32 = (
    $3FF921FB, $400921FB, $4012D97C, $401921FB, $401F6A7A, $4022D97C,
    $4025FDBB, $402921FB, $402C463A, $402F6A7A, $4031475C, $4032D97C,
    $40346B9C, $4035FDBB, $40378FDB, $403921FB, $403AB41B, $403C463A,
    $403DD85A, $403F6A7A, $40407E4C, $4041475C, $4042106C, $4042D97C,
    $4043A28C, $40446B9C, $404534AC, $4045FDBB, $4046C6CB, $40478FDB,
    $404858EB, $404921FB);

  INVPIO2: Double = 6.36619772367581382433e-01; { 0x3FE45F30, 0x6DC9C883 }
  PIO2_1: Double = 1.57079632673412561417e+00; { 0x3FF921FB, 0x54400000 }
  PIO2_1T: Double = 6.07710050650619224932e-11; { 0x3DD0B461, 0x1A626331 }
  PIO2_2: Double = 6.07710050630396597660e-11; { 0x3DD0B461, 0x1A600000 }
  PIO2_2T: Double = 2.02226624879595063154e-21; { 0x3BA3198A, 0x2E037073 }
  PIO2_3: Double = 2.02226624871116645580e-21; { 0x3BA3198A, 0x2E000000 }
  PIO2_3T: Double = 8.47842766036889956997e-32; { 0x397B839A, 0x252049C1 }

{ the remainder of x rem pi/2 in y[0]+y[1]; the result is n mod 8 or, for
  medium x, n }
function RemPio2(AX: Double; var AY: TDoublePair): Int32;
var
  Z, W, T, R, Fn: Double;
  Tx: array[0..2] of Double;
  E0, I, J, Nx, N, Ix, Hx: Int32;
begin
  Hx := HighWord(AX);
  Ix := Hx and $7FFFFFFF;
  if Ix <= $3FE921FB then
  begin
    { |x| ~<= pi/4, no need for reduction }
    AY[0] := AX;
    AY[1] := 0;
    Exit(0);
  end;
  if Ix < $4002D97C then
  begin
    { |x| < 3pi/4, special case with n=+-1 }
    if Hx > 0 then
    begin
      Z := AX - PIO2_1;
      if Ix <> $3FF921FB then
      begin
        { 33+53 bit pi is good enough }
        AY[0] := Z - PIO2_1T;
        AY[1] := (Z - AY[0]) - PIO2_1T;
      end
      else
      begin
        { near pi/2, use 33+33+53 bit pi }
        Z := Z - PIO2_2;
        AY[0] := Z - PIO2_2T;
        AY[1] := (Z - AY[0]) - PIO2_2T;
      end;
      Exit(1);
    end
    else
    begin
      { negative x }
      Z := AX + PIO2_1;
      if Ix <> $3FF921FB then
      begin
        AY[0] := Z + PIO2_1T;
        AY[1] := (Z - AY[0]) + PIO2_1T;
      end
      else
      begin
        Z := Z + PIO2_2;
        AY[0] := Z + PIO2_2T;
        AY[1] := (Z - AY[0]) + PIO2_2T;
      end;
      Exit(-1);
    end;
  end;
  if Ix <= $413921FB then
  begin
    { |x| ~<= 2^19*(pi/2), medium size }
    T := FAbs(AX);
    N := Trunc(T * INVPIO2 + HALF);
    Fn := N;
    R := T - Fn * PIO2_1;
    W := Fn * PIO2_1T; { 1st round good to 85 bit }
    if (N < 32) and (Ix <> NPIO2_HW[N - 1]) then
      AY[0] := R - W { quick check no cancellation }
    else
    begin
      J := Ix shr 20;
      AY[0] := R - W;
      I := J - Int32((UInt32(HighWord(AY[0])) shr 20) and $7FF);
      if I > 16 then
      begin
        { 2nd iteration needed, good to 118 }
        T := R;
        W := Fn * PIO2_2;
        R := T - W;
        W := Fn * PIO2_2T - ((T - R) - W);
        AY[0] := R - W;
        I := J - Int32((UInt32(HighWord(AY[0])) shr 20) and $7FF);
        if I > 49 then
        begin
          { 3rd iteration needed, 151 bits acc }
          T := R;
          W := Fn * PIO2_3;
          R := T - W;
          W := Fn * PIO2_3T - ((T - R) - W);
          AY[0] := R - W;
        end;
      end;
    end;
    AY[1] := (R - AY[0]) - W;
    if Hx < 0 then
    begin
      AY[0] := -AY[0];
      AY[1] := -AY[1];
      Exit(-N);
    end;
    Exit(N);
  end;

  { all other (large) arguments }
  if Ix >= $7FF00000 then
  begin
    { x is inf or NaN }
    if IsNaNValue(AX) then
      AY[0] := QuietNaN(AX)
    else
      AY[0] := DefaultNaN;
    AY[1] := AY[0];
    Exit(0);
  end;
  { set z = scalbn(|x|,ilogb(x)-23) }
  E0 := (Ix shr 20) - 1046; { e0 = ilogb(z)-23 }
  Z := FromWords(UInt32(Ix - (E0 shl 20)), LowWord(AX));
  for I := 0 to 1 do
  begin
    Tx[I] := Trunc(Z);
    Z := (Z - Tx[I]) * TWO24;
  end;
  Tx[2] := Z;
  Nx := 3;
  while Tx[Nx - 1] = 0.0 do
    Dec(Nx); { skip zero term }
  N := KernelRemPio2(Tx, AY, E0, Nx);
  if Hx < 0 then
  begin
    AY[0] := -AY[0];
    AY[1] := -AY[1];
    Exit(-N);
  end;
  Result := N;
end;

{ ---- k_sin.c, k_cos.c, k_tan.c ---- }

const
  SIN_S1: Double = -1.66666666666666324348e-01; { 0xBFC55555, 0x55555549 }
  SIN_S2: Double = 8.33333333332248946124e-03; { 0x3F811111, 0x1110F8A6 }
  SIN_S3: Double = -1.98412698298579493134e-04; { 0xBF2A01A0, 0x19C161D5 }
  SIN_S4: Double = 2.75573137070700676789e-06; { 0x3EC71DE3, 0x57B1FE7D }
  SIN_S5: Double = -2.50507602534068634195e-08; { 0xBE5AE5E6, 0x8A2B9CEB }
  SIN_S6: Double = 1.58969099521155010221e-10; { 0x3DE5D93A, 0x5ACFD57C }

  COS_C1: Double = 4.16666666666666019037e-02; { 0x3FA55555, 0x5555554C }
  COS_C2: Double = -1.38888888888741095749e-03; { 0xBF56C16C, 0x16C15177 }
  COS_C3: Double = 2.48015872894767294178e-05; { 0x3EFA01A0, 0x19CB1590 }
  COS_C4: Double = -2.75573143513906633035e-07; { 0xBE927E4F, 0x809C52AD }
  COS_C5: Double = 2.08757232129817482790e-09; { 0x3E21EE9E, 0xBDB4B1C4 }
  COS_C6: Double = -1.13596475577881948265e-11; { 0xBDA8FAE9, 0xBE8838D4 }

  TAN_T: array[0..12] of Double = (
    3.33333333333334091986e-01, { 3FD55555, 55555563 }
    1.33333333333201242699e-01, { 3FC11111, 1110FE7A }
    5.39682539762260521377e-02, { 3FABA1BA, 1BB341FE }
    2.18694882948595424599e-02, { 3F9664F4, 8406D637 }
    8.86323982359930005737e-03, { 3F8226E3, E96E8493 }
    3.59207910759131235356e-03, { 3F6D6D22, C9560328 }
    1.45620945432529025516e-03, { 3F57DBC8, FEE08315 }
    5.88041240820264096874e-04, { 3F4344D8, F2F26501 }
    2.46463134818469906812e-04, { 3F3026F7, 1A8D1068 }
    7.81794442939557092300e-05, { 3F147E88, A03792A6 }
    7.14072491382608190305e-05, { 3F12B80F, 32F0A7E9 }
    -1.85586374855275456654e-05, { BEF375CB, DB605373 }
    2.59073051863633712884e-05); { 3EFB2A70, 74BF7AD4 }
  TAN_PIO4: Double = 7.85398163397448278999e-01; { 3FE921FB, 54442D18 }
  TAN_PIO4LO: Double = 3.06161699786838301793e-17; { 3C81A626, 33145C07 }

{ sin(x+y) on [-pi/4, pi/4], y the tail of x; AIY = 0 when y is 0 }
function KernelSin(AX, AY: Double; AIY: Int32): Double;
var
  Z, R, V: Double;
  Ix: Int32;
begin
  Ix := HighWord(AX) and $7FFFFFFF;
  if Ix < $3E400000 then
  begin
    { |x| < 2**-27 }
    if Trunc(AX) = 0 then
      Exit(AX);
  end;
  Z := AX * AX;
  V := Z * AX;
  R := SIN_S2 + Z * (SIN_S3 + Z * (SIN_S4 + Z * (SIN_S5 + Z * SIN_S6)));
  if AIY = 0 then
    Result := AX + V * (SIN_S1 + Z * R)
  else
    Result := AX - ((Z * (HALF * AY - V * R) - AY) - V * SIN_S1);
end;

{ cos(x+y) on [-pi/4, pi/4], y the tail of x }
function KernelCos(AX, AY: Double): Double;
var
  A, Hz, Z, R, Qx: Double;
  Ix: Int32;
begin
  Ix := HighWord(AX) and $7FFFFFFF;
  if Ix < $3E400000 then
  begin
    { |x| < 2**-27 }
    if Trunc(AX) = 0 then
      Exit(ONE);
  end;
  Z := AX * AX;
  R := Z * (COS_C1 + Z * (COS_C2 + Z * (COS_C3 + Z * (COS_C4 + Z * (COS_C5 +
    Z * COS_C6)))));
  if Ix < $3FD33333 then
    { |x| < 0.3 }
    Result := ONE - (0.5 * Z - (Z * R - AX * AY))
  else
  begin
    if Ix > $3FE90000 then
      { x > 0.78125 }
      Qx := 0.28125
    else
      Qx := FromWords(UInt32(Ix - $00200000), 0); { x/4 }
    Hz := 0.5 * Z - Qx;
    A := ONE - Qx;
    Result := A - (Hz - (Z * R - AX * AY));
  end;
end;

{ tan(x+y) on [-pi/4, pi/4] when AIY = 1, -1/tan(x+y) when AIY = -1 }
function KernelTan(AX, AY: Double; AIY: Int32): Double;
var
  Z, R, V, W, S, A, T: Double;
  Ix, Hx: Int32;
begin
  Hx := HighWord(AX);
  Ix := Hx and $7FFFFFFF;
  if Ix < $3E300000 then
  begin
    { x < 2**-28 }
    if Trunc(AX) = 0 then
    begin
      if ((UInt32(Ix) or LowWord(AX)) or UInt32(AIY + 1)) = 0 then
        { -1/tan(+-0) }
        Exit(CopySign(Infinity, AX))
      else if AIY = 1 then
        Exit(AX)
      else
      begin
        { compute -1 / (x+y) carefully }
        Z := AX + AY;
        W := Z;
        SetLowWord(Z, 0);
        V := AY - (Z - AX);
        A := -ONE / W;
        T := A;
        SetLowWord(T, 0);
        S := ONE + T * Z;
        Exit(T + A * (S + T * V));
      end;
    end;
  end;
  if Ix >= $3FE59428 then
  begin
    { |x| >= 0.6744 }
    if Hx < 0 then
    begin
      AX := -AX;
      AY := -AY;
    end;
    Z := TAN_PIO4 - AX;
    W := TAN_PIO4LO - AY;
    AX := Z + W;
    AY := 0.0;
  end;
  Z := AX * AX;
  W := Z * Z;
  { Break x^5*(T[1]+x^2*T[2]+...) into
    x^5(T[1]+x^4*T[3]+...+x^20*T[11]) +
    x^5(x^2*(T[2]+x^4*T[4]+...+x^22*[T12])) }
  R := TAN_T[1] + W * (TAN_T[3] + W * (TAN_T[5] + W * (TAN_T[7] + W *
    (TAN_T[9] + W * TAN_T[11]))));
  V := Z * (TAN_T[2] + W * (TAN_T[4] + W * (TAN_T[6] + W * (TAN_T[8] + W *
    (TAN_T[10] + W * TAN_T[12])))));
  S := Z * AX;
  R := AY + Z * (S * (R + V) + AY);
  R := R + TAN_T[0] * S;
  W := AX + R;
  if Ix >= $3FE59428 then
  begin
    V := AIY;
    Exit((1 - Int32((UInt32(Hx) shr 30) and 2)) *
      (V - 2.0 * (AX - (W * W / (W + V) - R))));
  end;
  if AIY = 1 then
    Exit(W);
  { compute -1.0 / (x+r) accurately }
  Z := W;
  SetLowWord(Z, 0);
  V := R - (Z - AX); { z+v = r+x }
  A := -1.0 / W;
  T := A;
  SetLowWord(T, 0);
  S := 1.0 + T * Z;
  Result := T + A * (S + T * V);
end;

{ ---- s_sin.c, s_cos.c, s_tan.c ---- }

function FdlibmSin(AX: Double): Double;
var
  Y: TDoublePair;
  N, Ix: Int32;
begin
  Ix := HighWord(AX) and $7FFFFFFF;
  if Ix <= $3FE921FB then
    Exit(KernelSin(AX, 0.0, 0));
  if Ix >= $7FF00000 then
  begin
    { sin(Inf or NaN) is NaN }
    if IsNaNValue(AX) then
      Exit(QuietNaN(AX));
    Exit(DefaultNaN);
  end;
  N := RemPio2(AX, Y);
  case N and 3 of
    0: Result := KernelSin(Y[0], Y[1], 1);
    1: Result := KernelCos(Y[0], Y[1]);
    2: Result := -KernelSin(Y[0], Y[1], 1);
  else
    Result := -KernelCos(Y[0], Y[1]);
  end;
end;

function FdlibmCos(AX: Double): Double;
var
  Y: TDoublePair;
  N, Ix: Int32;
begin
  Ix := HighWord(AX) and $7FFFFFFF;
  if Ix <= $3FE921FB then
    Exit(KernelCos(AX, 0.0));
  if Ix >= $7FF00000 then
  begin
    if IsNaNValue(AX) then
      Exit(QuietNaN(AX));
    Exit(DefaultNaN);
  end;
  N := RemPio2(AX, Y);
  case N and 3 of
    0: Result := KernelCos(Y[0], Y[1]);
    1: Result := -KernelSin(Y[0], Y[1], 1);
    2: Result := -KernelCos(Y[0], Y[1]);
  else
    Result := KernelSin(Y[0], Y[1], 1);
  end;
end;

function FdlibmTan(AX: Double): Double;
var
  Y: TDoublePair;
  N, Ix: Int32;
begin
  Ix := HighWord(AX) and $7FFFFFFF;
  if Ix <= $3FE921FB then
    Exit(KernelTan(AX, 0.0, 1));
  if Ix >= $7FF00000 then
  begin
    if IsNaNValue(AX) then
      Exit(QuietNaN(AX));
    Exit(DefaultNaN);
  end;
  N := RemPio2(AX, Y);
  { 1 -- n even, -1 -- n odd }
  Result := KernelTan(Y[0], Y[1], 1 - ((N and 1) shl 1));
end;

{ ---- e_asin.c, e_acos.c ---- }

const
  PIO2_HI: Double = 1.57079632679489655800e+00; { 0x3FF921FB, 0x54442D18 }
  PIO2_LO: Double = 6.12323399573676603587e-17; { 0x3C91A626, 0x33145C07 }
  PIO4_HI: Double = 7.85398163397448278999e-01; { 0x3FE921FB, 0x54442D18 }
  PI_VALUE: Double = 3.14159265358979311600e+00; { 0x400921FB, 0x54442D18 }
  ASIN_PS0: Double = 1.66666666666666657415e-01; { 0x3FC55555, 0x55555555 }
  ASIN_PS1: Double = -3.25565818622400915405e-01; { 0xBFD4D612, 0x03EB6F7D }
  ASIN_PS2: Double = 2.01212532134862925881e-01; { 0x3FC9C155, 0x0E884455 }
  ASIN_PS3: Double = -4.00555345006794114027e-02; { 0xBFA48228, 0xB5688F3B }
  ASIN_PS4: Double = 7.91534994289814532176e-04; { 0x3F49EFE0, 0x7501B288 }
  ASIN_PS5: Double = 3.47933107596021167570e-05; { 0x3F023DE1, 0x0DFDF709 }
  ASIN_QS1: Double = -2.40339491173441421878e+00; { 0xC0033A27, 0x1C8A2D4B }
  ASIN_QS2: Double = 2.02094576023350569471e+00; { 0x40002AE5, 0x9C598AC8 }
  ASIN_QS3: Double = -6.88283971605453293030e-01; { 0xBFE6066C, 0x1B8D0159 }
  ASIN_QS4: Double = 7.70381505559019352791e-02; { 0x3FB3B8C5, 0xB12E9282 }

function FdlibmAsin(AX: Double): Double;
var
  T, W, P, Q, C, R, S: Double;
  Hx, Ix: Int32;
begin
  Hx := HighWord(AX);
  Ix := Hx and $7FFFFFFF;
  if Ix >= $3FF00000 then
  begin
    { |x| >= 1 }
    if ((Ix - $3FF00000) or Int32(LowWord(AX))) = 0 then
      { asin(1) = +-pi/2 with inexact }
      Exit(AX * PIO2_HI + AX * PIO2_LO);
    { asin(|x|>1) is NaN }
    if IsNaNValue(AX) then
      Exit(QuietNaN(AX));
    Exit(DefaultNaN);
  end
  else if Ix < $3FE00000 then
  begin
    { |x| < 0.5 }
    if Ix < $3E400000 then
      { |x| < 2**-27: x with inexact if x != 0 }
      Exit(AX);
    T := AX * AX;
    P := T * (ASIN_PS0 + T * (ASIN_PS1 + T * (ASIN_PS2 + T * (ASIN_PS3 + T *
      (ASIN_PS4 + T * ASIN_PS5)))));
    Q := ONE + T * (ASIN_QS1 + T * (ASIN_QS2 + T * (ASIN_QS3 + T * ASIN_QS4)));
    W := P / Q;
    Exit(AX + AX * W);
  end;
  { 1 > |x| >= 0.5 }
  W := ONE - FAbs(AX);
  T := W * 0.5;
  P := T * (ASIN_PS0 + T * (ASIN_PS1 + T * (ASIN_PS2 + T * (ASIN_PS3 + T *
    (ASIN_PS4 + T * ASIN_PS5)))));
  Q := ONE + T * (ASIN_QS1 + T * (ASIN_QS2 + T * (ASIN_QS3 + T * ASIN_QS4)));
  S := Sqrt(T);
  if Ix >= $3FEF3333 then
  begin
    { |x| > 0.975 }
    W := P / Q;
    T := PIO2_HI - (2.0 * (S + S * W) - PIO2_LO);
  end
  else
  begin
    W := S;
    SetLowWord(W, 0);
    C := (T - W * W) / (S + W);
    R := P / Q;
    P := 2.0 * S * R - (PIO2_LO - 2.0 * C);
    Q := PIO4_HI - 2.0 * W;
    T := PIO4_HI - (P - Q);
  end;
  if Hx > 0 then
    Result := T
  else
    Result := -T;
end;

function FdlibmAcos(AX: Double): Double;
var
  Z, P, Q, R, W, S, C, Df: Double;
  Hx, Ix: Int32;
begin
  Hx := HighWord(AX);
  Ix := Hx and $7FFFFFFF;
  if Ix >= $3FF00000 then
  begin
    { |x| >= 1 }
    if ((Ix - $3FF00000) or Int32(LowWord(AX))) = 0 then
    begin
      { |x| == 1 }
      if Hx > 0 then
        Exit(0.0); { acos(1) = 0 }
      Exit(PI_VALUE + 2.0 * PIO2_LO); { acos(-1) = pi }
    end;
    { acos(|x|>1) is NaN }
    if IsNaNValue(AX) then
      Exit(QuietNaN(AX));
    Exit(DefaultNaN);
  end;
  if Ix < $3FE00000 then
  begin
    { |x| < 0.5 }
    if Ix <= $3C600000 then
      Exit(PIO2_HI + PIO2_LO); { if |x| < 2**-57 }
    Z := AX * AX;
    P := Z * (ASIN_PS0 + Z * (ASIN_PS1 + Z * (ASIN_PS2 + Z * (ASIN_PS3 + Z *
      (ASIN_PS4 + Z * ASIN_PS5)))));
    Q := ONE + Z * (ASIN_QS1 + Z * (ASIN_QS2 + Z * (ASIN_QS3 + Z * ASIN_QS4)));
    R := P / Q;
    Result := PIO2_HI - (AX - (PIO2_LO - AX * R));
  end
  else if Hx < 0 then
  begin
    { x < -0.5 }
    Z := (ONE + AX) * 0.5;
    P := Z * (ASIN_PS0 + Z * (ASIN_PS1 + Z * (ASIN_PS2 + Z * (ASIN_PS3 + Z *
      (ASIN_PS4 + Z * ASIN_PS5)))));
    Q := ONE + Z * (ASIN_QS1 + Z * (ASIN_QS2 + Z * (ASIN_QS3 + Z * ASIN_QS4)));
    S := Sqrt(Z);
    R := P / Q;
    W := R * S - PIO2_LO;
    Result := PI_VALUE - 2.0 * (S + W);
  end
  else
  begin
    { x > 0.5 }
    Z := (ONE - AX) * 0.5;
    S := Sqrt(Z);
    Df := S;
    SetLowWord(Df, 0);
    C := (Z - Df * Df) / (S + Df);
    P := Z * (ASIN_PS0 + Z * (ASIN_PS1 + Z * (ASIN_PS2 + Z * (ASIN_PS3 + Z *
      (ASIN_PS4 + Z * ASIN_PS5)))));
    Q := ONE + Z * (ASIN_QS1 + Z * (ASIN_QS2 + Z * (ASIN_QS3 + Z * ASIN_QS4)));
    R := P / Q;
    W := R * S + C;
    Result := 2.0 * (Df + W);
  end;
end;

{ ---- s_atan.c, e_atan2.c ---- }

const
  ATAN_HI: array[0..3] of Double = (
    4.63647609000806093515e-01, { atan(0.5)hi 0x3FDDAC67, 0x0561BB4F }
    7.85398163397448278999e-01, { atan(1.0)hi 0x3FE921FB, 0x54442D18 }
    9.82793723247329054082e-01, { atan(1.5)hi 0x3FEF730B, 0xD281F69B }
    1.57079632679489655800e+00); { atan(inf)hi 0x3FF921FB, 0x54442D18 }
  ATAN_LO: array[0..3] of Double = (
    2.26987774529616870924e-17, { atan(0.5)lo 0x3C7A2B7F, 0x222F65E2 }
    3.06161699786838301793e-17, { atan(1.0)lo 0x3C81A626, 0x33145C07 }
    1.39033110312309984516e-17, { atan(1.5)lo 0x3C700788, 0x7AF0CBBD }
    6.12323399573676603587e-17); { atan(inf)lo 0x3C91A626, 0x33145C07 }
  ATAN_T: array[0..10] of Double = (
    3.33333333333329318027e-01, { 0x3FD55555, 0x5555550D }
    -1.99999999998764832476e-01, { 0xBFC99999, 0x9998EBC4 }
    1.42857142725034663711e-01, { 0x3FC24924, 0x920083FF }
    -1.11111104054623557880e-01, { 0xBFBC71C6, 0xFE231671 }
    9.09088713343650656196e-02, { 0x3FB745CD, 0xC54C206E }
    -7.69187620504482999495e-02, { 0xBFB3B0F2, 0xAF749A6D }
    6.66107313738753120669e-02, { 0x3FB10D66, 0xA0D03D51 }
    -5.83357013379057348645e-02, { 0xBFADDE2D, 0x52DEFD9A }
    4.97687799461593236017e-02, { 0x3FA97B4B, 0x24760DEB }
    -3.65315727442169155270e-02, { 0xBFA2B444, 0x2C6A6C2F }
    1.62858201153657823623e-02); { 0x3F90AD3A, 0xE322DA11 }

  PI_O_4: Double = 7.8539816339744827900E-01; { 0x3FE921FB, 0x54442D18 }
  PI_O_2: Double = 1.5707963267948965580E+00; { 0x3FF921FB, 0x54442D18 }
  PI_LO: Double = 1.2246467991473531772E-16; { 0x3CA1A626, 0x33145C07 }

function FdlibmAtan(AX: Double): Double;
var
  W, S1, S2, Z: Double;
  Ix, Hx, Id: Int32;
begin
  Hx := HighWord(AX);
  Ix := Hx and $7FFFFFFF;
  if Ix >= $44100000 then
  begin
    { if |x| >= 2^66 }
    if IsNaNValue(AX) then
      Exit(QuietNaN(AX));
    if Hx > 0 then
      Exit(ATAN_HI[3] + ATAN_LO[3]);
    Exit(-ATAN_HI[3] - ATAN_LO[3]);
  end;
  if Ix < $3FDC0000 then
  begin
    { |x| < 0.4375 }
    if Ix < $3E200000 then
      { |x| < 2^-29 }
      Exit(AX);
    Id := -1;
  end
  else
  begin
    AX := FAbs(AX);
    if Ix < $3FF30000 then
    begin
      { |x| < 1.1875 }
      if Ix < $3FE60000 then
      begin
        { 7/16 <= |x| < 11/16 }
        Id := 0;
        AX := (2.0 * AX - ONE) / (2.0 + AX);
      end
      else
      begin
        { 11/16 <= |x| < 19/16 }
        Id := 1;
        AX := (AX - ONE) / (AX + ONE);
      end;
    end
    else
    begin
      if Ix < $40038000 then
      begin
        { |x| < 2.4375 }
        Id := 2;
        AX := (AX - 1.5) / (ONE + 1.5 * AX);
      end
      else
      begin
        { 2.4375 <= |x| < 2^66 }
        Id := 3;
        AX := -1.0 / AX;
      end;
    end;
  end;
  { end of argument reduction }
  Z := AX * AX;
  W := Z * Z;
  { break sum from i=0 to 10 aT[i]z**(i+1) into odd and even poly }
  S1 := Z * (ATAN_T[0] + W * (ATAN_T[2] + W * (ATAN_T[4] + W * (ATAN_T[6] + W *
    (ATAN_T[8] + W * ATAN_T[10])))));
  S2 := W * (ATAN_T[1] + W * (ATAN_T[3] + W * (ATAN_T[5] + W * (ATAN_T[7] + W *
    ATAN_T[9]))));
  if Id < 0 then
    Exit(AX - AX * (S1 + S2));
  Z := ATAN_HI[Id] - ((AX * (S1 + S2) - ATAN_LO[Id]) - AX);
  if Hx < 0 then
    Result := -Z
  else
    Result := Z;
end;

function FdlibmAtan2(AY, AX: Double): Double;
var
  Z: Double;
  K, M, Hx, Hy, Ix, Iy: Int32;
  Lx, Ly: UInt32;
begin
  Hx := HighWord(AX);
  Ix := Hx and $7FFFFFFF;
  Lx := LowWord(AX);
  Hy := HighWord(AY);
  Iy := Hy and $7FFFFFFF;
  Ly := LowWord(AY);
  if IsNaNValue(AX) then
    Exit(QuietNaN(AX)); { x or y is NaN }
  if IsNaNValue(AY) then
    Exit(QuietNaN(AY));
  if ((Hx - $3FF00000) or Int32(Lx)) = 0 then
    Exit(FdlibmAtan(AY)); { x = 1.0 }
  { 2*sign(x)+sign(y) }
  M := Int32((UInt32(Hy) shr 31) and 1) or Int32((UInt32(Hx) shr 30) and 2);

  { when y = 0 }
  if (UInt32(Iy) or Ly) = 0 then
  begin
    case M of
      0, 1: Exit(AY); { atan(+-0,+anything) = +-0 }
      2: Exit(PI_VALUE + TINY); { atan(+0,-anything) = pi }
      3: Exit(-PI_VALUE - TINY); { atan(-0,-anything) = -pi }
    end;
  end;
  { when x = 0 }
  if (UInt32(Ix) or Lx) = 0 then
  begin
    if Hy < 0 then
      Exit(-PI_O_2 - TINY);
    Exit(PI_O_2 + TINY);
  end;

  { when x is INF }
  if Ix = $7FF00000 then
  begin
    if Iy = $7FF00000 then
    begin
      case M of
        0: Exit(PI_O_4 + TINY); { atan(+INF,+INF) }
        1: Exit(-PI_O_4 - TINY); { atan(-INF,+INF) }
        2: Exit(3.0 * PI_O_4 + TINY); { atan(+INF,-INF) }
      else
        Exit(-3.0 * PI_O_4 - TINY); { atan(-INF,-INF) }
      end;
    end
    else
    begin
      case M of
        0: Exit(0.0); { atan(+...,+INF) }
        1: Exit(-0.0); { atan(-...,+INF) }
        2: Exit(PI_VALUE + TINY); { atan(+...,-INF) }
      else
        Exit(-PI_VALUE - TINY); { atan(-...,-INF) }
      end;
    end;
  end;
  { when y is INF }
  if Iy = $7FF00000 then
  begin
    if Hy < 0 then
      Exit(-PI_O_2 - TINY);
    Exit(PI_O_2 + TINY);
  end;

  { compute y/x }
  K := SarLongint(Iy - Ix, 20);
  if K > 60 then
    Z := PI_O_2 + 0.5 * PI_LO { |y/x| > 2**60 }
  else if (Hx < 0) and (K < -60) then
    Z := 0.0 { |y|/x < -2**60 }
  else
    Z := FdlibmAtan(FAbs(AY / AX)); { safe to do y/x }
  case M of
    0: Result := Z; { atan(+,+) }
    1: Result := -Z; { atan(-,+) }
    2: Result := PI_VALUE - (Z - PI_LO); { atan(+,-) }
  else
    Result := (Z - PI_LO) - PI_VALUE; { atan(-,-) }
  end;
end;

{ ---- e_exp.c ---- }

const
  EXP_HALF: array[0..1] of Double = (0.5, -0.5);
  TWOM1000: Double = 9.33263618503218878990e-302; { 2**-1000=0x01700000,0 }
  O_THRESHOLD: Double = 7.09782712893383973096e+02; { 0x40862E42, 0xFEFA39EF }
  U_THRESHOLD: Double = -7.45133219101941108420e+02; { 0xc0874910, 0xD52D3051 }
  LN2_HI_PAIR: array[0..1] of Double = (
    6.93147180369123816490e-01, { 0x3fe62e42, 0xfee00000 }
    -6.93147180369123816490e-01); { 0xbfe62e42, 0xfee00000 }
  LN2_LO_PAIR: array[0..1] of Double = (
    1.90821492927058770002e-10, { 0x3dea39ef, 0x35793c76 }
    -1.90821492927058770002e-10); { 0xbdea39ef, 0x35793c76 }
  INVLN2: Double = 1.44269504088896338700e+00; { 0x3ff71547, 0x652b82fe }
  EXP_P1: Double = 1.66666666666666019037e-01; { 0x3FC55555, 0x5555553E }
  EXP_P2: Double = -2.77777777770155933842e-03; { 0xBF66C16C, 0x16BEBD93 }
  EXP_P3: Double = 6.61375632143793436117e-05; { 0x3F11566A, 0xAF25DE2C }
  EXP_P4: Double = -1.65339022054652515390e-06; { 0xBEBBBD41, 0xC5D26BF1 }
  EXP_P5: Double = 4.13813679705723846039e-08; { 0x3E663769, 0x72BEA4D0 }

function FdlibmExp(AX: Double): Double;
var
  Y, Hi, Lo, C, T: Double;
  K, Xsb: Int32;
  Hx: UInt32;
begin
  Hi := 0.0;
  Lo := 0.0;
  K := 0;
  Hx := UInt32(HighWord(AX));
  Xsb := Int32((Hx shr 31) and 1); { sign bit of x }
  Hx := Hx and $7FFFFFFF; { high word of |x| }

  { filter out non-finite argument }
  if Hx >= $40862E42 then
  begin
    { if |x| >= 709.78... }
    if Hx >= $7FF00000 then
    begin
      if ((Hx and $FFFFF) or LowWord(AX)) <> 0 then
        Exit(QuietNaN(AX)); { NaN }
      if Xsb = 0 then
        Exit(AX); { exp(+-inf) = (inf, 0) }
      Exit(0.0);
    end;
    if AX > O_THRESHOLD then
      Exit(Infinity); { overflow }
    if AX < U_THRESHOLD then
      Exit(TWOM1000 * TWOM1000); { underflow }
  end;

  { argument reduction }
  if Hx > $3FD62E42 then
  begin
    { if |x| > 0.5 ln2 }
    if Hx < $3FF0A2B2 then
    begin
      { and |x| < 1.5 ln2. exp(1) is e exactly, as V8's port of this code
        returns it: the reduction below gets its last bit wrong }
      if AX = 1.0 then
        Exit(2.71828182845904509080); { 0x4005BF0A, 0x8B145769: Math.E }
      Hi := AX - LN2_HI_PAIR[Xsb];
      Lo := LN2_LO_PAIR[Xsb];
      K := 1 - Xsb - Xsb;
    end
    else
    begin
      K := Trunc(INVLN2 * AX + EXP_HALF[Xsb]);
      T := K;
      Hi := AX - T * LN2_HI_PAIR[0]; { t*ln2HI is exact here }
      Lo := T * LN2_LO_PAIR[0];
    end;
    AX := Hi - Lo;
  end
  else if Hx < $3E300000 then
    { when |x| < 2**-28 }
    Exit(ONE + AX)
  else
    K := 0;

  { x is now in primary range }
  T := AX * AX;
  C := AX - T * (EXP_P1 + T * (EXP_P2 + T * (EXP_P3 + T * (EXP_P4 + T *
    EXP_P5))));
  if K = 0 then
    Exit(ONE - ((AX * C) / (C - 2.0) - AX));
  Y := ONE - ((Lo - (AX * C) / (2.0 - C)) - Hi);
  if K >= -1021 then
  begin
    SetHighWord(Y, UInt32(HighWord(Y)) + UInt32(K shl 20)); { add k to y's exponent }
    Result := Y;
  end
  else
  begin
    SetHighWord(Y, UInt32(HighWord(Y)) + UInt32((K + 1000) shl 20));
    Result := Y * TWOM1000;
  end;
end;

{ ---- e_log.c, k_log.h ---- }

const
  LN2_HI: Double = 6.93147180369123816490e-01; { 3fe62e42 fee00000 }
  LN2_LO: Double = 1.90821492927058770002e-10; { 3dea39ef 35793c76 }
  LG1: Double = 6.666666666666735130e-01; { 3FE55555 55555593 }
  LG2: Double = 3.999999999940941908e-01; { 3FD99999 9997FA04 }
  LG3: Double = 2.857142874366239149e-01; { 3FD24924 94229359 }
  LG4: Double = 2.222219843214978396e-01; { 3FCC71C5 1D8E78AF }
  LG5: Double = 1.818357216161805012e-01; { 3FC74664 96CB03DE }
  LG6: Double = 1.531383769920937332e-01; { 3FC39A09 D078C69F }
  LG7: Double = 1.479819860511658591e-01; { 3FC2F112 DF3E5244 }
  ONE_THIRD: Double = 0.33333333333333333;
  TWO_THIRDS: Double = 0.66666666666666666;

function FdlibmLog(AX: Double): Double;
var
  Hfsq, F, S, Z, R, W, T1, T2, Dk: Double;
  K, Hx, I, J: Int32;
  Lx: UInt32;
begin
  Hx := HighWord(AX);
  Lx := LowWord(AX);
  K := 0;
  if Hx < $00100000 then
  begin
    { x < 2**-1022 }
    if (UInt32(Hx and $7FFFFFFF) or Lx) = 0 then
      Exit(NegativeInfinity); { log(+-0) = -inf }
    if Hx < 0 then
    begin
      if IsNaNValue(AX) then
        Exit(QuietNaN(AX));
      Exit(DefaultNaN); { log(-#) = NaN }
    end;
    K := K - 54;
    AX := AX * TWO54; { subnormal number, scale up x }
    Hx := HighWord(AX);
  end;
  if Hx >= $7FF00000 then
    Exit(AX + AX);
  K := K + (Hx shr 20) - 1023;
  Hx := Hx and $000FFFFF;
  I := (Hx + $95F64) and $100000;
  SetHighWord(AX, UInt32(Hx or (I xor $3FF00000))); { normalize x or x/2 }
  K := K + (I shr 20);
  F := AX - 1.0;
  if ($000FFFFF and (2 + Hx)) < 3 then
  begin
    { |f| < 2**-20 }
    if F = 0.0 then
    begin
      if K = 0 then
        Exit(0.0);
      Dk := K;
      Exit(Dk * LN2_HI + Dk * LN2_LO);
    end;
    R := F * F * (0.5 - ONE_THIRD * F);
    if K = 0 then
      Exit(F - R);
    Dk := K;
    Exit(Dk * LN2_HI - ((R - Dk * LN2_LO) - F));
  end;
  S := F / (2.0 + F);
  Dk := K;
  Z := S * S;
  I := Hx - $6147A;
  W := Z * Z;
  J := $6B851 - Hx;
  T1 := W * (LG2 + W * (LG4 + W * LG6));
  T2 := Z * (LG1 + W * (LG3 + W * (LG5 + W * LG7)));
  I := I or J;
  R := T2 + T1;
  if I > 0 then
  begin
    Hfsq := 0.5 * F * F;
    if K = 0 then
      Exit(F - (Hfsq - S * (Hfsq + R)));
    Result := Dk * LN2_HI - ((Hfsq - (S * (Hfsq + R) + Dk * LN2_LO)) - F);
  end
  else
  begin
    if K = 0 then
      Exit(F - S * (F - R));
    Result := Dk * LN2_HI - ((S * (F - R) - Dk * LN2_LO) - F);
  end;
end;

{ k_log.h's k_log1p: log(1+f) - f + f*f/2 for 1+f in [sqrt(2)/2, sqrt(2)] }
function KernelLog1p(AF: Double): Double;
var
  Hfsq, S, Z, R, W, T1, T2: Double;
begin
  S := AF / (2.0 + AF);
  Z := S * S;
  W := Z * Z;
  T1 := W * (LG2 + W * (LG4 + W * LG6));
  T2 := Z * (LG1 + W * (LG3 + W * (LG5 + W * LG7)));
  R := T2 + T1;
  Hfsq := 0.5 * AF * AF;
  Result := S * (Hfsq + R);
end;

{ ---- FreeBSD msun e_log2.c ---- }

const
  IVLN2HI: Double = 1.44269504072144627571e+00; { 0x3ff71547, 0x65200000 }
  IVLN2LO: Double = 1.67517131648865118353e-10; { 0x3de705fc, 0x2eefa200 }

function FdlibmLog2(AX: Double): Double;
var
  F, Hfsq, Hi, Lo, R, ValHi, ValLo, W, Y: Double;
  I, K, Hx: Int32;
  Lx: UInt32;
begin
  Hx := HighWord(AX);
  Lx := LowWord(AX);
  K := 0;
  if Hx < $00100000 then
  begin
    { x < 2**-1022 }
    if (UInt32(Hx and $7FFFFFFF) or Lx) = 0 then
      Exit(NegativeInfinity); { log(+-0) = -inf }
    if Hx < 0 then
    begin
      if IsNaNValue(AX) then
        Exit(QuietNaN(AX));
      Exit(DefaultNaN); { log(-#) = NaN }
    end;
    K := K - 54;
    AX := AX * TWO54; { subnormal number, scale up x }
    Hx := HighWord(AX);
  end;
  if Hx >= $7FF00000 then
    Exit(AX + AX);
  if (Hx = $3FF00000) and (Lx = 0) then
    Exit(0.0); { log(1) = +0 }
  K := K + (Hx shr 20) - 1023;
  Hx := Hx and $000FFFFF;
  I := (Hx + $95F64) and $100000;
  SetHighWord(AX, UInt32(Hx or (I xor $3FF00000))); { normalize x or x/2 }
  K := K + (I shr 20);
  Y := K;
  F := AX - 1.0;
  Hfsq := 0.5 * F * F;
  R := KernelLog1p(F);
  { f-hfsq in extra precision, then y added in extra precision (see e_log2.c) }
  Hi := F - Hfsq;
  SetLowWord(Hi, 0);
  Lo := (F - Hi) - Hfsq + R;
  ValHi := Hi * IVLN2HI;
  ValLo := (Lo + Hi) * IVLN2LO + Lo * IVLN2HI;
  { spadd(val_hi, val_lo, y) }
  W := Y + ValHi;
  ValLo := ValLo + ((Y - W) + ValHi);
  ValHi := W;
  Result := ValLo + ValHi;
end;

{ ---- FreeBSD msun e_log10.c ----
  fdlibm 5.3's e_log10.c (n*log10(2) + log(x)/ln10) is up to 1.8 ulp off near
  1; FreeBSD's reduces x as log does and combines the pieces in extra
  precision, as its log2 does, which keeps it within 0.6 ulp. }

const
  IVLN10HI: Double = 4.34294481878168880939e-01; { 0x3fdbcb7b, 0x15200000 }
  IVLN10LO: Double = 2.50829467116452752298e-11; { 0x3dbb9438, 0xca9aadd5 }
  LOG10_2HI: Double = 3.01029995663611771306e-01; { 0x3FD34413, 0x509F6000 }
  LOG10_2LO: Double = 3.69423907715893078616e-13; { 0x3D59FEF3, 0x11F12B36 }

function FdlibmLog10(AX: Double): Double;
var
  F, Hfsq, Hi, Lo, R, ValHi, ValLo, W, Y, Y2: Double;
  I, K, Hx: Int32;
  Lx: UInt32;
begin
  Hx := HighWord(AX);
  Lx := LowWord(AX);
  K := 0;
  if Hx < $00100000 then
  begin
    { x < 2**-1022 }
    if (UInt32(Hx and $7FFFFFFF) or Lx) = 0 then
      Exit(NegativeInfinity); { log(+-0) = -inf }
    if Hx < 0 then
    begin
      if IsNaNValue(AX) then
        Exit(QuietNaN(AX));
      Exit(DefaultNaN); { log(-#) = NaN }
    end;
    K := K - 54;
    AX := AX * TWO54; { subnormal number, scale up x }
    Hx := HighWord(AX);
  end;
  if Hx >= $7FF00000 then
    Exit(AX + AX);
  if (Hx = $3FF00000) and (Lx = 0) then
    Exit(0.0); { log(1) = +0 }
  K := K + (Hx shr 20) - 1023;
  Hx := Hx and $000FFFFF;
  I := (Hx + $95F64) and $100000;
  SetHighWord(AX, UInt32(Hx or (I xor $3FF00000))); { normalize x or x/2 }
  K := K + (I shr 20);
  Y := K;
  F := AX - 1.0;
  Hfsq := 0.5 * F * F;
  R := KernelLog1p(F);
  { see FdlibmLog2 }
  Hi := F - Hfsq;
  SetLowWord(Hi, 0);
  Lo := (F - Hi) - Hfsq + R;
  ValHi := Hi * IVLN10HI;
  Y2 := Y * LOG10_2HI;
  ValLo := Y * LOG10_2LO + (Lo + Hi) * IVLN10LO + Lo * IVLN10HI;
  W := Y2 + ValHi;
  ValLo := ValLo + ((Y2 - W) + ValHi);
  ValHi := W;
  Result := ValLo + ValHi;
end;

{ ---- s_cbrt.c ---- }

const
  CBRT_B1: UInt32 = 715094163; { B1 = (682-0.03306235651)*2**20 }
  CBRT_B2: UInt32 = 696219795; { B2 = (664-0.03306235651)*2**20 }
  CBRT_C: Double = 5.42857142857142815906e-01; { 19/35 = 0x3FE15F15, 0xF15F15F1 }
  CBRT_D: Double = -7.05306122448979611050e-01; { -864/1225 = 0xBFE691DE, 0x2532C834 }
  CBRT_E: Double = 1.41428571428571436819e+00; { 99/70 = 0x3FF6A0EA, 0x0EA0EA0F }
  CBRT_F: Double = 1.60714285714285720630e+00; { 45/28 = 0x3FF9B6DB, 0x6DB6DB6E }
  CBRT_G: Double = 3.57142857142857150787e-01; { 5/14 = 0x3FD6DB6D, 0xB6DB6DB7 }

function FdlibmCbrt(AX: Double): Double;
var
  Hx: UInt32;
  R, S, T, W: Double;
  Sign: UInt32;
begin
  T := 0.0;
  Hx := UInt32(HighWord(AX));
  Sign := Hx and $80000000; { sign = sign(x) }
  Hx := Hx xor Sign;
  if Hx >= $7FF00000 then
    Exit(AX + AX); { cbrt(NaN,INF) is itself }
  if (Hx or LowWord(AX)) = 0 then
    Exit(AX); { cbrt(0) is itself }
  SetHighWord(AX, Hx); { x <- |x| }

  { rough cbrt to 5 bits }
  if Hx < $00100000 then
  begin
    { subnormal number }
    SetHighWord(T, $43500000); { set t = 2**54 }
    T := T * AX;
    SetHighWord(T, UInt32(HighWord(T)) div 3 + CBRT_B2);
  end
  else
    SetHighWord(T, Hx div 3 + CBRT_B1);

  { new cbrt to 23 bits, may be implemented in single precision }
  R := T * T / AX;
  S := CBRT_C + R * T;
  T := T * (CBRT_G + CBRT_F / (S + CBRT_E + CBRT_D / S));

  { chopped to 20 bits and make it larger than cbrt(x) }
  SetLowWord(T, 0);
  SetHighWord(T, UInt32(HighWord(T)) + 1);

  { one step newton iteration to 53 bits with error less than 0.667 ulps }
  S := T * T; { t*t is exact }
  R := AX / S;
  W := T + T;
  R := (R - T) / (W + R); { r-s is exact }
  T := T + T * R;

  { restore the sign bit }
  SetHighWord(T, UInt32(HighWord(T)) or Sign);
  Result := T;
end;

{ ---- e_hypot.c ---- }

function FdlibmHypot(AX, AY: Double): Double;
var
  A, B, T1, T2, Y1, Y2, W: Double;
  J, K, Ha, Hb: Int32;
begin
  Ha := HighWord(AX) and $7FFFFFFF; { high word of x }
  Hb := HighWord(AY) and $7FFFFFFF; { high word of y }
  if Hb > Ha then
  begin
    A := AY;
    B := AX;
    J := Ha;
    Ha := Hb;
    Hb := J;
  end
  else
  begin
    A := AX;
    B := AY;
  end;
  SetHighWord(A, UInt32(Ha)); { a <- |a| }
  SetHighWord(B, UInt32(Hb)); { b <- |b| }
  if (Ha - Hb) > $3C00000 then
    Exit(A + B); { x/y > 2**60 }
  K := 0;
  if Ha > $5F300000 then
  begin
    { a > 2**500 }
    if Ha >= $7FF00000 then
    begin
      { Inf or NaN }
      W := A + B; { for sNaN }
      if ((Ha and $FFFFF) or Int32(LowWord(A))) = 0 then
        W := A;
      if ((Hb xor $7FF00000) or Int32(LowWord(B))) = 0 then
        W := B;
      Exit(W);
    end;
    { scale a and b by 2**-600 }
    Ha := Ha - $25800000;
    Hb := Hb - $25800000;
    K := K + 600;
    SetHighWord(A, UInt32(Ha));
    SetHighWord(B, UInt32(Hb));
  end;
  if Hb < $20B00000 then
  begin
    { b < 2**-500 }
    if Hb <= $000FFFFF then
    begin
      { subnormal b or 0 }
      if (UInt32(Hb) or LowWord(B)) = 0 then
        Exit(A);
      T1 := 0;
      SetHighWord(T1, $7FD00000); { t1 = 2^1022 }
      B := B * T1;
      A := A * T1;
      K := K - 1022;
    end
    else
    begin
      { scale a and b by 2^600 }
      Ha := Ha + $25800000; { a *= 2^600 }
      Hb := Hb + $25800000; { b *= 2^600 }
      K := K - 600;
      SetHighWord(A, UInt32(Ha));
      SetHighWord(B, UInt32(Hb));
    end;
  end;
  { medium size a and b }
  W := A - B;
  if W > B then
  begin
    T1 := 0;
    SetHighWord(T1, UInt32(Ha));
    T2 := A - T1;
    W := Sqrt(T1 * T1 - (B * (-B) - T2 * (A + T1)));
  end
  else
  begin
    A := A + A;
    Y1 := 0;
    SetHighWord(Y1, UInt32(Hb));
    Y2 := B - Y1;
    T1 := 0;
    SetHighWord(T1, UInt32(Ha + $00100000));
    T2 := A - T1;
    W := Sqrt(T1 * Y1 - (W * (-W) - (T1 * Y2 + T2 * B)));
  end;
  if K <> 0 then
  begin
    T1 := 1.0;
    SetHighWord(T1, UInt32(HighWord(T1)) + UInt32(K shl 20));
    Result := T1 * W;
  end
  else
    Result := W;
end;

{ ---- s_log1p.c ---- }

const
  LP1: Double = 6.666666666666735130e-01; { 3FE55555 55555593 }
  LP2: Double = 3.999999999940941908e-01; { 3FD99999 9997FA04 }
  LP3: Double = 2.857142874366239149e-01; { 3FD24924 94229359 }
  LP4: Double = 2.222219843214978396e-01; { 3FCC71C5 1D8E78AF }
  LP5: Double = 1.818357216161805012e-01; { 3FC74664 96CB03DE }
  LP6: Double = 1.531383769920937332e-01; { 3FC39A09 D078C69F }
  LP7: Double = 1.479819860511658591e-01; { 3FC2F112 DF3E5244 }

function FdlibmLog1p(AX: Double): Double;
var
  Hfsq, F, C, S, Z, R, U: Double;
  K, Hx, Hu, Ahx: Int32;
begin
  F := 0.0;
  C := 0.0;
  Hu := 0;
  Hx := HighWord(AX);
  Ahx := Hx and $7FFFFFFF;

  K := 1;
  if Hx < $3FDA827A then
  begin
    { x < 0.41422 }
    if Ahx >= $3FF00000 then
    begin
      { x <= -1.0 }
      if AX = -1.0 then
        Exit(NegativeInfinity); { log1p(-1) = -inf }
      if IsNaNValue(AX) then
        Exit(QuietNaN(AX));
      Exit(DefaultNaN); { log1p(x<-1) = NaN }
    end;
    if Ahx < $3E200000 then
    begin
      { |x| < 2**-29 }
      if Ahx < $3C900000 then
        Exit(AX); { |x| < 2**-54 }
      Exit(AX - AX * AX * 0.5);
    end;
    if (Hx > 0) or (UInt32(Hx) <= UInt32($BFD2BEC3)) then
    begin
      { -0.2929 < x < 0.41422 }
      K := 0;
      F := AX;
      Hu := 1;
    end;
  end;
  if Hx >= $7FF00000 then
    Exit(AX + AX);
  if K <> 0 then
  begin
    if Hx < $43400000 then
    begin
      U := 1.0 + AX;
      Hu := HighWord(U); { high word of u }
      K := (Hu shr 20) - 1023;
      if K > 0 then
        C := 1.0 - (U - AX) { correction term }
      else
        C := AX - (U - 1.0);
      C := C / U;
    end
    else
    begin
      U := AX;
      Hu := HighWord(U); { high word of u }
      K := (Hu shr 20) - 1023;
      C := 0;
    end;
    Hu := Hu and $000FFFFF;
    if Hu < $6A09E then
      SetHighWord(U, UInt32(Hu or $3FF00000)) { normalize u }
    else
    begin
      K := K + 1;
      SetHighWord(U, UInt32(Hu or $3FE00000)); { normalize u/2 }
      Hu := ($00100000 - Hu) shr 2;
    end;
    F := U - 1.0;
  end;
  Hfsq := 0.5 * F * F;
  if Hu = 0 then
  begin
    { |f| < 2**-20 }
    if F = 0.0 then
    begin
      if K = 0 then
        Exit(0.0);
      C := C + K * LN2_LO;
      Exit(K * LN2_HI + C);
    end;
    R := Hfsq * (1.0 - TWO_THIRDS * F);
    if K = 0 then
      Exit(F - R);
    Exit(K * LN2_HI - ((R - (K * LN2_LO + C)) - F));
  end;
  S := F / (2.0 + F);
  Z := S * S;
  R := Z * (LP1 + Z * (LP2 + Z * (LP3 + Z * (LP4 + Z * (LP5 + Z * (LP6 + Z *
    LP7))))));
  if K = 0 then
    Exit(F - (Hfsq - S * (Hfsq + R)));
  Result := K * LN2_HI - ((Hfsq - (S * (Hfsq + R) + (K * LN2_LO + C))) - F);
end;

{ ---- s_expm1.c ---- }

const
  EXPM1_Q1: Double = -3.33333333333331316428e-02; { BFA11111 111110F4 }
  EXPM1_Q2: Double = 1.58730158725481460165e-03; { 3F5A01A0 19FE5585 }
  EXPM1_Q3: Double = -7.93650757867487942473e-05; { BF14CE19 9EAADBB7 }
  EXPM1_Q4: Double = 4.00821782732936239552e-06; { 3ED0CFCA 86E65239 }
  EXPM1_Q5: Double = -2.01099218183624371326e-07; { BE8AFDB7 6E09C32D }

function FdlibmExpm1(AX: Double): Double;
var
  Y, Hi, Lo, C, T, E, Hxs, Hfx, R1: Double;
  K: Int32;
  Hx, Xsb: UInt32;
begin
  C := 0.0;
  Hx := UInt32(HighWord(AX));
  Xsb := Hx and $80000000; { sign bit of x }
  Hx := Hx and $7FFFFFFF; { high word of |x| }

  { filter out huge and non-finite argument }
  if Hx >= $4043687A then
  begin
    { if |x| >= 56*ln2 }
    if Hx >= $40862E42 then
    begin
      { if |x| >= 709.78... }
      if Hx >= $7FF00000 then
      begin
        if ((Hx and $FFFFF) or LowWord(AX)) <> 0 then
          Exit(QuietNaN(AX)); { NaN }
        if Xsb = 0 then
          Exit(AX); { expm1(+-inf) = (inf, -1) }
        Exit(-1.0);
      end;
      if AX > O_THRESHOLD then
        Exit(Infinity); { overflow }
    end;
    if Xsb <> 0 then
      { x < -56*ln2, return -1.0 with inexact }
      Exit(TINY - ONE);
  end;

  { argument reduction }
  if Hx > $3FD62E42 then
  begin
    { if |x| > 0.5 ln2 }
    if Hx < $3FF0A2B2 then
    begin
      { and |x| < 1.5 ln2 }
      if Xsb = 0 then
      begin
        Hi := AX - LN2_HI;
        Lo := LN2_LO;
        K := 1;
      end
      else
      begin
        Hi := AX + LN2_HI;
        Lo := -LN2_LO;
        K := -1;
      end;
    end
    else
    begin
      if Xsb = 0 then
        K := Trunc(INVLN2 * AX + 0.5)
      else
        K := Trunc(INVLN2 * AX - 0.5);
      T := K;
      Hi := AX - T * LN2_HI; { t*ln2_hi is exact here }
      Lo := T * LN2_LO;
    end;
    AX := Hi - Lo;
    C := (Hi - AX) - Lo;
  end
  else if Hx < $3C900000 then
    { when |x| < 2**-54, return x }
    Exit(AX)
  else
    K := 0;

  { x is now in primary range }
  Hfx := 0.5 * AX;
  Hxs := AX * Hfx;
  R1 := ONE + Hxs * (EXPM1_Q1 + Hxs * (EXPM1_Q2 + Hxs * (EXPM1_Q3 + Hxs *
    (EXPM1_Q4 + Hxs * EXPM1_Q5))));
  T := 3.0 - R1 * Hfx;
  E := Hxs * ((R1 - T) / (6.0 - AX * T));
  if K = 0 then
    Exit(AX - (AX * E - Hxs)); { c is 0 }
  E := (AX * (E - C) - C);
  E := E - Hxs;
  if K = -1 then
    Exit(0.5 * (AX - E) - 0.5);
  if K = 1 then
  begin
    if AX < -0.25 then
      Exit(-2.0 * (E - (AX + 0.5)));
    Exit(ONE + 2.0 * (AX - E));
  end;
  if (K <= -2) or (K > 56) then
  begin
    { suffice to return exp(x)-1 }
    Y := ONE - (E - AX);
    SetHighWord(Y, UInt32(HighWord(Y)) + UInt32(K shl 20)); { add k to y's exponent }
    Exit(Y - ONE);
  end;
  T := ONE;
  if K < 20 then
  begin
    SetHighWord(T, UInt32($3FF00000 - ($200000 shr K))); { t = 1-2^-k }
    Y := T - (E - AX);
    SetHighWord(Y, UInt32(HighWord(Y)) + UInt32(K shl 20)); { add k to y's exponent }
  end
  else
  begin
    SetHighWord(T, UInt32(($3FF - K) shl 20)); { 2^-k }
    Y := AX - (E + T);
    Y := Y + ONE;
    SetHighWord(Y, UInt32(HighWord(Y)) + UInt32(K shl 20)); { add k to y's exponent }
  end;
  Result := Y;
end;

{ ---- e_cosh.c, e_sinh.c, s_tanh.c ---- }

const
  SHUGE: Double = 1.0e307;
  { the double nearest 2043*ln2, 0.13 ulp above it }
  EXP_REDUCTION: Double = 1416.0996898839683; { 0x40962066, 0x151ADD8B }

{ exp(|x|)/2 for |x| in [log(maxdouble), overflowthreshold], where fdlibm
  computes exp(|x|/2)*exp(|x|/2)/2 and so rounds three times, up to 2.4 ulp
  off. |x| - c is exact (c/2 <= |x| <= 2c), and exp(|x|)/2 is
  exp(|x| - c) * 2^2042 to within c's 0.13 ulp; the two scalings by 2^1021
  are exact. This step is not fdlibm's. }
function LargeHalfExp(AAbsX: Double): Double;
var
  Scale: Double;
begin
  Scale := FromWords($7FC00000, 0); { 2^1021 }
  Result := (FdlibmExp(AAbsX - EXP_REDUCTION) * Scale) * Scale;
end;

function FdlibmCosh(AX: Double): Double;
var
  T, W: Double;
  Ix: Int32;
  Lx: UInt32;
begin
  Ix := HighWord(AX) and $7FFFFFFF;
  { x is INF or NaN }
  if Ix >= $7FF00000 then
  begin
    if IsNaNValue(AX) then
      Exit(QuietNaN(AX));
    Exit(Infinity);
  end;
  { |x| in [0,0.5*ln2], return 1+expm1(|x|)^2/(2*exp(|x|)) }
  if Ix < $3FD62E43 then
  begin
    T := FdlibmExpm1(FAbs(AX));
    W := ONE + T;
    if Ix < $3C800000 then
      Exit(W); { cosh(tiny) = 1 }
    Exit(ONE + (T * T) / (W + W));
  end;
  { |x| in [0.5*ln2,22], return (exp(|x|)+1/exp(|x|)/2 }
  if Ix < $40360000 then
  begin
    T := FdlibmExp(FAbs(AX));
    Exit(HALF * T + HALF / T);
  end;
  { |x| in [22, log(maxdouble)] return half*exp(|x|) }
  if Ix < $40862E42 then
    Exit(HALF * FdlibmExp(FAbs(AX)));
  { |x| in [log(maxdouble), overflowthresold] }
  Lx := LowWord(AX);
  if (Ix < $408633CE) or ((Ix = $408633CE) and (Lx <= $8FB9F87D)) then
    Exit(LargeHalfExp(FAbs(AX)));
  { |x| > overflowthresold, cosh(x) overflow }
  Result := Infinity;
end;

function FdlibmSinh(AX: Double): Double;
var
  T, H: Double;
  Ix, Jx: Int32;
  Lx: UInt32;
begin
  Jx := HighWord(AX);
  Ix := Jx and $7FFFFFFF;
  { x is INF or NaN }
  if Ix >= $7FF00000 then
  begin
    if IsNaNValue(AX) then
      Exit(QuietNaN(AX));
    Exit(AX);
  end;
  H := 0.5;
  if Jx < 0 then
    H := -H;
  { |x| in [0,22], return sign(x)*0.5*(E+E/(E+1))) }
  if Ix < $40360000 then
  begin
    { |x| < 22 }
    if Ix < $3E300000 then
      Exit(AX); { |x| < 2**-28: sinh(tiny) = tiny with inexact }
    T := FdlibmExpm1(FAbs(AX));
    if Ix < $3FF00000 then
      Exit(H * (2.0 * T - T * T / (T + ONE)));
    Exit(H * (T + T / (T + ONE)));
  end;
  { |x| in [22, log(maxdouble)] return 0.5*exp(|x|) }
  if Ix < $40862E42 then
    Exit(H * FdlibmExp(FAbs(AX)));
  { |x| in [log(maxdouble), overflowthresold] }
  Lx := LowWord(AX);
  if (Ix < $408633CE) or ((Ix = $408633CE) and (Lx <= $8FB9F87D)) then
    Exit(CopySign(LargeHalfExp(FAbs(AX)), AX));
  { |x| > overflowthresold, sinh(x) overflow }
  Result := CopySign(Infinity, AX);
end;

function FdlibmTanh(AX: Double): Double;
var
  T, Z: Double;
  Jx, Ix: Int32;
begin
  Jx := HighWord(AX);
  Ix := Jx and $7FFFFFFF;
  { x is INF or NaN }
  if Ix >= $7FF00000 then
  begin
    if IsNaNValue(AX) then
      Exit(QuietNaN(AX)); { tanh(NaN) = NaN }
    if Jx >= 0 then
      Exit(ONE); { tanh(+-inf) = +-1 }
    Exit(-ONE);
  end;
  { |x| < 22 }
  if Ix < $40360000 then
  begin
    if Ix < $3C800000 then
      Exit(AX * (ONE + AX)); { |x| < 2**-55: tanh(small) = small }
    if Ix >= $3FF00000 then
    begin
      { |x| >= 1 }
      T := FdlibmExpm1(TWO * FAbs(AX));
      Z := ONE - TWO / (T + TWO);
    end
    else
    begin
      T := FdlibmExpm1(-TWO * FAbs(AX));
      Z := -T / (T + TWO);
    end;
  end
  else
    { |x| > 22, return +-1 }
    Z := ONE - TINY; { raised inexact flag }
  if Jx >= 0 then
    Result := Z
  else
    Result := -Z;
end;

{ ---- e_acosh.c, s_asinh.c, e_atanh.c ---- }

const
  LN2: Double = 6.93147180559945286227e-01; { 0x3FE62E42, 0xFEFA39EF }

function FdlibmAcosh(AX: Double): Double;
var
  T: Double;
  Hx: Int32;
begin
  Hx := HighWord(AX);
  if Hx < $3FF00000 then
  begin
    { x < 1 }
    if IsNaNValue(AX) then
      Exit(QuietNaN(AX));
    Exit(DefaultNaN);
  end
  else if Hx >= $41B00000 then
  begin
    { x > 2**28 }
    if Hx >= $7FF00000 then
      Exit(AX + AX); { x is inf or NaN }
    Exit(FdlibmLog(AX) + LN2); { acosh(huge) = log(2x) }
  end
  else if ((Hx - $3FF00000) or Int32(LowWord(AX))) = 0 then
    Exit(0.0) { acosh(1) = 0 }
  else if Hx > $40000000 then
  begin
    { 2**28 > x > 2 }
    T := AX * AX;
    Exit(FdlibmLog(2.0 * AX - ONE / (AX + Sqrt(T - ONE))));
  end;
  { 1 < x < 2 }
  T := AX - ONE;
  Result := FdlibmLog1p(T + Sqrt(2.0 * T + T * T));
end;

function FdlibmAsinh(AX: Double): Double;
var
  T, W: Double;
  Hx, Ix: Int32;
begin
  Hx := HighWord(AX);
  Ix := Hx and $7FFFFFFF;
  if Ix >= $7FF00000 then
    Exit(AX + AX); { x is inf or NaN }
  if Ix < $3E300000 then
    Exit(AX); { |x| < 2**-28: x inexact except 0 }
  if Ix > $41B00000 then
    { |x| > 2**28 }
    W := FdlibmLog(FAbs(AX)) + LN2
  else if Ix > $40000000 then
  begin
    { 2**28 > |x| > 2.0 }
    T := FAbs(AX);
    W := FdlibmLog(2.0 * T + ONE / (Sqrt(AX * AX + ONE) + T));
  end
  else
  begin
    { 2.0 > |x| > 2**-28 }
    T := AX * AX;
    W := FdlibmLog1p(FAbs(AX) + T / (ONE + Sqrt(ONE + T)));
  end;
  if Hx > 0 then
    Result := W
  else
    Result := -W;
end;

function FdlibmAtanh(AX: Double): Double;
var
  T: Double;
  Hx, Ix: Int32;
  Lx: UInt32;
begin
  Hx := HighWord(AX);
  Lx := LowWord(AX);
  Ix := Hx and $7FFFFFFF;
  if (Ix > $3FF00000) or ((Ix = $3FF00000) and (Lx <> 0)) then
  begin
    { |x| > 1 }
    if IsNaNValue(AX) then
      Exit(QuietNaN(AX));
    Exit(DefaultNaN);
  end;
  if Ix = $3FF00000 then
    Exit(CopySign(Infinity, AX));
  if Ix < $3E300000 then
    Exit(AX); { x < 2**-28 }
  SetHighWord(AX, UInt32(Ix)); { x <- |x| }
  if Ix < $3FE00000 then
  begin
    { x < 0.5 }
    T := AX + AX;
    T := 0.5 * FdlibmLog1p(T + T * AX / (ONE - AX));
  end
  else
    T := 0.5 * FdlibmLog1p((AX + AX) / (ONE - AX));
  if Hx >= 0 then
    Result := T
  else
    Result := -T;
end;

{ ---- e_fmod.c ---- }

function FdlibmFmod(AX, AY: Double): Double;
var
  N, Hx, Hy, Hz, Ix, Iy, I: Int32;
  Sx, Lx, Ly, Lz: UInt32;
begin
  Hx := HighWord(AX);
  Lx := LowWord(AX);
  Hy := HighWord(AY);
  Ly := LowWord(AY);
  Sx := UInt32(Hx) and $80000000; { sign of x }
  Hx := Hx and $7FFFFFFF; { |x| }
  Hy := Hy and $7FFFFFFF; { |y| }

  { purge off exception values }
  if IsNaNValue(AX) then
    Exit(QuietNaN(AX));
  if IsNaNValue(AY) then
    Exit(QuietNaN(AY));
  if ((UInt32(Hy) or Ly) = 0) or (Hx >= $7FF00000) then
    Exit(DefaultNaN); { y = 0, or x not finite }
  if Hx <= Hy then
  begin
    if (Hx < Hy) or (Lx < Ly) then
      Exit(AX); { |x| < |y| return x }
    if Lx = Ly then
      Exit(FromWords(Sx, 0)); { |x| = |y| return x*0 }
  end;

  { determine ix = ilogb(x) }
  if Hx < $00100000 then
  begin
    { subnormal x }
    if Hx = 0 then
    begin
      Ix := -1043;
      I := Int32(Lx);
      while I > 0 do
      begin
        Dec(Ix);
        I := Int32(UInt32(I) shl 1);
      end;
    end
    else
    begin
      Ix := -1022;
      I := Int32(UInt32(Hx) shl 11);
      while I > 0 do
      begin
        Dec(Ix);
        I := Int32(UInt32(I) shl 1);
      end;
    end;
  end
  else
    Ix := (Hx shr 20) - 1023;

  { determine iy = ilogb(y) }
  if Hy < $00100000 then
  begin
    { subnormal y }
    if Hy = 0 then
    begin
      Iy := -1043;
      I := Int32(Ly);
      while I > 0 do
      begin
        Dec(Iy);
        I := Int32(UInt32(I) shl 1);
      end;
    end
    else
    begin
      Iy := -1022;
      I := Int32(UInt32(Hy) shl 11);
      while I > 0 do
      begin
        Dec(Iy);
        I := Int32(UInt32(I) shl 1);
      end;
    end;
  end
  else
    Iy := (Hy shr 20) - 1023;

  { set up (hx,lx), (hy,ly) and align y to x }
  if Ix >= -1022 then
    Hx := $00100000 or ($000FFFFF and Hx)
  else
  begin
    { subnormal x, shift x to normal }
    N := -1022 - Ix;
    if N <= 31 then
    begin
      Hx := Int32((UInt32(Hx) shl N) or (Lx shr (32 - N)));
      Lx := Lx shl N;
    end
    else
    begin
      Hx := Int32(Lx shl (N - 32));
      Lx := 0;
    end;
  end;
  if Iy >= -1022 then
    Hy := $00100000 or ($000FFFFF and Hy)
  else
  begin
    { subnormal y, shift y to normal }
    N := -1022 - Iy;
    if N <= 31 then
    begin
      Hy := Int32((UInt32(Hy) shl N) or (Ly shr (32 - N)));
      Ly := Ly shl N;
    end
    else
    begin
      Hy := Int32(Ly shl (N - 32));
      Ly := 0;
    end;
  end;

  { fix point fmod }
  N := Ix - Iy;
  while N > 0 do
  begin
    Dec(N);
    Hz := Hx - Hy;
    Lz := UInt32(Lx - Ly);
    if Lx < Ly then
      Hz := Hz - 1;
    if Hz < 0 then
    begin
      Hx := Hx + Hx + Int32(Lx shr 31);
      Lx := UInt32(Lx + Lx);
    end
    else
    begin
      if (UInt32(Hz) or Lz) = 0 then
        Exit(FromWords(Sx, 0)); { return sign(x)*0 }
      Hx := Hz + Hz + Int32(Lz shr 31);
      Lx := UInt32(Lz + Lz);
    end;
  end;
  Hz := Hx - Hy;
  Lz := UInt32(Lx - Ly);
  if Lx < Ly then
    Hz := Hz - 1;
  if Hz >= 0 then
  begin
    Hx := Hz;
    Lx := Lz;
  end;

  { convert back to floating value and restore the sign }
  if (UInt32(Hx) or Lx) = 0 then
    Exit(FromWords(Sx, 0)); { return sign(x)*0 }
  while Hx < $00100000 do
  begin
    { normalize x }
    Hx := Hx + Hx + Int32(Lx shr 31);
    Lx := UInt32(Lx + Lx);
    Dec(Iy);
  end;
  if Iy >= -1022 then
  begin
    { normalize output }
    Hx := (Hx - $00100000) or ((Iy + 1023) shl 20);
    Result := FromWords(UInt32(Hx) or Sx, Lx);
  end
  else
  begin
    { subnormal output }
    N := -1022 - Iy;
    if N <= 20 then
    begin
      Lx := (Lx shr N) or UInt32(UInt32(Hx) shl (32 - N));
      Hx := Hx shr N;
    end
    else if N <= 31 then
    begin
      Lx := UInt32(UInt32(Hx) shl (32 - N)) or (Lx shr N);
      Hx := Int32(Sx);
    end
    else
    begin
      Lx := UInt32(Hx) shr (N - 32);
      Hx := Int32(Sx);
    end;
    Result := FromWords(UInt32(Hx) or Sx, Lx); { exact output }
  end;
end;

end.
