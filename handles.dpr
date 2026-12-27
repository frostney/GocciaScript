library handles;
{$mode delphiunicode}{$H+}
uses {$IFDEF UNIX}cthreads,{$ENDIF} SysUtils;
{ A 16-byte handle by value, by pointer and returned, in every position the interface could put one. Each function
  folds what it received into one number, so a caller sees any argument that arrived wrong. }
type
  THandle = record Engine: Int64; Slot, Turn: UInt32; end;
  PHandle = ^THandle;
  TSmall = record Id: Int64; end;
  TByValue = function(Engine: UInt64; Data: Pointer; This, Argument: THandle; Count: PtrUInt; Res: PHandle): LongInt; cdecl;
  TReturns = function(Engine: UInt64; This: THandle; Extra: LongInt): THandle; cdecl;
  TByPointer = function(Engine: UInt64; Data: Pointer; This, Arguments: PHandle; Count: PtrUInt; Res: PHandle): LongInt; cdecl;

function Mix(H: UInt64; V: UInt64): UInt64; inline;
begin
  {$push}{$q-}{$r-}Result := (H xor V) * UInt64(1099511628211);{$pop}
end;
function MixH(H: UInt64; const V: THandle): UInt64; inline;
begin
  Result := Mix(Mix(Mix(H, UInt64(V.Engine)), V.Slot), V.Turn);
end;

function v1(V: THandle; R: PUInt64): LongInt; cdecl;
begin R^ := MixH(1, V); Result := -7; end;
function v2(E: UInt64; V: THandle; R: PUInt64): LongInt; cdecl;
begin R^ := MixH(Mix(2, E), V); Result := -7; end;
function v3(E: UInt64; V, W, X: THandle; Text: PAnsiChar; Len: PtrUInt; R: PUInt64): LongInt; cdecl;
begin R^ := Mix(Mix(MixH(MixH(MixH(Mix(3, E), V), W), X), Ord(Text[0])), Len); Result := -7; end;
function v4(E: UInt64; I: LongInt; V: THandle; D: Double; W: THandle; J: Int64; R: PUInt64): LongInt; cdecl;
begin R^ := Mix(MixH(Mix(MixH(Mix(Mix(4, E), UInt64(Int64(I))), V), PUInt64(@D)^), W), UInt64(J)); Result := -7; end;
function v5(E: UInt64; A, B, C, D: LongInt; V: THandle; F: LongInt; R: PUInt64): LongInt; cdecl;
begin R^ := Mix(MixH(Mix(Mix(Mix(Mix(Mix(5, E), UInt64(Int64(A))), UInt64(Int64(B))), UInt64(Int64(C))), UInt64(Int64(D))), V), UInt64(Int64(F))); Result := -7; end;
function r1(E: UInt64; Slot, Turn: UInt32): THandle; cdecl;
begin Result.Engine := Int64(E); Result.Slot := Slot; Result.Turn := Turn; end;
function s1(E: UInt64; S: TSmall; F: LongInt; R: PUInt64): LongInt; cdecl;
begin R^ := Mix(Mix(Mix(6, E), UInt64(S.Id)), UInt64(Int64(F))); Result := -7; end;
function p3(E: UInt64; V, W, X: PHandle; Text: PAnsiChar; Len: PtrUInt; R: PUInt64): LongInt; cdecl;
begin Result := v3(E, V^, W^, X^, Text, Len, R); end;
{ the library calls the host: 0 when each result came back as the host made it }
function c1(F: TByValue; Data: Pointer): LongInt; cdecl;
var T, A, R: THandle;
begin
  T.Engine := $1122334455667788; T.Slot := 7; T.Turn := $FFFFFFFE; A.Engine := -2; A.Slot := 9; A.Turn := 3;
  FillChar(R, SizeOf(R), 0);
  Result := F($A1A2A3A4A5A6A7A8, Data, T, A, 5, @R);
  if (R.Engine <> A.Engine) or (R.Slot <> T.Slot) or (R.Turn <> A.Turn) then Result := 1000;
end;
function c2(F: TReturns): LongInt; cdecl;
var T, R: THandle;
begin
  T.Engine := $1122334455667788; T.Slot := 7; T.Turn := $FFFFFFFE;
  R := F(3, T, -4);
  Result := 0;
  if (R.Engine <> T.Engine + 3) or (R.Slot <> UInt32(-4)) or (R.Turn <> T.Turn) then Result := 1001;
end;
function c3(F: TByPointer; Data: Pointer): LongInt; cdecl;
var T, R: THandle; A: array[0..2] of THandle; I: Integer;
begin
  T.Engine := $1122334455667788; T.Slot := 7; T.Turn := $FFFFFFFE;
  for I := 0 to 2 do begin A[I].Engine := -2; A[I].Slot := 9 + I; A[I].Turn := 3; end;
  FillChar(R, SizeOf(R), 0);
  Result := F($A1A2A3A4A5A6A7A8, Data, @T, @A, 3, @R);
  if (R.Engine <> A[2].Engine) or (R.Slot <> A[2].Slot) or (R.Turn <> T.Turn) then Result := 1002;
end;
exports
{$ifdef darwin}
  v1 name '_v1', v2 name '_v2', v3 name '_v3', v4 name '_v4', v5 name '_v5', r1 name '_r1', s1 name '_s1', p3 name '_p3',
  c1 name '_c1', c2 name '_c2', c3 name '_c3';
{$else}
  v1, v2, v3, v4, v5, r1, s1, p3, c1, c2, c3;
{$endif}
end.
