unit Goccia.NativeArguments;
{ How a native reads its arguments: Args[1..Argc], with `this` in Args[0] and I the argument's number, from 1.

  Arg, NumArg, IntArg and StrArg read what a script passed. They convert it as ECMA-262 does, so they can run the
  script's own valueOf or toString, collect, and throw: False with the exception pending, which the native passes on.
  A cell read before one of them is read again after it.

  ArgNum, ArgInt, ArgStr and ArgFlag read what a prelude passed to a native no script reaches. They convert nothing,
  run no script, make no cell and never fail: an argument of another type, or one left out, is 0, '' or False.

  A native whose argument needs another rule (a RangeError for a fraction, a clamp) reads it with Arg and applies the
  rule itself. The two that read an array of strings a prelude made stay in Goccia.Intl and Goccia.Sandbox: each gives
  the array type its own library declares, and the sandbox's tests a failing allocation. }
{$mode delphiunicode}{$H+}
{$I Goccia.Checks.inc}
{$MINFPCONSTPREC 64}
{$POINTERMATH ON}
{$INLINE ON}
{$Q-}{$R-}

interface

uses
  Goccia.Core;

{ the argument as it is, undefined when it was left out }
function Arg(Args: PValue; Argc, I: Integer): TValue; inline;
{ 7.1.4 ToNumber; NaN when it was left out }
function NumArg(Args: PValue; Argc, I: Integer; var D: Double): Boolean; inline;
{ ToNumber without its fraction: Default for undefined or when it was left out, NaNVal for NaN (IntArg's is 0). Past
  9e15 either way it is High(Int32) or Low(Int32), which is past every length the engine has }
function IntArgWithNaN(Args: PValue; Argc, I: Integer; Default, NaNVal: Int64; var R: Int64): Boolean;
function IntArg(Args: PValue; Argc, I: Integer; Default: Int64; var R: Int64): Boolean; inline;
{ 7.1.17 ToString; 'undefined' when it was left out. The heap string takes the argument's place in Args, which roots
  it: S is right until the next collection, StrOf(Args[I]) after it. One left out has no place there; its S is an atom,
  which stays }
function StrArg(Args: PValue; Argc, I: Integer; var S: PStr): Boolean; overload; inline;
{ the same as a native string, which no collection moves }
function StrArg(Args: PValue; Argc, I: Integer; var S: UnicodeString): Boolean; overload;

function ArgNum(Args: PValue; Argc, I: Integer): Double;
{ ArgNum without its fraction }
function ArgInt(Args: PValue; Argc, I: Integer): Int64;
function ArgStr(Args: PValue; Argc, I: Integer): UnicodeString;
{ whether the argument is the value true: 1 and 'yes' are not }
function ArgFlag(Args: PValue; Argc, I: Integer): Boolean;

implementation

uses
  Math, Goccia.VM;

function Arg(Args: PValue; Argc, I: Integer): TValue; inline;
begin
  if I <= Argc then Result := Args[I] else Result := VUndefined;
end;

function NumArg(Args: PValue; Argc, I: Integer; var D: Double): Boolean; inline;
var V: TValue;
begin
  V := Arg(Args, Argc, I);
  if IsInt(V) then begin D := IntOf(V); Exit(True); end;
  if IsDouble(V) then begin D := DoubleOf(V); Exit(True); end;
  Result := ToNumberV(V, D);
end;

function IntArgWithNaN(Args: PValue; Argc, I: Integer; Default, NaNVal: Int64; var R: Int64): Boolean;
var D: Double;
begin
  if (I > Argc) or (Args[I] = VUndefined) then begin R := Default; Exit(True); end;
  if not NumArg(Args, Argc, I, D) then Exit(False);
  if IsNaN(D) then R := NaNVal
  else if D > 9e15 then R := High(Int32)
  else if D < -9e15 then R := Low(Int32)
  else R := Trunc(D);
  Result := True;
end;

function IntArg(Args: PValue; Argc, I: Integer; Default: Int64; var R: Int64): Boolean; inline;
begin
  Result := IntArgWithNaN(Args, Argc, I, Default, 0, R);
end;

function StrArg(Args: PValue; Argc, I: Integer; var S: PStr): Boolean; inline;
var V: TValue;
begin
  if I <= Argc then
  begin
    if IsString(Args[I]) then begin S := StrOf(Args[I]); Exit(True); end;
    if not ToStringV(Args[I], V) then Exit(False);
    Args[I] := V;
    S := StrOf(V);
    Exit(True);
  end;
  S := AtomOf('undefined');
  Result := True;
end;

function StrArg(Args: PValue; Argc, I: Integer; var S: UnicodeString): Boolean;
var V: TValue;
begin
  if not ToStringV(Arg(Args, Argc, I), V) then Exit(False);
  S := StrToUnicode(StrOf(V));
  Result := True;
end;

function ArgNum(Args: PValue; Argc, I: Integer): Double;
begin
  if (I <= Argc) and IsNumber(Args[I]) then Result := NumOf(Args[I]) else Result := 0;
end;

function ArgInt(Args: PValue; Argc, I: Integer): Int64;
begin
  if (I <= Argc) and IsNumber(Args[I]) then Result := Trunc(NumOf(Args[I])) else Result := 0;
end;

function ArgStr(Args: PValue; Argc, I: Integer): UnicodeString;
begin
  if (I <= Argc) and IsString(Args[I]) then Result := StrToUnicode(StrOf(Args[I])) else Result := '';
end;

function ArgFlag(Args: PValue; Argc, I: Integer): Boolean;
begin
  Result := (I <= Argc) and (Args[I] = VTrue);
end;

end.
