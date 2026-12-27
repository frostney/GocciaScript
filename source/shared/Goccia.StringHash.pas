unit Goccia.StringHash;

{ The hash of text that a script or a file can choose: identifiers, property keys, module names, data-file keys.
  Every table that holds such text finds it through this hash, and a table that kept a fixed hash would let a
  script or a file choose names that all fall into one run of slots, so that each addition walks all the names
  before it and loading n names takes time in n squared (#3661).

  The hash is FNV-1a over the UTF-16 code units (or bytes), started from a seed that each process chooses when it
  starts, with the high byte of each code unit above U+00FF first multiplied by a second, odd seed and folded into its
  low bits (StringHashUnit). FNV-1a's bit k depends only on bits 0 to k of what it takes in, so without the fold a
  code unit's high bits could never reach the low bits a table indexes by: names that differ only there, such as
  blocks of "AB" and of U+8041 U+8042, would share their low 16 bits under any seed. With it, no text can choose where
  it lands. The hash is not finished by a mixer: names that differ only in their last character, such as key0, key1
  and so on, stay near each other in a table, as they did under an unseeded FNV-1a, which keeps a large table's
  lookups in order in the cache. It is not a cryptographic hash: it does not keep the seeds from a process that can
  watch the hashes, and no table shows them.

  Nothing may store a hash beyond the process: the seed differs in the next one. A table iterates in its own order
  (insertion order for the ordered maps), never in hash order, so that output stays the same from run to run. }

{$I Goccia.inc}
{$POINTERMATH ON}

interface

uses
  Generics.Defaults;

const
  { FNV-1a's step, which every hash loop writes out: H := (H xor StringHashUnit(unit)) * STRING_HASH_PRIME, or
    H := (H xor byte) * STRING_HASH_PRIME }
  STRING_HASH_PRIME = 16777619;

var
  { the second seed, an odd number chosen once when the process starts and only read after that }
  StringHashHighSeed: Cardinal;

{ the state to start a hash from: FNV-1a's offset basis with the process's seed }
function StringHashStart: Cardinal; {$IFDEF FPC}inline;{$ENDIF}
{ what FNV-1a's step takes in for a UTF-16 code unit: the unit itself below U+0100 }
function StringHashUnit(AUnit: Cardinal): Cardinal; {$IFDEF FPC}inline;{$ENDIF}

function HashUTF16Units(P: PWideChar; ALength: Integer): Cardinal;
function HashBytes(P: PByte; ALength: Integer): Cardinal;
function HashUnicodeString(const AText: UnicodeString): Cardinal; {$IFDEF FPC}inline;{$ENDIF}
function HashRawByteString(const AText: RawByteString): Cardinal; {$IFDEF FPC}inline;{$ENDIF}

type
  { for a TDictionary keyed by text a script or a file supplies; such a dictionary is searched, never walked, since
    its order follows the hash }
  TSeededUnicodeStringComparer = class(TEqualityComparer<UnicodeString>)
  public
    function Equals({$IFDEF GOCCIA_FPC_CONSTREF_COMPARERS}constref{$ELSE}const{$ENDIF} ALeft,
      ARight: UnicodeString): Boolean; overload; override;
    function GetHashCode({$IFDEF GOCCIA_FPC_CONSTREF_COMPARERS}constref{$ELSE}const{$ENDIF}
      AValue: UnicodeString): UInt32; overload; override;
  end;

  { compares the strings as bytes }
  TSeededRawByteStringComparer = class(TEqualityComparer<RawByteString>)
  public
    function Equals({$IFDEF GOCCIA_FPC_CONSTREF_COMPARERS}constref{$ELSE}const{$ENDIF} ALeft,
      ARight: RawByteString): Boolean; overload; override;
    function GetHashCode({$IFDEF GOCCIA_FPC_CONSTREF_COMPARERS}constref{$ELSE}const{$ENDIF}
      AValue: RawByteString): UInt32; overload; override;
  end;

implementation

uses
  SysUtils,

  Goccia.TimingUtils;

var
  StringHashSeed: Cardinal;

{$IFDEF FPC}
  {$PUSH}
{$ENDIF}
{$R-}{$Q-}
function StringHashStart: Cardinal;
begin
  Result := Cardinal(2166136261) xor StringHashSeed;
end;

function StringHashUnit(AUnit: Cardinal): Cardinal;
begin
  { a unit below U+0100 has no high byte to fold: most text a program holds is such units, and it costs one compare }
  if AUnit > $FF then
    Result := AUnit xor ((AUnit shr 8) * StringHashHighSeed)
  else
    Result := AUnit;
end;

function HashUTF16Units(P: PWideChar; ALength: Integer): Cardinal;
var
  H, U, Wide: Cardinal;
  Start, Stop: PWideChar;
begin
  { the units as they are, which is the hash while none is above U+00FF; Wide shows one that is }
  H := StringHashStart;
  Wide := 0;
  Start := P;
  Stop := P + ALength;
  while P < Stop do
  begin
    U := Ord(P^);
    Wide := Wide or U;
    { written in two steps, so that the step works in U's register and copies nothing }
    U := U xor H;
    H := U * STRING_HASH_PRIME;
    Inc(P);
  end;
  if Wide > $FF then
  begin
    H := StringHashStart;
    P := Start;
    while P < Stop do
    begin
      H := (H xor StringHashUnit(Ord(P^))) * STRING_HASH_PRIME;
      Inc(P);
    end;
  end;
  Result := H;
end;

function HashBytes(P: PByte; ALength: Integer): Cardinal;
var
  H: Cardinal;
  Stop: PByte;
begin
  H := StringHashStart;
  Stop := P + ALength;
  while P < Stop do
  begin
    H := (H xor P^) * STRING_HASH_PRIME;
    Inc(P);
  end;
  Result := H;
end;

function HashUnicodeString(const AText: UnicodeString): Cardinal;
begin
  Result := HashUTF16Units(PWideChar(AText), Length(AText));
end;

function HashRawByteString(const AText: RawByteString): Cardinal;
begin
  Result := HashBytes(PByte(PAnsiChar(AText)), Length(AText));
end;

function TSeededUnicodeStringComparer.Equals(
  {$IFDEF GOCCIA_FPC_CONSTREF_COMPARERS}constref{$ELSE}const{$ENDIF} ALeft, ARight: UnicodeString): Boolean;
begin
  Result := ALeft = ARight;
end;

function TSeededUnicodeStringComparer.GetHashCode(
  {$IFDEF GOCCIA_FPC_CONSTREF_COMPARERS}constref{$ELSE}const{$ENDIF} AValue: UnicodeString): UInt32;
begin
  Result := HashUnicodeString(AValue);
end;

function TSeededRawByteStringComparer.Equals(
  {$IFDEF GOCCIA_FPC_CONSTREF_COMPARERS}constref{$ELSE}const{$ENDIF} ALeft, ARight: RawByteString): Boolean;
begin
  Result := (Length(ALeft) = Length(ARight)) and
    ((Length(ALeft) = 0) or (CompareByte(PAnsiChar(ALeft)^, PAnsiChar(ARight)^, Length(ALeft)) = 0));
end;

function TSeededRawByteStringComparer.GetHashCode(
  {$IFDEF GOCCIA_FPC_CONSTREF_COMPARERS}constref{$ELSE}const{$ENDIF} AValue: RawByteString): UInt32;
begin
  Result := HashRawByteString(AValue);
end;

procedure ChooseStringHashSeed;
var
  T: Int64;
begin
  T := GetNanoseconds;
  StringHashSeed := Cardinal(T) xor Cardinal(QWord(T) shr 32) xor
    Cardinal(PtrUInt(@StringHashSeed) shr 4) xor Cardinal(GetProcessID) * Cardinal(2654435761);
  { a different mix of the same inputs, so that the two seeds share no bits that are easy to see; odd, so that two
    high bytes' products differ first at the bit their own difference does, which is below bit 8, and the bits above
    it are the seed's: no text can put a difference only above the bits a table indexes by }
  StringHashHighSeed := ((Cardinal(QWord(T) shr 13) * Cardinal($85EBCA6B)) xor
    (Cardinal(PtrUInt(@StringHashHighSeed) shr 3) * Cardinal($C2B2AE35)) xor Cardinal(GetProcessID)) or 1;
end;
{$IFDEF FPC}
  {$POP}
{$ELSE}
  {$IFNDEF PRODUCTION}{$R+}{$Q+}{$ENDIF}
{$ENDIF}

initialization
  ChooseStringHashSeed;

end.
