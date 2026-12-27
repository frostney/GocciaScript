unit Goccia.StringHash;

{ The hash of text that a script or a file can choose: identifiers, property keys, module names, data-file keys.
  Every table that holds such text finds it through this hash, and a table that kept a fixed hash would let a
  script or a file choose names that all fall into one run of slots, so that each addition walks all the names
  before it and loading n names takes time in n squared (#3661).

  The hash is FNV-1a over the UTF-16 code units (or bytes), started from a seed that each process chooses when it
  starts, then mixed by MurmurHash3's finalizer, so that the low bits a table indexes by depend on every bit of the
  state. A name a file holds therefore lands in a slot no one can know before the process runs. It is not a
  cryptographic hash: it does not keep the seed from a process that can watch the hashes, and no table shows them.

  Nothing may store a hash beyond the process: the seed differs in the next one. A table iterates in its own order
  (insertion order for the ordered maps), never in hash order, so that output stays the same from run to run. }

{$I Goccia.inc}
{$POINTERMATH ON}

interface

uses
  Generics.Defaults;

const
  STRING_HASH_PRIME = 16777619;

{ the state to start a hash from: FNV-1a's offset basis with the process's seed }
function StringHashStart: Cardinal; {$IFDEF FPC}inline;{$ENDIF}
{ H after one more code unit or byte }
function StringHashStep(H, AUnit: Cardinal): Cardinal; {$IFDEF FPC}inline;{$ENDIF}
{ the hash of a finished state: every bit of H reaches every bit of the result }
function StringHashFinish(H: Cardinal): Cardinal; {$IFDEF FPC}inline;{$ENDIF}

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

function StringHashStep(H, AUnit: Cardinal): Cardinal;
begin
  Result := (H xor AUnit) * STRING_HASH_PRIME;
end;

function StringHashFinish(H: Cardinal): Cardinal;
begin
  H := (H xor (H shr 16)) * Cardinal($85EBCA6B);
  H := (H xor (H shr 13)) * Cardinal($C2B2AE35);
  Result := H xor (H shr 16);
end;

function HashUTF16Units(P: PWideChar; ALength: Integer): Cardinal;
var
  H: Cardinal;
  Stop: PWideChar;
begin
  H := StringHashStart;
  Stop := P + ALength;
  while P < Stop do
  begin
    H := (H xor Ord(P^)) * STRING_HASH_PRIME;
    Inc(P);
  end;
  Result := StringHashFinish(H);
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
  Result := StringHashFinish(H);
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
end;
{$IFDEF FPC}
  {$POP}
{$ELSE}
  {$IFNDEF PRODUCTION}{$R+}{$Q+}{$ENDIF}
{$ENDIF}

initialization
  ChooseStringHashSeed;

end.
