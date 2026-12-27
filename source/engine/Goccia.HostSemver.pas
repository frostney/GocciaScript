unit Goccia.HostSemver;
{ goccia:semver's native half for the CLI host: one dispatcher, semver(op, ...), over lwpt's Semver package (a
  port of node-semver). Its answer is JSON text, which prelude/semver.js parses; a version or
  range the core refuses throws its TypeError or Error. Options travel as a bit set: 1 loose, 2 includePrerelease,
  4 rtl. }
{$mode delphiunicode}{$H+}
{$I Goccia.Checks.inc}

interface

uses
  Goccia.Core;

{ semver(op, ...): op names the core operation (see the case in the implementation) }
function Host_Semver(Args: PValue; Argc: Integer; var Res: TValue): Boolean;

implementation

uses
  SysUtils, Goccia.VM, Semver;

{ The package's strings are AnsiString, and it reads UTF-8. The bytes are written here, since an assignment would
  convert them to the system's code page, and a lone surrogate gets three bytes of its own, so that an error or a raw
  text gives it back as it came. }
function ToPackage(const S: UnicodeString): AnsiString;
var I, Count: Integer; C: Cardinal;

  procedure Put(AByte: Cardinal);
  begin
    Inc(Count);
    Result[Count] := AnsiChar(AByte);
  end;

begin
  SetLength(Result, 3 * Length(S));
  Count := 0;
  I := 1;
  while I <= Length(S) do
  begin
    C := Ord(S[I]);
    if (C >= $D800) and (C <= $DBFF) and (I < Length(S)) and (Ord(S[I + 1]) >= $DC00) and (Ord(S[I + 1]) <= $DFFF) then
    begin
      C := $10000 + (C - $D800) shl 10 + Cardinal(Ord(S[I + 1]) - $DC00);
      Inc(I);
    end;
    Inc(I);
    if C < $80 then
    begin
      Put(C);
      Continue;
    end;
    if C < $800 then Put($C0 or C shr 6)
    else
    begin
      if C < $10000 then Put($E0 or C shr 12)
      else
      begin
        Put($F0 or C shr 18);
        Put($80 or (C shr 12) and $3F);
      end;
      Put($80 or (C shr 6) and $3F);
    end;
    Put($80 or C and $3F);
  end;
  SetLength(Result, Count);
end;

{ the text of what ToPackage wrote }
function FromPackage(const S: AnsiString): string;
var I, Count, More: Integer; C: Cardinal;
begin
  SetLength(Result, Length(S));
  Count := 0;
  I := 1;
  while I <= Length(S) do
  begin
    C := Ord(S[I]);
    Inc(I);
    More := 0;
    if C >= $F0 then
    begin
      C := C and $07;
      More := 3;
    end
    else if C >= $E0 then
    begin
      C := C and $0F;
      More := 2;
    end
    else if C >= $C0 then
    begin
      C := C and $1F;
      More := 1;
    end;
    while (More > 0) and (I <= Length(S)) do
    begin
      C := C shl 6 or Cardinal(Ord(S[I]) and $3F);
      Inc(I);
      Dec(More);
    end;
    if C >= $10000 then
    begin
      Inc(Count);
      Result[Count] := Char($D800 + (C - $10000) shr 10);
      C := $DC00 + (C - $10000) and $3FF;
    end;
    Inc(Count);
    Result[Count] := Char(C);
  end;
  SetLength(Result, Count);
end;

function Arg(Args: PValue; Argc, I: Integer): AnsiString;
var S: TValue;
begin
  Result := '';
  if (I <= Argc) and IsString(Args[I]) then Result := ToPackage(StrToUnicode(StrOf(Args[I])))
  else if (I <= Argc) and ToStringV(Args[I], S) and IsString(S) then Result := ToPackage(StrToUnicode(StrOf(S)));
end;

function OptionsAt(Args: PValue; Argc, I: Integer): TSemverOptions;
var B: Integer;
begin
  Result := DefaultSemverOptions;
  if I > Argc then Exit;
  B := Round(PrimitiveToNumber(Args[I]));
  Result.Loose := (B and 1) <> 0;
  Result.IncludePrerelease := (B and 2) <> 0;
  Result.RTL := (B and 4) <> 0;
end;

function J(const AText: AnsiString): string;
var S: string; I: Integer; C: Char;
begin
  S := FromPackage(AText);
  Result := '"';
  for I := 1 to Length(S) do
  begin
    C := S[I];
    case C of
      '"': Result := Result + '\"';
      '\': Result := Result + '\\';
      #10: Result := Result + '\n';
      #13: Result := Result + '\r';
      #9: Result := Result + '\t';
    else
      if Ord(C) < 32 then Result := Result + '\u' + IntToHex(Ord(C), 4) else Result := Result + C;
    end;
  end;
  Result := Result + '"';
end;

function JBool(B: Boolean): string;
begin
  if B then Result := 'true' else Result := 'false';
end;

function OptionsJSON(const O: TSemverOptions): string;
begin
  Result := '{"loose":' + JBool(O.Loose) + ',"includePrerelease":' + JBool(O.IncludePrerelease) + ',"rtl":' +
    JBool(O.RTL) + '}';
end;

function IdentifiersJSON(const A: TSemverIdentifierArray): string;
var I: Integer;
begin
  Result := '[';
  for I := 0 to High(A) do
  begin
    if I > 0 then Result := Result + ',';
    if A[I].Kind = sikNumeric then Result := Result + IntToStr(A[I].NumericValue) else Result := Result + J(A[I].TextValue);
  end;
  Result := Result + ']';
end;

function StringsJSON(const A: array of AnsiString): string;
var I: Integer;
begin
  Result := '[';
  for I := 0 to High(A) do
  begin
    if I > 0 then Result := Result + ',';
    Result := Result + J(A[I]);
  end;
  Result := Result + ']';
end;

function SemverJSON(const V: TSemver): string;
begin
  Result := '{"options":' + OptionsJSON(V.Options) + ',"raw":' + J(V.Raw) + ',"version":' + J(V.Version) +
    ',"major":' + IntToStr(V.Major) + ',"minor":' + IntToStr(V.Minor) + ',"patch":' + IntToStr(V.Patch) +
    ',"prerelease":' + IdentifiersJSON(V.Prerelease) + ',"build":' + StringsJSON(V.Build) + '}';
end;

{ AOptions are the options the comparator was read with: the package keeps none for a comparator that takes any
  version }
function ComparatorJSON(const C: TSemverComparator; const AOptions: TSemverOptions): string;
var V: TSemver;
begin
  { node-semver reads a comparator's version with its loose option only }
  V := C.Semver;
  V.Options := DefaultSemverOptions;
  V.Options.Loose := AOptions.Loose;
  Result := '{"options":' + OptionsJSON(AOptions) + ',"operator":' + J(C.Operator) + ',"any":' +
    JBool(C.IsAny) + ',"semver":' + SemverJSON(V) + ',"value":' + J(C.Value) + '}';
end;

function RangeJSON(const R: TSemverRange): string;
var I, K: Integer;
begin
  Result := '{"options":' + OptionsJSON(R.Options) + ',"raw":' + J(R.Raw) + ',"range":' + J(RangeToString(R)) +
    ',"set":[';
  for I := 0 to High(R.SetOfComparators) do
  begin
    if I > 0 then Result := Result + ',';
    Result := Result + '[';
    for K := 0 to High(R.SetOfComparators[I]) do
    begin
      if K > 0 then Result := Result + ',';
      Result := Result + ComparatorJSON(R.SetOfComparators[I][K], R.Options);
    end;
    Result := Result + ']';
  end;
  Result := Result + ']}';
end;

{ the JSON array of strings at argument I, as the prelude's JSON.stringify writes a list of strings }
function ListAt(Args: PValue; Argc, I: Integer): TSemverStringArray;
var S, Item: string; P, Start, Count: Integer; C: Char;
begin
  Result := nil;
  S := '';
  if (I <= Argc) and IsString(Args[I]) then S := StrToUnicode(StrOf(Args[I]));
  Count := 0;
  P := 1;
  while P <= Length(S) do
  begin
    if S[P] <> '"' then
    begin
      Inc(P);
      Continue;
    end;
    Inc(P);
    Item := '';
    Start := P;
    while (P <= Length(S)) and (S[P] <> '"') do
    begin
      if S[P] <> '\' then
      begin
        Inc(P);
        Continue;
      end;
      Item := Item + Copy(S, Start, P - Start);
      Inc(P);
      C := S[P];
      case C of
        'n': C := #10;
        'r': C := #13;
        't': C := #9;
        'b': C := #8;
        'f': C := #12;
        'u':
          begin
            C := Char(StrToIntDef('$' + Copy(S, P + 1, 4), 0));
            Inc(P, 4);
          end;
      end;
      Item := Item + C;
      Inc(P);
      Start := P;
    end;
    Item := Item + Copy(S, Start, P - Start);
    Inc(P);
    if Count = Length(Result) then SetLength(Result, 2 * Count + 8);
    Result[Count] := ToPackage(Item);
    Inc(Count);
  end;
  SetLength(Result, Count);
end;

function LooseOptions: TSemverOptions;
begin
  Result := DefaultSemverOptions;
  Result.Loose := True;
end;

function NumbersText(const V: TSemver): AnsiString;
begin
  Result := IntToStr(V.Major) + '.' + IntToStr(V.Minor) + '.' + IntToStr(V.Patch);
end;

{ what follows the numbers of a version's text: its prerelease with the "-", or nothing }
function PrereleaseText(const V: TSemver): AnsiString;
begin
  Result := Copy(V.Version, Length(NumbersText(V)) + 1, MaxInt);
end;

function BuildText(const V: TSemver): AnsiString;
var I: Integer;
begin
  Result := '';
  for I := 0 to High(V.Build) do
    if I = 0 then Result := '+' + V.Build[I] else Result := Result + '.' + V.Build[I];
end;

const
  { AnsiString by name: a plain constant is a UnicodeString here, and joining it to a package text would convert that
    text through the system's code page }
  INVALID_VERSION: AnsiString = 'Invalid Version: ';
  INVALID_RANGE: AnsiString = 'Invalid SemVer Range: ';
  INVALID_COMPARATOR: AnsiString = 'Invalid comparator: ';
  INVALID_IDENTIFIER: AnsiString = 'invalid identifier: ';
  INVALID_RELEASE: AnsiString = 'invalid increment argument: ';
  COMPONENTS: array[0..2] of AnsiString = ('major', 'minor', 'patch');

{ The first of a version's three numbers that is ALimit or more, as an index into COMPONENTS, or -1. ASmall is the
  text with 1 for each such number, so that parsing it tells whether the size was all that was wrong. }
function FirstBigNumber(const AText: AnsiString; ALimit: Int64; out ASmall: AnsiString): Integer;
var I, P, Start: Integer; Value: Int64;
begin
  Result := -1;
  ASmall := AText;
  P := 1;
  while (P <= Length(ASmall)) and not (ASmall[P] in ['0'..'9']) do Inc(P);
  for I := 0 to High(COMPONENTS) do
  begin
    Start := P;
    while (P <= Length(ASmall)) and (ASmall[P] in ['0'..'9']) do Inc(P);
    if P = Start then Exit;
    if not TryStrToInt64(Copy(ASmall, Start, P - Start), Value) or (Value >= ALimit) then
    begin
      if Result < 0 then Result := I;
      ASmall := Copy(ASmall, 1, Start - 1) + '1' + Copy(ASmall, P, MaxInt);
      P := Start + 1;
    end;
    if (P > Length(ASmall)) or (ASmall[P] <> '.') then Exit;
    Inc(P);
  end;
end;

{ 'Invalid major version' and the like when the size of a number is all that is wrong with the version, or nothing }
function BigNumberReason(const AVersion: AnsiString; const AOptions: TSemverOptions): AnsiString;
var Big: Integer; Small: AnsiString; V: TSemver;
begin
  Result := '';
  Big := FirstBigNumber(AVersion, MAX_SAFE_INTEGER + 1, Small);
  if (Big >= 0) and ParseSemver(Small, AOptions, V) then Result := 'Invalid ' + COMPONENTS[Big] + ' version';
end;

{ node-semver's reason to refuse a version }
function VersionReason(const AVersion: AnsiString; const AOptions: TSemverOptions): AnsiString;
begin
  if Length(FromPackage(AVersion)) > MAX_SEMVER_LENGTH then
    Exit('version is longer than ' + IntToStr(MAX_SEMVER_LENGTH) + ' characters');
  Result := BigNumberReason(AVersion, AOptions);
  if Result = '' then Result := INVALID_VERSION + AVersion;
end;

{ a range's comparator without build metadata, which node-semver takes out before it reads one }
function WithoutBuild(const AText: AnsiString): AnsiString;
var P, Finish: Integer;
begin
  Result := AText;
  P := Pos('+', Result);
  Finish := P + 1;
  while (P > 0) and (Finish <= Length(Result)) and (Result[Finish] in ['0'..'9', 'A'..'Z', 'a'..'z', '-', '.']) do
    Inc(Finish);
  if Finish > P + 1 then Delete(Result, P, Finish - P);
end;

{ node-semver's reason to refuse a range: the first of its comparators that cannot be read, or the whole range when
  loose parsing left nothing of it }
function RangeReason(const ARange: AnsiString; const AOptions: TSemverOptions): AnsiString;
var Range, Probe: TSemverRange; Rest, Token, Small: AnsiString; P, Start, Big: Integer;

  { the text from Start to the next space, which it goes past; Rest ends with one }
  function NextToken: AnsiString;
  var Finish: Integer;
  begin
    Finish := Start;
    while Rest[Finish] <> ' ' do Inc(Finish);
    Result := Copy(Rest, Start, Finish - Start);
    Start := Finish + 1;
  end;

begin
  ParseRange(ARange, AOptions, Range);
  Rest := Range.Raw;
  for P := 1 to Length(Rest) - 1 do
    if (Rest[P] = '|') and (Rest[P + 1] = '|') then
    begin
      Rest[P] := ' ';
      Rest[P + 1] := ' ';
    end;
  Rest := Rest + ' ';
  Start := 1;
  while Start <= Length(Rest) do
  begin
    Token := NextToken;
    { an operator belongs to the version after its space }
    if (Token <> '') and (Start <= Length(Rest)) and ((Token[Length(Token)] in ['^', '~']) or
      ((Token[Length(Token)] in ['<', '>', '=']) and (Rest[Start] in ['0'..'9', 'v', '=', 'x', 'X', '*']))) then
      Token := Token + NextToken;
    if (Token = '') or ParseRange(Token, AOptions, Probe) then Continue;
    Big := FirstBigNumber(Token, MAX_SAFE_INTEGER, Small);
    if (Big >= 0) and ParseRange(Small, AOptions, Probe) then Exit('Invalid ' + COMPONENTS[Big] + ' version');
    if not AOptions.Loose then Exit(INVALID_COMPARATOR + WithoutBuild(Token));
  end;
  Result := INVALID_RANGE + Range.Raw;
end;

{ The package names the text it refuses; node-semver says more about it. }
function ReasonText(const AMessage: AnsiString; const AOptions: TSemverOptions): AnsiString;
begin
  if Copy(AMessage, 1, Length(INVALID_VERSION)) = INVALID_VERSION then
    Result := VersionReason(Copy(AMessage, Length(INVALID_VERSION) + 1, MaxInt), AOptions)
  else if Copy(AMessage, 1, Length(INVALID_RANGE)) = INVALID_RANGE then
    Result := RangeReason(Copy(AMessage, Length(INVALID_RANGE) + 1, MaxInt), AOptions)
  else Result := AMessage;
end;

{ new Comparator(text): the package's, with node-semver's error }
function ReadComparator(const AText: AnsiString; const AOptions: TSemverOptions): TSemverComparator;
var Range: TSemverRange; Reason: AnsiString;
begin
  try
    Result := ParseComparator(AText, AOptions);
  except
    on E: ESemverTypeError do
    begin
      Reason := BigNumberReason(Copy(E.Message, Length(INVALID_VERSION) + 1, MaxInt), AOptions);
      if Reason = '' then
      begin
        ParseRange(AText, AOptions, Range);
        Reason := INVALID_COMPARATOR + Range.Raw;
      end;
      raise ESemverTypeError.Create(Reason);
    end;
  end;
end;

{ a comparator from five arguments at I, as the prelude sends one: whether it takes any version, its operator, its
  SemVer's raw text and options, and its own options }
function ComparatorAt(Args: PValue; Argc, I: Integer): TSemverComparator;
begin
  Result := Default(TSemverComparator);
  Result.Operator := Arg(Args, Argc, I + 1);
  Result.IsAny := Round(PrimitiveToNumber(Args[I])) <> 0;
  if Result.IsAny then Exit;
  Result.Semver := MustParseSemver(Arg(Args, Argc, I + 2), OptionsAt(Args, Argc, I + 3));
  Result.Value := ComparatorToString(Result);
end;

{ Comparator.prototype.test of a version's text }
function ComparatorTakes(const C: TSemverComparator; const AVersion: AnsiString; const AOptions: TSemverOptions): Boolean;
var V: TSemver;
begin
  if C.IsAny then Exit(True);
  Result := ParseSemver(AVersion, AOptions, V) and Cmp(V.Raw, C.Operator, C.Semver.Raw, LooseOptions);
end;

{ SemVer.prototype.compareMain, comparePre and compareBuild: each compares one part, so the package compares two
  versions that differ in that part only }
function CompareParts(const AName: AnsiString; const V, W: TSemver): Integer;
begin
  if AName = 'compareMain' then Result := Compare(NumbersText(V), NumbersText(W), LooseOptions)
  else if AName = 'comparePre' then
    Result := Compare('0.0.0' + PrereleaseText(V), '0.0.0' + PrereleaseText(W), LooseOptions)
  else Result := CompareBuild('0.0.0' + BuildText(V), '0.0.0' + BuildText(W), LooseOptions);
end;

{ the release and identifier SemVer.prototype.inc refuses. AFlags: 1 the identifier is truthy, 2 it is not a string,
  4 identifierBase is false, 8 Number(identifierBase) is truthy }
procedure RefuseIncrement(const V: TSemver; const ARelease, AIdentifier: AnsiString; AFlags: Integer);
var Known: Boolean; T: AnsiString;
begin
  Known := (ARelease = RELEASE_TYPE_PRE) or (ARelease = RELEASE_TYPE_RELEASE);
  for T in RELEASE_TYPES do Known := Known or (T = ARelease);
  if Copy(ARelease, 1, 3) = 'pre' then
  begin
    if ((AFlags and 1) = 0) and ((AFlags and 4) <> 0) then
      raise ESemverError.Create('invalid increment argument: identifier is empty');
    if ((AFlags and 2) <> 0) or
      (((AFlags and 1) <> 0) and not TryIncrement('0.0.0', RELEASE_TYPE_PREPATCH, V.Options, AIdentifier, False, False, T)) then
      raise ESemverError.Create(INVALID_IDENTIFIER + AIdentifier);
  end;
  if (ARelease = RELEASE_TYPE_RELEASE) and (Length(V.Prerelease) = 0) then
    raise ESemverError.Create('version ' + V.Raw + ' is not a prerelease');
  if not Known then raise ESemverError.Create(INVALID_RELEASE + ARelease);
end;

{ SemVer.prototype.inc on V, whose text is AVersion: its build stays, and its raw text, which an error names, is written
  again }
procedure IncrementSemver(var V: TSemver; const AVersion, ARelease, AIdentifier: AnsiString; AFlags: Integer);
var T: AnsiString; W: TSemver; P: Integer;
begin
  RefuseIncrement(V, ARelease, AIdentifier, AFlags);
  if not TryIncrement(AVersion, ARelease, V.Options, AIdentifier, (AFlags and 12) <> 0, (AFlags and 8) <> 0, T) then
    raise ESemverError.Create('invalid increment argument: identifier already exists');
  { the numbers are read on their own: a count past the safe integers is no version, but inc still gives it }
  P := Pos('.', T);
  V.Major := StrToInt64(Copy(T, 1, P - 1));
  W := V;
  V.Version := T;
  Delete(T, 1, P);
  P := Pos('.', T);
  V.Minor := StrToInt64(Copy(T, 1, P - 1));
  Delete(T, 1, P);
  P := Pos('-', T);
  if P = 0 then
  begin
    V.Patch := StrToInt64(T);
    V.Prerelease := nil;
  end
  else
  begin
    V.Patch := StrToInt64(Copy(T, 1, P - 1));
    if ParseSemver('0.0.0' + Copy(T, P, MaxInt), LooseOptions, W) then V.Prerelease := W.Prerelease;
  end;
  V.Raw := V.Version + BuildText(V);
end;

type
  TSemverOrder = array of Integer;

{ The order that sorts AVersions, equal ones as they came: a merge sort, because the package reads both versions at
  each comparison. ADirection: 1 by compareBuild, -1 the reverse, 0 by compare. }
function SortedOrder(const AVersions: TSemverStringArray; ADirection: Integer; const AOptions: TSemverOptions): TSemverOrder;
var Source, Swap: TSemverOrder; Width, Left, Middle, Right, I, K, N: Integer;

  function After(A, B: Integer): Boolean;
  begin
    { the later one is read first, so that of two bad versions the error names the one Array.prototype.sort names }
    if ADirection = 0 then Result := Compare(AVersions[B], AVersions[A], AOptions) < 0
    else if ADirection < 0 then Result := CompareBuild(AVersions[A], AVersions[B], AOptions) < 0
    else Result := CompareBuild(AVersions[B], AVersions[A], AOptions) < 0;
  end;

begin
  Source := nil;
  Result := nil;
  SetLength(Source, Length(AVersions));
  SetLength(Result, Length(AVersions));
  for I := 0 to High(Source) do Source[I] := I;
  Width := 1;
  while Width < Length(Source) do
  begin
    Left := 0;
    while Left < Length(Source) do
    begin
      Middle := Left + Width;
      if Middle > Length(Source) then Middle := Length(Source);
      Right := Middle + Width;
      if Right > Length(Source) then Right := Length(Source);
      I := Left;
      K := Middle;
      for N := Left to Right - 1 do
        if (I < Middle) and ((K >= Right) or not After(Source[I], Source[K])) then
        begin
          Result[N] := Source[I];
          Inc(I);
        end
        else
        begin
          Result[N] := Source[K];
          Inc(K);
        end;
      Left := Right;
    end;
    Swap := Source;
    Source := Result;
    Result := Swap;
    Width := 2 * Width;
  end;
  Result := Source;
end;

function SemverOrNull(AFound: Boolean; const V: TSemver): string;
begin
  if AFound then Result := SemverJSON(V) else Result := 'null';
end;

function Host_Semver(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Op, T: AnsiString; Out_: string; V, W: TSemver; Last: TSemverOptions; M: TSemverStringMatrix;
  Order: TSemverOrder; I: Integer;

  function A(I: Integer): AnsiString;
  begin
    Result := Arg(Args, Argc, I);
  end;

  function O(I: Integer): TSemverOptions;
  begin
    Result := OptionsAt(Args, Argc, I);
    Last := Result;
  end;

  function N(I: Integer): Integer;
  begin
    Result := Round(PrimitiveToNumber(Args[I]));
  end;

begin
  Op := A(1);
  Last := DefaultSemverOptions;
  try
    if Op = 'semver' then
    begin
      V := MustParseSemver(A(2), O(3));
      { the package trims it }
      V.Raw := A(2);
      Out_ := SemverJSON(V);
    end
    else if Op = 'comparator' then Out_ := ComparatorJSON(ReadComparator(A(2), O(3)), O(3))
    else if Op = 'range' then Out_ := RangeJSON(MustParseRange(A(2), O(3)))
    else if Op = 'clean' then Out_ := J(Clean(A(2), O(3)))
    else if Op = 'validRange' then Out_ := J(ValidRange(A(2), O(3)))
    else if Op = 'coerce' then Out_ := SemverOrNull(Coerce(A(2), O(3), V), V)
    else if Op = 'minVersion' then
    begin
      T := MinVersion(A(2), O(3));
      Out_ := SemverOrNull((T <> '') and ParseSemver(T, DefaultSemverOptions, V), V);
    end
    else if Op = 'inc' then
    begin
      { inc(version, options, release, identifier, flags) }
      try
        V := MustParseSemver(A(2), O(3));
        IncrementSemver(V, V.Raw, A(4), A(5), N(6));
        Out_ := J(V.Version);
      except
        on ESemverError do Out_ := 'null';
      end;
    end
    else if Op = 'incStrict' then
    begin
      { SemVer.prototype.inc, with the same arguments and the raw text }
      V := MustParseSemver(A(2), O(3));
      V.Raw := A(7);
      IncrementSemver(V, A(2), A(4), A(5), N(6));
      Out_ := SemverJSON(V);
    end
    else if Op = 'semverMethod' then
    begin
      { a method of the SemVer (raw, options) on another: semverMethod(name, raw, options, otherIsSemver, other,
        otherOptions) }
      V := MustParseSemver(A(3), O(4));
      T := A(2);
      if N(5) <> 0 then W := MustParseSemver(A(6), O(7))
      else if (T = 'compare') and (A(6) = V.Version) then W := V
      else W := MustParseSemver(A(6), V.Options);
      if T = 'compare' then Out_ := IntToStr(Compare(V.Raw, W.Raw, LooseOptions))
      else Out_ := IntToStr(CompareParts(T, V, W));
    end
    else if Op = 'compare' then Out_ := IntToStr(Compare(A(2), A(3), O(4)))
    else if Op = 'compareBuild' then Out_ := IntToStr(CompareBuild(A(2), A(3), O(4)))
    else if Op = 'diff' then Out_ := J(Diff(A(2), A(3), DefaultSemverOptions))
    else if Op = 'satisfies' then Out_ := JBool(Satisfies(A(2), A(3), O(4)))
    else if Op = 'intersects' then Out_ := JBool(RangeIntersects(A(2), A(3), O(4)))
    else if Op = 'gtr' then Out_ := JBool(GreaterThanRange(A(2), A(3), O(4)))
    else if Op = 'ltr' then Out_ := JBool(LessThanRange(A(2), A(3), O(4)))
    else if Op = 'outside' then Out_ := JBool(Outside(A(2), A(3), A(4), O(5)))
    else if Op = 'subset' then Out_ := JBool(IsSubset(A(2), A(3), O(4)))
    else if Op = 'toComparators' then
    begin
      M := ToComparators(A(2), O(3));
      Out_ := '[';
      for I := 0 to High(M) do
      begin
        if I > 0 then Out_ := Out_ + ',';
        Out_ := Out_ + StringsJSON(M[I]);
      end;
      Out_ := Out_ + ']';
    end
    else if Op = 'maxSatisfying' then Out_ := J(MaxSatisfying(ListAt(Args, Argc, 2), A(3), O(4)))
    else if Op = 'minSatisfying' then Out_ := J(MinSatisfying(ListAt(Args, Argc, 2), A(3), O(4)))
    else if Op = 'sort' then
    begin
      { sort(list, options, direction): the order as indexes }
      Order := SortedOrder(ListAt(Args, Argc, 2), N(4), O(3));
      Out_ := '[';
      for I := 0 to High(Order) do
      begin
        if I > 0 then Out_ := Out_ + ',';
        Out_ := Out_ + IntToStr(Order[I]);
      end;
      Out_ := Out_ + ']';
    end
    else if Op = 'comparatorTest' then Out_ := JBool(ComparatorTakes(ComparatorAt(Args, Argc, 2), A(7), O(6)))
    else if Op = 'rangeTest' then Out_ := JBool(Satisfies(A(4), A(2), O(3)))
    else if Op = 'rangeIntersects' then
      Out_ := JBool(RangeIntersects(RangeToString(MustParseRange(A(2), O(3))), RangeToString(MustParseRange(A(4), O(5))), O(6)))
    else if Op = 'comparatorIntersects' then
      Out_ := JBool(ComparatorIntersects(ComparatorAt(Args, Argc, 2), ComparatorAt(Args, Argc, 7), O(12)))
    else Exit(ThrowTypeError('semver: unknown operation ' + FromPackage(Op)));
  except
    on E: ESemverTypeError do Exit(ThrowTypeError(FromPackage(ReasonText(E.Message, Last))));
    on E: ESemverError do Exit(ThrowError('Error', FromPackage(E.Message)));
  end;
  Result := StrFromUnicodeChecked(Out_, Res);
end;

end.
