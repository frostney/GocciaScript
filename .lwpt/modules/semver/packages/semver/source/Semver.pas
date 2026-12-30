unit Semver;

{$I Shared.inc}

interface

uses
  SysUtils;

const
  { 2^53 - 1. Upper bound on major / minor / patch components in
    SemVer 2.0.0 — chosen for cross-language safety (it's the max
    safe integer in IEEE 754 double-precision, which is the
    JSON / JavaScript / web-ecosystem floor). Inlined here from
    the original Goccia.Constants.NumericLimits dependency on
    rename — that unit's other constants are ECMAScript-engine
    specific and don't belong with semver. }
  MAX_SAFE_INTEGER = 9007199254740991;

type
  ESemverError = class(Exception);
  ESemverTypeError = class(ESemverError);

  TSemverOptions = record
    Loose: Boolean;
    IncludePrerelease: Boolean;
    RTL: Boolean;
  end;

  TSemverIdentifierKind = (sikNumeric, sikString);

  TSemverIdentifier = record
    Kind: TSemverIdentifierKind;
    NumericValue: Int64;
    TextValue: string;
  end;

  TSemverIdentifierArray = array of TSemverIdentifier;
  TSemverStringArray = array of string;
  TSemverStringMatrix = array of TSemverStringArray;

  TSemver = record
    Options: TSemverOptions;
    Raw: string;
    Version: string;
    Major: Int64;
    Minor: Int64;
    Patch: Int64;
    Prerelease: TSemverIdentifierArray;
    Build: TSemverStringArray;
  end;

  TSemverComparator = record
    Operator: string;
    IsAny: Boolean;
    Semver: TSemver;
    Value: string;
  end;

  TSemverComparatorArray = array of TSemverComparator;
  TSemverComparatorSets = array of TSemverComparatorArray;

  TSemverRange = record
    Options: TSemverOptions;
    Raw: string;
    Formatted: string;
    SetOfComparators: TSemverComparatorSets;
  end;

const
  SEMVER_SPEC_VERSION = '2.0.0';
  MAX_SEMVER_LENGTH = 256;
  MAX_SAFE_COMPONENT_LENGTH = 16;

  RELEASE_TYPE_MAJOR = 'major';
  RELEASE_TYPE_PREMAJOR = 'premajor';
  RELEASE_TYPE_MINOR = 'minor';
  RELEASE_TYPE_PREMINOR = 'preminor';
  RELEASE_TYPE_PATCH = 'patch';
  RELEASE_TYPE_PREPATCH = 'prepatch';
  RELEASE_TYPE_PRERELEASE = 'prerelease';
  RELEASE_TYPE_RELEASE = 'release';
  RELEASE_TYPE_PRE = 'pre';

  RELEASE_TYPES: array[0..6] of string = (
    RELEASE_TYPE_MAJOR,
    RELEASE_TYPE_PREMAJOR,
    RELEASE_TYPE_MINOR,
    RELEASE_TYPE_PREMINOR,
    RELEASE_TYPE_PATCH,
    RELEASE_TYPE_PREPATCH,
    RELEASE_TYPE_PRERELEASE
  );

function DefaultSemverOptions: TSemverOptions;

function ParseSemver(const AVersion: string; const AOptions: TSemverOptions;
  out ASemver: TSemver): Boolean;
function MustParseSemver(const AVersion: string;
  const AOptions: TSemverOptions): TSemver;

function Valid(const AVersion: string; const AOptions: TSemverOptions): string;
function Clean(const AVersion: string; const AOptions: TSemverOptions): string;
function Compare(const ALeft, ARight: string;
  const AOptions: TSemverOptions): Integer;
function CompareLoose(const ALeft, ARight: string): Integer;
function CompareBuild(const ALeft, ARight: string;
  const AOptions: TSemverOptions): Integer;
function MajorOf(const AVersion: string;
  const AOptions: TSemverOptions): Int64;
function MinorOf(const AVersion: string;
  const AOptions: TSemverOptions): Int64;
function PatchOf(const AVersion: string;
  const AOptions: TSemverOptions): Int64;
function PrereleaseOf(const AVersion: string; const AOptions: TSemverOptions;
  out AIdentifiers: TSemverIdentifierArray): Boolean;
function Diff(const ALeft, ARight: string;
  const AOptions: TSemverOptions): string;
function TryIncrement(const AVersion, ARelease: string;
  const AOptions: TSemverOptions; const AIdentifier: string;
  const AHasIdentifierBase: Boolean; const AIdentifierBase: Boolean;
  out AResult: string): Boolean;
function Increment(const AVersion, ARelease: string;
  const AOptions: TSemverOptions; const AIdentifier: string;
  const AHasIdentifierBase: Boolean; const AIdentifierBase: Boolean): string;
function Cmp(const ALeft, AOperator, ARight: string;
  const AOptions: TSemverOptions): Boolean;
function Coerce(const AVersion: string; const AOptions: TSemverOptions;
  out ASemver: TSemver): Boolean;

function ParseComparator(const AComparator: string;
  const AOptions: TSemverOptions): TSemverComparator;
function ParseRange(const ARange: string; const AOptions: TSemverOptions;
  out AParsedRange: TSemverRange): Boolean;
function MustParseRange(const ARange: string;
  const AOptions: TSemverOptions): TSemverRange;
function ValidRange(const ARange: string;
  const AOptions: TSemverOptions): string;
function ComparatorIntersects(const ALeft, ARight: TSemverComparator;
  const AOptions: TSemverOptions): Boolean;
function Satisfies(const AVersion, ARange: string;
  const AOptions: TSemverOptions): Boolean;
function RangeIntersects(const ALeft, ARight: string;
  const AOptions: TSemverOptions): Boolean;
function MaxSatisfying(const AVersions: array of string; const ARange: string;
  const AOptions: TSemverOptions): string;
function MinSatisfying(const AVersions: array of string; const ARange: string;
  const AOptions: TSemverOptions): string;
function MinVersion(const ARange: string;
  const AOptions: TSemverOptions): string;
function Outside(const AVersion, ARange, AHilo: string;
  const AOptions: TSemverOptions): Boolean;
function GreaterThanRange(const AVersion, ARange: string;
  const AOptions: TSemverOptions): Boolean;
function LessThanRange(const AVersion, ARange: string;
  const AOptions: TSemverOptions): Boolean;
function SimplifyRange(const AVersions: array of string; const ARange: string;
  const AOptions: TSemverOptions): string;
function ToComparators(const ARange: string;
  const AOptions: TSemverOptions): TSemverStringMatrix;
function IsSubset(const ASubRange, ADomainRange: string;
  const AOptions: TSemverOptions): Boolean;

function SemverToString(const ASemver: TSemver): string;
function ComparatorToString(const AComparator: TSemverComparator): string;
function RangeToString(const ARange: TSemverRange): string;

implementation

const
  { The comparator that no version satisfies. }
  NULL_COMPARATOR = '<0.0.0-0';
  { Longest identifier of a prerelease or build, as in node-semver. }
  MAX_SAFE_IDENTIFIER_LENGTH = MAX_SEMVER_LENGTH - 6;

type
  { The parts of a version or an x-range as text. A part that is not there is
    empty. }
  TVersionParts = record
    Major: string;
    Minor: string;
    Patch: string;
    Prerelease: string;
    Build: string;
  end;

function DefaultSemverOptions: TSemverOptions;
begin
  Result.Loose := False;
  Result.IncludePrerelease := False;
  Result.RTL := False;
end;

function EndsWith(const AValue, ASuffix: string): Boolean; forward;

{ #0 outside the text. }
function CharAt(const AValue: string; const AIndex: Integer): Char; inline;
begin
  if (AIndex >= 1) and (AIndex <= Length(AValue)) then
    Result := AValue[AIndex]
  else
    Result := #0;
end;

function IsDigit(const AChar: Char): Boolean; inline;
begin
  Result := (AChar >= '0') and (AChar <= '9');
end;

function IsAlpha(const AChar: Char): Boolean; inline;
begin
  Result := ((AChar >= 'a') and (AChar <= 'z')) or
    ((AChar >= 'A') and (AChar <= 'Z'));
end;

function IsAlphaNumericDash(const AChar: Char): Boolean; inline;
begin
  Result := IsDigit(AChar) or IsAlpha(AChar) or (AChar = '-');
end;

{ The bytes of the whitespace character at an index, or 0. JavaScript's "\s"
  also takes the Unicode spaces, here in UTF-8. }
function WhitespaceLength(const AValue: string; const AIndex: Integer): Integer;
var
  First, Second, Third: Char;
begin
  First := CharAt(AValue, AIndex);
  if First in [#9..#13, ' '] then
    Exit(1);
  Result := 0;
  if First < #$C2 then
    Exit;
  Second := CharAt(AValue, AIndex + 1);
  Third := CharAt(AValue, AIndex + 2);
  case First of
    #$C2:
      if Second = #$A0 then Result := 2;
    #$E1:
      if (Second = #$9A) and (Third = #$80) then Result := 3;
    #$E2:
      if (Second = #$80) and (Third in [#$80..#$8A, #$A8, #$A9, #$AF])
        or (Second = #$81) and (Third = #$9F) then Result := 3;
    #$E3:
      if (Second = #$80) and (Third = #$80) then Result := 3;
    #$EF:
      if (Second = #$BB) and (Third = #$BF) then Result := 3;
  end;
end;

{ One space for each run of whitespace, and none at the ends. }
function CollapseWhitespace(const AValue: string): string;
var
  I, Size: Integer;
begin
  Result := '';
  I := 1;
  while I <= Length(AValue) do
  begin
    Size := WhitespaceLength(AValue, I);
    if Size = 0 then
    begin
      Result := Result + AValue[I];
      Inc(I);
      Continue;
    end;
    if (Result <> '') and not EndsWith(Result, ' ') then
      Result := Result + ' ';
    Inc(I, Size);
  end;
  { Trim would also take control characters. }
  if EndsWith(Result, ' ') then
    SetLength(Result, Length(Result) - 1);
end;

function SplitByChar(const AValue: string; const ADelimiter: Char): TSemverStringArray;
var
  I, StartIndex, PartIndex: Integer;
begin
  SetLength(Result, 0);
  StartIndex := 1;
  PartIndex := 0;
  for I := 1 to Length(AValue) do
    if AValue[I] = ADelimiter then
    begin
      SetLength(Result, PartIndex + 1);
      Result[PartIndex] := Copy(AValue, StartIndex, I - StartIndex);
      Inc(PartIndex);
      StartIndex := I + 1;
    end;

  SetLength(Result, PartIndex + 1);
  Result[PartIndex] := Copy(AValue, StartIndex, Length(AValue) - StartIndex + 1);
end;

function SplitByString(const AValue, ADelimiter: string): TSemverStringArray;
var
  DelimiterPos, StartIndex, PartIndex: Integer;
begin
  if ADelimiter = '' then
  begin
    SetLength(Result, 1);
    Result[0] := AValue;
    Exit;
  end;

  SetLength(Result, 0);
  StartIndex := 1;
  PartIndex := 0;
  DelimiterPos := Pos(ADelimiter, AValue);
  while DelimiterPos > 0 do
  begin
    SetLength(Result, PartIndex + 1);
    Result[PartIndex] := Copy(AValue, StartIndex, DelimiterPos - StartIndex);
    Inc(PartIndex);
    StartIndex := DelimiterPos + Length(ADelimiter);
    DelimiterPos := Pos(ADelimiter, Copy(AValue, StartIndex, MaxInt));
    if DelimiterPos > 0 then
      DelimiterPos := StartIndex + DelimiterPos - 1;
  end;

  SetLength(Result, PartIndex + 1);
  Result[PartIndex] := Copy(AValue, StartIndex, Length(AValue) - StartIndex + 1);
end;

function StartsWith(const AValue, APrefix: string): Boolean;
begin
  Result := Copy(AValue, 1, Length(APrefix)) = APrefix;
end;

function EndsWith(const AValue, ASuffix: string): Boolean;
begin
  Result := (Length(AValue) >= Length(ASuffix)) and
    (Copy(AValue, Length(AValue) - Length(ASuffix) + 1, Length(ASuffix)) = ASuffix);
end;

function JoinStringArray(const AValues: TSemverStringArray;
  const ADelimiter: string): string;
var
  I: Integer;
begin
  Result := '';
  for I := 0 to High(AValues) do
  begin
    if I > 0 then
      Result := Result + ADelimiter;
    Result := Result + AValues[I];
  end;
end;

function JoinIdentifierArray(const AValues: TSemverIdentifierArray;
  const ADelimiter: string): string;
var
  I: Integer;
begin
  Result := '';
  for I := 0 to High(AValues) do
  begin
    if I > 0 then
      Result := Result + ADelimiter;
    if AValues[I].Kind = sikNumeric then
      Result := Result + IntToStr(AValues[I].NumericValue)
    else
      Result := Result + AValues[I].TextValue;
  end;
end;

function TryParseInt64Exact(const AValue: string; out ANumber: Int64): Boolean;
var
  Code: Integer;
begin
  Val(AValue, ANumber, Code);
  Result := Code = 0;
end;

function IsWildcardIdentifier(const AValue: string): Boolean;
begin
  Result := (AValue = '') or (AValue = 'x') or (AValue = 'X') or (AValue = '*');
end;

function IsNumericIdentifierText(const AValue: string): Boolean;
var
  I: Integer;
begin
  Result := AValue <> '';
  if not Result then
    Exit;
  for I := 1 to Length(AValue) do
    if not IsDigit(AValue[I]) then
      Exit(False);
end;

function ValidateNumericComponent(const AValue: string): Int64;
begin
  if not TryParseInt64Exact(AValue, Result) then
    raise ESemverTypeError.Create('Invalid numeric component');
  if (Result < 0) or (Result > MAX_SAFE_INTEGER) then
    raise ESemverTypeError.Create('SemVer component exceeds max safe integer');
end;

function ValidateIdentifierCharacters(const AValue: string): Boolean;
var
  I: Integer;
begin
  Result := AValue <> '';
  if not Result then
    Exit;
  for I := 1 to Length(AValue) do
    if not IsAlphaNumericDash(AValue[I]) then
      Exit(False);
end;

function ParseIdentifiers(const AValue: string; const AAllowLeadingZeros: Boolean;
  out AIdentifiers: TSemverIdentifierArray): Boolean;
var
  Parts: TSemverStringArray;
  I: Integer;
  NumericValue: Int64;
begin
  if AValue = '' then
  begin
    SetLength(AIdentifiers, 0);
    Exit(True);
  end;

  Parts := SplitByChar(AValue, '.');
  SetLength(AIdentifiers, Length(Parts));
  for I := 0 to High(Parts) do
  begin
    if not ValidateIdentifierCharacters(Parts[I]) then
      Exit(False);
    if IsNumericIdentifierText(Parts[I]) then
    begin
      if (not AAllowLeadingZeros) and (Length(Parts[I]) > 1) and
        (Parts[I][1] = '0') then
        Exit(False);
      if TryParseInt64Exact(Parts[I], NumericValue) and
        (NumericValue < MAX_SAFE_INTEGER) then
      begin
        AIdentifiers[I].Kind := sikNumeric;
        AIdentifiers[I].NumericValue := NumericValue;
        AIdentifiers[I].TextValue := IntToStr(NumericValue);
      end
      else
      begin
        { Valid, but kept as text: it still compares as a number. }
        AIdentifiers[I].Kind := sikString;
        AIdentifiers[I].NumericValue := 0;
        AIdentifiers[I].TextValue := Parts[I];
      end;
    end
    else
    begin
      AIdentifiers[I].Kind := sikString;
      AIdentifiers[I].NumericValue := 0;
      AIdentifiers[I].TextValue := Parts[I];
    end;
  end;
  Result := True;
end;

function ParseBuildIdentifiers(const AValue: string;
  out AIdentifiers: TSemverStringArray): Boolean;
var
  Parts: TSemverStringArray;
  I: Integer;
begin
  if AValue = '' then
  begin
    SetLength(AIdentifiers, 0);
    Exit(True);
  end;

  Parts := SplitByChar(AValue, '.');
  SetLength(AIdentifiers, Length(Parts));
  for I := 0 to High(Parts) do
  begin
    if not ValidateIdentifierCharacters(Parts[I]) then
      Exit(False);
    AIdentifiers[I] := Parts[I];
  end;
  Result := True;
end;

{ The grammar of node-semver's internal/re.js. Each "End" function gives the
  index after the longest match, or the start index without one. }

function NumberEnd(const AText: string; const AStart: Integer;
  const ALoose: Boolean): Integer;
var
  Limit: Integer;
begin
  Result := AStart;
  if not ALoose and (CharAt(AText, AStart) = '0') then
    Exit(AStart + 1);
  { node-semver counts the first digit of a strict number apart. }
  Limit := AStart + MAX_SEMVER_LENGTH + Ord(not ALoose);
  while (Result < Limit) and IsDigit(CharAt(AText, Result)) do
    Inc(Result);
end;

function PrereleaseIdentifierEnd(const AText: string; const AStart: Integer;
  const ALoose: Boolean): Integer;
var
  Limit: Integer;
begin
  Result := NumberEnd(AText, AStart, True);
  if not IsAlpha(CharAt(AText, Result)) and (CharAt(AText, Result) <> '-') then
    Exit(NumberEnd(AText, AStart, ALoose));
  Inc(Result);
  Limit := Result + MAX_SAFE_IDENTIFIER_LENGTH;
  while (Result < Limit) and IsAlphaNumericDash(CharAt(AText, Result)) do
    Inc(Result);
end;

function BuildIdentifierEnd(const AText: string;
  const AStart, ALimit: Integer): Integer;
begin
  Result := AStart;
  while (Result - AStart < ALimit)
    and IsAlphaNumericDash(CharAt(AText, Result)) do
    Inc(Result);
end;

{ Loose text may leave out the hyphen, and a hyphen alone is then the
  identifier. The name starts at ANameStart. }
function PrereleaseEnd(const AText: string; const AStart: Integer;
  const ALoose: Boolean; out ANameStart: Integer): Integer;
var
  Next: Integer;
begin
  ANameStart := AStart;
  if CharAt(AText, AStart) = '-' then
    Inc(ANameStart)
  else if not ALoose then
    Exit(AStart);
  Result := PrereleaseIdentifierEnd(AText, ANameStart, ALoose);
  if Result = ANameStart then
  begin
    ANameStart := AStart;
    if not ALoose then
      Exit(AStart);
    Result := PrereleaseIdentifierEnd(AText, AStart, ALoose);
    if Result = AStart then
      Exit;
  end;
  while CharAt(AText, Result) = '.' do
  begin
    Next := PrereleaseIdentifierEnd(AText, Result + 1, ALoose);
    if Next = Result + 1 then
      Break;
    Result := Next;
  end;
end;

{ Each identifier can have ALimit characters. }
function BuildEnd(const AText: string; const AStart: Integer;
  const ALimit: Integer = MAX_SAFE_IDENTIFIER_LENGTH): Integer;
var
  Next: Integer;
begin
  if CharAt(AText, AStart) <> '+' then
    Exit(AStart);
  Result := BuildIdentifierEnd(AText, AStart + 1, ALimit);
  if Result = AStart + 1 then
    Exit(AStart);
  while CharAt(AText, Result) = '.' do
  begin
    Next := BuildIdentifierEnd(AText, Result + 1, ALimit);
    if Next = Result + 1 then
      Break;
    Result := Next;
  end;
end;

function IsWildcardChar(const AChar: Char): Boolean; inline;
begin
  Result := (AChar = 'x') or (AChar = 'X') or (AChar = '*');
end;

{ Whether the whole text is one version, or with AFull = False an x-range such
  as "1.x". Whitespace is already collapsed. }
function MatchVersion(const AText: string; const AFull, ALoose: Boolean;
  out AParts: TVersionParts): Boolean;
var
  Components: array[0..2] of string;
  I, Position, Finish, NameStart: Integer;
begin
  Result := False;
  AParts := Default(TVersionParts);
  Position := 1;
  if AFull and not ALoose then
  begin
    if CharAt(AText, 1) = 'v' then
      Inc(Position);
  end
  else
    while CharAt(AText, Position) in ['v', '=', ' '] do
      Inc(Position);

  for I := 0 to High(Components) do
  begin
    if not AFull and IsWildcardChar(CharAt(AText, Position)) then
      Finish := Position + 1
    else
      Finish := NumberEnd(AText, Position, ALoose);
    if Finish = Position then
      Exit;
    Components[I] := Copy(AText, Position, Finish - Position);
    Position := Finish;
    if I = High(Components) then
      Break;
    if CharAt(AText, Position) <> '.' then
    begin
      if AFull then
        Exit;
      Break;
    end;
    Inc(Position);
  end;

  if Components[High(Components)] <> '' then
  begin
    { Loose "1.2.34.5" is "1.2.3-4.5": a prerelease takes the last digit when
      the text matches in no other way. }
    if ALoose and (CharAt(AText, Position) = '.')
      and (Length(Components[High(Components)]) > 1) then
    begin
      Dec(Position);
      SetLength(Components[High(Components)], Length(Components[High(Components)]) - 1);
    end;
    Finish := PrereleaseEnd(AText, Position, ALoose, NameStart);
    AParts.Prerelease := Copy(AText, NameStart, Finish - NameStart);
    Position := Finish;
    Finish := BuildEnd(AText, Position);
    AParts.Build := Copy(AText, Position + 1, Finish - Position - 1);
    Position := Finish;
  end;
  AParts.Major := Components[0];
  AParts.Minor := Components[1];
  AParts.Patch := Components[2];
  Result := Position > Length(AText);
end;

function NormalizeVersion(const ASemver: TSemver): string;
begin
  Result := IntToStr(ASemver.Major) + '.' + IntToStr(ASemver.Minor) + '.' +
    IntToStr(ASemver.Patch);
  if Length(ASemver.Prerelease) > 0 then
    Result := Result + '-' + JoinIdentifierArray(ASemver.Prerelease, '.');
end;

function SemverToString(const ASemver: TSemver): string;
begin
  Result := NormalizeVersion(ASemver);
  if Length(ASemver.Build) > 0 then
    Result := Result + '+' + JoinStringArray(ASemver.Build, '.');
end;

{ The digits of a numeric identifier without leading zeros. }
function NumericText(const AIdentifier: TSemverIdentifier): string;
begin
  if AIdentifier.Kind = sikNumeric then
    Exit(IntToStr(AIdentifier.NumericValue));
  Result := AIdentifier.TextValue;
  while (Length(Result) > 1) and (Result[1] = '0') do
    Delete(Result, 1, 1);
end;

function CompareNumericText(const ALeft, ARight: string): Integer;
begin
  Result := Length(ALeft) - Length(ARight);
  if Result = 0 then
    Result := CompareStr(ALeft, ARight);
  if Result <> 0 then
    Result := Result div Abs(Result);
end;

function CompareIdentifiers(const ALeft,
  ARight: TSemverIdentifier): Integer;
var
  LeftIsNumeric, RightIsNumeric: Boolean;
begin
  if (ALeft.Kind = sikNumeric) and (ARight.Kind = sikNumeric) then
  begin
    if ALeft.NumericValue < ARight.NumericValue then
      Exit(-1);
    if ALeft.NumericValue > ARight.NumericValue then
      Exit(1);
    Exit(0);
  end;

  LeftIsNumeric := (ALeft.Kind = sikNumeric)
    or IsNumericIdentifierText(ALeft.TextValue);
  RightIsNumeric := (ARight.Kind = sikNumeric)
    or IsNumericIdentifierText(ARight.TextValue);
  if LeftIsNumeric and RightIsNumeric then
    Exit(CompareNumericText(NumericText(ALeft), NumericText(ARight)));

  if LeftIsNumeric and not RightIsNumeric then
    Exit(-1);
  if RightIsNumeric and not LeftIsNumeric then
    Exit(1);

  if ALeft.TextValue < ARight.TextValue then
    Result := -1
  else if ALeft.TextValue > ARight.TextValue then
    Result := 1
  else
    Result := 0;
end;

function CompareSemverMain(const ALeft, ARight: TSemver): Integer;
begin
  if ALeft.Major < ARight.Major then
    Exit(-1);
  if ALeft.Major > ARight.Major then
    Exit(1);
  if ALeft.Minor < ARight.Minor then
    Exit(-1);
  if ALeft.Minor > ARight.Minor then
    Exit(1);
  if ALeft.Patch < ARight.Patch then
    Exit(-1);
  if ALeft.Patch > ARight.Patch then
    Exit(1);
  Result := 0;
end;

function CompareSemverPrerelease(const ALeft, ARight: TSemver): Integer;
var
  I: Integer;
begin
  if (Length(ALeft.Prerelease) > 0) and (Length(ARight.Prerelease) = 0) then
    Exit(-1);
  if (Length(ALeft.Prerelease) = 0) and (Length(ARight.Prerelease) > 0) then
    Exit(1);
  if (Length(ALeft.Prerelease) = 0) and (Length(ARight.Prerelease) = 0) then
    Exit(0);

  I := 0;
  while True do
  begin
    if (I > High(ALeft.Prerelease)) and (I > High(ARight.Prerelease)) then
      Exit(0);
    if I > High(ALeft.Prerelease) then
      Exit(-1);
    if I > High(ARight.Prerelease) then
      Exit(1);
    Result := CompareIdentifiers(ALeft.Prerelease[I], ARight.Prerelease[I]);
    if Result <> 0 then
      Exit;
    Inc(I);
  end;
end;

function CompareSemverBuild(const ALeft, ARight: TSemver): Integer;
var
  I: Integer;
  LeftId, RightId: TSemverIdentifier;
begin
  I := 0;
  while True do
  begin
    if (I > High(ALeft.Build)) and (I > High(ARight.Build)) then
      Exit(0);
    if I > High(ALeft.Build) then
      Exit(-1);
    if I > High(ARight.Build) then
      Exit(1);
    LeftId.Kind := sikString;
    LeftId.TextValue := ALeft.Build[I];
    LeftId.NumericValue := 0;
    RightId.Kind := sikString;
    RightId.TextValue := ARight.Build[I];
    RightId.NumericValue := 0;
    Result := CompareIdentifiers(LeftId, RightId);
    if Result <> 0 then
      Exit;
    Inc(I);
  end;
end;

function ParseSemver(const AVersion: string; const AOptions: TSemverOptions;
  out ASemver: TSemver): Boolean;
var
  Parts: TVersionParts;
begin
  if (Length(AVersion) > MAX_SEMVER_LENGTH)
    or not MatchVersion(CollapseWhitespace(AVersion), True, AOptions.Loose, Parts) then
    Exit(False);

  try
    ASemver.Options := AOptions;
    ASemver.Raw := Trim(AVersion);
    ASemver.Major := ValidateNumericComponent(Parts.Major);
    ASemver.Minor := ValidateNumericComponent(Parts.Minor);
    ASemver.Patch := ValidateNumericComponent(Parts.Patch);
    if not ParseIdentifiers(Parts.Prerelease, AOptions.Loose,
      ASemver.Prerelease) then
      Exit(False);
    if not ParseBuildIdentifiers(Parts.Build, ASemver.Build) then
      Exit(False);
    ASemver.Version := NormalizeVersion(ASemver);
    Result := True;
  except
    on ESemverError do
      Result := False;
  end;
end;

function MustParseSemver(const AVersion: string;
  const AOptions: TSemverOptions): TSemver;
begin
  if not ParseSemver(AVersion, AOptions, Result) then
    raise ESemverTypeError.Create('Invalid Version: ' + AVersion);
end;

function Valid(const AVersion: string; const AOptions: TSemverOptions): string;
var
  SemverValue: TSemver;
begin
  if ParseSemver(AVersion, AOptions, SemverValue) then
    Result := SemverValue.Version
  else
    Result := '';
end;

function Clean(const AVersion: string; const AOptions: TSemverOptions): string;
var
  Version: string;
begin
  Version := CollapseWhitespace(AVersion);
  while CharAt(Version, 1) in ['=', 'v'] do
    Delete(Version, 1, 1);
  Result := Valid(Version, AOptions);
end;

function CompareSemverValues(const ALeft, ARight: TSemver): Integer;
begin
  Result := CompareSemverMain(ALeft, ARight);
  if Result <> 0 then
    Exit;
  Result := CompareSemverPrerelease(ALeft, ARight);
end;

function Compare(const ALeft, ARight: string;
  const AOptions: TSemverOptions): Integer;
var
  LeftSemver, RightSemver: TSemver;
begin
  LeftSemver := MustParseSemver(ALeft, AOptions);
  RightSemver := MustParseSemver(ARight, AOptions);
  Result := CompareSemverValues(LeftSemver, RightSemver);
end;

function CompareLoose(const ALeft, ARight: string): Integer;
var
  Options: TSemverOptions;
begin
  Options := DefaultSemverOptions;
  Options.Loose := True;
  Result := Compare(ALeft, ARight, Options);
end;

function CompareBuild(const ALeft, ARight: string;
  const AOptions: TSemverOptions): Integer;
var
  LeftSemver, RightSemver: TSemver;
begin
  LeftSemver := MustParseSemver(ALeft, AOptions);
  RightSemver := MustParseSemver(ARight, AOptions);
  Result := CompareSemverValues(LeftSemver, RightSemver);
  if Result = 0 then
    Result := CompareSemverBuild(LeftSemver, RightSemver);
end;

function MajorOf(const AVersion: string;
  const AOptions: TSemverOptions): Int64;
begin
  Result := MustParseSemver(AVersion, AOptions).Major;
end;

function MinorOf(const AVersion: string;
  const AOptions: TSemverOptions): Int64;
begin
  Result := MustParseSemver(AVersion, AOptions).Minor;
end;

function PatchOf(const AVersion: string;
  const AOptions: TSemverOptions): Int64;
begin
  Result := MustParseSemver(AVersion, AOptions).Patch;
end;

function PrereleaseOf(const AVersion: string; const AOptions: TSemverOptions;
  out AIdentifiers: TSemverIdentifierArray): Boolean;
var
  Parsed: TSemver;
begin
  if not ParseSemver(AVersion, AOptions, Parsed) then
    Exit(False);
  AIdentifiers := Parsed.Prerelease;
  Result := Length(AIdentifiers) > 0;
end;

function Diff(const ALeft, ARight: string;
  const AOptions: TSemverOptions): string;
var
  LeftSemver, RightSemver, HighVersion, LowVersion: TSemver;
  Comparison: Integer;
  HighHasPre, LowHasPre: Boolean;
  Prefix: string;
begin
  LeftSemver := MustParseSemver(ALeft, AOptions);
  RightSemver := MustParseSemver(ARight, AOptions);
  Comparison := CompareSemverValues(LeftSemver, RightSemver);
  if Comparison = 0 then
    Exit('');

  if Comparison > 0 then
  begin
    HighVersion := LeftSemver;
    LowVersion := RightSemver;
  end
  else
  begin
    HighVersion := RightSemver;
    LowVersion := LeftSemver;
  end;

  HighHasPre := Length(HighVersion.Prerelease) > 0;
  LowHasPre := Length(LowVersion.Prerelease) > 0;

  if LowHasPre and not HighHasPre then
  begin
    if (LowVersion.Patch = 0) and (LowVersion.Minor = 0) then
      Exit(RELEASE_TYPE_MAJOR);
    if CompareSemverMain(LowVersion, HighVersion) = 0 then
    begin
      if (LowVersion.Minor <> 0) and (LowVersion.Patch = 0) then
        Exit(RELEASE_TYPE_MINOR);
      Exit(RELEASE_TYPE_PATCH);
    end;
  end;

  if HighHasPre then
    Prefix := 'pre'
  else
    Prefix := '';

  if LeftSemver.Major <> RightSemver.Major then
    Exit(Prefix + RELEASE_TYPE_MAJOR);
  if LeftSemver.Minor <> RightSemver.Minor then
    Exit(Prefix + RELEASE_TYPE_MINOR);
  if LeftSemver.Patch <> RightSemver.Patch then
    Exit(Prefix + RELEASE_TYPE_PATCH);
  Result := RELEASE_TYPE_PRERELEASE;
end;

{ Whether a prerelease begins with the identifiers of the text. }
function PrereleaseStartsWith(const APrerelease: TSemverIdentifierArray;
  const AText: string; out ACount: Integer): Boolean;
var
  Identifiers: TSemverIdentifierArray;
  I: Integer;
begin
  ParseIdentifiers(AText, True, Identifiers);
  ACount := Length(Identifiers);
  if ACount > Length(APrerelease) then
    Exit(False);
  for I := 0 to High(Identifiers) do
    if CompareIdentifiers(APrerelease[I], Identifiers[I]) <> 0 then
      Exit(False);
  Result := True;
end;

function ReleaseTypeIsSupported(const ARelease: string): Boolean;
var
  ReleaseType: string;
begin
  if ARelease = RELEASE_TYPE_RELEASE then
    Exit(True);
  if ARelease = RELEASE_TYPE_PRE then
    Exit(True);
  for ReleaseType in RELEASE_TYPES do
    if ReleaseType = ARelease then
      Exit(True);
  Result := False;
end;

{ The text can have dots, as in "beta.next". }
procedure ValidatePrereleaseIdentifier(const AIdentifier: string;
  const AOptions: TSemverOptions);
var
  NameStart: Integer;
begin
  if (PrereleaseEnd('-' + AIdentifier, 1, AOptions.Loose, NameStart)
    <> Length(AIdentifier) + 2) or (NameStart <> 2) then
    raise ESemverError.Create('invalid identifier: ' + AIdentifier);
end;

procedure ResetPrerelease(var ASemver: TSemver);
begin
  SetLength(ASemver.Prerelease, 0);
end;

procedure SetPrereleaseIdentifier(var ASemver: TSemver;
  const AIdentifier: string; const AHasIdentifierBase, AIdentifierBase: Boolean);
var
  BaseValue: Int64;
  I, Count: Integer;
  HasNoBase: Boolean;
begin
  HasNoBase := AHasIdentifierBase and not AIdentifierBase;
  if AHasIdentifierBase and AIdentifierBase then
    BaseValue := 1
  else
    BaseValue := 0;

  if Length(ASemver.Prerelease) = 0 then
  begin
    SetLength(ASemver.Prerelease, 1);
    ASemver.Prerelease[0].Kind := sikNumeric;
    ASemver.Prerelease[0].NumericValue := BaseValue;
    ASemver.Prerelease[0].TextValue := IntToStr(BaseValue);
  end
  else
  begin
    { Every identifier stays: dropping one would lower the version. The last
      number counts up, or a new one follows when there is none. }
    I := High(ASemver.Prerelease);
    while (I >= 0) and (ASemver.Prerelease[I].Kind <> sikNumeric) do
      Dec(I);
    if I >= 0 then
      Inc(ASemver.Prerelease[I].NumericValue)
    else
    begin
      if HasNoBase and
        (AIdentifier = JoinIdentifierArray(ASemver.Prerelease, '.')) then
        raise ESemverError.Create(
          'invalid increment argument: identifier already exists');
      I := Length(ASemver.Prerelease);
      SetLength(ASemver.Prerelease, I + 1);
      ASemver.Prerelease[I].Kind := sikNumeric;
      ASemver.Prerelease[I].NumericValue := BaseValue;
    end;
    ASemver.Prerelease[I].TextValue :=
      IntToStr(ASemver.Prerelease[I].NumericValue);
  end;

  if (AIdentifier = '') or
    (PrereleaseStartsWith(ASemver.Prerelease, AIdentifier, Count) and
    (Count < Length(ASemver.Prerelease)) and
    IsNumericIdentifierText(ASemver.Prerelease[Count].TextValue)) then
    Exit;
  SetLength(ASemver.Prerelease, 1);
  ASemver.Prerelease[0].Kind := sikString;
  ASemver.Prerelease[0].NumericValue := 0;
  ASemver.Prerelease[0].TextValue := AIdentifier;
  if HasNoBase then
    Exit;
  SetLength(ASemver.Prerelease, 2);
  ASemver.Prerelease[1].Kind := sikNumeric;
  ASemver.Prerelease[1].NumericValue := BaseValue;
  ASemver.Prerelease[1].TextValue := IntToStr(BaseValue);
end;

function TryIncrement(const AVersion, ARelease: string;
  const AOptions: TSemverOptions; const AIdentifier: string;
  const AHasIdentifierBase: Boolean; const AIdentifierBase: Boolean;
  out AResult: string): Boolean;
var
  SemverValue: TSemver;
begin
  Result := False;
  try
    if not ReleaseTypeIsSupported(ARelease) then
      raise ESemverError.Create('invalid increment argument: ' + ARelease);
    SemverValue := MustParseSemver(AVersion, AOptions);
    if StartsWith(ARelease, RELEASE_TYPE_PRE) then
      if AIdentifier <> '' then
        ValidatePrereleaseIdentifier(AIdentifier, AOptions)
      else if AHasIdentifierBase and not AIdentifierBase then
        raise ESemverError.Create(
          'invalid increment argument: identifier is empty');

    if ARelease = RELEASE_TYPE_PREMAJOR then
    begin
      ResetPrerelease(SemverValue);
      SemverValue.Patch := 0;
      SemverValue.Minor := 0;
      Inc(SemverValue.Major);
      SetPrereleaseIdentifier(SemverValue, AIdentifier, AHasIdentifierBase, AIdentifierBase);
    end
    else if ARelease = RELEASE_TYPE_PREMINOR then
    begin
      ResetPrerelease(SemverValue);
      SemverValue.Patch := 0;
      Inc(SemverValue.Minor);
      SetPrereleaseIdentifier(SemverValue, AIdentifier, AHasIdentifierBase, AIdentifierBase);
    end
    else if ARelease = RELEASE_TYPE_PREPATCH then
    begin
      ResetPrerelease(SemverValue);
      Inc(SemverValue.Patch);
      SetPrereleaseIdentifier(SemverValue, AIdentifier, AHasIdentifierBase, AIdentifierBase);
    end
    else if ARelease = RELEASE_TYPE_PRERELEASE then
    begin
      if Length(SemverValue.Prerelease) = 0 then
      begin
        Inc(SemverValue.Patch);
        ResetPrerelease(SemverValue);
      end;
      SetPrereleaseIdentifier(SemverValue, AIdentifier, AHasIdentifierBase, AIdentifierBase);
    end
    else if ARelease = RELEASE_TYPE_RELEASE then
    begin
      if Length(SemverValue.Prerelease) = 0 then
        raise ESemverError.Create('version ' + AVersion + ' is not a prerelease');
      ResetPrerelease(SemverValue);
    end
    else if ARelease = RELEASE_TYPE_MAJOR then
    begin
      if (SemverValue.Minor <> 0) or (SemverValue.Patch <> 0) or
        (Length(SemverValue.Prerelease) = 0) then
        Inc(SemverValue.Major);
      SemverValue.Minor := 0;
      SemverValue.Patch := 0;
      ResetPrerelease(SemverValue);
    end
    else if ARelease = RELEASE_TYPE_MINOR then
    begin
      if (SemverValue.Patch <> 0) or (Length(SemverValue.Prerelease) = 0) then
        Inc(SemverValue.Minor);
      SemverValue.Patch := 0;
      ResetPrerelease(SemverValue);
    end
    else if ARelease = RELEASE_TYPE_PATCH then
    begin
      if Length(SemverValue.Prerelease) = 0 then
        Inc(SemverValue.Patch);
      ResetPrerelease(SemverValue);
    end
    else if ARelease = RELEASE_TYPE_PRE then
    begin
      SetPrereleaseIdentifier(SemverValue, AIdentifier, AHasIdentifierBase, AIdentifierBase);
    end;

    SemverValue.Version := NormalizeVersion(SemverValue);
    SemverValue.Raw := SemverToString(SemverValue);
    AResult := SemverValue.Version;
    Result := True;
  except
    on ESemverError do
      Result := False;
  end;
end;

function Increment(const AVersion, ARelease: string;
  const AOptions: TSemverOptions; const AIdentifier: string;
  const AHasIdentifierBase: Boolean; const AIdentifierBase: Boolean): string;
begin
  if not TryIncrement(AVersion, ARelease, AOptions, AIdentifier,
    AHasIdentifierBase, AIdentifierBase, Result) then
    raise ESemverError.Create('invalid increment');
end;

function Cmp(const ALeft, AOperator, ARight: string;
  const AOptions: TSemverOptions): Boolean;
begin
  if AOperator = '===' then
    Exit(ALeft = ARight);
  if AOperator = '!==' then
    Exit(ALeft <> ARight);
  if (AOperator = '') or (AOperator = '=') or (AOperator = '==') then
    Exit(Compare(ALeft, ARight, AOptions) = 0);
  if AOperator = '!=' then
    Exit(Compare(ALeft, ARight, AOptions) <> 0);
  if AOperator = '>' then
    Exit(Compare(ALeft, ARight, AOptions) > 0);
  if AOperator = '>=' then
    Exit(Compare(ALeft, ARight, AOptions) >= 0);
  if AOperator = '<' then
    Exit(Compare(ALeft, ARight, AOptions) < 0);
  if AOperator = '<=' then
    Exit(Compare(ALeft, ARight, AOptions) <= 0);
    raise ESemverTypeError.Create('Invalid operator: ' + AOperator);
end;

{ The end of a whole run of digits that is short enough for a component, or its
  start. }
function CoercibleNumberEnd(const AText: string;
  const AStart: Integer): Integer;
begin
  Result := AStart;
  while IsDigit(CharAt(AText, Result)) do
    Inc(Result);
  if Result - AStart > MAX_SAFE_COMPONENT_LENGTH then
    Result := AStart;
end;

{ A digit cannot follow a coerced version. Give back what stands before one: the
  end of "-rc.0" in "-rc.01", and of a part that is too long. }
function CoercedPartEnd(const AText: string; const AStart, AEnd: Integer): Integer;
begin
  Result := AEnd;
  while (Result > AStart) and IsDigit(CharAt(AText, Result)) do
    Dec(Result);
  if CharAt(AText, Result - 1) = '.' then
    Dec(Result);
  if Result = AStart + 1 then
    Result := AStart;
end;

type
  { Reads the versions in one text, from left to right. A prerelease can reach
    from any of them to the end of the text, so the ends that the earlier
    versions found are kept for the later ones. }
  TVersionCoercer = record
  private
    FText: string;
    FPrereleaseEnd, FBuildEnd: Integer;
    { Behind the last bytes that only continue a character. }
    FContinuationEnd: Integer;
    function KnownPrereleaseEnd(const AStart: Integer): Integer;
    function KnownBuildEnd(const AStart: Integer): Integer;
    function BehindCharacter(const AIndex: Integer): Integer;
  public
    { Reads a version whose major is the run of digits at AStart. ACoreEnd is
      behind its numbers, ASuffixEnd behind its prerelease and build, and
      AFinish behind the character that ends it. }
    function ReadAt(const AStart: Integer; const AIncludePrerelease: Boolean;
      out ACoreEnd, ASuffixEnd, AFinish: Integer): Boolean;
    { What ReadAt read, with the numbers it had not. }
    function Version(const AStart, ACoreEnd, ASuffixEnd: Integer): string;
  end;

{ PrereleaseEnd, which reads a list only once: every dot inside one parts two
  identifiers, so a list whose first dot is inside an earlier one ends with
  it. }
function TVersionCoercer.KnownPrereleaseEnd(const AStart: Integer): Integer;
var
  NameStart: Integer;
begin
  if CharAt(FText, AStart) <> '-' then
    Exit(AStart);
  Result := PrereleaseIdentifierEnd(FText, AStart + 1, False);
  if (Result > AStart + 1) and (Result < FPrereleaseEnd)
    and (CharAt(FText, Result) = '.') then
    Exit(FPrereleaseEnd);
  Result := PrereleaseEnd(FText, AStart, False, NameStart);
  if Result > FPrereleaseEnd then
    FPrereleaseEnd := Result;
end;

{ BuildEnd, likewise. No list contains a "+", so only the same list is read
  again. }
function TVersionCoercer.KnownBuildEnd(const AStart: Integer): Integer;
begin
  if (CharAt(FText, AStart) = '+') and (AStart < FBuildEnd) then
    Exit(FBuildEnd);
  Result := BuildEnd(FText, AStart);
  if Result > AStart then
    FBuildEnd := Result;
end;

{ The character is UTF-8 and can have more than one byte. }
function TVersionCoercer.BehindCharacter(const AIndex: Integer): Integer;
begin
  Result := AIndex + 1;
  if not (CharAt(FText, Result) in [#$80..#$BF]) then
    Exit;
  if Result < FContinuationEnd then
    Exit(FContinuationEnd);
  repeat
    Inc(Result);
  until not (CharAt(FText, Result) in [#$80..#$BF]);
  FContinuationEnd := Result;
end;

function TVersionCoercer.ReadAt(const AStart: Integer;
  const AIncludePrerelease: Boolean;
  out ACoreEnd, ASuffixEnd, AFinish: Integer): Boolean;
var
  I, Finish: Integer;
begin
  ACoreEnd := CoercibleNumberEnd(FText, AStart);
  if ACoreEnd = AStart then
    Exit(False);
  for I := 1 to 2 do
  begin
    if CharAt(FText, ACoreEnd) <> '.' then
      Break;
    Finish := CoercibleNumberEnd(FText, ACoreEnd + 1);
    if Finish = ACoreEnd + 1 then
      Break;
    ACoreEnd := Finish;
  end;
  ASuffixEnd := ACoreEnd;
  if AIncludePrerelease then
  begin
    ASuffixEnd := CoercedPartEnd(FText, ASuffixEnd,
      KnownPrereleaseEnd(ASuffixEnd));
    ASuffixEnd := CoercedPartEnd(FText, ASuffixEnd,
      KnownBuildEnd(ASuffixEnd));
  end;
  AFinish := BehindCharacter(ASuffixEnd);
  Result := True;
end;

function TVersionCoercer.Version(
  const AStart, ACoreEnd, ASuffixEnd: Integer): string;
var
  I, Dots: Integer;
begin
  Result := Copy(FText, AStart, ACoreEnd - AStart);
  Dots := 0;
  for I := 1 to Length(Result) do
    if Result[I] = '.' then
      Inc(Dots);
  for I := Dots to 1 do
    Result := Result + '.0';
  Result := Result + Copy(FText, ACoreEnd, ASuffixEnd - ACoreEnd);
end;

function Coerce(const AVersion: string; const AOptions: TSemverOptions;
  out ASemver: TSemver): Boolean;
var
  Coercer: TVersionCoercer;
  I, CoreEnd, SuffixEnd, Finish: Integer;
  Best, BestCoreEnd, BestSuffixEnd, BestFinish: Integer;
begin
  Coercer := Default(TVersionCoercer);
  Coercer.FText := AVersion;
  Best := 0;
  BestCoreEnd := 0;
  BestSuffixEnd := 0;
  BestFinish := 0;
  I := 1;
  while I <= Length(AVersion) do
  begin
    if not IsDigit(AVersion[I]) then
    begin
      Inc(I);
      Continue;
    end;
    { From the right, "1.2.3.4" is 2.3.4: the first of the versions that end
      where the last one does. }
    if Coercer.ReadAt(I, AOptions.IncludePrerelease, CoreEnd, SuffixEnd,
      Finish) and (Finish <> BestFinish) then
    begin
      Best := I;
      BestCoreEnd := CoreEnd;
      BestSuffixEnd := SuffixEnd;
      BestFinish := Finish;
      if not AOptions.RTL or (Finish > Length(AVersion)) then
        Break;
    end;
    while IsDigit(CharAt(AVersion, I)) do
      Inc(I);
  end;
  Result := (Best > 0) and ParseSemver(
    Coercer.Version(Best, BestCoreEnd, BestSuffixEnd), AOptions, ASemver);
end;

function ComparatorToString(const AComparator: TSemverComparator): string;
begin
  if AComparator.IsAny then
    Result := ''
  else
    Result := AComparator.Operator + AComparator.Semver.Version;
end;

{ Take an operator such as ">=" off the start of the text. }
function TakeOperator(var AText: string): string;
begin
  Result := '';
  if CharAt(AText, 1) in ['<', '>'] then
    Result := AText[1];
  if CharAt(AText, Length(Result) + 1) = '=' then
    Result := Result + '=';
  Delete(AText, 1, Length(Result));
end;

function ParseComparator(const AComparator: string;
  const AOptions: TSemverOptions): TSemverComparator;
var
  Working: string;
begin
  Working := CollapseWhitespace(AComparator);
  Result := Default(TSemverComparator);
  if Working = '' then
  begin
    Result.IsAny := True;
    Exit;
  end;

  Result.Operator := TakeOperator(Working);
  if CharAt(Working, 1) = ' ' then
    Delete(Working, 1, 1);
  Result.Semver := MustParseSemver(Working, AOptions);
  if Result.Operator = '=' then
    Result.Operator := '';
  Result.Value := ComparatorToString(Result);
end;

function IsAnyComparator(const AComparator: TSemverComparator): Boolean;
begin
  Result := AComparator.IsAny or (AComparator.Value = '');
end;

{ Reading a range follows classes/range.js of node-semver step by
  step, on text, because a later step reads what an earlier one wrote. }

function Successor(const AComponent: string): string;
begin
  Result := IntToStr(ValidateNumericComponent(AComponent) + 1);
end;

function ZeroSuffix(const AOptions: TSemverOptions): string;
begin
  if AOptions.IncludePrerelease then
    Result := '-0'
  else
    Result := '';
end;

{ "1.2.3+build" and "1.2.3" mean the same in a range. }
function StripBuilds(const ARange: string): string;
var
  I, Finish: Integer;
begin
  Result := ARange;
  I := 1;
  while I <= Length(Result) do
  begin
    Finish := BuildEnd(Result, I, MaxInt);
    if Finish > I then
      Delete(Result, I, Finish - I)
    else
      Inc(I);
  end;
end;

{ "1.2 - 3.4.5" becomes ">=1.2.0 <=3.4.5". Anything else stays. }
function ExpandHyphenRange(const ARange: string;
  const AOptions: TSemverOptions): string;
const
  Separator = ' - ';
var
  LowParts, HighParts: TVersionParts;
  LowText, HighText: string;
  Index: Integer;
begin
  Index := Pos(Separator, ARange);
  if Index = 0 then
    Exit(ARange);
  LowText := Copy(ARange, 1, Index - 1);
  HighText := Copy(ARange, Index + Length(Separator), MaxInt);
  { A removed build can leave a space at either end. }
  if CharAt(LowText, 1) = ' ' then
    Delete(LowText, 1, 1);
  if CharAt(HighText, Length(HighText)) = ' ' then
    SetLength(HighText, Length(HighText) - 1);
  if not MatchVersion(LowText, False, AOptions.Loose, LowParts)
    or not MatchVersion(HighText, False, AOptions.Loose, HighParts) then
    Exit(ARange);

  if IsWildcardIdentifier(LowParts.Major) then
    LowText := ''
  else if IsWildcardIdentifier(LowParts.Minor) then
    LowText := '>=' + LowParts.Major + '.0.0' + ZeroSuffix(AOptions)
  else if IsWildcardIdentifier(LowParts.Patch) then
    LowText := '>=' + LowParts.Major + '.' + LowParts.Minor + '.0' + ZeroSuffix(AOptions)
  else if LowParts.Prerelease <> '' then
    LowText := '>=' + LowText
  else
    LowText := '>=' + LowText + ZeroSuffix(AOptions);

  if IsWildcardIdentifier(HighParts.Major) then
    HighText := ''
  else if IsWildcardIdentifier(HighParts.Minor) then
    HighText := '<' + Successor(HighParts.Major) + '.0.0-0'
  else if IsWildcardIdentifier(HighParts.Patch) then
    HighText := '<' + HighParts.Major + '.' + Successor(HighParts.Minor) + '.0-0'
  else if HighParts.Prerelease <> '' then
    HighText := '<=' + HighParts.Major + '.' + HighParts.Minor + '.' + HighParts.Patch
      + '-' + HighParts.Prerelease
  else if AOptions.IncludePrerelease then
    HighText := '<' + HighParts.Major + '.' + HighParts.Minor + '.'
      + Successor(HighParts.Patch) + '-0'
  else
    HighText := '<=' + HighText;
  Result := Trim(LowText + ' ' + HighText);
end;

{ The index after the version or x-range at AStart, which starts with a digit
  or a wildcard. Unlike MatchVersion, text can follow. }
function VersionEnd(const AText: string; const AStart: Integer): Integer;
var
  I, Finish, NameStart: Integer;
  IsLoose: Boolean;

  { A loose full version comes first, then a strict x-range. }
  function ComponentEnd(const AIndex: Integer): Integer;
  begin
    if not IsLoose and IsWildcardChar(CharAt(AText, AIndex)) then
      Result := AIndex + 1
    else
      Result := NumberEnd(AText, AIndex, IsLoose);
  end;

begin
  for IsLoose := True downto False do
  begin
    Result := ComponentEnd(AStart);
    I := 1;
    while (Result > AStart) and (I < 3) and (CharAt(AText, Result) = '.') do
    begin
      Finish := ComponentEnd(Result + 1);
      if Finish = Result + 1 then
        Break;
      Result := Finish;
      Inc(I);
    end;
    if I = 3 then
      Exit(BuildEnd(AText, PrereleaseEnd(AText, Result, IsLoose, NameStart)));
  end;
end;

{ "> 1.2.3 < 2" becomes ">1.2.3 <2". }
function JoinOperators(const ARange: string): string;
var
  I, Position: Integer;
begin
  Result := ARange;
  I := 1;
  while I <= Length(Result) do
  begin
    Position := I;
    if CharAt(Result, I) in ['<', '>'] then
      Inc(I)
    else if not (Result[I] in ['v', '=', ' '])
      and not IsDigit(Result[I]) and not IsWildcardChar(Result[I]) then
    begin
      Inc(I);
      Continue;
    end;
    while CharAt(Result, I) in ['v', '=', ' '] do
      Inc(I);
    if not IsDigit(CharAt(Result, I)) and not IsWildcardChar(CharAt(Result, I)) then
      Continue;

    { The space before the operator stays, the one after it goes. }
    if Result[Position] = ' ' then
      Inc(Position);
    if CharAt(Result, Position) in ['<', '>'] then
      Inc(Position);
    if CharAt(Result, Position) = '=' then
      Inc(Position);
    if CharAt(Result, Position) = ' ' then
    begin
      Delete(Result, Position, 1);
      Dec(I);
    end;
    I := VersionEnd(Result, I);
  end;
end;

{ "~1.2.3" becomes ">=1.2.3 <1.3.0-0". }
function ExpandTilde(const AToken: string;
  const AOptions: TSemverOptions): string;
var
  Parts: TVersionParts;
  Text: string;
begin
  Result := AToken;
  if CharAt(AToken, 1) <> '~' then
    Exit;
  Text := Copy(AToken, 2, MaxInt);
  if CharAt(Text, 1) = '>' then
    Delete(Text, 1, 1);
  if not MatchVersion(Text, False, AOptions.Loose, Parts) then
    Exit;

  if IsWildcardIdentifier(Parts.Major) then
    Exit('');
  if IsWildcardIdentifier(Parts.Minor) then
    Exit('>=' + Parts.Major + '.0.0' + ZeroSuffix(AOptions)
      + ' <' + Successor(Parts.Major) + '.0.0-0');
  if IsWildcardIdentifier(Parts.Patch) then
    Result := '>=' + Parts.Major + '.' + Parts.Minor + '.0' + ZeroSuffix(AOptions)
  else
  begin
    Result := '>=' + Parts.Major + '.' + Parts.Minor + '.' + Parts.Patch;
    if Parts.Prerelease <> '' then
      Result := Result + '-' + Parts.Prerelease;
  end;
  Result := Result + ' <' + Parts.Major + '.' + Successor(Parts.Minor) + '.0-0';
end;

{ "^1.2.3" becomes ">=1.2.3 <2.0.0-0". }
function ExpandCaret(const AToken: string;
  const AOptions: TSemverOptions): string;
var
  Parts: TVersionParts;
begin
  Result := AToken;
  if (CharAt(AToken, 1) <> '^')
    or not MatchVersion(Copy(AToken, 2, MaxInt), False, AOptions.Loose, Parts) then
    Exit;

  if IsWildcardIdentifier(Parts.Major) then
    Exit('');
  if IsWildcardIdentifier(Parts.Minor) then
    Result := '>=' + Parts.Major + '.0.0' + ZeroSuffix(AOptions)
  else if IsWildcardIdentifier(Parts.Patch) then
    Result := '>=' + Parts.Major + '.' + Parts.Minor + '.0' + ZeroSuffix(AOptions)
  else
  begin
    Result := '>=' + Parts.Major + '.' + Parts.Minor + '.' + Parts.Patch;
    if Parts.Prerelease <> '' then
      Result := Result + '-' + Parts.Prerelease;
  end;

  if (Parts.Major <> '0') or IsWildcardIdentifier(Parts.Minor) then
    Result := Result + ' <' + Successor(Parts.Major) + '.0.0-0'
  else if (Parts.Minor <> '0') or IsWildcardIdentifier(Parts.Patch) then
    Result := Result + ' <0.' + Successor(Parts.Minor) + '.0-0'
  else
    Result := Result + ' <0.0.' + Successor(Parts.Patch) + '-0';
end;

{ "1.x" becomes ">=1.0.0 <2.0.0-0", and ">1.2" becomes ">=1.3.0". }
function ExpandXRange(const AToken: string;
  const AOptions: TSemverOptions): string;
var
  Parts: TVersionParts;
  Operator, Text: string;
begin
  Result := AToken;
  Text := AToken;
  Operator := TakeOperator(Text);
  if not MatchVersion(Text, False, AOptions.Loose, Parts) then
    Exit;
  { A number after a wildcard, as in "1.x.3", is no x-range. }
  if IsWildcardIdentifier(Parts.Major) and not IsWildcardIdentifier(Parts.Minor)
    or IsWildcardIdentifier(Parts.Minor) and not IsWildcardIdentifier(Parts.Patch) then
    Exit;

  if IsWildcardIdentifier(Parts.Major) then
  begin
    { No version is above or below every version. }
    if (Operator = '>') or (Operator = '<') then
      Exit(NULL_COMPARATOR);
    Exit('');
  end;
  if not IsWildcardIdentifier(Parts.Patch) then
    Exit;

  if (Operator = '') or (Operator = '=') then
  begin
    if IsWildcardIdentifier(Parts.Minor) then
      Exit('>=' + Parts.Major + '.0.0' + ZeroSuffix(AOptions)
        + ' <' + Successor(Parts.Major) + '.0.0-0');
    Exit('>=' + Parts.Major + '.' + Parts.Minor + '.0' + ZeroSuffix(AOptions)
      + ' <' + Parts.Major + '.' + Successor(Parts.Minor) + '.0-0');
  end;

  { Above "1.2" starts at 1.3.0, and up to "1.2" ends there. }
  if (Operator = '>') or (Operator = '<=') then
  begin
    if IsWildcardIdentifier(Parts.Minor) then
      Parts.Major := Successor(Parts.Major)
    else
      Parts.Minor := Successor(Parts.Minor);
    if Operator = '>' then
      Operator := '>='
    else
      Operator := '<';
  end;
  if IsWildcardIdentifier(Parts.Minor) then
    Parts.Minor := '0';
  Result := Operator + Parts.Major + '.' + Parts.Minor + '.0';
  if Operator = '<' then
    Result := Result + '-0'
  else
    Result := Result + ZeroSuffix(AOptions);
end;

{ node-semver drops the first star left over, so "1.2.3*" is "1.2.3". }
function StripStar(const AToken: string): string;
var
  Start, Star: Integer;
begin
  Result := AToken;
  Star := Pos('*', AToken);
  if Star = 0 then
    Exit;
  Start := Star;
  if CharAt(AToken, Start - 1) = '=' then
    Dec(Start);
  if CharAt(AToken, Start - 1) in ['<', '>'] then
    Dec(Start);
  Delete(Result, Start, Star - Start + 1);
end;

{ Expanding one token can give two. An "any version" between two comparators is dropped, as node-semver drops it.
  That matters in loose mode, where the comparators can turn out invalid. }
function ExpandTokens(const ATokens: TSemverStringArray;
  const AOptions: TSemverOptions): TSemverStringArray;
var
  Token, Comparator: string;
begin
  Result := nil;
  for Token in ATokens do
    for Comparator in SplitByChar(StripStar(ExpandXRange(
      ExpandTilde(ExpandCaret(Token, AOptions), AOptions), AOptions)), ' ') do
    begin
      if (High(Result) < 1) or (Result[High(Result)] <> '') then
        SetLength(Result, Length(Result) + 1);
      Result[High(Result)] := Comparator;
    end;
end;

function HasComparator(const ASet: TSemverComparatorArray;
  const AValue: string): Boolean;
var
  I: Integer;
begin
  for I := 0 to High(ASet) do
    if ASet[I].Value = AValue then
      Exit(True);
  Result := False;
end;

{ Loose mode drops text that is no comparator, and keeps one whose number is
  too large, which is an error. }
function LooksLikeComparator(const AToken: string): Boolean;
var
  Text: string;
  Parts: TVersionParts;
begin
  Text := AToken;
  TakeOperator(Text);
  Result := (AToken = '') or MatchVersion(Text, True, True, Parts);
end;

{ Removes one space after each `~` or `~>`, and the `>` with it. }
function JoinTildes(const ARange: string): string;
var
  I, Space: Integer;
begin
  Result := ARange;
  for I := 1 to Length(ARange) do
  begin
    if CharAt(Result, I) <> '~' then
      Continue;
    Space := I + 1;
    if CharAt(Result, Space) = '>' then
      Inc(Space);
    if CharAt(Result, Space) = ' ' then
      Delete(Result, I + 1, Space - I);
  end;
end;

{ An empty result means that loose mode dropped every comparator. }
function ParseRangeSet(const ARangePart: string;
  const AOptions: TSemverOptions): TSemverComparatorArray;
var
  Range, Token: string;
  Comparator: TSemverComparator;
  HasAny: Boolean;
begin
  Range := JoinOperators(ExpandHyphenRange(StripBuilds(ARangePart), AOptions));
  Range := StringReplace(JoinTildes(Range), '^ ', '^', [rfReplaceAll]);

  Result := nil;
  HasAny := False;
  for Token in ExpandTokens(SplitByChar(Range, ' '), AOptions) do
  begin
    if AOptions.Loose and not LooksLikeComparator(Token) then
      Continue;
    if (Token = '') or (Token = '>=0.0.0' + ZeroSuffix(AOptions)) then
    begin
      HasAny := True;
      Continue;
    end;
    Comparator := ParseComparator(Token, AOptions);
    if HasComparator(Result, Comparator.Value) then
      Continue;
    SetLength(Result, Length(Result) + 1);
    Result[High(Result)] := Comparator;
  end;

  if HasComparator(Result, NULL_COMPARATOR) then
  begin
    Result[0] := ParseComparator(NULL_COMPARATOR, AOptions);
    SetLength(Result, 1);
  end
  else if HasAny and (Length(Result) = 0) then
  begin
    SetLength(Result, 1);
    Result[0] := ParseComparator('', AOptions);
  end;
end;

{ One alternative that accepts everything stands for the whole range, and one
  that accepts nothing counts only when there is no other. }
function ReduceSets(const ASets: TSemverComparatorSets): TSemverComparatorSets;
var
  I: Integer;
begin
  Result := nil;
  for I := 0 to High(ASets) do
    if ASets[I][0].Value <> NULL_COMPARATOR then
    begin
      if ASets[I][0].IsAny then
        Exit(Copy(ASets, I, 1));
      SetLength(Result, Length(Result) + 1);
      Result[High(Result)] := ASets[I];
    end;
  if Length(Result) = 0 then
    Result := Copy(ASets, 0, 1);
end;

function RangeToString(const ARange: TSemverRange): string;
var
  I, J: Integer;
begin
  if ARange.Formatted <> '' then
    Exit(ARange.Formatted);

  Result := '';
  for I := 0 to High(ARange.SetOfComparators) do
  begin
    if I > 0 then
      Result := Result + '||';
    for J := 0 to High(ARange.SetOfComparators[I]) do
    begin
      if J > 0 then
        Result := Result + ' ';
      Result := Result + ComparatorToString(ARange.SetOfComparators[I][J]);
    end;
  end;
end;

function ParseRange(const ARange: string; const AOptions: TSemverOptions;
  out AParsedRange: TSemverRange): Boolean;
var
  Part: string;
  Comparators: TSemverComparatorArray;
  Sets: TSemverComparatorSets;
begin
  AParsedRange := Default(TSemverRange);
  try
    AParsedRange.Options := AOptions;
    AParsedRange.Raw := CollapseWhitespace(ARange);
    Sets := nil;
    for Part in SplitByString(AParsedRange.Raw, '||') do
    begin
      Comparators := ParseRangeSet(CollapseWhitespace(Part), AOptions);
      if Length(Comparators) = 0 then
        Continue;
      SetLength(Sets, Length(Sets) + 1);
      Sets[High(Sets)] := Comparators;
    end;
    AParsedRange.SetOfComparators := ReduceSets(Sets);
    AParsedRange.Formatted := RangeToString(AParsedRange);
    Result := Length(AParsedRange.SetOfComparators) > 0;
  except
    on ESemverError do
      Result := False;
  end;
end;

function MustParseRange(const ARange: string;
  const AOptions: TSemverOptions): TSemverRange;
begin
  if not ParseRange(ARange, AOptions, Result) then
    raise ESemverTypeError.Create('Invalid SemVer Range: ' + ARange);
end;

function ValidRange(const ARange: string;
  const AOptions: TSemverOptions): string;
var
  ParsedRange: TSemverRange;
begin
  if ParseRange(ARange, AOptions, ParsedRange) then
  begin
    Result := RangeToString(ParsedRange);
    if Result = '' then
      Result := '*';
  end
  else
    Result := '';
end;

function ComparatorTest(const AComparator: TSemverComparator;
  const AVersion: TSemver): Boolean;
var
  Comparison: Integer;
begin
  if AComparator.IsAny then
    Exit(True);
  Comparison := CompareSemverValues(AVersion, AComparator.Semver);
  case Comparison of
    -1: Result := StartsWith(AComparator.Operator, '<');
    1: Result := StartsWith(AComparator.Operator, '>');
  else
    Result := (AComparator.Operator = '') or
      EndsWith(AComparator.Operator, '=');
  end;
end;

function ComparatorIntersects(const ALeft, ARight: TSemverComparator;
  const AOptions: TSemverOptions): Boolean;
var
  LeftComparator, RightComparator: TSemverComparator;
begin
  LeftComparator := ALeft;
  RightComparator := ARight;

  if LeftComparator.Operator = '' then
  begin
    if LeftComparator.Value = '' then
      Exit(True);
    Exit(Satisfies(LeftComparator.Semver.Version,
      ComparatorToString(RightComparator), AOptions));
  end;

  if RightComparator.Operator = '' then
  begin
    if RightComparator.Value = '' then
      Exit(True);
    Exit(Satisfies(RightComparator.Semver.Version,
      ComparatorToString(LeftComparator), AOptions));
  end;

  if AOptions.IncludePrerelease and
    ((LeftComparator.Value = NULL_COMPARATOR) or (RightComparator.Value = NULL_COMPARATOR)) then
    Exit(False);
  if (not AOptions.IncludePrerelease) and
    (StartsWith(LeftComparator.Value, '<0.0.0') or StartsWith(RightComparator.Value, '<0.0.0')) then
    Exit(False);

  if StartsWith(LeftComparator.Operator, '>') and StartsWith(RightComparator.Operator, '>') then
    Exit(True);
  if StartsWith(LeftComparator.Operator, '<') and StartsWith(RightComparator.Operator, '<') then
    Exit(True);
  if (LeftComparator.Semver.Version = RightComparator.Semver.Version) and
    (Pos('=', LeftComparator.Operator) > 0) and (Pos('=', RightComparator.Operator) > 0) then
    Exit(True);
  if (CompareSemverValues(LeftComparator.Semver, RightComparator.Semver) < 0) and
    StartsWith(LeftComparator.Operator, '>') and StartsWith(RightComparator.Operator, '<') then
    Exit(True);
  if (CompareSemverValues(LeftComparator.Semver, RightComparator.Semver) > 0) and
    StartsWith(LeftComparator.Operator, '<') and StartsWith(RightComparator.Operator, '>') then
    Exit(True);
  Result := False;
end;

function TestComparatorSet(const ASet: TSemverComparatorArray;
  const AVersion: TSemver; const AOptions: TSemverOptions): Boolean;
var
  I: Integer;
  Allowed: TSemver;
begin
  for I := 0 to High(ASet) do
    if not ComparatorTest(ASet[I], AVersion) then
      Exit(False);

  if (Length(AVersion.Prerelease) > 0) and not AOptions.IncludePrerelease then
  begin
    for I := 0 to High(ASet) do
    begin
      if ASet[I].IsAny then
        Continue;
      if Length(ASet[I].Semver.Prerelease) > 0 then
      begin
        Allowed := ASet[I].Semver;
        if (Allowed.Major = AVersion.Major) and
          (Allowed.Minor = AVersion.Minor) and
          (Allowed.Patch = AVersion.Patch) then
          Exit(True);
      end;
    end;
    Exit(False);
  end;

  Result := True;
end;

function Satisfies(const AVersion, ARange: string;
  const AOptions: TSemverOptions): Boolean;
var
  ParsedRange: TSemverRange;
  ParsedVersion: TSemver;
  I: Integer;
begin
  if not ParseRange(ARange, AOptions, ParsedRange) then
    Exit(False);
  if not ParseSemver(AVersion, AOptions, ParsedVersion) then
    Exit(False);
  for I := 0 to High(ParsedRange.SetOfComparators) do
    if TestComparatorSet(ParsedRange.SetOfComparators[I], ParsedVersion, AOptions) then
      Exit(True);
  Result := False;
end;

function IsSatisfiableComparatorSet(const ASet: TSemverComparatorArray;
  const AOptions: TSemverOptions): Boolean;
var
  I, J: Integer;
begin
  for I := 0 to High(ASet) do
    for J := I + 1 to High(ASet) do
      if not ComparatorIntersects(ASet[I], ASet[J], AOptions) then
        Exit(False);
  Result := True;
end;

function RangeIntersects(const ALeft, ARight: string;
  const AOptions: TSemverOptions): Boolean;
var
  LeftRange, RightRange: TSemverRange;
  I, J, K, L: Integer;
  IntersectsAll: Boolean;
begin
  LeftRange := MustParseRange(ALeft, AOptions);
  RightRange := MustParseRange(ARight, AOptions);

  for I := 0 to High(LeftRange.SetOfComparators) do
    if IsSatisfiableComparatorSet(LeftRange.SetOfComparators[I], AOptions) then
      for J := 0 to High(RightRange.SetOfComparators) do
        if IsSatisfiableComparatorSet(RightRange.SetOfComparators[J], AOptions) then
        begin
          IntersectsAll := True;
          for K := 0 to High(LeftRange.SetOfComparators[I]) do
            for L := 0 to High(RightRange.SetOfComparators[J]) do
              if not ComparatorIntersects(LeftRange.SetOfComparators[I][K],
                RightRange.SetOfComparators[J][L], AOptions) then
              begin
                IntersectsAll := False;
                Break;
              end;
          if IntersectsAll then
            Exit(True);
        end;
  Result := False;
end;

function MaxSatisfying(const AVersions: array of string; const ARange: string;
  const AOptions: TSemverOptions): string;
var
  ParsedRange: TSemverRange;
  I: Integer;
  MaxVersion, Current: string;
begin
  if not ParseRange(ARange, AOptions, ParsedRange) then
    Exit('');
  MaxVersion := '';
  for I := Low(AVersions) to High(AVersions) do
  begin
    Current := AVersions[I];
    if Satisfies(Current, ARange, AOptions) then
      if (MaxVersion = '') or (Compare(Current, MaxVersion, AOptions) > 0) then
        MaxVersion := Current;
  end;
  Result := MaxVersion;
end;

function MinSatisfying(const AVersions: array of string; const ARange: string;
  const AOptions: TSemverOptions): string;
var
  ParsedRange: TSemverRange;
  I: Integer;
  MinValue, Current: string;
begin
  if not ParseRange(ARange, AOptions, ParsedRange) then
    Exit('');
  MinValue := '';
  for I := Low(AVersions) to High(AVersions) do
  begin
    Current := AVersions[I];
    if Satisfies(Current, ARange, AOptions) then
      if (MinValue = '') or (Compare(Current, MinValue, AOptions) < 0) then
        MinValue := Current;
  end;
  Result := MinValue;
end;

function MinVersion(const ARange: string;
  const AOptions: TSemverOptions): string;
var
  ParsedRange: TSemverRange;
  Comparators: TSemverComparatorArray;
  Comparator: TSemverComparator;
  Candidate, SetMin, Lowest: TSemver;
  HasSetMin, HasLowest: Boolean;
begin
  ParsedRange := MustParseRange(ARange, AOptions);
  if Satisfies('0.0.0', ARange, AOptions) then
    Exit('0.0.0');
  if Satisfies('0.0.0-0', ARange, AOptions) then
    Exit('0.0.0-0');

  HasLowest := False;
  for Comparators in ParsedRange.SetOfComparators do
  begin
    HasSetMin := False;
    for Comparator in Comparators do
    begin
      if Comparator.IsAny or StartsWith(Comparator.Operator, '<') then
        Continue;
      Candidate := Comparator.Semver;
      if Comparator.Operator = '>' then
      begin
        { The next version: a higher patch, or one more identifier. }
        if Length(Candidate.Prerelease) = 0 then
          Inc(Candidate.Patch)
        else
        begin
          SetLength(Candidate.Prerelease, Length(Candidate.Prerelease) + 1);
          Candidate.Prerelease[High(Candidate.Prerelease)].Kind := sikNumeric;
          Candidate.Prerelease[High(Candidate.Prerelease)].NumericValue := 0;
          Candidate.Prerelease[High(Candidate.Prerelease)].TextValue := '0';
        end;
        Candidate.Version := NormalizeVersion(Candidate);
      end;
      if not HasSetMin or (CompareSemverValues(Candidate, SetMin) > 0) then
        SetMin := Candidate;
      HasSetMin := True;
    end;
    if HasSetMin and (not HasLowest or
      (CompareSemverValues(SetMin, Lowest) < 0)) then
      Lowest := SetMin;
    HasLowest := HasLowest or HasSetMin;
  end;

  if HasLowest then
    for Comparators in ParsedRange.SetOfComparators do
      if TestComparatorSet(Comparators, Lowest, AOptions) then
        Exit(Lowest.Version);
  Result := '';
end;

function Outside(const AVersion, ARange, AHilo: string;
  const AOptions: TSemverOptions): Boolean;
var
  ParsedRange: TSemverRange;
  ParsedVersion: TSemver;
  I, J: Integer;
  HighComparator, LowComparator, ComparatorValue: TSemverComparator;
  GreaterComparator, GreaterEqualComparator: string;

  { Compare in the asked direction: for '<' the order is reversed, so the
    "high" comparator is the lowest one and "less" means higher. }
  function CompareTowards(const ALeft, ARight: TSemver): Integer;
  begin
    Result := CompareSemverValues(ALeft, ARight);
    if AHilo = '<' then
      Result := -Result;
  end;

begin
  ParsedVersion := MustParseSemver(AVersion, AOptions);
  ParsedRange := MustParseRange(ARange, AOptions);
  if AHilo = '>' then
  begin
    GreaterComparator := '>';
    GreaterEqualComparator := '>=';
  end
  else if AHilo = '<' then
  begin
    GreaterComparator := '<';
    GreaterEqualComparator := '<=';
  end
  else
    raise ESemverTypeError.Create('Must provide a hilo val of "<" or ">"');

  if Satisfies(AVersion, ARange, AOptions) then
    Exit(False);

  for I := 0 to High(ParsedRange.SetOfComparators) do
  begin
    for J := 0 to High(ParsedRange.SetOfComparators[I]) do
    begin
      ComparatorValue := ParsedRange.SetOfComparators[I][J];
      if ComparatorValue.IsAny then
      begin
        ComparatorValue.IsAny := False;
        ComparatorValue.Operator := '>=';
        ComparatorValue.Semver := MustParseSemver('0.0.0', AOptions);
      end;
      if J = 0 then
      begin
        HighComparator := ComparatorValue;
        LowComparator := ComparatorValue;
      end
      else if CompareTowards(ComparatorValue.Semver,
        HighComparator.Semver) > 0 then
        HighComparator := ComparatorValue
      else if CompareTowards(ComparatorValue.Semver,
        LowComparator.Semver) < 0 then
        LowComparator := ComparatorValue;
    end;

    if (HighComparator.Operator = GreaterComparator) or
      (HighComparator.Operator = GreaterEqualComparator) then
      Exit(False);
    if ((LowComparator.Operator = '') or (LowComparator.Operator = GreaterComparator)) and
      (CompareTowards(ParsedVersion, LowComparator.Semver) <= 0) then
      Exit(False)
    else if (LowComparator.Operator = GreaterEqualComparator) and
      (CompareTowards(ParsedVersion, LowComparator.Semver) < 0) then
      Exit(False);
  end;
  Result := True;
end;

function GreaterThanRange(const AVersion, ARange: string;
  const AOptions: TSemverOptions): Boolean;
begin
  Result := Outside(AVersion, ARange, '>', AOptions);
end;

function LessThanRange(const AVersion, ARange: string;
  const AOptions: TSemverOptions): Boolean;
begin
  Result := Outside(AVersion, ARange, '<', AOptions);
end;

function SimplifyRange(const AVersions: array of string; const ARange: string;
  const AOptions: TSemverOptions): string;
var
  MatchingRanges: array of record
    MinValue: string;
    MaxValue: string;
  end;
  SortedVersions: TSemverStringArray;
  I, First, Last, Middle, RangeCount: Integer;
  FirstValue, PreviousValue, CurrentValue, Simplified, OriginalValue: string;
begin
  SetLength(SortedVersions, Length(AVersions));
  for I := 0 to High(AVersions) do
  begin
    { Versions that compare equal keep their order. }
    First := 0;
    Last := I;
    while First < Last do
    begin
      Middle := (First + Last) div 2;
      if Compare(SortedVersions[Middle], AVersions[I], AOptions) <= 0 then
        First := Middle + 1
      else
        Last := Middle;
    end;
    for Last := I downto First + 1 do
      SortedVersions[Last] := SortedVersions[Last - 1];
    SortedVersions[First] := AVersions[I];
  end;

  FirstValue := '';
  PreviousValue := '';
  RangeCount := 0;
  for I := 0 to High(SortedVersions) do
  begin
    CurrentValue := SortedVersions[I];
    if Satisfies(CurrentValue, ARange, AOptions) then
    begin
      PreviousValue := CurrentValue;
      if FirstValue = '' then
        FirstValue := CurrentValue;
    end
    else if PreviousValue <> '' then
    begin
      SetLength(MatchingRanges, RangeCount + 1);
      MatchingRanges[RangeCount].MinValue := FirstValue;
      MatchingRanges[RangeCount].MaxValue := PreviousValue;
      Inc(RangeCount);
      PreviousValue := '';
      FirstValue := '';
    end;
  end;

  if FirstValue <> '' then
  begin
    SetLength(MatchingRanges, RangeCount + 1);
    MatchingRanges[RangeCount].MinValue := FirstValue;
    MatchingRanges[RangeCount].MaxValue := '';
    Inc(RangeCount);
  end;

  Simplified := '';
  for I := 0 to RangeCount - 1 do
  begin
    if Simplified <> '' then
      Simplified := Simplified + ' || ';
    if MatchingRanges[I].MinValue = MatchingRanges[I].MaxValue then
      Simplified := Simplified + MatchingRanges[I].MinValue
    else if (MatchingRanges[I].MaxValue = '') and
      (MatchingRanges[I].MinValue = SortedVersions[0]) then
      Simplified := Simplified + '*'
    else if MatchingRanges[I].MaxValue = '' then
      Simplified := Simplified + '>=' + MatchingRanges[I].MinValue
    else if MatchingRanges[I].MinValue = SortedVersions[0] then
      Simplified := Simplified + '<=' + MatchingRanges[I].MaxValue
    else
      Simplified := Simplified + MatchingRanges[I].MinValue + ' - ' +
        MatchingRanges[I].MaxValue;
  end;

  OriginalValue := ARange;
  if Length(Simplified) < Length(OriginalValue) then
    Result := Simplified
  else
    Result := OriginalValue;
end;

function ToComparators(const ARange: string;
  const AOptions: TSemverOptions): TSemverStringMatrix;
var
  ParsedRange: TSemverRange;
  I, J: Integer;
  ValueText: string;
begin
  ParsedRange := MustParseRange(ARange, AOptions);
  SetLength(Result, Length(ParsedRange.SetOfComparators));
  for I := 0 to High(ParsedRange.SetOfComparators) do
  begin
    SetLength(Result[I], Length(ParsedRange.SetOfComparators[I]));
    for J := 0 to High(ParsedRange.SetOfComparators[I]) do
    begin
      ValueText := ComparatorToString(ParsedRange.SetOfComparators[I][J]);
      Result[I][J] := Trim(ValueText);
    end;
  end;
end;

{ Of two lower bounds, whether the second is the stricter one. }
function IsHigherLowerBound(const ACurrent, AOther: TSemverComparator): Boolean;
var
  Comparison: Integer;
begin
  Comparison := CompareSemverValues(AOther.Semver, ACurrent.Semver);
  Result := (Comparison > 0) or ((Comparison = 0) and
    (AOther.Operator = '>') and (ACurrent.Operator = '>='));
end;

{ Of two upper bounds, whether the second is the stricter one. }
function IsLowerUpperBound(const ACurrent, AOther: TSemverComparator): Boolean;
var
  Comparison: Integer;
begin
  Comparison := CompareSemverValues(AOther.Semver, ACurrent.Semver);
  Result := (Comparison < 0) or ((Comparison = 0) and
    (AOther.Operator = '<') and (ACurrent.Operator = '<='));
end;

function IsLowerBound(const AComparator: TSemverComparator): Boolean;
begin
  Result := (AComparator.Operator = '>') or (AComparator.Operator = '>=');
end;

function IsUpperBound(const AComparator: TSemverComparator): Boolean;
begin
  Result := (AComparator.Operator = '<') or (AComparator.Operator = '<=');
end;

type
  TSubsetResult = (srSubset, srNotSubset, srNoVersions);

{ Whether one alternative lies within another, by the rules at the top of
  node-semver's ranges/subset.js. }
function SimpleSubset(const ASubSet, ADomainSet: TSemverComparatorArray;
  const AOptions: TSemverOptions): TSubsetResult;
var
  SubSet, DomainSet: TSemverComparatorArray;
  Exact, Lower, Upper, Comparator: TSemverComparator;
  HasExact, HasLower, HasUpper, HasDomainLower, HasDomainUpper: Boolean;
  LowerNeedsPrerelease, UpperNeedsPrerelease, SameVersion: Boolean;
  Comparison: Integer;

  function EveryVersion: TSemverComparatorArray;
  begin
    SetLength(Result, 1);
    Result[0] := ParseComparator('>=0.0.0' + ZeroSuffix(AOptions), AOptions);
  end;

  function OffersPrerelease(const AOffer, ABound: TSemverComparator): Boolean;
  begin
    Result := (Length(AOffer.Semver.Prerelease) > 0) and
      (CompareSemverMain(AOffer.Semver, ABound.Semver) = 0);
  end;

begin
  SubSet := ASubSet;
  DomainSet := ADomainSet;
  if IsAnyComparator(SubSet[0]) then
  begin
    if IsAnyComparator(DomainSet[0]) then
      Exit(srSubset);
    SubSet := EveryVersion;
  end;
  if IsAnyComparator(DomainSet[0]) then
  begin
    if AOptions.IncludePrerelease then
      Exit(srSubset);
    DomainSet := EveryVersion;
  end;

  HasExact := False;
  HasLower := False;
  HasUpper := False;
  for Comparator in SubSet do
    if IsLowerBound(Comparator) then
    begin
      if not HasLower or IsHigherLowerBound(Lower, Comparator) then
        Lower := Comparator;
      HasLower := True;
    end
    else if IsUpperBound(Comparator) then
    begin
      if not HasUpper or IsLowerUpperBound(Upper, Comparator) then
        Upper := Comparator;
      HasUpper := True;
    end
    else
    begin
      if HasExact then
        Exit(srNoVersions);
      Exact := Comparator;
      HasExact := True;
    end;

  SameVersion := False;
  if HasLower and HasUpper then
  begin
    Comparison := CompareSemverValues(Lower.Semver, Upper.Semver);
    SameVersion := Comparison = 0;
    if (Comparison > 0) or (SameVersion and
      ((Lower.Operator <> '>=') or (Upper.Operator <> '<='))) then
      Exit(srNoVersions);
  end;

  if HasExact then
  begin
    if (HasLower and not Satisfies(Exact.Value, Lower.Value, AOptions)) or
      (HasUpper and not Satisfies(Exact.Value, Upper.Value, AOptions)) then
      Exit(srNoVersions);
    for Comparator in DomainSet do
      if not Satisfies(Exact.Value, Comparator.Value, AOptions) then
        Exit(srNotSubset);
    Exit(srSubset);
  end;

  { A bound that is a prerelease lets in prereleases of its version. The other
    side has to do so too. "<1.2.3-0" lets in none. }
  LowerNeedsPrerelease := HasLower and not AOptions.IncludePrerelease and
    (Length(Lower.Semver.Prerelease) > 0);
  UpperNeedsPrerelease := HasUpper and not AOptions.IncludePrerelease and
    (Length(Upper.Semver.Prerelease) > 0) and not ((Upper.Operator = '<') and
    (JoinIdentifierArray(Upper.Semver.Prerelease, '.') = '0'));
  HasDomainLower := False;
  HasDomainUpper := False;
  for Comparator in DomainSet do
  begin
    HasDomainLower := HasDomainLower or IsLowerBound(Comparator);
    HasDomainUpper := HasDomainUpper or IsUpperBound(Comparator);
    if HasLower then
    begin
      if LowerNeedsPrerelease and OffersPrerelease(Comparator, Lower) then
        LowerNeedsPrerelease := False;
      if IsLowerBound(Comparator) then
      begin
        if IsHigherLowerBound(Lower, Comparator) then
          Exit(srNotSubset);
      end
      else if (Lower.Operator = '>=') and
        not ComparatorTest(Comparator, Lower.Semver) then
        Exit(srNotSubset);
    end;
    if HasUpper then
    begin
      if UpperNeedsPrerelease and OffersPrerelease(Comparator, Upper) then
        UpperNeedsPrerelease := False;
      if IsUpperBound(Comparator) then
      begin
        if IsLowerUpperBound(Upper, Comparator) then
          Exit(srNotSubset);
      end
      else if (Upper.Operator = '<=') and
        not ComparatorTest(Comparator, Upper.Semver) then
        Exit(srNotSubset);
    end;
    if (Comparator.Operator = '') and not SameVersion then
      Exit(srNotSubset);
  end;

  { A side without a bound that the other side has. }
  if (HasDomainUpper and not HasUpper) or (HasDomainLower and not HasLower) or
    LowerNeedsPrerelease or UpperNeedsPrerelease then
    Exit(srNotSubset);
  Result := srSubset;
end;

function IsSubset(const ASubRange, ADomainRange: string;
  const AOptions: TSemverOptions): Boolean;
var
  SubRange, DomainRange: TSemverRange;
  I, J: Integer;
  HasVersions, Found: Boolean;
begin
  if ASubRange = ADomainRange then
    Exit(True);

  SubRange := MustParseRange(ASubRange, AOptions);
  DomainRange := MustParseRange(ADomainRange, AOptions);
  { An alternative without versions counts only when no other came before. }
  HasVersions := False;
  for I := 0 to High(SubRange.SetOfComparators) do
  begin
    Found := False;
    for J := 0 to High(DomainRange.SetOfComparators) do
      case SimpleSubset(SubRange.SetOfComparators[I],
        DomainRange.SetOfComparators[J], AOptions) of
        srSubset:
        begin
          HasVersions := True;
          Found := True;
          Break;
        end;
        srNotSubset:
          HasVersions := True;
        srNoVersions:
          ;
      end;
    if not Found and HasVersions then
      Exit(False);
  end;
  Result := True;
end;

end.
