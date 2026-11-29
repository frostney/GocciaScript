unit GlobBraces;

{ Brace expansion of a glob pattern, as minimatch and Node's fs.globSync do
  it: "a{b,c}d" stands for "abd" and "acd", nested sets expand from the
  outermost in, and a brace that is never closed, or has no comma directly
  inside it, is literal. The sandbox's fs.globSync (SandboxGlob) and the
  test262 runner's --filter expand through it. }

{$I Shared.inc}

interface

uses
  SysUtils;

const
  { The messages of EGlobBraceLimit, for a caller that checks the same limits
    before it expands }
  GLOB_TOO_MANY_ALTERNATIVES = 'glob pattern expands to more than %d alternatives';
  GLOB_TOO_LONG = 'glob patterns expand to more than %d characters';

type
  { An expansion past its caller's limits; the message names the limit. }
  EGlobBraceLimit = class(Exception);

  { Called once per expansion step, so the caller can enforce its time and
    instruction limits. }
  TGlobBraceProgress = procedure of object;

  { One or more patterns' expansion. Results[0..Count - 1] are the
    alternatives in order. TotalLength, the characters of every alternative
    so far, is shared by every pattern expanded into the record, and
    MaxTotalLength caps it; MaxAlternatives caps Count. }
  TGlobBraceExpansion = record
    Results: TStringArray;
    Count: Integer;
    TotalLength: Int64;
    MaxAlternatives: Integer;
    MaxTotalLength: Int64;
    Progress: TGlobBraceProgress;
  end;

{ Appends APattern's alternatives to AExpansion. Raises EGlobBraceLimit when
  they would pass its MaxAlternatives or MaxTotalLength, before it holds more
  than MaxAlternatives levels of recursion, each with a prefix and suffix no
  longer than MaxTotalLength. Each level also holds its own pattern, no
  longer than APattern, so a caller bounds Length(APattern) too, reporting
  GLOB_TOO_LONG for it. }
procedure ExpandGlobBraces(const APattern: string;
  var AExpansion: TGlobBraceExpansion);

{ APattern's alternatives, a pattern without a brace set being its own one. }
function GlobBraceAlternatives(const APattern: string;
  const AMaxAlternatives: Integer;
  const AMaxTotalLength: Int64): TStringArray;

implementation

procedure RaiseTooManyAlternatives(const AExpansion: TGlobBraceExpansion);
begin
  raise EGlobBraceLimit.CreateFmt(GLOB_TOO_MANY_ALTERNATIVES,
    [AExpansion.MaxAlternatives]);
end;

{ APending is the number of alternatives the levels above APattern have still
  to expand. Each yields at least one result, as APattern does, so the
  expansion ends with at least Count + APending + 1 results, and the limit is
  known to be passed before the recursion goes deeper. Every level above holds
  a sibling counted in Count or in APending, so the recursion is never deeper
  than MaxAlternatives. }
procedure ExpandFrom(const APattern: string;
  var AExpansion: TGlobBraceExpansion; const APending: Integer);
var
  Closing: array of Integer;
  HasComma: array of Boolean;
  Stack: array of Integer;
  Bounds: array of Integer;
  StackCount, Index, OpenIndex, Part: Integer;
  Prefix, Suffix: string;
begin
  if Assigned(AExpansion.Progress) then
    AExpansion.Progress;
  if AExpansion.Count + APending >= AExpansion.MaxAlternatives then
    RaiseTooManyAlternatives(AExpansion);
  { Pair every brace in one pass: Closing[i] is the index of the brace that
    closes the one at i (0 when nothing does), HasComma[i] whether a comma
    sits directly inside it. }
  Closing := nil;
  HasComma := nil;
  Stack := nil;
  SetLength(Closing, Length(APattern) + 1);
  SetLength(HasComma, Length(APattern) + 1);
  SetLength(Stack, Length(APattern) + 1);
  StackCount := 0;
  for Index := 1 to Length(APattern) do
    case APattern[Index] of
      '{':
        begin
          Stack[StackCount] := Index;
          Inc(StackCount);
        end;
      ',':
        if StackCount > 0 then
          HasComma[Stack[StackCount - 1]] := True;
      '}':
        if StackCount > 0 then
        begin
          Dec(StackCount);
          Closing[Stack[StackCount]] := Index;
        end;
    end;

  // The first closed brace with a comma directly inside expands; a brace
  // that is never closed, or has no comma, is literal.
  for OpenIndex := 1 to Length(APattern) do
  begin
    if (APattern[OpenIndex] <> '{') or (Closing[OpenIndex] = 0) or
       not HasComma[OpenIndex] then
      Continue;
    Bounds := nil;
    SetLength(Bounds, 1);
    Bounds[0] := OpenIndex;
    StackCount := 0;
    for Index := OpenIndex + 1 to Closing[OpenIndex] - 1 do
      case APattern[Index] of
        '{':
          Inc(StackCount);
        '}':
          Dec(StackCount);
        ',':
          if StackCount = 0 then
          begin
            SetLength(Bounds, Length(Bounds) + 1);
            Bounds[High(Bounds)] := Index;
          end;
      end;
    SetLength(Bounds, Length(Bounds) + 1);
    Bounds[High(Bounds)] := Closing[OpenIndex];
    Prefix := Copy(APattern, 1, OpenIndex - 1);
    Suffix := Copy(APattern, Closing[OpenIndex] + 1, MaxInt);
    { Every alternative holds the prefix and the suffix, so a set whose
      first alternative would already pass the length limit stops here. The
      pairing is not needed below this level: released, so the recursion
      keeps only each level's prefix and suffix. }
    if AExpansion.TotalLength + Length(Prefix) + Length(Suffix) >
       AExpansion.MaxTotalLength then
      raise EGlobBraceLimit.CreateFmt(GLOB_TOO_LONG,
        [AExpansion.MaxTotalLength]);
    Closing := nil;
    HasComma := nil;
    Stack := nil;
    for Part := 0 to Length(Bounds) - 2 do
      ExpandFrom(Prefix + Copy(APattern, Bounds[Part] + 1,
        Bounds[Part + 1] - Bounds[Part] - 1) + Suffix, AExpansion,
        APending + Length(Bounds) - 2 - Part);
    Exit;
  end;
  if AExpansion.Count >= AExpansion.MaxAlternatives then
    RaiseTooManyAlternatives(AExpansion);
  Inc(AExpansion.TotalLength, Length(APattern));
  if AExpansion.TotalLength > AExpansion.MaxTotalLength then
    raise EGlobBraceLimit.CreateFmt(GLOB_TOO_LONG,
      [AExpansion.MaxTotalLength]);
  if AExpansion.Count >= Length(AExpansion.Results) then
    SetLength(AExpansion.Results, AExpansion.Count * 2 + 4);
  AExpansion.Results[AExpansion.Count] := APattern;
  Inc(AExpansion.Count);
end;

procedure ExpandGlobBraces(const APattern: string;
  var AExpansion: TGlobBraceExpansion);
begin
  ExpandFrom(APattern, AExpansion, 0);
end;

function GlobBraceAlternatives(const APattern: string;
  const AMaxAlternatives: Integer;
  const AMaxTotalLength: Int64): TStringArray;
var
  Expansion: TGlobBraceExpansion;
begin
  Expansion := Default(TGlobBraceExpansion);
  Expansion.MaxAlternatives := AMaxAlternatives;
  Expansion.MaxTotalLength := AMaxTotalLength;
  ExpandGlobBraces(APattern, Expansion);
  Result := Copy(Expansion.Results, 0, Expansion.Count);
end;

end.
