unit Goccia.RegExp.UnicodeData;

{$I Goccia.inc}

interface

uses
  Goccia.UnicodeICU;

type
  TUnicodeStringSequence = record
    CodePoints: array of Cardinal;
  end;

  TUnicodeStringSequenceArray = array of TUnicodeStringSequence;
  TUnicodeSequenceWorkspaceCheck = procedure(const ABytes: Int64) of object;

function TryGetUnicodePropertyRanges(const AKey: string;
  out ARanges: TUnicodePropertyRangeArray): Boolean;
function TryGetUnicodeStringPropertySequences(const AKey: string;
  out ASequences: TUnicodeStringSequenceArray;
  const ACheckWorkspace: TUnicodeSequenceWorkspaceCheck = nil): Boolean;
function TryGetUnicodeSimpleCaseFold(ACodePoint: Cardinal;
  out AFoldedCodePoint: Cardinal): Boolean;
function RegExpCanonicalizeCodePoint(ACodePoint: Cardinal;
  AUnicodeAware, AIgnoreCase: Boolean): Cardinal;
{ What closing the first ACount ranges, sorted and merged, under case folding
  adds to them: with the u or v flag every code point with the simple case
  folding of a member, without them every one with its uppercase mapping. The
  result is not sorted. }
function UnicodeSimpleCaseFoldingAdditions(
  const ARanges: array of TUnicodePropertyRange;
  const ACount: Integer): TUnicodePropertyRangeArray;
function RegExpNonUnicodeCaseFoldingAdditions(
  const ARanges: array of TUnicodePropertyRange;
  const ACount: Integer): TUnicodePropertyRangeArray;

implementation

{$IFDEF GOCCIA_REGEXP_EMBEDDED_UCD}
uses
  Classes,
  SysUtils,

  Generated.UnicodeData,
  Goccia.EmbeddedResourceReader,
  Goccia.EngineFault,
  Goccia.LazyPublishedCache;

type
  TCodePointPair = record
    Source: Cardinal;
    Target: Cardinal;
  end;

  TCodePointPairArray = array of TCodePointPair;

  // The indexes of a TCodePointPairArray's pairs in the order of (target,
  // index), so the pairs with one target stand together.
  TPairOrderArray = array of Integer;

const
  UCD_RANGE_SIZE = 8;
  CASE_FOLDING_ENTRY_KEY = 'CaseFolding/Simple';
  NON_UNICODE_UPPERCASE_ENTRY_KEY = 'CaseMapping/RegExpNonUnicodeUppercase';
  UCD_MAGIC: TEmbeddedResourceMagic =
    (Ord('G'), Ord('O'), Ord('C'), Ord('C'), Ord('I'), Ord('A'), Ord('U'), Ord('C'));

function TryExtractRanges(const ABuffer: TBytes;
  const AContainer: TEmbeddedResourceContainer;
  const AEntry: TEmbeddedResourceEntry;
  out ARanges: TUnicodePropertyRangeArray): Boolean;
var
  DataOffset, DataLength: Integer;
  RangeCount, I, Offset: Integer;
begin
  Result := False;
  SetLength(ARanges, 0);

  if not TryGetEmbeddedResourceEntryDataBounds(ABuffer, AContainer, AEntry,
     DataOffset, DataLength) then
    Exit;

  if (DataLength mod UCD_RANGE_SIZE) <> 0 then
    Exit;

  RangeCount := DataLength div UCD_RANGE_SIZE;
  SetLength(ARanges, RangeCount);
  Offset := DataOffset;

  for I := 0 to RangeCount - 1 do
  begin
    ARanges[I].Lo := ReadUInt32LE(ABuffer, Offset);
    ARanges[I].Hi := ReadUInt32LE(ABuffer, Offset + 4);
    Inc(Offset, UCD_RANGE_SIZE);
  end;

  Result := True;
end;

function TryExtractCaseFoldPairs(const ABuffer: TBytes;
  const AContainer: TEmbeddedResourceContainer;
  const AEntry: TEmbeddedResourceEntry;
  out APairs: TCodePointPairArray): Boolean;
var
  DataOffset, DataLength: Integer;
  PairCount, I, Offset: Integer;
begin
  Result := False;
  SetLength(APairs, 0);

  if not TryGetEmbeddedResourceEntryDataBounds(ABuffer, AContainer, AEntry,
     DataOffset, DataLength) then
    Exit;

  if (DataLength mod UCD_RANGE_SIZE) <> 0 then
    Exit;

  PairCount := DataLength div UCD_RANGE_SIZE;
  SetLength(APairs, PairCount);
  Offset := DataOffset;

  for I := 0 to PairCount - 1 do
  begin
    APairs[I].Source := ReadUInt32LE(ABuffer, Offset);
    APairs[I].Target := ReadUInt32LE(ABuffer, Offset + 4);
    Inc(Offset, UCD_RANGE_SIZE);
  end;

  Result := True;
end;

function TryExtractStringSequences(const ABuffer: TBytes;
  const AContainer: TEmbeddedResourceContainer;
  const AEntry: TEmbeddedResourceEntry;
  out ASequences: TUnicodeStringSequenceArray;
  const ACheckWorkspace: TUnicodeSequenceWorkspaceCheck): Boolean;
var
  DataOffset, DataLength: Integer;
  I, J, MaxSequences, Offset, SequenceCount, SequenceLength: Integer;
  SequenceCountValue, SequenceLengthValue: UInt32;
begin
  Result := False;
  SetLength(ASequences, 0);

  if not TryGetEmbeddedResourceEntryDataBounds(ABuffer, AContainer, AEntry,
     DataOffset, DataLength) then
    Exit;

  if DataLength < SizeOf(UInt32) then
    Exit;

  Offset := DataOffset;
  SequenceCountValue := ReadUInt32LE(ABuffer, Offset);
  Inc(Offset, SizeOf(UInt32));
  MaxSequences := (DataOffset + DataLength - Offset) div SizeOf(UInt32);
  if SequenceCountValue > UInt32(MaxSequences) then
    Exit;
  SequenceCount := Integer(SequenceCountValue);
  if Assigned(ACheckWorkspace) then
    ACheckWorkspace(Int64(SequenceCount) * SizeOf(TUnicodeStringSequence) + DataLength);
  SetLength(ASequences, SequenceCount);

  for I := 0 to SequenceCount - 1 do
  begin
    if Offset + SizeOf(UInt32) > DataOffset + DataLength then
      Exit(False);
    SequenceLengthValue := ReadUInt32LE(ABuffer, Offset);
    Inc(Offset, SizeOf(UInt32));
    if SequenceLengthValue > UInt32((DataOffset + DataLength - Offset) div
       SizeOf(UInt32)) then
      Exit(False);
    SequenceLength := Integer(SequenceLengthValue);
    SetLength(ASequences[I].CodePoints, SequenceLength);
    for J := 0 to SequenceLength - 1 do
    begin
      ASequences[I].CodePoints[J] := ReadUInt32LE(ABuffer, Offset);
      Inc(Offset, SizeOf(UInt32));
    end;
  end;

  Result := Offset = DataOffset + DataLength;
end;

var
  UCDResourceCache: TLazyPublishedCache<TBytes>;
  CaseFoldPairsCache: TLazyPublishedCache<TCodePointPairArray>;
  NonUnicodeUppercasePairsCache: TLazyPublishedCache<TCodePointPairArray>;
  // Per pair table, the pairs that share a target (see BuildPairOrder).
  CaseFoldOrderCache: TLazyPublishedCache<TPairOrderArray>;
  NonUnicodeUppercaseOrderCache: TLazyPublishedCache<TPairOrderArray>;

{$IFDEF LAKON}
function LoadUCDResource(const AKey: string; out ABuffer: TBytes): Boolean;
var
  I: Integer;
begin
  { Lakon has no Windows-resource loader; Generated.UnicodeData ships
    the identical GOCCIA_UCD container as a Pascal typed constant
    (see Generated.UnicodeData.Blob.inc). }
  SetLength(ABuffer, Length(GeneratedUnicodeDataResourceBlob));
  for I := 0 to High(GeneratedUnicodeDataResourceBlob) do
    ABuffer[I] := GeneratedUnicodeDataResourceBlob[I];
  Result := True;
end;
{$ELSE}
function LoadUCDResource(const AKey: string; out ABuffer: TBytes): Boolean;
var
  Stream: TResourceStream;
  BufferSize: Integer;
begin
  Result := False;
  SetLength(ABuffer, 0);
  Stream := nil;
  try
    Stream := TResourceStream.Create(HInstance, AKey, RCDATAResourceType);
    if Stream.Size > High(Integer) then
    begin
      Stream.Free;
      Exit;
    end;

    BufferSize := Integer(Stream.Size);
    SetLength(ABuffer, BufferSize);
    if BufferSize > 0 then
      Stream.ReadBuffer(ABuffer[0], BufferSize);
    Stream.Free;
    Stream := nil;
    Result := True;
  except
    on E: Exception do
    begin
      if IsEngineFault(E) then
        raise;
      Stream.Free;
      // Without memory for it the resource is not absent: the next use loads it.
      if E is EOutOfMemory then
        raise;
    end;
  end;
end;
{$ENDIF}

function TryReadEmbeddedResource(out ABuffer: TBytes): Boolean;
begin
  if UCDResourceCache.Ensure(GeneratedUnicodeDataResourceName, @LoadUCDResource) then
    ABuffer := UCDResourceCache.Data
  else
    SetLength(ABuffer, 0);
  Result := Length(ABuffer) > 0;
end;

function TryGetEmbeddedPropertyRanges(const AKey: string;
  out ARanges: TUnicodePropertyRangeArray): Boolean;
var
  Resource: TBytes;
  Container: TEmbeddedResourceContainer;
  Entry: TEmbeddedResourceEntry;
begin
  Result := False;
  SetLength(ARanges, 0);

  if not TryReadEmbeddedResource(Resource) then
    Exit;

  if not TryReadEmbeddedResourceContainer(Resource, UCD_MAGIC, Container) then
    Exit;

  if not TryFindEmbeddedResourceEntry(Resource, AKey, Container, Entry) then
    Exit;

  Result := TryExtractRanges(Resource, Container, Entry, ARanges);
end;

{ Lazily load the immutable case-fold/uppercase pair table named AKey. The cold
  load (resource read, container/entry lookup, pair extraction) runs once; the
  table is then consulted on every code-point comparison of an icase
  backreference and of a unicode+icase \b assertion, so the warm path must not
  take a lock. The barrier-correct lazy-publication discipline lives in
  TLazyPublishedCache (introduced for these tables in #813, unified across the
  engine's embedded-data caches in #894): the loaded flag is published last
  behind a write barrier and read behind a matching read barrier, so a
  concurrent regex worker that observes the table as loaded also observes its
  fully-written contents on weakly-ordered targets. Load failure is memoized so
  an absent or corrupt resource is not re-attempted. Callers binary-search the
  cache's Data array in place (passed as a const argument, which makes no
  managed copy), avoiding per-comparison dynamic-array refcount churn. }
function LoadEmbeddedPairs(const AKey: string;
  out APairs: TCodePointPairArray): Boolean;
var
  Resource: TBytes;
  Container: TEmbeddedResourceContainer;
  Entry: TEmbeddedResourceEntry;
begin
  SetLength(APairs, 0);
  Result :=
    TryReadEmbeddedResource(Resource) and
    TryReadEmbeddedResourceContainer(Resource, UCD_MAGIC, Container) and
    TryFindEmbeddedResourceEntry(Resource, AKey, Container, Entry) and
    TryExtractCaseFoldPairs(Resource, Container, Entry, APairs);
end;

function EnsureCaseFoldPairsReady: Boolean;
begin
  Result := CaseFoldPairsCache.Ensure(CASE_FOLDING_ENTRY_KEY, @LoadEmbeddedPairs);
end;

function EnsureNonUnicodeUppercasePairsReady: Boolean;
begin
  Result := NonUnicodeUppercasePairsCache.Ensure(NON_UNICODE_UPPERCASE_ENTRY_KEY,
    @LoadEmbeddedPairs);
end;

function BuildPairOrder(const APairs: TCodePointPairArray): TPairOrderArray;
var
  I, J, Gap, Tmp: Integer;

  function Less(const A, B: Integer): Boolean;
  begin
    Result := (APairs[A].Target < APairs[B].Target) or
      ((APairs[A].Target = APairs[B].Target) and (A < B));
  end;

begin
  SetLength(Result, Length(APairs));
  for I := 0 to High(Result) do
    Result[I] := I;
  // Shell sort by (target, index): once per table.
  Gap := Length(Result) div 2;
  while Gap > 0 do
  begin
    for I := Gap to High(Result) do
    begin
      Tmp := Result[I];
      J := I;
      while (J >= Gap) and Less(Tmp, Result[J - Gap]) do
      begin
        Result[J] := Result[J - Gap];
        Dec(J, Gap);
      end;
      Result[J] := Tmp;
    end;
    Gap := Gap div 2;
  end;
end;

function LoadPairOrder(const AKey: string;
  out AOrder: TPairOrderArray): Boolean;
begin
  SetLength(AOrder, 0);
  if AKey = CASE_FOLDING_ENTRY_KEY then
  begin
    Result := EnsureCaseFoldPairsReady;
    if Result then
      AOrder := BuildPairOrder(CaseFoldPairsCache.Data);
  end
  else
  begin
    Result := EnsureNonUnicodeUppercasePairsReady;
    if Result then
      AOrder := BuildPairOrder(NonUnicodeUppercasePairsCache.Data);
  end;
end;

function TryFindPairTarget(const APairs: TCodePointPairArray;
  ASource: Cardinal; out ATarget: Cardinal): Boolean;
var
  LowIndex, HighIndex, MiddleIndex: Integer;
begin
  Result := False;
  ATarget := ASource;

  LowIndex := 0;
  HighIndex := High(APairs);
  while LowIndex <= HighIndex do
  begin
    MiddleIndex := LowIndex + (HighIndex - LowIndex) div 2;
    if APairs[MiddleIndex].Source = ASource then
    begin
      ATarget := APairs[MiddleIndex].Target;
      Result := True;
      Exit;
    end;
    if APairs[MiddleIndex].Source < ASource then
      LowIndex := MiddleIndex + 1
    else
      HighIndex := MiddleIndex - 1;
  end;
end;

function TryGetUnicodePropertyRanges(const AKey: string;
  out ARanges: TUnicodePropertyRangeArray): Boolean;
begin
  Result := TryGetEmbeddedPropertyRanges(AKey, ARanges);
end;

function TryGetUnicodeStringPropertySequences(const AKey: string;
  out ASequences: TUnicodeStringSequenceArray;
  const ACheckWorkspace: TUnicodeSequenceWorkspaceCheck): Boolean;
var
  Resource: TBytes;
  Container: TEmbeddedResourceContainer;
  Entry: TEmbeddedResourceEntry;
begin
  SetLength(ASequences, 0);
  Result :=
    TryReadEmbeddedResource(Resource) and
    TryReadEmbeddedResourceContainer(Resource, UCD_MAGIC, Container) and
    TryFindEmbeddedResourceEntry(Resource, AKey, Container, Entry) and
    TryExtractStringSequences(Resource, Container, Entry, ASequences, ACheckWorkspace);
end;

function TryGetUnicodeSimpleCaseFold(ACodePoint: Cardinal;
  out AFoldedCodePoint: Cardinal): Boolean;
begin
  if EnsureCaseFoldPairsReady then
    Result := TryFindPairTarget(CaseFoldPairsCache.Data, ACodePoint,
      AFoldedCodePoint)
  else
  begin
    AFoldedCodePoint := ACodePoint;
    Result := False;
  end;
end;

function TryGetRegExpNonUnicodeUppercase(ACodePoint: Cardinal;
  out AUpperCodePoint: Cardinal): Boolean; forward;

function RegExpCanonicalizeCodePoint(ACodePoint: Cardinal;
  AUnicodeAware, AIgnoreCase: Boolean): Cardinal;
begin
  Result := ACodePoint;
  if not AIgnoreCase then
    Exit;

  if AUnicodeAware then
  begin
    TryGetUnicodeSimpleCaseFold(ACodePoint, Result);
    Exit;
  end;

  TryGetRegExpNonUnicodeUppercase(ACodePoint, Result);
end;

function TryGetRegExpNonUnicodeUppercase(ACodePoint: Cardinal;
  out AUpperCodePoint: Cardinal): Boolean;
begin
  if EnsureNonUnicodeUppercasePairsReady then
    Result := TryFindPairTarget(NonUnicodeUppercasePairsCache.Data, ACodePoint,
      AUpperCodePoint)
  else
  begin
    AUpperCodePoint := ACodePoint;
    Result := False;
  end;
end;

const
  // Classes of at most this many code points find their pairs by lookup
  // instead of testing every pair (a case-insensitive literal character is
  // a class of one).
  SMALL_CLASS_CODE_POINTS = 256;
  MIN_ADDITION_CAPACITY = 8;

type
  TCaseFoldAdditions = record
    Ranges: TUnicodePropertyRangeArray;
    Count: Integer;
  end;

function ContainsCodePoint(const ARanges: array of TUnicodePropertyRange;
  const ACount: Integer; const ACodePoint: Cardinal): Boolean;
var
  LowIndex, HighIndex, MiddleIndex: Integer;
begin
  LowIndex := 0;
  HighIndex := ACount - 1;
  while LowIndex <= HighIndex do
  begin
    MiddleIndex := LowIndex + (HighIndex - LowIndex) div 2;
    if ARanges[MiddleIndex].Hi < ACodePoint then
      LowIndex := MiddleIndex + 1
    else if ARanges[MiddleIndex].Lo > ACodePoint then
      HighIndex := MiddleIndex - 1
    else
      Exit(True);
  end;
  Result := False;
end;

procedure AddMissingCodePoint(var AAdditions: TCaseFoldAdditions;
  const ARanges: array of TUnicodePropertyRange; const ACount: Integer;
  const ACodePoint: Cardinal);
begin
  if ContainsCodePoint(ARanges, ACount, ACodePoint) then
    Exit;
  if AAdditions.Count = Length(AAdditions.Ranges) then
    SetLength(AAdditions.Ranges, AAdditions.Count * 2 +
      MIN_ADDITION_CAPACITY);
  AAdditions.Ranges[AAdditions.Count].Lo := ACodePoint;
  AAdditions.Ranges[AAdditions.Count].Hi := ACodePoint;
  Inc(AAdditions.Count);
end;

// The first place in AOrder whose pair has ATarget or a later target.
function FirstPairWithTarget(const APairs: TCodePointPairArray;
  const AOrder: TPairOrderArray; const ATarget: Cardinal): Integer;
var
  LowIndex, HighIndex, MiddleIndex: Integer;
begin
  LowIndex := 0;
  HighIndex := Length(AOrder);
  while LowIndex < HighIndex do
  begin
    MiddleIndex := LowIndex + (HighIndex - LowIndex) div 2;
    if APairs[AOrder[MiddleIndex]].Target < ATarget then
      LowIndex := MiddleIndex + 1
    else
      HighIndex := MiddleIndex;
  end;
  Result := LowIndex;
end;

// Adds the target of the pair at AFirst, the first with it, and every source
// with that target.
procedure AddPairsOfTarget(var AAdditions: TCaseFoldAdditions;
  const ARanges: array of TUnicodePropertyRange; const ACount: Integer;
  const APairs: TCodePointPairArray; const AOrder: TPairOrderArray;
  const AFirst: Integer);
var
  I: Integer;
  Target: Cardinal;
begin
  Target := APairs[AOrder[AFirst]].Target;
  AddMissingCodePoint(AAdditions, ARanges, ACount, Target);
  I := AFirst;
  while (I < Length(AOrder)) and (APairs[AOrder[I]].Target = Target) do
  begin
    AddMissingCodePoint(AAdditions, ARanges, ACount, APairs[AOrder[I]].Source);
    Inc(I);
  end;
end;

procedure AddPairsOfCodePoint(var AAdditions: TCaseFoldAdditions;
  const ARanges: array of TUnicodePropertyRange; const ACount: Integer;
  const APairs: TCodePointPairArray; const AOrder: TPairOrderArray;
  const ATarget: Cardinal);
var
  First: Integer;
begin
  First := FirstPairWithTarget(APairs, AOrder, ATarget);
  if (First < Length(AOrder)) and (APairs[AOrder[First]].Target = ATarget) then
    AddPairsOfTarget(AAdditions, ARanges, ACount, APairs, AOrder, First);
end;

function CodePointCount(const ARanges: array of TUnicodePropertyRange;
  const ACount: Integer): Int64;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to ACount - 1 do
    Inc(Result, Int64(ARanges[I].Hi) - ARanges[I].Lo + 1);
end;

function CaseEquivalenceAdditions(
  const ARanges: array of TUnicodePropertyRange; const ACount: Integer;
  const APairs: TCodePointPairArray;
  const AOrder: TPairOrderArray): TUnicodePropertyRangeArray;
var
  Additions: TCaseFoldAdditions;
  CodePoint, Target: Cardinal;
  First, I, Last: Integer;
  HasMember, IsMember, LacksMember: Boolean;
begin
  Additions := Default(TCaseFoldAdditions);
  if CodePointCount(ARanges, ACount) <= SMALL_CLASS_CODE_POINTS then
  begin
    for I := 0 to ACount - 1 do
      for CodePoint := ARanges[I].Lo to ARanges[I].Hi do
      begin
        if TryFindPairTarget(APairs, CodePoint, Target) then
          AddPairsOfCodePoint(Additions, ARanges, ACount, APairs, AOrder, Target);
        AddPairsOfCodePoint(Additions, ARanges, ACount, APairs, AOrder, CodePoint);
      end;
  end
  else
  begin
    First := 0;
    while First < Length(AOrder) do
    begin
      Target := APairs[AOrder[First]].Target;
      HasMember := ContainsCodePoint(ARanges, ACount, Target);
      LacksMember := not HasMember;
      Last := First;
      while (Last < Length(AOrder)) and
            (APairs[AOrder[Last]].Target = Target) do
      begin
        IsMember := ContainsCodePoint(ARanges, ACount,
          APairs[AOrder[Last]].Source);
        HasMember := HasMember or IsMember;
        LacksMember := LacksMember or not IsMember;
        Inc(Last);
      end;
      if HasMember and LacksMember then
        AddPairsOfTarget(Additions, ARanges, ACount, APairs, AOrder, First);
      First := Last;
    end;
  end;
  SetLength(Additions.Ranges, Additions.Count);
  Result := Additions.Ranges;
end;

function UnicodeSimpleCaseFoldingAdditions(
  const ARanges: array of TUnicodePropertyRange;
  const ACount: Integer): TUnicodePropertyRangeArray;
begin
  Result := nil;
  if EnsureCaseFoldPairsReady and
     CaseFoldOrderCache.Ensure(CASE_FOLDING_ENTRY_KEY, @LoadPairOrder) then
    Result := CaseEquivalenceAdditions(ARanges, ACount,
      CaseFoldPairsCache.Data, CaseFoldOrderCache.Data);
end;

function RegExpNonUnicodeCaseFoldingAdditions(
  const ARanges: array of TUnicodePropertyRange;
  const ACount: Integer): TUnicodePropertyRangeArray;
begin
  Result := nil;
  if EnsureNonUnicodeUppercasePairsReady and
     NonUnicodeUppercaseOrderCache.Ensure(NON_UNICODE_UPPERCASE_ENTRY_KEY,
       @LoadPairOrder) then
    Result := CaseEquivalenceAdditions(ARanges, ACount,
      NonUnicodeUppercasePairsCache.Data, NonUnicodeUppercaseOrderCache.Data);
end;

initialization
  UCDResourceCache.Init;
  CaseFoldPairsCache.Init;
  NonUnicodeUppercasePairsCache.Init;
  CaseFoldOrderCache.Init;
  NonUnicodeUppercaseOrderCache.Init;

finalization
  NonUnicodeUppercaseOrderCache.Done;
  CaseFoldOrderCache.Done;
  NonUnicodeUppercasePairsCache.Done;
  CaseFoldPairsCache.Done;
  UCDResourceCache.Done;

{$ELSE}

function TryGetUnicodePropertyRanges(const AKey: string;
  out ARanges: TUnicodePropertyRangeArray): Boolean;
begin
  Result := False;
  SetLength(ARanges, 0);
end;

function TryGetUnicodeStringPropertySequences(const AKey: string;
  out ASequences: TUnicodeStringSequenceArray;
  const ACheckWorkspace: TUnicodeSequenceWorkspaceCheck): Boolean;
begin
  Result := False;
  SetLength(ASequences, 0);
end;

function TryGetUnicodeSimpleCaseFold(ACodePoint: Cardinal;
  out AFoldedCodePoint: Cardinal): Boolean;
begin
  AFoldedCodePoint := ACodePoint;
  Result := False;
end;

function RegExpCanonicalizeCodePoint(ACodePoint: Cardinal;
  AUnicodeAware, AIgnoreCase: Boolean): Cardinal;
begin
  Result := ACodePoint;
  if AUnicodeAware or not AIgnoreCase then
    Exit;
  if (Result >= Ord('A')) and (Result <= Ord('Z')) then
    Inc(Result, Ord('a') - Ord('A'));
end;

function UnicodeSimpleCaseFoldingAdditions(
  const ARanges: array of TUnicodePropertyRange;
  const ACount: Integer): TUnicodePropertyRangeArray;
begin
  Result := nil;
end;

function RegExpNonUnicodeCaseFoldingAdditions(
  const ARanges: array of TUnicodePropertyRange;
  const ACount: Integer): TUnicodePropertyRangeArray;
const
  CASE_SHIFT = Ord('a') - Ord('A');
var
  I: Integer;

  procedure AddShiftedOverlap(const ALo, AHi: Cardinal; const AShift: Integer);
  var
    Lo, Hi: Cardinal;
  begin
    Lo := ARanges[I].Lo;
    if Lo < ALo then
      Lo := ALo;
    Hi := ARanges[I].Hi;
    if Hi > AHi then
      Hi := AHi;
    if Lo > Hi then
      Exit;
    SetLength(Result, Length(Result) + 1);
    Result[High(Result)].Lo := Cardinal(Integer(Lo) + AShift);
    Result[High(Result)].Hi := Cardinal(Integer(Hi) + AShift);
  end;

begin
  // Merged ranges overlap the ASCII letters in at most 52 places.
  Result := nil;
  for I := 0 to ACount - 1 do
  begin
    AddShiftedOverlap(Ord('A'), Ord('Z'), CASE_SHIFT);
    AddShiftedOverlap(Ord('a'), Ord('z'), -CASE_SHIFT);
  end;
end;

{$ENDIF}

end.
