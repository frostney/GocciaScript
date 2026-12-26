unit Goccia.SourceMap;

{$I Goccia.inc}

// TC39 Source Map Specification — Source Map v3 builder, serializer, and translator
// https://tc39.es/source-map-spec/

interface

uses
  Generics.Collections,
  SysUtils;

type
  TGocciaSourceMapSegment = record
    GeneratedLine: Integer;     // 1-based (converted to 0-based on encode)
    GeneratedColumn: Integer;   // 0-based
    SourceIndex: Integer;       // index into Sources (-1 = no source)
    SourceLine: Integer;        // 0-based
    SourceColumn: Integer;      // 0-based
    NameIndex: Integer;         // index into Names (-1 = no name)
  end;

  TGocciaSourceMap = class
  private
    const
      SOURCE_MAP_VERSION = 3;
      INITIAL_SEGMENT_CAPACITY = 64;
      NO_INDEX = -1;
  private
    FVersion: Integer;
    FFile: string;
    FSourceRoot: string;
    { lists of UTF-16 strings: a TStringList would hold them as AnsiStrings, which lose a lone surrogate }
    FSources: TList<string>;
    FSourcesContent: TList<string>;
    FNames: TList<string>;
    FSegments: array of TGocciaSourceMapSegment;
    FSegmentCount: Integer;
    FSegmentCapacity: Integer;

    procedure GrowSegments;
    function GetSegment(const AIndex: Integer): TGocciaSourceMapSegment;
    function FindSegment(const ALine, AColumn: Integer): Integer;
    function EncodeMappings: string;
  public
    constructor Create(const AFile: string = '');
    destructor Destroy; override;

    function AddSource(const ASourcePath: string): Integer;
    procedure SetSourcePath(const ASourceIndex: Integer; const ASourcePath: string);
    procedure SetSourceContent(const ASourceIndex: Integer; const AContent: string);
    function AddName(const AName: string): Integer;

    procedure AddMapping(
      const AGeneratedLine, AGeneratedColumn: Integer;
      const ASourceIndex, ASourceLine, ASourceColumn: Integer;
      const ANameIndex: Integer = -1
    );

    function Translate(const ALine, AColumn: Integer;
      out ASourceLine, ASourceColumn: Integer): Boolean;

    function Clone: TGocciaSourceMap;

    function ToJSON: string;
    procedure SaveToFile(const APath: string);
    function ToInlineComment: string;

    property Version: Integer read FVersion;
    property FileName: string read FFile write FFile;
    property SourceRoot: string read FSourceRoot write FSourceRoot;
    property SegmentCount: Integer read FSegmentCount;
    property Segments[const AIndex: Integer]: TGocciaSourceMapSegment
      read GetSegment;
  end;

implementation

uses
  Goccia.Base64,
  Goccia.HostOutputFiles,
  Goccia.JSON.Utils,
  Goccia.SourceMap.VLQ,
  Goccia.StringBuffer,
  Goccia.TextEncoding;

{ TGocciaSourceMap }

constructor TGocciaSourceMap.Create(const AFile: string);
begin
  inherited Create;
  FVersion := SOURCE_MAP_VERSION;
  FFile := AFile;
  FSourceRoot := '';
  FSources := TList<string>.Create;
  FSourcesContent := TList<string>.Create;
  FNames := TList<string>.Create;
  FSegmentCount := 0;
  FSegmentCapacity := INITIAL_SEGMENT_CAPACITY;
  SetLength(FSegments, FSegmentCapacity);
end;

destructor TGocciaSourceMap.Destroy;
begin
  FNames.Free;
  FSourcesContent.Free;
  FSources.Free;
  inherited;
end;

procedure TGocciaSourceMap.GrowSegments;
begin
  FSegmentCapacity := FSegmentCapacity * 2;
  SetLength(FSegments, FSegmentCapacity);
end;

function TGocciaSourceMap.GetSegment(
  const AIndex: Integer): TGocciaSourceMapSegment;
begin
  if (AIndex < 0) or (AIndex >= FSegmentCount) then
    raise ERangeError.CreateFmt('Source map segment index %d out of range',
      [AIndex]);
  Result := FSegments[AIndex];
end;

function TGocciaSourceMap.AddSource(const ASourcePath: string): Integer;
var
  I: Integer;
begin
  // Deduplicate: return existing index if already present
  for I := 0 to FSources.Count - 1 do
    if FSources[I] = ASourcePath then
      Exit(I);
  Result := FSources.Add(ASourcePath);
  // Ensure sourcesContent list stays in sync (empty string = no content)
  while FSourcesContent.Count <= Result do
    FSourcesContent.Add('');
end;

procedure TGocciaSourceMap.SetSourcePath(const ASourceIndex: Integer;
  const ASourcePath: string);
begin
  if (ASourceIndex < 0) or (ASourceIndex >= FSources.Count) then
    raise ERangeError.CreateFmt('Source index %d out of range', [ASourceIndex]);
  FSources[ASourceIndex] := ASourcePath;
end;

procedure TGocciaSourceMap.SetSourceContent(const ASourceIndex: Integer;
  const AContent: string);
begin
  if (ASourceIndex < 0) or (ASourceIndex >= FSources.Count) then
    raise ERangeError.CreateFmt('Source index %d out of range', [ASourceIndex]);
  while FSourcesContent.Count <= ASourceIndex do
    FSourcesContent.Add('');
  FSourcesContent[ASourceIndex] := AContent;
end;

function TGocciaSourceMap.AddName(const AName: string): Integer;
var
  I: Integer;
begin
  // Deduplicate
  for I := 0 to FNames.Count - 1 do
    if FNames[I] = AName then
      Exit(I);
  Result := FNames.Add(AName);
end;

// Mappings must be added in the order of their generated positions: FindSegment
// searches them by halves.
procedure TGocciaSourceMap.AddMapping(
  const AGeneratedLine, AGeneratedColumn: Integer;
  const ASourceIndex, ASourceLine, ASourceColumn: Integer;
  const ANameIndex: Integer);
begin
  Assert((FSegmentCount = 0) or
    (FSegments[FSegmentCount - 1].GeneratedLine < AGeneratedLine) or
    ((FSegments[FSegmentCount - 1].GeneratedLine = AGeneratedLine) and
     (FSegments[FSegmentCount - 1].GeneratedColumn <= AGeneratedColumn)),
    'source map segments must be added in the order of their generated positions');
  if FSegmentCount >= FSegmentCapacity then
    GrowSegments;
  FSegments[FSegmentCount].GeneratedLine := AGeneratedLine;
  FSegments[FSegmentCount].GeneratedColumn := AGeneratedColumn;
  FSegments[FSegmentCount].SourceIndex := ASourceIndex;
  FSegments[FSegmentCount].SourceLine := ASourceLine;
  FSegments[FSegmentCount].SourceColumn := ASourceColumn;
  FSegments[FSegmentCount].NameIndex := ANameIndex;
  Inc(FSegmentCount);
end;

// The last segment at or before a generated position (1-based line, 0-based
// column), or -1. Segments are added in the order of their generated positions.
function TGocciaSourceMap.FindSegment(const ALine, AColumn: Integer): Integer;
var
  Lo, Hi, Mid: Integer;
begin
  Lo := 0;
  Hi := FSegmentCount - 1;
  while Lo <= Hi do
  begin
    Mid := (Lo + Hi) div 2;
    if (FSegments[Mid].GeneratedLine < ALine) or
       ((FSegments[Mid].GeneratedLine = ALine) and
        (FSegments[Mid].GeneratedColumn <= AColumn)) then
      Lo := Mid + 1
    else
      Hi := Mid - 1;
  end;
  Result := Hi;
end;

// Translate a generated position (1-based line/column from parser) back to the
// original source position (1-based, matching caller conventions).
// Segments store 0-based source coordinates; this method converts on output.
function TGocciaSourceMap.Translate(const ALine, AColumn: Integer;
  out ASourceLine, ASourceColumn: Integer): Boolean;
var
  BestIndex: Integer;
begin
  Result := False;
  // Segments store 0-based columns while callers pass 1-based ones.
  BestIndex := FindSegment(ALine, AColumn - 1);
  // A position before its line's first segment belongs to that segment.
  if (BestIndex + 1 < FSegmentCount) and
     ((BestIndex < 0) or (FSegments[BestIndex].GeneratedLine < ALine)) and
     (FSegments[BestIndex + 1].GeneratedLine = ALine) then
    Inc(BestIndex);
  if BestIndex < 0 then
    Exit;

  if FSegments[BestIndex].GeneratedLine < ALine then
  begin
    // No segment on the line: it lies that many lines below the closest
    // preceding one. Convert 0-based SourceLine to 1-based for callers.
    ASourceLine := FSegments[BestIndex].SourceLine + 1 + (ALine - FSegments[BestIndex].GeneratedLine);
    ASourceColumn := AColumn;
    Result := True;
    Exit;
  end;

  // Convert 0-based SourceLine to 1-based for callers.
  // Column math: 0-based SourceColumn + (1-based AColumn - 0-based GeneratedColumn)
  // yields a 1-based result due to the mixed-base arithmetic.
  ASourceLine := FSegments[BestIndex].SourceLine + 1;
  // Column 0, one the caller does not know, stays 0.
  if AColumn <= 0 then
    ASourceColumn := 0
  else
  begin
    ASourceColumn := FSegments[BestIndex].SourceColumn + (AColumn - FSegments[BestIndex].GeneratedColumn);
    if ASourceColumn < 1 then
      ASourceColumn := 1;
  end;
  Result := True;
end;

function TGocciaSourceMap.Clone: TGocciaSourceMap;
var
  I: Integer;
begin
  Result := TGocciaSourceMap.Create(FFile);
  Result.FSourceRoot := FSourceRoot;
  for I := 0 to FSources.Count - 1 do
    Result.FSources.Add(FSources[I]);
  for I := 0 to FSourcesContent.Count - 1 do
    Result.FSourcesContent.Add(FSourcesContent[I]);
  for I := 0 to FNames.Count - 1 do
    Result.FNames.Add(FNames[I]);
  Result.FSegmentCount := FSegmentCount;
  Result.FSegmentCapacity := FSegmentCapacity;
  SetLength(Result.FSegments, FSegmentCapacity);
  if FSegmentCount > 0 then
    Move(FSegments[0], Result.FSegments[0],
      FSegmentCount * SizeOf(TGocciaSourceMapSegment));
end;

// TC39 Source Map Spec — Mappings encoding
// Each segment encodes up to 5 VLQ fields, delta-encoded relative to the
// previous segment. Segments within the same generated line are separated by
// commas; lines are separated by semicolons.
function TGocciaSourceMap.EncodeMappings: string;
var
  Buffer: TStringBuffer;
  I: Integer;
  PrevGeneratedColumn: Integer;
  PrevSourceIndex: Integer;
  PrevSourceLine: Integer;
  PrevSourceColumn: Integer;
  PrevNameIndex: Integer;
  CurrentLine: Integer;
  FirstInLine: Boolean;
  Seg: TGocciaSourceMapSegment;
begin
  Buffer := TStringBuffer.Create(FSegmentCount * 8); // reasonable estimate
  PrevGeneratedColumn := 0;
  PrevSourceIndex := 0;
  PrevSourceLine := 0;
  PrevSourceColumn := 0;
  PrevNameIndex := 0;
  CurrentLine := 1;
  FirstInLine := True;

  for I := 0 to FSegmentCount - 1 do
  begin
    Seg := FSegments[I];

    // Emit semicolons for empty generated lines
    while CurrentLine < Seg.GeneratedLine do
    begin
      Buffer.AppendChar(';');
      Inc(CurrentLine);
      PrevGeneratedColumn := 0;
      FirstInLine := True;
    end;

    if not FirstInLine then
      Buffer.AppendChar(',');
    FirstInLine := False;

    // Field 1: generated column (delta)
    Buffer.Append(EncodeVLQ(Seg.GeneratedColumn - PrevGeneratedColumn));
    PrevGeneratedColumn := Seg.GeneratedColumn;

    if Seg.SourceIndex <> NO_INDEX then
    begin
      // Field 2: source index (delta)
      Buffer.Append(EncodeVLQ(Seg.SourceIndex - PrevSourceIndex));
      PrevSourceIndex := Seg.SourceIndex;

      // Field 3: source line (delta)
      Buffer.Append(EncodeVLQ(Seg.SourceLine - PrevSourceLine));
      PrevSourceLine := Seg.SourceLine;

      // Field 4: source column (delta)
      Buffer.Append(EncodeVLQ(Seg.SourceColumn - PrevSourceColumn));
      PrevSourceColumn := Seg.SourceColumn;

      if Seg.NameIndex <> NO_INDEX then
      begin
        // Field 5: name index (delta)
        Buffer.Append(EncodeVLQ(Seg.NameIndex - PrevNameIndex));
        PrevNameIndex := Seg.NameIndex;
      end;
    end;
  end;

  Result := Buffer.ToString;
end;

// TC39 Source Map Spec — JSON serialization (version 3)
function TGocciaSourceMap.ToJSON: string;
var
  Buffer: TStringBuffer;
  I: Integer;
  HasContent: Boolean;
begin
  Buffer := TStringBuffer.Create(256);

  Buffer.Append('{"version":');
  Buffer.Append(IntToStr(FVersion));

  if FFile <> '' then
  begin
    Buffer.Append(',"file":"');
    Buffer.Append(EscapeJSONString(FFile));
    Buffer.AppendChar('"');
  end;

  if FSourceRoot <> '' then
  begin
    Buffer.Append(',"sourceRoot":"');
    Buffer.Append(EscapeJSONString(FSourceRoot));
    Buffer.AppendChar('"');
  end;

  // Sources array
  Buffer.Append(',"sources":[');
  for I := 0 to FSources.Count - 1 do
  begin
    if I > 0 then
      Buffer.AppendChar(',');
    Buffer.AppendChar('"');
    Buffer.Append(EscapeJSONString(FSources[I]));
    Buffer.AppendChar('"');
  end;
  Buffer.AppendChar(']');

  // sourcesContent array — only include if at least one source has content
  HasContent := False;
  for I := 0 to FSourcesContent.Count - 1 do
    if FSourcesContent[I] <> '' then
    begin
      HasContent := True;
      Break;
    end;

  if HasContent then
  begin
    Buffer.Append(',"sourcesContent":[');
    for I := 0 to FSourcesContent.Count - 1 do
    begin
      if I > 0 then
        Buffer.AppendChar(',');
      if FSourcesContent[I] <> '' then
      begin
        Buffer.AppendChar('"');
        Buffer.Append(EscapeJSONString(FSourcesContent[I]));
        Buffer.AppendChar('"');
      end
      else
        Buffer.Append('null');
    end;
    Buffer.AppendChar(']');
  end;

  // Names array
  Buffer.Append(',"names":[');
  for I := 0 to FNames.Count - 1 do
  begin
    if I > 0 then
      Buffer.AppendChar(',');
    Buffer.AppendChar('"');
    Buffer.Append(EscapeJSONString(FNames[I]));
    Buffer.AppendChar('"');
  end;
  Buffer.AppendChar(']');

  // Mappings string
  Buffer.Append(',"mappings":"');
  Buffer.Append(EncodeMappings);
  Buffer.AppendChar('"');

  Buffer.AppendChar('}');
  Result := Buffer.ToString;
end;

procedure TGocciaSourceMap.SaveToFile(const APath: string);
begin
  WriteHostOutputText(APath, ToJSON + sLineBreak);
end;

// Inline source map as a data URI comment
function TGocciaSourceMap.ToInlineComment: string;
begin
  { the JSON's UTF-8 bytes, as the URI's charset says }
  Result := '//# sourceMappingURL=data:application/json;charset=utf-8;base64,' +
    EncodeBase64Standard(EncodeUTF8WithReplacement(ToJSON));
end;

end.
