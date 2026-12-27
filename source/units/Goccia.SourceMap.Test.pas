program Goccia.SourceMap.Test;

{$I Goccia.inc}

uses
  Classes,
  SysUtils,

  TestingPascalLibrary,
  TestingPascalLibrary.FileSystem,

  Goccia.Base64,
  Goccia.FileUtils,
  Goccia.SourceMap,
  Goccia.SourceMap.Consumer,
  Goccia.TestSetup,
  Goccia.TextEncoding,
  Goccia.TextSemantics;

type
  TSourceMapTests = class(TTestSuite)
  private
    procedure WriteFixtureFile(const APath, AText: string);
    procedure TestVersionIsThree;
    procedure TestAddSource;
    procedure TestAddSourceDeduplicates;
    procedure TestAddName;
    procedure TestAddNameDeduplicates;
    procedure TestBasicMapping;
    procedure TestTranslateExactMatch;
    procedure TestTranslateColumnOffset;
    procedure TestTranslateNoMappings;
    procedure TestTranslateFallbackToPrecedingLine;
    procedure TestToJSONStructure;
    procedure TestToJSONMappings;
    procedure TestToJSONSourcesContent;
    procedure TestToJSONNoContentWhenEmpty;
    procedure TestRoundTripThroughConsumer;
    procedure TestCreateFromFilePreservesUTF8;
    procedure TestRoundTripWithNames;
    procedure TestToInlineComment;
    procedure TestMultipleSourceFiles;
    procedure TestSemicolonSeparatedLines;
    procedure TestClonePreservesTranslation;
    procedure TestTranslateAdjacentSegmentBoundary;
    procedure TestTranslateAmongManySegmentsOfALine;
  public
    procedure SetupTests; override;
  end;

procedure TSourceMapTests.SetupTests;
begin
  Test('Version is always 3', TestVersionIsThree);
  Test('AddSource returns sequential indices', TestAddSource);
  Test('AddSource deduplicates identical paths', TestAddSourceDeduplicates);
  Test('AddName returns sequential indices', TestAddName);
  Test('AddName deduplicates identical names', TestAddNameDeduplicates);
  Test('AddMapping increases segment count', TestBasicMapping);
  Test('Translate finds exact line/column match', TestTranslateExactMatch);
  Test('Translate applies column offset', TestTranslateColumnOffset);
  Test('Translate returns false for empty map', TestTranslateNoMappings);
  Test('Translate falls back to preceding line', TestTranslateFallbackToPrecedingLine);
  Test('ToJSON has required structure', TestToJSONStructure);
  Test('ToJSON encodes mappings string', TestToJSONMappings);
  Test('ToJSON includes sourcesContent when set', TestToJSONSourcesContent);
  Test('ToJSON omits sourcesContent when empty', TestToJSONNoContentWhenEmpty);
  Test('Round-trip through consumer preserves positions', TestRoundTripThroughConsumer);
  Test('Consumer preserves UTF-8 source maps loaded from files',
    TestCreateFromFilePreservesUTF8);
  Test('Round-trip preserves names', TestRoundTripWithNames);
  Test('ToInlineComment produces valid data URI', TestToInlineComment);
  Test('Multiple source files', TestMultipleSourceFiles);
  Test('Empty lines produce semicolons in mappings', TestSemicolonSeparatedLines);
  Test('Clone preserves translation', TestClonePreservesTranslation);
  Test('Translate respects 1-based column against 0-based segment boundary',
    TestTranslateAdjacentSegmentBoundary);
  Test('Translate finds the segment among many of one line',
    TestTranslateAmongManySegmentsOfALine);
end;

procedure TSourceMapTests.WriteFixtureFile(const APath, AText: string);
begin
  Goccia.FileUtils.WriteUTF8FileText(APath, AText);
end;

procedure TSourceMapTests.TestVersionIsThree;
var
  Map: TGocciaSourceMap;
begin
  Map := TGocciaSourceMap.Create('output.js');
  try
    Expect<Integer>(Map.Version).ToBe(3);
  finally
    Map.Free;
  end;
end;

procedure TSourceMapTests.TestAddSource;
var
  Map: TGocciaSourceMap;
begin
  Map := TGocciaSourceMap.Create;
  try
    Expect<Integer>(Map.AddSource('a.js')).ToBe(0);
    Expect<Integer>(Map.AddSource('b.js')).ToBe(1);
    Expect<Integer>(Map.AddSource('c.js')).ToBe(2);
  finally
    Map.Free;
  end;
end;

procedure TSourceMapTests.TestAddSourceDeduplicates;
var
  Map: TGocciaSourceMap;
begin
  Map := TGocciaSourceMap.Create;
  try
    Expect<Integer>(Map.AddSource('a.js')).ToBe(0);
    Expect<Integer>(Map.AddSource('a.js')).ToBe(0);
    Expect<Integer>(Map.AddSource('b.js')).ToBe(1);
    Expect<Integer>(Map.AddSource('a.js')).ToBe(0);
  finally
    Map.Free;
  end;
end;

procedure TSourceMapTests.TestAddName;
var
  Map: TGocciaSourceMap;
begin
  Map := TGocciaSourceMap.Create;
  try
    Expect<Integer>(Map.AddName('foo')).ToBe(0);
    Expect<Integer>(Map.AddName('bar')).ToBe(1);
  finally
    Map.Free;
  end;
end;

procedure TSourceMapTests.TestAddNameDeduplicates;
var
  Map: TGocciaSourceMap;
begin
  Map := TGocciaSourceMap.Create;
  try
    Expect<Integer>(Map.AddName('foo')).ToBe(0);
    Expect<Integer>(Map.AddName('foo')).ToBe(0);
    Expect<Integer>(Map.AddName('bar')).ToBe(1);
  finally
    Map.Free;
  end;
end;

procedure TSourceMapTests.TestBasicMapping;
var
  Map: TGocciaSourceMap;
begin
  Map := TGocciaSourceMap.Create;
  try
    Map.AddSource('input.js');
    Expect<Integer>(Map.SegmentCount).ToBe(0);
    Map.AddMapping(1, 0, 0, 0, 0);
    Expect<Integer>(Map.SegmentCount).ToBe(1);
    Map.AddMapping(1, 5, 0, 0, 5);
    Expect<Integer>(Map.SegmentCount).ToBe(2);
  finally
    Map.Free;
  end;
end;

procedure TSourceMapTests.TestTranslateExactMatch;
var
  Map: TGocciaSourceMap;
  SrcLine, SrcCol: Integer;
begin
  Map := TGocciaSourceMap.Create;
  try
    Map.AddSource('input.js');
    // Generated line 1, column 0 (0-based) -> source line 10 (0-based), column 5 (0-based)
    Map.AddMapping(1, 0, 0, 10, 5);

    // Translate takes 1-based input (matching parser convention).
    // Column 1 (1-based) matches generated column 0 (0-based).
    // Returns 1-based: source line 11, source col 5 + (1 - 0) = 6
    Expect<Boolean>(Map.Translate(1, 1, SrcLine, SrcCol)).ToBe(True);
    Expect<Integer>(SrcLine).ToBe(11);
    Expect<Integer>(SrcCol).ToBe(6);
  finally
    Map.Free;
  end;
end;

procedure TSourceMapTests.TestTranslateColumnOffset;
var
  Map: TGocciaSourceMap;
  SrcLine, SrcCol: Integer;
begin
  Map := TGocciaSourceMap.Create;
  try
    Map.AddSource('input.js');
    // Mapping at gen line 1, col 0 (0-based) -> source line 10, col 5 (0-based)
    Map.AddMapping(1, 0, 0, 10, 5);

    // Query at gen line 1, col 4 (1-based) -> source col = 5 + (4 - 0) = 9 (1-based)
    Expect<Boolean>(Map.Translate(1, 4, SrcLine, SrcCol)).ToBe(True);
    Expect<Integer>(SrcLine).ToBe(11);
    Expect<Integer>(SrcCol).ToBe(9);
  finally
    Map.Free;
  end;
end;

procedure TSourceMapTests.TestTranslateNoMappings;
var
  Map: TGocciaSourceMap;
  SrcLine, SrcCol: Integer;
begin
  Map := TGocciaSourceMap.Create;
  try
    Expect<Boolean>(Map.Translate(1, 0, SrcLine, SrcCol)).ToBe(False);
  finally
    Map.Free;
  end;
end;

procedure TSourceMapTests.TestTranslateFallbackToPrecedingLine;
var
  Map: TGocciaSourceMap;
  SrcLine, SrcCol: Integer;
begin
  Map := TGocciaSourceMap.Create;
  try
    Map.AddSource('input.js');
    // Only a mapping on line 1 -> source line 10 (0-based)
    Map.AddMapping(1, 0, 0, 10, 0);

    // Query on line 3 (1-based) should fall back to the line 1 mapping.
    // Returns 1-based: source line = 10 + 1 + (3 - 1) = 13
    Expect<Boolean>(Map.Translate(3, 5, SrcLine, SrcCol)).ToBe(True);
    Expect<Integer>(SrcLine).ToBe(13);
    Expect<Integer>(SrcCol).ToBe(5);
  finally
    Map.Free;
  end;
end;

procedure TSourceMapTests.TestToJSONStructure;
var
  Map: TGocciaSourceMap;
  JSON: string;
begin
  Map := TGocciaSourceMap.Create('output.js');
  try
    Map.AddSource('input.js');
    Map.AddMapping(1, 0, 0, 0, 0);
    JSON := Map.ToJSON;

    // Verify JSON structure contains required fields
    Expect<Boolean>(Pos('"version":3', JSON) > 0).ToBe(True);
    Expect<Boolean>(Pos('"file":"output.js"', JSON) > 0).ToBe(True);
    Expect<Boolean>(Pos('"sources":["input.js"]', JSON) > 0).ToBe(True);
    Expect<Boolean>(Pos('"names":[]', JSON) > 0).ToBe(True);
    Expect<Boolean>(Pos('"mappings":"', JSON) > 0).ToBe(True);
  finally
    Map.Free;
  end;
end;

procedure TSourceMapTests.TestToJSONMappings;
var
  Map: TGocciaSourceMap;
  JSON: string;
begin
  Map := TGocciaSourceMap.Create;
  try
    Map.AddSource('input.js');
    // Single mapping: gen line 1, col 0, source 0, line 0, col 0
    // Delta encoding: all zeros -> VLQ "AAAA"
    Map.AddMapping(1, 0, 0, 0, 0);
    JSON := Map.ToJSON;
    Expect<Boolean>(Pos('"mappings":"AAAA"', JSON) > 0).ToBe(True);
  finally
    Map.Free;
  end;
end;

procedure TSourceMapTests.TestToJSONSourcesContent;
var
  Map: TGocciaSourceMap;
  JSON: string;
begin
  Map := TGocciaSourceMap.Create;
  try
    Map.AddSource('input.js');
    Map.SetSourceContent(0, 'const x = 1;');
    Map.AddMapping(1, 0, 0, 0, 0);
    JSON := Map.ToJSON;
    Expect<Boolean>(Pos('"sourcesContent":["const x = 1;"]', JSON) > 0).ToBe(True);
  finally
    Map.Free;
  end;
end;

procedure TSourceMapTests.TestToJSONNoContentWhenEmpty;
var
  Map: TGocciaSourceMap;
  JSON: string;
begin
  Map := TGocciaSourceMap.Create;
  try
    Map.AddSource('input.js');
    Map.AddMapping(1, 0, 0, 0, 0);
    JSON := Map.ToJSON;
    // sourcesContent should not appear when no content is set
    Expect<Boolean>(Pos('sourcesContent', JSON) > 0).ToBe(False);
  finally
    Map.Free;
  end;
end;

// Build a source map, serialize to JSON, parse with consumer, verify positions
procedure TSourceMapTests.TestRoundTripThroughConsumer;
var
  Map: TGocciaSourceMap;
  Consumer: TGocciaSourceMapConsumer;
  JSON: string;
  SourceFile: string;
  SrcLine, SrcCol: Integer;
begin
  Map := TGocciaSourceMap.Create('output.js');
  try
    Map.AddSource('input.js');
    Map.AddMapping(1, 0, 0, 0, 0);     // gen 1:0 -> source 0:0
    Map.AddMapping(1, 10, 0, 5, 3);    // gen 1:10 -> source 5:3
    Map.AddMapping(2, 0, 0, 10, 0);    // gen 2:0 -> source 10:0
    JSON := Map.ToJSON;
  finally
    Map.Free;
  end;

  Consumer := TGocciaSourceMapConsumer.CreateFromJSON(JSON);
  try
    // First mapping
    Expect<Boolean>(Consumer.Translate(1, 0, SourceFile, SrcLine, SrcCol)).ToBe(True);
    Expect<string>(SourceFile).ToBe('input.js');
    Expect<Integer>(SrcLine).ToBe(0);
    Expect<Integer>(SrcCol).ToBe(0);

    // Second mapping
    Expect<Boolean>(Consumer.Translate(1, 10, SourceFile, SrcLine, SrcCol)).ToBe(True);
    Expect<string>(SourceFile).ToBe('input.js');
    Expect<Integer>(SrcLine).ToBe(5);
    Expect<Integer>(SrcCol).ToBe(3);

    // Third mapping
    Expect<Boolean>(Consumer.Translate(2, 0, SourceFile, SrcLine, SrcCol)).ToBe(True);
    Expect<string>(SourceFile).ToBe('input.js');
    Expect<Integer>(SrcLine).ToBe(10);
    Expect<Integer>(SrcCol).ToBe(0);
  finally
    Consumer.Free;
  end;
end;

procedure TSourceMapTests.TestCreateFromFilePreservesUTF8;
const
  SOURCE_NAME = 'caf' + #$00E9 + '.js';
  MAPPING_NAME = 'd' + #$00E9 + 'j' + #$00E0;
  JSON_TEXT = '{"version":3,"file":"out.js","sources":["' +
    SOURCE_NAME + '"],"names":["' + MAPPING_NAME +
    '"],"mappings":"AAAAA"}';
var
  Consumer: TGocciaSourceMapConsumer;
  FilePath: string;
  Name: string;
  SourceFile: string;
  SrcCol: Integer;
  SrcLine: Integer;
begin
  FilePath := UniqueTempFileName('goccia-source-map-');
  WriteFixtureFile(FilePath, JSON_TEXT);
  try
    Consumer := TGocciaSourceMapConsumer.CreateFromFile(FilePath);
    try
      Expect<Boolean>(Consumer.TranslateWithName(1, 0, SourceFile,
        SrcLine, SrcCol, Name)).ToBe(True);
      Expect<string>(SourceFile).ToBe(SOURCE_NAME);
      Expect<string>(Name).ToBe(MAPPING_NAME);
    finally
      Consumer.Free;
    end;
  finally
    DeleteFile(FilePath);
  end;
end;

procedure TSourceMapTests.TestRoundTripWithNames;
var
  Map: TGocciaSourceMap;
  Consumer: TGocciaSourceMapConsumer;
  JSON: string;
  SourceFile, Name: string;
  SrcLine, SrcCol: Integer;
  NameIdx: Integer;
begin
  Map := TGocciaSourceMap.Create('output.js');
  try
    Map.AddSource('input.js');
    NameIdx := Map.AddName('myFunction');
    Map.AddMapping(1, 0, 0, 5, 0, NameIdx);
    JSON := Map.ToJSON;
  finally
    Map.Free;
  end;

  Consumer := TGocciaSourceMapConsumer.CreateFromJSON(JSON);
  try
    Expect<Boolean>(Consumer.TranslateWithName(1, 0, SourceFile,
      SrcLine, SrcCol, Name)).ToBe(True);
    Expect<string>(Name).ToBe('myFunction');
    Expect<Integer>(SrcLine).ToBe(5);
    Expect<Integer>(SrcCol).ToBe(0);
  finally
    Consumer.Free;
  end;
end;

procedure TSourceMapTests.TestToInlineComment;
const
  PREFIX = '//# sourceMappingURL=data:application/json;charset=utf-8;base64,';
var
  Map: TGocciaSourceMap;
  Comment, Decoded: string;
  Payload: TBytes;
  ErrorOffset: Integer;
begin
  Map := TGocciaSourceMap.Create('output.js');
  try
    { a name the payload must carry as UTF-8 (#2893) }
    Map.AddSource('caf'#$00E9'-'#$4E2D'.js');
    Map.AddMapping(1, 0, 0, 0, 0);
    Comment := Map.ToInlineComment;
    Expect<Boolean>(Pos(PREFIX, Comment) = 1).ToBe(True);
    Expect<Boolean>(TryDecodeBase64Standard(Copy(Comment, Length(PREFIX) + 1, MaxInt), Payload)).ToBe(True);
    Expect<Boolean>(TryDecodeUTF8(Payload, Decoded, ErrorOffset)).ToBe(True);
    Expect<Boolean>(Pos('"caf'#$00E9'-'#$4E2D'.js"', Decoded) > 0).ToBe(True);
  finally
    Map.Free;
  end;
end;

procedure TSourceMapTests.TestMultipleSourceFiles;
var
  Map: TGocciaSourceMap;
  Consumer: TGocciaSourceMapConsumer;
  JSON: string;
  SourceFile: string;
  SrcLine, SrcCol: Integer;
  SrcA, SrcB: Integer;
begin
  Map := TGocciaSourceMap.Create('bundle.js');
  try
    SrcA := Map.AddSource('a.js');
    SrcB := Map.AddSource('b.js');
    Map.AddMapping(1, 0, SrcA, 0, 0);   // gen 1:0 -> a.js 0:0
    Map.AddMapping(2, 0, SrcB, 10, 5);  // gen 2:0 -> b.js 10:5
    JSON := Map.ToJSON;
  finally
    Map.Free;
  end;

  Consumer := TGocciaSourceMapConsumer.CreateFromJSON(JSON);
  try
    Expect<Boolean>(Consumer.Translate(1, 0, SourceFile, SrcLine, SrcCol)).ToBe(True);
    Expect<string>(SourceFile).ToBe('a.js');
    Expect<Integer>(SrcLine).ToBe(0);

    Expect<Boolean>(Consumer.Translate(2, 0, SourceFile, SrcLine, SrcCol)).ToBe(True);
    Expect<string>(SourceFile).ToBe('b.js');
    Expect<Integer>(SrcLine).ToBe(10);
    Expect<Integer>(SrcCol).ToBe(5);
  finally
    Consumer.Free;
  end;
end;

procedure TSourceMapTests.TestSemicolonSeparatedLines;
var
  Map: TGocciaSourceMap;
  JSON: string;
  MappingsStart, MappingsEnd: Integer;
  Mappings: string;
begin
  Map := TGocciaSourceMap.Create;
  try
    Map.AddSource('input.js');
    // Mapping on line 1 and line 3 — line 2 is empty, should produce a ';'
    Map.AddMapping(1, 0, 0, 0, 0);
    Map.AddMapping(3, 0, 0, 2, 0);
    JSON := Map.ToJSON;

    // Extract the mappings value
    MappingsStart := Pos('"mappings":"', JSON);
    Expect<Boolean>(MappingsStart > 0).ToBe(True);
    MappingsStart := MappingsStart + Length('"mappings":"');
    MappingsEnd := MappingsStart;
    while (MappingsEnd <= Length(JSON)) and (JSON[MappingsEnd] <> '"') do
      Inc(MappingsEnd);
    Mappings := Copy(JSON, MappingsStart, MappingsEnd - MappingsStart);

    // Should have at least one semicolon separator for the empty line 2
    Expect<Boolean>(Pos(';;', Mappings) > 0).ToBe(True);
  finally
    Map.Free;
  end;
end;

procedure TSourceMapTests.TestClonePreservesTranslation;
var
  Original, Cloned: TGocciaSourceMap;
  SrcLine, SrcCol: Integer;
begin
  Original := TGocciaSourceMap.Create('output.js');
  try
    Original.AddSource('input.jsx');
    Original.SetSourceContent(0, 'original content');
    Original.AddMapping(1, 0, 0, 0, 0);     // gen 1:0 -> source 0:0
    Original.AddMapping(2, 5, 0, 10, 3);    // gen 2:5 -> source 10:3

    Cloned := Original.Clone;
  finally
    Original.Free;
  end;

  // Verify the clone works independently after original is freed
  try
    Expect<Integer>(Cloned.Version).ToBe(3);
    Expect<Integer>(Cloned.SegmentCount).ToBe(2);

    // Translate first mapping: gen 1:0 -> source line 1 (1-based), col 0
    Expect<Boolean>(Cloned.Translate(1, 0, SrcLine, SrcCol)).ToBe(True);
    Expect<Integer>(SrcLine).ToBe(1);

    // Translate second mapping: gen 2:5 -> source line 11 (1-based), col 3+(5-5)=3
    Expect<Boolean>(Cloned.Translate(2, 5, SrcLine, SrcCol)).ToBe(True);
    Expect<Integer>(SrcLine).ToBe(11);
    Expect<Integer>(SrcCol).ToBe(3);
  finally
    Cloned.Free;
  end;
end;

procedure TSourceMapTests.TestTranslateAdjacentSegmentBoundary;
var
  Map: TGocciaSourceMap;
  SrcLine, SrcCol: Integer;
begin
  Map := TGocciaSourceMap.Create('output.js');
  try
    Map.AddSource('input.jsx');
    Map.AddMapping(1, 0, 0, 0, 0);
    Map.AddMapping(1, 5, 0, 0, 10);

    Expect<Integer>(Map.Segments[1].GeneratedColumn).ToBe(5);
    Expect<Integer>(Map.Segments[1].SourceColumn).ToBe(10);

    // 1-based column 5 (0-based 4) precedes the segment at 0-based column 5.
    Expect<Boolean>(Map.Translate(1, 5, SrcLine, SrcCol)).ToBe(True);
    Expect<Integer>(SrcLine).ToBe(1);
    Expect<Integer>(SrcCol).ToBe(5);

    // 1-based column 6 (0-based 5) lands on the second segment.
    Expect<Boolean>(Map.Translate(1, 6, SrcLine, SrcCol)).ToBe(True);
    Expect<Integer>(SrcLine).ToBe(1);
    Expect<Integer>(SrcCol).ToBe(11);

    // Column 0 means that the caller does not know the column.
    Expect<Boolean>(Map.Translate(1, 0, SrcLine, SrcCol)).ToBe(True);
    Expect<Integer>(SrcLine).ToBe(1);
    Expect<Integer>(SrcCol).ToBe(0);
  finally
    Map.Free;
  end;
end;

procedure TSourceMapTests.TestTranslateAmongManySegmentsOfALine;
const
  SEGMENTS = 1000;
var
  Map: TGocciaSourceMap;
  I, SrcLine, SrcCol, Wrong: Integer;
begin
  Map := TGocciaSourceMap.Create('output.js');
  try
    Map.AddSource('input.jsx');
    // One line, a segment every 10 columns from column 5 on, each from a source
    // line of its own; then a line below that has none.
    for I := 0 to SEGMENTS - 1 do
      Map.AddMapping(2, 5 + I * 10, 0, I, 100);

    Expect<Boolean>(Map.Translate(1, 1, SrcLine, SrcCol)).ToBe(False);
    // Before the line's first segment: that segment's line.
    Expect<Boolean>(Map.Translate(2, 1, SrcLine, SrcCol)).ToBe(True);
    Expect<Integer>(SrcLine).ToBe(1);
    Expect<Integer>(SrcCol).ToBe(96);

    Wrong := 0;
    for I := 0 to SEGMENTS * 10 - 1 do
      if not Map.Translate(2, 6 + I, SrcLine, SrcCol) or
         (SrcLine <> 1 + I div 10) or (SrcCol <> 101 + I mod 10) then
        Inc(Wrong);
    Expect<Integer>(Wrong).ToBe(0);

    Expect<Boolean>(Map.Translate(4, 7, SrcLine, SrcCol)).ToBe(True);
    Expect<Integer>(SrcLine).ToBe(SEGMENTS + 2);
    Expect<Integer>(SrcCol).ToBe(7);
  finally
    Map.Free;
  end;
end;

begin
  TestRunnerProgram.AddSuite(TSourceMapTests.Create('SourceMap'));
  RunGocciaTests;
  ExitCode := TestResultToExitCode;
end.
