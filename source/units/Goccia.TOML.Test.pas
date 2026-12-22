program Goccia.TOML.Test;

{$I Goccia.inc}

uses
  SysUtils,

  TestingPascalLibrary,

  Goccia.DataTree,
  Goccia.TestSetup,
  Goccia.TOML;

type
  TTOMLParserTests = class(TTestSuite)
  private
    function GetChildOrFail(const AParent: TGocciaTOMLNode;
      const AKey: string): TGocciaTOMLNode;
    procedure TestParseDocumentNormalizesCRLFInMultilineStrings;
    procedure TestParseDocumentPreservesUnicodeEscapeSequences;
    procedure TestParseDocumentPreservesUnicodeKeysAndValues;
    procedure TestParseDocumentTracksScalarKinds;
    procedure TestParseDocumentTracksArrayElementKinds;
    procedure TestParseDocumentCleansAbruptContainerNodes;
    procedure TestPrepareInputPollsLongInput;
    procedure TestParseStringsPollLongValues;
    procedure TestSkipBlankLinesAndCommentsPolls;
  public
    procedure SetupTests; override;
  end;

type
  ETOMLWorkLimitStop = class(Exception);

var
  GTOMLWorkPollCount: Integer;
  GTOMLWorkStopAfter: Integer;

procedure CountTOMLDataWork;
begin
  Inc(GTOMLWorkPollCount);
  if (GTOMLWorkStopAfter > 0) and (GTOMLWorkPollCount >= GTOMLWorkStopAfter) then
    raise ETOMLWorkLimitStop.Create('stopped by test work guard');
end;

procedure TTOMLParserTests.SetupTests;
begin
  Test('ParseDocument tracks scalar kinds',
    TestParseDocumentTracksScalarKinds);
  Test('ParseDocument tracks array element kinds',
    TestParseDocumentTracksArrayElementKinds);
  Test('ParseDocument normalizes CRLF in multiline strings',
    TestParseDocumentNormalizesCRLFInMultilineStrings);
  Test('ParseDocument preserves Unicode escape sequences',
    TestParseDocumentPreservesUnicodeEscapeSequences);
  Test('ParseDocument preserves Unicode keys and values',
    TestParseDocumentPreservesUnicodeKeysAndValues);
  Test('ParseDocument cleans abrupt container nodes',
    TestParseDocumentCleansAbruptContainerNodes);
  Test('PrepareInput polls before reporting a late control character',
    TestPrepareInputPollsLongInput);
  Test('ParseBasicString and ParseLiteralString poll inside long strings',
    TestParseStringsPollLongValues);
  Test('SkipBlankLinesAndComments polls inside long comment runs',
    TestSkipBlankLinesAndCommentsPolls);
end;

procedure TTOMLParserTests.TestParseDocumentCleansAbruptContainerNodes;
const
  MALFORMED_DOCUMENTS: array[0..1] of string = (
    'items = [1, { nested = true } missing-close',
    'item = { nested = [1, 2] missing-close'
  );
var
  CleanNode: TGocciaTOMLNode;
  I: Integer;
  Parser: TGocciaTOMLParser;
  RaisedExpected: Boolean;
  Root: TGocciaTOMLNode;
begin
  Parser := TGocciaTOMLParser.Create;
  try
    for I := Low(MALFORMED_DOCUMENTS) to High(MALFORMED_DOCUMENTS) do
    begin
      RaisedExpected := False;
      try
        Parser.ParseDocument(MALFORMED_DOCUMENTS[I]);
      except
        on EGocciaTOMLParseError do
          RaisedExpected := True;
      end;
      Expect<Boolean>(RaisedExpected).ToBe(True);

      Root := Parser.ParseDocument('clean = true' + sLineBreak);
      try
        Expect<Integer>(Root.Children.Count).ToBe(1);
        CleanNode := GetChildOrFail(Root, 'clean');
        Expect<string>(CleanNode.CanonicalValue).ToBe('true');
      finally
        Root.Free;
      end;
    end;
  finally
    Parser.Free;
  end;
end;

function TTOMLParserTests.GetChildOrFail(const AParent: TGocciaTOMLNode;
  const AKey: string): TGocciaTOMLNode;
begin
  if not AParent.Children.TryGetValue(AKey, Result) then
    raise Exception.Create('Missing TOML key: ' + AKey);
end;

procedure TTOMLParserTests.TestParseDocumentTracksScalarKinds;
var
  CountNode: TGocciaTOMLNode;
  Parser: TGocciaTOMLParser;
  RatioNode: TGocciaTOMLNode;
  ReleaseNode: TGocciaTOMLNode;
  Root: TGocciaTOMLNode;
  TitleNode: TGocciaTOMLNode;
begin
  Parser := TGocciaTOMLParser.Create;
  try
    Root := Parser.ParseDocument(
      'title = "goccia"' + sLineBreak +
      'count = 42' + sLineBreak +
      'ratio = 3.5' + sLineBreak +
      'release = 2026-04-04 12:30:45Z' + sLineBreak);
    try
      TitleNode := GetChildOrFail(Root, 'title');
      CountNode := GetChildOrFail(Root, 'count');
      RatioNode := GetChildOrFail(Root, 'ratio');
      ReleaseNode := GetChildOrFail(Root, 'release');

      Expect<Integer>(Ord(TitleNode.ScalarKind)).ToBe(Ord(tskString));
      Expect<string>(TitleNode.CanonicalValue).ToBe('goccia');

      Expect<Integer>(Ord(CountNode.ScalarKind)).ToBe(Ord(tskInteger));
      Expect<string>(CountNode.CanonicalValue).ToBe('42');

      Expect<Integer>(Ord(RatioNode.ScalarKind)).ToBe(Ord(tskFloat));
      Expect<string>(RatioNode.CanonicalValue).ToBe('3.5');

      Expect<Integer>(Ord(ReleaseNode.ScalarKind)).ToBe(Ord(tskDateTime));
      Expect<string>(ReleaseNode.CanonicalValue).ToBe('2026-04-04T12:30:45Z');
    finally
      Root.Free;
    end;
  finally
    Parser.Free;
  end;
end;

procedure TTOMLParserTests.TestParseDocumentTracksArrayElementKinds;
var
  ItemsNode: TGocciaTOMLNode;
  NestedNode: TGocciaTOMLNode;
  Parser: TGocciaTOMLParser;
  Root: TGocciaTOMLNode;
begin
  Parser := TGocciaTOMLParser.Create;
  try
    Root := Parser.ParseDocument(
      'items = [1, 1.5, 07:32, { nested = true }]' + sLineBreak);
    try
      ItemsNode := GetChildOrFail(Root, 'items');
      Expect<Integer>(Ord(ItemsNode.Kind)).ToBe(Ord(tnkArray));
      Expect<Integer>(ItemsNode.Items.Count).ToBe(4);

      Expect<Integer>(Ord(ItemsNode.Items[0].ScalarKind)).ToBe(Ord(tskInteger));
      Expect<string>(ItemsNode.Items[0].CanonicalValue).ToBe('1');

      Expect<Integer>(Ord(ItemsNode.Items[1].ScalarKind)).ToBe(Ord(tskFloat));
      Expect<string>(ItemsNode.Items[1].CanonicalValue).ToBe('1.5');

      Expect<Integer>(Ord(ItemsNode.Items[2].ScalarKind)).ToBe(Ord(tskTimeLocal));
      Expect<string>(ItemsNode.Items[2].CanonicalValue).ToBe('07:32:00');

      NestedNode := GetChildOrFail(ItemsNode.Items[3], 'nested');
      Expect<Integer>(Ord(NestedNode.ScalarKind)).ToBe(Ord(tskBool));
      Expect<string>(NestedNode.CanonicalValue).ToBe('true');
    finally
      Root.Free;
    end;
  finally
    Parser.Free;
  end;
end;

procedure TTOMLParserTests.TestParseDocumentNormalizesCRLFInMultilineStrings;
var
  BasicNode: TGocciaTOMLNode;
  LiteralNode: TGocciaTOMLNode;
  Parser: TGocciaTOMLParser;
  Root: TGocciaTOMLNode;
begin
  Parser := TGocciaTOMLParser.Create;
  try
    Root := Parser.ParseDocument(
      'basic = """' + #13#10 +
      'Roses are red' + #13#10 +
      'Violets are blue' + #13#10 +
      '"""' + #13#10 +
      'literal = ''''''' + #13#10 +
      'C:\Users\nodejs\templates' + #13#10 +
      'Line two' + #13#10 +
      '''''''' + #13#10);
    try
      BasicNode := GetChildOrFail(Root, 'basic');
      LiteralNode := GetChildOrFail(Root, 'literal');

      Expect<string>(BasicNode.CanonicalValue).ToBe(
        'Roses are red' + #10 + 'Violets are blue' + #10);
      Expect<string>(LiteralNode.CanonicalValue).ToBe(
        'C:\Users\nodejs\templates' + #10 + 'Line two' + #10);
    finally
      Root.Free;
    end;
  finally
    Parser.Free;
  end;
end;

procedure TTOMLParserTests.TestParseDocumentPreservesUnicodeKeysAndValues;
var
  NameKey: string;
  NameNode: TGocciaTOMLNode;
  NameValue: string;
  Parser: TGocciaTOMLParser;
  QuotedKey: string;
  QuotedNode: TGocciaTOMLNode;
  Root: TGocciaTOMLNode;
  SourceText: string;
begin
  NameKey := 'name';
  NameValue := 'Jos' + #$00E9;
  QuotedKey := 'd' + #$00E9 + 'j' + #$00E0;
  SourceText :=
    NameKey + ' = "' + NameValue + '"' + #10 +
    '"' + QuotedKey + '" = "vu"' + #10;

  Parser := TGocciaTOMLParser.Create;
  try
    Root := Parser.ParseDocument(SourceText);
    try
      NameNode := GetChildOrFail(Root, NameKey);
      QuotedNode := GetChildOrFail(Root, QuotedKey);

      Expect<string>(NameNode.CanonicalValue).ToBe(NameValue);
      Expect<string>(QuotedNode.CanonicalValue).ToBe('vu');
    finally
      Root.Free;
    end;
  finally
    Parser.Free;
  end;
end;

procedure TTOMLParserTests.TestParseDocumentPreservesUnicodeEscapeSequences;
var
  AstralNode: TGocciaTOMLNode;
  DeltaNode: TGocciaTOMLNode;
  EscapedKeyNode: TGocciaTOMLNode;
  Parser: TGocciaTOMLParser;
  Root: TGocciaTOMLNode;
begin
  Parser := TGocciaTOMLParser.Create;
  try
    Root := Parser.ParseDocument(
      'delta = "\u03B4"' + #10 +
      '"caf\u00E9" = "ok"' + #10 +
      'astral = "\U00010AF1"' + #10);
    try
      DeltaNode := GetChildOrFail(Root, 'delta');
      EscapedKeyNode := GetChildOrFail(Root, 'caf' + #$00E9);
      AstralNode := GetChildOrFail(Root, 'astral');

      Expect<string>(DeltaNode.CanonicalValue).ToBe(#$03B4);
      Expect<string>(EscapedKeyNode.CanonicalValue).ToBe('ok');
      Expect<string>(AstralNode.CanonicalValue).ToBe(#$D802#$DEF1);
    finally
      Root.Free;
    end;
  finally
    Parser.Free;
  end;
end;

procedure TTOMLParserTests.TestPrepareInputPollsLongInput;
var
  Parser: TGocciaTOMLParser;
  Previous: TGocciaDataProc;
  Stopped: Boolean;
begin
  Previous := DataTreeGuards.CheckWork;
  Parser := TGocciaTOMLParser.Create;
  try
    DataTreeGuards.CheckWork := @CountTOMLDataWork;
    GTOMLWorkPollCount := 0;
    GTOMLWorkStopAfter := 1;
    Stopped := False;
    try
      Parser.ParseDocument(StringOfChar(' ', DATA_WORK_POLL_CHARS * 3) + #1).Free;
    except
      on ETOMLWorkLimitStop do
        Stopped := True;
    end;
    Expect<Boolean>(Stopped).ToBe(True);
  finally
    DataTreeGuards.CheckWork := Previous;
    Parser.Free;
  end;
end;

procedure TTOMLParserTests.TestParseStringsPollLongValues;
var
  BasicPolls, LiteralPolls, MultilineBasicPolls, MultilineLiteralPolls,
    PreparePolls: Integer;
  LongBody: string;
  Parser: TGocciaTOMLParser;
  Previous: TGocciaDataProc;
  Root: TGocciaTOMLNode;
  Stopped: Boolean;
begin
  Previous := DataTreeGuards.CheckWork;
  Parser := TGocciaTOMLParser.Create;
  LongBody := StringOfChar('x', DATA_WORK_POLL_CHARS * 3);
  try
    DataTreeGuards.CheckWork := @CountTOMLDataWork;
    // PrepareInput polls once per DATA_WORK_POLL_CHARS; the string scan adds
    // another poll per DATA_WORK_POLL_CHARS beyond that.
    PreparePolls := Length(LongBody) div DATA_WORK_POLL_CHARS;

    GTOMLWorkPollCount := 0;
    GTOMLWorkStopAfter := 0;
    Root := Parser.ParseDocument('a = "' + LongBody + '"' + #10);
    Root.Free;
    BasicPolls := GTOMLWorkPollCount;
    Expect<Boolean>(BasicPolls >= PreparePolls * 2).ToBe(True);

    GTOMLWorkPollCount := 0;
    GTOMLWorkStopAfter := 0;
    Root := Parser.ParseDocument('a = ''' + LongBody + '''' + #10);
    Root.Free;
    LiteralPolls := GTOMLWorkPollCount;
    Expect<Boolean>(LiteralPolls >= PreparePolls * 2).ToBe(True);

    GTOMLWorkPollCount := 0;
    GTOMLWorkStopAfter := 0;
    Root := Parser.ParseDocument('a = """' + #10 + LongBody + '"""' + #10);
    Root.Free;
    MultilineBasicPolls := GTOMLWorkPollCount;
    Expect<Boolean>(MultilineBasicPolls >= PreparePolls * 2).ToBe(True);

    GTOMLWorkPollCount := 0;
    GTOMLWorkStopAfter := 0;
    Root := Parser.ParseDocument('a = ''''''' + #10 + LongBody + '''''''' + #10);
    Root.Free;
    MultilineLiteralPolls := GTOMLWorkPollCount;
    Expect<Boolean>(MultilineLiteralPolls >= PreparePolls * 2).ToBe(True);

    // Stop after PrepareInput finishes, inside ParseBasicString.
    GTOMLWorkPollCount := 0;
    GTOMLWorkStopAfter := PreparePolls + 2;
    Stopped := False;
    try
      Parser.ParseDocument('a = "' + LongBody + '"' + #10).Free;
    except
      on ETOMLWorkLimitStop do
        Stopped := True;
    end;
    Expect<Boolean>(Stopped).ToBe(True);
  finally
    DataTreeGuards.CheckWork := Previous;
    Parser.Free;
  end;
end;

procedure TTOMLParserTests.TestSkipBlankLinesAndCommentsPolls;
var
  Comments: string;
  I, PreparePolls: Integer;
  Parser: TGocciaTOMLParser;
  Previous: TGocciaDataProc;
  Root: TGocciaTOMLNode;
  Stopped: Boolean;
begin
  Previous := DataTreeGuards.CheckWork;
  Parser := TGocciaTOMLParser.Create;
  Comments := '';
  for I := 1 to DATA_WORK_POLL_CHARS do
    Comments := Comments + '# c' + #10;
  try
    DataTreeGuards.CheckWork := @CountTOMLDataWork;
    PreparePolls := Length(Comments) div DATA_WORK_POLL_CHARS;

    GTOMLWorkPollCount := 0;
    GTOMLWorkStopAfter := 0;
    Root := Parser.ParseDocument(Comments + 'a = 1' + #10);
    Root.Free;
    Expect<Boolean>(GTOMLWorkPollCount >= PreparePolls * 2).ToBe(True);

    // Stop after PrepareInput finishes, inside SkipBlankLinesAndComments.
    GTOMLWorkPollCount := 0;
    GTOMLWorkStopAfter := PreparePolls + 2;
    Stopped := False;
    try
      Parser.ParseDocument(Comments + 'a = 1' + #10).Free;
    except
      on ETOMLWorkLimitStop do
        Stopped := True;
    end;
    Expect<Boolean>(Stopped).ToBe(True);
  finally
    DataTreeGuards.CheckWork := Previous;
    Parser.Free;
  end;
end;

begin
  TestRunnerProgram.AddSuite(TTOMLParserTests.Create('TOML Parser'));
  RunGocciaTests;
  ExitCode := TestResultToExitCode;
end.
