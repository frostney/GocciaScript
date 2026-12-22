program Goccia.YAML.Events.Test;

{$I Goccia.inc}

uses
  SysUtils,

  TestingPascalLibrary,

  Goccia.DataTree,
  Goccia.TestSetup,
  Goccia.YAML.Events,
  Goccia.YAML.Scanner;

type
  TYAMLEventParserTests = class(TTestSuite)
  private
    function EventLines(const AText: string): string;
    function ErrorMessage(const AText: string): string;
    procedure TestBlockMappingWithAnchorAndAlias;
    procedure TestFlowSequencePairIsAFlowMapping;
    procedure TestExplicitKeyHoldsABlockSequence;
    procedure TestNodePropertiesGoToTheFirstKey;
    procedure TestCRLFBreaksReadAsLineFeeds;
    procedure TestSurrogatePairEscapesSpellOneCharacter;
    procedure TestDirectivesNeedADocumentStart;
    procedure TestErrorsNameTheirLine;
    procedure TestUnknownAliasIsAnError;
    procedure TestScannerPollsLongSpans;
  public
    procedure SetupTests; override;
  end;

type
  EYAMLWorkLimitStop = class(Exception);

var
  GYAMLWorkPollCount: Integer;
  GYAMLWorkStopAfter: Integer;

procedure CountYAMLDataWork;
begin
  Inc(GYAMLWorkPollCount);
  if (GYAMLWorkStopAfter > 0) and (GYAMLWorkPollCount >= GYAMLWorkStopAfter) then
    raise EYAMLWorkLimitStop.Create('stopped by test work guard');
end;

procedure TYAMLEventParserTests.SetupTests;
begin
  Test('a block mapping with an anchor and an alias',
    TestBlockMappingWithAnchorAndAlias);
  Test('a pair in a flow sequence is a flow mapping',
    TestFlowSequencePairIsAFlowMapping);
  Test('an explicit key holds a block sequence',
    TestExplicitKeyHoldsABlockSequence);
  Test('node properties before a compact mapping go to its first key',
    TestNodePropertiesGoToTheFirstKey);
  Test('CRLF breaks read as line feeds', TestCRLFBreaksReadAsLineFeeds);
  Test('surrogate pair escapes spell one character',
    TestSurrogatePairEscapesSpellOneCharacter);
  Test('directives need a document start', TestDirectivesNeedADocumentStart);
  Test('errors name their line', TestErrorsNameTheirLine);
  Test('an unknown alias is an error', TestUnknownAliasIsAnError);
  Test('scanner polls inside control-character scans, long scalars and comments',
    TestScannerPollsLongSpans);
end;

{ the stream's events in test.event notation, one per line }
function TYAMLEventParserTests.EventLines(const AText: string): string;
var
  Event: TGocciaYAMLEvent;
  Events: TGocciaYAMLEventParser;
begin
  Result := '';
  Events := TGocciaYAMLEventParser.Create(AText);
  try
    repeat
      Event := Events.NextEvent;
      Result := Result + YAMLEventText(Event) + #10;
    until Event.Kind = yekStreamEnd;
  finally
    Events.Free;
  end;
end;

{ the message the event parser rejects AText with, '' when it reads it }
function TYAMLEventParserTests.ErrorMessage(const AText: string): string;
begin
  Result := '';
  try
    EventLines(AText);
  except
    on E: EGocciaYAMLParseError do
      Result := E.Message;
  end;
end;

procedure TYAMLEventParserTests.TestBlockMappingWithAnchorAndAlias;
begin
  Expect<string>(EventLines('a: &x 1' + #10 + 'b: *x' + #10)).ToBe(
    '+STR' + #10 + '+DOC' + #10 + '+MAP' + #10 + '=VAL :a' + #10 +
    '=VAL &x :1' + #10 + '=VAL :b' + #10 + '=ALI *x' + #10 + '-MAP' + #10 +
    '-DOC' + #10 + '-STR' + #10);
end;

procedure TYAMLEventParserTests.TestFlowSequencePairIsAFlowMapping;
begin
  Expect<string>(EventLines('[a: b, c]')).ToBe(
    '+STR' + #10 + '+DOC' + #10 + '+SEQ []' + #10 + '+MAP {}' + #10 +
    '=VAL :a' + #10 + '=VAL :b' + #10 + '-MAP' + #10 + '=VAL :c' + #10 +
    '-SEQ' + #10 + '-DOC' + #10 + '-STR' + #10);
end;

procedure TYAMLEventParserTests.TestExplicitKeyHoldsABlockSequence;
begin
  Expect<string>(EventLines('? - a' + #10 + ': b' + #10)).ToBe(
    '+STR' + #10 + '+DOC' + #10 + '+MAP' + #10 + '+SEQ' + #10 +
    '=VAL :a' + #10 + '-SEQ' + #10 + '=VAL :b' + #10 + '-MAP' + #10 +
    '-DOC' + #10 + '-STR' + #10);
end;

procedure TYAMLEventParserTests.TestNodePropertiesGoToTheFirstKey;
begin
  Expect<string>(EventLines('- &k !!str a: 1' + #10)).ToBe(
    '+STR' + #10 + '+DOC' + #10 + '+SEQ' + #10 + '+MAP' + #10 +
    '=VAL &k <tag:yaml.org,2002:str> :a' + #10 + '=VAL :1' + #10 +
    '-MAP' + #10 + '-SEQ' + #10 + '-DOC' + #10 + '-STR' + #10);
end;

procedure TYAMLEventParserTests.TestCRLFBreaksReadAsLineFeeds;
begin
  Expect<string>(EventLines('k: |' + #13#10 + '  one' + #13#10 + '  two' + #13#10)).ToBe(
    '+STR' + #10 + '+DOC' + #10 + '+MAP' + #10 + '=VAL :k' + #10 +
    '=VAL |one\ntwo\n' + #10 + '-MAP' + #10 + '-DOC' + #10 + '-STR' + #10);
end;

procedure TYAMLEventParserTests.TestSurrogatePairEscapesSpellOneCharacter;
begin
  Expect<string>(EventLines('"😀 \U0001F600"')).ToBe(
    '+STR' + #10 + '+DOC' + #10 + '=VAL "' + #$D83D#$DE00 + ' ' +
    #$D83D#$DE00 + #10 + '-DOC' + #10 + '-STR' + #10);
end;

procedure TYAMLEventParserTests.TestDirectivesNeedADocumentStart;
begin
  Expect<Boolean>(ErrorMessage('%YAML 1.2' + #10 + 'a: 1' + #10) <> '').ToBe(True);
  Expect<string>(ErrorMessage('%YAML 1.2' + #10 + '---' + #10 + 'a: 1' + #10)).ToBe('');
  Expect<Boolean>(ErrorMessage('%YAML 2.0' + #10 + '---' + #10 + 'a' + #10) <> '').ToBe(True);
end;

procedure TYAMLEventParserTests.TestErrorsNameTheirLine;
begin
  // a plain scalar cannot hold ": ", and an implicit key ends on its line
  Expect<Boolean>(Pos('Line 2, column', ErrorMessage('a: 1' + #10 + ' b: 2' + #10)) = 1).ToBe(True);
end;

procedure TYAMLEventParserTests.TestUnknownAliasIsAnError;
begin
  Expect<Boolean>(ErrorMessage('a: *missing' + #10) <> '').ToBe(True);
  // anchors belong to their own document
  Expect<Boolean>(ErrorMessage('--- &a x' + #10 + '--- *a' + #10) <> '').ToBe(True);
end;

procedure TYAMLEventParserTests.TestScannerPollsLongSpans;
var
  Body: string;
  Cases: array[0..5] of string;
  I, PreparePolls: Integer;
  Previous: TGocciaDataProc;
  Stopped: Boolean;
begin
  Previous := DataTreeGuards.CheckWork;
  Body := StringOfChar('x', DATA_WORK_POLL_CHARS * 3);
  PreparePolls := Length(Body) div DATA_WORK_POLL_CHARS;
  Cases[0] := 'a: ' + Body + #10;
  Cases[1] := 'a: "' + Body + '"' + #10;
  Cases[2] := 'a: ''' + Body + '''' + #10;
  Cases[3] := 'a: |' + #10 + '  ' + Body + #10;
  Cases[4] := 'a: >' + #10 + '  ' + Body + #10;
  Cases[5] := '#' + Body + #10 + 'a: 1' + #10;
  try
    DataTreeGuards.CheckWork := @CountYAMLDataWork;
    for I := Low(Cases) to High(Cases) do
    begin
      GYAMLWorkPollCount := 0;
      GYAMLWorkStopAfter := 0;
      EventLines(Cases[I]);
      Expect<Boolean>(GYAMLWorkPollCount >= PreparePolls * 2).ToBe(True);

      // Stop after RejectControlCharacters finishes, inside the token scan.
      GYAMLWorkPollCount := 0;
      GYAMLWorkStopAfter := PreparePolls + 2;
      Stopped := False;
      try
        EventLines(Cases[I]);
      except
        on EYAMLWorkLimitStop do
          Stopped := True;
      end;
      Expect<Boolean>(Stopped).ToBe(True);
    end;

    // Stop inside RejectControlCharacters before seeing a late control char.
    GYAMLWorkPollCount := 0;
    GYAMLWorkStopAfter := 1;
    Stopped := False;
    try
      EventLines(StringOfChar(' ', DATA_WORK_POLL_CHARS * 3) + #1);
    except
      on EYAMLWorkLimitStop do
        Stopped := True;
    end;
    Expect<Boolean>(Stopped).ToBe(True);
  finally
    DataTreeGuards.CheckWork := Previous;
  end;
end;

begin
  TestRunnerProgram.AddSuite(TYAMLEventParserTests.Create('YAML event parser'));
  RunGocciaTests;
  ExitCode := TestResultToExitCode;
end.
