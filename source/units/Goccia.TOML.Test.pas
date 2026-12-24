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
    procedure TestControlCharacterScanPollsWithoutACharge;
    procedure TestLongStringsChargeEveryPollChars;
    procedure TestCommentLinesChargeEveryPollChars;
    procedure TestShortLinesChargeOnlyTheirItems;
    procedure TestShortSpansOfOneLineChargeOnlyTheLine;
    procedure TestLongKeyPartsLookAtTheLimits;
    procedure TestMultilineCRLFCountsTwoCodeUnits;
    procedure TestLongNumbersChargeTheirValueScans;
    procedure TestKeyOfManyPartsIsParsedAndFreed;
    procedure TestErrorAfterKeyOfManyPartsIsAParseError;
  public
    procedure SetupTests; override;
  end;

type
  ETOMLPollStop = class(Exception);

var
  GChargedPolls, GFreePolls, GStopAtCharged, GStopAtFree: Integer;
  GParseFailed: Boolean;

procedure CountChargedPoll;
begin
  Inc(GChargedPolls);
  if GChargedPolls = GStopAtCharged then
    raise ETOMLPollStop.Create('stopped at a charged poll');
end;

procedure CountFreePoll;
begin
  Inc(GFreePolls);
  if GFreePolls = GStopAtFree then
    raise ETOMLPollStop.Create('stopped at a poll without a charge');
end;

{ parses AText with its charged polls (CheckDataWork) and its polls without a
  charge (CheckDataLimits) counted; the poll numbered AStopAtCharged or
  AStopAtFree (0: none) stops the parse, as a spent limit does. True when it
  stopped; GParseFailed when the text was refused instead }
function ParseCountingPolls(const AText: string;
  const AStopAtCharged, AStopAtFree: Integer): Boolean;
var
  Parser: TGocciaTOMLParser;
  Saved: TGocciaDataTreeGuards;
begin
  Saved := DataTreeGuards;
  Parser := TGocciaTOMLParser.Create;
  try
    DataTreeGuards.CheckWork := @CountChargedPoll;
    DataTreeGuards.CheckLimits := @CountFreePoll;
    GChargedPolls := 0;
    GFreePolls := 0;
    GStopAtCharged := AStopAtCharged;
    GStopAtFree := AStopAtFree;
    GParseFailed := False;
    Result := False;
    try
      Parser.ParseDocument(AText).Free;
    except
      on ETOMLPollStop do
        Result := True;
      on EGocciaTOMLParseError do
        GParseFailed := True;
    end;
  finally
    DataTreeGuards := Saved;
    Parser.Free;
  end;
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
  Test('the control-character scan looks at the limits without a charge',
    TestControlCharacterScanPollsWithoutACharge);
  Test('a long string is charged once per 4,096 code units, in each form',
    TestLongStringsChargeEveryPollChars);
  Test('a run of comment lines is charged once per 4,096 code units',
    TestCommentLinesChargeEveryPollChars);
  Test('a long number is charged for each pass over its digits',
    TestLongNumbersChargeTheirValueScans);
  Test('a line of spans shorter than 4,096 code units is charged once, however long the line',
    TestShortSpansOfOneLineChargeOnlyTheLine);
  Test('a dotted key of long parts looks at the limits every 4,096 code units of them',
    TestLongKeyPartsLookAtTheLimits);
  Test('a CRLF in a multi-line string counts as two code units',
    TestMultilineCRLFCountsTwoCodeUnits);
  Test('short lines are charged once each and no more',
    TestShortLinesChargeOnlyTheirItems);
  Test('ParseDocument parses and frees a key or header of many parts',
    TestKeyOfManyPartsIsParsedAndFreed);
  Test('ParseDocument raises a parse error after a key of many parts',
    TestErrorAfterKeyOfManyPartsIsAParseError);
end;

const
  { freeing one nested table inside the other overflowed an 8 MiB native stack
    at a quarter of this on macOS arm64, in a development and in a production
    build }
  MANY_PARTS = 100000;

function KeyOfManyParts: string;
var
  I: Integer;
begin
  SetLength(Result, MANY_PARTS * 2 - 1);
  for I := 1 to Length(Result) do
    if Odd(I) then
      Result[I] := 'a'
    else
      Result[I] := '.';
end;

procedure TTOMLParserTests.TestKeyOfManyPartsIsParsedAndFreed;
var
  Depth, I: Integer;
  Documents: array[0..3] of string;
  Node, Root: TGocciaTOMLNode;
  Parser: TGocciaTOMLParser;
begin
  Documents[0] := KeyOfManyParts + ' = 1';
  Documents[1] := '[' + KeyOfManyParts + ']';
  Documents[2] := '[[' + KeyOfManyParts + ']]';
  Documents[3] := '[[a]]' + sLineBreak + KeyOfManyParts + ' = [{ ' +
    KeyOfManyParts + ' = 1 }]';
  Parser := TGocciaTOMLParser.Create;
  try
    for I := Low(Documents) to High(Documents) do
    begin
      Root := Parser.ParseDocument(Documents[I]);
      try
        Depth := 0;
        Node := Root;
        repeat
          if Assigned(Node.Items) then
            Node := Node.Items[0]
          else
          begin
            Node := GetChildOrFail(Node, 'a');
            Inc(Depth);
          end;
        until not Assigned(Node.Items) and
          (not Assigned(Node.Children) or (Node.Children.Count = 0));
        if I = High(Documents) then
          Expect<Integer>(Depth).ToBe(2 * MANY_PARTS + 1)
        else
          Expect<Integer>(Depth).ToBe(MANY_PARTS);
      finally
        Root.Free;
      end;
    end;
  finally
    Parser.Free;
  end;
end;

procedure TTOMLParserTests.TestErrorAfterKeyOfManyPartsIsAParseError;
var
  Parser: TGocciaTOMLParser;
  RaisedExpected: Boolean;
begin
  RaisedExpected := False;
  Parser := TGocciaTOMLParser.Create;
  try
    try
      Parser.ParseDocument(KeyOfManyParts + ' = 1' + sLineBreak + '!').Free;
    except
      on EGocciaTOMLParseError do
        RaisedExpected := True;
    end;
  finally
    Parser.Free;
  end;
  Expect<Boolean>(RaisedExpected).ToBe(True);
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

procedure TTOMLParserTests.TestControlCharacterScanPollsWithoutACharge;
var
  Text: string;
begin
  Text := StringOfChar(' ', DATA_WORK_POLL_CHARS * 3) + #1;
  // three whole pieces before the last one, whose control character fails
  // the parse before its first item
  Expect<Boolean>(ParseCountingPolls(Text, 0, 0)).ToBe(False);
  Expect<Boolean>(GParseFailed).ToBe(True);
  Expect<Integer>(GFreePolls).ToBe(3);
  Expect<Integer>(GChargedPolls).ToBe(0);
  // a limit spent during the scan ends it before the late character
  Expect<Boolean>(ParseCountingPolls(Text, 0, 1)).ToBe(True);
end;

procedure TTOMLParserTests.TestLongStringsChargeEveryPollChars;
var
  Body: string;
  Forms: array[0..3] of string;
  I: Integer;
begin
  Body := StringOfChar('x', DATA_WORK_POLL_CHARS * 3);
  Forms[0] := 'a = "' + Body + '"' + #10;
  Forms[1] := 'a = ''' + Body + '''' + #10;
  Forms[2] := 'a = """' + #10 + Body + '"""' + #10;
  Forms[3] := 'a = ''''''' + #10 + Body + '''''''' + #10;
  for I := Low(Forms) to High(Forms) do
  begin
    // the line's own poll, then one per 4,096 code units the line holds
    Expect<Boolean>(ParseCountingPolls(Forms[I], 0, 0)).ToBe(False);
    Expect<Boolean>(GParseFailed).ToBe(False);
    Expect<Integer>(GChargedPolls).ToBe(4);
    // the second charged poll comes inside the string
    Expect<Boolean>(ParseCountingPolls(Forms[I], 2, 0)).ToBe(True);
  end;
end;

procedure TTOMLParserTests.TestCommentLinesChargeEveryPollChars;
var
  Comments: string;
  I: Integer;
begin
  Comments := '';
  for I := 1 to DATA_WORK_POLL_CHARS do
    Comments := Comments + '# c' + #10;
  // after the document's last line: only the scan over the comments polls
  Expect<Boolean>(ParseCountingPolls('a = 1' + #10 + Comments, 0, 0)).ToBe(False);
  Expect<Integer>(GChargedPolls).ToBe(5);
  Expect<Boolean>(ParseCountingPolls('a = 1' + #10 + Comments, 2, 0)).ToBe(True);
  // one long comment line
  Expect<Boolean>(ParseCountingPolls('a = 1' + #10 + '#' +
    StringOfChar('c', DATA_WORK_POLL_CHARS * 3) + #10, 2, 0)).ToBe(True);
end;

procedure TTOMLParserTests.TestShortLinesChargeOnlyTheirItems;
var
  I: Integer;
  Text: string;
begin
  Text := '';
  for I := 1 to 3000 do
    Text := Text + 'k' + IntToStr(I) + ' = "' + StringOfChar('x', 10) + '" # c' + #10;
  // the instruction count of a text without a long span is what it was:
  // one unit per line; the control-character scan looks without a charge
  Expect<Boolean>(ParseCountingPolls(Text, 0, 0)).ToBe(False);
  Expect<Integer>(GChargedPolls).ToBe(3000);
  Expect<Integer>(GFreePolls).ToBe((Length(Text) - 1) div DATA_WORK_POLL_CHARS);
end;

procedure TTOMLParserTests.TestShortSpansOfOneLineChargeOnlyTheLine;
var
  Comments, Key, Value: string;
  I: Integer;
begin
  // each span counts its own code units: a key and a value of 2,100 each,
  // more than 4,096 together, charge what a short line charges
  Key := StringOfChar('k', 2100);
  Value := '"' + StringOfChar('x', 2100) + '"';
  Expect<Boolean>(ParseCountingPolls('a = 1' + #10, 0, 0)).ToBe(False);
  Expect<Integer>(GChargedPolls).ToBe(1);
  Expect<Boolean>(ParseCountingPolls(Key + ' = ' + Value + #10, 0, 0)).ToBe(False);
  Expect<Boolean>(GParseFailed).ToBe(False);
  Expect<Integer>(GChargedPolls).ToBe(1);
  Expect<Boolean>(ParseCountingPolls('a = ' + Value + ' # ' + StringOfChar('c', 2100) + #10, 0, 0)).ToBe(False);
  Expect<Integer>(GChargedPolls).ToBe(1);
  // a string of 3,000 and then 100 short comment lines: two short spans
  Comments := '';
  for I := 1 to 100 do
    Comments := Comments + '# c' + #10;
  Expect<Boolean>(ParseCountingPolls('a = "' + StringOfChar('x', 3000) + '"' + #10 + Comments, 0, 0)).ToBe(False);
  Expect<Integer>(GChargedPolls).ToBe(1);
  // a dotted key of 2,049 parts looks at the limits without a charge as it
  // reads them, once per 1,024 parts and once per 4,096 code units of them
  // (two each), and as it walks the tables they name (twice), beside the
  // control-character scan's looks
  Key := 'p';
  for I := 1 to 2048 do
    Key := Key + '.p' + IntToStr(I);
  Key := Key + ' = 1' + #10;
  Expect<Boolean>(ParseCountingPolls(Key, 0, 0)).ToBe(False);
  Expect<Boolean>(GParseFailed).ToBe(False);
  Expect<Integer>(GChargedPolls).ToBe(1);
  Expect<Integer>(GFreePolls).ToBe((Length(Key) - 1) div DATA_WORK_POLL_CHARS + 6);
end;

{ each part of a dotted key is a span of its own, so parts shorter than
  4,096 code units charge nothing; the key looks at the limits, uncharged,
  once its parts have read DATA_WORK_POLL_CHARS code units: three parts of
  3,000 look once, beside the control-character scan's looks }
procedure TTOMLParserTests.TestLongKeyPartsLookAtTheLimits;
var
  Key: string;
begin
  Key := StringOfChar('a', 3000) + '.' + StringOfChar('b', 3000) + '.' + StringOfChar('c', 3000) + ' = 1' + #10;
  Expect<Boolean>(ParseCountingPolls(Key, 0, 0)).ToBe(False);
  Expect<Boolean>(GParseFailed).ToBe(False);
  Expect<Integer>(GChargedPolls).ToBe(1);
  Expect<Integer>(GFreePolls).ToBe((Length(Key) - 1) div DATA_WORK_POLL_CHARS + 1);
end;

{ a multi-line string of 2,200 CRLF line breaks is 4,400 code units: a span
  of more than 4,096, charged one more step than its line }
procedure TTOMLParserTests.TestMultilineCRLFCountsTwoCodeUnits;
var
  Breaks: string;
  I: Integer;
begin
  Breaks := '';
  for I := 1 to 2200 do
    Breaks := Breaks + #13#10;
  Expect<Boolean>(ParseCountingPolls('a = """' + Breaks + '"""' + #10, 0, 0)).ToBe(False);
  Expect<Boolean>(GParseFailed).ToBe(False);
  Expect<Integer>(GChargedPolls).ToBe(2);
  Expect<Boolean>(ParseCountingPolls('a = ' + #39#39#39 + Breaks + #39#39#39 + #10, 0, 0)).ToBe(False);
  Expect<Boolean>(GParseFailed).ToBe(False);
  Expect<Integer>(GChargedPolls).ToBe(2);
end;

{ a number's token is read as a span, and then its digits are checked and
  converted, each pass charged once per 4,096 code units: a string of the same
  length is charged for the span alone, and the number of 12,289 code units 15
  times more, three for each of the passes over its digits (a hexadecimal
  number with leading zeros is refused, so it is not one of the forms) }
procedure TTOMLParserTests.TestLongNumbersChargeTheirValueScans;
const
  Forms: array[0..1] of string = ('0o', '0b');
var
  Digits: string;
  I, StringCharges: Integer;
begin
  Digits := StringOfChar('0', DATA_WORK_POLL_CHARS * 3);
  Expect<Boolean>(ParseCountingPolls('a = "' + Digits + '1"' + #10, 0, 0)).ToBe(False);
  StringCharges := GChargedPolls;
  for I := 0 to High(Forms) do
  begin
    Expect<Boolean>(ParseCountingPolls('a = ' + Forms[I] + Digits + '1' + #10, 0, 0)).ToBe(False);
    Expect<Boolean>(GParseFailed).ToBe(False);
    Expect<Integer>(GChargedPolls - StringCharges).ToBe(15);
  end;
end;

begin
  TestRunnerProgram.AddSuite(TTOMLParserTests.Create('TOML Parser'));
  RunGocciaTests;
  ExitCode := TestResultToExitCode;
end.
