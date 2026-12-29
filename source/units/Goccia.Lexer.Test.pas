program Goccia.Lexer.Test;

{$I Goccia.inc}

uses
  Generics.Collections,
  SysUtils,

  TestingPascalLibrary,

  Goccia.AllocationCounter,
  Goccia.Error,
  Goccia.Keywords.Contextual,
  Goccia.Keywords.Reserved,
  Goccia.Lexer,
  Goccia.TestSetup,
  Goccia.Token;

type
  TExpectedKeywordToken = record
    Keyword: string;
    TokenType: TGocciaTokenType;
  end;

  TLexerTests = class(TTestSuite)
  private
    procedure ScanAllTokens(const ALexer: TGocciaLexer;
      const ALexicalGoal: TGocciaLexicalGoal);
    procedure ScanGoalSequence(const ALexer: TGocciaLexer;
      const AGoals: array of TGocciaLexicalGoal);
    procedure AssertIgnoresLeadingHashbang(const ALineBreak: string);
    procedure AssertPreservesLineNumbersAfterHashbang(const ALineBreak: string);
    procedure AssertCommentTerminatedBy(const ALineBreak: string);
    procedure AssertTokenizesKeywordToken(const AKeyword: string; const ATokenType: TGocciaTokenType);
    procedure AssertContextualKeywordUsesDivGoal(const AKeyword: string;
      const ATokenType: TGocciaTokenType);
    procedure AssertTokenizesIdentifier(const ASource: string;
      const AExpectedLexeme: string);
    procedure AssertIdentifierRaisesLexerError(const ASource: string;
      const AExpectedMessage: string);
    procedure TestIgnoresLeadingHashbang;
    procedure TestPreservesLineNumbersAfterHashbang;
    procedure TestHashbangRequiresHashbangLexicalGoal;
    procedure TestCommentTerminatedByUnicodeLineTerminators;
    procedure TestTokenizesKeywordTokens;
    procedure TestTokenizesPrivateNameSpelledLikeKeyword;
    procedure TestContextualKeywordTokensUseDivGoal;
    procedure TestUnicodeIdentifierStartAndPartCodePoints;
    procedure TestEscapedIdentifiersUseECMAScriptIdentifierRules;
    procedure TestCRIncrementsLineInWhitespace;
    procedure TestECMAScriptUnicodeWhitespaceCodePoints;
    procedure TestCRIncrementsLineInBlockComment;
    procedure TestUnicodeLineTerminatorsInBlockComment;
    procedure TestUnicodeLineTerminatorsBetweenTokens;
    procedure TestRegexLiteralPreservesRawPattern;
    procedure TestLexicalGoalSelectsSlashTokenization;
    procedure TestRegexUnterminatedAtEOF;
    procedure TestAwaitSlashLookaheadStopsAtUnicodeLineTerminators;
    procedure TestNumericSeparatorsNormalize;
    procedure TestTemplateInterpolationTracksLineTerminators;
    procedure TestTemplateLineContinuationRawNormalizesTerminators;
    procedure TestUnicodeEscapeOverflowRaisesLexerError;
    procedure TestTokenSpansUseUTF16CodeUnitOffsets;
    procedure TestGroupRecordAnswersOnlyForTheTokensItPaired;
    procedure TestGroupRecordSaysHowTheGroupWasRead;
    procedure TestUnclosedGroupRecordHoldsWhileItsTokensDo;
    procedure TestClosingBracketsNotedAreFoundInOrder;
    procedure TestTruncationLogAnswersHowManyTokensSurvived;
    procedure TestIdentifierNameTextFollowsSourceIdentifierRules;
    procedure AssertTokenLines(const AToken: TGocciaToken;
      const AStartLine, AColumn, AEndLine: Integer);
    procedure TestStringSpanningLinesStartsAtItsQuote;
    procedure TestTemplateSpanningLinesStartsAtItsBacktick;
    procedure TestTemplatePartsSpanningLinesKeepTheirStart;
    procedure TestTokenOnOneLineEndsOnItsStartLine;
  public
    procedure TestAstralIdentifierAllocations;
    procedure SetupTests; override;
  end;

procedure TLexerTests.SetupTests;
begin
  Test('An identifier of supplementary-plane characters scans without ' +
    'an allocation per character', TestAstralIdentifierAllocations);
  Test('Ignores leading hashbang', TestIgnoresLeadingHashbang);
  Test('Preserves line numbers after hashbang', TestPreservesLineNumbersAfterHashbang);
  Test('Hashbang requires hashbang lexical goal',
    TestHashbangRequiresHashbangLexicalGoal);
  Test('Terminates comment on Unicode line terminators', TestCommentTerminatedByUnicodeLineTerminators);
  Test('Tokenizes keyword tokens', TestTokenizesKeywordTokens);
  Test('Tokenizes a private name spelled like a keyword as an identifier',
    TestTokenizesPrivateNameSpelledLikeKeyword);
  Test('Contextual keyword tokens use explicit division lexical goal',
    TestContextualKeywordTokensUseDivGoal);
  Test('Unicode identifier start and part code points',
    TestUnicodeIdentifierStartAndPartCodePoints);
  Test('Escaped identifiers use ECMAScript identifier rules',
    TestEscapedIdentifiersUseECMAScriptIdentifierRules);
  Test('CR increments line counter in whitespace', TestCRIncrementsLineInWhitespace);
  Test('ECMAScript Unicode whitespace separates tokens',
    TestECMAScriptUnicodeWhitespaceCodePoints);
  Test('CR increments line counter in block comments', TestCRIncrementsLineInBlockComment);
  Test('Unicode line terminators increment line counter in block comments', TestUnicodeLineTerminatorsInBlockComment);
  Test('Unicode line terminators split tokens', TestUnicodeLineTerminatorsBetweenTokens);
  Test('Regex literal preserves raw pattern', TestRegexLiteralPreservesRawPattern);
  Test('Lexical goal selects slash tokenization', TestLexicalGoalSelectsSlashTokenization);
  Test('Unterminated regex at EOF raises lexer error', TestRegexUnterminatedAtEOF);
  Test('Await slash lookahead stops at Unicode line terminators',
    TestAwaitSlashLookaheadStopsAtUnicodeLineTerminators);
  Test('Numeric separators normalize', TestNumericSeparatorsNormalize);
  Test('Template interpolation tracks line terminators', TestTemplateInterpolationTracksLineTerminators);
  Test('Template line-continuation raw strings normalize line terminators',
    TestTemplateLineContinuationRawNormalizesTerminators);
  Test('Unicode escape overflow raises lexer error', TestUnicodeEscapeOverflowRaisesLexerError);
  Test('Token spans use zero-based half-open UTF-16 code-unit offsets',
    TestTokenSpansUseUTF16CodeUnitOffsets);
  Test('A group record answers only for the two tokens it paired',
    TestGroupRecordAnswersOnlyForTheTokensItPaired);
  Test('A group record says how the group was read',
    TestGroupRecordSaysHowTheGroupWasRead);
  Test('A record of an unclosed group holds while its tokens do',
    TestUnclosedGroupRecordHoldsWhileItsTokensDo);
  Test('Closing brackets that were noted are found in order',
    TestClosingBracketsNotedAreFoundInOrder);
  Test('The truncation log answers how many tokens survived since a stamp',
    TestTruncationLogAnswersHowManyTokensSurvived);
  Test('Identifier name text follows the source identifier rules',
    TestIdentifierNameTextFollowsSourceIdentifierRules);
  Test('A string that spans lines starts at its quote',
    TestStringSpanningLinesStartsAtItsQuote);
  Test('A template that spans lines starts at its backtick',
    TestTemplateSpanningLinesStartsAtItsBacktick);
  Test('Template parts that span lines keep their start',
    TestTemplatePartsSpanningLinesKeepTheirStart);
  Test('A token on one line ends on the line it starts on',
    TestTokenOnOneLineEndsOnItsStartLine);
end;

// IsIdentifierNameText says whether a string (an enum member's name) is one
// identifier name as source text, under the lexer's rules: standard
// ID_Start / ID_Continue, plus GocciaScript's non-ASCII extension when the
// lexer has it.
procedure TLexerTests.TestIdentifierNameTextFollowsSourceIdentifierRules;
var
  Lexer: TGocciaLexer;
begin
  Lexer := TGocciaLexer.Create('', '<test>');
  try
    Expect<Boolean>(Lexer.IsIdentifierNameText('x')).ToBe(True);
    Expect<Boolean>(Lexer.IsIdentifierNameText('$_a1')).ToBe(True);
    Expect<Boolean>(Lexer.IsIdentifierNameText('class')).ToBe(True);
    Expect<Boolean>(Lexer.IsIdentifierNameText('a' + #$200C + 'b')).ToBe(True);
    Expect<Boolean>(Lexer.IsIdentifierNameText(#$D801#$DC00)).ToBe(True);
    Expect<Boolean>(Lexer.IsIdentifierNameText('')).ToBe(False);
    Expect<Boolean>(Lexer.IsIdentifierNameText('%this')).ToBe(False);
    Expect<Boolean>(Lexer.IsIdentifierNameText('#a')).ToBe(False);
    Expect<Boolean>(Lexer.IsIdentifierNameText('a b')).ToBe(False);
    Expect<Boolean>(Lexer.IsIdentifierNameText('1a')).ToBe(False);
    Expect<Boolean>(Lexer.IsIdentifierNameText('\u0078')).ToBe(False);
    Expect<Boolean>(Lexer.IsIdentifierNameText(#$D800)).ToBe(False);
    // The extension (on by default) takes any non-ASCII character that is
    // not whitespace, as the lexer reads an emoji identifier.
    Expect<Boolean>(Lexer.IsIdentifierNameText(#$D83D#$DE00)).ToBe(True);
    Expect<Boolean>(Lexer.IsIdentifierNameText('a' + #$00A0)).ToBe(False);
    Lexer.StandardIdentifiers := True;
    Expect<Boolean>(Lexer.IsIdentifierNameText(#$D83D#$DE00)).ToBe(False);
    Expect<Boolean>(Lexer.IsIdentifierNameText(#$D801#$DC00)).ToBe(True);
  finally
    Lexer.Free;
  end;
end;

// A group record (TGocciaTokenList.RecordGroup) is trusted only while its
// closing bracket still points back at its opening one. A slot whose token
// was deleted starts again without a partner, so the opening bracket that
// still names the slot gets no answer, whatever token the slot holds now.
procedure TLexerTests.TestGroupRecordAnswersOnlyForTheTokensItPaired;
var
  Tokens: TGocciaTokenList;

  // ( a [ b ] c ) d
  procedure AddEightTokens;
  begin
    Tokens.Add(gttLeftParen, '(', 0, 1);
    Tokens.Add(gttIdentifier, 'a', 1, 2);
    Tokens.Add(gttLeftBracket, '[', 2, 3);
    Tokens.Add(gttIdentifier, 'b', 3, 4);
    Tokens.Add(gttRightBracket, ']', 4, 5);
    Tokens.Add(gttIdentifier, 'c', 5, 6);
    Tokens.Add(gttRightParen, ')', 6, 7);
    Tokens.Add(gttIdentifier, 'd', 7, 8);
  end;

begin
  Tokens := TGocciaTokenList.Create(nil);
  try
    AddEightTokens;
    Tokens.RecordGroup(2, 4);
    Tokens.RecordGroup(0, 6);

    // Intact: each opening bracket answers with its closing one, and no
    // other token answers.
    Expect<Integer>(Tokens.GroupClose(0)).ToBe(6);
    Expect<Integer>(Tokens.GroupClose(2)).ToBe(4);
    Expect<Integer>(Tokens.GroupClose(1)).ToBe(-1);
    Expect<Integer>(Tokens.GroupClose(4)).ToBe(-1);
    Expect<Integer>(Tokens.GroupClose(6)).ToBe(-1);
    Expect<Integer>(Tokens.GroupClose(-1)).ToBe(-1);
    Expect<Integer>(Tokens.GroupClose(8)).ToBe(-1);

    // A pair that is no pair leaves no record.
    Tokens.RecordGroup(5, 5);
    Tokens.RecordGroup(7, 5);
    Tokens.RecordGroup(5, 8);
    Expect<Integer>(Tokens.GroupClose(5)).ToBe(-1);
    Expect<Integer>(Tokens.GroupClose(7)).ToBe(-1);

    // The ')' and what follows it go. The '(' still names slot 6, first
    // past the end of the list and then holding another token.
    Tokens.Delete(7);
    Tokens.Delete(6);
    Expect<Integer>(Tokens.GroupClose(0)).ToBe(-1);
    Tokens.Add(gttIdentifier, 'e', 6, 7);
    Tokens.Add(gttIdentifier, 'f', 7, 8);
    Expect<Integer>(Tokens.GroupClose(0)).ToBe(-1);
    // The inner group lost neither bracket.
    Expect<Integer>(Tokens.GroupClose(2)).ToBe(4);

    // Slot 6 closes another group now: it answers for that one only.
    Tokens.Delete(7);
    Tokens.Delete(6);
    Tokens.Delete(5);
    Tokens.Add(gttLeftParen, '(', 5, 6);
    Tokens.Add(gttRightParen, ')', 6, 7);
    Tokens.RecordGroup(5, 6);
    Expect<Integer>(Tokens.GroupClose(5)).ToBe(6);
    Expect<Integer>(Tokens.GroupClose(0)).ToBe(-1);

    // A new record for the old opening bracket holds again.
    Tokens.Add(gttRightParen, ')', 7, 8);
    Tokens.RecordGroup(0, 7);
    Expect<Integer>(Tokens.GroupClose(0)).ToBe(7);
    Expect<Integer>(Tokens.GroupClose(5)).ToBe(6);

    // Reset keeps the storage and no record: the same tokens in the same
    // slots answer nothing until a scan pairs them again.
    Tokens.Reset;
    AddEightTokens;
    Expect<Integer>(Tokens.GroupClose(0)).ToBe(-1);
    Expect<Integer>(Tokens.GroupClose(2)).ToBe(-1);
    Expect<Integer>(Tokens.GroupClose(5)).ToBe(-1);
  finally
    Tokens.Free;
  end;
end;

procedure AddLetterTokens(const ATokens: TGocciaTokenList;
  const ACount: Integer);
var
  Offset: Integer;
begin
  for Offset := ATokens.Count to ATokens.Count + ACount - 1 do
    ATokens.Add(gttIdentifier, 'a', Offset, Offset + 1);
end;

procedure TLexerTests.TestGroupRecordSaysHowTheGroupWasRead;
const
  LEVELS: array[0..4] of Integer = (0, 17, 126, 127, 1024);
var
  Tokens: TGocciaTokenList;
  Detail: Byte;
  Index, Read: Integer;
begin
  Tokens := TGocciaTokenList.Create(nil);
  try
    AddLetterTokens(Tokens, 2 * Length(LEVELS));
    for Index := 0 to High(LEVELS) do
      Tokens.RecordGroup(Index, Tokens.Count - 1 - Index,
        GROUP_KIND_UNIT * 3 or GROUP_REFUSED_AFTER, LEVELS[Index]);
    for Index := 0 to High(LEVELS) do
    begin
      Expect<Integer>(Tokens.ReadGroupClose(Index, Detail, Read)).ToBe(
        Tokens.Count - 1 - Index);
      Expect<Integer>(Detail).ToBe(GROUP_KIND_UNIT * 3 or GROUP_REFUSED_AFTER);
      Expect<Integer>(Read).ToBe(LEVELS[Index]);
      Expect<Integer>(Tokens.GroupClose(Index)).ToBe(Tokens.Count - 1 - Index);
    end;

    // One whose brackets do not pair up is for ReadGroupClose alone.
    Tokens.RecordGroup(0, 9, GROUP_UNPAIRED, 1);
    Expect<Integer>(Tokens.GroupClose(0)).ToBe(-1);
    Expect<Integer>(Tokens.ReadGroupClose(0, Detail, Read)).ToBe(9);
    // A record that only pairs the two leaves what it says of the reading.
    Tokens.RecordGroup(1, 8);
    Expect<Integer>(Tokens.ReadGroupClose(1, Detail, Read)).ToBe(8);
    Expect<Integer>(Read).ToBe(17);

    // A list that keeps no readings has the groups any scan may step over.
    Tokens.KeepsReadings := False;
    Tokens.RecordGroup(2, 7, GROUP_TEMPLATE_SKIPPED, 1);
    Expect<Integer>(Tokens.ReadGroupClose(0, Detail, Read)).ToBe(-1);
    Expect<Integer>(Tokens.ReadGroupClose(2, Detail, Read)).ToBe(7);
    Expect<Integer>(Detail).ToBe(GROUP_KIND_UNIT * 3 or GROUP_REFUSED_AFTER);
    Tokens.KeepsReadings := True;

    // ReadGroupClose also finds a closing token that is parked.
    Tokens.Park(5);
    Expect<Integer>(Tokens.GroupClose(1)).ToBe(-1);
    Expect<Integer>(Tokens.ReadGroupClose(1, Detail, Read)).ToBe(8);
    Tokens.DeleteParked;
    Expect<Integer>(Tokens.ReadGroupClose(1, Detail, Read)).ToBe(-1);
  finally
    Tokens.Free;
  end;
end;

procedure TLexerTests.TestUnclosedGroupRecordHoldsWhileItsTokensDo;
var
  Tokens: TGocciaTokenList;
  Detail: Byte;
  Levels, Seen: Integer;
begin
  Tokens := TGocciaTokenList.Create(nil);
  try
    AddLetterTokens(Tokens, 6);
    Tokens.RecordUnclosedGroup(3, GROUP_KIND_UNIT, 1024);
    Tokens.RecordUnclosedGroup(1, GROUP_KIND_UNIT * 2, 0);
    Expect<Boolean>(Tokens.UnclosedGroup(3, Detail, Levels, Seen)).ToBe(True);
    Expect<Integer>(Detail).ToBe(GROUP_KIND_UNIT);
    Expect<Integer>(Levels).ToBe(1024);
    Expect<Integer>(Seen).ToBe(6);
    Expect<Boolean>(Tokens.UnclosedGroup(1, Detail, Levels, Seen)).ToBe(True);
    Expect<Integer>(Levels).ToBe(0);
    Expect<Boolean>(Tokens.UnclosedGroup(2, Detail, Levels, Seen)).ToBe(False);
    Expect<Integer>(Tokens.GroupClose(1)).ToBe(-1);
    Expect<Integer>(Tokens.ReadGroupClose(1, Detail, Levels)).ToBe(-1);

    // A list that keeps no readings has none to give.
    Tokens.KeepsReadings := False;
    Expect<Boolean>(Tokens.UnclosedGroup(1, Detail, Levels, Seen)).ToBe(False);
    Tokens.KeepsReadings := True;

    // Parked and given back, the tokens are the same.
    Tokens.Park(4);
    Tokens.Unpark(6);
    Expect<Boolean>(Tokens.UnclosedGroup(1, Detail, Levels, Seen)).ToBe(True);
    // Replaced, they may close the group.
    Tokens.Truncate(5);
    AddLetterTokens(Tokens, 1);
    Expect<Boolean>(Tokens.UnclosedGroup(1, Detail, Levels, Seen)).ToBe(False);
  finally
    Tokens.Free;
  end;
end;

procedure TLexerTests.TestClosingBracketsNotedAreFoundInOrder;
var
  Tokens: TGocciaTokenList;
begin
  Tokens := TGocciaTokenList.Create(nil);
  try
    AddLetterTokens(Tokens, 10);
    Tokens.NoteUnpairedClose(7);
    Tokens.NoteUnpairedClose(2);
    Tokens.NoteUnpairedClose(5);
    Tokens.NoteUnpairedClose(5);
    Tokens.NoteStray(8);
    Expect<Integer>(Tokens.UnpairedCloseAfter(-1)).ToBe(2);
    Expect<Integer>(Tokens.UnpairedCloseAfter(2)).ToBe(5);
    Expect<Integer>(Tokens.UnpairedCloseAfter(5)).ToBe(7);
    Expect<Integer>(Tokens.UnpairedCloseAfter(7)).ToBe(-1);
    Expect<Boolean>(Tokens.HasStray(0, 8)).ToBe(False);
    Expect<Boolean>(Tokens.HasStray(0, 9)).ToBe(True);
    Expect<Boolean>(Tokens.HasStray(8, 9)).ToBe(False);

    Tokens.Truncate(6);
    Expect<Integer>(Tokens.UnpairedCloseAfter(2)).ToBe(5);
    Expect<Integer>(Tokens.UnpairedCloseAfter(5)).ToBe(-1);
    Expect<Boolean>(Tokens.HasStray(0, 10)).ToBe(False);
  finally
    Tokens.Free;
  end;
end;

procedure TLexerTests.TestTruncationLogAnswersHowManyTokensSurvived;
var
  Tokens: TGocciaTokenList;
  First, Second, Third, BeforeReset: Integer;

  procedure AddTokensUpTo(const ACount: Integer);
  begin
    while Tokens.Count < ACount do
      Tokens.Add(gttIdentifier, 'a', Tokens.Count, Tokens.Count + 1);
  end;

begin
  Tokens := TGocciaTokenList.Create(nil);
  try
    AddTokensUpTo(8);
    // No truncation since a stamp: every token seen then is still there.
    First := Tokens.TruncationStamp;
    Expect<Integer>(Tokens.KeptSince(First)).ToBe(High(Integer));

    // A deep truncation, then a shallow one: a stamp from before both
    // answers with the fewest kept, one between them with the shallow one.
    Tokens.Delete(7);
    Tokens.Truncate(5);
    Second := Tokens.TruncationStamp;
    Expect<Integer>(Tokens.KeptSince(First)).ToBe(5);
    Expect<Integer>(Tokens.KeptSince(Second)).ToBe(High(Integer));
    AddTokensUpTo(8);
    Tokens.Delete(7);
    Third := Tokens.TruncationStamp;
    Expect<Integer>(Tokens.KeptSince(First)).ToBe(5);
    Expect<Integer>(Tokens.KeptSince(Second)).ToBe(7);
    Expect<Integer>(Tokens.KeptSince(Third)).ToBe(High(Integer));

    // A shallow truncation, then a deeper one: the deeper answers for every
    // stamp before it.
    Tokens.Truncate(3);
    Expect<Integer>(Tokens.KeptSince(First)).ToBe(3);
    Expect<Integer>(Tokens.KeptSince(Second)).ToBe(3);
    Expect<Integer>(Tokens.KeptSince(Third)).ToBe(3);

    // A truncation that removes nothing is none.
    Third := Tokens.TruncationStamp;
    Tokens.Truncate(3);
    Tokens.Truncate(9);
    Expect<Integer>(Tokens.TruncationStamp).ToBe(Third);

    // Reset keeps none of the tokens.
    AddTokensUpTo(6);
    BeforeReset := Tokens.TruncationStamp;
    Tokens.Reset;
    Expect<Integer>(Tokens.KeptSince(BeforeReset)).ToBe(0);
    Expect<Integer>(Tokens.KeptSince(First)).ToBe(0);
    AddTokensUpTo(4);
    Expect<Integer>(Tokens.KeptSince(Tokens.TruncationStamp)).ToBe(
      High(Integer));
  finally
    Tokens.Free;
  end;
end;

procedure TLexerTests.AssertTokenLines(const AToken: TGocciaToken;
  const AStartLine, AColumn, AEndLine: Integer);
begin
  Expect<Integer>(AToken.StartLine).ToBe(AStartLine);
  Expect<Integer>(AToken.Column).ToBe(AColumn);
  Expect<Integer>(AToken.EndLine).ToBe(AEndLine);
end;

// A string with a line continuation, or with a raw U+2028 or U+2029 (which
// ES2026 §12.9.4 lets a string hold), starts on one line and ends on a later
// one. StartLine and Column name its opening quote; EndLine its last line.
procedure TLexerTests.TestStringSpanningLinesStartsAtItsQuote;
const
  UNICODE_LINE_SEPARATOR = #$2028;
  UNICODE_PARAGRAPH_SEPARATOR = #$2029;
  Breaks: array[0..6] of string = (
    '\' + #10,
    '\' + #13#10,
    '\' + #13,
    '\' + UNICODE_LINE_SEPARATOR,
    '\' + UNICODE_PARAGRAPH_SEPARATOR,
    UNICODE_LINE_SEPARATOR,
    UNICODE_PARAGRAPH_SEPARATOR
  );
var
  I: Integer;
  Lexer: TGocciaLexer;
  Tokens: TGocciaTokenList;
begin
  for I := Low(Breaks) to High(Breaks) do
  begin
    Lexer := TGocciaLexer.Create('x = "a' + Breaks[I] + 'b" + 1;', '<test>');
    try
      ScanAllTokens(Lexer, glgInputElementRegExp);
      Tokens := Lexer.Tokens;
      Expect<TGocciaTokenType>(Tokens[2].TokenType).ToBe(gttString);
      AssertTokenLines(Tokens[2], 1, 5, 2);
      Expect<Integer>(Tokens[2].EndColumn).ToBe(2);
      // The token after it starts on the string's last line.
      AssertTokenLines(Tokens[3], 2, 4, 2);
    finally
      Lexer.Free;
    end;
  end;

  Lexer := TGocciaLexer.Create('"a\' + #10 + 'b\' + #10 + 'c"', '<test>');
  try
    ScanAllTokens(Lexer, glgInputElementRegExp);
    AssertTokenLines(Lexer.Tokens[0], 1, 1, 3);
  finally
    Lexer.Free;
  end;
end;

procedure TLexerTests.TestTemplateSpanningLinesStartsAtItsBacktick;
var
  Lexer: TGocciaLexer;
  Tokens: TGocciaTokenList;
begin
  Lexer := TGocciaLexer.Create('y;' + #10 + 'x = `a' + #10 + 'b' + #13#10 + 'c`;', '<test>');
  try
    ScanAllTokens(Lexer, glgInputElementRegExp);
    Tokens := Lexer.Tokens;
    Expect<TGocciaTokenType>(Tokens[4].TokenType).ToBe(gttTemplate);
    AssertTokenLines(Tokens[4], 2, 5, 4);
    AssertTokenLines(Tokens[5], 4, 3, 4);
  finally
    Lexer.Free;
  end;
end;

// A template with substitutions is a head, middles and a tail, each a token
// of its own that can span lines; a middle or tail starts after the brace
// that closes the substitution before it.
procedure TLexerTests.TestTemplatePartsSpanningLinesKeepTheirStart;
var
  Lexer: TGocciaLexer;
  Tokens: TGocciaTokenList;
begin
  Lexer := TGocciaLexer.Create('`a' + #10 + '${1}b' + #10 + '${2}c' + #10 + '`', '<test>');
  try
    ScanGoalSequence(Lexer, [
      glgInputElementRegExp,
      glgInputElementRegExp,
      glgInputElementRegExp,
      glgInputElementTemplateTail,
      glgInputElementRegExp,
      glgInputElementRegExp,
      glgInputElementTemplateTail
    ]);
    Tokens := Lexer.Tokens;
    Expect<TGocciaTokenType>(Tokens[0].TokenType).ToBe(gttTemplateHead);
    AssertTokenLines(Tokens[0], 1, 1, 2);
    Expect<TGocciaTokenType>(Tokens[3].TokenType).ToBe(gttTemplateMiddle);
    AssertTokenLines(Tokens[3], 2, 5, 3);
    Expect<TGocciaTokenType>(Tokens[6].TokenType).ToBe(gttTemplateTail);
    AssertTokenLines(Tokens[6], 3, 5, 4);
  finally
    Lexer.Free;
  end;
end;

procedure TLexerTests.TestTokenOnOneLineEndsOnItsStartLine;
var
  Lexer: TGocciaLexer;
  Tokens: TGocciaTokenList;
begin
  Lexer := TGocciaLexer.Create('a' + #10 + '  "bc" `d`' + #10, '<test>');
  try
    ScanAllTokens(Lexer, glgInputElementRegExp);
    Tokens := Lexer.Tokens;
    AssertTokenLines(Tokens[0], 1, 1, 1);
    AssertTokenLines(Tokens[1], 2, 3, 2);
    AssertTokenLines(Tokens[2], 2, 8, 2);
    // The end of input after a trailing line break is one position.
    Expect<TGocciaTokenType>(Tokens[3].TokenType).ToBe(gttEOF);
    AssertTokenLines(Tokens[3], 3, 1, 3);
  finally
    Lexer.Free;
  end;
end;

procedure TLexerTests.TestTokenSpansUseUTF16CodeUnitOffsets;
var
  Lexer: TGocciaLexer;
  Tokens: TGocciaTokenList;
begin
  Lexer := TGocciaLexer.Create('"' + #$D83D#$DE00 + '";', '<test>');
  try
    ScanAllTokens(Lexer, glgInputElementRegExp);
    Tokens := Lexer.Tokens;
    Expect<Integer>(Tokens[0].Span.StartOffset).ToBe(0);
    Expect<Integer>(Tokens[0].Span.EndOffset).ToBe(4);
    Expect<Integer>(Tokens[0].Span.Length).ToBe(4);
    Expect<Integer>(Tokens[1].Span.StartOffset).ToBe(4);
    Expect<Integer>(Tokens[1].Span.EndOffset).ToBe(5);
    Expect<Integer>(Tokens[2].Span.StartOffset).ToBe(5);
    Expect<Integer>(Tokens[2].Span.EndOffset).ToBe(5);
  finally
    Lexer.Free;
  end;
end;

// An identifier scans with the allocations of its growing buffer, never one
// per character: one of 2,000 supplementary-plane characters (U+10400, two
// UTF-16 units each) costs what one of 4,000 ASCII characters does.
function CountIdentifierScanAllocations(const AIdentifier: string): Int64;
var
  Lexer: TGocciaLexer;
begin
  Lexer := TGocciaLexer.Create('const ' + AIdentifier + ' = 1;', '<test>');
  try
    StartCountingAllocations;
    repeat
    until Lexer.ScanNextToken(glgInputElementRegExp).TokenType = gttEOF;
    Result := StopCountingAllocations;
  finally
    Lexer.Free;
  end;
end;

procedure TLexerTests.TestAstralIdentifierAllocations;
const
  CODE_POINTS = 2000;
var
  Astral, Ascii: string;
  I: Integer;
  AstralCount, AsciiCount: Int64;
begin
  Astral := '';
  for I := 1 to CODE_POINTS do
    Astral := Astral + #$D801#$DC00;
  Ascii := StringOfChar('a', 2 * CODE_POINTS);
  AsciiCount := CountIdentifierScanAllocations(Ascii);
  AstralCount := CountIdentifierScanAllocations(Astral);
  // A handful of allocations differ between the two (5 on x86-64 Linux);
  // an allocation per character adds 2,000.
  if AstralCount > AsciiCount + 16 then
    Fail(Format('%d allocations for the supplementary-plane identifier, ' +
      '%d for the ASCII one', [AstralCount, AsciiCount]));
  Expect<Boolean>(AstralCount <= AsciiCount + 16).ToBe(True);
end;

procedure TLexerTests.ScanAllTokens(const ALexer: TGocciaLexer;
  const ALexicalGoal: TGocciaLexicalGoal);
var
  Token: TGocciaToken;
begin
  repeat
    Token := ALexer.ScanNextToken(ALexicalGoal);
  until Token.TokenType = gttEOF;
end;

procedure TLexerTests.ScanGoalSequence(const ALexer: TGocciaLexer;
  const AGoals: array of TGocciaLexicalGoal);
var
  Goal: TGocciaLexicalGoal;
begin
  for Goal in AGoals do
    ALexer.ScanNextToken(Goal);
end;

procedure TLexerTests.AssertIgnoresLeadingHashbang(const ALineBreak: string);
var
  Lexer: TGocciaLexer;
  Tokens: TGocciaTokenList;
begin
  Lexer := TGocciaLexer.Create('#!/usr/bin/env goccia' + ALineBreak + 'const value = 1 / 2;', '<test>');
  try
    Lexer.ScanNextToken(glgInputElementHashbangOrRegExp);
    ScanAllTokens(Lexer, glgInputElementDiv);
    Tokens := Lexer.Tokens;
    Expect<Integer>(Tokens.Count).ToBe(8);
    Expect<TGocciaTokenType>(Tokens[0].TokenType).ToBe(gttConst);
    Expect<TGocciaTokenType>(Tokens[1].TokenType).ToBe(gttIdentifier);
    Expect<string>(Tokens[1].Lexeme).ToBe('value');
    Expect<TGocciaTokenType>(Tokens[4].TokenType).ToBe(gttSlash);
  finally
    Lexer.Free;
  end;
end;

procedure TLexerTests.AssertPreservesLineNumbersAfterHashbang(const ALineBreak: string);
var
  Lexer: TGocciaLexer;
  Tokens: TGocciaTokenList;
begin
  Lexer := TGocciaLexer.Create('#!/usr/bin/env goccia' + ALineBreak + 'const value = 1;', '<test>');
  try
    ScanAllTokens(Lexer, glgInputElementHashbangOrRegExp);
    Tokens := Lexer.Tokens;
    Expect<Integer>(Tokens[0].StartLine).ToBe(2);
    Expect<Integer>(Tokens[0].Column).ToBe(1);
    Expect<Integer>(Tokens[1].StartLine).ToBe(2);
  finally
    Lexer.Free;
  end;
end;

procedure TLexerTests.TestHashbangRequiresHashbangLexicalGoal;
var
  Lexer: TGocciaLexer;
  Raised: Boolean;
begin
  // Outside the hashbang goal `#!` is no comment: `#` starts a private name,
  // and `!` cannot follow it.
  Lexer := TGocciaLexer.Create('#!/usr/bin/env goccia' + sLineBreak +
    'const value = 1;', '<test>');
  try
    Raised := False;
    try
      Lexer.ScanNextToken(glgInputElementDiv);
    except
      on E: TGocciaLexerError do
        Raised := Pos('Unexpected character: #', E.Message) > 0;
    end;
    Expect<Boolean>(Raised).ToBe(True);
  finally
    Lexer.Free;
  end;
end;

procedure TLexerTests.AssertCommentTerminatedBy(const ALineBreak: string);
var
  Lexer: TGocciaLexer;
  Tokens: TGocciaTokenList;
begin
  Lexer := TGocciaLexer.Create('// comment' + ALineBreak + 'const x = 1;', '<test>');
  try
    ScanAllTokens(Lexer, glgInputElementRegExp);
    Tokens := Lexer.Tokens;
    Expect<Integer>(Tokens.Count).ToBe(6);
    Expect<TGocciaTokenType>(Tokens[0].TokenType).ToBe(gttConst);
    Expect<Integer>(Tokens[0].StartLine).ToBe(2);
  finally
    Lexer.Free;
  end;
end;

procedure TLexerTests.AssertTokenizesKeywordToken(const AKeyword: string; const ATokenType: TGocciaTokenType);
var
  Lexer: TGocciaLexer;
  Tokens: TGocciaTokenList;
begin
  Lexer := TGocciaLexer.Create(AKeyword, '<test>');
  try
    ScanAllTokens(Lexer, glgInputElementRegExp);
    Tokens := Lexer.Tokens;
    Expect<Integer>(Tokens.Count).ToBe(2);
    Expect<TGocciaTokenType>(Tokens[0].TokenType).ToBe(ATokenType);
    Expect<string>(Tokens[0].Lexeme).ToBe(AKeyword);
  finally
    Lexer.Free;
  end;
end;

procedure TLexerTests.AssertContextualKeywordUsesDivGoal(const AKeyword: string;
  const ATokenType: TGocciaTokenType);
var
  Lexer: TGocciaLexer;
  Tokens: TGocciaTokenList;
begin
  Lexer := TGocciaLexer.Create(AKeyword + ' /', '<test>');
  try
    ScanGoalSequence(Lexer, [glgInputElementRegExp, glgInputElementDiv]);
    Tokens := Lexer.Tokens;
    Expect<Integer>(Tokens.Count).ToBe(2);
    Expect<TGocciaTokenType>(Tokens[0].TokenType).ToBe(ATokenType);
    Expect<string>(Tokens[0].Lexeme).ToBe(AKeyword);
    Expect<TGocciaTokenType>(Tokens[1].TokenType).ToBe(gttSlash);
  finally
    Lexer.Free;
  end;
end;

procedure TLexerTests.AssertTokenizesIdentifier(const ASource: string;
  const AExpectedLexeme: string);
var
  Lexer: TGocciaLexer;
  Tokens: TGocciaTokenList;
begin
  Lexer := TGocciaLexer.Create(ASource, '<test>');
  try
    ScanAllTokens(Lexer, glgInputElementRegExp);
    Tokens := Lexer.Tokens;
    Expect<Integer>(Tokens.Count).ToBe(2);
    Expect<TGocciaTokenType>(Tokens[0].TokenType).ToBe(gttIdentifier);
    Expect<string>(Tokens[0].Lexeme).ToBe(AExpectedLexeme);
  finally
    Lexer.Free;
  end;
end;

procedure TLexerTests.AssertIdentifierRaisesLexerError(const ASource: string;
  const AExpectedMessage: string);
var
  Lexer: TGocciaLexer;
  MessageMatches: Boolean;
  Raised: Boolean;
begin
  Lexer := TGocciaLexer.Create(ASource, '<test>');
  try
    MessageMatches := False;
    Raised := False;
    try
      ScanAllTokens(Lexer, glgInputElementRegExp);
    except
      on E: TGocciaLexerError do
      begin
        MessageMatches := Pos(AExpectedMessage, E.Message) > 0;
        Raised := True;
      end;
    end;
    Expect<Boolean>(Raised).ToBe(True);
    Expect<Boolean>(MessageMatches).ToBe(True);
  finally
    Lexer.Free;
  end;
end;

procedure TLexerTests.TestIgnoresLeadingHashbang;
const
  CRLF = #13#10;
  // ES2026 §12.3 Line Terminators — UTF-8 encoding of LS and PS
  UNICODE_LINE_SEPARATOR = #$2028;
  UNICODE_PARAGRAPH_SEPARATOR = #$2029;
begin
  AssertIgnoresLeadingHashbang(sLineBreak);
  AssertIgnoresLeadingHashbang(CRLF);
  AssertIgnoresLeadingHashbang(#13);
  AssertIgnoresLeadingHashbang(UNICODE_LINE_SEPARATOR);
  AssertIgnoresLeadingHashbang(UNICODE_PARAGRAPH_SEPARATOR);
end;

procedure TLexerTests.TestPreservesLineNumbersAfterHashbang;
const
  CRLF = #13#10;
  // ES2026 §12.3 Line Terminators — UTF-8 encoding of LS and PS
  UNICODE_LINE_SEPARATOR = #$2028;
  UNICODE_PARAGRAPH_SEPARATOR = #$2029;
begin
  AssertPreservesLineNumbersAfterHashbang(sLineBreak);
  AssertPreservesLineNumbersAfterHashbang(CRLF);
  AssertPreservesLineNumbersAfterHashbang(#13);
  AssertPreservesLineNumbersAfterHashbang(UNICODE_LINE_SEPARATOR);
  AssertPreservesLineNumbersAfterHashbang(UNICODE_PARAGRAPH_SEPARATOR);
end;

procedure TLexerTests.TestCommentTerminatedByUnicodeLineTerminators;
const
  // ES2026 §12.3 Line Terminators — UTF-8 encoding of LS and PS
  UNICODE_LINE_SEPARATOR = #$2028;
  UNICODE_PARAGRAPH_SEPARATOR = #$2029;
begin
  AssertCommentTerminatedBy(#13);
  AssertCommentTerminatedBy(UNICODE_LINE_SEPARATOR);
  AssertCommentTerminatedBy(UNICODE_PARAGRAPH_SEPARATOR);
end;

procedure TLexerTests.TestTokenizesKeywordTokens;
const
  ExpectedKeywordTokens: array[0..38] of TExpectedKeywordToken = (
    (Keyword: KEYWORD_AS; TokenType: gttAs),
    (Keyword: KEYWORD_DO; TokenType: gttDo),
    (Keyword: KEYWORD_IF; TokenType: gttIf),
    (Keyword: KEYWORD_IN; TokenType: gttIn),
    (Keyword: KEYWORD_FOR; TokenType: gttFor),
    (Keyword: KEYWORD_LET; TokenType: gttLet),
    (Keyword: KEYWORD_NEW; TokenType: gttNew),
    (Keyword: KEYWORD_TRY; TokenType: gttTry),
    (Keyword: KEYWORD_VAR; TokenType: gttVar),
    (Keyword: KEYWORD_CASE; TokenType: gttCase),
    (Keyword: KEYWORD_ELSE; TokenType: gttElse),
    (Keyword: KEYWORD_ENUM; TokenType: gttEnum),
    (Keyword: KEYWORD_FROM; TokenType: gttFrom),
    (Keyword: KEYWORD_NULL; TokenType: gttNull),
    (Keyword: KEYWORD_THIS; TokenType: gttThis),
    (Keyword: KEYWORD_TRUE; TokenType: gttTrue),
    (Keyword: KEYWORD_VOID; TokenType: gttVoid),
    (Keyword: KEYWORD_WITH; TokenType: gttWith),
    (Keyword: KEYWORD_BREAK; TokenType: gttBreak),
    (Keyword: KEYWORD_CATCH; TokenType: gttCatch),
    (Keyword: KEYWORD_CLASS; TokenType: gttClass),
    (Keyword: KEYWORD_CONST; TokenType: gttConst),
    (Keyword: KEYWORD_FALSE; TokenType: gttFalse),
    (Keyword: KEYWORD_SUPER; TokenType: gttSuper),
    (Keyword: KEYWORD_THROW; TokenType: gttThrow),
    (Keyword: KEYWORD_WHILE; TokenType: gttWhile),
    (Keyword: KEYWORD_DELETE; TokenType: gttDelete),
    (Keyword: KEYWORD_EXPORT; TokenType: gttExport),
    (Keyword: KEYWORD_IMPORT; TokenType: gttImport),
    (Keyword: KEYWORD_RETURN; TokenType: gttReturn),
    (Keyword: KEYWORD_STATIC; TokenType: gttStatic),
    (Keyword: KEYWORD_SWITCH; TokenType: gttSwitch),
    (Keyword: KEYWORD_TYPEOF; TokenType: gttTypeof),
    (Keyword: KEYWORD_DEFAULT; TokenType: gttDefault),
    (Keyword: KEYWORD_EXTENDS; TokenType: gttExtends),
    (Keyword: KEYWORD_FINALLY; TokenType: gttFinally),
    (Keyword: KEYWORD_CONTINUE; TokenType: gttContinue),
    (Keyword: KEYWORD_FUNCTION; TokenType: gttFunction),
    (Keyword: KEYWORD_INSTANCEOF; TokenType: gttInstanceof)
  );
var
  I: Integer;
begin
  for I := Low(ExpectedKeywordTokens) to High(ExpectedKeywordTokens) do
    AssertTokenizesKeywordToken(ExpectedKeywordTokens[I].Keyword, ExpectedKeywordTokens[I].TokenType);
end;

{ ES2026 §12.7: the name after `#` is an IdentifierName. The keyword is scanned
  three times, new to the lexer and then known to it, and a fourth time next to
  a no-break space, which ends the name but takes another path through the
  lexer. Only the ones after `#` are names. }
procedure TLexerTests.TestTokenizesPrivateNameSpelledLikeKeyword;
const
  NO_BREAK_SPACE = #$C2#$A0;
  EXPECTED: array[0..7] of TGocciaTokenType = (gttHash, gttIdentifier,
    gttReturn, gttHash, gttIdentifier, gttHash, gttIdentifier, gttEOF);
var
  Lexer: TGocciaLexer;
  Tokens: TGocciaTokenList;
  I: Integer;
begin
  Lexer := TGocciaLexer.Create(
    '#return return #return #return' + NO_BREAK_SPACE, 'private-name.js');
  try
    ScanAllTokens(Lexer, glgInputElementDiv);
    Tokens := Lexer.Tokens;
    Expect<Integer>(Tokens.Count).ToBe(Length(EXPECTED));
    for I := 0 to High(EXPECTED) do
      Expect<TGocciaTokenType>(Tokens[I].TokenType).ToBe(EXPECTED[I]);
    Expect<string>(Tokens[1].Lexeme).ToBe(KEYWORD_RETURN);
    Expect<string>(Tokens[4].Lexeme).ToBe(KEYWORD_RETURN);
    Expect<string>(Tokens[6].Lexeme).ToBe(KEYWORD_RETURN);
  finally
    Lexer.Free;
  end;
end;

procedure TLexerTests.TestContextualKeywordTokensUseDivGoal;
const
  ExpectedContextualKeywordTokens: array[0..2] of TExpectedKeywordToken = (
    (Keyword: KEYWORD_AS; TokenType: gttAs),
    (Keyword: KEYWORD_FROM; TokenType: gttFrom),
    (Keyword: KEYWORD_STATIC; TokenType: gttStatic)
  );
var
  I: Integer;
begin
  for I := Low(ExpectedContextualKeywordTokens) to High(ExpectedContextualKeywordTokens) do
    AssertContextualKeywordUsesDivGoal(ExpectedContextualKeywordTokens[I].Keyword,
      ExpectedContextualKeywordTokens[I].TokenType);
end;

procedure TLexerTests.TestUnicodeIdentifierStartAndPartCodePoints;
const
  UNICODE_GREEK_SMALL_LETTER_PI = #$03C0;
  UNICODE_ROCKET = #$D83D#$DE80;
  UNICODE_ZERO_WIDTH_NON_JOINER = #$200C;
begin
  AssertTokenizesIdentifier(UNICODE_GREEK_SMALL_LETTER_PI,
    UNICODE_GREEK_SMALL_LETTER_PI);
  AssertTokenizesIdentifier('\u03C0', UNICODE_GREEK_SMALL_LETTER_PI);
  AssertTokenizesIdentifier('a\u200C', 'a' + UNICODE_ZERO_WIDTH_NON_JOINER);
  AssertTokenizesIdentifier(UNICODE_ROCKET, UNICODE_ROCKET);
end;

procedure TLexerTests.TestEscapedIdentifiersUseECMAScriptIdentifierRules;
begin
  AssertIdentifierRaisesLexerError('\u200C', 'Invalid identifier escape');
  AssertIdentifierRaisesLexerError('\u200D', 'Invalid identifier escape');
  AssertIdentifierRaisesLexerError('\u{1F680}', 'Invalid identifier escape');
  { ID_Start and ID_Continue without ID_Start, both new in Unicode 18.0.0 }
  AssertTokenizesIdentifier('\uA7DD', #$A7DD);
  AssertTokenizesIdentifier('a\u1ADE', 'a'#$1ADE);
  AssertIdentifierRaisesLexerError('\u1ADE', 'Invalid identifier escape');
end;

procedure TLexerTests.TestCRIncrementsLineInWhitespace;
var
  Lexer: TGocciaLexer;
  Tokens: TGocciaTokenList;
begin
  // Standalone CR between statements
  Lexer := TGocciaLexer.Create('const a = 1;' + #13 + 'const b = 2;', '<test>');
  try
    ScanAllTokens(Lexer, glgInputElementRegExp);
    Tokens := Lexer.Tokens;
    // Second 'const' at index 5 should be on line 2, column 1
    Expect<TGocciaTokenType>(Tokens[5].TokenType).ToBe(gttConst);
    Expect<Integer>(Tokens[5].StartLine).ToBe(2);
    Expect<Integer>(Tokens[5].Column).ToBe(1);
  finally
    Lexer.Free;
  end;

  // CRLF counts as a single line break
  Lexer := TGocciaLexer.Create('const a = 1;' + #13#10 + 'const b = 2;', '<test>');
  try
    ScanAllTokens(Lexer, glgInputElementRegExp);
    Tokens := Lexer.Tokens;
    Expect<TGocciaTokenType>(Tokens[5].TokenType).ToBe(gttConst);
    Expect<Integer>(Tokens[5].StartLine).ToBe(2);
    Expect<Integer>(Tokens[5].Column).ToBe(1);
  finally
    Lexer.Free;
  end;
end;

procedure TLexerTests.TestECMAScriptUnicodeWhitespaceCodePoints;
const
  UNICODE_OGHAM_SPACE = #$1680;
  UNICODE_EM_SPACE = #$2003;
  UNICODE_NARROW_NO_BREAK_SPACE = #$202F;
  UNICODE_MEDIUM_MATHEMATICAL_SPACE = #$205F;
  UNICODE_IDEOGRAPHIC_SPACE = #$3000;
  UNICODE_ZERO_WIDTH_NO_BREAK_SPACE = #$FEFF;
  WhitespaceSamples: array[0..5] of string = (
    UNICODE_OGHAM_SPACE,
    UNICODE_EM_SPACE,
    UNICODE_NARROW_NO_BREAK_SPACE,
    UNICODE_MEDIUM_MATHEMATICAL_SPACE,
    UNICODE_IDEOGRAPHIC_SPACE,
    UNICODE_ZERO_WIDTH_NO_BREAK_SPACE
  );
var
  I: Integer;
  Lexer: TGocciaLexer;
  Tokens: TGocciaTokenList;
begin
  for I := Low(WhitespaceSamples) to High(WhitespaceSamples) do
  begin
    Lexer := TGocciaLexer.Create('/x/g' + WhitespaceSamples[I] +
      '; var' + WhitespaceSamples[I] + 'name;', '<test>');
    try
      ScanAllTokens(Lexer, glgInputElementRegExp);
      Tokens := Lexer.Tokens;
      Expect<Integer>(Tokens.Count).ToBe(6);
      Expect<TGocciaTokenType>(Tokens[0].TokenType).ToBe(gttRegex);
      Expect<TGocciaTokenType>(Tokens[1].TokenType).ToBe(gttSemicolon);
      Expect<TGocciaTokenType>(Tokens[2].TokenType).ToBe(gttVar);
      Expect<TGocciaTokenType>(Tokens[3].TokenType).ToBe(gttIdentifier);
      Expect<string>(Tokens[3].Lexeme).ToBe('name');
      Expect<TGocciaTokenType>(Tokens[4].TokenType).ToBe(gttSemicolon);
    finally
      Lexer.Free;
    end;
  end;
end;

procedure TLexerTests.TestCRIncrementsLineInBlockComment;
var
  Lexer: TGocciaLexer;
  Tokens: TGocciaTokenList;
begin
  // Standalone CR inside block comment
  Lexer := TGocciaLexer.Create('/* a' + #13 + 'b */const x = 1;', '<test>');
  try
    ScanAllTokens(Lexer, glgInputElementRegExp);
    Tokens := Lexer.Tokens;
    Expect<TGocciaTokenType>(Tokens[0].TokenType).ToBe(gttConst);
    Expect<Integer>(Tokens[0].StartLine).ToBe(2);
  finally
    Lexer.Free;
  end;

  // CRLF inside block comment counts as single line break
  Lexer := TGocciaLexer.Create('/* a' + #13#10 + 'b */const x = 1;', '<test>');
  try
    ScanAllTokens(Lexer, glgInputElementRegExp);
    Tokens := Lexer.Tokens;
    Expect<TGocciaTokenType>(Tokens[0].TokenType).ToBe(gttConst);
    Expect<Integer>(Tokens[0].StartLine).ToBe(2);
  finally
    Lexer.Free;
  end;
end;

procedure TLexerTests.TestUnicodeLineTerminatorsInBlockComment;
const
  UNICODE_LINE_SEPARATOR = #$2028;
  UNICODE_PARAGRAPH_SEPARATOR = #$2029;
var
  Lexer: TGocciaLexer;
  Tokens: TGocciaTokenList;
begin
  Lexer := TGocciaLexer.Create('/* a' + UNICODE_LINE_SEPARATOR + 'b */const x = 1;', '<test>');
  try
    ScanAllTokens(Lexer, glgInputElementRegExp);
    Tokens := Lexer.Tokens;
    Expect<TGocciaTokenType>(Tokens[0].TokenType).ToBe(gttConst);
    Expect<Integer>(Tokens[0].StartLine).ToBe(2);
  finally
    Lexer.Free;
  end;

  Lexer := TGocciaLexer.Create('/* a' + UNICODE_PARAGRAPH_SEPARATOR + 'b */const x = 1;', '<test>');
  try
    ScanAllTokens(Lexer, glgInputElementRegExp);
    Tokens := Lexer.Tokens;
    Expect<TGocciaTokenType>(Tokens[0].TokenType).ToBe(gttConst);
    Expect<Integer>(Tokens[0].StartLine).ToBe(2);
  finally
    Lexer.Free;
  end;
end;

procedure TLexerTests.TestUnicodeLineTerminatorsBetweenTokens;
const
  UNICODE_LINE_SEPARATOR = #$2028;
  UNICODE_PARAGRAPH_SEPARATOR = #$2029;
var
  Lexer: TGocciaLexer;
  Tokens: TGocciaTokenList;
begin
  Lexer := TGocciaLexer.Create(
    'var' + UNICODE_LINE_SEPARATOR + 'x' + UNICODE_PARAGRAPH_SEPARATOR +
    '=' + UNICODE_LINE_SEPARATOR + '1' + UNICODE_PARAGRAPH_SEPARATOR + ';',
    '<test>');
  try
    ScanAllTokens(Lexer, glgInputElementRegExp);
    Tokens := Lexer.Tokens;
    Expect<TGocciaTokenType>(Tokens[0].TokenType).ToBe(gttVar);
    Expect<TGocciaTokenType>(Tokens[1].TokenType).ToBe(gttIdentifier);
    Expect<string>(Tokens[1].Lexeme).ToBe('x');
    Expect<TGocciaTokenType>(Tokens[2].TokenType).ToBe(gttAssign);
    Expect<TGocciaTokenType>(Tokens[3].TokenType).ToBe(gttNumber);
    Expect<TGocciaTokenType>(Tokens[4].TokenType).ToBe(gttSemicolon);
  finally
    Lexer.Free;
  end;
end;

procedure TLexerTests.TestRegexLiteralPreservesRawPattern;
const
  REGEX_SEPARATOR = #0;
  PATTERN = 'a\/b[\/]';
  FLAGS = 'gi';
var
  Lexer: TGocciaLexer;
  Tokens: TGocciaTokenList;
begin
  Lexer := TGocciaLexer.Create('const value = /a\/b[\/]/gi;', '<test>');
  try
    ScanAllTokens(Lexer, glgInputElementRegExp);
    Tokens := Lexer.Tokens;
    Expect<TGocciaTokenType>(Tokens[3].TokenType).ToBe(gttRegex);
    Expect<string>(Tokens[3].Lexeme).ToBe(
      IntToStr(Length(PATTERN)) + REGEX_SEPARATOR + PATTERN + FLAGS);
  finally
    Lexer.Free;
  end;
end;

procedure TLexerTests.TestLexicalGoalSelectsSlashTokenization;
const
  REGEX_SEPARATOR = #0;
var
  Lexer: TGocciaLexer;
  Token: TGocciaToken;
begin
  Lexer := TGocciaLexer.Create('/=', '<test>');
  try
    Token := Lexer.ScanNextToken(glgInputElementDiv);
    Expect<TGocciaTokenType>(Token.TokenType).ToBe(gttSlashAssign);
  finally
    Lexer.Free;
  end;

  Lexer := TGocciaLexer.Create('/=/', '<test>');
  try
    Token := Lexer.ScanNextToken(glgInputElementRegExp);
    Expect<TGocciaTokenType>(Token.TokenType).ToBe(gttRegex);
    Expect<string>(Token.Lexeme).ToBe('1' + REGEX_SEPARATOR + '=');
  finally
    Lexer.Free;
  end;
end;

procedure TLexerTests.TestRegexUnterminatedAtEOF;
var
  Lexer: TGocciaLexer;
  Raised: Boolean;
  MessageMatches: Boolean;
begin
  Lexer := TGocciaLexer.Create('const value = /', '<test>');
  try
    Raised := False;
    MessageMatches := False;
    try
      ScanAllTokens(Lexer, glgInputElementRegExp);
    except
      on E: TGocciaLexerError do
      begin
        Raised := True;
        MessageMatches := Pos('Unterminated regular expression literal', E.Message) > 0;
      end;
    end;
    Expect<Boolean>(Raised).ToBe(True);
    Expect<Boolean>(MessageMatches).ToBe(True);
  finally
    Lexer.Free;
  end;
end;

procedure TLexerTests.TestAwaitSlashLookaheadStopsAtUnicodeLineTerminators;
const
  UNICODE_LINE_SEPARATOR = #$2028;
  UNICODE_PARAGRAPH_SEPARATOR = #$2029;
var
  Lexer: TGocciaLexer;
  Tokens: TGocciaTokenList;
begin
  Lexer := TGocciaLexer.Create(
    'const half = (await) => await/' + UNICODE_LINE_SEPARATOR + '/2/;',
    '<test>');
  try
    ScanGoalSequence(Lexer, [
      glgInputElementRegExp, glgInputElementRegExp, glgInputElementRegExp,
      glgInputElementRegExp, glgInputElementRegExp, glgInputElementRegExp,
      glgInputElementRegExp, glgInputElementRegExp, glgInputElementDiv,
      glgInputElementRegExp
    ]);
    Tokens := Lexer.Tokens;
    Expect<TGocciaTokenType>(Tokens[8].TokenType).ToBe(gttSlash);
    Expect<TGocciaTokenType>(Tokens[9].TokenType).ToBe(gttRegex);
  finally
    Lexer.Free;
  end;

  Lexer := TGocciaLexer.Create(
    'const half = (await) => await/' + UNICODE_PARAGRAPH_SEPARATOR + '/2/;',
    '<test>');
  try
    ScanGoalSequence(Lexer, [
      glgInputElementRegExp, glgInputElementRegExp, glgInputElementRegExp,
      glgInputElementRegExp, glgInputElementRegExp, glgInputElementRegExp,
      glgInputElementRegExp, glgInputElementRegExp, glgInputElementDiv,
      glgInputElementRegExp
    ]);
    Tokens := Lexer.Tokens;
    Expect<TGocciaTokenType>(Tokens[8].TokenType).ToBe(gttSlash);
    Expect<TGocciaTokenType>(Tokens[9].TokenType).ToBe(gttRegex);
  finally
    Lexer.Free;
  end;
end;

procedure TLexerTests.TestNumericSeparatorsNormalize;
var
  Lexer: TGocciaLexer;
  Tokens: TGocciaTokenList;
begin
  Lexer := TGocciaLexer.Create('const a = 1_234.5_6e7_8; const b = 0xFF_FFn;', '<test>');
  try
    ScanAllTokens(Lexer, glgInputElementRegExp);
    Tokens := Lexer.Tokens;
    Expect<TGocciaTokenType>(Tokens[3].TokenType).ToBe(gttNumber);
    Expect<string>(Tokens[3].Lexeme).ToBe('1234.56e78');
    Expect<TGocciaTokenType>(Tokens[8].TokenType).ToBe(gttBigInt);
    Expect<string>(Tokens[8].Lexeme).ToBe('0xFFFF');
  finally
    Lexer.Free;
  end;
end;

procedure TLexerTests.TestTemplateInterpolationTracksLineTerminators;
var
  Lexer: TGocciaLexer;
  Tokens: TGocciaTokenList;
begin
  Lexer := TGocciaLexer.Create('`a${/* x' + #13#10 + '*/ 1}b`;const x = 1;', '<test>');
  try
    ScanGoalSequence(Lexer, [
      glgInputElementRegExp,
      glgInputElementRegExp,
      glgInputElementRegExp,
      glgInputElementTemplateTail,
      glgInputElementRegExp,
      glgInputElementRegExp
    ]);
    Tokens := Lexer.Tokens;
    Expect<TGocciaTokenType>(Tokens[0].TokenType).ToBe(gttTemplateHead);
    Expect<TGocciaTokenType>(Tokens[3].TokenType).ToBe(gttTemplateTail);
    Expect<TGocciaTokenType>(Tokens[5].TokenType).ToBe(gttConst);
    Expect<Integer>(Tokens[5].StartLine).ToBe(2);
    Expect<Integer>(Tokens[5].Column).ToBe(9);
  finally
    Lexer.Free;
  end;
end;

procedure TLexerTests.TestTemplateLineContinuationRawNormalizesTerminators;
const
  UNICODE_LINE_SEPARATOR = #$2028;
  UNICODE_PARAGRAPH_SEPARATOR = #$2029;
var
  ExpectedRaw: string;
  Lexer: TGocciaLexer;
  Token: TGocciaToken;
begin
  ExpectedRaw := '\' + #10 + '\' + #10 + '\' + #10 + '\' +
    UNICODE_LINE_SEPARATOR + '\' + UNICODE_PARAGRAPH_SEPARATOR;
  Lexer := TGocciaLexer.Create('`\' + #13 + '\' + #13#10 + '\' + #10 +
    '\' + UNICODE_LINE_SEPARATOR + '\' + UNICODE_PARAGRAPH_SEPARATOR + '`',
    '<test>');
  try
    Token := Lexer.ScanNextToken(glgInputElementRegExp);
    Expect<TGocciaTokenType>(Token.TokenType).ToBe(gttTemplate);
    Expect<string>(Token.TemplateValue.Cooked).ToBe('');
    Expect<string>(Token.TemplateValue.Raw).ToBe(ExpectedRaw);
    Expect<Boolean>(Token.TemplateValue.CookedValid).ToBe(True);
    Token := Lexer.ScanNextToken(glgInputElementRegExp);
    Expect<TGocciaTokenType>(Token.TokenType).ToBe(gttEOF);
  finally
    Lexer.Free;
  end;
end;

procedure TLexerTests.TestUnicodeEscapeOverflowRaisesLexerError;
var
  Lexer: TGocciaLexer;
  Raised: Boolean;
  MessageMatches: Boolean;
begin
  Lexer := TGocciaLexer.Create(
    'const value = "\u{FFFFFFFFFFFFFFFFFFFFFFFF}";',
    '<test>');
  try
    Raised := False;
    MessageMatches := False;
    try
      ScanAllTokens(Lexer, glgInputElementRegExp);
    except
      on E: TGocciaLexerError do
      begin
        Raised := True;
        MessageMatches := Pos('Invalid unicode code point', E.Message) > 0;
      end;
    end;
    Expect<Boolean>(Raised).ToBe(True);
    Expect<Boolean>(MessageMatches).ToBe(True);
  finally
    Lexer.Free;
  end;
end;

begin
  TestRunnerProgram.AddSuite(TLexerTests.Create('Lexer'));
  RunGocciaTests;
  ExitCode := TestResultToExitCode;
end.
