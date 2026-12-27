program Goccia.TextSemantics.Test;

{$I Goccia.inc}

uses
  Classes,
  SysUtils,

  TestingPascalLibrary,

  Goccia.ProcessEncoding,
  Goccia.TextEncoding,
  Goccia.TextSemantics;

type
  TTextSemanticsTests = class(TTestSuite)
  private
    procedure TestTrimECMAScriptWhitespace;
    procedure TestUnicodeCaseMapping;
    procedure TestTryMapECMAScriptCaseChars;
    procedure TestTryMapECMAScriptLanguageCaseChars;
    procedure TestUTF8WellFormedChecks;
    procedure TestUTF8EncodingSizesOutputExactly;
    procedure TestUTF16WellFormedChecks;
    procedure TestUTF16CodePointIndexing;
    procedure TestUTF16CodeUnitIndexing;
    procedure TestDescribeCharacterAt;
    procedure TestCharacterMatchesAt;
    procedure TestHasSurrogateCodeUnit;
    procedure TestUTF16StringRepetition;
    procedure TestUTF16StringIdentity;
    procedure TestReplacementPatternExpansion;
    procedure TestECMAScriptSourceLinesSplitUnicodeLineTerminators;
    procedure TestTextLineHelpersPreserveUnicode;
    procedure TestSourceLinesKeepNonASCIILinesBesideASCIIOnes;
    procedure TestNewlineNormalization;
    procedure TestSteppedNewlineNormalization;
    procedure TestTooLongATextIsRefused;
    procedure TestSourceTextFallsBackAfterMutation;
    procedure TestUTF8ConversionsRoundTripASCIIAndNonASCII;
    procedure TestSourceLineTextComesFromTheText;
    procedure TestLFToNativeLineBreaks;
  public
    procedure SetupTests; override;
  end;

procedure TTextSemanticsTests.SetupTests;
begin
  Test('TrimECMAScriptWhitespace removes Unicode whitespace',
    TestTrimECMAScriptWhitespace);
  Test('Unicode case mapping handles non-ASCII text',
    TestUnicodeCaseMapping);
  Test('TryMapECMAScriptCaseChars matches default mapping and checks cancel',
    TestTryMapECMAScriptCaseChars);
  Test('TryMapECMAScriptCaseChars applies the az, lt and tr entries',
    TestTryMapECMAScriptLanguageCaseChars);
  Test('UTF-8 decoder rejects invalid byte sequences',
    TestUTF8WellFormedChecks);
  Test('UTF-8 encoder sizes its output exactly',
    TestUTF8EncodingSizesOutputExactly);
  Test('UTF-16 well-formed helpers follow surrogate pairing',
    TestUTF16WellFormedChecks);
  Test('Code point helpers index UTF-16 text',
    TestUTF16CodePointIndexing);
  Test('UTF-16 code unit helpers count astral characters as surrogate pairs',
    TestUTF16CodeUnitIndexing);
  Test('DescribeCharacterAt names a whole code point or an unpaired surrogate',
    TestDescribeCharacterAt);
  Test('CharacterMatchesAt and SameCharacterAt compare whole characters',
    TestCharacterMatchesAt);
  Test('HasSurrogateCodeUnit finds a pair or an unpaired surrogate',
    TestHasSurrogateCodeUnit);
  Test('UTF-16 string repetition preserves exact code units',
    TestUTF16StringRepetition);
  Test('UTF-16 string identity compares canonical code units',
    TestUTF16StringIdentity);
  Test('Replacement pattern expansion follows GetSubstitution tokens',
    TestReplacementPatternExpansion);
  Test('ECMAScript source lines split Unicode line terminators',
    TestECMAScriptSourceLinesSplitUnicodeLineTerminators);
  Test('Text line helpers preserve Unicode text',
    TestTextLineHelpersPreserveUnicode);
  Test('Source lines keep non-ASCII lines intact beside ASCII ones',
    TestSourceLinesKeepNonASCIILinesBesideASCIIOnes);
  Test('Newline normalization rewrites CR and CRLF and nothing else',
    TestNewlineNormalization);
  Test('Newline normalization with a step gives what it gives without one',
    TestSteppedNewlineNormalization);
  Test('A text longer than any string is refused', TestTooLongATextIsRefused);
  Test('Preserved source text falls back after line-list mutation',
    TestSourceTextFallsBackAfterMutation);
  Test('UTF-8 conversions round-trip ASCII and non-ASCII text',
    TestUTF8ConversionsRoundTripASCIIAndNonASCII);
  Test('A source line comes from the kept text, split as the list was',
    TestSourceLineTextComesFromTheText);
  Test('LFToNativeLineBreaks gives each LF the platform line break',
    TestLFToNativeLineBreaks);
end;

procedure TTextSemanticsTests.TestTrimECMAScriptWhitespace;
const
  NO_BREAK_SPACE = #$00A0;
  EN_QUAD = #$2000;
  OGHAM_SPACE_MARK = #$1680;
  BYTE_ORDER_MARK = #$FEFF;
var
  Text: string;
begin
  Text := NO_BREAK_SPACE + EN_QUAD + 'hello' + OGHAM_SPACE_MARK +
    BYTE_ORDER_MARK;
  Expect<string>(TrimECMAScriptWhitespace(Text)).ToBe('hello');
  Expect<string>(TrimECMAScriptWhitespaceStart(Text)).ToBe(
    'hello' + OGHAM_SPACE_MARK + BYTE_ORDER_MARK);
  Expect<string>(TrimECMAScriptWhitespaceEnd(Text)).ToBe(
    NO_BREAK_SPACE + EN_QUAD + 'hello');
end;

procedure TTextSemanticsTests.TestUnicodeCaseMapping;
const
  UPPER_TEXT = #$00C9 + #$00D6 + #$03A3;
  LOWER_TEXT = #$00E9 + #$00F6 + #$03C2;
  NONCHARACTER = #$FDD0;
  HIGH_SURROGATE = #$D800;
begin
  Expect<string>(ECMAScriptDefaultLowerCase(UPPER_TEXT)).ToBe(LOWER_TEXT);
  Expect<string>(ECMAScriptDefaultUpperCase(LOWER_TEXT)).ToBe(UPPER_TEXT);
  Expect<string>(ECMAScriptDefaultLowerCase(#$0130)).ToBe('i' + #$0307);
  Expect<string>(ECMAScriptDefaultLowerCase('A' + #$03A3)).ToBe(
    'a' + #$03C2);
  Expect<string>(ECMAScriptDefaultUpperCase(
    'a' + NONCHARACTER + #$00DF)).ToBe(
    'A' + NONCHARACTER + 'SS');
  Expect<string>(ECMAScriptDefaultLowerCase(
    'A' + NONCHARACTER + #$0130)).ToBe(
    'a' + NONCHARACTER + 'i' + #$0307);
  Expect<string>(ECMAScriptDefaultLowerCase(
    'A' + HIGH_SURROGATE)).ToBe(
    'a' + HIGH_SURROGATE);
  Expect<string>(ECMAScriptDefaultUpperCase(
    'a' + HIGH_SURROGATE)).ToBe(
    'A' + HIGH_SURROGATE);
  Expect<string>(ECMAScriptDefaultUpperCase(#$D801#$DC28)).ToBe(
    #$D801#$DC00);
  Expect<string>(ECMAScriptDefaultLowerCase(#$D801#$DC00)).ToBe(
    #$D801#$DC28);
  Expect<string>(ECMAScriptDefaultUpperCase(#$FB03)).ToBe('FFI');
  Expect<string>(ECMAScriptDefaultLowerCase('A' + #$03A3 + #$0301)).ToBe(
    'a' + #$03C2 + #$0301);
  Expect<string>(ECMAScriptDefaultLowerCase(
    'A' + #$03A3 + #$0301 + 'B')).ToBe(
    'a' + #$03C3 + #$0301 + 'b');
end;

var
  GCaseCancelChecks: Integer;
  GCaseCancelLimit: Integer;

function CaseCancelCheck: Boolean;
begin
  Inc(GCaseCancelChecks);
  Result := (GCaseCancelLimit > 0) and (GCaseCancelChecks >= GCaseCancelLimit);
end;

procedure TTextSemanticsTests.TestTryMapECMAScriptCaseChars;
var
  Input, Mapped, IgnorableRun: string;
  CodeUnit: Integer;
begin
  SetLength(Input, 256);
  for CodeUnit := 0 to 255 do
    Input[CodeUnit + 1] := WideChar(CodeUnit);
  GCaseCancelChecks := 0;
  GCaseCancelLimit := 0;
  Expect<Boolean>(TryMapECMAScriptCaseChars(PWideChar(Input),
    Length(Input), False, cmrDefault, @CaseCancelCheck, Mapped)).ToBe(True);
  Expect<string>(Mapped).ToBe(ECMAScriptDefaultLowerCase(Input));
  Expect<Boolean>(TryMapECMAScriptCaseChars(PWideChar(Input),
    Length(Input), True, cmrDefault, @CaseCancelCheck, Mapped)).ToBe(True);
  Expect<string>(Mapped).ToBe(ECMAScriptDefaultUpperCase(Input));

  // Final_Sigma looks past more than 4,096 Case_Ignorable characters in both
  // directions and polls the cancel callback while scanning them.
  IgnorableRun := StringOfChar(#$0301, 5000);
  Input := 'A' + IgnorableRun + #$03A3 + IgnorableRun;
  GCaseCancelChecks := 0;
  GCaseCancelLimit := 0;
  Expect<Boolean>(TryMapECMAScriptCaseChars(PWideChar(Input),
    Length(Input), False, cmrDefault, @CaseCancelCheck, Mapped)).ToBe(True);
  Expect<string>(Mapped).ToBe('a' + IgnorableRun + #$03C2 + IgnorableRun);
  Expect<Boolean>(GCaseCancelChecks >= 3).ToBe(True);

  Input := 'A' + IgnorableRun + #$03A3 + IgnorableRun + 'B';
  GCaseCancelChecks := 0;
  GCaseCancelLimit := 0;
  Expect<Boolean>(TryMapECMAScriptCaseChars(PWideChar(Input),
    Length(Input), False, cmrDefault, @CaseCancelCheck, Mapped)).ToBe(True);
  Expect<string>(Mapped).ToBe('a' + IgnorableRun + #$03C3 + IgnorableRun + 'b');

  // Cancelled at the first look, before the sigma is reached.
  GCaseCancelChecks := 0;
  GCaseCancelLimit := 1;
  Expect<Boolean>(TryMapECMAScriptCaseChars(PWideChar(Input),
    Length(Input), False, cmrDefault, @CaseCancelCheck, Mapped)).ToBe(False);
  Expect<string>(Mapped).ToBe('');

  Input := StringOfChar(#$00E9, 10000);
  GCaseCancelChecks := 0;
  GCaseCancelLimit := 1;
  Expect<Boolean>(TryMapECMAScriptCaseChars(PWideChar(Input),
    Length(Input), True, cmrDefault, @CaseCancelCheck, Mapped)).ToBe(False);
  Expect<string>(Mapped).ToBe('');
end;

procedure TTextSemanticsTests.TestTryMapECMAScriptLanguageCaseChars;

  function MapCase(const AInput: string; const AUppercase: Boolean;
    const ARules: TCaseMappingRules): string;
  begin
    Expect<Boolean>(TryMapECMAScriptCaseChars(PWideChar(AInput),
      Length(AInput), AUppercase, ARules, nil, Result)).ToBe(True);
  end;

var
  Input, Mapped: string;
  Rules: TCaseMappingRules;
begin
  Expect<string>(MapCase('I i'#$0130, False, cmrTurkic)).ToBe(#$0131' ii');
  Expect<string>(MapCase('I i'#$0131, True, cmrTurkic)).ToBe('I '#$0130'I');
  Expect<string>(MapCase('I'#$0301, False, cmrLithuanian)).ToBe(
    'i'#$0307#$0301);
  Expect<string>(MapCase('i'#$0307, True, cmrLithuanian)).ToBe('I');

  // The scan for what follows the I passes the marks, and the first look is
  // its own.
  Input := 'I' + StringOfChar(#$0316, 10000);
  for Rules := cmrTurkic to cmrLithuanian do
  begin
    GCaseCancelChecks := 0;
    GCaseCancelLimit := 1;
    Expect<Boolean>(TryMapECMAScriptCaseChars(PWideChar(Input),
      Length(Input), False, Rules, @CaseCancelCheck, Mapped)).ToBe(False);
    Expect<string>(Mapped).ToBe('');
  end;
end;

procedure TTextSemanticsTests.TestUTF8WellFormedChecks;
var
  Bytes: TBytes;
  ErrorOffset: Integer;
  Text: string;
begin
  Expect<Boolean>(TryDecodeUTF8(TBytes.Create($F0, $9F, $98, $80), Text,
    ErrorOffset))
    .ToBe(True);
  Expect<Integer>(ErrorOffset).ToBe(-1);
  Expect<string>(Text).ToBe(#$D83D#$DE00);
  Expect<Boolean>(TryDecodeUTF8(TBytes.Create(Ord('a'), $C0, $80), Text,
    ErrorOffset)).ToBe(False);
  Expect<Integer>(ErrorOffset).ToBe(1);
  Expect<Boolean>(TryDecodeUTF8(TBytes.Create($ED, $A0, $80), Text,
    ErrorOffset))
    .ToBe(False);
  Expect<Integer>(ErrorOffset).ToBe(0);
  Expect<Boolean>(TryEncodeUTF8('a' + #$D800, Bytes, ErrorOffset))
    .ToBe(False);
  Expect<Integer>(ErrorOffset).ToBe(1);
  Expect<string>(DecodeUTF8WithReplacement(
    TBytes.Create(Ord('a'), $C0, $80, Ord('b')))).ToBe(
    'a' + #$FFFD + #$FFFD + 'b');
  Expect<string>(DecodeUTF8WithReplacement(
    TBytes.Create($E2, Ord('A'), Ord('B')))).ToBe(#$FFFD + 'AB');
  Expect<string>(DecodeUTF8WithReplacement(
    TBytes.Create($E2, $80, Ord('A')))).ToBe(#$FFFD + 'A');
end;

function BytesToHex(const ABytes: TBytes): string;
var
  I: Integer;
begin
  Result := '';
  for I := 0 to High(ABytes) do
    Result := Result + IntToHex(ABytes[I], 2);
end;

procedure TTextSemanticsTests.TestUTF8EncodingSizesOutputExactly;
var
  Bytes: TBytes;
  ErrorOffset, I: Integer;
  Text: string;
begin
  Expect<Boolean>(TryEncodeUTF8('', Bytes, ErrorOffset)).ToBe(True);
  Expect<Integer>(ErrorOffset).ToBe(-1);
  Expect<Integer>(Length(Bytes)).ToBe(0);
  Expect<Integer>(Length(EncodeUTF8WithReplacement(''))).ToBe(0);

  Expect<Boolean>(TryEncodeUTF8('a' + #$00E9 + #$4E2D + #$D83D#$DE00, Bytes,
    ErrorOffset)).ToBe(True);
  Expect<Integer>(ErrorOffset).ToBe(-1);
  Expect<string>(BytesToHex(Bytes)).ToBe('61C3A9E4B8ADF09F9880');

  // Unpaired surrogates, a reversed pair and one at the end become U+FFFD
  Expect<string>(BytesToHex(EncodeUTF8WithReplacement(
    #$D800 + 'b' + #$DFFF + #$DE00#$D83D + 'a' + #$D83D))).ToBe(
    'EFBFBD62EFBFBDEFBFBDEFBFBD61EFBFBD');
  Expect<string>(BytesToHex(EncodeUTF8WithReplacement(
    #$D83D#$D83D#$DE00))).ToBe('EFBFBDF09F9880');

  // Without replacement, the bytes before the first unpaired surrogate remain
  Expect<Boolean>(TryEncodeUTF8('ab' + #$DC00 + 'c', Bytes, ErrorOffset))
    .ToBe(False);
  Expect<Integer>(ErrorOffset).ToBe(2);
  Expect<string>(BytesToHex(Bytes)).ToBe('6162');
  Expect<Boolean>(TryEncodeUTF8(#$D83D#$DE00 + #$D800, Bytes, ErrorOffset))
    .ToBe(False);
  Expect<Integer>(ErrorOffset).ToBe(2);
  Expect<string>(BytesToHex(Bytes)).ToBe('F09F9880');

  Text := '';
  for I := 1 to 10000 do
    Text := Text + 'a' + #$00E9 + #$4E2D + #$D83D#$DE00;
  Bytes := EncodeUTF8WithReplacement(Text);
  Expect<Integer>(Length(Bytes)).ToBe(100000);
  Expect<string>(BytesToHex(Copy(Bytes, 99990, 10))).ToBe(
    '61C3A9E4B8ADF09F9880');
end;

procedure TTextSemanticsTests.TestUTF16WellFormedChecks;
const
  HIGH_SURROGATE = #$D83D;
  LOW_SURROGATE = #$DCA9;
  PILE_OF_POO = #$D83D#$DCA9;
begin
  Expect<Boolean>(IsWellFormedUTF16('a' + HIGH_SURROGATE +
    LOW_SURROGATE + 'd')).ToBe(True);
  Expect<Boolean>(IsWellFormedUTF16(PILE_OF_POO)).ToBe(True);
  Expect<Boolean>(IsWellFormedUTF16(HIGH_SURROGATE)).ToBe(False);
  Expect<Boolean>(IsWellFormedUTF16(LOW_SURROGATE)).ToBe(False);
  Expect<Boolean>(IsWellFormedUTF16(HIGH_SURROGATE +
    HIGH_SURROGATE)).ToBe(False);
  Expect<string>(ToWellFormedUTF16('a' + HIGH_SURROGATE +
    LOW_SURROGATE + 'd')).ToBe('a' + PILE_OF_POO + 'd');
  Expect<string>(ToWellFormedUTF16('a' + HIGH_SURROGATE + 'd')).ToBe(
    'a' + UNICODE_REPLACEMENT_CHARACTER + 'd');
  Expect<string>(ToWellFormedUTF16(LOW_SURROGATE +
    HIGH_SURROGATE)).ToBe(
    UNICODE_REPLACEMENT_CHARACTER + UNICODE_REPLACEMENT_CHARACTER);
end;

procedure TTextSemanticsTests.TestUTF16CodePointIndexing;
const
  LINE_SEPARATOR = #$2028;
  PARAGRAPH_SEPARATOR = #$2029;
  NONCHARACTER = #$FFFF;
  HIGH_SURROGATE = #$D800;
var
  Text: string;
begin
  Text := 'a' + LINE_SEPARATOR + PARAGRAPH_SEPARATOR + NONCHARACTER + 'b';
  Expect<Integer>(UnicodeCodePointLength(Text)).ToBe(5);
  Expect<string>(UnicodeCodePointAt(Text, 0)).ToBe('a');
  Expect<string>(UnicodeCodePointAt(Text, 1)).ToBe(LINE_SEPARATOR);
  Expect<string>(UnicodeCodePointAt(Text, 2)).ToBe(PARAGRAPH_SEPARATOR);
  Expect<string>(UnicodeCodePointAt(Text, 3)).ToBe(NONCHARACTER);
  Expect<string>(UnicodeCodePointAt(Text, 4)).ToBe('b');
  Expect<string>(UnicodeCodePointAt(Text, 5)).ToBe('');
  Expect<Integer>(UnicodeCodePointLength(HIGH_SURROGATE)).ToBe(1);
  Text := 'a' + HIGH_SURROGATE + 'b';
  Expect<Integer>(UnicodeCodePointLength(Text)).ToBe(3);
  Expect<string>(UnicodeCodePointAt(Text, 0)).ToBe('a');
  Expect<string>(UnicodeCodePointAt(Text, 2)).ToBe('b');
end;

procedure TTextSemanticsTests.TestDescribeCharacterAt;
const
  EMOJI = #$D83D#$DE00;
var
  Text: string;
begin
  Text := 'a' + #$00A9 + #$2603 + EMOJI + #$D83D + 'b' + #$DE00;
  Expect<string>(DescribeCharacterAt(Text, 1)).ToBe('a');
  Expect<string>(DescribeCharacterAt(Text, 2)).ToBe(#$00A9);
  Expect<string>(DescribeCharacterAt(Text, 3)).ToBe(#$2603);
  Expect<string>(DescribeCharacterAt(Text, 4)).ToBe(EMOJI);
  Expect<string>(DescribeCharacterAt(Text, 5)).ToBe('U+DE00');
  Expect<string>(DescribeCharacterAt(Text, 6)).ToBe('U+D83D');
  Expect<string>(DescribeCharacterAt(Text, 7)).ToBe('b');
  Expect<string>(DescribeCharacterAt(Text, 8)).ToBe('U+DE00');
  Expect<string>(DescribeCharacterAt(Text, 0)).ToBe('');
  Expect<string>(DescribeCharacterAt(Text, 9)).ToBe('');
end;

procedure TTextSemanticsTests.TestHasSurrogateCodeUnit;
begin
  Expect<Boolean>(HasSurrogateCodeUnit('')).ToBe(False);
  Expect<Boolean>(HasSurrogateCodeUnit('abc' + #$2603 + #$D7FF + #$E000))
    .ToBe(False);
  Expect<Boolean>(HasSurrogateCodeUnit('a' + #$D83D#$DE00)).ToBe(True);
  Expect<Boolean>(HasSurrogateCodeUnit('a' + #$D83D)).ToBe(True);
  Expect<Boolean>(HasSurrogateCodeUnit(#$DE00 + 'a')).ToBe(True);
end;

procedure TTextSemanticsTests.TestCharacterMatchesAt;
const
  EMOJI = #$D83D#$DE00;
  HIGH = #$D83D;
  LOW = #$DE00;
var
  Text: string;
  CharLength: Integer;
begin
  Text := 'a' + #$2603 + EMOJI + HIGH + 'b' + LOW;
  Expect<Boolean>(CharacterMatchesAt(Text, 1, 'a')).ToBe(True);
  Expect<Boolean>(CharacterMatchesAt(Text, 2, #$2603)).ToBe(True);
  Expect<Boolean>(CharacterMatchesAt(Text, 3, EMOJI)).ToBe(True);
  Expect<Boolean>(CharacterMatchesAt(Text, 3, HIGH)).ToBe(False);
  Expect<Boolean>(CharacterMatchesAt(Text, 4, LOW)).ToBe(False);
  Expect<Boolean>(CharacterMatchesAt(Text, 5, HIGH)).ToBe(True);
  Expect<Boolean>(CharacterMatchesAt(Text, 7, LOW)).ToBe(True);
  Expect<Boolean>(CharacterMatchesAt(Text, 7, EMOJI)).ToBe(False);
  Expect<Boolean>(CharacterMatchesAt(Text, 1, 'ab')).ToBe(False);
  Expect<Boolean>(CharacterMatchesAt(Text, 1, '')).ToBe(False);
  Expect<Boolean>(CharacterMatchesAt(Text, 0, 'a')).ToBe(False);
  Expect<Boolean>(CharacterMatchesAt(Text, 8, 'a')).ToBe(False);
  Expect<Boolean>(SameCharacterAt(Text, 3, EMOJI, 1, CharLength)).ToBe(True);
  Expect<Integer>(CharLength).ToBe(2);
  Expect<Boolean>(SameCharacterAt(Text, 2, #$2603, 1, CharLength)).ToBe(True);
  Expect<Integer>(CharLength).ToBe(1);
  Expect<Boolean>(SameCharacterAt(Text, 5, HIGH, 1, CharLength)).ToBe(True);
  Expect<Integer>(CharLength).ToBe(1);
  Expect<Boolean>(SameCharacterAt(Text, 3, HIGH, 1, CharLength)).ToBe(False);
  Expect<Integer>(CharLength).ToBe(0);
  Expect<Boolean>(SameCharacterAt(Text, 5, EMOJI, 1, CharLength)).ToBe(False);
  Expect<Boolean>(SameCharacterAt(Text, 1, 'b', 1, CharLength)).ToBe(False);
  Expect<Boolean>(SameCharacterAt(Text, 8, 'a', 1, CharLength)).ToBe(False);
end;

procedure TTextSemanticsTests.TestUTF16CodeUnitIndexing;
const
  LINE_SEPARATOR = #$2028;
  GRINNING_FACE = #$D83D#$DE00;
  HIGH_SURROGATE = #$D800;
var
  CodePoint: Cardinal;
  Text1, Text2: string;
begin
  Expect<Integer>(UTF16CodeUnitLength('a' + LINE_SEPARATOR + 'b')).ToBe(3);
  Expect<string>(UTF16CodeUnitAt('a' + LINE_SEPARATOR + 'b', 1)).ToBe(
    LINE_SEPARATOR);
  Expect<Integer>(UTF16CodeUnitLength('a' + GRINNING_FACE + 'b')).ToBe(4);
  Expect<string>(UTF16CodeUnitAt('a' + GRINNING_FACE + 'b', 4)).ToBe('');
  Expect<Boolean>(TryUTF16CodePointValueAt(GRINNING_FACE, 0, CodePoint))
    .ToBe(True);
  Expect<Integer>(CodePoint).ToBe($1F600);
  Expect<Boolean>(TryUTF16CodePointValueAt(GRINNING_FACE, 1, CodePoint))
    .ToBe(True);
  Expect<Integer>(CodePoint).ToBe($DE00);
  Expect<Integer>(UTF16CodeUnitLength(HIGH_SURROGATE)).ToBe(1);
  Expect<string>(UTF16CodeUnitAt(HIGH_SURROGATE, 0)).ToBe(HIGH_SURROGATE);
  Expect<Boolean>(TryUTF16CodePointValueAt(HIGH_SURROGATE, 0, CodePoint))
    .ToBe(True);
  Expect<Integer>(CodePoint).ToBe($D800);
  Expect<string>(UTF16Substring('a' + GRINNING_FACE + 'b', 1, 2)).ToBe(
    GRINNING_FACE);
  Expect<string>(UTF16Substring('a' + GRINNING_FACE + 'b', 1, 1)).ToBe(
    #$D83D);
  Expect<Integer>(UTF16IndexOf('a' + GRINNING_FACE + 'b',
    GRINNING_FACE)).ToBe(1);
  Expect<Integer>(UTF16LastIndexOf(GRINNING_FACE + 'a' +
    GRINNING_FACE, GRINNING_FACE, 4)).ToBe(3);
  Text1 := 'a' + GRINNING_FACE + 'b';
  Text2 := LINE_SEPARATOR + GRINNING_FACE;
  Expect<Integer>(UTF16CodeUnitLength(Text1)).ToBe(4);
  Expect<Integer>(UTF16CodeUnitLength(Text2)).ToBe(3);
  Expect<Integer>(UTF16CodeUnitLength(Text1)).ToBe(4);
end;

procedure TTextSemanticsTests.TestUTF16StringRepetition;
var
  Text: string;
begin
  Text := RepeatUTF16String(UTF16CodeUnitPairToString($D83D, $DE00), 2);
  Expect<Integer>(Length(Text)).ToBe(4);
  Expect<Integer>(Ord(Text[1])).ToBe($D83D);
  Expect<Integer>(Ord(Text[2])).ToBe($DE00);
  Expect<Integer>(Ord(Text[3])).ToBe($D83D);
  Expect<Integer>(Ord(Text[4])).ToBe($DE00);

  Text := RepeatUTF16String(UTF16CodeUnitToString($03B1), 3);
  Expect<Integer>(Length(Text)).ToBe(3);
  Expect<Integer>(Ord(Text[1])).ToBe($03B1);
  Expect<Integer>(Ord(Text[2])).ToBe($03B1);
  Expect<Integer>(Ord(Text[3])).ToBe($03B1);
end;

procedure TTextSemanticsTests.TestUTF16StringIdentity;
const
  GRINNING_FACE = #$D83D#$DE00;
  HIGH_SURROGATE = #$D83D;
  LOW_SURROGATE = #$DE00;
var
  SurrogatePair: string;
begin
  SurrogatePair := HIGH_SURROGATE + LOW_SURROGATE;
  Expect<Boolean>(UTF16StringsEqual(GRINNING_FACE, SurrogatePair))
    .ToBe(True);
  Expect<Cardinal>(UTF16StringHash(GRINNING_FACE)).ToBe(
    UTF16StringHash(SurrogatePair));
  Expect<Boolean>(UTF16StringsEqual('a', 'b')).ToBe(False);
  Expect<Boolean>(UTF16StringsEqual(#$00E9, #$00E8)).ToBe(False);
  Expect<Boolean>(UTF16StringsEqual(GRINNING_FACE,
    HIGH_SURROGATE)).ToBe(False);
end;

procedure TTextSemanticsTests.TestReplacementPatternExpansion;
var
  Captures: array[0..1] of TReplacementCapture;
  NamedCaptures: array[0..0] of TReplacementNamedCapture;
begin
  Captures[0].Text := 'b';
  Captures[0].Matched := True;
  Captures[1].Text := '';
  Captures[1].Matched := False;
  NamedCaptures[0].Name := 'letter';
  NamedCaptures[0].Text := 'b';
  NamedCaptures[0].Matched := True;

  Expect<string>(ExpandReplacementPattern('$$ $& $` $'' $1 $2 $3 $12',
    'bc', 'abcde', 1, Captures, NamedCaptures)).ToBe(
    '$ bc a de b  $3 b2');
  Expect<string>(ExpandReplacementPattern('$<letter>:$<missing>:$<',
    'bc', 'abcde', 1, Captures, NamedCaptures)).ToBe('b::$<');
  Expect<string>(ExpandReplacementPattern('$<letter>', 'a', 'a', 0, [],
    [])).ToBe('$<letter>');
end;

procedure TTextSemanticsTests.TestECMAScriptSourceLinesSplitUnicodeLineTerminators;
const
  LINE_SEPARATOR = #$2028;
  PARAGRAPH_SEPARATOR = #$2029;
var
  Lines: TStringList;
begin
  Lines := CreateECMAScriptSourceLines(
    'var' + LINE_SEPARATOR + 'x' + PARAGRAPH_SEPARATOR + '= 1;');
  try
    Expect<Integer>(Lines.Count).ToBe(3);
    Expect<string>(Lines[0]).ToBe('var');
    Expect<string>(Lines[1]).ToBe('x');
    Expect<string>(Lines[2]).ToBe('= 1;');
  finally
    Lines.Free;
  end;
end;

procedure TTextSemanticsTests.TestTextLineHelpersPreserveUnicode;
const
  UNICODE_WORD = 'na' + #$00EF + 've';
var
  I: Integer;
  Lines: TStringList;
  Text: string;
begin
  Lines := CreateTextLines('first' + #13#10 + UNICODE_WORD + #13);
  try
    Text := StringListToLFText(Lines);
    Expect<Integer>(Length(Text)).ToBe(
      Length('first' + #10 + UNICODE_WORD + #10));
    for I := 1 to Length(Text) do
      Expect<Integer>(Ord(Text[I])).ToBe(
        Ord(('first' + #10 + UNICODE_WORD + #10)[I]));
  finally
    Lines.Free;
  end;
end;

procedure TTextSemanticsTests.TestSourceLinesKeepNonASCIILinesBesideASCIIOnes;
const
  ASCII_LINE = 'const a = "plain";';
  UNICODE_LINE = 'const b = "na' + #$00EF + 've ' + #$D83D#$DE00 + '";';
var
  Lines: TStringList;
begin
  Lines := CreateECMAScriptSourceLines(ASCII_LINE + #10 + UNICODE_LINE + #10 +
    #10 + ASCII_LINE);
  try
    Expect<Integer>(Lines.Count).ToBe(4);
    Expect<string>(Lines[0]).ToBe(ASCII_LINE);
    Expect<string>(Lines[1]).ToBe(UNICODE_LINE);
    Expect<string>(Lines[2]).ToBe('');
    Expect<string>(Lines[3]).ToBe(ASCII_LINE);
  finally
    Lines.Free;
  end;
end;

procedure TTextSemanticsTests.TestNewlineNormalization;
const
  UNICODE_WORD = 'na' + #$00EF + 've';

  procedure ExpectNormalizedAsWithCR(const AText: string);
  begin
    Expect<string>(NormalizeNewlinesToLF(AText)).ToBe(
      Copy(NormalizeNewlinesToLF(AText + #13), 1, Length(AText)));
  end;

begin
  Expect<string>(NormalizeNewlinesToLF('a' + #10 + UNICODE_WORD + #10)).ToBe(
    'a' + #10 + UNICODE_WORD + #10);
  Expect<string>(NormalizeNewlinesToLF('a' + #13#10 + UNICODE_WORD + #13 + 'b')).ToBe(
    'a' + #10 + UNICODE_WORD + #10 + 'b');
  Expect<string>(NormalizeNewlinesToLF('a' + #13 + 'b')).ToBe('a' + #10 + 'b');
  Expect<string>(NormalizeNewlinesToLF('')).ToBe('');
  // Text without a CR is treated as the same text with one would be, whether
  // it holds a surrogate pair or a lone, reversed or trailing surrogate.
  ExpectNormalizedAsWithCR('a' + #$D83D#$DE00 + 'b');
  ExpectNormalizedAsWithCR('a' + #$D800 + 'b');
  ExpectNormalizedAsWithCR('a' + #$DE00 + 'b');
  ExpectNormalizedAsWithCR('a' + #$DE00#$D83D + 'b');
  ExpectNormalizedAsWithCR('a' + #$D83D);
end;

var
  NormalizationSteps: Integer;

procedure CountNormalizationStep;
begin
  Inc(NormalizationSteps);
end;

procedure TTextSemanticsTests.TestSteppedNewlineNormalization;
const
  // the pieces the stepped rewrite takes (Goccia.TextSemantics' NormalizeNewlinesToLF)
  PIECE = TEXT_PASS_STEP * 4;

  procedure ExpectSameAtPieceEnd(const ATail: string);
  var
    Text: string;
  begin
    Text := StringOfChar('a', PIECE - 1) + ATail + 'b';
    Expect<string>(NormalizeNewlinesToLF(Text, @CountNormalizationStep)).ToBe(
      NormalizeNewlinesToLF(Text));
  end;

var
  Run: string;
begin
  // a CR, a CRLF, a run of CRs and a surrogate pair across the first piece's end
  ExpectSameAtPieceEnd(#13#10);
  ExpectSameAtPieceEnd(#13#13#10);
  ExpectSameAtPieceEnd(#13#13#13);
  ExpectSameAtPieceEnd(#$D83D#$DE00);
  ExpectSameAtPieceEnd(#$D83D#13#10);
  ExpectSameAtPieceEnd(#$D83D#$D83D#$DE00);
  // a run of CRs is cut into pieces as other text is: a step before each
  Run := StringOfChar(#13, PIECE * 3) + 'b';
  NormalizationSteps := 0;
  Expect<string>(NormalizeNewlinesToLF(Run, @CountNormalizationStep)).ToBe(
    StringOfChar(#10, PIECE * 3) + 'b');
  Expect<Boolean>(NormalizationSteps >= 3).ToBe(True);
end;

procedure TTextSemanticsTests.TestTooLongATextIsRefused;

  function Refused(const ALength: Int64): Boolean;
  begin
    Result := False;
    try
      CheckTextLength(ALength);
    except
      on E: ETextTooLong do
        Result := True;
    end;
  end;

begin
  Expect<Boolean>(Refused(MAX_TEXT_LENGTH)).ToBe(False);
  Expect<Boolean>(Refused(Int64(MAX_TEXT_LENGTH) + 1)).ToBe(True);
  // where the newline pass's position no longer fits in 32 bits (#3666)
  Expect<Boolean>(Refused(2147483641)).ToBe(True);
  Expect<Boolean>(Refused(Int64(High(LongInt)) + 1)).ToBe(True);
end;

procedure TTextSemanticsTests.TestSourceTextFallsBackAfterMutation;
var
  Lines: TStringList;
begin
  Lines := CreateECMAScriptSourceLines('test("one", () => {});' + #13#10 +
    'test("two", () => {});');
  try
    Expect<string>(StringListToSourceText(Lines)).ToBe(
      'test("one", () => {});' + #13#10 + 'test("two", () => {});');
    Lines.Add('runTests();');
    Expect<string>(StringListToSourceText(Lines)).ToBe(
      'test("one", () => {});' + #10 + 'test("two", () => {});' + #10 +
      'runTests();');
  finally
    Lines.Free;
  end;
end;

{ #2893: a code frame's line is the text's, whatever the system code page made of the AnsiString item; under an ASCII
  code page the item has lost every other character }
procedure TTextSemanticsTests.TestSourceLineTextComesFromTheText;
const
  CAFE = 'caf'#$00E9;
  MIDDLE = #$4E2D' '#$D83D#$DE00;
var
  Lines, Copied: TStringList;
  Saved: TSystemCodePage;
begin
  Saved := DefaultSystemCodePage;
  DefaultSystemCodePage := CP_ASCII;
  try
    Lines := CreateECMAScriptSourceLines('a'#$2028 + CAFE + #13#10 + MIDDLE + #13'end'#10);
    try
      Expect<Integer>(Lines.Count).ToBe(5);
      Expect<Boolean>(string(Lines[1]) = CAFE).ToBe(False);
      Expect<string>(SourceLineText(Lines, 0)).ToBe('a');
      Expect<string>(SourceLineText(Lines, 1)).ToBe(CAFE);
      Expect<string>(SourceLineText(Lines, 2)).ToBe(MIDDLE);
      Expect<string>(SourceLineText(Lines, 3)).ToBe('end');
      Expect<string>(SourceLineText(Lines, 4)).ToBe('');
      { a copy keeps the text's lines }
      Copied := CopySourceLines(Lines);
      try
        Expect<string>(SourceLineText(Copied, 1)).ToBe(CAFE);
        Expect<string>(SourceLineText(Copied, 2)).ToBe(MIDDLE);
      finally
        Copied.Free;
      end;
      { a list changed since gives its items }
      Lines[0] := 'b';
      Expect<string>(SourceLineText(Lines, 0)).ToBe('b');
    finally
      Lines.Free;
    end;
    { CreateTextLines does not split at U+2028 }
    Lines := CreateTextLines('a'#$2028 + CAFE + #10 + MIDDLE);
    try
      Expect<Integer>(Lines.Count).ToBe(2);
      Expect<string>(SourceLineText(Lines, 0)).ToBe('a'#$2028 + CAFE);
      Expect<string>(SourceLineText(Lines, 1)).ToBe(MIDDLE);
    finally
      Lines.Free;
    end;
    { a split that takes steps (#2965) keeps the text's lines too, the ones past a piece's end included }
    NormalizationSteps := 0;
    Lines := CreateECMAScriptSourceLines(StringOfChar('a', TEXT_PASS_STEP) + #10 + CAFE + #13#10 +
      StringOfChar('b', TEXT_PASS_STEP * 2) + #$2028 + MIDDLE, @CountNormalizationStep);
    try
      Expect<Boolean>(NormalizationSteps >= 2).ToBe(True);
      Expect<Integer>(Lines.Count).ToBe(4);
      Expect<string>(SourceLineText(Lines, 0)).ToBe(StringOfChar('a', TEXT_PASS_STEP));
      Expect<string>(SourceLineText(Lines, 1)).ToBe(CAFE);
      Expect<string>(SourceLineText(Lines, 2)).ToBe(StringOfChar('b', TEXT_PASS_STEP * 2));
      Expect<string>(SourceLineText(Lines, 3)).ToBe(MIDDLE);
    finally
      Lines.Free;
    end;
  finally
    DefaultSystemCodePage := Saved;
  end;
end;

procedure TTextSemanticsTests.TestLFToNativeLineBreaks;
begin
  Expect<string>(LFToNativeLineBreaks('')).ToBe('');
  Expect<string>(LFToNativeLineBreaks('caf'#$00E9)).ToBe('caf'#$00E9);
  Expect<string>(LFToNativeLineBreaks('{'#10'  "'#$4E2D'"'#10'}'#10)).ToBe(
    '{' + sLineBreak + '  "'#$4E2D'"' + sLineBreak + '}' + sLineBreak);
end;

procedure TTextSemanticsTests.TestUTF8ConversionsRoundTripASCIIAndNonASCII;

  // A conversion of a constant is folded at compile time; one of a value
  // built at run time goes through the string manager.
  function Built(const AText: string): string;
  begin
    Result := Copy(AText + 'x', 1, Length(AText));
  end;

var
  Bytes: UTF8String;
  ASCIIBytes, Latin1: RawByteString;
  Text: string;
begin
  Text := Built('plain ASCII text');
  Bytes := UTF8String(Text);
  Expect<Integer>(StringCodePage(Bytes)).ToBe(CP_UTF8);
  Expect<Integer>(Length(Bytes)).ToBe(Length(Text));
  Expect<string>(string(Bytes)).ToBe(Text);

  // Only the last character is non-ASCII, so a scan that skipped the last
  // character would narrow it.
  Text := Built('plain text then na' + #$00EF);
  Bytes := UTF8String(Text);
  Expect<Integer>(StringCodePage(Bytes)).ToBe(CP_UTF8);
  Expect<Integer>(Length(Bytes)).ToBe(Length(Text) + 1);
  Expect<Integer>(Ord(Bytes[Length(Bytes) - 1])).ToBe($C3);
  Expect<Integer>(Ord(Bytes[Length(Bytes)])).ToBe($AF);
  Expect<string>(string(Bytes)).ToBe(Text);

  Text := Built('face ' + #$D83D#$DE00);
  Bytes := UTF8String(Text);
  Expect<Integer>(Length(Bytes)).ToBe(Length('face ') + 4);
  Expect<string>(string(Bytes)).ToBe(Text);

  Text := Built('a' + #0 + 'b');
  Bytes := UTF8String(Text);
  Expect<Integer>(Length(Bytes)).ToBe(3);
  Expect<Integer>(Ord(Bytes[2])).ToBe(0);
  Expect<string>(string(Bytes)).ToBe(Text);

  Bytes := UTF8String(Built(''));
  Expect<Integer>(Length(Bytes)).ToBe(0);

  // Converting to the ASCII code page goes from UTF-8 through UTF-16.
  Text := Built('ascii');
  ASCIIBytes := UTF8String(Text);
  SetCodePage(ASCIIBytes, CP_ASCII, True);
  Expect<Integer>(StringCodePage(ASCIIBytes)).ToBe(CP_ASCII);
  Expect<string>(string(ASCIIBytes)).ToBe(Text);

{$IFDEF UNIX}
  // ASCII text in a code page that is not ASCII-compatible still goes through
  // iconv: 'A' is $C1 in EBCDIC.
  ASCIIBytes := UTF8String(Built('A'));
  SetCodePage(ASCIIBytes, 37, True);
  Expect<Integer>(Length(ASCIIBytes)).ToBe(1);
  Expect<Integer>(Ord(ASCIIBytes[1])).ToBe($C1);
{$ENDIF}

  // ISO-8859-1 has a table of its own in Goccia.ProcessEncoding's string manager; on
  // Windows the system converts it.
  SetLength(Latin1, 4);
  Latin1[1] := 'c';
  Latin1[2] := 'a';
  Latin1[3] := 'f';
  Latin1[4] := AnsiChar($E9);
  SetCodePage(Latin1, 28591, False);
  Expect<string>(string(Latin1)).ToBe('caf' + #$00E9);
end;

begin
  TestRunnerProgram.AddSuite(TTextSemanticsTests.Create('TextSemantics'));
  TestRunnerProgram.Run;

  ExitCode := TestResultToExitCode;
end.
