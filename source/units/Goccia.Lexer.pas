unit Goccia.Lexer;

{$I Goccia.inc}

interface

uses
  Classes,
  Generics.Collections,
  SysUtils,

  Goccia.Coverage.Hints,
  Goccia.SourceSpan,
  Goccia.StringBuffer,
  Goccia.Token;

type
  { Comment trivia, recorded only when a caller opts in with CollectComments.
    The parser discards comments, so a tool that needs them — a lint rule
    deciding where a blank line belongs, a doc extractor — would otherwise
    have to re-scan the source and re-derive regex-versus-division for
    itself. Recording here keeps that classification in the one place that
    already makes it. A hashbang is a comment too (ES2026 §12.5), recorded
    under its own kind because it is legal only at the very start of the
    source. An HTML-like comment (B.1.1) is a line comment with a longer mark:
    gckHTMLOpen starts with `<!--`, gckHTMLClose with `-->`. }
  TGocciaCommentKind = (gckLine, gckBlock, gckHashbang, gckHTMLOpen,
    gckHTMLClose);

  TGocciaCommentSpan = record
    Kind: TGocciaCommentKind;
    StartOffset: Integer;  // 0-based, inclusive
    EndOffset: Integer;    // 0-based, exclusive
  end;

  TGocciaCommentSpanArray = array of TGocciaCommentSpan;

  TGocciaLexicalGoal = (
    glgInputElementDiv,
    glgInputElementRegExp,
    glgInputElementRegExpOrTemplateTail,
    glgInputElementTemplateTail,
    glgInputElementHashbangOrRegExp
  );

  TGocciaLexerCheckpoint = record
    Current: Integer;
    Line: Integer;
    Column: Integer;
    Start: Integer;
    StartColumn: Integer;
    TokenCount: Integer;
    // How many split '>' tokens (SplitGreater) the lexer held
    SplitCount: Integer;
    HashbangSkipped: Boolean;
    EOFEmitted: Boolean;
  end;

  // A '>' that SplitGreater split off: the index of that token and the offset
  // (0-based) where the token it replaced began.
  TGocciaLexerSplit = record
    TokenIndex: Integer;
    StartOffset: Integer;
  end;

  TGocciaKeptToken = record
    TokenType: TGocciaTokenType;
    StartOffset, EndOffset: Integer;
  end;

  // What KeepTokens keeps: the tokens it found, from the first on that was
  // dropped since. First is the index of that one, or the number of tokens when
  // none was. Tokens holds Count of them, the last one first.
  TGocciaKeptTokens = record
    First, Count: Integer;
    Tokens: array of TGocciaKeptToken;
  end;

  TGocciaLexer = class
  private
    FSource: string;
    // The last byte to scan (1-based): Length(FSource), or the end of SetRange's range
    FLimit: Integer;
    FSourceCoordinatesRef: IGocciaSourceCoordinates; // keeps FSourceCoordinates alive
    FSourceCoordinates: TGocciaSourceCoordinates;
    FTokens: TGocciaTokenList;
    FCurrent: Integer;
    FLine: Integer;
    FColumn: Integer;
    FStart: Integer;
    FStartColumn: Integer;
    FFileName: string;
    FSourceLines: TStringList;
    FOmitErrorSource: Boolean;
    FHashbangSkipped: Boolean;
    FEOFEmitted: Boolean;
    FScanTimeNanoseconds: Int64;
    FMeasureScanTime: Boolean;
    FCollectComments: Boolean;
    FHTMLComments: Boolean;
    FHTMLCommentRead: Boolean;
    FHTMLCommentOffset: Integer;
    FStandardIdentifiers: Boolean;
    FComments: TGocciaCommentSpanArray;
    FCommentCount: Integer;
    // Lexemes are shared: one string per distinct identifier or keyword
    // spelling, and the last string seen per token type for fixed-text tokens.
    FIdentTexts: array of string;
    FIdentTypes: array of TGocciaTokenType;
    FIdentHashes: array of Cardinal;
    FIdentCount: Integer;
    FTypeTexts: array[TGocciaTokenType] of string;
    // The '>' tokens SplitGreater split off and that are still in FTokens, in
    // token order.
    FSplits: array of TGocciaLexerSplit;
    FSplitCount: Integer;
    // One for each KeepTokens that did not end, and an index that no First of
    // them is above.
    FKept: array of TGocciaKeptTokens;
    FKeptCount: Integer;
    FKeptBelow: Integer;
    procedure DropTokens(const AKeepTokens: Integer);
    procedure KeepDroppedTokens(const AKeepTokens: Integer);
    procedure InternIdentifier(const AStart, ALength: Integer;
      out AText: string; out ATokenType: TGocciaTokenType);
    // The hot paths below hold no managed local or temporary: in FPC one
    // gives the whole routine an implicit exception frame (setjmp) per call.
    function NameTokenType(const ATokenType: TGocciaTokenType): TGocciaTokenType;
    procedure AddInternedIdentifier(const AStart, ALength: Integer);
    procedure AddNewIdentifier(const AStart, ALength: Integer);
    procedure RefreshTypeText(const ATokenType: TGocciaTokenType);
    procedure RaiseUnexpectedCharacter;
    procedure AppendStringEscape(var ASB: TStringBuffer; const AKind: Char;
      const AOctalValue: Integer);
    procedure ScanIdentifierSlow;
    function StartsPrivateName: Boolean;
    procedure GrowIdentTable;
    function GetSourceLines: TStringList;
    function ScanNextTokenUntimed(const ALexicalGoal: TGocciaLexicalGoal): TGocciaToken;
    procedure RecordComment(const AKind: TGocciaCommentKind;
      const AStartOffset, AEndOffset: Integer);
    function TokenHolds(const AOffset: Integer): Boolean;

    function IsAtEnd: Boolean; {$IFDEF FPC}inline;{$ENDIF}
    function Advance: Char; {$IFDEF FPC}inline;{$ENDIF}
    function Peek: Char; {$IFDEF FPC}inline;{$ENDIF}
    function PeekNext: Char; {$IFDEF FPC}inline;{$ENDIF}
    function Match(const AExpected: Char): Boolean; {$IFDEF FPC}inline;{$ENDIF}
    function IsSourceIdentifierStartCodePoint(ACodePoint: Cardinal): Boolean;
    function IsSourceIdentifierPartCodePoint(ACodePoint: Cardinal): Boolean;
    function IsValidEscapedIdentifierText(const AText: string;
      const AAtStart: Boolean): Boolean;
    function TryReadIdentifierCodePoint(out ACodePoint: Cardinal;
      out AByteLength: Integer): Boolean;
    procedure AddToken(const ATokenType: TGocciaTokenType); overload;
    procedure AddToken(const ATokenType: TGocciaTokenType; const ALiteral: string;
      const AContainsEscape: Boolean = False); overload;
    procedure AddTemplateToken(const ATokenType: TGocciaTokenType;
      const ACooked, ARaw: string; const ACookedValid: Boolean);
    procedure ScanToken(const ALexicalGoal: TGocciaLexicalGoal);
    procedure ScanString;
    procedure ScanTemplateStart;
    procedure ScanTemplateContinuation;
    procedure ScanTemplateSpan(const AContinuationTokenType,
      AEndTokenType: TGocciaTokenType);
    procedure ScanRegexLiteral;
    procedure ScanNumber;
    procedure ScanIdentifier;
    function ScanUnicodeEscape: string;
    function ScanHexEscape: string;
    procedure ProcessEscapeSequence(var ASB: TStringBuffer);
    // TC39 Template Literal Revision — template-aware variants that return
    // False on malformed escapes instead of raising, allowing tagged templates
    // to set cooked=undefined while preserving the raw source text.
    function ScanUnicodeEscapeForTemplate(var ASB: TStringBuffer): Boolean;
    function ScanHexEscapeForTemplate(var ASB: TStringBuffer): Boolean;
    procedure ProcessTemplateEscapeSequence(var ASB: TStringBuffer; var ASegmentValid: Boolean);
    procedure SkipWhitespace;
    procedure SkipHashbang;
    procedure SkipComment;
    procedure SkipBlockComment;
    procedure SkipHTMLComment(const AKind: TGocciaCommentKind);
    procedure SkipUntilLineTerminator;
    function ConsumeWhitespaceCodePoint: Boolean; {$IFDEF FPC}inline;{$ENDIF}
    function IsLineTerminator: Boolean; {$IFDEF FPC}inline;{$ENDIF}
    function IsUnicodeLineTerminator: Boolean; {$IFDEF FPC}inline;{$ENDIF}
    function ConsumeLineTerminator: Boolean; {$IFDEF FPC}inline;{$ENDIF}
    function ConsumeLineTerminatorBytes(out ABytes: string): Boolean;
    function AppendLineTerminator(var ASB, ARawSB: TStringBuffer): Boolean;
    function AppendTemplateLineContinuation(var ARawSB: TStringBuffer): Boolean;
    procedure ConsumeUnicodeLineTerminator; {$IFDEF FPC}inline;{$ENDIF}
  public
    constructor Create(const ASource, AFileName: string); overload;
    // A lexer over ASource whose line index is ACoordinates (built for the
    // same source), so that lexing a range of a large source again does not
    // index all of it again
    constructor Create(const ASource, AFileName: string;
      const ACoordinates: TGocciaSourceCoordinates); overload;
    // Scans only the bytes AStartOffset ..< AEndOffset (0-based) of the
    // source, from the start of that range: a host compiling one function of
    // a larger source on demand
    procedure SetRange(const AStartOffset, AEndOffset: Integer);
    // Drops every token and comment and scans AStartOffset ..< AEndOffset
    // next, as a new lexer over the same source would, but keeping its
    // identifier table and token storage: a host compiling many functions of
    // one source on demand
    procedure Restart(const AStartOffset, AEndOffset: Integer);
    // Drops the tokens after the first AKeepTokens and continues scanning at
    // AOffset (0-based): a parser skipping a function body it compiles later
    procedure SkipTo(const AOffset, AKeepTokens: Integer);
    destructor Destroy; override;
    function CreateCheckpoint: TGocciaLexerCheckpoint;
    procedure RestoreCheckpoint(const ACheckpoint: TGocciaLexerCheckpoint);
    // Splits the first '>' off the '>=', '>>', '>>=', '>>>' or '>>>=' token at
    // ATokenIndex: that token becomes '>', the tokens after it are dropped and
    // the scan continues right behind the '>', so the rest is scanned again
    // ('=', '=>', '>=', ...). In type syntax a '>' closes a type argument list
    // whatever follows it, as in `const xs: Array<number>=[]`. False, and
    // nothing changes, when the token is not one of the five.
    function SplitGreater(const ATokenIndex: Integer): Boolean;
    // Puts back what SplitGreater split at or after ATokenIndex, by scanning
    // from the first such token again: a parser that moves back to
    // ATokenIndex may read the same source as an expression, where '>=' is
    // one operator.
    procedure UnsplitFrom(const ATokenIndex: Integer);
    // From here to EndKeepTokens the lexer notes each token it has now before
    // it drops it. A scan that goes back over its tokens can then put back those
    // that a split '>' took away, and pays for no others. Pairs nest; KeptTokens
    // is what the innermost has so far.
    procedure KeepTokens;
    function KeptTokens: TGocciaKeptTokens;
    function EndKeepTokens: TGocciaKeptTokens;
    // True when a token at or after ACount is goal-sensitive ('/' or a
    // template-tail '}'), i.e. when a speculative scan's look-ahead tokens
    // cannot be reused and must be re-lexed under the parser's real goal
    // (issue #808).
    function HasGoalSensitiveTokenSince(const ACount: Integer): Boolean;
    // The first token at or after index AIndex that SplitGreater split off, or
    // MaxInt.
    function SplitFrom(const AIndex: Integer): Integer;
    // Whether the token that the last scan started, one a lexer error ended
    // included, starts with a character whose token depends on the lexical
    // goal: '/' or '}'.
    function ScansGoalSensitiveToken: Boolean;
    // The same for a '/' alone.
    function ScansSlash: Boolean;
    function ScanNextToken(const ALexicalGoal: TGocciaLexicalGoal): TGocciaToken;
    { Off by default. A speculative parse can re-lex the same span, so the
      recorded set is de-duplicated and ordered by start offset on the way
      out rather than on the way in. It can also read a `/` under the other
      goal and then take a part of a regular expression, a string or a
      template for a comment: those are left out, which takes the tokens of
      the finished parse. }
    function TakeComments: TGocciaCommentSpanArray;
    // The comments among them that leave code out of the coverage.
    function TakeCoverageHints: TGocciaCoverageHints;
    property CollectComments: Boolean read FCollectComments
      write FCollectComments;
    // ES2026 B.1.1 HTML-like comments (Script code of a web-compatible host):
    // <!-- starts a single-line comment anywhere, --> at the start of a line
    // or of the input. Off by default: module code never has them, and Script
    // code has them only under compat-annex-b (ADR 0222).
    property HTMLComments: Boolean read FHTMLComments write FHTMLComments;
    // An HTML-like comment was skipped: a detected entry that settles on
    // Module is parsed again without them (ADR 0222).
    property HTMLCommentRead: Boolean read FHTMLCommentRead;
    // The 0-based offset of the first HTML-like comment read, when one was.
    property HTMLCommentOffset: Integer read FHTMLCommentOffset;
    // ES2026 12.7: a source identifier's non-ASCII characters are ID_Start /
    // ID_Continue only. Off by default: GocciaScript keeps its extension that
    // accepts any non-ASCII character (emoji identifiers).
    property StandardIdentifiers: Boolean read FStandardIdentifiers
      write FStandardIdentifiers;
    // Whether AText, written in source, would read as one IdentifierName
    // (ES2026 §12.7) under this lexer's rules, the extension above included:
    // a string spelling a name an identifier reference can have.
    function IsIdentifierNameText(const AText: string): Boolean;
    property ScanTimeNanoseconds: Int64 read FScanTimeNanoseconds;
    // Two clock reads per token: off unless a profile asks for the lexing time.
    property MeasureScanTime: Boolean read FMeasureScanTime write FMeasureScanTime;
    property Tokens: TGocciaTokenList read FTokens;
    property SourceCoordinates: TGocciaSourceCoordinates read FSourceCoordinates;
    property Source: string read FSource;
    // The 0-based offset of the end of what is scanned, where the EOF token
    // starts.
    property EndOffset: Integer read FLimit;
    property SourceLines: TStringList read GetSourceLines;
    // Off by default. On, SourceLines is nil and an error holds no source, for
    // a caller that catches the errors of many scans: an error copies every
    // line.
    property OmitErrorSource: Boolean read FOmitErrorSource
      write FOmitErrorSource;
  end;

{ Whether AComment, a comment of ASource, is a hint of Istanbul's. }
function ReadCoverageHint(const ASource: string;
  const AComment: TGocciaCommentSpan;
  out AKind: TGocciaCoverageHintKind): Boolean; overload;

implementation

uses
  Goccia.Error,
  Goccia.Error.Suggestions,
  Goccia.Identifier,
  Goccia.Keywords.Contextual,
  Goccia.Keywords.Reserved,
  Goccia.NativeLimits,
  Goccia.NumericText,
  Goccia.StringHash,
  Goccia.TextEncoding,
  Goccia.TextSemantics,
  Goccia.TimingUtils;

// SysUtils.CharInSet for WideChar is not inline, which makes every character
// test in the scanning loops a call. Same test, inlined.
function CharInSet(const AChar: WideChar; const ASet: TSysCharSet): Boolean; inline;
begin
  Result := (Ord(AChar) <= $FF) and (AnsiChar(Byte(AChar)) in ASet);
end;

const
  // ES2026 §12.3 Line Terminators.
  LINE_SEPARATOR = Char($2028);
  PARAGRAPH_SEPARATOR = Char($2029);
  LINE_FEED_CODE_POINT = $000A;
  CARRIAGE_RETURN_CODE_POINT = $000D;
  LINE_SEPARATOR_CODE_POINT = $2028;
  PARAGRAPH_SEPARATOR_CODE_POINT = $2029;
  MAX_UNICODE_CODE_POINT = $10FFFF;

  // The list of split '>' tokens (SplitGreater): most files split none, so it
  // starts small and doubles.
  SPLIT_INITIAL_CAPACITY = 4;
  KEPT_INITIAL_CAPACITY = 8;
  HINT_INITIAL_CAPACITY = 4;
  KEPT_CAPACITY_GROWTH = 2;
  SPLIT_CAPACITY_GROWTH = 2;

type
  TKeywordTokenEntry = record
    Keyword: string;
    TokenType: TGocciaTokenType;
  end;

  TKeywordTokenLengthRange = record
    KeywordLength: Integer;
    First: Integer;
    Last: Integer;
  end;

const
  KEYWORD_TOKEN_INDEX_AS         = 0;
  KEYWORD_TOKEN_INDEX_IN         = 3;
  KEYWORD_TOKEN_INDEX_FOR        = 4;
  KEYWORD_TOKEN_INDEX_VAR        = 8;
  KEYWORD_TOKEN_INDEX_CASE       = 9;
  KEYWORD_TOKEN_INDEX_WITH       = 17;
  KEYWORD_TOKEN_INDEX_BREAK      = 18;
  KEYWORD_TOKEN_INDEX_WHILE      = 25;
  KEYWORD_TOKEN_INDEX_DELETE     = 26;
  KEYWORD_TOKEN_INDEX_TYPEOF     = 32;
  KEYWORD_TOKEN_INDEX_DEFAULT    = 33;
  KEYWORD_TOKEN_INDEX_FINALLY    = 35;
  KEYWORD_TOKEN_INDEX_CONTINUE   = 36;
  KEYWORD_TOKEN_INDEX_FUNCTION   = 37;
  KEYWORD_TOKEN_INDEX_INSTANCEOF = 38;

  KEYWORD_TOKEN_COUNT = KEYWORD_TOKEN_INDEX_INSTANCEOF + 1;
  KEYWORD_TOKEN_RANGE_COUNT = 8;

  // Grouped by keyword length so KeywordTokenRanges can point to a
  // small contiguous slice for each candidate identifier length.
  KeywordTokens: array[0..KEYWORD_TOKEN_COUNT - 1] of TKeywordTokenEntry = (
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

  KeywordTokenRanges: array[0..KEYWORD_TOKEN_RANGE_COUNT - 1] of TKeywordTokenLengthRange = (
    (KeywordLength: Length(KEYWORD_AS); First: KEYWORD_TOKEN_INDEX_AS; Last: KEYWORD_TOKEN_INDEX_IN),
    (KeywordLength: Length(KEYWORD_FOR); First: KEYWORD_TOKEN_INDEX_FOR; Last: KEYWORD_TOKEN_INDEX_VAR),
    (KeywordLength: Length(KEYWORD_CASE); First: KEYWORD_TOKEN_INDEX_CASE; Last: KEYWORD_TOKEN_INDEX_WITH),
    (KeywordLength: Length(KEYWORD_BREAK); First: KEYWORD_TOKEN_INDEX_BREAK; Last: KEYWORD_TOKEN_INDEX_WHILE),
    (KeywordLength: Length(KEYWORD_DELETE); First: KEYWORD_TOKEN_INDEX_DELETE; Last: KEYWORD_TOKEN_INDEX_TYPEOF),
    (KeywordLength: Length(KEYWORD_DEFAULT); First: KEYWORD_TOKEN_INDEX_DEFAULT; Last: KEYWORD_TOKEN_INDEX_FINALLY),
    (KeywordLength: Length(KEYWORD_CONTINUE); First: KEYWORD_TOKEN_INDEX_CONTINUE; Last: KEYWORD_TOKEN_INDEX_FUNCTION),
    (KeywordLength: Length(KEYWORD_INSTANCEOF); First: KEYWORD_TOKEN_INDEX_INSTANCEOF;
      Last: KEYWORD_TOKEN_INDEX_INSTANCEOF)
  );

function IsValidHexString(const AValue: string): Boolean;
var
  I: Integer;
begin
  if Length(AValue) = 0 then
    Exit(False);
  for I := 1 to Length(AValue) do
    if not CharInSet(AValue[I], ['0'..'9', 'a'..'f', 'A'..'F']) then
      Exit(False);
  Result := True;
end;

function TryParseUnicodeCodePointHex(const AValue: string;
  out ACodePoint: Cardinal): Boolean;
var
  CodePointValue: UInt64;
  SignificantHex: string;
  StartIndex: Integer;
begin
  ACodePoint := 0;
  StartIndex := 1;
  while (StartIndex <= Length(AValue)) and (AValue[StartIndex] = '0') do
    Inc(StartIndex);

  if StartIndex > Length(AValue) then
    Exit(True);

  SignificantHex := Copy(AValue, StartIndex, Length(AValue) - StartIndex + 1);
  if Length(SignificantHex) > 6 then
    Exit(False);

  Result := TryTextToUInt64('$' + SignificantHex, CodePointValue) and
    (CodePointValue <= MAX_UNICODE_CODE_POINT);
  if Result then
    ACodePoint := Cardinal(CodePointValue);
end;

function TryKeywordToken(const AText: string; out ATokenType: TGocciaTokenType): Boolean; {$IFDEF FPC}inline;{$ENDIF}
var
  Len: Integer;
  Range: TKeywordTokenLengthRange;
  RangeIndex: Integer;
  TokenIndex: Integer;
begin
  Len := Length(AText);

  for RangeIndex := Low(KeywordTokenRanges) to High(KeywordTokenRanges) do
    if Len = KeywordTokenRanges[RangeIndex].KeywordLength then
    begin
      Range := KeywordTokenRanges[RangeIndex];
      for TokenIndex := Range.First to Range.Last do
        if AText = KeywordTokens[TokenIndex].Keyword then
        begin
          ATokenType := KeywordTokens[TokenIndex].TokenType;
          Exit(True);
        end;
      Exit(False);
    end;

  Result := False;
end;

constructor TGocciaLexer.Create(const ASource, AFileName: string);
begin
  Create(ASource, AFileName, TGocciaSourceCoordinates.Create(ASource));
end;

constructor TGocciaLexer.Create(const ASource, AFileName: string;
  const ACoordinates: TGocciaSourceCoordinates);
begin
  FSource := ASource;
  FLimit := Length(FSource);
  FSourceCoordinates := ACoordinates;
  FSourceCoordinatesRef := FSourceCoordinates;
  FFileName := AFileName;
  FTokens := TGocciaTokenList.Create(FSourceCoordinates);
  FSourceLines := nil;
  FCurrent := 1;
  FLine := 1;
  FColumn := 1;
  FHashbangSkipped := False;
  FEOFEmitted := False;
  FScanTimeNanoseconds := 0;
end;

procedure TGocciaLexer.SetRange(const AStartOffset, AEndOffset: Integer);
begin
  FCurrent := AStartOffset + 1;
  FLimit := AEndOffset;
  if FLimit > Length(FSource) then
    FLimit := Length(FSource);
  // a hashbang is only at the source's start
  FHashbangSkipped := True;
  FSourceCoordinates.PositionAtOffset(AStartOffset, FLine, FColumn);
end;

procedure TGocciaLexer.Restart(const AStartOffset, AEndOffset: Integer);
begin
  FTokens.Reset;
  FCommentCount := 0;
  FSplitCount := 0;
  FEOFEmitted := False;
  FHTMLCommentRead := False;
  SetRange(AStartOffset, AEndOffset);
end;

procedure TGocciaLexer.DropTokens(const AKeepTokens: Integer);
begin
  if (FKeptCount > 0) and (AKeepTokens < FKeptBelow) then
    KeepDroppedTokens(AKeepTokens);
  FTokens.Truncate(AKeepTokens);
end;

procedure TGocciaLexer.KeepDroppedTokens(const AKeepTokens: Integer);
var
  I: Integer;
  Token: TGocciaToken;
begin
  FKeptBelow := 0;
  for I := 0 to FKeptCount - 1 do
  begin
    while FKept[I].First > AKeepTokens do
    begin
      Dec(FKept[I].First);
      if FKept[I].Count = Length(FKept[I].Tokens) then
        SetLength(FKept[I].Tokens,
          FKept[I].Count * KEPT_CAPACITY_GROWTH + KEPT_INITIAL_CAPACITY);
      Token := FTokens[FKept[I].First];
      FKept[I].Tokens[FKept[I].Count].TokenType := Token.TokenType;
      FKept[I].Tokens[FKept[I].Count].StartOffset := Token.StartOffset;
      FKept[I].Tokens[FKept[I].Count].EndOffset := Token.EndOffset;
      Inc(FKept[I].Count);
    end;
    if FKept[I].First > FKeptBelow then
      FKeptBelow := FKept[I].First;
  end;
end;

procedure TGocciaLexer.KeepTokens;
begin
  if FKeptCount = Length(FKept) then
    SetLength(FKept, FKeptCount * KEPT_CAPACITY_GROWTH + KEPT_INITIAL_CAPACITY);
  FKept[FKeptCount].First := FTokens.Count;
  FKept[FKeptCount].Count := 0;
  FKept[FKeptCount].Tokens := nil;
  if (FKeptCount = 0) or (FTokens.Count > FKeptBelow) then
    FKeptBelow := FTokens.Count;
  Inc(FKeptCount);
end;

function TGocciaLexer.KeptTokens: TGocciaKeptTokens;
begin
  Result := FKept[FKeptCount - 1];
end;

function TGocciaLexer.EndKeepTokens: TGocciaKeptTokens;
begin
  Dec(FKeptCount);
  Result := FKept[FKeptCount];
  FKept[FKeptCount].Tokens := nil;
end;

procedure TGocciaLexer.SkipTo(const AOffset, AKeepTokens: Integer);
begin
  DropTokens(AKeepTokens);
  while (FSplitCount > 0) and
        (FSplits[FSplitCount - 1].TokenIndex >= AKeepTokens) do
    Dec(FSplitCount);
  FCurrent := AOffset + 1;
  FEOFEmitted := False;
  FSourceCoordinates.PositionAtOffset(AOffset, FLine, FColumn);
end;

destructor TGocciaLexer.Destroy;
begin
  FTokens.Free;
  FSourceLines.Free;
  inherited;
end;

function TGocciaLexer.CreateCheckpoint: TGocciaLexerCheckpoint;
begin
  Result.Current := FCurrent;
  Result.Line := FLine;
  Result.Column := FColumn;
  Result.Start := FStart;
  Result.StartColumn := FStartColumn;
  Result.TokenCount := FTokens.Count;
  Result.SplitCount := FSplitCount;
  Result.HashbangSkipped := FHashbangSkipped;
  Result.EOFEmitted := FEOFEmitted;
end;

procedure TGocciaLexer.RestoreCheckpoint(
  const ACheckpoint: TGocciaLexerCheckpoint);
begin
  // A '>' split off since the checkpoint changed the tokens from it on, and
  // the checkpoint's position belongs to the tokens it counted. When it
  // counted the token that was split, or UnsplitFrom has already dropped
  // tokens it counted, the scan resumes behind the tokens that are left, which
  // are the ones the checkpoint saw.
  if FSplitCount > ACheckpoint.SplitCount then
    UnsplitFrom(FSplits[ACheckpoint.SplitCount].TokenIndex);
  if FTokens.Count < ACheckpoint.TokenCount then
    Exit;

  FCurrent := ACheckpoint.Current;
  FLine := ACheckpoint.Line;
  FColumn := ACheckpoint.Column;
  FStart := ACheckpoint.Start;
  FStartColumn := ACheckpoint.StartColumn;
  FHashbangSkipped := ACheckpoint.HashbangSkipped;
  FEOFEmitted := ACheckpoint.EOFEmitted;

  DropTokens(ACheckpoint.TokenCount);
end;

function TGocciaLexer.SplitGreater(const ATokenIndex: Integer): Boolean;
var
  StartOffset: Integer;
begin
  Result := False;
  if (ATokenIndex < 0) or (ATokenIndex >= FTokens.Count) then
    Exit;
  if not (FTokens[ATokenIndex].TokenType in [gttGreaterEqual, gttRightShift,
    gttRightShiftAssign, gttUnsignedRightShift,
    gttUnsignedRightShiftAssign]) then
    Exit;

  StartOffset := FTokens[ATokenIndex].Span.StartOffset;
  SkipTo(StartOffset, ATokenIndex);
  FStart := FCurrent;
  FStartColumn := FColumn;
  Advance;
  AddToken(gttGreater);

  if FSplitCount = Length(FSplits) then
    if FSplitCount = 0 then
      SetLength(FSplits, SPLIT_INITIAL_CAPACITY)
    else
      SetLength(FSplits, FSplitCount * SPLIT_CAPACITY_GROWTH);
  FSplits[FSplitCount].TokenIndex := ATokenIndex;
  FSplits[FSplitCount].StartOffset := StartOffset;
  Inc(FSplitCount);
  Result := True;
end;

procedure TGocciaLexer.UnsplitFrom(const ATokenIndex: Integer);
var
  First: Integer;
begin
  First := FSplitCount;
  while (First > 0) and (FSplits[First - 1].TokenIndex >= ATokenIndex) do
    Dec(First);
  if First = FSplitCount then
    Exit;
  // SkipTo drops the records from First on with their tokens
  if FSplits[First].TokenIndex < FTokens.Count then
    SkipTo(FSplits[First].StartOffset, FSplits[First].TokenIndex)
  else
    FSplitCount := First;
end;

// Whether any token at or after index ACount is goal-sensitive — would be
// classified differently under another lexical goal — so the speculative
// parenthesized-group scans (TGocciaParser) must drop their look-ahead tokens
// and let the real parse re-lex them, rather than reuse them (issue #808).
//
// Only two lexer branches depend on the goal:
//   * '/' — a regex literal (gttRegex) vs a division operator (gttSlash /
//     gttSlashAssign); always goal-sensitive.
//   * a '}' that closes a `${...}` template substitution — gttTemplateMiddle /
//     gttTemplateTail under the template-tail goal vs an ordinary gttRightBrace
//     otherwise. A probe scans a template's opener (gttTemplateHead) before
//     reaching its closer, so a '}' only matters once a substitution is open;
//     object, block, and destructuring braces with no template in scope stay
//     reusable.
function TGocciaLexer.HasGoalSensitiveTokenSince(
  const ACount: Integer): Boolean;
begin
  Result := (FTokens.SlashRun(ACount - 1, FTokens.Count).Count > 0) or
    FTokens.ClosesSubstitutionFrom(ACount);
end;

function TGocciaLexer.SplitFrom(const AIndex: Integer): Integer;
var
  Low, High, Middle: Integer;
begin
  Low := 0;
  High := FSplitCount;
  while Low < High do
  begin
    Middle := (Low + High) div 2;
    if FSplits[Middle].TokenIndex < AIndex then
      Low := Middle + 1
    else
      High := Middle;
  end;
  if Low < FSplitCount then
    Result := FSplits[Low].TokenIndex
  else
    Result := MaxInt;
end;

function TGocciaLexer.ScansGoalSensitiveToken: Boolean;
begin
  Result := (FStart >= 1) and (FStart <= Length(FSource)) and
    CharInSet(FSource[FStart], ['/', '}']);
end;

function TGocciaLexer.ScansSlash: Boolean;
begin
  Result := (FStart >= 1) and (FStart <= Length(FSource)) and
    (FSource[FStart] = '/');
end;

function TGocciaLexer.GetSourceLines: TStringList;
begin
  if FOmitErrorSource then
    Exit(nil);
  if not Assigned(FSourceLines) then
    FSourceLines := CreateECMAScriptSourceLines(FSource, @CheckCompileLimitsNow);
  Result := FSourceLines;
end;

function TGocciaLexer.IsAtEnd: Boolean;
begin
  Result := FCurrent > FLimit;
end;

function TGocciaLexer.Advance: Char;
begin
  Result := FSource[FCurrent];
  Inc(FCurrent);
  Inc(FColumn);
end;

function TGocciaLexer.Peek: Char;
begin
  if IsAtEnd then
    Result := #0
  else
    Result := FSource[FCurrent];
end;

function TGocciaLexer.PeekNext: Char;
begin
  if FCurrent + 1 > FLimit then
    Result := #0
  else
    Result := FSource[FCurrent + 1];
end;

function TGocciaLexer.Match(const AExpected: Char): Boolean;
begin
  if IsAtEnd then
  begin
    Result := False;
    Exit;
  end;

  if FSource[FCurrent] <> AExpected then
  begin
    Result := False;
    Exit;
  end;

  Inc(FCurrent);
  Inc(FColumn);
  Result := True;
end;

procedure TGocciaLexer.RefreshTypeText(const ATokenType: TGocciaTokenType);
begin
  FTypeTexts[ATokenType] := Copy(FSource, FStart, FCurrent - FStart);
end;

procedure TGocciaLexer.AddToken(const ATokenType: TGocciaTokenType);
var
  Len: Integer;
begin
  Len := FCurrent - FStart;
  // A one-character token, most punctuation, is compared in place: a call
  // to CompareMem costs more than the comparison.
  if (Length(FTypeTexts[ATokenType]) <> Len) or
     ((Len = 1) and (PChar(Pointer(FTypeTexts[ATokenType]))^ <> FSource[FStart])) or
     ((Len > 1) and
      not CompareMem(Pointer(FTypeTexts[ATokenType]), @FSource[FStart], Len * SizeOf(Char))) then
    RefreshTypeText(ATokenType);
  FTokens.Add(ATokenType, FTypeTexts[ATokenType],
    FStart - 1, FCurrent - 1, False);
end;

// ES2026 §12.7 PrivateIdentifier :: # IdentifierName. The token type of the name
// just scanned, which ATokenType is by its spelling: right after '#' it is a
// name even when it is spelled like a keyword. The '#' is only scanned with a
// name right after it (StartsPrivateName).
function TGocciaLexer.NameTokenType(
  const ATokenType: TGocciaTokenType): TGocciaTokenType;
begin
  Result := ATokenType;
  if (Result <> gttIdentifier) and (FTokens.Count > 0) and
     (FTokens[FTokens.Count - 1].TokenType = gttHash) then
    Result := gttIdentifier;
end;

// Wrapping arithmetic (hash, SWAR): no overflow or range checks, which a
// development build turns on.
{$PUSH}{$OVERFLOWCHECKS OFF}{$RANGECHECKS OFF}
procedure TGocciaLexer.AddInternedIdentifier(const AStart, ALength: Integer);
var
  H: Cardinal;
  Mask, Slot: Integer;
  P: PChar;
begin
  P := @FSource[AStart];
  H := HashUTF16Units(PWideChar(P), ALength);
  if FIdentCount * 2 < Length(FIdentTexts) then
  begin
    Mask := High(FIdentTexts);
    Slot := Integer(H and Cardinal(Mask));
    while Pointer(FIdentTexts[Slot]) <> nil do
    begin
      if (FIdentHashes[Slot] = H) and (Length(FIdentTexts[Slot]) = ALength) and
         CompareMem(Pointer(FIdentTexts[Slot]), P, ALength * SizeOf(Char)) then
      begin
        FTokens.Add(NameTokenType(FIdentTypes[Slot]), FIdentTexts[Slot],
          FStart - 1, FCurrent - 1, False);
        Exit;
      end;
      Slot := (Slot + 1) and Mask;
    end;
  end;
  AddNewIdentifier(AStart, ALength);
end;
{$POP}

procedure TGocciaLexer.AddNewIdentifier(const AStart, ALength: Integer);
var
  Text: string;
  TokenType: TGocciaTokenType;
begin
  InternIdentifier(AStart, ALength, Text, TokenType);
  AddToken(NameTokenType(TokenType), Text, False);
end;

// Refuses the character the token starts with, named whole: the source is
// UTF-16, so a character outside the BMP is two code units (Goccia.TextSemantics
// DescribeCharacterAt).
procedure TGocciaLexer.RaiseUnexpectedCharacter;
begin
  raise TGocciaLexerError.Create(Format('Unexpected character: %s',
    [DescribeCharacterAt(FSource, FStart)]),
    FLine, FStartColumn, FFileName, GetSourceLines,
    SSuggestInvalidCharacter);
end;

procedure TGocciaLexer.GrowIdentTable;
var
  OldTexts: array of string;
  OldTypes: array of TGocciaTokenType;
  OldHashes: array of Cardinal;
  I, Mask, Slot, NewCap: Integer;
begin
  OldTexts := FIdentTexts;
  OldTypes := FIdentTypes;
  OldHashes := FIdentHashes;
  if Length(OldTexts) = 0 then NewCap := 1024 else NewCap := Length(OldTexts) * 2;
  FIdentTexts := nil;
  FIdentTypes := nil;
  FIdentHashes := nil;
  SetLength(FIdentTexts, NewCap);
  SetLength(FIdentTypes, NewCap);
  SetLength(FIdentHashes, NewCap);
  Mask := NewCap - 1;
  for I := 0 to High(OldTexts) do
    if Pointer(OldTexts[I]) <> nil then
    begin
      Slot := Integer(OldHashes[I] and Cardinal(Mask));
      while Pointer(FIdentTexts[Slot]) <> nil do Slot := (Slot + 1) and Mask;
      FIdentTexts[Slot] := OldTexts[I];
      FIdentTypes[Slot] := OldTypes[I];
      FIdentHashes[Slot] := OldHashes[I];
    end;
end;

// Wrapping arithmetic (hash, SWAR): no overflow or range checks, which a
// development build turns on.
{$PUSH}{$OVERFLOWCHECKS OFF}{$RANGECHECKS OFF}
procedure TGocciaLexer.InternIdentifier(const AStart, ALength: Integer;
  out AText: string; out ATokenType: TGocciaTokenType);
var
  H: Cardinal;
  Mask, Slot: Integer;
  P: PChar;
begin
  P := @FSource[AStart];
  // Seeded for the process (Goccia.StringHash), so that identifiers built
  // to share a probe run under a fixed hash spread over the table (#3661).
  H := HashUTF16Units(PWideChar(P), ALength);
  if FIdentCount * 2 >= Length(FIdentTexts) then GrowIdentTable;
  Mask := High(FIdentTexts);
  Slot := Integer(H and Cardinal(Mask));
  while Pointer(FIdentTexts[Slot]) <> nil do
  begin
    if (FIdentHashes[Slot] = H) and (Length(FIdentTexts[Slot]) = ALength) and
       CompareMem(@FIdentTexts[Slot][1], P, ALength * SizeOf(Char)) then
    begin
      AText := FIdentTexts[Slot];
      ATokenType := FIdentTypes[Slot];
      Exit;
    end;
    Slot := (Slot + 1) and Mask;
  end;
  AText := Copy(FSource, AStart, ALength);
  if not TryKeywordToken(AText, ATokenType) then ATokenType := gttIdentifier;
  FIdentTexts[Slot] := AText;
  FIdentTypes[Slot] := ATokenType;
  FIdentHashes[Slot] := H;
  Inc(FIdentCount);
end;
{$POP}

procedure TGocciaLexer.AddToken(const ATokenType: TGocciaTokenType; const ALiteral: string;
  const AContainsEscape: Boolean);
begin
  FTokens.Add(ATokenType, ALiteral,
    FStart - 1, FCurrent - 1, AContainsEscape);
end;

procedure TGocciaLexer.AddTemplateToken(const ATokenType: TGocciaTokenType;
  const ACooked, ARaw: string; const ACookedValid: Boolean);
begin
  FTokens.AddTemplate(ATokenType, ACooked, ARaw,
    ACookedValid, FStart - 1, FCurrent - 1);
end;

// ES2026 §12.3 LineTerminator :: <LF> | <CR> | <LS> | <PS>, as positions count them (#2949)
function TGocciaLexer.IsLineTerminator: Boolean;
begin
  Result := not IsAtEnd and IsSourceLineTerminator(FSource[FCurrent]);
end;

// ES2026 §12.3 LS (U+2028) and PS (U+2029).
function TGocciaLexer.IsUnicodeLineTerminator: Boolean;
begin
  Result := (FSource[FCurrent] = LINE_SEPARATOR) or
    (FSource[FCurrent] = PARAGRAPH_SEPARATOR);
end;

procedure TGocciaLexer.ConsumeUnicodeLineTerminator;
begin
  Inc(FCurrent);
  Inc(FLine);
  FColumn := 1;
end;

// ConsumeLineTerminatorBytes without the terminator's text: SkipWhitespace
// calls this for every whitespace character, and the discarded string cost an
// initialization, a finalization and an exception frame each time.
function TGocciaLexer.ConsumeLineTerminator: Boolean;
begin
  if IsAtEnd then
    Exit(False);

  case FSource[FCurrent] of
    #13:
      begin
        Inc(FCurrent);
        if (not IsAtEnd) and (FSource[FCurrent] = #10) then
          Inc(FCurrent);
        Inc(FLine);
        FColumn := 1;
        Result := True;
      end;
    #10:
      begin
        Inc(FCurrent);
        Inc(FLine);
        FColumn := 1;
        Result := True;
      end;
    LINE_SEPARATOR,
    PARAGRAPH_SEPARATOR:
      begin
        Result := IsUnicodeLineTerminator;
        if Result then
          ConsumeUnicodeLineTerminator;
      end;
  else
    Result := False;
  end;
end;

function TGocciaLexer.ConsumeLineTerminatorBytes(out ABytes: string): Boolean;
begin
  ABytes := '';
  if IsAtEnd then
    Exit(False);

  case FSource[FCurrent] of
    #13:
      begin
        Inc(FCurrent);
        if (not IsAtEnd) and (FSource[FCurrent] = #10) then
          Inc(FCurrent);
        Inc(FLine);
        FColumn := 1;
        ABytes := #10;
        Result := True;
      end;
    #10:
      begin
        Inc(FCurrent);
        Inc(FLine);
        FColumn := 1;
        ABytes := #10;
        Result := True;
      end;
    LINE_SEPARATOR,
    PARAGRAPH_SEPARATOR:
      begin
        Result := IsUnicodeLineTerminator;
        if Result then
        begin
          ABytes := FSource[FCurrent];
          ConsumeUnicodeLineTerminator;
        end;
      end;
  else
    Result := False;
  end;
end;

function TGocciaLexer.AppendLineTerminator(var ASB, ARawSB: TStringBuffer): Boolean;
var
  Bytes: string;
begin
  Result := ConsumeLineTerminatorBytes(Bytes);
  if not Result then
    Exit;
  ASB.Append(Bytes);
  ARawSB.Append(Bytes);
end;

function TGocciaLexer.AppendTemplateLineContinuation(
  var ARawSB: TStringBuffer): Boolean; {$IFDEF FPC}inline;{$ENDIF}
var
  Bytes: string;
begin
  Result := ConsumeLineTerminatorBytes(Bytes);
  if not Result then
    Exit;
  ARawSB.Append(Bytes);
end;

// ES2026 §12.2 WhiteSpace :: <TAB> | <VT> | <FF> | <ZWNBSP> | <USP>
function TGocciaLexer.ConsumeWhitespaceCodePoint: Boolean;
var
  ByteLength: Integer;
  CodePoint: Cardinal;
begin
  Result := False;
  if IsAtEnd then
    Exit;
  if not TryReadCodePointAt(FSource, FCurrent, CodePoint, ByteLength) then
    Exit;
  if not IsECMAScriptWhitespaceCodePoint(CodePoint) then
    Exit;

  // Line terminators must go through ConsumeLineTerminator so line/column
  // state stays correct.
  case CodePoint of
    LINE_FEED_CODE_POINT,
    CARRIAGE_RETURN_CODE_POINT,
    LINE_SEPARATOR_CODE_POINT,
    PARAGRAPH_SEPARATOR_CODE_POINT:
      Exit;
  end;

  Inc(FCurrent, ByteLength);
  Inc(FColumn, ByteLength);
  Result := True;
end;

procedure TGocciaLexer.SkipWhitespace;
var
  C: Char;
  LineStart: Boolean;
  StartLine: Integer;
  Steps: Integer;
begin
  // B.1.1: an HTMLCloseComment needs a line terminator before it on this
  // run (a MultiLineComment's own counts), or the start of the input
  LineStart := FCurrent <= 1;
  // A run of whitespace, like every loop below that reads a long token or
  // comment a character at a time, looks at the run's limits every
  // COMPILE_LIMIT_STEPS characters (Goccia.NativeLimits CheckCompileLimits).
  Steps := COMPILE_LIMIT_STEPS;
  while not IsAtEnd do
  begin
    Dec(Steps);
    if Steps <= 0 then
      CheckCompileLimits(Steps);
    // Spaces and tabs inline, and a printable ASCII character other than
    // '/' ends the run at once: it is neither a line terminator nor
    // whitespace (ES2026 §12.2, §12.3), so the general steps below would
    // only rule it out one call at a time.
    C := FSource[FCurrent];
    if (C = ' ') or (C = #9) then
    begin
      Inc(FCurrent);
      Inc(FColumn);
      Continue;
    end;
    if (Ord(C) > $20) and (Ord(C) < $80) and (C <> '/') and
       (not FHTMLComments or ((C <> '<') and (C <> '-'))) then
      Break;
    if ConsumeLineTerminator then
    begin
      LineStart := True;
      Continue;
    end;

    case Peek of
      ' ', #9, #11, #12:
        Advance;
      '/':
        if PeekNext = '/' then
          SkipComment
        else if PeekNext = '*' then
        begin
          StartLine := FLine;
          SkipBlockComment;
          if FLine <> StartLine then
            LineStart := True;
        end
        else
          Break;
      // B.1.1 HTML-like comments, compared a character at a time: a Copy
      // temporary would give every call an implicit exception frame
      '<':
        if (FCurrent + 3 <= FLimit) and (FSource[FCurrent + 1] = '!') and
           (FSource[FCurrent + 2] = '-') and (FSource[FCurrent + 3] = '-') then
          SkipHTMLComment(gckHTMLOpen)
        else
          Break;
      '-':
        if LineStart and (FCurrent + 2 <= FLimit) and
           (FSource[FCurrent + 1] = '-') and (FSource[FCurrent + 2] = '>') then
          SkipHTMLComment(gckHTMLClose)
        else
          Break;
    else
      if not ConsumeWhitespaceCodePoint then
        Break;
    end;
  end;
end;

procedure TGocciaLexer.SkipHTMLComment(const AKind: TGocciaCommentKind);
var
  StartOffset: Integer;
begin
  StartOffset := FCurrent - 1;
  if not FHTMLCommentRead then
    FHTMLCommentOffset := StartOffset;
  FHTMLCommentRead := True;
  SkipUntilLineTerminator;
  if FCollectComments then
    RecordComment(AKind, StartOffset, FCurrent - 1);
end;

procedure TGocciaLexer.SkipUntilLineTerminator;
var
  C: Char;
  Stop: Integer;
begin
  // A piece of COMPILE_LIMIT_STEPS characters at a time, with a look at the
  // run's limits before each piece after the first: the inner loop's bound
  // takes the place of the end-of-input test, so a character costs nothing
  // more (also SkipBlockComment, ScanIdentifier).
  Stop := 0;
  while not IsAtEnd do
  begin
    if Stop <> 0 then
      CheckCompileLimitsNow;
    Stop := FCurrent + COMPILE_LIMIT_STEPS;
    if Stop > FLimit then
      Stop := FLimit;
    while FCurrent <= Stop do
    begin
      C := FSource[FCurrent];
      if (C = #10) or (C = #13) or (C = LINE_SEPARATOR) or
         (C = PARAGRAPH_SEPARATOR) then
        Exit;
      Inc(FCurrent);
      Inc(FColumn);
    end;
  end;
end;

// ES2026 §12.5 HashbangComment :: #! SingleLineCommentCharsₒₚₜ
procedure TGocciaLexer.SkipHashbang;
begin
  if (FCurrent <> 1) or (Length(FSource) < 2) or (Copy(FSource, 1, 2) <> '#!') then
    Exit;

  SkipUntilLineTerminator;

  if FCollectComments then
    RecordComment(gckHashbang, 0, FCurrent - 1);
end;

// ES2026 §12.4 SingleLineComment :: // SingleLineCommentCharsₒₚₜ
procedure TGocciaLexer.RecordComment(const AKind: TGocciaCommentKind;
  const AStartOffset, AEndOffset: Integer);
begin
  if FCommentCount = Length(FComments) then
    if FCommentCount = 0 then
      SetLength(FComments, 32)
    else
      SetLength(FComments, FCommentCount * 2);
  FComments[FCommentCount].Kind := AKind;
  FComments[FCommentCount].StartOffset := AStartOffset;
  FComments[FCommentCount].EndOffset := AEndOffset;
  Inc(FCommentCount);
end;

{ Whether a token of the finished parse holds AOffset. }
function TGocciaLexer.TokenHolds(const AOffset: Integer): Boolean;
var
  First, Limit, Middle: Integer;
begin
  { the first token that ends after AOffset }
  First := 0;
  Limit := FTokens.Count;
  while First < Limit do
  begin
    Middle := (First + Limit) div 2;
    if FTokens[Middle].EndOffset <= AOffset then
      First := Middle + 1
    else
      Limit := Middle;
  end;
  Result := (First < FTokens.Count) and (FTokens[First].StartOffset <= AOffset);
end;

function TGocciaLexer.TakeComments: TGocciaCommentSpanArray;
var
  I, J, Count, CommentEnd: Integer;
  Pivot: TGocciaCommentSpan;
begin
  SetLength(Result, FCommentCount);
  if FCommentCount = 0 then
    Exit;
  Move(FComments[0], Result[0], FCommentCount * SizeOf(TGocciaCommentSpan));

  // Insertion sort: re-lexing appends a span the scan already passed, so the
  // array is near-sorted and the runs out of order are short.
  for I := 1 to High(Result) do
  begin
    Pivot := Result[I];
    J := I - 1;
    while (J >= 0) and (Result[J].StartOffset > Pivot.StartOffset) do
    begin
      Result[J + 1] := Result[J];
      Dec(J);
    end;
    Result[J + 1] := Pivot;
  end;

  { A comment starts in no other comment and in no token. }
  Count := 0;
  CommentEnd := 0;
  for I := 0 to High(Result) do
    if (Result[I].StartOffset >= CommentEnd) and
       not TokenHolds(Result[I].StartOffset) then
    begin
      Result[Count] := Result[I];
      CommentEnd := Result[I].EndOffset;
      Inc(Count);
    end;
  SetLength(Result, Count);
end;

function ReadCoverageHint(const ASource: string;
  const AComment: TGocciaCommentSpan;
  out AKind: TGocciaCoverageHintKind): Boolean;
const
  OPENING_LENGTHS: array[TGocciaCommentKind] of Integer =
    (Length('//'), Length('/*'), Length('#!'), Length('<!--'), Length('-->'));
var
  TextEnd: Integer;
begin
  TextEnd := AComment.EndOffset;
  if AComment.Kind = gckBlock then
    Dec(TextEnd, Length('*/'));
  Result := (AComment.Kind <> gckHashbang) and
    ReadCoverageHint(ASource,
      AComment.StartOffset + OPENING_LENGTHS[AComment.Kind], TextEnd, AKind);
end;

// A hint's offset is the next token's: where the run of comments and
// whitespace around the hint ends.
function TGocciaLexer.TakeCoverageHints: TGocciaCoverageHints;
var
  Comments: TGocciaCommentSpanArray;
  Count, I, Next: Integer;
  Hint: TGocciaCoverageHint;
  Pending: Boolean;
  Kind: TGocciaCoverageHintKind;
begin
  Result := Default(TGocciaCoverageHints);
  Comments := TakeComments;
  Count := 0;
  Pending := False;
  Next := -1;
  for I := 0 to High(Comments) do
  begin
    if Comments[I].StartOffset <> Next then
      Hint.CommentsStart := Comments[I].StartOffset;
    if ReadCoverageHint(FSource, Comments[I], Kind) then
      if Kind = chkFile then
        Result.IgnoreFile := True
      else
      begin
        Hint.Kind := Kind;
        Pending := True;
      end;
    Next := Comments[I].EndOffset;
    while (Next < Length(FSource)) and
      IsECMAScriptWhitespaceCodePoint(Ord(FSource[Next + 1])) do
      Inc(Next);
    if not Pending or
       ((I < High(Comments)) and (Comments[I + 1].StartOffset = Next)) then
      Continue;
    Hint.Offset := Next;
    if Count = Length(Result.Items) then
      SetLength(Result.Items, Count * 2 + HINT_INITIAL_CAPACITY);
    Result.Items[Count] := Hint;
    Inc(Count);
    Pending := False;
  end;
  SetLength(Result.Items, Count);
end;

procedure TGocciaLexer.SkipComment;
var
  StartOffset: Integer;
begin
  StartOffset := FCurrent - 1;
  // Skip '//'
  Advance;
  Advance;

  SkipUntilLineTerminator;

  if FCollectComments then
    RecordComment(gckLine, StartOffset, FCurrent - 1);
end;

procedure TGocciaLexer.SkipBlockComment;
var
  C: Char;
  StartOffset: Integer;
  Stop: Integer;
begin
  StartOffset := FCurrent - 1;
  // Skip '/*'
  Advance;
  Advance;

  Stop := 0;
  while not IsAtEnd do
  begin
    if Stop <> 0 then
      CheckCompileLimitsNow;
    Stop := FCurrent + COMPILE_LIMIT_STEPS;
    if Stop > FLimit then
      Stop := FLimit;
    while FCurrent <= Stop do
    begin
      C := FSource[FCurrent];
      if C = '*' then
      begin
        Inc(FCurrent);
        Inc(FColumn);
        if (not IsAtEnd) and (FSource[FCurrent] = '/') then
        begin
          Inc(FCurrent);
          Inc(FColumn);
          if FCollectComments then
            RecordComment(gckBlock, StartOffset, FCurrent - 1);
          Exit;
        end;
      end
      else if (C = #13) or (C = #10) or (C = LINE_SEPARATOR) or
              (C = PARAGRAPH_SEPARATOR) then
        ConsumeLineTerminator
      else
      begin
        Inc(FCurrent);
        Inc(FColumn);
      end;
    end;
  end;

  // If we reach here, we hit end of file without finding closing */
  raise TGocciaLexerError.Create('Unterminated block comment', FLine, FColumn,
    FFileName, GetSourceLines, SSuggestCloseBlockComment);
end;

function TGocciaLexer.ScanUnicodeEscape: string;
var
  CodePoint, LowSurrogate: Cardinal;
  HexStr: string;
  I, HexStart, SavedCurrent, SavedColumn, Steps: Integer;
begin
  // Called after consuming '\u', Peek is the next character
  if Peek = '{' then
  begin
    Advance; // consume '{'
    HexStart := FCurrent;
    Steps := COMPILE_LIMIT_STEPS;
    while (Peek <> '}') and not IsAtEnd do
    begin
      Dec(Steps);
      if Steps <= 0 then
        CheckCompileLimits(Steps);
      Advance;
    end;
    if IsAtEnd then
      raise TGocciaLexerError.Create('Unterminated unicode escape', FLine, FColumn, FFileName, GetSourceLines,
        SSuggestUnicodeEscapeFormat);
    HexStr := Copy(FSource, HexStart, FCurrent - HexStart);
    if not IsValidHexString(HexStr) then
      raise TGocciaLexerError.Create('Invalid unicode escape', FLine, FColumn, FFileName, GetSourceLines,
        SSuggestUnicodeHexDigits);
    Advance; // consume '}'
    if not TryParseUnicodeCodePointHex(HexStr, CodePoint) then
      raise TGocciaLexerError.Create('Invalid unicode code point', FLine, FColumn, FFileName, GetSourceLines,
        SSuggestUnicodeCodePointRange);
  end
  else
  begin
    HexStart := FCurrent;
    for I := 1 to 4 do
    begin
      if IsAtEnd then
        raise TGocciaLexerError.Create('Invalid unicode escape', FLine, FColumn, FFileName, GetSourceLines,
          SSuggestUnicodeHexDigits);
      Advance;
    end;
    HexStr := Copy(FSource, HexStart, FCurrent - HexStart);
    if not IsValidHexString(HexStr) then
      raise TGocciaLexerError.Create('Invalid unicode escape', FLine, FColumn, FFileName, GetSourceLines,
        SSuggestUnicodeHexDigits);
    CodePoint := StrToInt('$' + HexStr);
  end;

  // ES2026 §12.9.4: Combine UTF-16 surrogate pairs into a single code point
  if (CodePoint >= $D800) and (CodePoint <= $DBFF) and (Peek = '\') and (PeekNext = 'u') then
  begin
    SavedCurrent := FCurrent;
    SavedColumn := FColumn;
    Advance; // consume '\'
    Advance; // consume 'u'
    HexStart := FCurrent;
    for I := 1 to 4 do
    begin
      if IsAtEnd then
      begin
        FCurrent := SavedCurrent;
        FColumn := SavedColumn;
        Break;
      end;
      Advance;
    end;
    HexStr := Copy(FSource, HexStart, FCurrent - HexStart);
    if (Length(HexStr) = 4) and IsValidHexString(HexStr) then
    begin
      LowSurrogate := StrToInt('$' + HexStr);
      if (LowSurrogate >= $DC00) and (LowSurrogate <= $DFFF) then
        CodePoint := $10000 + ((CodePoint - $D800) shl 10) + (LowSurrogate - $DC00)
      else
      begin
        FCurrent := SavedCurrent;
        FColumn := SavedColumn;
      end;
    end
    else
    begin
      // not a \uXXXX trail (for example \u{...}): the next escape is its own
      FCurrent := SavedCurrent;
      FColumn := SavedColumn;
    end;
  end;

  if CodePoint > MAX_UNICODE_CODE_POINT then
    raise TGocciaLexerError.Create('Invalid unicode code point', FLine, FColumn, FFileName, GetSourceLines,
      SSuggestUnicodeCodePointRange);
  Result := Goccia.TextEncoding.CodePointToUTF16(CodePoint);
end;

function TGocciaLexer.ScanHexEscape: string;
var
  HexStr: string;
  HexStart: Integer;
  CodePoint: Cardinal;
begin
  // Called after consuming '\x', Peek is the first hex digit
  if IsAtEnd then
    raise TGocciaLexerError.Create('Invalid hex escape', FLine, FColumn, FFileName, GetSourceLines,
      SSuggestHexEscapeFormat);
  HexStart := FCurrent;
  Advance;
  if IsAtEnd then
    raise TGocciaLexerError.Create('Invalid hex escape', FLine, FColumn, FFileName, GetSourceLines,
      SSuggestHexEscapeFormat);
  Advance;
  HexStr := Copy(FSource, HexStart, 2);
  if not IsValidHexString(HexStr) then
    raise TGocciaLexerError.Create('Invalid hex escape', FLine, FColumn, FFileName, GetSourceLines,
      SSuggestHexEscapeFormat);

  CodePoint := StrToInt('$' + HexStr);
  Result := Goccia.TextEncoding.CodePointToUTF16(CodePoint);
end;

procedure TGocciaLexer.AppendStringEscape(var ASB: TStringBuffer;
  const AKind: Char; const AOctalValue: Integer);
begin
  case AKind of
    'u': ASB.Append(ScanUnicodeEscape);
    'x': ASB.Append(ScanHexEscape);
  else
    ASB.Append(Goccia.TextEncoding.CodePointToUTF16(AOctalValue));
  end;
end;

procedure TGocciaLexer.ProcessEscapeSequence(var ASB: TStringBuffer);
var
  FirstDigit: Char;
  OctalValue: Integer;
begin
  if IsLineTerminator then
  begin
    ConsumeLineTerminator;
    Exit;
  end;

  case Peek of
    'b': begin ASB.AppendChar(#8); Advance; end;
    'f': begin ASB.AppendChar(#12); Advance; end;
    'n': begin ASB.AppendChar(#10); Advance; end;
    'r': begin ASB.AppendChar(#13); Advance; end;
    't': begin ASB.AppendChar(#9); Advance; end;
    'v': begin ASB.AppendChar(#11); Advance; end;
    '\': begin ASB.AppendChar('\'); Advance; end;
    '0'..'7':
      begin
        FirstDigit := Peek;
        OctalValue := Ord(FirstDigit) - Ord('0');
        Advance;
        if CharInSet(FirstDigit, ['0'..'3']) and
           CharInSet(Peek, ['0'..'7']) then
        begin
          OctalValue := OctalValue * 8 + Ord(Peek) - Ord('0');
          Advance;
          if CharInSet(Peek, ['0'..'7']) then
          begin
            OctalValue := OctalValue * 8 + Ord(Peek) - Ord('0');
            Advance;
          end;
        end
        else if CharInSet(FirstDigit, ['4'..'7']) and
                CharInSet(Peek, ['0'..'7']) then
        begin
          OctalValue := OctalValue * 8 + Ord(Peek) - Ord('0');
          Advance;
        end;
        AppendStringEscape(ASB, '0', OctalValue);
      end;
    'u': begin Advance; AppendStringEscape(ASB, 'u', 0); end;
    'x': begin Advance; AppendStringEscape(ASB, 'x', 0); end;
  else
    ASB.AppendChar(Peek);
    Advance;
  end;
end;

// TC39 Template Literal Revision — template-aware Unicode escape scanner.
// Returns True on success (resolved value appended to ASB), False on malformed
// escape (cursor advanced past the consumed characters, nothing appended).
// Does not raise TGocciaLexerError — the caller marks the segment as invalid.
function TGocciaLexer.ScanUnicodeEscapeForTemplate(var ASB: TStringBuffer): Boolean;
var
  CodePoint, LowSurrogate: Cardinal;
  HexStr: string;
  I, HexStart, SavedCurrent, SavedColumn, Steps: Integer;
begin
  // Called after consuming '\u', Peek is the next character
  if Peek = '{' then
  begin
    Advance; // consume '{'
    HexStart := FCurrent;
    // Scan hex digits, stopping at '}', backtick, or EOF.
    // Non-hex characters also stop the scan (invalid escape).
    Steps := COMPILE_LIMIT_STEPS;
    while (Peek <> '}') and (Peek <> '`') and not IsAtEnd do
    begin
      Dec(Steps);
      if Steps <= 0 then
        CheckCompileLimits(Steps);
      if not CharInSet(Peek, ['0'..'9', 'a'..'f', 'A'..'F']) then
        Break;
      Advance;
    end;
    HexStr := Copy(FSource, HexStart, FCurrent - HexStart);
    if (Peek <> '}') or (HexStr = '') then
      Exit(False); // unterminated or empty
    if not IsValidHexString(HexStr) then
      Exit(False);
    Advance; // consume '}'
    if not TryParseUnicodeCodePointHex(HexStr, CodePoint) then
      Exit(False);
  end
  else
  begin
    HexStart := FCurrent;
    for I := 1 to 4 do
    begin
      if IsAtEnd or (Peek = '`') then
        Exit(False);
      Advance;
    end;
    HexStr := Copy(FSource, HexStart, FCurrent - HexStart);
    if not IsValidHexString(HexStr) then
      Exit(False);
    CodePoint := StrToInt('$' + HexStr);
  end;

  // ES2026 §12.9.4: Combine UTF-16 surrogate pairs into a single code point.
  // Guard against scanning past the closing backtick when the low surrogate
  // probe is incomplete or malformed — restore the cursor on every failure path.
  if (CodePoint >= $D800) and (CodePoint <= $DBFF) and (Peek = '\') and (PeekNext = 'u') then
  begin
    SavedCurrent := FCurrent;
    SavedColumn := FColumn;
    Advance; // consume '\'
    Advance; // consume 'u'
    HexStart := FCurrent;
    for I := 1 to 4 do
    begin
      if IsAtEnd or (Peek = '`') then
      begin
        FCurrent := SavedCurrent;
        FColumn := SavedColumn;
        Break;
      end;
      Advance;
    end;
    HexStr := Copy(FSource, HexStart, FCurrent - HexStart);
    if (Length(HexStr) = 4) and IsValidHexString(HexStr) then
    begin
      LowSurrogate := StrToInt('$' + HexStr);
      if (LowSurrogate >= $DC00) and (LowSurrogate <= $DFFF) then
        CodePoint := $10000 + ((CodePoint - $D800) shl 10) + (LowSurrogate - $DC00)
      else
      begin
        FCurrent := SavedCurrent;
        FColumn := SavedColumn;
      end;
    end
    else
    begin
      FCurrent := SavedCurrent;
      FColumn := SavedColumn;
    end;
  end;

  if CodePoint > MAX_UNICODE_CODE_POINT then
    Exit(False);
  ASB.Append(Goccia.TextEncoding.CodePointToUTF16(CodePoint));
  Result := True;
end;

// TC39 Template Literal Revision — template-aware hex escape scanner.
// Returns True on success (resolved character appended to ASB), False on
// malformed escape (cursor advanced past consumed characters).
function TGocciaLexer.ScanHexEscapeForTemplate(var ASB: TStringBuffer): Boolean;
var
  HexStr: string;
  HexStart: Integer;
  CodePoint: Cardinal;
begin
  // Called after consuming '\x', Peek is the first hex digit
  if IsAtEnd or (Peek = '`') then
    Exit(False);
  HexStart := FCurrent;
  Advance;
  if IsAtEnd or (Peek = '`') then
    Exit(False);
  Advance;
  HexStr := Copy(FSource, HexStart, 2);
  if not IsValidHexString(HexStr) then
    Exit(False);

  CodePoint := StrToInt('$' + HexStr);
  ASB.Append(Goccia.TextEncoding.CodePointToUTF16(CodePoint));
  Result := True;
end;

// TC39 Template Literal Revision — process an escape sequence in template
// context. On valid escapes, appends the resolved value to ASB. On invalid
// escape sequences, sets ASegmentValid to False and does not append to ASB.
procedure TGocciaLexer.ProcessTemplateEscapeSequence(var ASB: TStringBuffer;
  var ASegmentValid: Boolean);
begin
  case Peek of
    'b': begin ASB.AppendChar(#8); Advance; end;
    'f': begin ASB.AppendChar(#12); Advance; end;
    'n': begin ASB.AppendChar(#10); Advance; end;
    'r': begin ASB.AppendChar(#13); Advance; end;
    't': begin ASB.AppendChar(#9); Advance; end;
    'v': begin ASB.AppendChar(#11); Advance; end;
    '\': begin ASB.AppendChar('\'); Advance; end;
    '0':
    begin
      if CharInSet(PeekNext, ['0'..'9']) then
        ASegmentValid := False
      else
        ASB.AppendChar(#0);
      Advance;
    end;
    '1'..'9':
    begin
      ASegmentValid := False;
      Advance;
    end;
    'u':
    begin
      Advance;
      if not ScanUnicodeEscapeForTemplate(ASB) then
        ASegmentValid := False;
    end;
    'x':
    begin
      Advance;
      if not ScanHexEscapeForTemplate(ASB) then
        ASegmentValid := False;
    end;
  else
    ASB.AppendChar(Peek);
    Advance;
  end;
end;

procedure TGocciaLexer.ScanString;
var
  SB: TStringBuffer;
  Quote: Char;
  Steps: Integer;
begin
  Quote := FSource[FStart];
  SB := TStringBuffer.Create;
  Steps := COMPILE_LIMIT_STEPS;
  while (Peek <> Quote) and not IsAtEnd do
  begin
    Dec(Steps);
    if Steps <= 0 then
      CheckCompileLimits(Steps);
    if (Peek = #10) or (Peek = #13) then
      raise TGocciaLexerError.Create('String literals cannot contain unescaped line terminators',
        FLine, FColumn, FFileName, GetSourceLines, SSuggestStringLineTerminator);

    if Peek = '\' then
    begin
      Advance;
      if not IsAtEnd then
      begin
        case Peek of
          '''': begin SB.AppendChar(''''); Advance; end;
          '"': begin SB.AppendChar('"'); Advance; end;
        else
          ProcessEscapeSequence(SB);
        end;
      end;
    end
    else if IsUnicodeLineTerminator then
    begin
      { ES2019: a string holds U+2028 and U+2029 as they are, and each still
        ends a line (12.3), as the source coordinates count it (#2949) }
      SB.AppendChar(Peek);
      ConsumeUnicodeLineTerminator;
    end
    else
      SB.AppendChar(Advance);
  end;

  if IsAtEnd then
    raise TGocciaLexerError.Create('Unterminated string', FLine, FColumn,
      FFileName, GetSourceLines, SSuggestCloseString);

  Advance; // Closing quote
  AddToken(gttString, SB.ToString);
end;

procedure TGocciaLexer.ScanTemplateStart;
begin
  ScanTemplateSpan(gttTemplateHead, gttTemplate);
end;

procedure TGocciaLexer.ScanTemplateContinuation;
begin
  FStart := FCurrent;
  FStartColumn := FColumn;
  ScanTemplateSpan(gttTemplateMiddle, gttTemplateTail);
end;

// ES2026 §12.9.6 Template Literal Lexical Components.
// Scans one template span only.  A span ends at `${` (continuation token) or
// at the closing backtick (end token); `${...}` expressions are parsed by the
// parser in the main token stream.
procedure TGocciaLexer.ScanTemplateSpan(const AContinuationTokenType,
  AEndTokenType: TGocciaTokenType);
var
  SB: TStringBuffer;
  RawSB: TStringBuffer;
  C: Char;
  RawStart, J, Steps: Integer;
  SegmentValid: Boolean;
begin
  SB := TStringBuffer.Create;
  RawSB := TStringBuffer.Create;
  SegmentValid := True;
  Steps := COMPILE_LIMIT_STEPS;
  while (Peek <> '`') and not IsAtEnd do
  begin
    Dec(Steps);
    if Steps <= 0 then
      CheckCompileLimits(Steps);
    C := Peek;
    // ES2026 §12.9.6: CR/CRLF normalize to LF; LS/PS preserve their bytes.
    if ((C = #13) or (C = #10) or (C = LINE_SEPARATOR) or
        (C = PARAGRAPH_SEPARATOR)) and
       AppendLineTerminator(SB, RawSB) then
      Continue
    else if C = '\' then
    begin
      Advance; // consume '\'
      if not IsAtEnd then
      begin
        if IsLineTerminator then
        begin
          RawSB.AppendChar('\');
          AppendTemplateLineContinuation(RawSB);
        end
        else case Peek of
          '`':
          begin
            SB.AppendChar('`');
            RawSB.AppendChar('\');
            RawSB.AppendChar('`');
            Advance;
          end;
          '$':
          begin
            SB.AppendChar('$');
            RawSB.AppendChar('\');
            RawSB.AppendChar('$');
            Advance;
          end;
        else
          begin
            // Capture raw escape sequence by tracking source positions.
            // Use the template-aware variant that tolerates malformed escapes.
            RawSB.AppendChar('\');
            RawStart := FCurrent;
            ProcessTemplateEscapeSequence(SB, SegmentValid);
            // Copy the raw source text consumed by the escape sequence
            for J := RawStart to FCurrent - 1 do
              RawSB.AppendChar(FSource[J]);
          end;
        end;
      end;
    end
    else if (C = '$') and (PeekNext = '{') then
    begin
      Advance; // consume $
      Advance; // consume {
      AddTemplateToken(AContinuationTokenType, SB.ToString, RawSB.ToString,
        SegmentValid);
      Exit;
    end
    else
    begin
      C := Advance;
      SB.AppendChar(C);
      RawSB.AppendChar(C);
    end;
  end;

  if IsAtEnd then
    raise TGocciaLexerError.Create('Unterminated template literal', FLine, FColumn,
      FFileName, GetSourceLines, SSuggestCloseTemplate);

  Advance; // Closing backtick
  AddTemplateToken(AEndTokenType, SB.ToString, RawSB.ToString,
    SegmentValid);
end;

procedure TGocciaLexer.ScanRegexLiteral;
const
  REGEX_SEPARATOR = #0;
var
  PatternStart: Integer;
  Pattern: string;
  FlagsStart: Integer;
  Flags: string;
  InCharacterClass: Boolean;
  SawClosingDelimiter: Boolean;
  C: Char;
  I, Steps: Integer;
begin
  PatternStart := FCurrent;
  InCharacterClass := False;
  SawClosingDelimiter := False;

  // ES2026 §12.9.5: RegularExpressionNonTerminator :: SourceCharacter but not LineTerminator
  Steps := COMPILE_LIMIT_STEPS;
  while not IsAtEnd do
  begin
    Dec(Steps);
    if Steps <= 0 then
      CheckCompileLimits(Steps);
    if IsLineTerminator then
      raise TGocciaLexerError.Create('Unterminated regular expression literal',
        FLine, FColumn, FFileName, GetSourceLines,
        SSuggestCloseRegex);

    C := Advance;

    if C = '\' then
    begin
      if IsAtEnd or IsLineTerminator then
        raise TGocciaLexerError.Create('Unterminated regular expression literal',
          FLine, FColumn, FFileName, GetSourceLines,
          SSuggestCloseRegex);
      Advance;
      Continue;
    end;

    if C = '[' then
      InCharacterClass := True
    else if (C = ']') and InCharacterClass then
      InCharacterClass := False
    else if (C = '/') and not InCharacterClass then
    begin
      SawClosingDelimiter := True;
      Break;
    end;
  end;

  if not SawClosingDelimiter then
    raise TGocciaLexerError.Create('Unterminated regular expression literal',
      FLine, FColumn, FFileName, GetSourceLines,
      SSuggestCloseRegex);

  Pattern := Copy(FSource, PatternStart, FCurrent - PatternStart - 1);

  FlagsStart := FCurrent;
  while CharInSet(Peek, ['a'..'z', 'A'..'Z']) do
  begin
    Dec(Steps);
    if Steps <= 0 then
      CheckCompileLimits(Steps);
    Advance;
  end;
  Flags := Copy(FSource, FlagsStart, FCurrent - FlagsStart);

  for I := 1 to Length(Flags) do
  begin
    if not CharInSet(Flags[I], ['d', 'g', 'i', 'm', 's', 'u', 'v', 'y']) then
      raise TGocciaLexerError.Create('Invalid regular expression flag: ' + Flags[I],
        FLine, FColumn, FFileName, GetSourceLines,
        SSuggestValidRegexFlags);
    if Pos(Flags[I], Copy(Flags, 1, I - 1)) > 0 then
      raise TGocciaLexerError.Create('Duplicate regular expression flag: ' + Flags[I],
        FLine, FColumn, FFileName, GetSourceLines,
        SSuggestDuplicateRegexFlag);
  end;

  if CharInSet(Peek, ['0'..'9', '_', '$', 'a'..'z', 'A'..'Z']) then
    raise TGocciaLexerError.Create('Invalid regular expression literal suffix',
      FLine, FColumn, FFileName, GetSourceLines,
      SSuggestRegexSuffixFlags);

  AddToken(gttRegex, IntToStr(Length(Pattern)) + REGEX_SEPARATOR + Pattern + Flags);
end;

// ES2026 §12.9.3 NumericLiteral
procedure TGocciaLexer.ScanNumber;
var
  Ch: Char;
  HasSeparator: Boolean;
  HasDecimalOrExponent: Boolean;
  IsDecimal: Boolean;
  LeadingZero: Boolean;
  Lexeme: string;
  Steps: Integer;
  TokenType: TGocciaTokenType;

  procedure ConsumeDigitsWithSeparators(const AValidDigits: TSysCharSet);
  var
    Digit: Char;
    Steps: Integer;
  begin
    Steps := COMPILE_LIMIT_STEPS;
    while True do
    begin
      Dec(Steps);
      if Steps <= 0 then
        CheckCompileLimits(Steps);
      Digit := Peek;
      if CharInSet(Digit, AValidDigits) then
        Advance
      else if Digit = '_' then
      begin
        HasSeparator := True;
        Advance;
        if not CharInSet(Peek, AValidDigits) then
          raise TGocciaLexerError.Create('Numeric separator must be between digits',
            FLine, FColumn, FFileName, GetSourceLines, SSuggestNumericSeparator);
      end
      else
        Break;
    end;
  end;

  // The lexeme without its separators: a pass as long as the numeral, which
  // looks at the run's limits as the digit scan does.
  function WithoutSeparators(const AText: string): string;
  var
    I, Count, Steps: Integer;
  begin
    SetLength(Result, Length(AText));
    Count := 0;
    Steps := COMPILE_LIMIT_STEPS;
    for I := 1 to Length(AText) do
    begin
      Dec(Steps);
      if Steps <= 0 then
        CheckCompileLimits(Steps);
      if AText[I] <> '_' then
      begin
        Inc(Count);
        Result[Count] := AText[I];
      end;
    end;
    SetLength(Result, Count);
  end;
begin
  HasSeparator := False;
  HasDecimalOrExponent := False;
  IsDecimal := True;
  LeadingZero := False;
  Ch := Peek;

  if Ch = '0' then
  begin
    Advance;
    Ch := Peek;

    if (Ch = 'x') or (Ch = 'X') then
    begin
      IsDecimal := False;
      Advance;
      if not CharInSet(Peek, ['0'..'9', 'a'..'f', 'A'..'F']) then
        raise TGocciaLexerError.Create('Invalid hexadecimal number', FLine, FColumn, FFileName, GetSourceLines,
          SSuggestHexNumberFormat);
      ConsumeDigitsWithSeparators(['0'..'9', 'a'..'f', 'A'..'F']);
    end
    else if (Ch = 'b') or (Ch = 'B') then
    begin
      IsDecimal := False;
      Advance;
      if not CharInSet(Peek, ['0', '1']) then
        raise TGocciaLexerError.Create('Invalid binary number', FLine, FColumn, FFileName, GetSourceLines,
          SSuggestBinaryNumberFormat);
      ConsumeDigitsWithSeparators(['0', '1']);
    end
    else if (Ch = 'o') or (Ch = 'O') then
    begin
      IsDecimal := False;
      Advance;
      if not CharInSet(Peek, ['0'..'7']) then
        raise TGocciaLexerError.Create('Invalid octal number', FLine, FColumn, FFileName, GetSourceLines,
          SSuggestOctalNumberFormat);
      ConsumeDigitsWithSeparators(['0'..'7']);
    end
    else
    begin
      // ES2021 §12.9.3: numeric separators are not allowed after a leading 0
      // in DecimalIntegerLiteral (0 is a standalone production).
      if Peek = '_' then
        raise TGocciaLexerError.Create('Numeric separator cannot be used after leading 0',
          FLine, FColumn, FFileName, GetSourceLines, SSuggestNumericSeparator);
      // LegacyOctalIntegerLiteral or NonOctalDecimalIntegerLiteral
      LeadingZero := CharInSet(Peek, ['0'..'9']);
      Steps := COMPILE_LIMIT_STEPS;
      while CharInSet(Peek, ['0'..'9']) do
      begin
        Dec(Steps);
        if Steps <= 0 then
          CheckCompileLimits(Steps);
        Advance;
      end;
    end;
  end
  else
    ConsumeDigitsWithSeparators(['0'..'9']);

  // Fraction, trailing dot, and exponent are only valid for decimal literals.
  // Hex (0x), binary (0b), and octal (0o) literals must not consume a
  // following dot — it belongs to the property-access tokeniser.
  if IsDecimal then
  begin
    if (Peek = '.') and (PeekNext = '_') then
      raise TGocciaLexerError.Create('Numeric separator must be between digits',
        FLine, FColumn, FFileName, GetSourceLines, SSuggestNumericSeparator)
    else if (Peek = '.') and CharInSet(PeekNext, ['0'..'9']) then
    begin
      HasDecimalOrExponent := True;
      Advance;
      ConsumeDigitsWithSeparators(['0'..'9']);
    end
    else if Peek = '.' then
    begin
      // ES2026 §12.9.3: trailing dot with no fractional digits is a valid
      // DecimalLiteral (e.g. `10.`).  This enables `10..toString(16)` by
      // tokenising `10.` as a numeric literal, leaving the second dot for
      // the property-access tokeniser.
      HasDecimalOrExponent := True;
      Advance;
    end;

    if CharInSet(Peek, ['e', 'E']) then
    begin
      HasDecimalOrExponent := True;
      Advance;
      if CharInSet(Peek, ['+', '-']) then
        Advance;
      if not CharInSet(Peek, ['0'..'9']) then
        raise TGocciaLexerError.Create('Invalid scientific notation', FLine, FColumn, FFileName, GetSourceLines,
          SSuggestScientificNotation);
      ConsumeDigitsWithSeparators(['0'..'9']);
    end;
  end;

  // ES2026 §12.9.3 BigIntLiteralSuffix: check for 'n' suffix
  if (Peek = 'n') and (not HasDecimalOrExponent) then
  begin
    // ES2026 §12.9.3: a BigIntLiteral's NonDecimalIntegerLiteral or DecimalIntegerLiteral has no leading 0
    if LeadingZero then
      raise TGocciaLexerError.Create('Invalid BigInt literal: a leading 0 is not allowed',
        FLine, FColumn, FFileName, GetSourceLines, SSuggestNumberFormatValid);
    Advance;
    TokenType := gttBigInt;
    Lexeme := Copy(FSource, FStart, FCurrent - FStart - 1); // Exclude 'n'
  end
  else
  begin
    TokenType := gttNumber;
    Lexeme := Copy(FSource, FStart, FCurrent - FStart);
  end;
  // ES2026 §12.9.3: the source character immediately following a NumericLiteral must not be an IdentifierStart
  // or DecimalDigit. Raised before the token is added, as every error of the lexer is: a scan that meets one
  // goes back to the end of the last token, so that the next reading meets it again.
  if CharInSet(Peek, ['0'..'9', 'a'..'z', 'A'..'Z', '$', '_', '\']) then
    raise TGocciaLexerError.Create('Identifier starts immediately after a numeric literal',
      FLine, FColumn, FFileName, GetSourceLines, SSuggestNumberFormatValid);
  if HasSeparator then
    Lexeme := WithoutSeparators(Lexeme);
  AddToken(TokenType, Lexeme);
end;

function TGocciaLexer.IsSourceIdentifierStartCodePoint(
  ACodePoint: Cardinal): Boolean;
begin
  if ACodePoint = $180E then
    Exit(False);

  if IsECMAScriptWhitespaceCodePoint(ACodePoint) then
    Exit(False);

  // GocciaScript intentionally keeps its historical non-ASCII identifier
  // extension, including emoji identifiers, while using the standard helper
  // for ordinary Unicode identifier code points.
  Result := IsIdentifierStartCodePoint(ACodePoint) or
    ((ACodePoint > $7F) and not FStandardIdentifiers);
end;

function TGocciaLexer.IsSourceIdentifierPartCodePoint(
  ACodePoint: Cardinal): Boolean;
begin
  if ACodePoint = $180E then
    Exit(False);

  if IsECMAScriptWhitespaceCodePoint(ACodePoint) then
    Exit(False);

  Result := IsIdentifierPartCodePoint(ACodePoint) or
    ((ACodePoint > $7F) and not FStandardIdentifiers);
end;

function TGocciaLexer.IsIdentifierNameText(const AText: string): Boolean;
var
  Index, ByteLength: Integer;
  CodePoint: Cardinal;
begin
  Result := AText <> '';
  Index := 1;
  while Result and (Index <= Length(AText)) do
  begin
    if not TryReadCodePointAt(AText, Index, CodePoint, ByteLength) then
      Exit(False);
    if Index = 1 then
      Result := IsSourceIdentifierStartCodePoint(CodePoint)
    else
      Result := IsSourceIdentifierPartCodePoint(CodePoint);
    Inc(Index, ByteLength);
  end;
end;

function TGocciaLexer.TryReadIdentifierCodePoint(out ACodePoint: Cardinal;
  out AByteLength: Integer): Boolean;
begin
  Result := False;
  ACodePoint := 0;
  AByteLength := 0;

  if IsAtEnd then
    Exit;

  if Ord(FSource[FCurrent]) <= $7F then
  begin
    ACodePoint := Ord(FSource[FCurrent]);
    AByteLength := 1;
    Exit(True);
  end;

  Result := TryReadCodePointAt(FSource, FCurrent, ACodePoint, AByteLength);
end;

function TGocciaLexer.IsValidEscapedIdentifierText(const AText: string;
  const AAtStart: Boolean): Boolean;
var
  ByteLength: Integer;
  CodePoint: Cardinal;
begin
  if AText = '' then
    Exit(False);

  if not TryReadCodePointAt(AText, 1, CodePoint, ByteLength) or
     (ByteLength <> Length(AText)) then
    Exit(False);

  // ES2026 §12.7.1.1 keeps escaped IdentifierStart/IdentifierPart on the
  // standard Unicode ID_Start/ID_Continue path, even though raw source text
  // also accepts GocciaScript's historical non-ASCII identifier extension.
  if AAtStart then
    Result := IsIdentifierStartCodePoint(CodePoint)
  else
    Result := IsIdentifierPartCodePoint(CodePoint);
end;

procedure TGocciaLexer.ScanIdentifier;
var
  Start, Stop, Piece: Integer;
begin
  // Most identifiers are ASCII letters, digits, _ and $: intern them from the
  // source in one piece. A backslash or a non-ASCII character takes the
  // general path from the identifier's start.
  Start := FCurrent;
  Stop := Start;
  Piece := Start + COMPILE_LIMIT_STEPS;
  if Piece > FLimit then
    Piece := FLimit;
  while True do
  begin
    while (Stop <= Piece) and CharInSet(FSource[Stop],
      ['A'..'Z', 'a'..'z', '0'..'9', '_', '$']) do
      Inc(Stop);
    if (Stop <= Piece) or (Stop > FLimit) then
      Break;
    CheckCompileLimitsNow;
    Piece := Stop + COMPILE_LIMIT_STEPS;
    if Piece > FLimit then
      Piece := FLimit;
  end;
  if (Stop > FLimit) or (Ord(FSource[Stop]) < $80) and (FSource[Stop] <> '\') then
  begin
    Inc(FColumn, Stop - Start);
    FCurrent := Stop;
    AddInternedIdentifier(Start, Stop - Start);
    Exit;
  end;
  ScanIdentifierSlow;
end;

// ES2026 §12.7 IdentifierStart, for the character right after a '#'.
function TGocciaLexer.StartsPrivateName: Boolean;
var
  ByteLength: Integer;
  CodePoint: Cardinal;
begin
  if Peek = '\' then
    Exit(PeekNext = 'u');
  Result := TryReadIdentifierCodePoint(CodePoint, ByteLength) and
    IsSourceIdentifierStartCodePoint(CodePoint);
end;

procedure TGocciaLexer.ScanIdentifierSlow;
var
  ByteLength, Index: Integer;
  CodePoint: Cardinal;
  SB: TStringBuffer;
  EscapedText: string;
  Text: string;
  HadEscape: Boolean;
  TokenType: TGocciaTokenType;
  Steps: Integer;
begin
  // An identifier with an escape or a non-ASCII character, from its start.
  SB := TStringBuffer.Create(32);
  HadEscape := False;
  Steps := COMPILE_LIMIT_STEPS;
  while not IsAtEnd and not IsLineTerminator do
  begin
    Dec(Steps);
    if Steps <= 0 then
      CheckCompileLimits(Steps);
    if (Peek = '\') and (PeekNext = 'u') then
    begin
      Advance;
      Advance;
      EscapedText := ScanUnicodeEscape;
      if not IsValidEscapedIdentifierText(EscapedText, SB.Length = 0) then
        raise TGocciaLexerError.Create('Invalid identifier escape', FLine,
          FColumn, FFileName, GetSourceLines, SSuggestInvalidCharacter);
      SB.Append(EscapedText);
      HadEscape := True;
    end
    else if TryReadIdentifierCodePoint(CodePoint, ByteLength) and
       IsSourceIdentifierPartCodePoint(CodePoint) then
    begin
      // Appended from the source in place: a one-character string per
      // identifier character would be an allocation per character.
      for Index := 0 to ByteLength - 1 do
        SB.AppendChar(FSource[FCurrent + Index]);
      Inc(FCurrent, ByteLength);
      Inc(FColumn, ByteLength);
    end
    else
      Break;
  end;

  Text := SB.ToString;

  if (not HadEscape) and TryKeywordToken(Text, TokenType) then
    AddToken(NameTokenType(TokenType), Text)
  else
    AddToken(gttIdentifier, Text, HadEscape);
end;

function LexicalGoalAllowsRegularExpression(
  const ALexicalGoal: TGocciaLexicalGoal): Boolean; {$IFDEF FPC}inline;{$ENDIF}
begin
  Result := ALexicalGoal in [
    glgInputElementRegExp,
    glgInputElementRegExpOrTemplateTail,
    glgInputElementHashbangOrRegExp
  ];
end;

function LexicalGoalRequiresTemplateContinuation(
  const ALexicalGoal: TGocciaLexicalGoal): Boolean; {$IFDEF FPC}inline;{$ENDIF}
begin
  Result := ALexicalGoal = glgInputElementTemplateTail;
end;

procedure TGocciaLexer.ScanToken(const ALexicalGoal: TGocciaLexicalGoal);
var
  ByteLength: Integer;
  C: Char;
  CodePoint: Cardinal;
begin
  FStart := FCurrent;
  FStartColumn := FColumn;
  C := Advance;

  case C of
    '(': AddToken(gttLeftParen);
    ')': AddToken(gttRightParen);
    '{': AddToken(gttLeftBrace);
    '}': AddToken(gttRightBrace);
    '[': AddToken(gttLeftBracket);
    ']': AddToken(gttRightBracket);
    ',': AddToken(gttComma);
    ';': AddToken(gttSemicolon);
    '?':
      if Match('?') then
      begin
        if Match('=') then
          AddToken(gttNullishCoalescingAssign)
        else
          AddToken(gttNullishCoalescing);
      end
      else if (Peek = '.') and not CharInSet(PeekNext, ['0'..'9']) then
      begin
        Advance;
        AddToken(gttOptionalChaining)
      end
      else
        AddToken(gttQuestion);
    ':': AddToken(gttColon);
    '+':
      if Match('=') then
        AddToken(gttPlusAssign)
      else if Match('+') then
        AddToken(gttIncrement)
      else
        AddToken(gttPlus);
    '-':
      if Match('=') then
        AddToken(gttMinusAssign)
      else if Match('-') then
        AddToken(gttDecrement)
      else
        AddToken(gttMinus);
    '*':
      if Match('*') then
      begin
        if Match('=') then
          AddToken(gttPowerAssign)
        else
          AddToken(gttPower);
      end
      else if Match('=') then
        AddToken(gttStarAssign)
      else
        AddToken(gttStar);
    '/':
      if LexicalGoalAllowsRegularExpression(ALexicalGoal) then
        ScanRegexLiteral
      else if Match('=') then
        AddToken(gttSlashAssign)
      else
        AddToken(gttSlash);
    '%':
      if Match('=') then
        AddToken(gttPercentAssign)
      else
        AddToken(gttPercent);
    '!':
      if Match('=') then
      begin
        if Match('=') then
          AddToken(gttNotEqual)
        else
          AddToken(gttLooseNotEqual);
      end
      else
        AddToken(gttNot);
    '=':
      if Match('=') then
      begin
        if Match('=') then
          AddToken(gttEqual)
        else
          AddToken(gttLooseEqual);
      end
      else if Match('>') then
        AddToken(gttArrow)
      else
        AddToken(gttAssign);
    '<':
      if Match('<') then
      begin
        if Match('=') then
          AddToken(gttLeftShiftAssign)
        else
          AddToken(gttLeftShift);
      end
      else if Match('=') then
        AddToken(gttLessEqual)
      else
        AddToken(gttLess);
    '>':
      if Match('>') then
      begin
        if Match('>') then
        begin
          if Match('=') then
            AddToken(gttUnsignedRightShiftAssign)
          else
            AddToken(gttUnsignedRightShift);
        end
        else if Match('=') then
          AddToken(gttRightShiftAssign)
        else
          AddToken(gttRightShift);
      end
      else if Match('=') then
        AddToken(gttGreaterEqual)
      else
        AddToken(gttGreater);
    '&':
      if Match('&') then
      begin
        if Match('=') then
          AddToken(gttLogicalAndAssign)
        else
          AddToken(gttAnd);
      end
      else if Match('=') then
        AddToken(gttBitwiseAndAssign)
      else
        AddToken(gttBitwiseAnd);
    '|':
      if Match('|') then
      begin
        if Match('=') then
          AddToken(gttLogicalOrAssign)
        else
          AddToken(gttOr);
      end
      else if Match('=') then
        AddToken(gttBitwiseOrAssign)
      else
        AddToken(gttBitwiseOr);
    '^':
      if Match('=') then
        AddToken(gttBitwiseXorAssign)
      else
        AddToken(gttBitwiseXor);
    '~':
      AddToken(gttBitwiseNot);
    '.':
      if (Peek = '.') and (PeekNext = '.') then
      begin
        Advance; // consume second dot
        Advance; // consume third dot
        AddToken(gttSpread);
      end
      else if CharInSet(Peek, ['0'..'9']) then
      begin
        Dec(FCurrent);
        Dec(FColumn);
        ScanNumber;
      end
      else
        AddToken(gttDot);
    '#':
      begin
        { a PrivateIdentifier is # immediately followed by an IdentifierName (no space between) }
        if not StartsPrivateName then
          RaiseUnexpectedCharacter;
        AddToken(gttHash);
      end;
    '@': AddToken(gttAt);
    '`':
      ScanTemplateStart;
    '''', '"':
      ScanString;
  else
    if CharInSet(C, ['0'..'9']) then
    begin
      Dec(FCurrent);
      Dec(FColumn);
      ScanNumber;
    end
    else if (C = '\') and (Peek = 'u') then
    begin
      Dec(FCurrent);
      Dec(FColumn);
      ScanIdentifier;
    end
    else
    begin
      Dec(FCurrent);
      Dec(FColumn);
      if TryReadIdentifierCodePoint(CodePoint, ByteLength) and
         IsSourceIdentifierStartCodePoint(CodePoint) then
        ScanIdentifier
      else
        RaiseUnexpectedCharacter;
    end
  end;
end;

function TGocciaLexer.ScanNextToken(
  const ALexicalGoal: TGocciaLexicalGoal): TGocciaToken;
var
  StartTime: Int64;
begin
  if not FMeasureScanTime then
    Exit(ScanNextTokenUntimed(ALexicalGoal));
  StartTime := GetNanoseconds;
  try
    Result := ScanNextTokenUntimed(ALexicalGoal);
  finally
    Inc(FScanTimeNanoseconds, GetNanoseconds - StartTime);
  end;
end;

function TGocciaLexer.ScanNextTokenUntimed(
  const ALexicalGoal: TGocciaLexicalGoal): TGocciaToken;
begin
  if FEOFEmitted then
    Exit(FTokens[FTokens.Count - 1]);

  if not FHashbangSkipped then
  begin
    if ALexicalGoal = glgInputElementHashbangOrRegExp then
      SkipHashbang;
    FHashbangSkipped := True;
  end;

  if LexicalGoalRequiresTemplateContinuation(ALexicalGoal) then
  begin
    ScanTemplateContinuation;
    Result := FTokens[FTokens.Count - 1];
    Exit;
  end;

  SkipWhitespace;
  if IsAtEnd then
  begin
    FEOFEmitted := True;
    FTokens.Add(gttEOF, '',
      FLimit, FLimit);
    Exit(FTokens[FTokens.Count - 1]);
  end;

  ScanToken(ALexicalGoal);
  Result := FTokens[FTokens.Count - 1];
end;

end.
