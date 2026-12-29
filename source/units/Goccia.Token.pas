unit Goccia.Token;

{$I Goccia.inc}

interface

uses
  Goccia.SourceSpan;

type
  TGocciaTokenType = (
    // Literals
    gttNumber, gttBigInt, gttString, gttTemplate, gttTemplateHead,
    gttTemplateMiddle, gttTemplateTail, gttRegex,
    gttTrue, gttFalse, gttNull,
    // Identifiers
    gttIdentifier,
    // Keywords
    gttConst, gttLet, gttClass, gttEnum, gttExtends, gttNew, gttThis, gttSuper, gttStatic,
    gttReturn, gttIf, gttElse, gttFor, gttWhile, gttDo, gttSwitch, gttCase, gttDefault, gttBreak, gttContinue,
    gttThrow, gttTry, gttCatch, gttFinally,
    gttImport, gttExport, gttFrom, gttAs, gttVar, gttWith, gttFunction,
    // Operators
    gttPlus, gttMinus, gttStar, gttSlash, gttPercent, gttPower,
    gttEqual, gttNotEqual, gttLooseEqual, gttLooseNotEqual, gttLess, gttGreater, gttLessEqual, gttGreaterEqual,
    gttAnd, gttOr, gttNullishCoalescing, gttNot, gttTypeof, gttVoid, gttInstanceof, gttIn, gttDelete, gttAssign, gttPlusAssign, gttMinusAssign,
    gttStarAssign, gttSlashAssign, gttPercentAssign, gttPowerAssign, gttNullishCoalescingAssign, gttLogicalAndAssign, gttLogicalOrAssign,
    gttIncrement, gttDecrement,
    gttQuestion, gttColon, gttOptionalChaining,
    // Bitwise operators
    gttBitwiseAnd, gttBitwiseOr, gttBitwiseXor, gttBitwiseNot,
    gttLeftShift, gttRightShift, gttUnsignedRightShift,
    gttBitwiseAndAssign, gttBitwiseOrAssign, gttBitwiseXorAssign,
    gttLeftShiftAssign, gttRightShiftAssign, gttUnsignedRightShiftAssign,
    // Punctuation
    gttLeftParen, gttRightParen, gttLeftBrace, gttRightBrace,
    gttLeftBracket, gttRightBracket, gttComma, gttDot, gttSemicolon,
    gttArrow, gttSpread, gttHash, gttAt,
    // Special
    gttEOF
  );

  TGocciaTemplateTokenValue = record
    Cooked: string;
    Raw: string;
    CookedValid: Boolean;
  end;
  PGocciaTemplateTokenValue = ^TGocciaTemplateTokenValue;

  // A token is a record of 24 bytes on a 64-bit target and 20 on a 32-bit one
  // in its list's chunked storage, and TGocciaToken points at one. As class instances, a million tokens cost a
  // heap block each (header, VMT, constructor frame) and a list slot. Here a
  // token's address is stable until it is deleted, the list frees them all at
  // once, and two things a token needs are kept once per list instead of per
  // token: the source coordinates (FOwner is the list's slot in a registry)
  // and template values (a side table: few tokens have one). Delphi mode
  // dereferences the pointer implicitly, so Token.Lexeme reads as before.
  PGocciaTokenRec = ^TGocciaTokenRec;
  TGocciaToken = PGocciaTokenRec;
  TGocciaTokenRec = record
  private
    FLexeme: string;
    FStartOffset: Integer;
    FEndOffset: Integer;
    FType: TGocciaTokenType;
    // Bit 0: the token's text holds an escape (TOKEN_HAS_ESCAPE). The bits
    // above it are, for an opening bracket, how the scan that recorded its
    // group read it (the GROUP_* constants); for the closing one, how many
    // levels of nesting that scan went down in it, DEEP_LEVELS when more than
    // fit (FDeepLevels); for a '>', whether a longer operator was split in an
    // expression (TOKEN_SPLIT_OPERATOR); and for a number, whether its scan
    // ended in an error (TOKEN_SCAN_FAILED).
    FDetail: Byte;
    FOwner: Word;
    // For a bracket of a group the list knows to be closed (RecordGroup),
    // the index of the bracket at its other end plus one; 0 when none. A '<<'
    // in a type can carry a record too, though it is no bracket of one group:
    // it is paired with the '>' that closes the type parameters of the generic
    // function type it opens with the type arguments (`Array<<T>(x: T) => T>`),
    // as the stored answer of the look-ahead that read that head
    // (TGocciaParser.ReadsGenericFunctionTypeHead). Nothing steps over a group
    // from a '<<' (SkipToRecordedGroupClose steps only from '(', '[' and '{').
    // Below zero, no bracket closes the group (RecordUnclosedGroup).
    // On a 64-bit target the field fills the record's padding, so a token stays
    // 24 bytes; on a 32-bit one it adds 4.
    FGroupPartner: Integer;
    function GetContainsEscape: Boolean; inline;
    function GetSplitOperator: Boolean; inline;
    function GetScanFailed: Boolean; inline;
    function GetSpan: TGocciaSourceSpan;
    function GetTemplateValue: TGocciaTemplateTokenValue;
    function GetStartLine: Integer;
    function GetEndLine: Integer;
    function GetColumn: Integer;
    function GetEndColumn: Integer;
  public
    property TokenType: TGocciaTokenType read FType;
    property Lexeme: string read FLexeme;
    // StartLine and Column are where the token starts: the position an
    // error or a node names. EndLine is the line its last character is on.
    // They differ for a token that spans lines (a template literal, a string
    // with a line continuation or an unescaped U+2028 or U+2029), so a line
    // terminator separates two tokens when the first one's EndLine is before
    // the second one's StartLine. There is no Line: a position pairs
    // StartLine with Column, and the end line is asked for by name.
    property StartLine: Integer read GetStartLine;
    property Column: Integer read GetColumn;
    property EndLine: Integer read GetEndLine;
    property EndColumn: Integer read GetEndColumn;
    property Span: TGocciaSourceSpan read GetSpan;
    // Span's offsets, without the span: the source text's code units from
    // StartOffset up to, not including, EndOffset.
    property StartOffset: Integer read FStartOffset;
    property EndOffset: Integer read FEndOffset;
    property ContainsEscape: Boolean read GetContainsEscape;
    property TemplateValue: TGocciaTemplateTokenValue read GetTemplateValue;
    // Whether this '>' and the token after it are one operator, such as '>=',
    // that a look ahead over an expression keeps as two
    // (TGocciaLookAheadLexer.SplitOperator).
    property SplitOperator: Boolean read GetSplitOperator;
    // Whether the scan that added this token to a look-ahead lexer's list
    // raised an error, as after the number in `1a`
    // (TGocciaTokenList.NoteScanFailed).
    property ScanFailed: Boolean read GetScanFailed;
  end;

const
  TOKEN_HAS_ESCAPE = 1;
  // How the scan that recorded a group read it (TGocciaTokenList.RecordGroup):
  // the kind of group it took the opening bracket to open, as a number from 1
  // to 7, or 0 when the reader has no such kind; whether the scan had met
  // what the parse refuses before the group and by its end; whether a closing
  // bracket in it, or its own, pairs with none of its kind; and whether a
  // template literal in it was skipped by its braces alone, or holds such a
  // closing bracket, so that a scan may read the template either way.
  GROUP_KIND_UNIT = 2;
  GROUP_KIND_MASK = 14;
  GROUP_REFUSED_BEFORE = 16;
  GROUP_REFUSED_AFTER = 32;
  GROUP_UNPAIRED = 64;
  GROUP_TEMPLATE_SKIPPED = 128;
  // For a template literal, which has no kind: SkipTemplateLiteral read it, or
  // would read the same tokens.
  GROUP_READ_BY_BRACES = GROUP_KIND_UNIT;
  // What GroupClose leaves out: the group's brackets pair up in the reading
  // of that scan alone.
  GROUP_READ_ONLY = GROUP_UNPAIRED or GROUP_TEMPLATE_SKIPPED;
  // How far up the levels of nesting stand in a closing bracket's detail.
  LEVELS_SHIFT = 1;
  TOKEN_SPLIT_OPERATOR = 2;
  TOKEN_SCAN_FAILED = 2;

type
  // A truncation of a token list (TGocciaTokenList.KeptSince): its number and
  // how many tokens it kept.
  TGocciaTokenTruncation = record
    Stamp: Integer;
    Kept: Integer;
  end;

  // The `/`, `/=` and regular expression tokens in a run of the token list
  // (TGocciaTokenList.SlashRun): how many there are, and the serials of the
  // first and the last, or -1 when there are none.
  TGocciaSlashRun = record
    Count, First, Last: Integer;
  end;

  // Indices of tokens, in order.
  TGocciaTokenIndices = record
  private
    FItems: array of Integer;
    FCount: Integer;
    // Where the first index after AIndex stands, or would stand.
    function PlaceAfter(const AIndex: Integer): Integer;
  public
    procedure Add(const AIndex: Integer);
    procedure Remove(const AIndex: Integer);
    // Takes AIndex and every index after it off.
    procedure RemoveFrom(const AIndex: Integer); inline;
    procedure Clear;
    // The first index after AIndex, or -1.
    function FirstAfter(const AIndex: Integer): Integer;
    function Has(const AIndex: Integer): Boolean;
  end;

  // The lexer's tokens in source order. Tokens are only ever removed from the
  // end (a lexer checkpoint rewinds), so token I lives in chunk I div
  // TOKEN_CHUNK at I mod TOKEN_CHUNK.
  //
  // The list of a look-ahead lexer (Goccia.Lexer.LookAhead) can also park
  // tokens: Park takes them off its end without deleting them, and Unpark
  // puts them back in one step. Parked tokens are not in Count, and the next
  // token added deletes them, as Truncate would have.
  TGocciaTokenList = class
  private const
    TOKEN_CHUNK_BITS = 12;
    TOKEN_CHUNK = 1 shl TOKEN_CHUNK_BITS;
    // How many more slots FSlashTokens takes than twice its length.
    SLASH_TOKENS_GROWTH = 16;
  private
    FCount: Integer;
    // One past the last parked token, or 0 when none is parked.
    FStored: Integer;
    FChunks: array of PGocciaTokenRec;
    FCoordinates: TGocciaSourceCoordinates;
    FOwner: Word;
    FTemplateTokens: array of TGocciaToken;
    FTemplateValues: array of PGocciaTemplateTokenValue;
    // Each removal of tokens from the end is a truncation, numbered from 1
    // (TruncationStamp). FTruncations keeps, for KeptSince, those that no
    // later truncation kept fewer tokens than: their stamps and their kept
    // counts both rise from the first entry to the last.
    FTruncationStamp: Integer;
    FRemovalStamp: Integer;
    FTruncations: array of TGocciaTokenTruncation;
    FTruncationCount: Integer;
    // The indices of the `/`, `/=` and regular expression tokens (SlashRun),
    // in order, and the serial each was given when it was added. A serial is
    // never given twice, so a token removed and lexed again gets a new one.
    FSlashTokens: array of Integer;
    FSlashSerials: array of Integer;
    FSlashTokenCount: Integer;
    FNextSlashSerial: Integer;
    // The closing brackets that pair with none of their kind
    // (NoteUnpairedClose), and what NoteStray notes.
    FUnpairedCloses: TGocciaTokenIndices;
    FStrays: TGocciaTokenIndices;
    // By the index of a group's closing token, the levels of nesting recorded
    // with the group where the token says DEEP_LEVELS. The number has to be
    // exact: each group around it adds its own level to it.
    FDeepLevels: array of Word;
    // The groups recorded last as never closed (RecordUnclosedGroup): a number
    // for them, from 1, how many tokens their scan read, and TruncationStamp
    // then.
    FUnclosedRun: Integer;
    FUnclosedSeen: Integer;
    FUnclosedStamp: Integer;
    FKeepsReadings: Boolean;
    procedure DeleteTokens(const AKeep, ACount: Integer);
    procedure NoteTruncation(const AKept: Integer);
    procedure NoteSlashToken(const AType: TGocciaTokenType); inline;
    function GetItem(const AIndex: Integer): TGocciaToken;
    function NewSlot: TGocciaToken; inline;
    function FindTemplate(const AToken: TGocciaToken): PGocciaTemplateTokenValue;
    procedure ReleaseTemplate(const AToken: TGocciaToken);
  public
    // ACoordinates: the source every token of this list comes from. The
    // list does not own them.
    constructor Create(const ACoordinates: TGocciaSourceCoordinates);
    destructor Destroy; override;
    function Add(const AType: TGocciaTokenType; const ALexeme: string;
      const AStartOffset, AEndOffset: Integer;
      const AContainsEscape: Boolean = False): TGocciaToken;
    function AddTemplate(const AType: TGocciaTokenType;
      const ACooked, ARaw: string; const ACookedValid: Boolean;
      const AStartOffset, AEndOffset: Integer): TGocciaToken;
    // A list over the same source, with no token.
    function CreateEmptyCopy: TGocciaTokenList;
    // Adds a token of another list over the same source: its type, text,
    // offsets and whether it holds an escape, not a template's value.
    procedure AddCopy(const AToken: TGocciaToken);
    // The value of the template token AToken for a reader that asks for some
    // of the list's template tokens in source order. ANext, 0 at first, is
    // where the search goes on, so all of them together cost one walk of the
    // table; TGocciaTokenRec.TemplateValue searches from its end each time.
    function TemplateValueInOrder(const AToken: TGocciaToken;
      var ANext: Integer): TGocciaTemplateTokenValue;
    // Only the last token can be deleted.
    procedure Delete(const AIndex: Integer);
    // Deletes the tokens from index ACount on, as one truncation.
    procedure Truncate(const ACount: Integer);
    procedure Clear;
    // Clear, keeping the token storage for the next tokens
    procedure Reset;
    // Records that the bracket at AOpenIndex opens a group that the bracket
    // at ACloseIndex closes, with every bracket between them paired inside
    // it. A scan that passes the group again can step from one to the other
    // (GroupClose). The parser also records a '<<' in a type with the '>'
    // that closes its function type's type parameters, which pairs no
    // brackets: the record there says that the '<<' opens two lists. ALevels
    // is how many levels of nesting reading the group went down in it.
    procedure RecordGroup(const AOpenIndex, ACloseIndex: Integer;
      const ALevels: Integer = 0); overload;
    // The same by a scan that says how it read the group (GROUP_*) and how
    // many levels of nesting it went down in it. A group recorded with one of
    // GROUP_READ_ONLY is for ReadGroupClose alone.
    procedure RecordGroup(const AOpenIndex, ACloseIndex: Integer;
      const ADetail: Byte; const ALevels: Integer); overload;
    // The index of the bracket that closes the group the bracket at
    // AOpenIndex opens, as RecordGroup recorded it, or -1 when no record
    // holds for the tokens the list has now. Tokens only go from the end
    // and a deleted slot is zeroed, so a record holds while the closing
    // token still points back at the opening one: deleting the closer, or
    // any token before it, deletes the closer too.
    function GroupClose(const AOpenIndex: Integer): Integer; inline;
    // The same for every group a scan recorded, with how that scan read it
    // and how many levels it went down, the closing bracket
    // possibly among the parked tokens.
    function ReadGroupClose(const AOpenIndex: Integer; out ADetail: Byte;
      out ALevels: Integer): Integer;
    // Records that no token of the list closes the group the bracket at
    // AOpenIndex opens: a scan, with ADetail and ALevels as in RecordGroup,
    // read from it to the last token, which is the end of the source or the
    // last before one that does not scan.
    procedure RecordUnclosedGroup(const AOpenIndex: Integer;
      const ADetail: Byte; const ALevels: Integer);
    // Whether such a record holds for the group, and how many tokens the scan
    // read.
    function UnclosedGroup(const AOpenIndex: Integer; out ADetail: Byte;
      out ALevels, ASeen: Integer): Boolean;
    // Notes that the closing bracket at AIndex is not of the kind of the last
    // bracket open before it.
    procedure NoteUnpairedClose(const AIndex: Integer);
    // The first such closing bracket after AIndex that was noted, or -1.
    function UnpairedCloseAfter(const AIndex: Integer): Integer;
    // Notes that the token at AIndex is a closing bracket with no bracket open
    // before it in the template substitution it stands in, or the head of a
    // template in whose substitutions the brackets do not pair up, or were not
    // read by their kinds. The groups around the template are recorded all the
    // same: a scan of an expression passes a template as one.
    procedure NoteStray(const AIndex: Integer);
    // Whether such a token stands between AFrom and ATo: a reader that pairs
    // the brackets of a template's substitutions too has to meet it.
    function HasStray(const AFrom, ATo: Integer): Boolean;
    // Takes the tokens from index ACount on off the list and keeps them
    // parked.
    procedure Park(const ACount: Integer);
    // Puts the parked tokens below index ACount back.
    procedure Unpark(const ACount: Integer);
    // Deletes the parked tokens.
    procedure DeleteParked;
    // Says that the token at AIndex is not the one a reader saw there before
    // (KeptSince).
    procedure NoteChanged(const AIndex: Integer);
    // Says that the scan that added the last token raised an error.
    procedure NoteScanFailed;
    // One past the last token, parked ones included.
    function StoredCount: Integer; inline;
    // The next token Unpark would put back, or nil.
    function NextParked: TGocciaToken; inline;
    // Gives the token at AIndex another type, text and end: a '>' split off a
    // longer operator, or that operator again.
    procedure Reshape(const AIndex: Integer; const AType: TGocciaTokenType;
      const ALexeme: string; const AEndOffset: Integer;
      const ASplitOperator: Boolean = False);
    // The fewest tokens any truncation after the one numbered AStamp kept
    // (Delete, Truncate, Reset, Clear), or High(Integer) when none came
    // after it. A reader that saw the first N tokens when TruncationStamp
    // was AStamp sees the same tokens while KeptSince(AStamp) >= N: a token
    // is replaced only after a truncation removed it. Reshape, which only the
    // look-ahead lexer calls, changes how an operator such as '>=' is stored,
    // not what a reader that asks for whole operators is told.
    function KeptSince(const AStamp: Integer): Integer;
    property TruncationStamp: Integer read FTruncationStamp;
    // The number of times tokens were taken off the end, parked or deleted.
    property RemovalStamp: Integer read FRemovalStamp;
    // Whether the list keeps, and answers with, the records that only a scan
    // in the state of the one that made them may use: the groups with one of
    // GROUP_READ_ONLY and those never closed. True at first.
    property KeepsReadings: Boolean read FKeepsReadings write FKeepsReadings;
    // The `/`, `/=` and regular expression tokens after AAfter and before
    // ABefore: the tokens a scan lexes under the goal it guesses from the
    // token before. Every other token reads the same for each reader (the
    // part of a template after a substitution is lexed only under the
    // template-tail goal). Tokens are removed from the end only, so two runs
    // with the same first and last serial hold the same tokens, and so do all
    // the tokens before the last of them.
    function SlashRun(const AAfter, ABefore: Integer): TGocciaSlashRun;
    // Whether a template token, one with no substitution included, stands at
    // or after AIndex.
    function HasTemplateFrom(const AIndex: Integer): Boolean;
    // Unchecked: AIndex must be below Count.
    function At(const AIndex: Integer): TGocciaToken; inline;
    property Count: Integer read FCount;
    property Items[const AIndex: Integer]: TGocciaToken read GetItem; default;
  end;

// Whether a line terminator stands in the source between the end of ABefore
// and the start of AAfter, inside a comment too: what ABefore.EndLine <
// AAfter.StartLine says, from the characters between the two tokens rather
// than from either token's line. The tokens are of one list.
function LineTerminatorBetween(const ABefore, AAfter: TGocciaToken): Boolean;

implementation

uses
  Classes,
  SysUtils;

// Lists by FOwner slot. A slot is taken when a list is created and given back
// when it is destroyed; tokens only read their own list's entry, which does
// not change while the list lives.
var
  GTokenLists: array[1..65535] of TGocciaTokenList;
  GTokenListsLock: TRTLCriticalSection;
  GTokenListsNext: Integer = 1;

constructor TGocciaTokenList.Create(const ACoordinates: TGocciaSourceCoordinates);
var
  I, Slot: Integer;
begin
  inherited Create;
  FCoordinates := ACoordinates;
  FKeepsReadings := True;
  Slot := 0;
  EnterCriticalSection(GTokenListsLock);
  try
    for I := 0 to High(GTokenLists) - 1 do
    begin
      if GTokenLists[GTokenListsNext] = nil then
      begin
        Slot := GTokenListsNext;
        GTokenLists[Slot] := Self;
      end;
      if GTokenListsNext = High(GTokenLists) then
        GTokenListsNext := 1
      else
        Inc(GTokenListsNext);
      if Slot <> 0 then
        Break;
    end;
  finally
    LeaveCriticalSection(GTokenListsLock);
  end;
  if Slot = 0 then
    raise EListError.Create('Too many token lists alive at once');
  FOwner := Slot;
end;

destructor TGocciaTokenList.Destroy;
begin
  Clear;
  if FOwner <> 0 then
  begin
    EnterCriticalSection(GTokenListsLock);
    GTokenLists[FOwner] := nil;
    LeaveCriticalSection(GTokenListsLock);
  end;
  inherited Destroy;
end;

function TGocciaTokenList.At(const AIndex: Integer): TGocciaToken;
begin
  Result := PGocciaTokenRec(PByte(FChunks[AIndex shr TOKEN_CHUNK_BITS]) +
    (AIndex and (TOKEN_CHUNK - 1)) * SizeOf(TGocciaTokenRec));
end;

function TGocciaTokenList.NewSlot: TGocciaToken;
var
  Chunk: Integer;
begin
  if FStored > FCount then
    DeleteParked;
  Chunk := FCount shr TOKEN_CHUNK_BITS;
  if Chunk >= Length(FChunks) then
  begin
    SetLength(FChunks, Chunk + 1);
    FChunks[Chunk] := AllocMem(TOKEN_CHUNK * SizeOf(TGocciaTokenRec));
  end;
  // AllocMem zero-filled the chunk and Delete leaves a slot zeroed: an empty
  // string is the record's empty state.
  Result := At(FCount);
  Result^.FOwner := FOwner;
  Inc(FCount);
end;

// Called by Add and AddTemplate once the token at FCount - 1 has its type.
procedure TGocciaTokenList.NoteSlashToken(const AType: TGocciaTokenType);
begin
  if not (AType in [gttSlash, gttSlashAssign, gttRegex]) then
    Exit;
  if FSlashTokenCount = Length(FSlashTokens) then
  begin
    SetLength(FSlashTokens, FSlashTokenCount * 2 + SLASH_TOKENS_GROWTH);
    SetLength(FSlashSerials, Length(FSlashTokens));
  end;
  FSlashTokens[FSlashTokenCount] := FCount - 1;
  FSlashSerials[FSlashTokenCount] := FNextSlashSerial;
  Inc(FNextSlashSerial);
  Inc(FSlashTokenCount);
end;

function TGocciaTokenList.SlashRun(const AAfter,
  ABefore: Integer): TGocciaSlashRun;

  // The position in FSlashTokens of the first noted index above AIndex.
  function FirstAbove(const AIndex: Integer): Integer;
  var
    Low, High, Middle: Integer;
  begin
    Low := 0;
    High := FSlashTokenCount;
    while Low < High do
    begin
      Middle := (Low + High) div 2;
      if FSlashTokens[Middle] <= AIndex then
        Low := Middle + 1
      else
        High := Middle;
    end;
    Result := Low;
  end;

var
  FirstAt, EndAt: Integer;
begin
  FirstAt := FirstAbove(AAfter);
  EndAt := FirstAbove(ABefore - 1);
  Result.Count := EndAt - FirstAt;
  if Result.Count <= 0 then
  begin
    Result.Count := 0;
    Result.First := -1;
    Result.Last := -1;
    Exit;
  end;
  Result.First := FSlashSerials[FirstAt];
  Result.Last := FSlashSerials[EndAt - 1];
end;

function TGocciaTokenList.HasTemplateFrom(const AIndex: Integer): Boolean;
begin
  Result := (AIndex < FCount) and (Length(FTemplateTokens) > 0) and
    (FTemplateTokens[High(FTemplateTokens)]^.FStartOffset >=
     At(AIndex)^.FStartOffset);
end;

function TGocciaTokenList.Add(const AType: TGocciaTokenType;
  const ALexeme: string; const AStartOffset, AEndOffset: Integer;
  const AContainsEscape: Boolean): TGocciaToken;
begin
  Result := NewSlot;
  Result^.FType := AType;
  NoteSlashToken(AType);
  Result^.FLexeme := ALexeme;
  Result^.FStartOffset := AStartOffset;
  Result^.FEndOffset := AEndOffset;
  Result^.FDetail := Ord(AContainsEscape) * TOKEN_HAS_ESCAPE;
end;

function TGocciaTokenList.AddTemplate(const AType: TGocciaTokenType;
  const ACooked, ARaw: string; const ACookedValid: Boolean;
  const AStartOffset, AEndOffset: Integer): TGocciaToken;
var
  V: PGocciaTemplateTokenValue;
  N: Integer;
begin
  Result := NewSlot;
  Result^.FType := AType;
  NoteSlashToken(AType);
  Result^.FStartOffset := AStartOffset;
  Result^.FEndOffset := AEndOffset;
  New(V);
  V^.Cooked := ACooked;
  V^.Raw := ARaw;
  V^.CookedValid := ACookedValid;
  N := Length(FTemplateTokens);
  SetLength(FTemplateTokens, N + 1);
  SetLength(FTemplateValues, N + 1);
  FTemplateTokens[N] := Result;
  FTemplateValues[N] := V;
end;

// Template tokens are added in source order, so the table is sorted by
// address within a chunk but not across chunks: search from the end, where
// the parser almost always looks.
function TGocciaTokenList.FindTemplate(const AToken: TGocciaToken): PGocciaTemplateTokenValue;
var
  I: Integer;
begin
  for I := High(FTemplateTokens) downto 0 do
    if FTemplateTokens[I] = AToken then
      Exit(FTemplateValues[I]);
  Result := nil;
end;

function TGocciaTokenList.CreateEmptyCopy: TGocciaTokenList;
begin
  Result := TGocciaTokenList.Create(FCoordinates);
end;

procedure TGocciaTokenList.AddCopy(const AToken: TGocciaToken);
begin
  Add(AToken.TokenType, AToken.Lexeme, AToken.StartOffset, AToken.EndOffset,
    AToken.ContainsEscape);
end;

function TGocciaTokenList.TemplateValueInOrder(const AToken: TGocciaToken;
  var ANext: Integer): TGocciaTemplateTokenValue;
begin
  while (ANext <= High(FTemplateTokens)) and
    (FTemplateTokens[ANext] <> AToken) do
    Inc(ANext);
  if ANext <= High(FTemplateTokens) then
    Result := FTemplateValues[ANext]^
  else
  begin
    Result.Cooked := '';
    Result.Raw := '';
    Result.CookedValid := False;
  end;
end;

procedure TGocciaTokenList.ReleaseTemplate(const AToken: TGocciaToken);
var
  N: Integer;
begin
  N := High(FTemplateTokens);
  if (N >= 0) and (FTemplateTokens[N] = AToken) then
  begin
    Dispose(FTemplateValues[N]);
    SetLength(FTemplateTokens, N);
    SetLength(FTemplateValues, N);
  end;
end;

procedure TGocciaTokenList.Delete(const AIndex: Integer);
begin
  if AIndex <> FCount - 1 then
    raise EListError.CreateFmt('TGocciaTokenList.Delete: only the last token (%d) can be deleted, not %d',
      [FCount - 1, AIndex]);
  Truncate(AIndex);
end;

procedure TGocciaTokenList.Truncate(const ACount: Integer);
var
  Keep: Integer;
begin
  Keep := ACount;
  if Keep < 0 then
    Keep := 0;
  if Keep >= FCount then
    Exit;
  DeleteTokens(Keep, StoredCount);
  FCount := Keep;
  FStored := 0;
  NoteTruncation(FCount);
end;

// Zeroes the slots of the tokens from index AKeep up to ACount, the last ones
// stored.
procedure TGocciaTokenList.DeleteTokens(const AKeep, ACount: Integer);
var
  I: Integer;
  T: TGocciaToken;
begin
  for I := ACount - 1 downto AKeep do
  begin
    T := At(I);
    if (FSlashTokenCount > 0) and
       (FSlashTokens[FSlashTokenCount - 1] = I) then
      Dec(FSlashTokenCount);
    FUnpairedCloses.RemoveFrom(I);
    FStrays.RemoveFrom(I);
    ReleaseTemplate(T);
    T^.FLexeme := '';
    FillChar(T^, SizeOf(TGocciaTokenRec), 0);
  end;
end;

procedure TGocciaTokenList.Park(const ACount: Integer);
begin
  if (ACount < 0) or (ACount >= FCount) then
    Exit;
  if FStored < FCount then
    FStored := FCount;
  FCount := ACount;
  Inc(FRemovalStamp);
end;

procedure TGocciaTokenList.Unpark(const ACount: Integer);
begin
  if (ACount <= FCount) or (ACount > FStored) then
    Exit;
  FCount := ACount;
  if FCount = FStored then
    FStored := 0;
end;

procedure TGocciaTokenList.DeleteParked;
begin
  if FStored <= FCount then
    Exit;
  DeleteTokens(FCount, FStored);
  FStored := 0;
  NoteTruncation(FCount);
end;

procedure TGocciaTokenList.NoteChanged(const AIndex: Integer);
begin
  NoteTruncation(AIndex);
end;

procedure TGocciaTokenList.NoteScanFailed;
var
  T: TGocciaToken;
begin
  T := At(FCount - 1);
  T^.FDetail := T^.FDetail or TOKEN_SCAN_FAILED;
end;

function TGocciaTokenList.StoredCount: Integer;
begin
  if FStored > FCount then
    Result := FStored
  else
    Result := FCount;
end;

function TGocciaTokenList.NextParked: TGocciaToken;
begin
  if FStored > FCount then
    Result := At(FCount)
  else
    Result := nil;
end;

procedure TGocciaTokenList.Reshape(const AIndex: Integer;
  const AType: TGocciaTokenType; const ALexeme: string;
  const AEndOffset: Integer; const ASplitOperator: Boolean);
var
  T: TGocciaToken;
begin
  T := At(AIndex);
  T^.FType := AType;
  T^.FDetail := Ord(ASplitOperator) * TOKEN_SPLIT_OPERATOR;
  T^.FLexeme := ALexeme;
  T^.FEndOffset := AEndOffset;
end;

procedure TGocciaTokenList.NoteTruncation(const AKept: Integer);
begin
  Inc(FTruncationStamp);
  Inc(FRemovalStamp);
  // An earlier truncation that kept at least as many tokens answers no query
  // this one does not answer with fewer.
  while (FTruncationCount > 0) and
        (FTruncations[FTruncationCount - 1].Kept >= AKept) do
    Dec(FTruncationCount);
  if FTruncationCount = Length(FTruncations) then
    SetLength(FTruncations, FTruncationCount * 2 + 8);
  FTruncations[FTruncationCount].Stamp := FTruncationStamp;
  FTruncations[FTruncationCount].Kept := AKept;
  Inc(FTruncationCount);
end;

function TGocciaTokenList.KeptSince(const AStamp: Integer): Integer;
var
  Low, High, Middle: Integer;
begin
  // The first kept truncation numbered after AStamp kept the fewest tokens of
  // all those after it.
  Low := 0;
  High := FTruncationCount;
  while Low < High do
  begin
    Middle := (Low + High) div 2;
    if FTruncations[Middle].Stamp > AStamp then
      High := Middle
    else
      Low := Middle + 1;
  end;
  if Low < FTruncationCount then
    Result := FTruncations[Low].Kept
  else
    Result := System.High(Integer);
end;

procedure TGocciaTokenList.Clear;
var
  I: Integer;
begin
  // The chunks go too, so a slot needs no zeroing: only its string is
  // released.
  for I := 0 to StoredCount - 1 do
    At(I)^.FLexeme := '';
  FCount := 0;
  FStored := 0;
  NoteTruncation(0);
  FSlashTokenCount := 0;
  FUnpairedCloses.Clear;
  FStrays.Clear;
  for I := 0 to High(FTemplateValues) do
    Dispose(FTemplateValues[I]);
  FTemplateTokens := nil;
  FTemplateValues := nil;
  for I := 0 to High(FChunks) do
    FreeMem(FChunks[I]);
  FChunks := nil;
  FDeepLevels := nil;
end;

procedure TGocciaTokenList.Reset;
var
  I: Integer;
begin
  // A slot is zeroed for reuse, as Delete leaves it (see NewSlot).
  for I := 0 to StoredCount - 1 do
  begin
    At(I)^.FLexeme := '';
    FillChar(At(I)^, SizeOf(TGocciaTokenRec), 0);
  end;
  FCount := 0;
  FStored := 0;
  NoteTruncation(0);
  FSlashTokenCount := 0;
  FUnpairedCloses.Clear;
  FStrays.Clear;
  for I := 0 to High(FTemplateValues) do
    Dispose(FTemplateValues[I]);
  FTemplateTokens := nil;
  FTemplateValues := nil;
end;

const
  DEEP_LEVELS = 127;

procedure TGocciaTokenList.RecordGroup(const AOpenIndex, ACloseIndex: Integer;
  const ALevels: Integer);
begin
  // A record that already pairs the two says more of how the group was read.
  if (GroupClose(AOpenIndex) <> ACloseIndex) or (ACloseIndex < 0) then
    RecordGroup(AOpenIndex, ACloseIndex, 0, ALevels);
end;

procedure TGocciaTokenList.RecordGroup(const AOpenIndex, ACloseIndex: Integer;
  const ADetail: Byte; const ALevels: Integer);
var
  T: TGocciaToken;
begin
  if (AOpenIndex < 0) or (ACloseIndex <= AOpenIndex) or
     (ACloseIndex >= FCount) or (ALevels > High(Word)) or
     (not FKeepsReadings and (ADetail and GROUP_READ_ONLY <> 0)) then
    Exit;
  T := At(AOpenIndex);
  T^.FGroupPartner := ACloseIndex + 1;
  T^.FDetail := (T^.FDetail and TOKEN_HAS_ESCAPE) or ADetail;
  T := At(ACloseIndex);
  T^.FGroupPartner := AOpenIndex + 1;
  if ALevels < DEEP_LEVELS then
    T^.FDetail := (T^.FDetail and TOKEN_HAS_ESCAPE) or (ALevels shl LEVELS_SHIFT)
  else
  begin
    T^.FDetail := (T^.FDetail and TOKEN_HAS_ESCAPE) or (DEEP_LEVELS shl LEVELS_SHIFT);
    if ACloseIndex >= Length(FDeepLevels) then
      SetLength(FDeepLevels, ACloseIndex + ACloseIndex div 2 + 1);
    FDeepLevels[ACloseIndex] := ALevels;
  end;
end;

const
  // One more than the most levels a record of an unclosed group holds.
  UNCLOSED_LEVELS = 2048;

// FGroupPartner is then the number of the groups recorded with this one and
// the levels, both in one number below zero.
procedure TGocciaTokenList.RecordUnclosedGroup(const AOpenIndex: Integer;
  const ADetail: Byte; const ALevels: Integer);
const
  MAX_UNCLOSED_RUN = High(Integer) div UNCLOSED_LEVELS - 1;
var
  T: TGocciaToken;
begin
  if (AOpenIndex < 0) or (AOpenIndex >= FCount) or
     (ALevels >= UNCLOSED_LEVELS) or not FKeepsReadings then
    Exit;
  if (FUnclosedSeen <> FCount) or
     (KeptSince(FUnclosedStamp) < FUnclosedSeen) then
  begin
    if FUnclosedRun = MAX_UNCLOSED_RUN then
      Exit;
    Inc(FUnclosedRun);
    FUnclosedSeen := FCount;
    FUnclosedStamp := FTruncationStamp;
  end;
  T := At(AOpenIndex);
  T^.FGroupPartner := -(FUnclosedRun * UNCLOSED_LEVELS + ALevels);
  T^.FDetail := (T^.FDetail and TOKEN_HAS_ESCAPE) or ADetail;
end;

function TGocciaTokenList.UnclosedGroup(const AOpenIndex: Integer;
  out ADetail: Byte; out ALevels, ASeen: Integer): Boolean;
var
  T: TGocciaToken;
begin
  Result := False;
  ADetail := 0;
  ALevels := 0;
  ASeen := FUnclosedSeen;
  if (AOpenIndex < 0) or (AOpenIndex >= FCount) or not FKeepsReadings then
    Exit;
  T := At(AOpenIndex);
  Result := (T^.FGroupPartner < 0) and
    (-T^.FGroupPartner div UNCLOSED_LEVELS = FUnclosedRun) and
    (KeptSince(FUnclosedStamp) >= FUnclosedSeen);
  if not Result then
    Exit;
  ADetail := T^.FDetail and not TOKEN_HAS_ESCAPE;
  ALevels := -T^.FGroupPartner mod UNCLOSED_LEVELS;
end;

procedure TGocciaTokenIndices.Add(const AIndex: Integer);
const
  FIRST_INDICES = 8;
var
  Place, I: Integer;
begin
  Place := PlaceAfter(AIndex);
  if (Place > 0) and (FItems[Place - 1] = AIndex) then
    Exit;
  if FCount = Length(FItems) then
    SetLength(FItems, FCount * 2 + FIRST_INDICES);
  for I := FCount downto Place + 1 do
    FItems[I] := FItems[I - 1];
  FItems[Place] := AIndex;
  Inc(FCount);
end;

procedure TGocciaTokenIndices.Remove(const AIndex: Integer);
var
  Place, I: Integer;
begin
  Place := PlaceAfter(AIndex) - 1;
  if (Place < 0) or (FItems[Place] <> AIndex) then
    Exit;
  Dec(FCount);
  for I := Place to FCount - 1 do
    FItems[I] := FItems[I + 1];
end;

procedure TGocciaTokenIndices.RemoveFrom(const AIndex: Integer);
begin
  if (FCount > 0) and (FItems[FCount - 1] >= AIndex) then
    FCount := PlaceAfter(AIndex - 1);
end;

procedure TGocciaTokenIndices.Clear;
begin
  FCount := 0;
end;

function TGocciaTokenIndices.PlaceAfter(const AIndex: Integer): Integer;
var
  High, Middle: Integer;
begin
  Result := 0;
  High := FCount;
  while Result < High do
  begin
    Middle := (Result + High) div 2;
    if FItems[Middle] > AIndex then
      High := Middle
    else
      Result := Middle + 1;
  end;
end;

function TGocciaTokenIndices.FirstAfter(const AIndex: Integer): Integer;
var
  Place: Integer;
begin
  Place := PlaceAfter(AIndex);
  if Place < FCount then
    Result := FItems[Place]
  else
    Result := -1;
end;

function TGocciaTokenIndices.Has(const AIndex: Integer): Boolean;
begin
  Result := FirstAfter(AIndex - 1) = AIndex;
end;

procedure TGocciaTokenList.NoteUnpairedClose(const AIndex: Integer);
begin
  FUnpairedCloses.Add(AIndex);
end;

procedure TGocciaTokenList.NoteStray(const AIndex: Integer);
begin
  FStrays.Add(AIndex);
end;

function TGocciaTokenList.UnpairedCloseAfter(const AIndex: Integer): Integer;
begin
  Result := FUnpairedCloses.FirstAfter(AIndex);
end;

function TGocciaTokenList.HasStray(const AFrom, ATo: Integer): Boolean;
var
  Stray: Integer;
begin
  Stray := FStrays.FirstAfter(AFrom);
  Result := (Stray >= 0) and (Stray < ATo);
end;

function TGocciaTokenList.GroupClose(const AOpenIndex: Integer): Integer;
var
  CloseIndex: Integer;
  T: TGocciaToken;
begin
  Result := -1;
  if (AOpenIndex < 0) or (AOpenIndex >= FCount) then
    Exit;
  T := At(AOpenIndex);
  CloseIndex := T^.FGroupPartner - 1;
  // A slot written since the record was made starts zeroed and points back
  // at nothing; a later record for the same closer rewrites both ends.
  if (CloseIndex > AOpenIndex) and (CloseIndex < FCount) and
     (T^.FDetail and GROUP_READ_ONLY = 0) and
     (At(CloseIndex)^.FGroupPartner = AOpenIndex + 1) then
    Result := CloseIndex;
end;

function TGocciaTokenList.ReadGroupClose(const AOpenIndex: Integer;
  out ADetail: Byte; out ALevels: Integer): Integer;
var
  CloseIndex: Integer;
  T: TGocciaToken;
begin
  Result := -1;
  ADetail := 0;
  ALevels := 0;
  if (AOpenIndex < 0) or (AOpenIndex >= FCount) then
    Exit;
  T := At(AOpenIndex);
  CloseIndex := T^.FGroupPartner - 1;
  if (CloseIndex > AOpenIndex) and (CloseIndex < StoredCount) and
     (At(CloseIndex)^.FGroupPartner = AOpenIndex + 1) and
     (FKeepsReadings or (T^.FDetail and GROUP_READ_ONLY = 0)) then
  begin
    ADetail := T^.FDetail and not TOKEN_HAS_ESCAPE;
    ALevels := At(CloseIndex)^.FDetail shr LEVELS_SHIFT;
    if ALevels = DEEP_LEVELS then
      ALevels := FDeepLevels[CloseIndex];
    Result := CloseIndex;
  end;
end;

function TGocciaTokenList.GetItem(const AIndex: Integer): TGocciaToken;
begin
  if (AIndex < 0) or (AIndex >= FCount) then
    raise EListError.CreateFmt('Token index %d out of bounds (%d tokens)', [AIndex, FCount]);
  Result := At(AIndex);
end;

function LineTerminatorBetween(const ABefore, AAfter: TGocciaToken): Boolean;
var
  Coordinates: TGocciaSourceCoordinates;
  Chars: PChar;
  Index, Last: Integer;
begin
  Coordinates := GTokenLists[ABefore.FOwner].FCoordinates;
  if (ABefore.FOwner <> AAfter.FOwner) or not Assigned(Coordinates) or
     (AAfter.FStartOffset < ABefore.FEndOffset) then
    Exit(ABefore.EndLine < AAfter.StartLine);
  // The coordinates count a line at each #10, #13, U+2028 and U+2029, a #13
  // before a #10 with it: one of them from ABefore's last character, which
  // EndLine names the line of, up to AAfter puts AAfter on a later line.
  Chars := PChar(Pointer(Coordinates.Text));
  Last := AAfter.FStartOffset;
  if Last > Length(Coordinates.Text) then
    Last := Length(Coordinates.Text);
  Index := ABefore.FEndOffset;
  if Index > ABefore.FStartOffset then
    Dec(Index);
  if Index < 0 then
    Index := 0;
  while Index < Last do
  begin
    case Chars[Index] of
      #10, #13, #$2028, #$2029:
        Exit(True);
    end;
    Inc(Index);
  end;
  Result := False;
end;

function TGocciaTokenRec.GetContainsEscape: Boolean;
begin
  Result := FDetail and TOKEN_HAS_ESCAPE <> 0;
end;

function TGocciaTokenRec.GetSplitOperator: Boolean;
begin
  Result := (FType = gttGreater) and (FDetail and TOKEN_SPLIT_OPERATOR <> 0);
end;

function TGocciaTokenRec.GetScanFailed: Boolean;
begin
  Result := (FType in [gttNumber, gttBigInt]) and
    (FDetail and TOKEN_SCAN_FAILED <> 0);
end;

function TGocciaTokenRec.GetSpan: TGocciaSourceSpan;
begin
  Result := TGocciaSourceSpan.InSource(GTokenLists[FOwner].FCoordinates,
    FStartOffset, FEndOffset);
end;

function TGocciaTokenRec.GetTemplateValue: TGocciaTemplateTokenValue;
var
  V: PGocciaTemplateTokenValue;
begin
  V := GTokenLists[FOwner].FindTemplate(@Self);
  if Assigned(V) then
    Result := V^
  else
  begin
    Result.Cooked := '';
    Result.Raw := '';
    Result.CookedValid := False;
  end;
end;

function TGocciaTokenRec.GetEndLine: Integer;
begin
  Result := GetSpan.EndLine;
end;

function TGocciaTokenRec.GetStartLine: Integer;
begin
  Result := GetSpan.StartLine;
end;

function TGocciaTokenRec.GetColumn: Integer;
begin
  Result := GetSpan.StartColumn;
end;

function TGocciaTokenRec.GetEndColumn: Integer;
begin
  Result := GetSpan.EndColumn;
end;

initialization
  InitCriticalSection(GTokenListsLock);

finalization
  DoneCriticalSection(GTokenListsLock);

end.
