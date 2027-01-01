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
    FContainsEscape: Boolean;
    FOwner: Word;
    // For a bracket of a group the list knows to be closed (RecordGroup),
    // the index of the bracket at its other end plus one; 0 when none. A '<<'
    // in a type can carry a record too, though it is no bracket of one group:
    // it is paired with the '>' that closes the type parameters of the generic
    // function type it opens with the type arguments (`Array<<T>(x: T) => T>`),
    // as the stored answer of the look-ahead that read that head
    // (TGocciaParser.ReadsGenericFunctionTypeHead). Nothing steps over a group
    // from a '<<' (SkipToRecordedGroupClose steps only from '(', '[' and '{').
    // On a 64-bit target the field fills the record's padding, so a token stays
    // 24 bytes; on a 32-bit one it adds 4. In the closing bracket it is negative
    // once every bracket inside the group is known to pair too (NotePairedGroup).
    FGroupPartner: Integer;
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
    property ContainsEscape: Boolean read FContainsEscape;
    property TemplateValue: TGocciaTemplateTokenValue read GetTemplateValue;
  end;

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

  // The lexer's tokens in source order. Tokens are only ever removed from the
  // end (a lexer checkpoint rewinds), so token I lives in chunk I div
  // TOKEN_CHUNK at I mod TOKEN_CHUNK.
  TGocciaTokenList = class
  private const
    TOKEN_CHUNK_BITS = 12;
    TOKEN_CHUNK = 1 shl TOKEN_CHUNK_BITS;
    // How many more slots FSlashTokens takes than twice its length.
    SLASH_TOKENS_GROWTH = 16;
    SUBSTITUTION_ENDS_GROWTH = 16;
  private
    FCount: Integer;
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
    FTruncations: array of TGocciaTokenTruncation;
    FTruncationCount: Integer;
    // The indices of the `/`, `/=` and regular expression tokens (SlashRun),
    // in order, and the serial each was given when it was added. A serial is
    // never given twice, so a token removed and lexed again gets a new one.
    FSlashTokens: array of Integer;
    FSlashSerials: array of Integer;
    FSlashTokenCount: Integer;
    FNextSlashSerial: Integer;
    // The indices, in order, of the tokens that can end a template's
    // substitution (ClosesSubstitutionFrom): the tail of each template, and
    // each '}' lexed while a template token stood before it.
    FSubstitutionEnds: array of Integer;
    FSubstitutionEndCount: Integer;
    procedure NoteTruncation(const AKept: Integer);
    procedure NoteSlashToken(const AType: TGocciaTokenType); inline;
    procedure NoteSubstitutionEnd;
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
    // at ACloseIndex closes, as the scan that read the group paired them. A
    // scan that passes the group again can step from one to the other
    // (GroupClose). A closer in a template's substitution that closes nothing
    // (`${)}`) does not keep the groups around it from being recorded: the
    // program is refused when the template is parsed. The parser also records a '<<' in a type with the '>'
    // that closes its function type's type parameters, which pairs no
    // brackets: the record there says that the '<<' opens two lists.
    procedure RecordGroup(const AOpenIndex, ACloseIndex: Integer); inline;
    // The index of the bracket that closes the group the bracket at
    // AOpenIndex opens, as RecordGroup recorded it, or -1 when no record
    // holds for the tokens the list has now. Tokens only go from the end
    // and a deleted slot is zeroed, so a record holds while the closing
    // token still points back at the opening one: deleting the closer, or
    // any token before it, deletes the closer too.
    function GroupClose(const AOpenIndex: Integer): Integer; inline;
    // Notes that every bracket inside the recorded group from AOpenIndex to
    // ACloseIndex pairs, a template's substitutions included. Without a record
    // of that group it notes nothing.
    procedure NotePairedGroup(const AOpenIndex, ACloseIndex: Integer); inline;
    // GroupClose, but -1 also for a group that NotePairedGroup did not name.
    function PairedGroupClose(const AOpenIndex: Integer): Integer; inline;
    // The fewest tokens any truncation after the one numbered AStamp kept
    // (Delete, Truncate, Reset, Clear), or High(Integer) when none came
    // after it. A reader that saw the first N tokens when TruncationStamp
    // was AStamp sees the same tokens while KeptSince(AStamp) >= N: a token
    // is only ever replaced after a truncation removed it.
    function KeptSince(const AStamp: Integer): Integer;
    property TruncationStamp: Integer read FTruncationStamp;
    // The `/`, `/=` and regular expression tokens after AAfter and before
    // ABefore: the tokens a scan lexes under the goal its own reading gives
    // them (ScanGoal in Goccia.Parser). Every other token reads the same for
    // each reader (the part of a template after a substitution is lexed only
    // under the template-tail goal). Tokens are removed from the end only, so
    // two runs with the same first and last serial hold the same tokens, and so
    // do all the tokens before the last of them.
    function SlashRun(const AAfter, ABefore: Integer): TGocciaSlashRun;
    // Whether a '}' or a template's tail stands after a token at or after
    // AIndex that opens a template's substitution. A nest asks this at every
    // level, so it goes over no token between the two.
    function ClosesSubstitutionFrom(const AIndex: Integer): Boolean;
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

procedure TGocciaTokenList.NoteSubstitutionEnd;
begin
  if FSubstitutionEndCount = Length(FSubstitutionEnds) then
    SetLength(FSubstitutionEnds,
      FSubstitutionEndCount * 2 + SUBSTITUTION_ENDS_GROWTH);
  FSubstitutionEnds[FSubstitutionEndCount] := FCount - 1;
  Inc(FSubstitutionEndCount);
end;

function TGocciaTokenList.ClosesSubstitutionFrom(
  const AIndex: Integer): Boolean;
var
  Low, Above, Middle, Start, LastEnd: Integer;
begin
  if (FSubstitutionEndCount = 0) or
     (FSubstitutionEnds[FSubstitutionEndCount - 1] <= AIndex) then
    Exit(False);
  Start := At(AIndex)^.FStartOffset;
  LastEnd := At(FSubstitutionEnds[FSubstitutionEndCount - 1])^.FStartOffset;
  // The first template token at or after AIndex.
  Low := 0;
  Above := Length(FTemplateTokens);
  while Low < Above do
  begin
    Middle := (Low + Above) div 2;
    if FTemplateTokens[Middle]^.FStartOffset < Start then
      Low := Middle + 1
    else
      Above := Middle;
  end;
  while (Low < Length(FTemplateTokens)) and
        not (FTemplateTokens[Low]^.FType in
          [gttTemplateHead, gttTemplateMiddle]) do
    Inc(Low);
  Result := (Low < Length(FTemplateTokens)) and
    (FTemplateTokens[Low]^.FStartOffset < LastEnd);
end;

function TGocciaTokenList.Add(const AType: TGocciaTokenType;
  const ALexeme: string; const AStartOffset, AEndOffset: Integer;
  const AContainsEscape: Boolean): TGocciaToken;
begin
  Result := NewSlot;
  Result^.FType := AType;
  NoteSlashToken(AType);
  if (AType = gttRightBrace) and (FTemplateTokens <> nil) then
    NoteSubstitutionEnd;
  Result^.FLexeme := ALexeme;
  Result^.FStartOffset := AStartOffset;
  Result^.FEndOffset := AEndOffset;
  Result^.FContainsEscape := AContainsEscape;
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
  if AType = gttTemplateTail then
    NoteSubstitutionEnd;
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
  T: TGocciaToken;
  Keep: Integer;
begin
  Keep := ACount;
  if Keep < 0 then
    Keep := 0;
  if Keep >= FCount then
    Exit;
  while FCount > Keep do
  begin
    T := At(FCount - 1);
    if (FSlashTokenCount > 0) and
       (FSlashTokens[FSlashTokenCount - 1] = FCount - 1) then
      Dec(FSlashTokenCount);
    if (FSubstitutionEndCount > 0) and
       (FSubstitutionEnds[FSubstitutionEndCount - 1] = FCount - 1) then
      Dec(FSubstitutionEndCount);
    ReleaseTemplate(T);
    T^.FLexeme := '';
    FillChar(T^, SizeOf(TGocciaTokenRec), 0);
    Dec(FCount);
  end;
  NoteTruncation(FCount);
end;

procedure TGocciaTokenList.NoteTruncation(const AKept: Integer);
begin
  Inc(FTruncationStamp);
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
  for I := 0 to FCount - 1 do
    At(I)^.FLexeme := '';
  FCount := 0;
  NoteTruncation(0);
  FSlashTokenCount := 0;
  FSubstitutionEndCount := 0;
  for I := 0 to High(FTemplateValues) do
    Dispose(FTemplateValues[I]);
  FTemplateTokens := nil;
  FTemplateValues := nil;
  for I := 0 to High(FChunks) do
    FreeMem(FChunks[I]);
  FChunks := nil;
end;

procedure TGocciaTokenList.Reset;
var
  I: Integer;
begin
  // A slot is zeroed for reuse, as Delete leaves it (see NewSlot).
  for I := 0 to FCount - 1 do
  begin
    At(I)^.FLexeme := '';
    FillChar(At(I)^, SizeOf(TGocciaTokenRec), 0);
  end;
  FCount := 0;
  NoteTruncation(0);
  FSlashTokenCount := 0;
  FSubstitutionEndCount := 0;
  for I := 0 to High(FTemplateValues) do
    Dispose(FTemplateValues[I]);
  FTemplateTokens := nil;
  FTemplateValues := nil;
end;

function TGocciaTokenList.GroupClose(const AOpenIndex: Integer): Integer;
var
  CloseIndex: Integer;
begin
  Result := -1;
  if (AOpenIndex < 0) or (AOpenIndex >= FCount) then
    Exit;
  CloseIndex := At(AOpenIndex)^.FGroupPartner - 1;
  // A slot written since the record was made starts zeroed and points back
  // at nothing; a later record for the same closer rewrites both ends.
  if (CloseIndex > AOpenIndex) and (CloseIndex < FCount) and
     (Abs(At(CloseIndex)^.FGroupPartner) = AOpenIndex + 1) then
    Result := CloseIndex;
end;

// Out of line: the message's arguments would give GetItem, which the parser
// calls for most tokens, a frame of their own on every call.
procedure RaiseTokenIndexOutOfBounds(const AIndex, ACount: Integer); noinline;
begin
  raise EListError.CreateFmt('Token index %d out of bounds (%d tokens)', [AIndex, ACount]);
end;

function TGocciaTokenList.GetItem(const AIndex: Integer): TGocciaToken;
begin
  if (AIndex < 0) or (AIndex >= FCount) then
    RaiseTokenIndexOutOfBounds(AIndex, FCount);
  Result := At(AIndex);
end;

procedure TGocciaTokenList.RecordGroup(const AOpenIndex, ACloseIndex: Integer);
begin
  if (AOpenIndex < 0) or (ACloseIndex <= AOpenIndex) or
     (ACloseIndex >= FCount) then
    Exit;
  if GroupClose(AOpenIndex) = ACloseIndex then
    Exit;
  At(AOpenIndex)^.FGroupPartner := ACloseIndex + 1;
  At(ACloseIndex)^.FGroupPartner := AOpenIndex + 1;
end;

procedure TGocciaTokenList.NotePairedGroup(const AOpenIndex,
  ACloseIndex: Integer);
begin
  if GroupClose(AOpenIndex) = ACloseIndex then
    At(ACloseIndex)^.FGroupPartner := -(AOpenIndex + 1);
end;

function TGocciaTokenList.PairedGroupClose(const AOpenIndex: Integer): Integer;
begin
  Result := GroupClose(AOpenIndex);
  if (Result >= 0) and (At(Result)^.FGroupPartner > 0) then
    Result := -1;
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
