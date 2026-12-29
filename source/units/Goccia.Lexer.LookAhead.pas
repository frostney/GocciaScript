unit Goccia.Lexer.LookAhead;

{$I Goccia.inc}

interface

uses
  SysUtils,

  Goccia.HashMap,
  Goccia.Lexer,
  Goccia.Token;

type
  // A '>' that SplitGreater split off a longer operator, and that operator:
  // its type and where it ends.
  TGocciaLookAheadSplit = record
    TokenIndex: Integer;
    StartOffset: Integer;
    JoinedType: TGocciaTokenType;
    JoinedEnd: Integer;
    // How it was read last: its '>' by a type, or the operator whole.
    ReadWhole: Boolean;
  end;

  // The operators in a stretch of tokens as the scan that recorded it read
  // them: the first that it read whole and the first '>' that a type in it
  // read, or -1.
  TGocciaOperatorReads = record
    FirstWhole: Integer;
    FirstByType: Integer;
  end;

  // The last token that did not scan: where its scan started and ended, its
  // goal, and its error.
  TGocciaLookAheadError = record
    Known: Boolean;
    StartOffset: Integer;
    EndOffset: Integer;
    Goal: TGocciaLexicalGoal;
    Text: string;
    Suggestion: string;
    Line: Integer;
    Column: Integer;
  end;

  // A lexer that reads ahead of a parse over tokens the parse will scan
  // again under its own goals. Where a scan goes back, the tokens after that
  // point are parked instead of deleted (TGocciaTokenList.Park), and the next
  // scan is given them again as long as it asks for each under a goal that
  // reads it the same. It answers every call as a TGocciaLexer over the same
  // source would, with the same tokens in Tokens; it only scans less.
  //
  // UnparkThrough also gives a run of parked tokens back in one step, to a
  // reader that knows it would ask for each of them as they are.
  TGocciaLookAheadLexer = class(TGocciaLexer)
  private
    // Every split '>' among the tokens, parked ones included, in token order.
    FSplits: array of TGocciaLookAheadSplit;
    FSplitCount: Integer;
    // The index of the last token when that is one of FSplits given as the
    // whole operator again, with the tokens after the '>' still parked; or
    // -1.
    FJoined: Integer;
    FError: TGocciaLookAheadError;
    // The tokens that a scan read past text that does not scan, in token
    // order. One before the end of Tokens may stand for a token there is none
    // of any more.
    FPastErrors: array of Integer;
    FPastErrorCount: Integer;
    // Where the scan goes on although the last token ends before it: at the
    // start of a token that was read from there, or of the first one.
    FResumedAt: Integer;
    // See KeptTo.
    FKeptTo: Integer;
    // See FirstSplitAt.
    FFirstSplitAt: Integer;
    // The operators such as '>=' that the running probe read among the tokens
    // up to the end of Tokens: those it read whole, and those whose '>' a type
    // read. Of a stretch it stepped over, the ones TGocciaOperatorReads has. The
    // tokens cannot say it: another probe may have read the same operator
    // otherwise since the stretch was recorded.
    FReadWhole: TGocciaTokenIndices;
    FReadByType: TGocciaTokenIndices;
    // Those of FSplits that have been read whole and by a type.
    FReadBothWays: TGocciaTokenIndices;
    // The reads in each group and template recorded with any, by its opening
    // token.
    FGroupReads: THashMap<Integer, TGocciaOperatorReads>;
    // NoteKept's memo, which holds while the tokens in it are the ones it saw
    // at truncation FLookedStamp: it has looked at the tokens from FLookedFrom
    // up to FLookedEnd, the last template head or middle among them is
    // FLookedHead, or -1, and FSensitiveAt, or -1, is a token that the parse
    // may read otherwise after a probe whose first new token is FSensitiveFrom
    // or before.
    FLookedStamp: Integer;
    FLookedFrom: Integer;
    FLookedEnd: Integer;
    FLookedHead: Integer;
    FSensitiveAt: Integer;
    FSensitiveFrom: Integer;
    procedure ForgetLooked;
    // Forgets how the probe read the operators from ATokenIndex on.
    procedure ForgetReadsFrom(const ATokenIndex: Integer);
    // The first stored token that starts at or after AOffset, or the last
    // one.
    function FirstTokenFrom(const AOffset: Integer): Integer;
    function CharAt(const AOffset: Integer): Char;
    // The first of FSplits at or after ATokenIndex.
    function FirstSplitFrom(const ATokenIndex: Integer): Integer;
    // Forgets the splits from ATokenIndex on.
    procedure DropSplitsFrom(const ATokenIndex: Integer);
    // Splits the '>' off the operator at ATokenIndex. ASplit is its place in
    // FSplits, and AIsNew says that it was not there.
    function SplitOff(const ATokenIndex: Integer; out ASplit: Integer;
      out AIsNew: Boolean): Boolean;
    // How many of FSplits are tokens of Tokens now, as a '>'.
    function SplitsInTokens: Integer;
    // Remembers the token at ATokenIndex, which was scanned from AStartOffset,
    // when that is where an error left the scan.
    procedure NotePastError(const AStartOffset, ATokenIndex: Integer);
    function ReadsFromHere(const AToken: TGocciaToken): Boolean;
    // Goes back to the token at index ACount, which starts at AOffset.
    procedure ResumeAt(const ACount, AOffset: Integer);
    // Moves the end of Tokens back to ACount.
    procedure ParkFrom(const ACount: Integer);
    procedure MakeJoinedWhole;
    procedure SplitJoined;
    function ScanAndNoteError(const AGoal: TGocciaLexicalGoal): TGocciaToken;
  protected
    function ScanNextTokenUntimed(
      const ALexicalGoal: TGocciaLexicalGoal): TGocciaToken; override;
  public
    // Reads the same source as ALexer, up to the same end, and reports no
    // comments. Its errors hold no source lines.
    constructor Create(const ALexer: TGocciaLexer);
    destructor Destroy; override;
    // Drops every token and scans from the token that starts at AOffset.
    procedure StartAt(const AOffset: Integer);
    // Ends Tokens with the token that starts at AOffset and has the type
    // AType. False when no token, parked ones included, is that.
    function EndTokensAt(const AOffset: Integer;
      const AType: TGocciaTokenType): Boolean;
    // Whether the next token to scan is parked and is a `/`, `/=` or regular
    // expression: the type the operator goal reads there, and the token.
    function ParkedSlash(out AType: TGocciaTokenType;
      out AToken: TGocciaToken): Boolean;
    // Splits the '>' off the operator '>=', '>>=' or '>>>=' at ATokenIndex as
    // SplitGreater does, for a reader that stepped over the whole operator. The
    // arrow probe reads some of the same operators as the end of a parameter's
    // type and a default's '=' (`(a: Array<number>= 1) => a`): kept as two
    // tokens, both find them, and the tokens after them, where they are.
    // AEndOffset is where the last token that holds nothing but the operator
    // ends: in `a >=> b` its '>', which a '=>' follows. False when the token
    // there is no such operator or stays whole, since tokens after it are in
    // Tokens or its second part would be read as another token, as in
    // `a >== b`.
    function SplitOperator(const ATokenIndex: Integer;
      out AEndOffset: Integer): Boolean;
    // The type of the operator whose first token is at ATokenIndex, one that
    // SplitOperator split.
    function SplitOperatorType(const ATokenIndex: Integer): TGocciaTokenType;
    // Says that a type reads the '>' at ATokenIndex, which SplitOperator split
    // off: from here on it counts as one that SplitGreater did, as it would be
    // on the parse's own lexer.
    procedure NoteReadByType(const ATokenIndex: Integer);
    // For a reader of the tokens from AFrom up to ATo by their indices: makes
    // TGocciaToken.SplitOperator say of each how the running probe read it. An
    // operator that a probe has read otherwise since can lack it. Raises
    // EGocciaLookAheadUnsuited where that is not known.
    procedure SettleOperators(const AFrom, ATo: Integer);
    // The tokens from the one before AFrom to the one at ATo, with each
    // operator that SplitOperator split whole again, for a reader that knows
    // no split one; or nil when none of them is split. After SettleOperators.
    // The caller frees the list.
    function TokensWithWholeOperators(
      const AFrom, ATo: Integer): TGocciaTokenList;
    // Says that a probe starts, which NoteKept ends.
    procedure StartProbe;
    // Says that a probe that started at the token AFirst read the tokens up to
    // the end of Tokens. On the parse's own lexer, which had the tokens before
    // the offset ANewFrom, it would have left those it read there for the
    // parse, up to one that was split for a type, and none it scanned when
    // one of them is a token the parse may read otherwise (ADR 0079) or
    // AFailed. True when it would have left every token.
    function NoteKept(const AFirst, ANewFrom: Integer;
      const AFailed: Boolean): Boolean;
    // Where the first operator that the running probe split for a type starts,
    // or MaxInt.
    property FirstSplitAt: Integer read FFirstSplitAt write FFirstSplitAt;
    // The offset of the last token the parse's own lexer would then have.
    property KeptTo: Integer read FKeptTo;
    // The goal for scanning such a token, the first that starts at AOffset or
    // later: that of a template's continuation, or the operator goal.
    function KeptGoal(const AOffset: Integer): TGocciaLexicalGoal;
    // For a scan that records a stretch of tokens, from AFrom up to ATo: how it
    // read the operators in it.
    function ReadsIn(const AFrom, ATo: Integer): TGocciaOperatorReads;
    // Keeps that with the group or template that the token at AFrom opens.
    procedure KeepGroupReads(const AFrom, ATo: Integer);
    // Gives the parked tokens up to and including the one at ATokenIndex back,
    // to a reader that steps over a stretch recorded with AReads.
    procedure UnparkThrough(const ATokenIndex: Integer;
      const AReads: TGocciaOperatorReads);
    // The same over the group or template that the token at AOpenIndex opens.
    procedure UnparkGroup(const AOpenIndex, ATokenIndex: Integer);
    // Whether the scan that recorded the template that the token at AOpenIndex
    // opens had a type read the '>' of an operator in it that is parked now.
    // A skip by the braces alone reads that operator whole.
    function ParkedReadByType(const AOpenIndex: Integer): Boolean;
    procedure KeepTokens(const ACount: Integer); override;
    function CreateCheckpoint: TGocciaLexerCheckpoint; override;
    procedure RestoreCheckpoint(
      const ACheckpoint: TGocciaLexerCheckpoint); override;
    function SplitGreater(const ATokenIndex: Integer): Boolean; override;
    procedure UnsplitFrom(const ATokenIndex: Integer); override;
  end;

  // Raised where the look-ahead lexer cannot answer as the parse's own does:
  // the probe is run again on that one.
  EGocciaLookAheadUnsuited = class(Exception);
  // Raised by a probe on the parse's own lexer that is to run on this one.
  EGocciaLookAheadWanted = class(Exception);

implementation

uses
  Math,

  Goccia.Error;

const
  SPLIT_GROWTH = 8;
  NO_OPERATOR_READS: TGocciaOperatorReads = (FirstWhole: -1; FirstByType: -1);
  REGEXP_GOALS = [glgInputElementRegExp, glgInputElementRegExpOrTemplateTail,
    glgInputElementHashbangOrRegExp];
  SPLIT_TOKENS = [gttGreaterEqual, gttRightShift, gttRightShiftAssign,
    gttUnsignedRightShift, gttUnsignedRightShiftAssign];

function OperatorText(const AType: TGocciaTokenType): string;
begin
  case AType of
    gttGreaterEqual: Result := '>=';
    gttRightShift: Result := '>>';
    gttRightShiftAssign: Result := '>>=';
    gttUnsignedRightShift: Result := '>>>';
    gttUnsignedRightShiftAssign: Result := '>>>=';
  else
    Result := '>';
  end;
end;

// Whether a scan under AGoal reads the token AToken where it was scanned
// before: only a `/` and what follows a template's substitution read
// differently under different goals.
function ReadsUnderGoal(const AToken: TGocciaToken;
  const AGoal: TGocciaLexicalGoal): Boolean;
begin
  case AToken.TokenType of
    gttRegex:
      Result := AGoal in REGEXP_GOALS;
    gttSlash, gttSlashAssign:
      Result := AGoal = glgInputElementDiv;
    gttTemplateMiddle, gttTemplateTail:
      Result := AGoal = glgInputElementTemplateTail;
  else
    Result := AGoal <> glgInputElementTemplateTail;
  end;
end;

constructor TGocciaLookAheadLexer.Create(const ALexer: TGocciaLexer);
begin
  inherited Create(ALexer.Source, '', ALexer.SourceCoordinates);
  HTMLComments := ALexer.HTMLComments;
  StandardIdentifiers := ALexer.StandardIdentifiers;
  OmitErrorSource := True;
  FJoined := -1;
  ForgetLooked;
  StartProbe;
  SetRange(0, ALexer.EndOffset);
end;

destructor TGocciaLookAheadLexer.Destroy;
begin
  FGroupReads.Free;
  inherited;
end;

procedure TGocciaLookAheadLexer.StartAt(const AOffset: Integer);
begin
  Restart(AOffset, EndOffset);
  DropSplitsFrom(0);
  ForgetReadsFrom(0);
  FreeAndNil(FGroupReads);
  FPastErrorCount := 0;
  FResumedAt := AOffset;
  FJoined := -1;
end;

function TGocciaLookAheadLexer.FirstTokenFrom(const AOffset: Integer): Integer;
var
  High, Middle: Integer;
begin
  Result := 0;
  High := Tokens.StoredCount - 1;
  while Result < High do
  begin
    Middle := (Result + High) div 2;
    if Tokens.At(Middle).StartOffset < AOffset then
      Result := Middle + 1
    else
      High := Middle;
  end;
end;

function TGocciaLookAheadLexer.EndTokensAt(const AOffset: Integer;
  const AType: TGocciaTokenType): Boolean;
var
  Index: Integer;
begin
  Index := FirstTokenFrom(AOffset);
  Result := (Index < Tokens.StoredCount) and
    (Tokens.At(Index).StartOffset = AOffset) and
    (Tokens.At(Index).TokenType = AType);
  if not Result then
    Exit;
  if Index >= Tokens.Count then
    UnparkThrough(Index, NO_OPERATOR_READS)
  else
  begin
    ParkFrom(Index + 1);
    MoveTo(Tokens.At(Index).EndOffset);
    EOFEmitted := False;
  end;
end;

procedure TGocciaLookAheadLexer.ForgetLooked;
begin
  FLookedFrom := 0;
  FLookedEnd := 0;
  FLookedHead := -1;
  FSensitiveAt := -1;
  FSensitiveFrom := -1;
end;

procedure TGocciaLookAheadLexer.StartProbe;
begin
  FFirstSplitAt := MaxInt;
  ForgetReadsFrom(0);
end;

function TGocciaLookAheadLexer.NoteKept(const AFirst, ANewFrom: Integer;
  const AFailed: Boolean): Boolean;
var
  I, Count, Split, NewFrom, Stamp: Integer;
begin
  Count := Tokens.Count;
  Split := FReadByType.FirstAfter(AFirst - 1);
  if Split >= 0 then
    Count := Split;
  Result := not AFailed and (Count = Tokens.Count);
  FKeptTo := Tokens.At(Count - 1).StartOffset;
  // The last token can be the rest of a split operator, which the parse's own
  // lexer has as one token, or in `a >=> b` a '=>' where that has a '>'.
  Split := FirstSplitFrom(Count) - 1;
  if (Split >= 0) and (FSplits[Split].TokenIndex = Count - 2) and
     (Tokens.At(Count - 1).TokenType = gttArrow) then
    FKeptTo := Tokens.At(Count - 1).EndOffset - 1;
  while (Split >= 0) and (FSplits[Split].JoinedEnd > FKeptTo) do
  begin
    FKeptTo := FSplits[Split].StartOffset;
    Dec(Split);
  end;
  if FKeptTo < ANewFrom then
  begin
    // It read no new token. Splitting an operator drops the tokens after it.
    if (Count = Tokens.Count) and (FFirstSplitAt >= ANewFrom) then
      FKeptTo := ANewFrom - 1;
    Exit;
  end;
  Stamp := FLookedStamp;
  FLookedStamp := Tokens.TruncationStamp;
  if Tokens.KeptSince(Stamp) <= Max(FLookedEnd - 1, FSensitiveAt) then
    ForgetLooked;
  NewFrom := FirstTokenFrom(ANewFrom);
  if not AFailed and ((FSensitiveAt < 0) or (FSensitiveFrom < NewFrom) or
     (FSensitiveAt >= Count)) then
  begin
    // Probes start one after the other in the source, so what one looked at
    // need not be looked at for the next.
    if (NewFrom < FLookedFrom) or (NewFrom >= FLookedEnd) then
    begin
      FLookedFrom := NewFrom;
      FLookedEnd := NewFrom;
      FLookedHead := -1;
    end;
    I := FLookedEnd;
    while I < Count do
    begin
      case Tokens.At(I).TokenType of
        gttRegex, gttSlash, gttSlashAssign:
          begin
            FSensitiveAt := I;
            FSensitiveFrom := I;
            Break;
          end;
        gttTemplateHead, gttTemplateMiddle:
          FLookedHead := I;
        gttRightBrace, gttTemplateTail:
          if FLookedHead >= NewFrom then
          begin
            FSensitiveAt := I;
            FSensitiveFrom := FLookedHead;
            Break;
          end;
      end;
      Inc(I);
    end;
    FLookedEnd := I;
    if I >= Count then
      Exit;
  end;
  FKeptTo := ANewFrom - 1;
  Result := False;
end;

function TGocciaLookAheadLexer.KeptGoal(
  const AOffset: Integer): TGocciaLexicalGoal;
begin
  if Tokens.At(FirstTokenFrom(AOffset)).TokenType in
     [gttTemplateMiddle, gttTemplateTail] then
    Result := glgInputElementTemplateTail
  else
    Result := glgInputElementDiv;
end;

function TGocciaLookAheadLexer.FirstSplitFrom(
  const ATokenIndex: Integer): Integer;
var
  High, Middle: Integer;
begin
  Result := 0;
  High := FSplitCount;
  while Result < High do
  begin
    Middle := (Result + High) div 2;
    if FSplits[Middle].TokenIndex < ATokenIndex then
      Result := Middle + 1
    else
      High := Middle;
  end;
end;

procedure TGocciaLookAheadLexer.DropSplitsFrom(const ATokenIndex: Integer);
begin
  FSplitCount := FirstSplitFrom(ATokenIndex);
  FReadBothWays.RemoveFrom(ATokenIndex);
end;

function TGocciaLookAheadLexer.SplitsInTokens: Integer;
begin
  if FSplitCount = 0 then
    Exit(0);
  Result := FirstSplitFrom(Tokens.Count);
  if FJoined >= 0 then
    Dec(Result);
end;

procedure TGocciaLookAheadLexer.SplitJoined;
var
  StartOffset: Integer;
begin
  if FJoined < 0 then
    Exit;
  StartOffset := Tokens.At(FJoined).StartOffset;
  Tokens.Reshape(FJoined, gttGreater, OperatorText(gttGreater),
    StartOffset + 1);
  FJoined := -1;
end;

// The scan goes on behind the whole operator, so the tokens after its '>' are
// gone, and the '>' with them.
procedure TGocciaLookAheadLexer.MakeJoinedWhole;
begin
  if FJoined < 0 then
    Exit;
  Tokens.DeleteParked;
  Tokens.NoteChanged(FJoined);
  DropSplitsFrom(FJoined);
  FJoined := -1;
end;

procedure TGocciaLookAheadLexer.NotePastError(const AStartOffset,
  ATokenIndex: Integer);
begin
  if (AStartOffset = FResumedAt) or ((ATokenIndex > 0) and
     (AStartOffset = Tokens.At(ATokenIndex - 1).EndOffset)) then
    Exit;
  while (FPastErrorCount > 0) and
        (FPastErrors[FPastErrorCount - 1] >= ATokenIndex) do
    Dec(FPastErrorCount);
  if FPastErrorCount = Length(FPastErrors) then
    SetLength(FPastErrors, FPastErrorCount * 2 + SPLIT_GROWTH);
  FPastErrors[FPastErrorCount] := ATokenIndex;
  Inc(FPastErrorCount);
end;

// A scan that goes back to before text that does not scan meets its error
// again, so the tokens read past it are not kept.
procedure TGocciaLookAheadLexer.ParkFrom(const ACount: Integer);
var
  PastError: Integer;
begin
  if FJoined >= ACount then
    SplitJoined;
  ForgetReadsFrom(ACount);
  PastError := MaxInt;
  while (FPastErrorCount > 0) and
        (FPastErrors[FPastErrorCount - 1] >= ACount) do
  begin
    Dec(FPastErrorCount);
    PastError := FPastErrors[FPastErrorCount];
  end;
  if PastError < Tokens.Count then
  begin
    Tokens.Truncate(PastError);
    DropSplitsFrom(PastError);
  end;
  Tokens.Park(ACount);
end;

procedure TGocciaLookAheadLexer.ForgetReadsFrom(const ATokenIndex: Integer);
begin
  FReadWhole.RemoveFrom(ATokenIndex);
  FReadByType.RemoveFrom(ATokenIndex);
end;

function TGocciaLookAheadLexer.ReadsIn(const AFrom,
  ATo: Integer): TGocciaOperatorReads;
begin
  Result.FirstWhole := FReadWhole.FirstAfter(AFrom - 1);
  if Result.FirstWhole >= ATo then
    Result.FirstWhole := -1;
  Result.FirstByType := FReadByType.FirstAfter(AFrom - 1);
  if Result.FirstByType >= ATo then
    Result.FirstByType := -1;
end;

procedure TGocciaLookAheadLexer.KeepGroupReads(const AFrom, ATo: Integer);
var
  Reads: TGocciaOperatorReads;
begin
  Reads := ReadsIn(AFrom, ATo);
  if Max(Reads.FirstWhole, Reads.FirstByType) >= 0 then
  begin
    if FGroupReads = nil then
      FGroupReads := THashMap<Integer, TGocciaOperatorReads>.Create;
    FGroupReads.AddOrSetValue(AFrom, Reads);
  end
  else if FGroupReads <> nil then
    FGroupReads.Remove(AFrom);
end;

procedure TGocciaLookAheadLexer.UnparkGroup(const AOpenIndex,
  ATokenIndex: Integer);
var
  Reads: TGocciaOperatorReads;
begin
  if (FGroupReads = nil) or not FGroupReads.TryGetValue(AOpenIndex, Reads) then
    Reads := NO_OPERATOR_READS;
  UnparkThrough(ATokenIndex, Reads);
end;

function TGocciaLookAheadLexer.ParkedReadByType(
  const AOpenIndex: Integer): Boolean;
var
  Reads: TGocciaOperatorReads;
begin
  Result := (FGroupReads <> nil) and
    FGroupReads.TryGetValue(AOpenIndex, Reads) and
    (Reads.FirstByType >= Tokens.Count);
end;

procedure TGocciaLookAheadLexer.UnparkThrough(const ATokenIndex: Integer;
  const AReads: TGocciaOperatorReads);
var
  Unread: Integer;
begin
  // The probe read those before itself.
  Unread := Tokens.Count;
  if FJoined >= 0 then
    Unread := FJoined;
  if AReads.FirstWhole >= Unread then
    FReadWhole.Add(AReads.FirstWhole);
  if AReads.FirstByType >= Unread then
    FReadByType.Add(AReads.FirstByType);
  if (ATokenIndex < Tokens.Count) and
     ((FJoined < 0) or (FJoined > ATokenIndex)) then
    Exit;
  SplitJoined;
  Tokens.Unpark(ATokenIndex + 1);
  MoveTo(Tokens.At(ATokenIndex).EndOffset);
  EOFEmitted := Tokens.At(ATokenIndex).TokenType = gttEOF;
end;

function TGocciaLookAheadLexer.ParkedSlash(out AType: TGocciaTokenType;
  out AToken: TGocciaToken): Boolean;
var
  Index: Integer;
begin
  AToken := Tokens.NextParked;
  Result := (AToken <> nil) and (FJoined < 0) and
    (AToken.TokenType in [gttSlash, gttSlashAssign, gttRegex]);
  if not Result then
    Exit;
  // The character after the '/', 1-based.
  Index := AToken.StartOffset + 2;
  if (Index <= EndOffset) and (Source[Index] = '=') then
    AType := gttSlashAssign
  else
    AType := gttSlash;
end;

function TGocciaLookAheadLexer.ScanAndNoteError(
  const AGoal: TGocciaLexicalGoal): TGocciaToken;
var
  StartOffset, TokensBefore: Integer;
begin
  StartOffset := ScanOffset;
  TokensBefore := Tokens.Count;
  if FError.Known and (FError.StartOffset = StartOffset) and
     (FError.Goal = AGoal) then
  begin
    MoveTo(FError.EndOffset);
    raise TGocciaLexerError.Create(FError.Text, FError.Line, FError.Column, '',
      nil, FError.Suggestion);
  end;
  try
    Result := inherited ScanNextTokenUntimed(AGoal);
    NotePastError(StartOffset, TokensBefore);
  except
    on E: TGocciaLexerError do
    begin
      // Another scan from here has to add the token again before it raises.
      if Tokens.Count > TokensBefore then
      begin
        NotePastError(StartOffset, TokensBefore);
        Tokens.NoteScanFailed;
        raise;
      end;
      FError.Known := True;
      FError.StartOffset := StartOffset;
      FError.EndOffset := ScanOffset;
      FError.Goal := AGoal;
      FError.Text := E.Message;
      FError.Suggestion := E.Suggestion;
      FError.Line := E.Line;
      FError.Column := E.Column;
      raise;
    end;
  end;
end;

// Whether a scan from where this lexer is now reads the next parked token. A
// checkpoint can lie past an error that a scan met there.
function TGocciaLookAheadLexer.ReadsFromHere(
  const AToken: TGocciaToken): Boolean;
begin
  Result := (ScanOffset = AToken.StartOffset) or (Tokens.Count = 0) or
    (ScanOffset = Tokens.At(Tokens.Count - 1).EndOffset);
end;

function TGocciaLookAheadLexer.ScanNextTokenUntimed(
  const ALexicalGoal: TGocciaLexicalGoal): TGocciaToken;
var
  Token: TGocciaToken;
  Index, Split: Integer;
begin
  if EOFEmitted then
    Exit(Tokens.At(Tokens.Count - 1));
  MakeJoinedWhole;
  Token := Tokens.NextParked;
  if Token = nil then
    Exit(ScanAndNoteError(ALexicalGoal));
  if Token.ScanFailed or not ReadsUnderGoal(Token, ALexicalGoal) or
     not ReadsFromHere(Token) then
  begin
    Tokens.DeleteParked;
    DropSplitsFrom(Tokens.Count);
    Exit(ScanAndNoteError(ALexicalGoal));
  end;
  Index := Tokens.Count;
  Tokens.Unpark(Index + 1);
  if (FSplitCount > 0) and (Token.TokenType = gttGreater) then
  begin
    Split := FirstSplitFrom(Index);
    if (Split < FSplitCount) and (FSplits[Split].TokenIndex = Index) then
    begin
      Tokens.Reshape(Index, FSplits[Split].JoinedType,
        OperatorText(FSplits[Split].JoinedType), FSplits[Split].JoinedEnd);
      FJoined := Index;
    end;
  end;
  MoveTo(Token.EndOffset);
  EOFEmitted := Token.TokenType = gttEOF;
  Result := Token;
end;

procedure TGocciaLookAheadLexer.KeepTokens(const ACount: Integer);
begin
  if ACount < Tokens.Count then
    ResumeAt(ACount, Tokens.At(ACount).StartOffset);
end;

procedure TGocciaLookAheadLexer.ResumeAt(const ACount, AOffset: Integer);
begin
  ParkFrom(ACount);
  MoveTo(AOffset);
  EOFEmitted := False;
  if Tokens.StoredCount > ACount then
    FResumedAt := AOffset;
end;

function TGocciaLookAheadLexer.CreateCheckpoint: TGocciaLexerCheckpoint;
begin
  Result := inherited CreateCheckpoint;
  Result.SplitCount := SplitsInTokens;
end;

procedure TGocciaLookAheadLexer.RestoreCheckpoint(
  const ACheckpoint: TGocciaLexerCheckpoint);
begin
  if SplitsInTokens > ACheckpoint.SplitCount then
    UnsplitFrom(FSplits[ACheckpoint.SplitCount].TokenIndex);
  if Tokens.Count < ACheckpoint.TokenCount then
    Exit;
  ParkFrom(ACheckpoint.TokenCount);
  MoveTo(ACheckpoint.Current - 1);
  EOFEmitted := ACheckpoint.EOFEmitted;
end;

function TGocciaLookAheadLexer.SplitOff(const ATokenIndex: Integer;
  out ASplit: Integer; out AIsNew: Boolean): Boolean;
var
  Token: TGocciaToken;
begin
  Result := False;
  ASplit := 0;
  AIsNew := False;
  if (ATokenIndex < 0) or (ATokenIndex >= Tokens.Count) then
    Exit;
  Token := Tokens.At(ATokenIndex);
  if not (Token.TokenType in SPLIT_TOKENS) then
    Exit;
  Result := True;
  ForgetReadsFrom(ATokenIndex);
  if ATokenIndex = FJoined then
  begin
    SplitJoined;
    ASplit := FirstSplitFrom(ATokenIndex);
  end
  else
  begin
    // FJoined is the last token, and so after this one
    Tokens.Truncate(ATokenIndex + 1);
    Tokens.DeleteParked;
    Tokens.NoteChanged(ATokenIndex);
    FJoined := -1;
    DropSplitsFrom(ATokenIndex);
    ASplit := FSplitCount;
    AIsNew := True;
    if FSplitCount = Length(FSplits) then
      SetLength(FSplits, FSplitCount * 2 + SPLIT_GROWTH);
    FSplits[ASplit].TokenIndex := ATokenIndex;
    FSplits[ASplit].StartOffset := Token.StartOffset;
    FSplits[ASplit].JoinedType := Token.TokenType;
    FSplits[ASplit].JoinedEnd := Token.EndOffset;
    Inc(FSplitCount);
    Tokens.Reshape(ATokenIndex, gttGreater, OperatorText(gttGreater),
      Token.StartOffset + 1);
  end;
  MoveTo(Token.StartOffset + 1);
  EOFEmitted := False;
end;

function TGocciaLookAheadLexer.SplitGreater(
  const ATokenIndex: Integer): Boolean;
var
  Split: Integer;
  IsNew: Boolean;
begin
  Result := SplitOff(ATokenIndex, Split, IsNew);
  if not Result then
    Exit;
  if not IsNew and FSplits[Split].ReadWhole then
    FReadBothWays.Add(ATokenIndex);
  FSplits[Split].ReadWhole := False;
  FReadByType.Add(ATokenIndex);
  FFirstSplitAt := Min(FFirstSplitAt, FSplits[Split].StartOffset);
end;

function TGocciaLookAheadLexer.SplitOperator(const ATokenIndex: Integer;
  out AEndOffset: Integer): Boolean;
var
  Token: TGocciaToken;
  Split: Integer;
  IsNew: Boolean;
  After: Char;
begin
  AEndOffset := 0;
  Token := Tokens.At(ATokenIndex);
  if Token.SplitOperator then
    AEndOffset := FSplits[FirstSplitFrom(ATokenIndex)].JoinedEnd
  else if Token.TokenType in SPLIT_TOKENS - [gttRightShift,
     gttUnsignedRightShift] then
    AEndOffset := Token.EndOffset
  else
    Exit(False);
  After := CharAt(AEndOffset);
  if After = '>' then
  begin
    if CharInSet(CharAt(AEndOffset + 1), ['=', '>']) then
      Exit(False);
    Dec(AEndOffset);
  end
  else if After = '=' then
    Exit(False);
  Result := Token.SplitOperator;
  if Result or (ATokenIndex + 1 < Tokens.Count) then
    Exit;
  Result := SplitOff(ATokenIndex, Split, IsNew);
  if not IsNew and not FSplits[Split].ReadWhole then
    FReadBothWays.Add(ATokenIndex);
  FSplits[Split].ReadWhole := True;
  FReadWhole.Add(ATokenIndex);
  Tokens.Reshape(ATokenIndex, gttGreater, Token.Lexeme, Token.EndOffset, True);
end;

function TGocciaLookAheadLexer.SplitOperatorType(
  const ATokenIndex: Integer): TGocciaTokenType;
begin
  Result := FSplits[FirstSplitFrom(ATokenIndex)].JoinedType;
end;

// The character at AOffset in the source, or #0 past its end.
function TGocciaLookAheadLexer.CharAt(const AOffset: Integer): Char;
begin
  if AOffset < Length(Source) then
    Result := Source[AOffset + 1]
  else
    Result := #0;
end;

procedure TGocciaLookAheadLexer.NoteReadByType(const ATokenIndex: Integer);
var
  Token: TGocciaToken;
begin
  Token := Tokens.At(ATokenIndex);
  Tokens.Reshape(ATokenIndex, gttGreater, Token.Lexeme, Token.EndOffset);
  FSplits[FirstSplitFrom(ATokenIndex)].ReadWhole := False;
  FReadBothWays.Add(ATokenIndex);
  FReadWhole.Remove(ATokenIndex);
  FReadByType.Add(ATokenIndex);
  FFirstSplitAt := Min(FFirstSplitAt, Token.StartOffset);
end;

procedure TGocciaLookAheadLexer.SettleOperators(const AFrom, ATo: Integer);
var
  Index: Integer;
  Reads: TGocciaOperatorReads;
  Whole: Boolean;
  Token: TGocciaToken;
begin
  Index := FReadBothWays.FirstAfter(AFrom - 1);
  if (Index < 0) or (Index >= ATo) then
    Exit;
  Reads := ReadsIn(AFrom, ATo);
  repeat
    if FReadWhole.Has(Index) then
      Whole := True
    else if FReadByType.Has(Index) then
      Whole := False
    else if (Reads.FirstWhole < 0) = (Reads.FirstByType < 0) then
      raise EGocciaLookAheadUnsuited.Create('')
    else
      Whole := Reads.FirstWhole >= 0;
    Token := Tokens.At(Index);
    if (Index <> FJoined) and (Token.SplitOperator <> Whole) then
    begin
      Tokens.Reshape(Index, gttGreater, Token.Lexeme, Token.EndOffset, Whole);
      FSplits[FirstSplitFrom(Index)].ReadWhole := Whole;
    end;
    Index := FReadBothWays.FirstAfter(Index);
  until (Index < 0) or (Index >= ATo);
end;

function TGocciaLookAheadLexer.TokensWithWholeOperators(
  const AFrom, ATo: Integer): TGocciaTokenList;
var
  Split, Index, Last, EndOffset: Integer;
  Token: TGocciaToken;
begin
  Result := nil;
  Split := FirstSplitFrom(AFrom);
  while (Split < FSplitCount) and (FSplits[Split].TokenIndex < ATo) and
        not Tokens.At(FSplits[Split].TokenIndex).SplitOperator do
    Inc(Split);
  if (Split >= FSplitCount) or (FSplits[Split].TokenIndex >= ATo) then
    Exit;
  Result := Tokens.CreateEmptyCopy;
  Last := Min(ATo, Tokens.Count - 1);
  Index := AFrom - 1;
  while Index <= Last do
  begin
    Token := Tokens.At(Index);
    if not Token.SplitOperator then
    begin
      Result.AddCopy(Token);
      Inc(Index);
      Continue;
    end;
    Split := FirstSplitFrom(Index);
    EndOffset := FSplits[Split].JoinedEnd;
    Result.Add(FSplits[Split].JoinedType,
      OperatorText(FSplits[Split].JoinedType), Token.StartOffset, EndOffset);
    repeat
      Inc(Index);
    until (Index > Last) or (Tokens.At(Index).EndOffset >= EndOffset);
    if Index > Last then
      Break;
    // In `a >=> b` the last part is a '=>', whose '>' is a token of its own.
    if Tokens.At(Index).EndOffset > EndOffset then
      Result.Add(gttGreater, OperatorText(gttGreater), EndOffset,
        Tokens.At(Index).EndOffset);
    Inc(Index);
  end;
end;

// Only a '>' that a type read is one that the parse's own lexer has split.
procedure TGocciaLookAheadLexer.UnsplitFrom(const ATokenIndex: Integer);
var
  Index: Integer;
begin
  Index := FReadByType.FirstAfter(ATokenIndex - 1);
  if (Index < 0) or (Index >= Tokens.Count) or (Index = FJoined) then
    Exit;
  ResumeAt(Index, Tokens.At(Index).StartOffset);
end;

end.
