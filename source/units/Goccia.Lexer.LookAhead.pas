unit Goccia.Lexer.LookAhead;

{$I Goccia.inc}

interface

uses
  SysUtils,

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
  end;

  // The last token that did not scan: where its scan started and ended,
  // whether its goal was that of a regular expression, and its error.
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
    // See KeptByParseTo; and the first token after it that a probe read and
    // the parse may read otherwise, or -1.
    FKeptByParseTo: Integer;
    FNotKeptFrom: Integer;
    // The first stored token that starts at or after AOffset, or the last
    // one.
    function FirstTokenFrom(const AOffset: Integer): Integer;
    // The first of FSplits at or after ATokenIndex.
    function FirstSplitFrom(const ATokenIndex: Integer): Integer;
    // How many of FSplits are tokens of Tokens now, as a '>'.
    function SplitsInTokens: Integer;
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
    // Splits the operator at ATokenIndex as SplitGreater does, for a scan over
    // an expression that reads the parts as it reads the whole. The arrow
    // probe reads some of the same operators as the end of a parameter's type
    // and a default's '=' (`(a: Array<number>= 1) => a`): kept as two tokens,
    // both find them, and the tokens after them, where they are.
    procedure SplitOperator(const ATokenIndex: Integer);
    // Says that a probe that started at the token AFirst read the tokens up to
    // the end of Tokens. The parse's own lexer would have kept them for the
    // parse unless one of them is a token the parse may read otherwise (ADR
    // 0079).
    procedure NoteKeptByParse(const AFirst: Integer);
    // Where the last token starts that the parse's own lexer would have kept,
    // as a source offset, or -1.
    property KeptByParseTo: Integer read FKeptByParseTo;
    // Gives the parked tokens up to and including the one at ATokenIndex
    // back.
    procedure UnparkThrough(const ATokenIndex: Integer);
    function CreateCheckpoint: TGocciaLexerCheckpoint; override;
    procedure RestoreCheckpoint(
      const ACheckpoint: TGocciaLexerCheckpoint); override;
    function SplitGreater(const ATokenIndex: Integer): Boolean; override;
    procedure UnsplitFrom(const ATokenIndex: Integer); override;
    // True for any token since: parking and giving back costs nothing.
    function HasGoalSensitiveTokenSince(
      const ACount: Integer): Boolean; override;
  end;

  // Raised by a reader that needs the operators SplitOperator split whole:
  // the probe is run again on the parse's own lexer.
  EGocciaLookAheadUnsuited = class(Exception);
  // Raised by a probe on the parse's own lexer that is to run on this one.
  EGocciaLookAheadWanted = class(Exception);

implementation

uses
  Goccia.Error;

const
  SPLIT_GROWTH = 8;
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
  FKeptByParseTo := -1;
  FNotKeptFrom := -1;
  SetRange(0, ALexer.EndOffset);
end;

procedure TGocciaLookAheadLexer.StartAt(const AOffset: Integer);
begin
  Restart(AOffset, EndOffset);
  FSplitCount := 0;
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
    UnparkThrough(Index)
  else
  begin
    ParkFrom(Index + 1);
    MoveTo(Tokens.At(Index).EndOffset);
    EOFEmitted := False;
  end;
end;

procedure TGocciaLookAheadLexer.NoteKeptByParse(const AFirst: Integer);
var
  First, I, LastOffset, Split: Integer;
  InTemplateSubstitution: Boolean;
begin
  if AFirst >= Tokens.Count then
    Exit;
  LastOffset := Tokens.At(Tokens.Count - 1).StartOffset;
  First := Tokens.At(AFirst).StartOffset;
  if First <= FKeptByParseTo then
    First := FKeptByParseTo + 1;
  if LastOffset < First then
    Exit;
  // Probes start one after the other in the source, so each token is looked
  // at once: those before this one, or behind it.
  if (FNotKeptFrom < First) or (LastOffset < FNotKeptFrom) then
  begin
    InTemplateSubstitution := False;
    for I := FirstTokenFrom(First) to Tokens.Count - 1 do
      case Tokens.At(I).TokenType of
        // Split for a type, it is given back whole, and what follows with it.
        gttGreater:
          if (FSplitCount > 0) and not Tokens.At(I).SplitOperator then
          begin
            Split := FirstSplitFrom(I);
            if (Split < FSplitCount) and (FSplits[Split].TokenIndex = I) then
            begin
              FKeptByParseTo := Tokens.At(I).StartOffset;
              FNotKeptFrom := FKeptByParseTo + 1;
              Exit;
            end;
          end;
        gttRegex, gttSlash, gttSlashAssign:
          begin
            FNotKeptFrom := Tokens.At(I).StartOffset;
            Exit;
          end;
        gttTemplateHead, gttTemplateMiddle:
          InTemplateSubstitution := True;
        gttRightBrace, gttTemplateTail:
          if InTemplateSubstitution then
          begin
            FNotKeptFrom := Tokens.At(I).StartOffset;
            Exit;
          end;
      end;
    FKeptByParseTo := LastOffset;
  end;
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
  FSplitCount := FirstSplitFrom(FJoined);
  FJoined := -1;
end;

procedure TGocciaLookAheadLexer.ParkFrom(const ACount: Integer);
begin
  if FJoined >= ACount then
    SplitJoined;
  Tokens.Park(ACount);
end;

procedure TGocciaLookAheadLexer.UnparkThrough(const ATokenIndex: Integer);
begin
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
  except
    on E: TGocciaLexerError do
    begin
      // Another scan from here has to add the token again before it raises.
      if Tokens.Count > TokensBefore then
      begin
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
  if Token.ScanFailed or not ReadsUnderGoal(Token, ALexicalGoal) then
  begin
    Tokens.DeleteParked;
    FSplitCount := FirstSplitFrom(Tokens.Count);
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

function TGocciaLookAheadLexer.SplitGreater(
  const ATokenIndex: Integer): Boolean;
var
  Token: TGocciaToken;
begin
  Result := False;
  if (ATokenIndex < 0) or (ATokenIndex >= Tokens.Count) then
    Exit;
  Token := Tokens.At(ATokenIndex);
  if not (Token.TokenType in SPLIT_TOKENS) then
    Exit;
  Result := True;
  if ATokenIndex = FJoined then
    SplitJoined
  else
  begin
    // FJoined is the last token, and so after this one
    Tokens.Truncate(ATokenIndex + 1);
    Tokens.DeleteParked;
    Tokens.NoteChanged(ATokenIndex);
    FJoined := -1;
    FSplitCount := FirstSplitFrom(ATokenIndex);
    if FSplitCount = Length(FSplits) then
      SetLength(FSplits, FSplitCount * 2 + SPLIT_GROWTH);
    FSplits[FSplitCount].TokenIndex := ATokenIndex;
    FSplits[FSplitCount].StartOffset := Token.StartOffset;
    FSplits[FSplitCount].JoinedType := Token.TokenType;
    FSplits[FSplitCount].JoinedEnd := Token.EndOffset;
    Inc(FSplitCount);
    Tokens.Reshape(ATokenIndex, gttGreater, OperatorText(gttGreater),
      Token.StartOffset + 1);
  end;
  MoveTo(Token.StartOffset + 1);
  EOFEmitted := False;
end;

procedure TGocciaLookAheadLexer.SplitOperator(const ATokenIndex: Integer);
var
  Token: TGocciaToken;
begin
  if not SplitGreater(ATokenIndex) then
    Exit;
  Token := Tokens.At(ATokenIndex);
  Tokens.Reshape(ATokenIndex, gttGreater, Token.Lexeme, Token.EndOffset, True);
end;

procedure TGocciaLookAheadLexer.UnsplitFrom(const ATokenIndex: Integer);
var
  First, StartOffset: Integer;
begin
  First := FirstSplitFrom(ATokenIndex);
  if (First >= FSplitCount) or (FSplits[First].TokenIndex >= Tokens.Count) or
     (FSplits[First].TokenIndex = FJoined) then
    Exit;
  StartOffset := FSplits[First].StartOffset;
  ParkFrom(FSplits[First].TokenIndex);
  MoveTo(StartOffset);
  EOFEmitted := False;
end;

function TGocciaLookAheadLexer.HasGoalSensitiveTokenSince(
  const ACount: Integer): Boolean;
begin
  Result := ACount < Tokens.Count;
end;

end.
