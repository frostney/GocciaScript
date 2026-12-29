unit Goccia.Parser.TypeTokenCounts;

{$I Goccia.inc}

interface

uses
  Goccia.Token;

type
  // One '?' or ':', by the index of its token, and how many more '?' than ':'
  // there are up to and including it among those at its depth.
  TGocciaTypeTokenMark = record
    TokenIndex: Integer;
    Balance: Integer;
  end;
  TGocciaTypeTokenMarks = record
    Items: array of TGocciaTypeTokenMark;
    Count: Integer;
  end;

  // Where a token stands: how many '(', '[' and '{' come before it less how
  // many ')', ']' and '}', from the first token counted; and the same for '['
  // and templates alone. The '}' after a template's substitution lowers
  // Depth, since the '${' is part of a template token, so it can be below
  // zero.
  TGocciaTypeTokenPlace = record
    Depth: Integer;
    Keys: Integer;
  end;

  // The '=' tokens a type holds: none; only the second token of operators
  // such as '>=' that are kept as two (TGocciaToken.SplitOperator), which is a
  // '=>' in `a >=> b`, each in square brackets or a template, or not; or an '='
  // of its own.
  TGocciaTypeAssigns = (taNone, taOperatorInKey, taOperator, taAssign);

  // Answers what the arrow probe asks of a return type it read
  // (TGocciaParser.ReturnTypedArrowClosesConsequents) from the tokens alone,
  // for any number of types in one token list: each token is counted once
  // while the list keeps it, however many types it is in.
  TGocciaTypeTokenCounts = class
  private
    FTokens: TGocciaTokenList;
    // The tokens counted, which the list keeps since truncation FStamp.
    FFrom: Integer;
    FTo: Integer;
    FStamp: Integer;
    // The place of each token counted, and of the one after them.
    FPlaces: array of TGocciaTypeTokenPlace;
    FPlace: TGocciaTypeTokenPlace;
    // The '?' and ':' at each depth (MarksIndex), in token order.
    FMarks: array of TGocciaTypeTokenMarks;
    // The index of each '=', in order, and of each '=>' that stands right after
    // a '>': it can be an operator's '=' and a '>', as in `a >=> b`. Whether one
    // is part of an operator is asked anew for each type: a later reader can
    // split the operator for itself.
    FAssigns: array of Integer;
    FAssignCount: Integer;
    class function MarksIndex(const ADepth: Integer): Integer; static; inline;
    procedure AddMark(const ATokenIndex, AStep: Integer);
    procedure CountUpTo(const ATo: Integer);
    procedure ForgetFrom(const ATokenIndex: Integer);
    // The balance at ADepth of the marks before ATokenIndex.
    function BalanceBefore(const ADepth, ATokenIndex: Integer): Integer;
  public
    constructor Create(const ATokens: TGocciaTokenList);
    // About the tokens from AStart up to AEnd: whether as many '?' as ':'
    // stand at AStart's depth, and which '=' are among them.
    procedure Query(const AStart, AEnd: Integer;
      out AQuestionsPairUp: Boolean; out AAssigns: TGocciaTypeAssigns);
  end;

implementation

const
  INITIAL_CAPACITY = 16;
  FIRST_MARKS = 4;

constructor TGocciaTypeTokenCounts.Create(const ATokens: TGocciaTokenList);
begin
  inherited Create;
  FTokens := ATokens;
end;

class function TGocciaTypeTokenCounts.MarksIndex(
  const ADepth: Integer): Integer;
begin
  if ADepth >= 0 then
    Result := ADepth * 2
  else
    Result := -ADepth * 2 - 1;
end;

procedure TGocciaTypeTokenCounts.AddMark(const ATokenIndex, AStep: Integer);
var
  Index: Integer;
begin
  Index := MarksIndex(FPlace.Depth);
  if Index >= Length(FMarks) then
    SetLength(FMarks, Index * 2 + INITIAL_CAPACITY);
  with FMarks[Index] do
  begin
    if Count = Length(Items) then
      SetLength(Items, Count * 2 + FIRST_MARKS);
    Items[Count].TokenIndex := ATokenIndex;
    Items[Count].Balance := AStep;
    if Count > 0 then
      Inc(Items[Count].Balance, Items[Count - 1].Balance);
    Inc(Count);
  end;
end;

procedure TGocciaTypeTokenCounts.CountUpTo(const ATo: Integer);
var
  I: Integer;
begin
  if ATo - FFrom > Length(FPlaces) then
    SetLength(FPlaces, (ATo - FFrom) * 2 + INITIAL_CAPACITY);
  for I := FTo to ATo - 1 do
  begin
    FPlaces[I - FFrom] := FPlace;
    case FTokens.At(I).TokenType of
      gttLeftParen, gttLeftBrace:
        Inc(FPlace.Depth);
      gttRightParen, gttRightBrace:
        Dec(FPlace.Depth);
      gttLeftBracket:
        begin
          Inc(FPlace.Depth);
          Inc(FPlace.Keys);
        end;
      gttRightBracket:
        begin
          Dec(FPlace.Depth);
          Dec(FPlace.Keys);
        end;
      gttTemplateHead:
        Inc(FPlace.Keys);
      gttTemplateTail:
        Dec(FPlace.Keys);
      gttQuestion:
        AddMark(I, 1);
      gttColon:
        AddMark(I, -1);
      gttAssign, gttArrow:
        if (FTokens.At(I).TokenType = gttAssign) or
           ((I > FFrom) and (FTokens.At(I - 1).TokenType = gttGreater) and
            (FTokens.At(I - 1).EndOffset = FTokens.At(I).StartOffset)) then
        begin
          if FAssignCount = Length(FAssigns) then
            SetLength(FAssigns, FAssignCount * 2 + INITIAL_CAPACITY);
          FAssigns[FAssignCount] := I;
          Inc(FAssignCount);
        end;
    end;
  end;
  FTo := ATo;
end;

procedure TGocciaTypeTokenCounts.ForgetFrom(const ATokenIndex: Integer);
var
  Index: Integer;
begin
  while FTo > ATokenIndex do
  begin
    Dec(FTo);
    FPlace := FPlaces[FTo - FFrom];
    Index := MarksIndex(FPlace.Depth);
    if Index < Length(FMarks) then
      with FMarks[Index] do
        if (Count > 0) and (Items[Count - 1].TokenIndex = FTo) then
          Dec(Count);
  end;
  while (FAssignCount > 0) and (FAssigns[FAssignCount - 1] >= FTo) do
    Dec(FAssignCount);
end;

function TGocciaTypeTokenCounts.BalanceBefore(const ADepth,
  ATokenIndex: Integer): Integer;
var
  Index, Low, High, Middle: Integer;
begin
  Index := MarksIndex(ADepth);
  if Index >= Length(FMarks) then
    Exit(0);
  with FMarks[Index] do
  begin
    Low := 0;
    High := Count;
    while Low < High do
    begin
      Middle := (Low + High) div 2;
      if Items[Middle].TokenIndex < ATokenIndex then
        Low := Middle + 1
      else
        High := Middle;
    end;
    if Low = 0 then
      Result := 0
    else
      Result := Items[Low - 1].Balance;
  end;
end;

procedure TGocciaTypeTokenCounts.Query(const AStart, AEnd: Integer;
  out AQuestionsPairUp: Boolean; out AAssigns: TGocciaTypeAssigns);
var
  Kept, Low, High, Middle: Integer;
  Start: TGocciaTypeTokenPlace;
begin
  Kept := FTokens.KeptSince(FStamp);
  FStamp := FTokens.TruncationStamp;
  if (FTo = FFrom) or (AStart < FFrom) or (Kept <= FFrom) then
  begin
    ForgetFrom(FFrom);
    FFrom := AStart;
    FTo := AStart;
    FPlace := Default(TGocciaTypeTokenPlace);
  end
  else if Kept < FTo then
    ForgetFrom(Kept);
  if AEnd > FTo then
    CountUpTo(AEnd);
  AQuestionsPairUp := True;
  AAssigns := taNone;
  if AStart >= AEnd then
    Exit;
  Start := FPlaces[AStart - FFrom];
  AQuestionsPairUp :=
    BalanceBefore(Start.Depth, AStart) = BalanceBefore(Start.Depth, AEnd);
  Low := 0;
  High := FAssignCount;
  while Low < High do
  begin
    Middle := (Low + High) div 2;
    if FAssigns[Middle] < AStart then
      Low := Middle + 1
    else
      High := Middle;
  end;
  while (Low < FAssignCount) and (FAssigns[Low] < AEnd) do
  begin
    if (FAssigns[Low] = AStart) or
       not FTokens.At(FAssigns[Low] - 1).SplitOperator then
    begin
      // A '=>' whose '>' a type has read since is one.
      if FTokens.At(FAssigns[Low]).TokenType = gttArrow then
      begin
        Inc(Low);
        Continue;
      end;
      AAssigns := taAssign;
      Exit;
    end;
    if FPlaces[FAssigns[Low] - FFrom].Keys = Start.Keys then
      AAssigns := taOperator
    else if AAssigns = taNone then
      AAssigns := taOperatorInKey;
    Inc(Low);
  end;
end;

end.
