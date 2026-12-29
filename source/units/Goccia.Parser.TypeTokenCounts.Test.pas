program Goccia.Parser.TypeTokenCounts.Test;

{$I Goccia.inc}

uses
  SysUtils,

  TestingPascalLibrary,

  Goccia.Parser.TypeTokenCounts,
  Goccia.TestSetup,
  Goccia.Token;

type
  TTypeTokenCountsTests = class(TTestSuite)
  private
    FSeed: UInt32;
    function NextRandom(const ARange: Integer): Integer;
    procedure AddTokens(const ATokens: TGocciaTokenList; const AText: string);
    procedure AssertCounts(const ACounts: TGocciaTypeTokenCounts;
      const ATokens: TGocciaTokenList; const AStart, AEnd: Integer);
    procedure TestAnswersAsCountingTheTokensOfEachType;
    procedure TestTellsAnOperatorFromAnAssignment;
  public
    procedure SetupTests; override;
  end;

procedure TTypeTokenCountsTests.SetupTests;
begin
  Test('Answers as counting the tokens of each type does',
    TestAnswersAsCountingTheTokensOfEachType);
  Test('Tells the = of an operator from one of its own',
    TestTellsAnOperatorFromAnAssignment);
end;

function TTypeTokenCountsTests.NextRandom(const ARange: Integer): Integer;
begin
  {$PUSH}{$Q-}{$R-}
  FSeed := FSeed * UInt32(1103515245) + UInt32(12345);
  {$POP}
  Result := Integer((FSeed shr 16) mod UInt32(ARange));
end;

procedure TTypeTokenCountsTests.AddTokens(const ATokens: TGocciaTokenList;
  const AText: string);
var
  I, Offset: Integer;
  TokenType: TGocciaTokenType;
begin
  for I := 1 to Length(AText) do
  begin
    case AText[I] of
      '(': TokenType := gttLeftParen;
      ')': TokenType := gttRightParen;
      '[': TokenType := gttLeftBracket;
      ']': TokenType := gttRightBracket;
      '?': TokenType := gttQuestion;
      ':': TokenType := gttColon;
      '=': TokenType := gttAssign;
      '>': TokenType := gttGreater;
    else
      TokenType := gttIdentifier;
    end;
    Offset := ATokens.Count;
    ATokens.Add(TokenType, AText[I], Offset, Offset + 1);
  end;
end;

procedure TTypeTokenCountsTests.AssertCounts(
  const ACounts: TGocciaTypeTokenCounts; const ATokens: TGocciaTokenList;
  const AStart, AEnd: Integer);
var
  I, Depth, Balance: Integer;
  HasAssign, PairUp: Boolean;
  Assigns: TGocciaTypeAssigns;
begin
  Depth := 0;
  Balance := 0;
  HasAssign := False;
  for I := AStart to AEnd - 1 do
    case ATokens.At(I).TokenType of
      gttLeftParen, gttLeftBracket:
        Inc(Depth);
      gttRightParen, gttRightBracket:
        Dec(Depth);
      gttQuestion:
        if Depth = 0 then
          Inc(Balance);
      gttColon:
        if Depth = 0 then
          Dec(Balance);
      gttAssign:
        HasAssign := True;
    end;
  ACounts.Query(AStart, AEnd, PairUp, Assigns);
  Expect<Boolean>(PairUp).ToBe(Balance = 0);
  Expect<Boolean>(Assigns = taAssign).ToBe(HasAssign);
end;

// Types that start and end anywhere, while the list loses tokens from its end
// and gets others.
procedure TTypeTokenCountsTests.TestAnswersAsCountingTheTokensOfEachType;
const
  LETTERS = 'ab()[]?::=';
  ROUNDS = 2000;
var
  Tokens: TGocciaTokenList;
  Counts: TGocciaTypeTokenCounts;
  Round, First, Last: Integer;
begin
  FSeed := 3728;
  Tokens := TGocciaTokenList.Create(nil);
  Counts := TGocciaTypeTokenCounts.Create(Tokens);
  try
    for Round := 1 to ROUNDS do
    begin
      if (NextRandom(8) = 0) and (Tokens.Count > 0) then
        Tokens.Truncate(NextRandom(Tokens.Count));
      repeat
        AddTokens(Tokens, LETTERS[NextRandom(Length(LETTERS)) + 1]);
      until NextRandom(4) = 0;
      First := NextRandom(Tokens.Count);
      Last := First + NextRandom(Tokens.Count - First + 1);
      AssertCounts(Counts, Tokens, First, Last);
    end;
  finally
    Counts.Free;
    Tokens.Free;
  end;
end;

procedure TTypeTokenCountsTests.TestTellsAnOperatorFromAnAssignment;
var
  Tokens: TGocciaTokenList;
  Counts: TGocciaTypeTokenCounts;
  PairUp: Boolean;
  Assigns: TGocciaTypeAssigns;
begin
  Tokens := TGocciaTokenList.Create(nil);
  Counts := TGocciaTypeTokenCounts.Create(Tokens);
  try
    AddTokens(Tokens, 'a>=b[a>=b]');
    Counts.Query(0, 4, PairUp, Assigns);
    Expect<Boolean>(Assigns = taAssign).ToBe(True);

    // Both are the parts of an operator now, which the counts have read.
    Tokens.Reshape(1, gttGreater, '>', 2, True);
    Tokens.Reshape(6, gttGreater, '>', 7, True);
    Counts.Query(0, 10, PairUp, Assigns);
    Expect<Boolean>(Assigns = taOperator).ToBe(True);
    Counts.Query(3, 10, PairUp, Assigns);
    Expect<Boolean>(Assigns = taOperatorInKey).ToBe(True);
    Counts.Query(3, 6, PairUp, Assigns);
    Expect<Boolean>(Assigns = taNone).ToBe(True);

    // A reader of a type splits the first for itself.
    Tokens.Reshape(1, gttGreater, '>', 2);
    Counts.Query(0, 10, PairUp, Assigns);
    Expect<Boolean>(Assigns = taAssign).ToBe(True);

    // The second part of the operator in `a >=> b` is a '=>'.
    Tokens.Truncate(0);
    AddTokens(Tokens, 'a>');
    Tokens.Add(gttArrow, '=>', 2, 4);
    AddTokens(Tokens, 'b');
    Counts.Query(0, 4, PairUp, Assigns);
    Expect<Boolean>(Assigns = taNone).ToBe(True);
    Tokens.Reshape(1, gttGreater, '>', 2, True);
    Counts.Query(0, 4, PairUp, Assigns);
    Expect<Boolean>(Assigns = taOperator).ToBe(True);
    Counts.Query(3, 4, PairUp, Assigns);
    Expect<Boolean>(Assigns = taNone).ToBe(True);
    // After a '>' that a type reads for itself it is an arrow, and no '='.
    Tokens.Reshape(1, gttGreater, '>', 2);
    Counts.Query(0, 4, PairUp, Assigns);
    Expect<Boolean>(Assigns = taNone).ToBe(True);
  finally
    Counts.Free;
    Tokens.Free;
  end;
end;

begin
  TestRunnerProgram.AddSuite(
    TTypeTokenCountsTests.Create('Type token counts'));
  RunGocciaTests;
  ExitCode := TestResultToExitCode;
end.
