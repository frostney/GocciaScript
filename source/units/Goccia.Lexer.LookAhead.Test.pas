program Goccia.Lexer.LookAhead.Test;

{$I Goccia.inc}

uses
  SysUtils,

  TestingPascalLibrary,

  Goccia.Error,
  Goccia.Lexer,
  Goccia.Lexer.LookAhead,
  Goccia.TestSetup,
  Goccia.Token;

type
  TLookAheadLexerTests = class(TTestSuite)
  private
    FSeed: UInt32;
    function NextRandom(const ARange: Integer): Integer;
    // One scan, as text: the token, or the error, after which the lexer goes
    // back to where it was, as the parser puts it back.
    function ScanText(const ALexer: TGocciaLexer;
      const AGoal: TGocciaLexicalGoal): string;
    function TokensText(const ALexer: TGocciaLexer): string;
    procedure AssertSameAnswers(const ASource: string; const ASteps: Integer);
    procedure TestAnswersAsTheLexerItReadsFor;
    procedure TestGivesParkedTokensBackInOneStep;
    procedure TestReadsASlashUnderAnotherGoalAgain;
    procedure TestSplitOperatorKeepsWhatFollows;
    procedure TestErrorAfterATokenIsRaisedAgain;
    procedure TestEndTokensAtFindsParkedTokens;
    procedure TestSaysWhichTokensTheParseWouldKeep;
  public
    procedure SetupTests; override;
  end;

procedure TLookAheadLexerTests.SetupTests;
begin
  Test('Answers every call as the lexer it reads ahead for',
    TestAnswersAsTheLexerItReadsFor);
  Test('Gives parked tokens back in one step',
    TestGivesParkedTokensBackInOneStep);
  Test('Reads a slash again under another goal',
    TestReadsASlashUnderAnotherGoalAgain);
  Test('A split operator is whole for another scan',
    TestSplitOperatorKeepsWhatFollows);
  Test('An error after a token is raised again',
    TestErrorAfterATokenIsRaisedAgain);
  Test('EndTokensAt finds a parked token', TestEndTokensAtFindsParkedTokens);
  Test('Says which tokens the parse would have kept',
    TestSaysWhichTokensTheParseWouldKeep);
end;

function TLookAheadLexerTests.NextRandom(const ARange: Integer): Integer;
begin
  {$PUSH}{$Q-}{$R-}
  FSeed := FSeed * UInt32(1103515245) + UInt32(12345);
  {$POP}
  Result := Integer((FSeed shr 16) mod UInt32(ARange));
end;

function TokenText(const AToken: TGocciaToken): string;
begin
  Result := Format('%d %s %d-%d', [Ord(AToken.TokenType), AToken.Lexeme,
    AToken.StartOffset, AToken.EndOffset]);
end;

function TLookAheadLexerTests.ScanText(const ALexer: TGocciaLexer;
  const AGoal: TGocciaLexicalGoal): string;
var
  Checkpoint: TGocciaLexerCheckpoint;
begin
  Checkpoint := ALexer.CreateCheckpoint;
  try
    Result := TokenText(ALexer.ScanNextToken(AGoal));
  except
    on E: TGocciaLexerError do
    begin
      Result := Format('%s %d:%d', [E.Message, E.Line, E.Column]);
      ALexer.RestoreCheckpoint(Checkpoint);
    end;
  end;
end;

function TLookAheadLexerTests.TokensText(const ALexer: TGocciaLexer): string;
var
  I: Integer;
begin
  Result := '';
  for I := 0 to ALexer.Tokens.Count - 1 do
    Result := Result + TokenText(ALexer.Tokens.At(I)) + ';';
end;

// Both lexers are sent the same scans, checkpoints, rewinds and splits, at
// random, and have to give the same tokens and errors.
procedure TLookAheadLexerTests.AssertSameAnswers(const ASource: string;
  const ASteps: Integer);
const
  GOALS: array[0..2] of TGocciaLexicalGoal = (glgInputElementDiv,
    glgInputElementRegExp, glgInputElementTemplateTail);
  SLOTS = 4;
var
  Lexer: TGocciaLexer;
  LookAhead: TGocciaLookAheadLexer;
  Checkpoints, LookAheadCheckpoints: array[0..SLOTS - 1] of
    TGocciaLexerCheckpoint;
  Step, Slot, Index: Integer;
  Goal: TGocciaLexicalGoal;
begin
  Lexer := TGocciaLexer.Create(ASource, '<test>');
  LookAhead := TGocciaLookAheadLexer.Create(Lexer);
  try
    for Slot := 0 to SLOTS - 1 do
    begin
      Checkpoints[Slot] := Lexer.CreateCheckpoint;
      LookAheadCheckpoints[Slot] := LookAhead.CreateCheckpoint;
    end;
    for Step := 1 to ASteps do
    begin
      Slot := NextRandom(SLOTS);
      case NextRandom(10) of
        0:
          begin
            Checkpoints[Slot] := Lexer.CreateCheckpoint;
            LookAheadCheckpoints[Slot] := LookAhead.CreateCheckpoint;
          end;
        1:
          begin
            // A checkpoint that holds more tokens than the lexer does now is
            // no longer one of its own.
            Index := Checkpoints[Slot].TokenCount;
            if Index <= Lexer.Tokens.Count then
            begin
              Lexer.RestoreCheckpoint(Checkpoints[Slot]);
              LookAhead.RestoreCheckpoint(LookAheadCheckpoints[Slot]);
              for Index := 0 to SLOTS - 1 do
                if Checkpoints[Index].TokenCount > Lexer.Tokens.Count then
                begin
                  Checkpoints[Index] := Checkpoints[Slot];
                  LookAheadCheckpoints[Index] := LookAheadCheckpoints[Slot];
                end;
            end;
          end;
        2:
          begin
            Index := Lexer.Tokens.Count - 1;
            Expect<Boolean>(LookAhead.SplitGreater(Index)).ToBe(
              Lexer.SplitGreater(Index));
          end;
      else
        Goal := GOALS[NextRandom(2)];
        if (Lexer.Tokens.Count > 0) and (NextRandom(2) = 0) and
           (Lexer.Tokens.At(Lexer.Tokens.Count - 1).TokenType =
            gttRightBrace) then
          Goal := glgInputElementTemplateTail;
        Expect<string>(ScanText(LookAhead, Goal)).ToBe(
          ScanText(Lexer, Goal));
      end;
      Expect<Integer>(LookAhead.Tokens.Count).ToBe(Lexer.Tokens.Count);
    end;
    Expect<string>(TokensText(LookAhead)).ToBe(TokensText(Lexer));
  finally
    LookAhead.Free;
    Lexer.Free;
  end;
end;

procedure TLookAheadLexerTests.TestAnswersAsTheLexerItReadsFor;
const
  ROUNDS = 40;
  STEPS = 200;
var
  Round: Integer;
begin
  FSeed := 2882;
  for Round := 1 to ROUNDS do
  begin
    AssertSameAnswers('(a = b / c / d) => `x${ y / 2 }z${ {} }` + /re/g.y',
      STEPS);
    AssertSameAnswers('(a: A<B<C>>= 1, b: A<B<C<D>>>= 2) => a >>= b >>> 3 >= 4',
      STEPS);
    AssertSameAnswers('`a${ `b${ c }d` }e` + 1a + 2 + "abc', STEPS);
    AssertSameAnswers('[1) /* c */ ] { ( } / x' + #10 + '/ y /* open', STEPS);
  end;
end;

procedure TLookAheadLexerTests.TestGivesParkedTokensBackInOneStep;
var
  Lexer: TGocciaLexer;
  LookAhead: TGocciaLookAheadLexer;
  Checkpoint: TGocciaLexerCheckpoint;
  Before: string;
begin
  Lexer := TGocciaLexer.Create('(a / b) c', '<test>');
  LookAhead := TGocciaLookAheadLexer.Create(Lexer);
  try
    Checkpoint := LookAhead.CreateCheckpoint;
    repeat
    until LookAhead.ScanNextToken(glgInputElementDiv).TokenType = gttEOF;
    Before := TokensText(LookAhead);
    LookAhead.RestoreCheckpoint(Checkpoint);
    Expect<Integer>(LookAhead.Tokens.Count).ToBe(0);
    Expect<Integer>(LookAhead.Tokens.StoredCount).ToBe(7);
    LookAhead.UnparkThrough(4);
    Expect<Integer>(LookAhead.Tokens.Count).ToBe(5);
    Expect<Integer>(LookAhead.ScanOffset).ToBe(7);
    LookAhead.ScanNextToken(glgInputElementRegExp);
    LookAhead.ScanNextToken(glgInputElementRegExp);
    Expect<string>(TokensText(LookAhead)).ToBe(Before);
  finally
    LookAhead.Free;
    Lexer.Free;
  end;
end;

procedure TLookAheadLexerTests.TestReadsASlashUnderAnotherGoalAgain;
var
  Lexer: TGocciaLexer;
  LookAhead: TGocciaLookAheadLexer;
  Checkpoint: TGocciaLexerCheckpoint;
begin
  Lexer := TGocciaLexer.Create('/ b / c', '<test>');
  LookAhead := TGocciaLookAheadLexer.Create(Lexer);
  try
    Checkpoint := LookAhead.CreateCheckpoint;
    Expect<TGocciaTokenType>(LookAhead.ScanNextToken(
      glgInputElementDiv).TokenType).ToBe(gttSlash);
    LookAhead.ScanNextToken(glgInputElementDiv);
    LookAhead.RestoreCheckpoint(Checkpoint);
    Expect<TGocciaTokenType>(LookAhead.ScanNextToken(
      glgInputElementRegExp).TokenType).ToBe(gttRegex);
    Expect<Integer>(LookAhead.Tokens.StoredCount).ToBe(1);
    Expect<TGocciaTokenType>(LookAhead.ScanNextToken(
      glgInputElementDiv).TokenType).ToBe(gttIdentifier);
  finally
    LookAhead.Free;
    Lexer.Free;
  end;
end;

procedure TLookAheadLexerTests.TestSplitOperatorKeepsWhatFollows;
var
  Lexer: TGocciaLexer;
  LookAhead: TGocciaLookAheadLexer;
  Checkpoint: TGocciaLexerCheckpoint;
  Greater: TGocciaToken;
begin
  Lexer := TGocciaLexer.Create('a >= b', '<test>');
  LookAhead := TGocciaLookAheadLexer.Create(Lexer);
  try
    Checkpoint := LookAhead.CreateCheckpoint;
    LookAhead.ScanNextToken(glgInputElementDiv);
    LookAhead.ScanNextToken(glgInputElementDiv);
    LookAhead.SplitOperator(1);
    Greater := LookAhead.Tokens.At(1);
    Expect<TGocciaTokenType>(Greater.TokenType).ToBe(gttGreater);
    Expect<Boolean>(Greater.SplitOperator).ToBe(True);
    Expect<TGocciaTokenType>(LookAhead.ScanNextToken(
      glgInputElementDiv).TokenType).ToBe(gttAssign);
    Expect<TGocciaTokenType>(LookAhead.ScanNextToken(
      glgInputElementRegExp).TokenType).ToBe(gttIdentifier);

    // Another scan is given the operator, and can split it for itself: the
    // tokens after the '>' are still there.
    LookAhead.RestoreCheckpoint(Checkpoint);
    LookAhead.ScanNextToken(glgInputElementDiv);
    Expect<TGocciaTokenType>(LookAhead.ScanNextToken(
      glgInputElementDiv).TokenType).ToBe(gttGreaterEqual);
    Expect<Boolean>(LookAhead.SplitGreater(1)).ToBe(True);
    Expect<Boolean>(LookAhead.Tokens.At(1).SplitOperator).ToBe(False);
    Expect<Integer>(LookAhead.Tokens.StoredCount).ToBe(4);

    // One that reads on behind the whole operator scans the rest again.
    LookAhead.RestoreCheckpoint(Checkpoint);
    LookAhead.ScanNextToken(glgInputElementDiv);
    LookAhead.ScanNextToken(glgInputElementDiv);
    Expect<TGocciaTokenType>(LookAhead.ScanNextToken(
      glgInputElementRegExp).TokenType).ToBe(gttIdentifier);
    Expect<Integer>(LookAhead.Tokens.Count).ToBe(3);
    Expect<TGocciaTokenType>(LookAhead.Tokens.At(1).TokenType).ToBe(
      gttGreaterEqual);
  finally
    LookAhead.Free;
    Lexer.Free;
  end;
end;

procedure TLookAheadLexerTests.TestErrorAfterATokenIsRaisedAgain;
var
  Lexer: TGocciaLexer;
  LookAhead: TGocciaLookAheadLexer;
  First: string;
begin
  Lexer := TGocciaLexer.Create('1a', '<test>');
  LookAhead := TGocciaLookAheadLexer.Create(Lexer);
  try
    First := ScanText(LookAhead, glgInputElementRegExp);
    Expect<Boolean>(Pos('immediately after a numeric literal', First) > 0).ToBe(
      True);
    // The number stands parked, and does not scan the next time either.
    Expect<Integer>(LookAhead.Tokens.Count).ToBe(0);
    Expect<Integer>(LookAhead.Tokens.StoredCount).ToBe(1);
    Expect<string>(ScanText(LookAhead, glgInputElementRegExp)).ToBe(First);
  finally
    LookAhead.Free;
    Lexer.Free;
  end;
end;

procedure TLookAheadLexerTests.TestEndTokensAtFindsParkedTokens;
var
  Lexer: TGocciaLexer;
  LookAhead: TGocciaLookAheadLexer;
begin
  Lexer := TGocciaLexer.Create('(a, (b), (c))', '<test>');
  LookAhead := TGocciaLookAheadLexer.Create(Lexer);
  try
    repeat
    until LookAhead.ScanNextToken(glgInputElementDiv).TokenType = gttEOF;
    // The '(' of (b)
    Expect<Boolean>(LookAhead.EndTokensAt(4, gttLeftParen)).ToBe(True);
    Expect<Integer>(LookAhead.Tokens.Count).ToBe(4);
    Expect<Integer>(LookAhead.ScanOffset).ToBe(5);
    // The '(' of (c), which is parked now
    Expect<Boolean>(LookAhead.EndTokensAt(9, gttLeftParen)).ToBe(True);
    Expect<Integer>(LookAhead.Tokens.Count).ToBe(8);
    // No token starts there, and another type does.
    Expect<Boolean>(LookAhead.EndTokensAt(3, gttLeftParen)).ToBe(False);
    Expect<Boolean>(LookAhead.EndTokensAt(5, gttLeftParen)).ToBe(False);
  finally
    LookAhead.Free;
    Lexer.Free;
  end;
end;

// A probe that read a '/', a template's substitution or a '>' split for a type
// gives back that token and what follows it; any other keeps what it read.
procedure TLookAheadLexerTests.TestSaysWhichTokensTheParseWouldKeep;
var
  Lexer: TGocciaLexer;
  LookAhead: TGocciaLookAheadLexer;

  // A probe from the token at AFrom that reads up to the one at ATo.
  procedure Probe(const AFrom, ATo: Integer);
  begin
    while LookAhead.Tokens.Count <= ATo do
      LookAhead.ScanNextToken(glgInputElementDiv);
    LookAhead.NoteKeptByParse(AFrom);
  end;

begin
  Lexer := TGocciaLexer.Create('a b c / d e f >= g', '<test>');
  LookAhead := TGocciaLookAheadLexer.Create(Lexer);
  try
    Expect<Integer>(LookAhead.KeptByParseTo).ToBe(-1);
    Probe(0, 1);
    Expect<Integer>(LookAhead.KeptByParseTo).ToBe(2);
    // The '/' is among what this one read, and so among what the next did.
    Probe(1, 4);
    Expect<Integer>(LookAhead.KeptByParseTo).ToBe(2);
    Probe(2, 5);
    Expect<Integer>(LookAhead.KeptByParseTo).ToBe(2);
    // From behind the '/' on nothing is read otherwise.
    Probe(4, 6);
    Expect<Integer>(LookAhead.KeptByParseTo).ToBe(12);
    Probe(5, 7);
    Expect<Integer>(LookAhead.KeptByParseTo).ToBe(14);
  finally
    LookAhead.Free;
    Lexer.Free;
  end;

  Lexer := TGocciaLexer.Create('a > b >= c d', '<test>');
  LookAhead := TGocciaLookAheadLexer.Create(Lexer);
  try
    Probe(0, 3);
    Expect<Integer>(LookAhead.KeptByParseTo).ToBe(6);
    LookAhead.Free;
    LookAhead := TGocciaLookAheadLexer.Create(Lexer);
    while LookAhead.Tokens.Count <= 3 do
      LookAhead.ScanNextToken(glgInputElementDiv);
    Expect<Boolean>(LookAhead.SplitGreater(3)).ToBe(True);
    Probe(0, 5);
    Expect<Integer>(LookAhead.KeptByParseTo).ToBe(6);
    Probe(1, 6);
    Expect<Integer>(LookAhead.KeptByParseTo).ToBe(6);
  finally
    LookAhead.Free;
    Lexer.Free;
  end;

  Lexer := TGocciaLexer.Create('`a${ b } `', '<test>');
  LookAhead := TGocciaLookAheadLexer.Create(Lexer);
  try
    Probe(0, 2);
    Expect<Integer>(LookAhead.KeptByParseTo).ToBe(-1);
  finally
    LookAhead.Free;
    Lexer.Free;
  end;
end;

begin
  TestRunnerProgram.AddSuite(TLookAheadLexerTests.Create('Look-ahead lexer'));
  RunGocciaTests;
  ExitCode := TestResultToExitCode;
end.
