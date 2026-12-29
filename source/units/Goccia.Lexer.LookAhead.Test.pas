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
    // back to where it was, as the parser mostly puts it back, or with AGoBack
    // False stays past the text that did not scan.
    function ScanText(const ALexer: TGocciaLexer;
      const AGoal: TGocciaLexicalGoal; const AGoBack: Boolean = True): string;
    function TokensText(const ALexer: TGocciaLexer): string;
    procedure AssertSameAnswers(const ASource: string; const ASteps: Integer);
    procedure TestAnswersAsTheLexerItReadsFor;
    procedure TestGivesParkedTokensBackInOneStep;
    procedure TestAGroupKeepsHowItsOperatorsWereRead;
    procedure TestReadsASlashUnderAnotherGoalAgain;
    procedure TestSplitOperatorKeepsWhatFollows;
    procedure TestSplitOperatorSaysWhereTheOperatorEnds;
    procedure TestErrorAfterATokenIsRaisedAgain;
    procedure TestEndTokensAtFindsParkedTokens;
    // The tokens from AFrom up to ATo as a reader by index gets them, with the
    // operators that the running probe read whole: '' when there are none.
    function WholeText(const ALexer: TGocciaLookAheadLexer;
      const AFrom, ATo: Integer): string;
    procedure TestSettlesHowARangeWasRead;
    procedure TestSaysWhichTokensTheParseWouldHave;
    procedure TestKeepTokensParksTheRest;
  public
    procedure SetupTests; override;
  end;

procedure TLookAheadLexerTests.SetupTests;
begin
  Test('Answers every call as the lexer it reads ahead for',
    TestAnswersAsTheLexerItReadsFor);
  Test('Gives parked tokens back in one step',
    TestGivesParkedTokensBackInOneStep);
  Test('A group keeps how its operators were read',
    TestAGroupKeepsHowItsOperatorsWereRead);
  Test('Reads a slash again under another goal',
    TestReadsASlashUnderAnotherGoalAgain);
  Test('A split operator is whole for another scan',
    TestSplitOperatorKeepsWhatFollows);
  Test('Says where a split operator ends',
    TestSplitOperatorSaysWhereTheOperatorEnds);
  Test('An error after a token is raised again',
    TestErrorAfterATokenIsRaisedAgain);
  Test('EndTokensAt finds a parked token', TestEndTokensAtFindsParkedTokens);
  Test('Gives a range of tokens with its operators as they were read',
    TestSettlesHowARangeWasRead);
  Test('Says which tokens the parse would have',
    TestSaysWhichTokensTheParseWouldHave);
  Test('KeepTokens parks the tokens it leaves out',
    TestKeepTokensParksTheRest);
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
  const AGoal: TGocciaLexicalGoal; const AGoBack: Boolean): string;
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
      if AGoBack then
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
  GoBack: Boolean;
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
        GoBack := NextRandom(2) = 0;
        Expect<string>(ScanText(LookAhead, Goal, GoBack)).ToBe(
          ScanText(Lexer, Goal, GoBack));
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
  ROUNDS = 200;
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
    AssertSameAnswers('{ [ "a' + #10 + ' b >= 1 ] / "c' + #10 + '} >>= `${ d',
      STEPS);
  end;
end;

// The parse's own lexer would scan a group again for each probe, so a probe that
// steps over one read its operators as the scan that recorded the group did,
// whatever another reader made of them since.
procedure TLookAheadLexerTests.TestAGroupKeepsHowItsOperatorsWereRead;
var
  Lexer: TGocciaLexer;
  LookAhead: TGocciaLookAheadLexer;
  EndOffset: Integer;

  procedure ReadTo(const AIndex: Integer);
  begin
    while LookAhead.Tokens.Count <= AIndex do
      LookAhead.ScanNextToken(glgInputElementDiv);
  end;

begin
  // Tokens 0 to 6 with the '>=' in two: ( a < b > = )
  Lexer := TGocciaLexer.Create('(a < b >= ) c', '<test>');
  LookAhead := TGocciaLookAheadLexer.Create(Lexer);
  try
    LookAhead.StartProbe;
    ReadTo(4);
    LookAhead.SplitOperator(4, EndOffset);
    ReadTo(6);
    LookAhead.KeepGroupReads(0, 6);
    LookAhead.KeepTokens(0);

    LookAhead.StartProbe;
    ReadTo(4);
    Expect<Boolean>(LookAhead.SplitGreater(4)).ToBe(True);
    ReadTo(6);
    Expect<string>(WholeText(LookAhead, 1, 6)).ToBe('');
    Expect<Boolean>(LookAhead.NoteKept(0, 0, False)).ToBe(False);
    Expect<Integer>(LookAhead.KeptTo).ToBe(5);
    LookAhead.KeepTokens(1);

    LookAhead.StartProbe;
    LookAhead.UnparkGroup(0, 6);
    Expect<string>(WholeText(LookAhead, 1, 6)).ToBe(
      '( a < b >= ) ');
    Expect<Boolean>(LookAhead.NoteKept(0, 0, False)).ToBe(True);
    Expect<Integer>(LookAhead.KeptTo).ToBe(10);

    // Recorded again, as the type read it: only as far as the group goes.
    LookAhead.KeepTokens(0);
    LookAhead.StartProbe;
    ReadTo(4);
    LookAhead.SplitGreater(4);
    ReadTo(7);
    LookAhead.KeepGroupReads(0, 6);
    LookAhead.KeepGroupReads(1, 3);
    LookAhead.KeepTokens(1);
    LookAhead.StartProbe;
    LookAhead.UnparkGroup(1, 3);
    Expect<Boolean>(LookAhead.NoteKept(0, 0, False)).ToBe(True);
    LookAhead.KeepTokens(1);
    LookAhead.UnparkGroup(0, 6);
    Expect<string>(WholeText(LookAhead, 1, 6)).ToBe('');
    Expect<Boolean>(LookAhead.NoteKept(0, 0, False)).ToBe(False);
    Expect<Integer>(LookAhead.KeptTo).ToBe(5);
  finally
    LookAhead.Free;
    Lexer.Free;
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
    LookAhead.UnparkGroup(0, 4);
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
  EndOffset: Integer;
begin
  Lexer := TGocciaLexer.Create('a >= b', '<test>');
  LookAhead := TGocciaLookAheadLexer.Create(Lexer);
  try
    Checkpoint := LookAhead.CreateCheckpoint;
    LookAhead.ScanNextToken(glgInputElementDiv);
    LookAhead.ScanNextToken(glgInputElementDiv);
    Expect<Boolean>(LookAhead.SplitOperator(1, EndOffset)).ToBe(True);
    Expect<Integer>(EndOffset).ToBe(4);
    Greater := LookAhead.Tokens.At(1);
    Expect<TGocciaTokenType>(Greater.TokenType).ToBe(gttGreater);
    Expect<Boolean>(Greater.SplitOperator).ToBe(True);
    Expect<TGocciaTokenType>(LookAhead.SplitOperatorType(1)).ToBe(
      gttGreaterEqual);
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

// The operator a scan steps past in one go: where its last token ends, and which
// ones stay whole.
procedure TLookAheadLexerTests.TestSplitOperatorSaysWhereTheOperatorEnds;

  // The source 'a', AOperator and 'b', after a scan that read the first two.
  procedure AssertSplit(const AOperator: string; const ASplits: Boolean;
    const AType: TGocciaTokenType; const AEnd: Integer);
  var
    Lexer: TGocciaLexer;
    LookAhead: TGocciaLookAheadLexer;
    EndOffset: Integer;
  begin
    Lexer := TGocciaLexer.Create('a ' + AOperator + ' b', '<test>');
    LookAhead := TGocciaLookAheadLexer.Create(Lexer);
    try
      LookAhead.ScanNextToken(glgInputElementDiv);
      LookAhead.ScanNextToken(glgInputElementDiv);
      Expect<Boolean>(LookAhead.SplitOperator(1, EndOffset)).ToBe(ASplits);
      Expect<Boolean>(LookAhead.Tokens.At(1).SplitOperator).ToBe(ASplits);
      if not ASplits then
      begin
        Expect<TGocciaTokenType>(LookAhead.Tokens.At(1).TokenType).ToBe(AType);
        Exit;
      end;
      Expect<TGocciaTokenType>(LookAhead.SplitOperatorType(1)).ToBe(AType);
      Expect<Integer>(EndOffset).ToBe(AEnd);
      // It answers the same where the operator is split already.
      EndOffset := 0;
      Expect<Boolean>(LookAhead.SplitOperator(1, EndOffset)).ToBe(True);
      Expect<Integer>(EndOffset).ToBe(AEnd);
    finally
      LookAhead.Free;
      Lexer.Free;
    end;
  end;

begin
  AssertSplit('>=', True, gttGreaterEqual, 4);
  AssertSplit('>>=', True, gttRightShiftAssign, 5);
  AssertSplit('>>>=', True, gttUnsignedRightShiftAssign, 6);
  // The '=' is read with the '>' after it, as a '=>'.
  AssertSplit('>=>', True, gttGreaterEqual, 3);
  // The rest would be read as '==', '=>=' or '=>>'.
  AssertSplit('>==', False, gttGreaterEqual, 0);
  AssertSplit('>=>=', False, gttGreaterEqual, 0);
  AssertSplit('>=>>', False, gttGreaterEqual, 0);
  // No '=' ends these.
  AssertSplit('>', False, gttGreater, 0);
  AssertSplit('>>', False, gttRightShift, 0);
  AssertSplit('+=', False, gttPlusAssign, 0);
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

// The tokens around and in a range with the operators the running probe read
// whole put together again, or nothing when none of them is split.
function TLookAheadLexerTests.WholeText(const ALexer: TGocciaLookAheadLexer;
  const AFrom, ATo: Integer): string;
var
  Whole: TGocciaTokenList;
  I: Integer;
begin
  Result := '';
  ALexer.SettleOperators(AFrom, ATo);
  Whole := ALexer.TokensWithWholeOperators(AFrom, ATo);
  if not Assigned(Whole) then
    Exit;
  try
    for I := 0 to Whole.Count - 1 do
      Result := Result + Whole[I].Lexeme + ' ';
  finally
    Whole.Free;
  end;
end;

procedure TLookAheadLexerTests.TestSettlesHowARangeWasRead;
var
  Lexer: TGocciaLexer;
  LookAhead: TGocciaLookAheadLexer;
  EndOffset: Integer;
  Raised: Boolean;

  procedure Start(const ASource: string);
  begin
    FreeAndNil(LookAhead);
    FreeAndNil(Lexer);
    Lexer := TGocciaLexer.Create(ASource, 'test.ts');
    LookAhead := TGocciaLookAheadLexer.Create(Lexer);
    LookAhead.StartAt(0);
    LookAhead.StartProbe;
  end;

  procedure ReadTo(const AIndex: Integer);
  begin
    while LookAhead.Tokens.Count <= AIndex do
      LookAhead.ScanNextToken(glgInputElementDiv);
  end;

begin
  Lexer := nil;
  LookAhead := nil;
  try
    // The token before the range and the one after it stand around it.
    Start('a b >= c >=> d >>= e');
    ReadTo(2);
    LookAhead.SplitOperator(2, EndOffset);
    ReadTo(5);
    LookAhead.SplitOperator(5, EndOffset);
    ReadTo(8);
    Expect<Boolean>(LookAhead.SplitGreater(8)).ToBe(True);
    ReadTo(10);
    Expect<string>(WholeText(LookAhead, 1, 10)).ToBe(
      'a b >= c >= > d > >= e ');
    Expect<string>(WholeText(LookAhead, 7, 10)).ToBe('');

    // One probe reads the '>=' whole, a later one its '>' for a type: each
    // range says how the probe that runs read it.
    Start('( a >= b )');
    ReadTo(2);
    LookAhead.SplitOperator(2, EndOffset);
    ReadTo(5);
    LookAhead.KeepGroupReads(0, 6);
    LookAhead.KeepTokens(1);
    LookAhead.StartProbe;
    ReadTo(2);
    Expect<Boolean>(LookAhead.SplitGreater(2)).ToBe(True);
    ReadTo(5);
    Expect<string>(WholeText(LookAhead, 1, 5)).ToBe('');
    LookAhead.KeepTokens(1);
    LookAhead.StartProbe;
    LookAhead.UnparkGroup(0, 5);
    Expect<string>(WholeText(LookAhead, 1, 5)).ToBe('( a >= b ) ');

    // The group's record names the first operator read each way. How the
    // third was read is not known once another probe read it otherwise.
    Start('( a >= b >= c >= d )');
    ReadTo(2);
    LookAhead.SplitGreater(2);
    ReadTo(5);
    LookAhead.SplitOperator(5, EndOffset);
    ReadTo(8);
    LookAhead.SplitOperator(8, EndOffset);
    ReadTo(11);
    LookAhead.KeepGroupReads(0, 12);
    LookAhead.NoteReadByType(8);
    LookAhead.KeepTokens(1);
    LookAhead.StartProbe;
    LookAhead.UnparkGroup(0, 11);
    Raised := False;
    try
      LookAhead.SettleOperators(1, 11);
    except
      on E: EGocciaLookAheadUnsuited do
        Raised := True;
    end;
    Expect<Boolean>(Raised).ToBe(True);
  finally
    LookAhead.Free;
    Lexer.Free;
  end;
end;

// After a probe the parse's own lexer has the tokens it had and those the probe
// read, up to an operator split for a type; and none of the new ones when one
// of them is a '/' or the end of a substitution that starts among them.
procedure TLookAheadLexerTests.TestSaysWhichTokensTheParseWouldHave;
var
  Lexer: TGocciaLexer;
  LookAhead: TGocciaLookAheadLexer;
  EndOffset: Integer;

  procedure Start(const ASource: string);
  begin
    LookAhead.Free;
    Lexer.Free;
    Lexer := TGocciaLexer.Create(ASource, '<test>');
    LookAhead := TGocciaLookAheadLexer.Create(Lexer);
  end;

  procedure ReadTo(const AIndex: Integer);
  begin
    while LookAhead.Tokens.Count <= AIndex do
      LookAhead.ScanNextToken(glgInputElementDiv);
  end;

begin
  Lexer := nil;
  LookAhead := nil;
  try
    Start('a b c / d e f g');
    ReadTo(1);
    Expect<Boolean>(LookAhead.NoteKept(0, 0, False)).ToBe(True);
    Expect<Integer>(LookAhead.KeptTo).ToBe(2);
    // The '/' is among the new tokens of this one, and so of the next.
    ReadTo(4);
    Expect<Boolean>(LookAhead.NoteKept(1, 3, False)).ToBe(False);
    Expect<Integer>(LookAhead.KeptTo).ToBe(2);
    ReadTo(5);
    Expect<Boolean>(LookAhead.NoteKept(2, 3, False)).ToBe(False);
    Expect<Integer>(LookAhead.KeptTo).ToBe(2);
    // The parse has read the '/' itself.
    ReadTo(6);
    Expect<Boolean>(LookAhead.NoteKept(4, 7, False)).ToBe(True);
    Expect<Integer>(LookAhead.KeptTo).ToBe(12);
    // A probe that ends in an error leaves none of the tokens it scanned.
    ReadTo(7);
    Expect<Boolean>(LookAhead.NoteKept(5, 13, True)).ToBe(False);
    Expect<Integer>(LookAhead.KeptTo).ToBe(12);

    Start('a > b >= c d');
    ReadTo(3);
    Expect<Boolean>(LookAhead.NoteKept(0, 0, False)).ToBe(True);
    Expect<Integer>(LookAhead.KeptTo).ToBe(6);
    LookAhead.StartProbe;
    Expect<Boolean>(LookAhead.SplitGreater(3)).ToBe(True);
    ReadTo(5);
    Expect<Boolean>(LookAhead.NoteKept(0, 7, False)).ToBe(False);
    Expect<Integer>(LookAhead.KeptTo).ToBe(4);

    // To the parse's own lexer an operator split for an expression is whole,
    // until a type reads its '>'.
    Start('a > b >= c d');
    ReadTo(3);
    LookAhead.SplitOperator(3, EndOffset);
    ReadTo(5);
    Expect<string>(WholeText(LookAhead, 1, 6)).ToBe(
      'a > b >= c ');
    Expect<string>(WholeText(LookAhead, 1, 3)).ToBe('');
    Expect<string>(WholeText(LookAhead, 4, 6)).ToBe('');
    Expect<Boolean>(LookAhead.NoteKept(0, 0, False)).ToBe(True);
    Expect<Integer>(LookAhead.KeptTo).ToBe(9);
    LookAhead.NoteReadByType(3);
    Expect<string>(WholeText(LookAhead, 1, 6)).ToBe('');
    Expect<Boolean>(LookAhead.NoteKept(0, 0, False)).ToBe(False);
    Expect<Integer>(LookAhead.KeptTo).ToBe(4);

    // Its last token can be a part of one that the parse's own lexer has whole.
    Start('a >= b');
    ReadTo(1);
    LookAhead.SplitOperator(1, EndOffset);
    ReadTo(2);
    Expect<Boolean>(LookAhead.NoteKept(0, 0, False)).ToBe(True);
    Expect<Integer>(LookAhead.KeptTo).ToBe(2);
    Start('a >=> b');
    ReadTo(1);
    LookAhead.SplitOperator(1, EndOffset);
    ReadTo(2);
    Expect<Boolean>(LookAhead.NoteKept(0, 0, False)).ToBe(True);
    Expect<Integer>(LookAhead.KeptTo).ToBe(4);

    Start('`a${ b } `');
    ReadTo(2);
    LookAhead.ScanNextToken(glgInputElementTemplateTail);
    Expect<Boolean>(LookAhead.NoteKept(0, 0, False)).ToBe(False);
    Expect<Integer>(LookAhead.KeptTo).ToBe(-1);
    // With the template's head read by the parse, the rest is kept, and has to
    // be scanned under the goals it was read under.
    Expect<Boolean>(LookAhead.NoteKept(1, 4, False)).ToBe(True);
    Expect<Integer>(LookAhead.KeptTo).ToBe(8);
    Expect<Boolean>(LookAhead.KeptGoal(4) = glgInputElementDiv).ToBe(True);
    Expect<Boolean>(LookAhead.KeptGoal(8) =
      glgInputElementTemplateTail).ToBe(True);
  finally
    LookAhead.Free;
    Lexer.Free;
  end;
end;

procedure TLookAheadLexerTests.TestKeepTokensParksTheRest;
var
  Lexer: TGocciaLexer;
  LookAhead: TGocciaLookAheadLexer;
  Stamp: Integer;
begin
  Lexer := TGocciaLexer.Create('a b c d', '<test>');
  LookAhead := TGocciaLookAheadLexer.Create(Lexer);
  try
    repeat
    until LookAhead.ScanNextToken(glgInputElementDiv).TokenType = gttEOF;
    Stamp := LookAhead.Tokens.RemovalStamp;
    LookAhead.KeepTokens(5);
    Expect<Integer>(LookAhead.Tokens.Count).ToBe(5);
    Expect<Integer>(LookAhead.Tokens.RemovalStamp).ToBe(Stamp);
    LookAhead.KeepTokens(2);
    Expect<Integer>(LookAhead.Tokens.Count).ToBe(2);
    Expect<Integer>(LookAhead.Tokens.StoredCount).ToBe(5);
    Expect<Boolean>(LookAhead.Tokens.RemovalStamp = Stamp).ToBe(False);
    Expect<Integer>(LookAhead.ScanNextToken(
      glgInputElementDiv).StartOffset).ToBe(4);
  finally
    LookAhead.Free;
    Lexer.Free;
  end;

  // The parse's own lexer drops them, and scans them again.
  Lexer := TGocciaLexer.Create('a b c d', '<test>');
  try
    repeat
    until Lexer.ScanNextToken(glgInputElementDiv).TokenType = gttEOF;
    Lexer.KeepTokens(2);
    Expect<Integer>(Lexer.Tokens.Count).ToBe(2);
    Expect<Integer>(Lexer.ScanNextToken(
      glgInputElementDiv).StartOffset).ToBe(4);
  finally
    Lexer.Free;
  end;
end;

begin
  TestRunnerProgram.AddSuite(TLookAheadLexerTests.Create('Look-ahead lexer'));
  RunGocciaTests;
  ExitCode := TestResultToExitCode;
end.
