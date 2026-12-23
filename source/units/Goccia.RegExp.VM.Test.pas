program Goccia.RegExp.VM.Test;

{$I Goccia.inc}

uses
  SysUtils,

  TestingPascalLibrary,

  Goccia.RegExp.&Program,
  Goccia.RegExp.Compiler,
  Goccia.RegExp.VM;

type
  TRegExpVMTests = class(TTestSuite)
  private
    procedure TestShortSubjectGetsFloor;
    procedure TestBudgetGrowsWithSubject;
    procedure TestBudgetPast32BitProduct;
    procedure TestLongestSubject;
    procedure TestMatcherReleasesLargeBacktrackStack;
    procedure TestMatcherMatchesRepeatedly;
    procedure TestMatcherReleasesStackWhenLimitRaises;
    procedure TestOptionalCopiesSkipToTheEnd;
    procedure TestGreedyLoopKeepsOneBacktrackEntry;
    procedure TestGreedyLoopScanCountsTowardStepLimit;
    procedure TestIgnoreCaseStringSetFoldsInput;
    procedure TestCodePointDotTakesPairWhole;
    procedure TestCodePointQuantifierTakesPairWhole;
    procedure TestCodePointClassTakesPairWhole;
    procedure TestCodePointPairInPatternIsOneCharacter;
    procedure TestCodePointLoneSurrogateIsOneCharacter;
    procedure TestCodePointKeepsSyntaxWithoutU;
    procedure TestCodePointKeepsCaseFoldingWithoutU;
    procedure TestCodePointBackReferenceTakesPairWhole;
    procedure TestCodePointKeepsCodeUnitPositions;
    procedure TestUnicodeBackwardBackReferenceTakesPairWhole;
  public
    procedure SetupTests; override;
  end;

procedure TRegExpVMTests.SetupTests;
begin
  Test('a short subject gets the ten-million-step floor',
    TestShortSubjectGetsFloor);
  Test('the budget is one hundred steps per code unit above the floor',
    TestBudgetGrowsWithSubject);
  Test('a subject of 21,474,837 code units gets its full budget',
    TestBudgetPast32BitProduct);
  Test('the longest subject gets its full budget', TestLongestSubject);
  Test('a matcher does not keep a large backtrack stack between matches',
    TestMatcherReleasesLargeBacktrackStack);
  Test('a matcher finds successive matches from the given start index',
    TestMatcherMatchesRepeatedly);
  Test('a matcher releases its buffers after a VM limit',
    TestMatcherReleasesStackWhenLimitRaises);
  Test('each optional copy of a{0,3} skips to the end of the repetition',
    TestOptionalCopiesSkipToTheEnd);
  Test('a greedy single-character loop does not keep an entry per iteration',
    TestGreedyLoopKeepsOneBacktrackEntry);
  Test('a greedy loop rescanned by backtracking costs the steps its iterations did',
    TestGreedyLoopScanCountsTowardStepLimit);
  Test('a v-flag string set under i matches the input in either case',
    TestIgnoreCaseStringSetFoldsInput);
  Test('matching code points, . takes a surrogate pair whole',
    TestCodePointDotTakesPairWhole);
  Test('matching code points, a quantifier takes a pair in the pattern whole',
    TestCodePointQuantifierTakesPairWhole);
  Test('matching code points, a class and its range take a pair whole',
    TestCodePointClassTakesPairWhole);
  Test('matching code points, a pair written as text or as two \u escapes ' +
    'is one character', TestCodePointPairInPatternIsOneCharacter);
  Test('matching code points, an unpaired surrogate never matches half a pair',
    TestCodePointLoneSurrogateIsOneCharacter);
  Test('matching code points, a pattern keeps the syntax it has without u',
    TestCodePointKeepsSyntaxWithoutU);
  Test('matching code points, i and \b keep the folding they have without u',
    TestCodePointKeepsCaseFoldingWithoutU);
  Test('matching code points, a back reference compares whole characters',
    TestCodePointBackReferenceTakesPairWhole);
  Test('matching code points, a match is reported in UTF-16 code units',
    TestCodePointKeepsCodeUnitPositions);
  Test('with u or v, a back reference matched backwards never starts ' +
    'inside a pair', TestUnicodeBackwardBackReferenceTakesPairWhole);
end;

procedure TRegExpVMTests.TestShortSubjectGetsFloor;
begin
  Expect<Int64>(RegExpStepLimit(0)).ToBe(10000000);
  Expect<Int64>(RegExpStepLimit(1)).ToBe(10000000);
  Expect<Int64>(RegExpStepLimit(100000)).ToBe(10000000);
end;

procedure TRegExpVMTests.TestBudgetGrowsWithSubject;
begin
  Expect<Int64>(RegExpStepLimit(100001)).ToBe(10000100);
  Expect<Int64>(RegExpStepLimit(21474836)).ToBe(2147483600);
end;

procedure TRegExpVMTests.TestBudgetPast32BitProduct;
begin
  // 21,474,837 * 100 is the first product above High(Integer); 42,949,673 * 100
  // is the first one above High(Cardinal).
  Expect<Int64>(RegExpStepLimit(21474837)).ToBe(2147483700);
  Expect<Int64>(RegExpStepLimit(42949673)).ToBe(4294967300);
end;

procedure TRegExpVMTests.TestLongestSubject;
begin
  Expect<Int64>(RegExpStepLimit(High(Integer))).ToBe(214748364700);
end;

procedure TRegExpVMTests.TestMatcherReleasesLargeBacktrackStack;
var
  Matcher: TRegExpMatcher;
  Subject: string;
begin
  // (a|c)* pushes one backtrack entry per "a"; 5,000 of them exceed what a
  // matcher keeps for its next match.
  Subject := StringOfChar('a', 5000) + 'b';
  Matcher := TRegExpMatcher.Create(CompileRegExp('(a|c)*b', 'g'), Subject);
  try
    Expect<Boolean>(Matcher.Exec(0, False)).ToBe(True);
    Expect<Integer>(Matcher.Slot(1)).ToBe(5001);
    Expect<Boolean>(Matcher.RetainedBacktrackCapacity <= 1024).ToBe(True);
  finally
    Matcher.Free;
  end;
end;

procedure TRegExpVMTests.TestMatcherMatchesRepeatedly;
var
  Matcher: TRegExpMatcher;
begin
  Matcher := TRegExpMatcher.Create(CompileRegExp('a(\d)?', 'g'), 'xa1ya');
  try
    Expect<Boolean>(Matcher.Exec(0, False)).ToBe(True);
    Expect<Integer>(Matcher.Slot(0)).ToBe(1);
    Expect<Integer>(Matcher.Slot(3)).ToBe(3);
    Expect<Boolean>(Matcher.Exec(3, False)).ToBe(True);
    Expect<Integer>(Matcher.Slot(0)).ToBe(4);
    Expect<Integer>(Matcher.Slot(2)).ToBe(-1);
    Expect<Boolean>(Matcher.Exec(5, False)).ToBe(False);
    Expect<Boolean>(Matcher.Exec(1, True)).ToBe(True);
    Expect<Boolean>(Matcher.Exec(2, True)).ToBe(False);
  finally
    Matcher.Free;
  end;
end;

procedure TRegExpVMTests.TestMatcherReleasesStackWhenLimitRaises;
var
  Matcher: TRegExpMatcher;
  Raised: Boolean;
begin
  // (a|c)* leaves 2,000 backtrack entries below (b+)+$, whose exponential
  // backtracking on 30 "b"s and a "!" exceeds the step limit.
  Matcher := TRegExpMatcher.Create(CompileRegExp('(a|c)*(b+)+$', 'y'),
    StringOfChar('a', 2000) + StringOfChar('b', 30) + '!');
  try
    Raised := False;
    try
      Matcher.Exec(0, True);
    except
      on ERegExpRuntimeError do
        Raised := True;
    end;
    Expect<Boolean>(Raised).ToBe(True);
    Matcher.ReleaseBuffers;
    Expect<Integer>(Matcher.RetainedBacktrackCapacity).ToBe(0);
    // The matcher still works after its buffers were released.
    Expect<Boolean>(Matcher.Exec(2030, False)).ToBe(False);
  finally
    Matcher.Free;
  end;
end;

procedure TRegExpVMTests.TestOptionalCopiesSkipToTheEnd;
var
  Code: TRegExpCodeArray;
  I, LastChar, Splits: Integer;
begin
  // A skipped iteration of a{0,3} must continue after the last copy, not
  // try the remaining copies one by one, which made a failed match walk
  // millions of copies for a{0,5000000}.
  Code := CompileRegExp('a{0,3}', '').Code;
  LastChar := -1;
  for I := 0 to High(Code) do
    if TRegExpOpCode(Code[I] and $FF) = RX_CHAR then
      LastChar := I;
  Splits := 0;
  for I := 0 to High(Code) do
    if TRegExpOpCode(Code[I] and $FF) = RX_SPLIT then
    begin
      Inc(Splits);
      Expect<Integer>(Integer(Code[I] shr 8)).ToBe(LastChar + 1);
    end;
  Expect<Integer>(Splits).ToBe(3);
end;

procedure TRegExpVMTests.TestGreedyLoopKeepsOneBacktrackEntry;
var
  Matcher: TRegExpMatcher;
begin
  // a* passes 500 positions before "b"; an entry per iteration would grow
  // the stack past 500 entries.
  Matcher := TRegExpMatcher.Create(CompileRegExp('a*b', ''),
    StringOfChar('a', 500) + 'b');
  try
    Expect<Boolean>(Matcher.Exec(0, False)).ToBe(True);
    Expect<Integer>(Matcher.Slot(1)).ToBe(501);
    Expect<Boolean>(Matcher.RetainedBacktrackCapacity < 500).ToBe(True);
  finally
    Matcher.Free;
  end;
end;

function GreedyRescanOutcome(const ALength: Integer): string;
var
  Matcher: TRegExpMatcher;
begin
  Matcher := TRegExpMatcher.Create(CompileRegExp('^a*a*b', ''),
    StringOfChar('a', ALength));
  try
    try
      if Matcher.Exec(0, False) then
        Result := 'match'
      else
        Result := 'no match';
    except
      on E: ERegExpRuntimeError do
        Result := E.Message;
    end;
  finally
    Matcher.Free;
  end;
end;

procedure TRegExpVMTests.TestGreedyLoopScanCountsTowardStepLimit;
begin
  // The second a* is rescanned for each count of the first, n * n / 2
  // characters in all. At three steps per character, as when the loop
  // iterated, 2,500 "a"s stay under the 10,000,000-step limit and 3,000
  // exceed it, the same lengths at which iterating stopped. 2,500 is about
  // 3% under the limit (main switched between 2,500 and 2,580), so any
  // added cost per pop or memo hit in the rescan flips this test.
  Expect<string>(GreedyRescanOutcome(2500)).ToBe('no match');
  Expect<string>(GreedyRescanOutcome(3000)).ToBe(
    'Maximum regular expression step count exceeded');
end;

function StringSetMatches(const AFlags, ASubject: string): Boolean;
var
  Strings: string;
  I: Integer;
  Matcher: TRegExpMatcher;
begin
  // More than 128 strings compile to one RX_STRING_SET instruction.
  Strings := 'A0';
  for I := 1 to 128 do
    Strings := Strings + '|A' + IntToStr(I);
  Matcher := TRegExpMatcher.Create(
    CompileRegExp('^[\q{' + Strings + '}]$', AFlags), ASubject);
  try
    Result := Matcher.Exec(0, False);
  finally
    Matcher.Free;
  end;
end;

procedure TRegExpVMTests.TestIgnoreCaseStringSetFoldsInput;
begin
  // ES2026 §22.2.2.9.5 MaybeSimpleCaseFolding: with v and i the strings are
  // stored folded, so the input is folded before the comparison.
  Expect<Boolean>(StringSetMatches('iv', 'A5')).ToBe(True);
  Expect<Boolean>(StringSetMatches('iv', 'a5')).ToBe(True);
  Expect<Boolean>(StringSetMatches('iv', 'b5')).ToBe(False);
  Expect<Boolean>(StringSetMatches('v', 'A5')).ToBe(True);
  Expect<Boolean>(StringSetMatches('v', 'a5')).ToBe(False);
end;

const
  // U+1F600 and its halves; U+1F601 shares its high surrogate.
  EMOJI = #$D83D#$DE00;
  GRINNING = #$D83D#$DE01;
  LONE_HIGH = #$D83D;
  LONE_LOW = #$DE00;

// The first match of APattern in ASubject as "start-end" in code units, or
// "none", compiled with or without CompileRegExp's AMatchCodePoints.
function FirstMatch(const APattern, AFlags, ASubject: string;
  const AMatchCodePoints: Boolean): string;
var
  Matcher: TRegExpMatcher;
begin
  Matcher := TRegExpMatcher.Create(CompileRegExp(APattern, AFlags, nil, nil,
    AMatchCodePoints), ASubject);
  try
    if Matcher.Exec(0, False) then
      Result := IntToStr(Matcher.Slot(0)) + '-' + IntToStr(Matcher.Slot(1))
    else
      Result := 'none';
  finally
    Matcher.Free;
  end;
end;

function CodePointMatch(const APattern, AFlags, ASubject: string): string;
begin
  Result := FirstMatch(APattern, AFlags, ASubject, True);
end;

function CompileError(const APattern: string;
  const AMatchCodePoints: Boolean): string;
begin
  Result := '';
  try
    CompileRegExp(APattern, '', nil, nil, AMatchCodePoints);
  except
    on E: EConvertError do
      Result := E.Message;
  end;
end;

procedure TRegExpVMTests.TestCodePointDotTakesPairWhole;
begin
  Expect<string>(CodePointMatch('^.$', '', EMOJI)).ToBe('0-2');
  Expect<string>(FirstMatch('^.$', '', EMOJI, False)).ToBe('none');
  Expect<string>(CodePointMatch('.', '', EMOJI)).ToBe('0-2');
  Expect<string>(CodePointMatch('^..$', '', EMOJI)).ToBe('none');
end;

procedure TRegExpVMTests.TestCodePointQuantifierTakesPairWhole;
begin
  Expect<string>(CodePointMatch('^' + EMOJI + '{2}$', '', EMOJI + EMOJI))
    .ToBe('0-4');
  Expect<string>(FirstMatch('^' + EMOJI + '{2}$', '', EMOJI + EMOJI, False))
    .ToBe('none');
  Expect<string>(CodePointMatch(EMOJI + '+', '', 'a' + EMOJI + EMOJI))
    .ToBe('1-5');
end;

procedure TRegExpVMTests.TestCodePointClassTakesPairWhole;
begin
  Expect<string>(CodePointMatch('[' + EMOJI + ']', '', 'x' + EMOJI + 'y'))
    .ToBe('1-3');
  Expect<string>(CodePointMatch('[' + EMOJI + ']', '', GRINNING))
    .ToBe('none');
  Expect<string>(CodePointMatch('^[^a]$', '', EMOJI)).ToBe('0-2');
  Expect<string>(CodePointMatch('^[a-' + EMOJI + ']$', '', GRINNING))
    .ToBe('none');
  Expect<string>(CodePointMatch('^[a-' + GRINNING + ']$', '', EMOJI))
    .ToBe('0-2');
  Expect<string>(CodePointMatch('^\W$', '', EMOJI)).ToBe('0-2');
end;

procedure TRegExpVMTests.TestCodePointPairInPatternIsOneCharacter;
begin
  Expect<string>(CodePointMatch('^😀$', '', EMOJI)).ToBe('0-2');
  Expect<string>(CodePointMatch('^[😀]$', '', EMOJI)).ToBe('0-2');
  Expect<string>(CodePointMatch('^😀{2}$', '', EMOJI + EMOJI))
    .ToBe('0-4');
  Expect<string>(CodePointMatch('^\uD83D\uDE00$', '', EMOJI)).ToBe('0-2');
  Expect<string>(CodePointMatch('^[\uD83D\uDE00]$', '', EMOJI))
    .ToBe('0-2');
  Expect<string>(CodePointMatch('^\uD83D\uDE00{2}$', '', EMOJI + EMOJI))
    .ToBe('0-4');
  // An identity escape of a pair names the whole character too.
  Expect<string>(CodePointMatch('^\' + EMOJI + '$', '', EMOJI)).ToBe('0-2');
  Expect<string>(CodePointMatch('^[\' + EMOJI + ']$', '', EMOJI))
    .ToBe('0-2');
  Expect<string>(CodePointMatch('^\' + EMOJI + '{2}$', '', EMOJI + EMOJI))
    .ToBe('0-4');
  Expect<string>(CodePointMatch('^[\' + EMOJI + '-\' + GRINNING + ']$', '',
    GRINNING)).ToBe('0-2');
  Expect<string>(CodePointMatch('\' + LONE_HIGH, '', EMOJI)).ToBe('none');
  Expect<string>(FirstMatch('\' + EMOJI, '', EMOJI, False)).ToBe('0-2');
end;

procedure TRegExpVMTests.TestCodePointLoneSurrogateIsOneCharacter;
begin
  Expect<string>(CodePointMatch('\uD83D', '', EMOJI)).ToBe('none');
  Expect<string>(CodePointMatch('\uDE00', '', EMOJI)).ToBe('none');
  Expect<string>(CodePointMatch(LONE_HIGH, '', EMOJI)).ToBe('none');
  Expect<string>(CodePointMatch('[' + LONE_LOW + ']', '', EMOJI))
    .ToBe('none');
  Expect<string>(CodePointMatch(LONE_HIGH, '', 'a' + LONE_HIGH + 'b'))
    .ToBe('1-2');
  Expect<string>(CodePointMatch('^.$', '', LONE_LOW)).ToBe('0-1');
  Expect<string>(CodePointMatch(LONE_LOW, '', EMOJI + LONE_LOW))
    .ToBe('2-3');
end;

procedure TRegExpVMTests.TestCodePointKeepsSyntaxWithoutU;
begin
  Expect<string>(CompileError('[a\-z]', True)).ToBe('');
  // The u flag refuses \- outside a class; this mode keeps it.
  Expect<string>(CompileError('a\-z', True)).ToBe('');
  Expect<string>(CodePointMatch('a\-z', '', 'xa-z')).ToBe('1-4');
  Expect<string>(CompileError('a{', True)).ToBe('');
  Expect<string>(CompileError('\u{1F600}', True)).ToBe('');
  Expect<string>(CompileError('(', True)).ToBe(CompileError('(', False));
  Expect<string>(CodePointMatch('^\u{2}$', '', 'uu')).ToBe('0-2');
  Expect<string>(CodePointMatch('[a\-z]', '', '-')).ToBe('0-1');
end;

procedure TRegExpVMTests.TestCodePointKeepsCaseFoldingWithoutU;
begin
  // U+017F LATIN SMALL LETTER LONG S and U+212A KELVIN SIGN fold to s and k
  // only under the u flag's simple case folding.
  Expect<string>(CodePointMatch('s', 'i', #$017F)).ToBe('none');
  Expect<string>(CodePointMatch('k', 'i', #$212A)).ToBe('none');
  Expect<string>(FirstMatch('k', 'iu', #$212A, False)).ToBe('0-1');
  Expect<string>(CodePointMatch('a\b', 'i', 'a' + #$017F)).ToBe('0-1');
  Expect<string>(FirstMatch('a\b', 'iu', 'a' + #$017F, False)).ToBe('none');
  Expect<string>(CodePointMatch('a\B', 'i', 'a' + #$017F)).ToBe('none');
  Expect<string>(FirstMatch('a\B', 'iu', 'a' + #$017F, False)).ToBe('0-1');
  Expect<string>(CodePointMatch('E', 'i', 'xe')).ToBe('1-2');
  // U+10428 and U+10400 fold together as whole code points, as GNU grep -i
  // folds them; a RegExp without u never folds their halves.
  Expect<string>(CodePointMatch(#$D801#$DC00, 'i', 'x' + #$D801#$DC28))
    .ToBe('1-3');
  Expect<string>(CodePointMatch('\uD801\uDC28', 'i', #$D801#$DC00))
    .ToBe('0-2');
  Expect<string>(FirstMatch(#$D801#$DC00, 'i', #$D801#$DC28, False))
    .ToBe('none');
end;

procedure TRegExpVMTests.TestCodePointBackReferenceTakesPairWhole;
begin
  Expect<string>(CodePointMatch('(.)\1', '', 'a' + EMOJI + EMOJI))
    .ToBe('1-5');
  Expect<string>(CodePointMatch('^(.)\1$', '', EMOJI + GRINNING))
    .ToBe('none');
  // The group takes the unpaired U+DE00 at the end; the back reference
  // before it would start inside the pair.
  Expect<string>(CodePointMatch('(?<=\1(\uDE00))$', '', EMOJI + LONE_LOW))
    .ToBe('none');
  Expect<string>(CodePointMatch('(?<=\1(\uDE00))$', '',
    LONE_LOW + LONE_LOW)).ToBe('2-2');
  // An unpaired U+D83D in the group is not the first half of a pair.
  Expect<string>(CodePointMatch('(\uD83D)a\1', '', LONE_HIGH + 'a' + EMOJI))
    .ToBe('none');
  // With i, U+10428 and U+10400 fold together as whole code points.
  Expect<string>(CodePointMatch('^(.)\1$', 'i', #$D801#$DC28#$D801#$DC00))
    .ToBe('0-4');
end;

procedure TRegExpVMTests.TestCodePointKeepsCodeUnitPositions;
begin
  Expect<string>(CodePointMatch('b', '', EMOJI + 'ab')).ToBe('3-4');
  Expect<string>(CodePointMatch('x*', '', EMOJI)).ToBe('0-0');
end;

procedure TRegExpVMTests.TestUnicodeBackwardBackReferenceTakesPairWhole;
begin
  // The group takes the unpaired U+DE00 before x; the back reference before
  // it would start inside the pair.
  Expect<string>(FirstMatch('(?<=\1(.))x', 'u', EMOJI + LONE_LOW + 'x', False))
    .ToBe('none');
  Expect<string>(FirstMatch('(?<=\1(.))x', 'v', EMOJI + LONE_LOW + 'x', False))
    .ToBe('none');
  Expect<string>(FirstMatch('(?<=\1(.))x', 'iu', EMOJI + LONE_LOW + 'x',
    False)).ToBe('none');
  Expect<string>(FirstMatch('(?<!\1(.))x', 'u', EMOJI + LONE_LOW + 'x', False))
    .ToBe('3-4');
  Expect<string>(FirstMatch('(?<=\1(.))x', 'u', LONE_LOW + LONE_LOW + 'x',
    False)).ToBe('2-3');
  Expect<string>(FirstMatch('(?<=\1(.))x', 'u', 'a' + LONE_LOW + LONE_LOW +
    'x', False)).ToBe('3-4');
  Expect<string>(FirstMatch('(?<=\1(.))x', 'u', LONE_HIGH + 'aax', False))
    .ToBe('3-4');
  Expect<string>(FirstMatch('(?<=\1(.))x', 'u', EMOJI + EMOJI + 'x', False))
    .ToBe('4-5');
  // Without the flags the program compares code units.
  Expect<string>(FirstMatch('(?<=\1(.))x', '', EMOJI + LONE_LOW + 'x', False))
    .ToBe('3-4');
end;

begin
  TestRunnerProgram.AddSuite(TRegExpVMTests.Create('Goccia.RegExp.VM'));
  TestRunnerProgram.Run;

  ExitCode := TestResultToExitCode;
end.
