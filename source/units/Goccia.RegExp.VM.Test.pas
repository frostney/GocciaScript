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

begin
  TestRunnerProgram.AddSuite(TRegExpVMTests.Create('Goccia.RegExp.VM'));
  TestRunnerProgram.Run;

  ExitCode := TestResultToExitCode;
end.
