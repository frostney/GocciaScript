program Goccia.RegExp.Compiler.Test;

{$I Goccia.inc}

uses
  SysUtils,

  TestingPascalLibrary,

  Goccia.RegExp.Compiler,
  Goccia.RegExp.&Program;

type
  TRegExpCompilerTests = class(TTestSuite)
  private
    procedure TestLargestOperandRoundTrips;
    procedure TestOperandPast24BitsRaises;
    procedure TestNegativeOperandRaises;
    procedure TestBackReferencePastIndexBitsRaises;
    procedure TestWorkspaceLimitCountsNamedGroupStorage;
    procedure TestWorkspaceLimitCountsNestedClassStorage;
    procedure TestWorkspaceLimitRefusesALongClass;
    procedure TestRepeatedMembersTakeNoMemory;
    procedure TestRangesAreSortedAndMerged;
    procedure TestStringSetOperationsCountTheirSteps;
    procedure TestLongStringSubtractionTakesNoMoreMemory;
    procedure TestWorkspaceLimitCountsBackwardTerms;
    procedure TestQuantifierLimitIsItsOwnKind;
  public
    procedure SetupTests; override;
  end;

  ETestWorkspaceLimit = class(Exception);

procedure CheckTestWorkspace(const ABytes: Int64);
begin
  if ABytes > 3 * 1024 then
    raise ETestWorkspaceLimit.Create('test workspace limit');
end;

var
  PeakWorkspace: Int64;

procedure RecordWorkspace(const ABytes: Int64);
begin
  if ABytes > PeakWorkspace then
    PeakWorkspace := ABytes;
end;

{ the most memory that compiling APattern asks for at one time }
function WorkspaceOf(const APattern, AFlags: string): Int64;
begin
  PeakWorkspace := 0;
  CompileRegExp(APattern, AFlags, @RecordWorkspace);
  Result := PeakWorkspace;
end;

var
  StepCount: Integer;

procedure RecordStep;
begin
  Inc(StepCount);
end;

{ how often compiling APattern looks at the caller's limits }
function StepsOf(const APattern, AFlags: string): Integer;
begin
  StepCount := 0;
  CompileRegExp(APattern, AFlags, nil, @RecordStep);
  Result := StepCount;
end;

{ ACount characters from AFirst on that do not touch }
function SeparateCharacters(const AFirst, ACount: Integer): string;
var
  I: Integer;
begin
  Result := '';
  for I := 0 to ACount - 1 do
    Result := Result + '\u' + IntToHex(AFirst + 2 * I, 4);
end;

function RaisesConvertError(const AOp: TRegExpOpCode;
  const AOperand: Integer): Boolean;
begin
  Result := False;
  try
    EncodeRegExpInstruction(AOp, AOperand);
  except
    on EConvertError do
      Result := True;
  end;
end;

procedure TRegExpCompilerTests.SetupTests;
begin
  Test('the largest 24-bit operand encodes and decodes unchanged',
    TestLargestOperandRoundTrips);
  Test('an operand of 2^24 is an error, not a truncated operand',
    TestOperandPast24BitsRaises);
  Test('a negative operand is an error', TestNegativeOperandRaises);
  Test('a back reference index past its operand bits is an error',
    TestBackReferencePastIndexBitsRaises);
  Test('the workspace limit includes named-group bookkeeping',
    TestWorkspaceLimitCountsNamedGroupStorage);
  Test('the workspace limit counts class contents that are live together',
    TestWorkspaceLimitCountsNestedClassStorage);
  Test('a class past the workspace limit is refused',
    TestWorkspaceLimitRefusesALongClass);
  Test('naming the members of a class again does not keep adding memory',
    TestRepeatedMembersTakeNoMemory);
  Test('character ranges are sorted and merged in place',
    TestRangesAreSortedAndMerged);
  Test('a set operation on strings counts its steps, and few',
    TestStringSetOperationsCountTheirSteps);
  Test('a long chain of string subtractions takes no more memory than a short one',
    TestLongStringSubtractionTakesNoMoreMemory);
  Test('the workspace limit includes copied lookbehind terms',
    TestWorkspaceLimitCountsBackwardTerms);
  Test('a repetition count past the limit is its own kind, whatever the pattern says',
    TestQuantifierLimitIsItsOwnKind);
end;

procedure TRegExpCompilerTests.TestWorkspaceLimitCountsBackwardTerms;
var
  LiteralPattern: string;
  Refused: Boolean;
begin
  LiteralPattern := StringOfChar('a', 120);
  Expect<Boolean>(Length(CompileRegExp(LiteralPattern, '', @CheckTestWorkspace).Code) > 0).ToBe(True);
  Refused := False;
  try
    CompileRegExp('(?<=' + LiteralPattern + ')a', '', @CheckTestWorkspace);
  except
    on ETestWorkspaceLimit do
      Refused := True;
  end;
  Expect<Boolean>(Refused).ToBe(True);
end;

procedure TRegExpCompilerTests.TestWorkspaceLimitCountsNestedClassStorage;
const
  COUNT = 200;
var
  Members, Others: string;
begin
  { both classes match nothing, so what differs is the second operand's ranges }
  Members := '[' + SeparateCharacters($4E00, COUNT) + ']';
  Others := '[' + SeparateCharacters($6000, COUNT) + ']';
  Expect<Boolean>(WorkspaceOf('[' + Members + '&&' + Others + ']', 'v') >=
    WorkspaceOf('[' + Members + '&&a]', 'v') +
    COUNT * SizeOf(TRegExpCharRange)).ToBe(True);
end;

procedure TRegExpCompilerTests.TestWorkspaceLimitRefusesALongClass;
var
  Refused: Boolean;
begin
  Refused := False;
  CompileRegExp('[a]', '', @CheckTestWorkspace);
  try
    CompileRegExp('[' + SeparateCharacters($4E00, 2000) + ']', '',
      @CheckTestWorkspace);
  except
    on ETestWorkspaceLimit do
      Refused := True;
  end;
  Expect<Boolean>(Refused).ToBe(True);
end;

procedure TRegExpCompilerTests.TestRepeatedMembersTakeNoMemory;
const
  COUNT = 200;
var
  Members, Repeated: string;
  I: Integer;
begin
  Members := SeparateCharacters($4E00, COUNT);
  Repeated := '';
  for I := 1 to 50 do
    Repeated := Repeated + Members;
  Expect<Boolean>(WorkspaceOf('[' + Repeated + ']', '') <=
    WorkspaceOf('[' + Members + ']', '') +
    4 * COUNT * SizeOf(TRegExpCharRange)).ToBe(True);
end;

procedure TRegExpCompilerTests.TestStringSetOperationsCountTheirSteps;

  // \q{...} of ACount strings of two characters, the last one first
  function Strings(const ACount: Integer; const AEnd: string): string;
  var
    I: Integer;
  begin
    Result := '\q{';
    for I := ACount - 1 downto 0 do
      Result := Result + Char($4E00 + I) + AEnd + '|';
    Result := Result + 'zz}';
  end;

  procedure ExpectSteps(const AOperator: string);
  const
    COUNT = 1000;
    LARGE_COUNT = 16000;
  var
    Joined, Small, Large: Integer;
  begin
    Joined := StepsOf('[' + Strings(LARGE_COUNT, 'a') +
      Strings(LARGE_COUNT, 'b') + ']', 'v');
    Small := StepsOf('[' + Strings(COUNT, 'a') + AOperator +
      Strings(COUNT, 'b') + ']', 'v');
    Large := StepsOf('[' + Strings(LARGE_COUNT, 'a') + AOperator +
      Strings(LARGE_COUNT, 'b') + ']', 'v');
    { each string is gone over at least once more than in a union }
    Expect<Boolean>(Large >= Joined + 2 * LARGE_COUNT div REGEXP_STEP_WORK)
      .ToBe(True);
    { 16 times the strings: 16 times the steps of a linear pass, about 22 of a
      sort, 256 of a comparison of each with each }
    Expect<Boolean>(Large <= 40 * (Small + 1)).ToBe(True);
  end;

begin
  ExpectSteps('--');
  ExpectSteps('&&');
end;

procedure TRegExpCompilerTests.TestLongStringSubtractionTakesNoMoreMemory;

  function ChainOf(const ACount: Integer): string;
  var
    I: Integer;
  begin
    Result := '[\q{ab|cd}';
    for I := 1 to ACount do
      Result := Result + '--\p{RGI_Emoji}';
    Result := Result + ']';
  end;

begin
  Expect<Boolean>(WorkspaceOf(ChainOf(200), 'v') <=
    2 * WorkspaceOf(ChainOf(2), 'v')).ToBe(True);
end;

procedure TRegExpCompilerTests.TestRangesAreSortedAndMerged;
const
  COUNT = 1000;
var
  Ranges: TRegExpCharRangeArray;
  I, RangeCount: Integer;
  Ordered: Boolean;
begin
  { 1,000 ranges of two characters in a scattered order, each touching or
    overlapping none: 7 and 1,000 share no factor }
  SetLength(Ranges, COUNT + 3);
  for I := 0 to COUNT - 1 do
  begin
    Ranges[I].Lo := Cardinal((I * 7) mod COUNT) * 4;
    Ranges[I].Hi := Ranges[I].Lo + 1;
  end;
  RangeCount := COUNT;
  NormalizeCharRanges(Ranges, RangeCount);
  Expect<Integer>(RangeCount).ToBe(COUNT);
  Ordered := True;
  for I := 0 to COUNT - 1 do
    Ordered := Ordered and (Ranges[I].Lo = Cardinal(I) * 4) and
      (Ranges[I].Hi = Cardinal(I) * 4 + 1);
  Expect<Boolean>(Ordered).ToBe(True);
  { one that touches the first two, one inside the last, one over all but the
    first three }
  Ranges[COUNT].Lo := 2;
  Ranges[COUNT].Hi := 3;
  Ranges[COUNT + 1].Lo := COUNT * 4 - 4;
  Ranges[COUNT + 1].Hi := COUNT * 4 - 4;
  Ranges[COUNT + 2].Lo := 11;
  Ranges[COUNT + 2].Hi := COUNT * 4;
  RangeCount := COUNT + 3;
  NormalizeCharRanges(Ranges, RangeCount);
  Expect<Integer>(RangeCount).ToBe(3);
  Expect<Int64>(Ranges[0].Lo).ToBe(0);
  Expect<Int64>(Ranges[0].Hi).ToBe(5);
  Expect<Int64>(Ranges[1].Lo).ToBe(8);
  Expect<Int64>(Ranges[1].Hi).ToBe(9);
  Expect<Int64>(Ranges[2].Lo).ToBe(11);
  Expect<Int64>(Ranges[2].Hi).ToBe(COUNT * 4);
  { a sorted list with three more ranges after it: one before all, one that
    touches two of them and one past the end }
  for I := 0 to COUNT - 1 do
  begin
    Ranges[I].Lo := Cardinal(I + 1) * 4;
    Ranges[I].Hi := Ranges[I].Lo + 1;
  end;
  Ranges[COUNT].Lo := COUNT * 8;
  Ranges[COUNT].Hi := COUNT * 8;
  Ranges[COUNT + 1].Lo := 6;
  Ranges[COUNT + 1].Hi := 7;
  Ranges[COUNT + 2].Lo := 0;
  Ranges[COUNT + 2].Hi := 1;
  RangeCount := COUNT + 3;
  NormalizeCharRanges(Ranges, RangeCount);
  Expect<Integer>(RangeCount).ToBe(COUNT + 1);
  Expect<Int64>(Ranges[0].Hi).ToBe(1);
  Expect<Int64>(Ranges[1].Lo).ToBe(4);
  Expect<Int64>(Ranges[1].Hi).ToBe(9);
  Expect<Int64>(Ranges[COUNT - 1].Lo).ToBe(COUNT * 4);
  Expect<Int64>(Ranges[COUNT].Lo).ToBe(COUNT * 8);
  RangeCount := 0;
  NormalizeCharRanges(Ranges, RangeCount);
  Expect<Integer>(RangeCount).ToBe(0);
end;

procedure TRegExpCompilerTests.TestWorkspaceLimitCountsNamedGroupStorage;
var
  I: Integer;
  NamedPattern, UnnamedPattern: string;
  Refused: Boolean;
begin
  NamedPattern := '';
  UnnamedPattern := '';
  for I := 1 to 40 do
  begin
    NamedPattern := NamedPattern + '(?<group' + IntToStr(I) + '>a)';
    UnnamedPattern := UnnamedPattern + '(a)';
  end;
  Expect<Integer>(CompileRegExp(UnnamedPattern, '', @CheckTestWorkspace).CaptureCount).ToBe(40);
  Refused := False;
  try
    CompileRegExp(NamedPattern, '', @CheckTestWorkspace);
  except
    on ETestWorkspaceLimit do
      Refused := True;
  end;
  Expect<Boolean>(Refused).ToBe(True);
end;

procedure TRegExpCompilerTests.TestLargestOperandRoundTrips;
var
  Instr: UInt32;
begin
  Instr := EncodeRegExpInstruction(RX_JUMP, $FFFFFF);
  Expect<Integer>(Integer(Instr and $FF)).ToBe(Ord(RX_JUMP));
  Expect<Integer>(Integer(Instr shr 8)).ToBe($FFFFFF);
end;

procedure TRegExpCompilerTests.TestOperandPast24BitsRaises;
begin
  Expect<Boolean>(RaisesConvertError(RX_JUMP, $1000000)).ToBe(True);
  Expect<Boolean>(RaisesConvertError(RX_SPLIT, $1000001)).ToBe(True);
end;

procedure TRegExpCompilerTests.TestNegativeOperandRaises;
begin
  Expect<Boolean>(RaisesConvertError(RX_JUMP, -1)).ToBe(True);
end;

function CompileRaisesConvertError(const APattern, AFlags: string): Boolean;
begin
  Result := False;
  try
    CompileRegExp(APattern, AFlags);
  except
    on EConvertError do
      Result := True;
  end;
end;

procedure TRegExpCompilerTests.TestBackReferencePastIndexBitsRaises;
begin
  Expect<Boolean>(Length(CompileRegExp('(a)\1', 'u').Code) > 0).ToBe(True);
  // With the u flag a decimal escape is a back reference and must name a
  // group: 2097152 would set a flag bit, and 2^32 + 1 would wrap to group 1.
  Expect<Boolean>(CompileRaisesConvertError('(a)\2097152', 'u')).ToBe(True);
  Expect<Boolean>(CompileRaisesConvertError('(a)\4294967297', 'u')).ToBe(True);
  Expect<Boolean>(CompileRaisesConvertError('(a)\99999999999', 'u')).ToBe(True);
  // Without it, past the number of groups it is an Annex B escape
  // (B.1.2), not a back reference, so nothing wraps either.
  Expect<Boolean>(CompileRaisesConvertError('(a)\4294967297', '')).ToBe(False);
end;

{ 'limit' for ERegExpQuantifierLimit, 'syntax' for another EConvertError,
  'size' for another ERegExpLimit, 'none' when the pattern compiles }
function CompileErrorKind(const APattern, AFlags: string): string;
begin
  Result := 'none';
  try
    CompileRegExp(APattern, AFlags);
  except
    on ERegExpQuantifierLimit do
      Result := 'limit';
    on ERegExpLimit do
      Result := 'size';
    on EConvertError do
      Result := 'syntax';
  end;
end;

procedure TRegExpCompilerTests.TestQuantifierLimitIsItsOwnKind;
begin
  Expect<string>(CompileErrorKind('a{99999999}', '')).ToBe('limit');
  Expect<string>(CompileErrorKind('(?:ab){2,99999999}', 'u')).ToBe('limit');
  // #3122: a pattern that holds the limit's words is an ordinary SyntaxError
  Expect<string>(CompileErrorKind('(quantifier bound too large', '')).ToBe('syntax');
  Expect<string>(CompileErrorKind('quantifier bound too large{2,1}', 'u')).ToBe('syntax');
  { a syntax error after the limit is still a syntax error }
  Expect<string>(CompileErrorKind('a{99999999}(', '')).ToBe('syntax');
  Expect<string>(CompileErrorKind('a{99999999})', 'u')).ToBe('syntax');
  Expect<string>(CompileErrorKind('a{99999999}b{2,99999999}', '')).ToBe('limit');
  { the program's size and the nesting are limits too, of another kind (#3724) }
  Expect<string>(CompileErrorKind('(?:(?:a{1,1000}){1,1000}){1,1000}', '')).ToBe('size');
  Expect<string>(CompileErrorKind(StringOfChar('(', 1100) + 'a' + StringOfChar(')', 1100), '')).ToBe('size');
  { a repetition after the limit is not copied, so it meets no other size limit }
  Expect<string>(CompileErrorKind('a{99999999}b{16777215}', '')).ToBe('limit');
  Expect<string>(CompileErrorKind('(?:(?:(?:a{99999999}){1000}){1000}){1000}', '')).ToBe('limit');
  { a program too large from code before the count is the limit's too; without the count it is not }
  Expect<string>(CompileErrorKind('a{9000000}b{99999999}(?=c)', '')).ToBe('limit');
  Expect<string>(CompileErrorKind('(?=a{9000000}b{99999999})', '')).ToBe('limit');
  Expect<string>(CompileErrorKind('a{9000000}(?=c)', '')).ToBe('size');
  Expect<string>(CompileErrorKind('a{2}', '')).ToBe('none');
end;

begin
  TestRunnerProgram.AddSuite(
    TRegExpCompilerTests.Create('Goccia.RegExp.Compiler'));
  TestRunnerProgram.Run;

  ExitCode := TestResultToExitCode;
end.
