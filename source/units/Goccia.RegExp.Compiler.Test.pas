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

procedure CheckClassWorkspace(const ABytes: Int64);
begin
  { one class's contents fit, two at once do not: each takes 32 KB,
    MAX_CHAR_RANGES ranges of 8 bytes }
  if ABytes > 48 * 1024 then
    raise ETestWorkspaceLimit.Create('test class workspace limit');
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
var
  Refused: Boolean;
begin
  Expect<Boolean>(Length(CompileRegExp('[a][b]', 'v', @CheckClassWorkspace).Code) > 0).ToBe(True);
  Refused := False;
  try
    CompileRegExp('[[\q{ab|cd}]]', 'v', @CheckClassWorkspace);
  except
    on ETestWorkspaceLimit do
      Refused := True;
  end;
  Expect<Boolean>(Refused).ToBe(True);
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
