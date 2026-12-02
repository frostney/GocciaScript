program Goccia.Test262.Corrections.Test;

{$I Goccia.inc}

uses
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  Classes,
  Process,
  SysUtils,

  ChildProcess,
  TestingPascalLibrary,

  Goccia.Test262.Corrections;

const
  ORIGINAL_TEST = 'a();' + LineEnding + 'assert(1);' + LineEnding + 'b();' +
    LineEnding;
  CORRECTED_TEST = 'a();' + LineEnding + 'assert(2);' + LineEnding + 'b();' +
    LineEnding;
  CHANGED_TEST = 'a();' + LineEnding + 'assert(3);' + LineEnding + 'b();' +
    LineEnding;
  TEST_PATH = 'test/built-ins/x.js';
  CORRECTION_PATCH: UnicodeString =
    'diff --git a/test/built-ins/x.js b/test/built-ins/x.js'#10 +
    'index 1111111..2222222 100644'#10 +
    '--- a/test/built-ins/x.js'#10 +
    '+++ b/test/built-ins/x.js'#10 +
    '@@ -1,3 +1,3 @@'#10 +
    ' a();'#10 +
    '-assert(1);'#10 +
    '+assert(2);'#10 +
    ' b();'#10;

type
  TTest262CorrectionsTests = class(TTestSuite)
  private
    FRoot: string;
    function Correction: TTest262Correction;
    function SuiteDir: string;
    procedure WriteSuiteTest(const ADirectory, AText: string);
    function ReadSuiteTest(const ADirectory: string): string;
    procedure TestPathsComeFromTheFileHeaders;
    procedure TestAppliesToTheSuite;
    procedure TestASecondApplyFindsItAlreadyApplied;
    procedure TestASuiteWithoutTheFileIsLeftAlone;
    procedure TestAChangedTestStopsTheRun;
    procedure TestASuiteInsideAnotherRepositoryIsCorrected;
    procedure TestACheckoutCorrectedByAnEarlierRunIsAlreadyApplied;
    procedure TestACheckoutWhoseCommitHasTheCorrectionStopsTheRun;
  protected
    procedure BeforeEach; override;
    procedure AfterEach; override;
  public
    procedure SetupTests; override;
  end;

procedure RemoveTree(const ADirectory: string);
var
  Search: TSearchRec;
  Path: string;
begin
  if FindFirst(IncludeTrailingPathDelimiter(ADirectory) + '*', faAnyFile,
     Search) = 0 then
  try
    repeat
      if (Search.Name = '.') or (Search.Name = '..') then
        Continue;
      Path := IncludeTrailingPathDelimiter(ADirectory) + Search.Name;
      if (Search.Attr and faDirectory) <> 0 then
        RemoveTree(Path)
      else
        DeleteFile(Path);
    until FindNext(Search) <> 0;
  finally
    FindClose(Search);
  end;
  RemoveDir(ADirectory);
end;

procedure TTest262CorrectionsTests.SetupTests;
begin
  Test('the paths come from the file headers, not from the hunks',
    TestPathsComeFromTheFileHeaders);
  Test('a correction applies to the suite', TestAppliesToTheSuite);
  Test('a second apply finds the correction already applied',
    TestASecondApplyFindsItAlreadyApplied);
  Test('a suite without the corrected file is left alone',
    TestASuiteWithoutTheFileIsLeftAlone);
  Test('a test changed under the correction stops the run',
    TestAChangedTestStopsTheRun);
  Test('a suite inside another git repository is corrected',
    TestASuiteInsideAnotherRepositoryIsCorrected);
  Test('a checkout an earlier run corrected has it already applied',
    TestACheckoutCorrectedByAnEarlierRunIsAlreadyApplied);
  Test('a checkout whose own commit has the correction stops the run',
    TestACheckoutWhoseCommitHasTheCorrectionStopsTheRun);
end;

{ makes ASuiteDir a git checkout whose one commit holds its files }
procedure CommitSuite(const ASuiteDir: string);
var
  Output: AnsiString;
begin
  RunCommandInDir(ASuiteDir, 'git', ['init', '-q', '.'], Output);
  RunCommandInDir(ASuiteDir, 'git', ['add', '.'], Output);
  RunCommandInDir(ASuiteDir, 'git', ['-c', 'user.name=t', '-c',
    'user.email=t@example.invalid', 'commit', '-q', '-m', 'suite'], Output);
end;

procedure TTest262CorrectionsTests.BeforeEach;
begin
  FRoot := IncludeTrailingPathDelimiter(GetTempDir(False)) +
    Format('goccia-test262-corrections-%d-%d', [GetProcessID, Random(MaxInt)]);
  ForceDirectories(FRoot);
end;

procedure TTest262CorrectionsTests.AfterEach;
begin
  RemoveTree(FRoot);
end;

function TTest262CorrectionsTests.Correction: TTest262Correction;
begin
  Result.Name := 'test262-1-x.patch';
  Result.Patch := CORRECTION_PATCH;
end;

function TTest262CorrectionsTests.SuiteDir: string;
begin
  Result := IncludeTrailingPathDelimiter(FRoot) + 'suite';
end;

procedure TTest262CorrectionsTests.WriteSuiteTest(const ADirectory,
  AText: string);
var
  Lines: TStringList;
  Path: string;
begin
  Path := IncludeTrailingPathDelimiter(ADirectory) + SetDirSeparators(TEST_PATH);
  ForceDirectories(ExtractFileDir(Path));
  Lines := TStringList.Create;
  try
    Lines.TextLineBreakStyle := tlbsLF;
    Lines.Text := AText;
    Lines.SaveToFile(Path);
  finally
    Lines.Free;
  end;
end;

function TTest262CorrectionsTests.ReadSuiteTest(
  const ADirectory: string): string;
var
  Lines: TStringList;
begin
  Lines := TStringList.Create;
  try
    Lines.LoadFromFile(IncludeTrailingPathDelimiter(ADirectory) +
      SetDirSeparators(TEST_PATH));
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

procedure TTest262CorrectionsTests.TestPathsComeFromTheFileHeaders;
var
  Paths: TStringArray;
begin
  { the removed hunk line "-- a/fake.js" reads "--- a/fake.js" in the diff }
  Paths := Test262CorrectionPaths(
    'diff --git a/test/one.js b/test/one.js'#10 +
    '--- a/test/one.js'#10 +
    '+++ b/test/one.js'#10 +
    '@@ -1,2 +1,1 @@'#10 +
    '--- a/fake.js'#10 +
    ' x'#10 +
    'diff --git a/test/two.js b/test/two.js'#10 +
    'new file mode 100644'#10 +
    '--- /dev/null'#10 +
    '+++ b/test/two.js'#10 +
    '@@ -0,0 +1 @@'#10 +
    '+y'#10);
  Expect<Integer>(Length(Paths)).ToBe(2);
  Expect<string>(Paths[0]).ToBe('test/one.js');
  Expect<string>(Paths[1]).ToBe('test/two.js');
end;

procedure TTest262CorrectionsTests.TestAppliesToTheSuite;
begin
  WriteSuiteTest(SuiteDir, ORIGINAL_TEST);
  Expect<Boolean>(ApplyTest262Correction(SuiteDir, Correction) =
    tcoApplied).ToBe(True);
  Expect<string>(ReadSuiteTest(SuiteDir)).ToBe(CORRECTED_TEST);
end;

procedure TTest262CorrectionsTests.TestASecondApplyFindsItAlreadyApplied;
begin
  WriteSuiteTest(SuiteDir, ORIGINAL_TEST);
  ApplyTest262Correction(SuiteDir, Correction);
  Expect<Boolean>(ApplyTest262Correction(SuiteDir, Correction) =
    tcoAlreadyApplied).ToBe(True);
  Expect<string>(ReadSuiteTest(SuiteDir)).ToBe(CORRECTED_TEST);
end;

procedure TTest262CorrectionsTests.TestASuiteWithoutTheFileIsLeftAlone;
begin
  ForceDirectories(IncludeTrailingPathDelimiter(SuiteDir) + 'test');
  Expect<Boolean>(ApplyTest262Correction(SuiteDir, Correction) =
    tcoNotInSuite).ToBe(True);
  Expect<Boolean>(FileExists(IncludeTrailingPathDelimiter(SuiteDir) +
    SetDirSeparators(TEST_PATH))).ToBe(False);
end;

procedure TTest262CorrectionsTests.TestAChangedTestStopsTheRun;
var
  Raised: Boolean;
begin
  WriteSuiteTest(SuiteDir, CHANGED_TEST);
  Raised := False;
  try
    ApplyTest262Correction(SuiteDir, Correction);
  except
    on E: ETest262Correction do
      Raised := Pos('test262-1-x.patch does not apply', E.Message) > 0;
  end;
  Expect<Boolean>(Raised).ToBe(True);
  Expect<string>(ReadSuiteTest(SuiteDir)).ToBe(CHANGED_TEST);
end;

procedure TTest262CorrectionsTests.TestASuiteInsideAnotherRepositoryIsCorrected;
var
  Output: AnsiString;
begin
  { git apply run from a directory inside a repository reads the patch's
    paths against that repository's root, finds none of them and exits 0
    having applied nothing }
  Expect<Boolean>(RunCommandInDir(FRoot, 'git', ['init', '-q', '.'],
    Output)).ToBe(True);
  WriteSuiteTest(SuiteDir, ORIGINAL_TEST);
  Expect<Boolean>(ApplyTest262Correction(SuiteDir, Correction) =
    tcoApplied).ToBe(True);
  Expect<string>(ReadSuiteTest(SuiteDir)).ToBe(CORRECTED_TEST);
end;

procedure TTest262CorrectionsTests.TestACheckoutCorrectedByAnEarlierRunIsAlreadyApplied;
begin
  WriteSuiteTest(SuiteDir, ORIGINAL_TEST);
  CommitSuite(SuiteDir);
  Expect<Boolean>(ApplyTest262Correction(SuiteDir, Correction) =
    tcoApplied).ToBe(True);
  Expect<Boolean>(ApplyTest262Correction(SuiteDir, Correction) =
    tcoAlreadyApplied).ToBe(True);
  Expect<string>(ReadSuiteTest(SuiteDir)).ToBe(CORRECTED_TEST);
end;

procedure TTest262CorrectionsTests.TestACheckoutWhoseCommitHasTheCorrectionStopsTheRun;
var
  Raised: Boolean;
begin
  WriteSuiteTest(SuiteDir, CORRECTED_TEST);
  CommitSuite(SuiteDir);
  Raised := False;
  try
    ApplyTest262Correction(SuiteDir, Correction);
  except
    on E: ETest262Correction do
      Raised := Pos('already has test262-1-x.patch in its own commit',
        E.Message) > 0;
  end;
  Expect<Boolean>(Raised).ToBe(True);
end;

begin
  Randomize;
  TestRunnerProgram.AddSuite(
    TTest262CorrectionsTests.Create('Test262 Corrections'));
  TestRunnerProgram.Run;
  ExitCode := TestResultToExitCode;
end.
