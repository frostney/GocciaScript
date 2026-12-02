program Goccia.Test262.Corrections.Test;

{$I Goccia.inc}

uses
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  base64,
  Classes,
  Process,
  SysUtils,

  ChildProcess,
  TestingPascalLibrary,

  Goccia.Test262.Corrections;

const
  ORIGINAL_TEST = 'a();'#10'assert(1);'#10'b();'#10;
  CORRECTED_TEST = 'a();'#10'assert(2);'#10'b();'#10;
  CHANGED_TEST = 'a();'#10'assert(3);'#10'b();'#10;
  TEST_PATH = 'test/built-ins/x.js';
  CORRECTION_PATCH =
    'diff --git a/test/built-ins/x.js b/test/built-ins/x.js'#10 +
    'index 1111111..2222222 100644'#10 +
    '--- a/test/built-ins/x.js'#10 +
    '+++ b/test/built-ins/x.js'#10 +
    '@@ -1,3 +1,3 @@'#10 +
    ' a();'#10 +
    '-assert(1);'#10 +
    '+assert(2);'#10 +
    ' b();'#10;
  { a correction that adds a file and changes none }
  ADDED_PATH = 'test/built-ins/added.js';
  ADDING_PATCH =
    'diff --git a/test/built-ins/added.js b/test/built-ins/added.js'#10 +
    'new file mode 100644'#10 +
    'index 0000000..3333333'#10 +
    '--- /dev/null'#10 +
    '+++ b/test/built-ins/added.js'#10 +
    '@@ -0,0 +1 @@'#10 +
    '+added();'#10;
  { a test committed with CRLF line endings, as some test262 tests are }
  CRLF_PATH = 'test/built-ins/crlf.js';
  CRLF_ORIGINAL = 'a();'#13#10'assert(1);'#13#10;
  CRLF_CORRECTED = 'a();'#13#10'assert(2);'#13#10;
  CRLF_PATCH =
    'diff --git a/test/built-ins/crlf.js b/test/built-ins/crlf.js'#10 +
    '--- a/test/built-ins/crlf.js'#10 +
    '+++ b/test/built-ins/crlf.js'#10 +
    '@@ -1,2 +1,2 @@'#10 +
    ' a();'#13#10 +
    '-assert(1);'#13#10 +
    '+assert(2);'#13#10;

type
  TTest262CorrectionsTests = class(TTestSuite)
  private
    FRoot: string;
    function SuiteDir: string;
    procedure WriteSuiteFile(const ADirectory, APath: string;
      const AText: RawByteString);
    function ReadSuiteFile(const ADirectory, APath: string): RawByteString;
    procedure Git(const ADirectory: string; const AArguments: array of string);
    procedure CommitSuite;
    function RaisesWith(const APatch: RawByteString;
      const AText: string): Boolean;
    procedure TestPathsComeFromTheFileHeaders;
    procedure TestAppliesToTheSuite;
    procedure TestASecondApplyFindsItAlreadyApplied;
    procedure TestASuiteWithoutTheDirectoryIsLeftAlone;
    procedure TestACorrectionThatAddsAFileApplies;
    procedure TestAChangedTestStopsTheRun;
    procedure TestARemovedTestStopsTheRun;
    procedure TestACRLFTestIsCorrectedByteForByte;
    procedure TestASuiteInsideAnotherRepositoryIsCorrected;
    procedure TestACheckoutCorrectedByAnEarlierRunIsAlreadyApplied;
    procedure TestACheckoutWhoseCommitHasTheCorrectionStopsTheRun;
    procedure TestAnEditedCorrectedTestIsNotTheCommits;
  protected
    procedure BeforeEach; override;
    procedure AfterEach; override;
  public
    procedure SetupTests; override;
  end;

function Correction(const APatch: RawByteString): TTest262Correction;
begin
  Result.Name := 'test262-1-x.patch';
  Result.EncodedPatch := EncodeStringBase64(APatch);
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
  Test('a suite without the corrected directory is left alone',
    TestASuiteWithoutTheDirectoryIsLeftAlone);
  Test('a correction that adds a file applies',
    TestACorrectionThatAddsAFileApplies);
  Test('a test changed under the correction stops the run',
    TestAChangedTestStopsTheRun);
  Test('a test the suite removed stops the run', TestARemovedTestStopsTheRun);
  Test('a CRLF test is corrected byte for byte',
    TestACRLFTestIsCorrectedByteForByte);
  Test('a suite inside another git repository is corrected',
    TestASuiteInsideAnotherRepositoryIsCorrected);
  Test('a checkout an earlier run corrected has it already applied',
    TestACheckoutCorrectedByAnEarlierRunIsAlreadyApplied);
  Test('a checkout whose own commit has the correction stops the run',
    TestACheckoutWhoseCommitHasTheCorrectionStopsTheRun);
  Test('a corrected test edited since is still the earlier run''s',
    TestAnEditedCorrectedTestIsNotTheCommits);
end;

procedure TTest262CorrectionsTests.BeforeEach;
begin
  FRoot := CreateUniqueTempDir('goccia-test262-corrections');
end;

procedure TTest262CorrectionsTests.AfterEach;
begin
  RemoveTree(FRoot);
end;

function TTest262CorrectionsTests.SuiteDir: string;
begin
  Result := IncludeTrailingPathDelimiter(FRoot) + 'suite';
end;

procedure TTest262CorrectionsTests.WriteSuiteFile(const ADirectory,
  APath: string; const AText: RawByteString);
var
  Path: string;
  Stream: TFileStream;
begin
  Path := IncludeTrailingPathDelimiter(ADirectory) + SetDirSeparators(APath);
  ForceDirectories(ExtractFileDir(Path));
  Stream := TFileStream.Create(Path, fmCreate);
  try
    if Length(AText) > 0 then
      Stream.WriteBuffer(AText[1], Length(AText));
  finally
    Stream.Free;
  end;
end;

function TTest262CorrectionsTests.ReadSuiteFile(const ADirectory,
  APath: string): RawByteString;
var
  Stream: TFileStream;
begin
  Stream := TFileStream.Create(IncludeTrailingPathDelimiter(ADirectory) +
    SetDirSeparators(APath), fmOpenRead);
  try
    SetLength(Result, Stream.Size);
    if Stream.Size > 0 then
      Stream.ReadBuffer(Result[1], Stream.Size);
  finally
    Stream.Free;
  end;
end;

{ git in ADirectory, apart from the caller's hooks, commit signing and line
  ending conversion; a failure fails the test }
procedure TTest262CorrectionsTests.Git(const ADirectory: string;
  const AArguments: array of string);
var
  { what RunCommandInDir takes }
  Arguments: array of AnsiString;
  Output: AnsiString;
  K: Integer;
begin
  SetLength(Arguments, Length(AArguments) + 6);
  Arguments[0] := '-c';
  Arguments[1] := AnsiString('core.hooksPath=' +
    IncludeTrailingPathDelimiter(FRoot) + 'no-hooks');
  Arguments[2] := '-c';
  Arguments[3] := 'commit.gpgsign=false';
  Arguments[4] := '-c';
  Arguments[5] := 'core.autocrlf=false';
  for K := 0 to High(AArguments) do
    Arguments[K + 6] := AnsiString(AArguments[K]);
  if not RunCommandInDir(AnsiString(ADirectory), 'git', Arguments, Output) then
    raise Exception.CreateFmt('git %s failed in %s: %s',
      [AArguments[0], ADirectory, Output]);
end;

{ makes the suite a git checkout whose one commit holds its files }
procedure TTest262CorrectionsTests.CommitSuite;
begin
  Git(SuiteDir, ['init', '-q', '.']);
  Git(SuiteDir, ['add', '.']);
  Git(SuiteDir, ['-c', 'user.name=t', '-c', 'user.email=t@example.invalid',
    'commit', '-q', '-m', 'suite']);
end;

function TTest262CorrectionsTests.RaisesWith(const APatch: RawByteString;
  const AText: string): Boolean;
begin
  Result := False;
  try
    ApplyTest262Correction(SuiteDir, Correction(APatch));
  except
    on E: ETest262Correction do
      Result := (Pos(AText, E.Message) > 0) and
        (Pos('test262-1-x.patch', E.Message) > 0);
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
    ADDING_PATCH);
  Expect<Integer>(Length(Paths)).ToBe(2);
  Expect<string>(Paths[0]).ToBe('test/one.js');
  Expect<string>(Paths[1]).ToBe(ADDED_PATH);
end;

procedure TTest262CorrectionsTests.TestAppliesToTheSuite;
begin
  WriteSuiteFile(SuiteDir, TEST_PATH, ORIGINAL_TEST);
  Expect<Boolean>(ApplyTest262Correction(SuiteDir,
    Correction(CORRECTION_PATCH)) = tcoApplied).ToBe(True);
  Expect<string>(ReadSuiteFile(SuiteDir, TEST_PATH)).ToBe(CORRECTED_TEST);
end;

procedure TTest262CorrectionsTests.TestASecondApplyFindsItAlreadyApplied;
begin
  WriteSuiteFile(SuiteDir, TEST_PATH, ORIGINAL_TEST);
  ApplyTest262Correction(SuiteDir, Correction(CORRECTION_PATCH));
  Expect<Boolean>(ApplyTest262Correction(SuiteDir,
    Correction(CORRECTION_PATCH)) = tcoAlreadyApplied).ToBe(True);
  Expect<string>(ReadSuiteFile(SuiteDir, TEST_PATH)).ToBe(CORRECTED_TEST);
end;

procedure TTest262CorrectionsTests.TestASuiteWithoutTheDirectoryIsLeftAlone;
begin
  WriteSuiteFile(SuiteDir, 'test/language/other.js', ORIGINAL_TEST);
  Expect<Boolean>(ApplyTest262Correction(SuiteDir,
    Correction(CORRECTION_PATCH)) = tcoNotInSuite).ToBe(True);
  Expect<Boolean>(ApplyTest262Correction(SuiteDir,
    Correction(ADDING_PATCH)) = tcoNotInSuite).ToBe(True);
  Expect<Boolean>(FileExists(IncludeTrailingPathDelimiter(SuiteDir) +
    SetDirSeparators(ADDED_PATH))).ToBe(False);
end;

procedure TTest262CorrectionsTests.TestACorrectionThatAddsAFileApplies;
begin
  WriteSuiteFile(SuiteDir, TEST_PATH, ORIGINAL_TEST);
  Expect<Boolean>(ApplyTest262Correction(SuiteDir,
    Correction(ADDING_PATCH)) = tcoApplied).ToBe(True);
  Expect<string>(ReadSuiteFile(SuiteDir, ADDED_PATH)).ToBe('added();'#10);
  Expect<Boolean>(ApplyTest262Correction(SuiteDir,
    Correction(ADDING_PATCH)) = tcoAlreadyApplied).ToBe(True);
end;

procedure TTest262CorrectionsTests.TestAChangedTestStopsTheRun;
begin
  WriteSuiteFile(SuiteDir, TEST_PATH, CHANGED_TEST);
  Expect<Boolean>(RaisesWith(CORRECTION_PATCH, 'does not apply')).ToBe(True);
  Expect<string>(ReadSuiteFile(SuiteDir, TEST_PATH)).ToBe(CHANGED_TEST);
end;

procedure TTest262CorrectionsTests.TestARemovedTestStopsTheRun;
begin
  { the directory has other tests, but no longer the one corrected }
  WriteSuiteFile(SuiteDir, 'test/built-ins/y.js', ORIGINAL_TEST);
  Expect<Boolean>(RaisesWith(CORRECTION_PATCH, 'does not apply')).ToBe(True);
end;

procedure TTest262CorrectionsTests.TestACRLFTestIsCorrectedByteForByte;
begin
  WriteSuiteFile(SuiteDir, CRLF_PATH, CRLF_ORIGINAL);
  Expect<Boolean>(ApplyTest262Correction(SuiteDir,
    Correction(CRLF_PATCH)) = tcoApplied).ToBe(True);
  Expect<string>(ReadSuiteFile(SuiteDir, CRLF_PATH)).ToBe(CRLF_CORRECTED);
  Expect<Boolean>(ApplyTest262Correction(SuiteDir,
    Correction(CRLF_PATCH)) = tcoAlreadyApplied).ToBe(True);
end;

procedure TTest262CorrectionsTests.TestASuiteInsideAnotherRepositoryIsCorrected;
begin
  { git apply run from a directory inside a repository reads the patch's
    paths against that repository's root, finds none of them and exits 0
    having applied nothing }
  Git(FRoot, ['init', '-q', '.']);
  WriteSuiteFile(SuiteDir, TEST_PATH, ORIGINAL_TEST);
  Expect<Boolean>(ApplyTest262Correction(SuiteDir,
    Correction(CORRECTION_PATCH)) = tcoApplied).ToBe(True);
  Expect<string>(ReadSuiteFile(SuiteDir, TEST_PATH)).ToBe(CORRECTED_TEST);
end;

procedure TTest262CorrectionsTests.TestACheckoutCorrectedByAnEarlierRunIsAlreadyApplied;
begin
  WriteSuiteFile(SuiteDir, TEST_PATH, ORIGINAL_TEST);
  CommitSuite;
  Expect<Boolean>(ApplyTest262Correction(SuiteDir,
    Correction(CORRECTION_PATCH)) = tcoApplied).ToBe(True);
  Expect<Boolean>(ApplyTest262Correction(SuiteDir,
    Correction(CORRECTION_PATCH)) = tcoAlreadyApplied).ToBe(True);
  Expect<string>(ReadSuiteFile(SuiteDir, TEST_PATH)).ToBe(CORRECTED_TEST);
end;

procedure TTest262CorrectionsTests.TestACheckoutWhoseCommitHasTheCorrectionStopsTheRun;
begin
  WriteSuiteFile(SuiteDir, TEST_PATH, CORRECTED_TEST);
  CommitSuite;
  Expect<Boolean>(RaisesWith(CORRECTION_PATCH, 'in its own commit')).ToBe(True);
end;

procedure TTest262CorrectionsTests.TestAnEditedCorrectedTestIsNotTheCommits;
begin
  { the commit has the original test; the working tree has the correction
    and an edit elsewhere in the file, which a check of the working tree's
    cleanliness would take for the commit's }
  WriteSuiteFile(SuiteDir, TEST_PATH, ORIGINAL_TEST);
  CommitSuite;
  ApplyTest262Correction(SuiteDir, Correction(CORRECTION_PATCH));
  WriteSuiteFile(SuiteDir, TEST_PATH, CORRECTED_TEST + 'c();'#10);
  Expect<Boolean>(ApplyTest262Correction(SuiteDir,
    Correction(CORRECTION_PATCH)) = tcoAlreadyApplied).ToBe(True);
end;

begin
  TestRunnerProgram.AddSuite(
    TTest262CorrectionsTests.Create('Test262 Corrections'));
  TestRunnerProgram.Run;
  ExitCode := TestResultToExitCode;
end.
