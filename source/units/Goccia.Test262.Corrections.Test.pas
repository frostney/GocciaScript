program Goccia.Test262.Corrections.Test;

{$I Goccia.inc}

uses
  {$IFDEF UNIX}
  cthreads,
  BaseUnix,
  {$ENDIF}
  Classes,
  Process,
  SysUtils,

  Goccia.ChildProcess,
  TestingPascalLibrary,
  TestingPascalLibrary.FileSystem,

  Goccia.Base64,
  Goccia.ProcessEncoding,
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
    procedure TestAPartOfACorrectionStopsTheRun;
    procedure TestTheStopNamesTheFileThatDiffers;
    procedure TestAChangedTestStopsTheRun;
    procedure TestARemovedTestStopsTheRun;
    procedure TestACRLFTestIsCorrectedByteForByte;
    procedure TestGitsLineEndingConversionIsOff;
    procedure TestASuiteInsideAnotherRepositoryIsCorrected;
    procedure TestACheckoutCorrectedByAnEarlierRunIsAlreadyApplied;
    procedure TestACheckoutWhoseCommitHasTheCorrectionStopsTheRun;
    procedure TestAnEditedCorrectedTestIsNotTheCommits;
    procedure TestAStagedCorrectionIsNotTheCommits;
    procedure TestACorrectedCommitStopsTheRunWhateverTheWorkingTreeHas;
    procedure TestUnreadablePathsStopTheRun;
    procedure TestAnEmbeddingThatIsNotBase64StopsTheRun;
    procedure TestTheCheckoutsIndexIsLeftAlone;
    {$IFDEF UNIX}
    procedure TestASuiteReachedThroughALinkIsCorrected;
    procedure TestASuiteInsideARepositoryALatinLocaleNamesIsCorrected;
    {$ENDIF}
  protected
    procedure BeforeEach; override;
    procedure AfterEach; override;
  public
    procedure SetupTests; override;
  end;

function Correction(const APatch: RawByteString): TTest262Correction;
begin
  Result.Name := 'test262-1-x.patch';
  Result.EncodedPatch := EncodeBase64Standard(BytesOf(APatch));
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
  Test('a part of an earlier correction stops the run and says how to clear it',
    TestAPartOfACorrectionStopsTheRun);
  Test('the stop names the file that differs, not each file of the correction',
    TestTheStopNamesTheFileThatDiffers);
  Test('a test changed under the correction stops the run',
    TestAChangedTestStopsTheRun);
  Test('a test the suite removed stops the run', TestARemovedTestStopsTheRun);
  Test('a CRLF test is corrected byte for byte',
    TestACRLFTestIsCorrectedByteForByte);
  Test('git''s line ending conversion leaves a corrected test as it is',
    TestGitsLineEndingConversionIsOff);
  Test('a suite inside another git repository is corrected',
    TestASuiteInsideAnotherRepositoryIsCorrected);
  Test('a checkout an earlier run corrected has it already applied',
    TestACheckoutCorrectedByAnEarlierRunIsAlreadyApplied);
  Test('a checkout whose own commit has the correction stops the run',
    TestACheckoutWhoseCommitHasTheCorrectionStopsTheRun);
  Test('a corrected test edited since is still the earlier run''s',
    TestAnEditedCorrectedTestIsNotTheCommits);
  Test('a staged correction is still the earlier run''s',
    TestAStagedCorrectionIsNotTheCommits);
  Test('a commit with the correction stops the run whatever the working ' +
    'tree has', TestACorrectedCommitStopsTheRunWhateverTheWorkingTreeHas);
  Test('a correction whose paths cannot be read stops the run',
    TestUnreadablePathsStopTheRun);
  Test('a correction whose embedding is not base64 stops the run',
    TestAnEmbeddingThatIsNotBase64StopsTheRun);
  Test('the checkout''s index is neither read nor locked',
    TestTheCheckoutsIndexIsLeftAlone);
  {$IFDEF UNIX}
  Test('a suite reached through a symbolic link is corrected',
    TestASuiteReachedThroughALinkIsCorrected);
  Test('a suite inside a repository whose name is not ASCII is corrected ' +
    'under a Latin-1 locale',
    TestASuiteInsideARepositoryALatinLocaleNamesIsCorrected);
  {$ENDIF}
end;

procedure TTest262CorrectionsTests.BeforeEach;
begin
  FRoot := CreateUniqueTempDir('goccia-test262-corrections');
end;

procedure TTest262CorrectionsTests.AfterEach;
begin
  RemoveTempTree(FRoot);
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

{ git in ADirectory, apart from the caller's repository (its GIT_
  variables), hooks, commit signing and line ending conversion; a failure
  fails the test }
procedure TTest262CorrectionsTests.Git(const ADirectory: string;
  const AArguments: array of string);
var
  Process: TChildProcess;
  K: Integer;
  Entry: string;
  LeaveOut: array of string;
begin
  Process := TChildProcess.Create(nil);
  try
    Process.Executable := 'git';
    Process.Parameters.Add('-c');
    Process.Parameters.Add('core.hooksPath=' +
      IncludeTrailingPathDelimiter(FRoot) + 'no-hooks');
    Process.Parameters.Add('-c');
    Process.Parameters.Add('commit.gpgsign=false');
    Process.Parameters.Add('-c');
    Process.Parameters.Add('core.autocrlf=false');
    for K := 0 to High(AArguments) do
      Process.Parameters.Add(AArguments[K]);
    Process.CurrentDirectory := ADirectory;
    LeaveOut := nil;
    for K := 1 to GetEnvironmentVariableCount do
    begin
      Entry := GetEnvironmentString(K);
      if Copy(Entry, 1, 4) = 'GIT_' then
      begin
        SetLength(LeaveOut, Length(LeaveOut) + 1);
        LeaveOut[High(LeaveOut)] := Copy(Entry, 1, Pos('=', Entry) - 1);
      end;
    end;
    Process.InheritEnvironment(LeaveOut);
    Process.Options := [poWaitOnExit];
    Process.Execute;
    if Process.ExitStatus <> 0 then
      raise Exception.CreateFmt('git %s failed in %s with status %d',
        [AArguments[0], ADirectory, Process.ExitStatus]);
  finally
    Process.Free;
  end;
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
  Expect<Boolean>(TryReadTest262CorrectionPaths(
    'diff --git a/test/one.js b/test/one.js'#10 +
    '--- a/test/one.js'#10 +
    '+++ b/test/one.js'#10 +
    '@@ -1,2 +1,1 @@'#10 +
    '--- a/fake.js'#10 +
    ' x'#10 +
    ADDING_PATCH, Paths)).ToBe(True);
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

procedure TTest262CorrectionsTests.TestAPartOfACorrectionStopsTheRun;
begin
  { the correction changes one test and adds another; `git checkout .` takes
    back the first and leaves the added file }
  WriteSuiteFile(SuiteDir, TEST_PATH, ORIGINAL_TEST);
  CommitSuite;
  Expect<Boolean>(ApplyTest262Correction(SuiteDir,
    Correction(CORRECTION_PATCH + ADDING_PATCH)) = tcoApplied).ToBe(True);
  Git(SuiteDir, ['checkout', '-q', '.']);
  Expect<Boolean>(RaisesWith(CORRECTION_PATCH + ADDING_PATCH,
    'git stash -u')).ToBe(True);
  Expect<string>(ReadSuiteFile(SuiteDir, TEST_PATH)).ToBe(ORIGINAL_TEST);
  Git(SuiteDir, ['-c', 'user.name=t', '-c', 'user.email=t@example.invalid',
    'stash', '-q', '-u']);
  Expect<Boolean>(ApplyTest262Correction(SuiteDir,
    Correction(CORRECTION_PATCH + ADDING_PATCH)) = tcoApplied).ToBe(True);
  Expect<string>(ReadSuiteFile(SuiteDir, ADDED_PATH)).ToBe('added();'#10);
end;

procedure TTest262CorrectionsTests.TestTheStopNamesTheFileThatDiffers;
begin
  { the suite has the correction of two files and a third in another text }
  WriteSuiteFile(SuiteDir, TEST_PATH, CORRECTED_TEST);
  WriteSuiteFile(SuiteDir, ADDED_PATH, 'added();'#10);
  WriteSuiteFile(SuiteDir, CRLF_PATH, 'a();'#13#10'assert(3);'#13#10);
  Expect<Boolean>(RaisesWith(CORRECTION_PATCH + ADDING_PATCH + CRLF_PATCH,
    CRLF_PATH)).ToBe(True);
  Expect<Boolean>(RaisesWith(CORRECTION_PATCH + ADDING_PATCH + CRLF_PATCH,
    ADDED_PATH)).ToBe(False);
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

{ Git for Windows sets core.autocrlf=true for the whole machine, so git apply
  wrote corrected tests with CRLF endings there. The suite's own configuration
  sets it here, on every platform: the files keep the committed bytes all the
  same }
procedure TTest262CorrectionsTests.TestGitsLineEndingConversionIsOff;
begin
  WriteSuiteFile(SuiteDir, TEST_PATH, ORIGINAL_TEST);
  CommitSuite;
  Git(SuiteDir, ['config', 'core.autocrlf', 'true']);
  Expect<Boolean>(ApplyTest262Correction(SuiteDir,
    Correction(CORRECTION_PATCH)) = tcoApplied).ToBe(True);
  Expect<string>(ReadSuiteFile(SuiteDir, TEST_PATH)).ToBe(CORRECTED_TEST);
  Expect<Boolean>(ApplyTest262Correction(SuiteDir,
    Correction(CORRECTION_PATCH)) = tcoAlreadyApplied).ToBe(True);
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

procedure TTest262CorrectionsTests.TestAStagedCorrectionIsNotTheCommits;
begin
  WriteSuiteFile(SuiteDir, TEST_PATH, ORIGINAL_TEST);
  CommitSuite;
  ApplyTest262Correction(SuiteDir, Correction(CORRECTION_PATCH));
  Git(SuiteDir, ['add', '.']);
  Expect<Boolean>(ApplyTest262Correction(SuiteDir,
    Correction(CORRECTION_PATCH)) = tcoAlreadyApplied).ToBe(True);
end;

procedure TTest262CorrectionsTests.TestACorrectedCommitStopsTheRunWhateverTheWorkingTreeHas;
begin
  { the commit has the correction; the working tree is back to the test it
    corrects, which a forward apply would take for an uncorrected suite }
  WriteSuiteFile(SuiteDir, TEST_PATH, CORRECTED_TEST);
  CommitSuite;
  WriteSuiteFile(SuiteDir, TEST_PATH, ORIGINAL_TEST);
  Expect<Boolean>(RaisesWith(CORRECTION_PATCH, 'in its own commit')).ToBe(True);
  Expect<string>(ReadSuiteFile(SuiteDir, TEST_PATH)).ToBe(ORIGINAL_TEST);
end;

procedure TTest262CorrectionsTests.TestUnreadablePathsStopTheRun;
begin
  WriteSuiteFile(SuiteDir, TEST_PATH, ORIGINAL_TEST);
  { a path git quotes, for a character it escapes }
  Expect<Boolean>(RaisesWith(
    'diff --git "a/test/built-ins/\303\251.js" "b/test/built-ins/\303\251.js"'#10 +
    '--- "a/test/built-ins/\303\251.js"'#10 +
    '+++ "b/test/built-ins/\303\251.js"'#10 +
    '@@ -1 +1 @@'#10 +
    '-a'#10 +
    '+b'#10, 'cannot read which files')).ToBe(True);
  { a rename with no change, which has no "---" or "+++" header }
  Expect<Boolean>(RaisesWith(CORRECTION_PATCH +
    'diff --git a/test/built-ins/y.js b/test/built-ins/z.js'#10 +
    'similarity index 100%'#10 +
    'rename from test/built-ins/y.js'#10 +
    'rename to test/built-ins/z.js'#10, 'cannot read which files')).ToBe(True);
  Expect<string>(ReadSuiteFile(SuiteDir, TEST_PATH)).ToBe(ORIGINAL_TEST);
end;

{ the embedding is decoded strictly: a damaged one stops the run before git
  sees anything, rather than handing git the bytes a lenient decoder kept.
  Four bad characters keep the four-character grouping, so the alphabet
  check, not the length check, refuses it, and a decoder that skipped them
  would get the correction back whole }
procedure TTest262CorrectionsTests.TestAnEmbeddingThatIsNotBase64StopsTheRun;
var
  Damaged: TTest262Correction;
  Raised: Boolean;
begin
  WriteSuiteFile(SuiteDir, TEST_PATH, ORIGINAL_TEST);
  CommitSuite;
  Damaged := Correction(CORRECTION_PATCH);
  Damaged.EncodedPatch := '****' + Damaged.EncodedPatch;
  Raised := False;
  try
    ApplyTest262Correction(SuiteDir, Damaged);
  except
    on E: ETest262Correction do
      Raised := (Pos('is not valid base64', E.Message) > 0) and
        (Pos(Damaged.Name, E.Message) > 0);
  end;
  Expect<Boolean>(Raised).ToBe(True);
  Expect<string>(ReadSuiteFile(SuiteDir, TEST_PATH)).ToBe(ORIGINAL_TEST);
end;

procedure TTest262CorrectionsTests.TestTheCheckoutsIndexIsLeftAlone;
begin
  { another git command holds the checkout's index; the check of HEAD reads
    it into an index of its own, so it neither waits for nor needs the lock }
  WriteSuiteFile(SuiteDir, TEST_PATH, CORRECTED_TEST);
  CommitSuite;
  WriteSuiteFile(SuiteDir, '.git/index.lock', '');
  Expect<Boolean>(RaisesWith(CORRECTION_PATCH, 'in its own commit')).ToBe(True);
end;

{$IFDEF UNIX}
{ Under a Latin-1 locale the repository's directory is still made under the
  UTF-8 of its name (ADR 0340), so the ceiling that keeps git out of it
  matches only when git is given it as UTF-8 too. Given the locale's bytes,
  git found the outer repository, read the patch's paths against its root
  and applied nothing. }
procedure TTest262CorrectionsTests.TestASuiteInsideARepositoryALatinLocaleNamesIsCorrected;
const
  CP_LATIN1 = 28591;
var
  Outer, Suite: string;
  Saved: TSystemCodePage;
  Outcome: TTest262CorrectionOutcome;
begin
  Outer := IncludeTrailingPathDelimiter(FRoot) + 'outer-d' + Char($00E9);
  Suite := IncludeTrailingPathDelimiter(Outer) + 'suite';
  Expect<Boolean>(ForceDirectories(Outer)).ToBe(True);
  Git(Outer, ['init', '-q', '.']);
  WriteSuiteFile(Suite, TEST_PATH, ORIGINAL_TEST);
  Saved := LocaleCodePage;
  SetLocaleCodePage(CP_LATIN1);
  try
    Outcome := ApplyTest262Correction(Suite, Correction(CORRECTION_PATCH));
  finally
    SetLocaleCodePage(Saved);
  end;
  Expect<Boolean>(Outcome = tcoApplied).ToBe(True);
  Expect<string>(ReadSuiteFile(Suite, TEST_PATH)).ToBe(CORRECTED_TEST);
end;

procedure TTest262CorrectionsTests.TestASuiteReachedThroughALinkIsCorrected;
var
  Outer, Suite, Link: string;
begin
  { the suite is a plain directory inside a repository, reached through a
    link outside it: git walks up from the physical directory, so a ceiling
    taken from the link's parent would not stop it at the suite }
  Outer := IncludeTrailingPathDelimiter(FRoot) + 'outer';
  ForceDirectories(Outer);
  Git(Outer, ['init', '-q', '.']);
  Suite := IncludeTrailingPathDelimiter(Outer) + 'suite';
  WriteSuiteFile(Suite, TEST_PATH, ORIGINAL_TEST);
  Link := IncludeTrailingPathDelimiter(FRoot) + 'link';
  Expect<Integer>(fpSymlink(PAnsiChar(AnsiString(Suite)),
    PAnsiChar(AnsiString(Link)))).ToBe(0);
  try
    Expect<Boolean>(ApplyTest262Correction(Link,
      Correction(CORRECTION_PATCH)) = tcoApplied).ToBe(True);
    Expect<string>(ReadSuiteFile(Suite, TEST_PATH)).ToBe(CORRECTED_TEST);
  finally
    fpUnlink(PAnsiChar(AnsiString(Link)));
  end;
end;
{$ENDIF}

begin
  TestRunnerProgram.AddSuite(
    TTest262CorrectionsTests.Create('Test262 Corrections'));
  TestRunnerProgram.Run;
  ExitCode := TestResultToExitCode;
end.
