program TestingPascalLibrary.Test;

{$I Shared.inc}

uses
  {$IFDEF UNIX}BaseUnix,{$ENDIF}
  SysUtils,

  DetailedError,
  TestingPascalLibrary;

type
  TTestingPascalLibraryTests = class(TTestSuite)
  private
    procedure TestStringMismatchShowsBothStrings;
    procedure TestNonASCIIStringMismatchShowsBothStrings;
    procedure TestAnsiStringMismatchShowsBothStrings;
    procedure TestWideStringMismatchShowsBothStrings;
    procedure TestShortStringMismatchShowsBothStrings;
    procedure TestUniqueTempDirsSkipATakenName;
    procedure TestUniqueTempDirFailsAtOnceWithoutATempDir;
    procedure TestRemoveTempTreeRemovesFilesAndDirectories;
    procedure TestRemoveTempTreeWithNothingThereSucceeds;
    procedure TestRemoveTempTreeRemovesDanglingAndSelfLinks;
    procedure TestRemoveTempTreeLeavesALinkedDirectoryWhole;
    procedure TestRemoveTempTreeLeavesALinkedFile;
    procedure TestRemoveTempTreeRemovesALinkGivenAsThePath;
    procedure TestRemoveTempTreeRemovesALockedDirectory;
    procedure TestRemoveTempTreeReportsWhatItCannotRemove;
    procedure TestRemoveTempTreeReportsWhatItCannotRead;
    procedure TestRemoveTempTreeRemovesNamesTheCodePageCannotSpell;
    procedure TestRemoveTempTreeRemovesANameThatIsNotUTF8;
    procedure TestRemoveTempTreeRefusesARelativePath;
    procedure TestRemoveTempTreeRefusesADotName;
    procedure TestRunnerTempFolderIsTheOneRead;
    procedure TestRemoveTempTreeLeavesAJunctionTargetWhole;
    procedure TestRemoveTempTreeRemovesReadOnlyEntries;
    procedure TestAfterEachRunsAfterFailedAssertion;
    procedure TestAfterEachRunsAfterRaisedException;
    procedure TestOwnFailureIsReportedWhenAfterEachAlsoRaises;
    procedure TestAfterEachFailureAfterPassingTestFailsThatTest;
    procedure TestFailingBeforeEachSkipsTestAndAfterEach;
    procedure TestSkippedAndAssertionlessTestsKeepLifecycleContract;
    procedure TestAfterEachRemovesTempDirAfterFailingTest;
    procedure TestAfterEachRunsAfterNonExceptionObjectRaise;
    procedure TestAfterAllRunsOnceWhenAfterAllRaises;
    procedure TestAfterAllRunsOnceWhenSuiteCompletesNormally;
    procedure TestAfterAllRunsOnceWhenTestLoopRaises;
    procedure TestFailingBeforeAllSkipsTestsAndAfterAll;
    procedure TestSilentDefaultsToFalseAndSuppressesOutput;
  public
    procedure SetupTests; override;
  end;

const
  // scripts/run-unit-tests.sh and ./build.pas tests --run-tests set it to the
  // folder they gave the program as its temp folder and inspect afterwards
  RUNNER_TEMP_VARIABLE = 'GOCCIA_UNIT_TEST_TEMP';
  ACTUAL_TEXT = 'evil';
  EXPECTED_TEXT = 'Provider package file github:frostney/raylib@v1.0.0/' +
    'vendor/config.yaml changed after it was verified';
  MISMATCH_MESSAGE = 'Expected "' + ACTUAL_TEXT + '" to be "' +
    EXPECTED_TEXT + '"';

procedure TTestingPascalLibraryTests.SetupTests;
begin
  Test('A failing string assertion shows both strings in full',
    TestStringMismatchShowsBothStrings);
  Test('A failing string assertion shows non-ASCII text as text',
    TestNonASCIIStringMismatchShowsBothStrings);
  Test('A failing AnsiString assertion shows both strings in full',
    TestAnsiStringMismatchShowsBothStrings);
  Test('A failing WideString assertion shows both strings in full',
    TestWideStringMismatchShowsBothStrings);
  Test('A failing ShortString assertion shows both strings in full',
    TestShortStringMismatchShowsBothStrings);
  Test('CreateUniqueTempDir skips exactly the name already taken',
    TestUniqueTempDirsSkipATakenName);
  Test('CreateUniqueTempDir fails at once, naming the cause, without a temp directory',
    TestUniqueTempDirFailsAtOnceWithoutATempDir);
  Test('RemoveTempTree removes files and nested directories',
    TestRemoveTempTreeRemovesFilesAndDirectories);
  Test('RemoveTempTree succeeds when nothing is at the path',
    TestRemoveTempTreeWithNothingThereSucceeds);
  Test('RemoveTempTree refuses a path that is not absolute',
    TestRemoveTempTreeRefusesARelativePath);
  Test('RemoveTempTree refuses a path with a . or .. name',
    TestRemoveTempTreeRefusesADotName);
  Test('AfterEach runs once after a failing assertion and between surrounding tests',
    TestAfterEachRunsAfterFailedAssertion);
  Test('AfterEach runs once after a test raises a non-assertion or detailed exception',
    TestAfterEachRunsAfterRaisedException);
  Test('The test''s own failure is reported when AfterEach also raises',
    TestOwnFailureIsReportedWhenAfterEachAlsoRaises);
  Test('An exception from AfterEach after a passing test fails that test',
    TestAfterEachFailureAfterPassingTestFailsThatTest);
  Test('A failing BeforeEach skips both the test and AfterEach',
    TestFailingBeforeEachSkipsTestAndAfterEach);
  Test('Skipped and assertionless tests keep their lifecycle contract',
    TestSkippedAndAssertionlessTestsKeepLifecycleContract);
  Test('AfterEach removes a test''s temp directory after a failing test',
    TestAfterEachRemovesTempDirAfterFailingTest);
  Test('AfterEach runs once when a test raises a non-Exception object',
    TestAfterEachRunsAfterNonExceptionObjectRaise);
  Test('AfterAll runs once and propagates its error when AfterAll raises',
    TestAfterAllRunsOnceWhenAfterAllRaises);
  Test('AfterAll runs once after passing or failing suites and continues to later suites',
    TestAfterAllRunsOnceWhenSuiteCompletesNormally);
  Test('AfterAll runs once when the test loop raises a non-Exception object',
    TestAfterAllRunsOnceWhenTestLoopRaises);
  Test('A failing BeforeAll skips the suite''s tests, AfterAll, and later suites',
    TestFailingBeforeAllSkipsTestsAndAfterAll);
  Test('TTestRunner.Silent defaults to False and suppresses runner output',
    TestSilentDefaultsToFalseAndSuppressesOutput);
  if GetEnvironmentVariable(RUNNER_TEMP_VARIABLE) <> '' then
    Test('The temp folder a runner inspects is the one GetTempDir reads',
      TestRunnerTempFolderIsTheOneRead)
  else
    Skip('The temp folder a runner inspects is the one GetTempDir reads',
      TestRunnerTempFolderIsTheOneRead,
      'only scripts/run-unit-tests.sh and ./build.pas tests --run-tests name that folder');
  {$IFDEF UNIX}
  Test('RemoveTempTree removes a dangling link and a link to itself',
    TestRemoveTempTreeRemovesDanglingAndSelfLinks);
  Test('RemoveTempTree removes a link to a directory, not what is in it',
    TestRemoveTempTreeLeavesALinkedDirectoryWhole);
  Test('RemoveTempTree removes a link to a file, not the file',
    TestRemoveTempTreeLeavesALinkedFile);
  Test('RemoveTempTree removes a link given as the path, not its target',
    TestRemoveTempTreeRemovesALinkGivenAsThePath);
  Test('RemoveTempTree removes a directory without read or search permission',
    TestRemoveTempTreeRemovesALockedDirectory);
  Test('RemoveTempTree answers False for an entry it cannot remove',
    TestRemoveTempTreeReportsWhatItCannotRemove);
  Test('RemoveTempTree answers False for an entry it cannot read',
    TestRemoveTempTreeReportsWhatItCannotRead);
  Test('RemoveTempTree removes names the locale''s code page cannot spell',
    TestRemoveTempTreeRemovesNamesTheCodePageCannotSpell);
  {$ELSE}
  Skip('RemoveTempTree removes a dangling link and a link to itself',
    TestRemoveTempTreeRemovesDanglingAndSelfLinks,
    'the tests make symbolic links only on Linux and macOS');
  Skip('RemoveTempTree removes a link to a directory, not what is in it',
    TestRemoveTempTreeLeavesALinkedDirectoryWhole,
    'the tests make symbolic links only on Linux and macOS');
  Skip('RemoveTempTree removes a link to a file, not the file',
    TestRemoveTempTreeLeavesALinkedFile,
    'the tests make symbolic links only on Linux and macOS');
  Skip('RemoveTempTree removes a link given as the path, not its target',
    TestRemoveTempTreeRemovesALinkGivenAsThePath,
    'the tests make symbolic links only on Linux and macOS');
  Skip('RemoveTempTree removes a directory without read or search permission',
    TestRemoveTempTreeRemovesALockedDirectory,
    'permission bits are a Linux and macOS notion');
  Skip('RemoveTempTree answers False for an entry it cannot remove',
    TestRemoveTempTreeReportsWhatItCannotRemove,
    'permission bits are a Linux and macOS notion');
  Skip('RemoveTempTree answers False for an entry it cannot read',
    TestRemoveTempTreeReportsWhatItCannotRead,
    'permission bits are a Linux and macOS notion');
  Skip('RemoveTempTree removes names the locale''s code page cannot spell',
    TestRemoveTempTreeRemovesNamesTheCodePageCannotSpell,
    'only Linux and macOS take the file-name code page from the locale');
  {$ENDIF}
  {$IF DEFINED(UNIX) AND NOT DEFINED(DARWIN)}
  Test('RemoveTempTree removes a name that is not UTF-8',
    TestRemoveTempTreeRemovesANameThatIsNotUTF8);
  {$ELSE}
  Skip('RemoveTempTree removes a name that is not UTF-8',
    TestRemoveTempTreeRemovesANameThatIsNotUTF8,
    'this host refuses a file name that is not UTF-8, or has none');
  {$IFEND}
  {$IFDEF MSWINDOWS}
  Test('RemoveTempTree removes a junction, not what is in its target',
    TestRemoveTempTreeLeavesAJunctionTargetWhole);
  Test('RemoveTempTree removes read-only files and a read-only directory',
    TestRemoveTempTreeRemovesReadOnlyEntries);
  {$ELSE}
  Skip('RemoveTempTree removes a junction, not what is in its target',
    TestRemoveTempTreeLeavesAJunctionTargetWhole,
    'junctions exist only on Windows');
  Skip('RemoveTempTree removes read-only files and a read-only directory',
    TestRemoveTempTreeRemovesReadOnlyEntries,
    'the read-only attribute is a Windows notion');
  {$ENDIF}
end;

procedure TTestingPascalLibraryTests.TestStringMismatchShowsBothStrings;
var
  Message: string;
begin
  Message := '';
  try
    Expect<string>(ACTUAL_TEXT).ToBe(EXPECTED_TEXT);
  except
    on E: ETestAssertionError do
      Message := E.Message;
  end;
  Expect<string>(Message).ToBe(MISMATCH_MESSAGE);
end;

procedure TTestingPascalLibraryTests.TestNonASCIIStringMismatchShowsBothStrings;
var
  Expected, Message: string;
begin
  Message := '';
  try
    Expect<string>('caf'#$00E9).ToBe(#$00FC'ber '#$D83D#$DE00);
  except
    on E: ETestAssertionError do
      Message := E.Message;
  end;
  { The RTL's Exception keeps its message as an AnsiString in the system
    code page, UTF-8, where only a lone surrogate would change. Expect the
    message as Exception holds it.
    The text goes through a variable so that the conversion runs when the
    test runs, not when the compiler folds a constant. }
  Expected := 'Expected "caf'#$00E9'" to be "'#$00FC'ber '#$D83D#$DE00'"';
  Expect<string>(Message).ToBe(string(AnsiString(Expected)));
end;

procedure TTestingPascalLibraryTests.TestAnsiStringMismatchShowsBothStrings;
var
  Message: string;
begin
  Message := '';
  try
    Expect<AnsiString>(AnsiString(ACTUAL_TEXT)).ToBe(
      AnsiString(EXPECTED_TEXT));
  except
    on E: ETestAssertionError do
      Message := E.Message;
  end;
  Expect<string>(Message).ToBe(MISMATCH_MESSAGE);
end;

procedure TTestingPascalLibraryTests.TestWideStringMismatchShowsBothStrings;
var
  Message: string;
begin
  Message := '';
  try
    Expect<WideString>(WideString(ACTUAL_TEXT)).ToBe(
      WideString(EXPECTED_TEXT));
  except
    on E: ETestAssertionError do
      Message := E.Message;
  end;
  Expect<string>(Message).ToBe(MISMATCH_MESSAGE);
end;

procedure TTestingPascalLibraryTests.TestShortStringMismatchShowsBothStrings;
var
  Message: string;
begin
  Message := '';
  try
    Expect<ShortString>(ShortString(ACTUAL_TEXT)).ToBe(
      ShortString(EXPECTED_TEXT));
  except
    on E: ETestAssertionError do
      Message := E.Message;
  end;
  Expect<string>(Message).ToBe(MISMATCH_MESSAGE);
end;

procedure TTestingPascalLibraryTests.TestUniqueTempDirsSkipATakenName;
const
  PREFIX = 'goccia-unique-temp-';
var
  First, Taken, Second, Stem, Rest: string;
  Count: Integer;
begin
  First := CreateUniqueTempDir(PREFIX);
  Taken := '';
  Second := '';
  try
    Stem := PREFIX + IntToStr(GetProcessID) + '-';
    Expect<Boolean>(Pos(Stem, ExtractFileName(First)) = 1).ToBe(True);
    Expect<Boolean>(DirectoryExists(First)).ToBe(True);
    // the name the next call tries first, as a run that died under a pid now
    // reused could have left it: the call must skip exactly that one name
    Rest := Copy(ExtractFileName(First), Length(Stem) + 1, MaxInt);
    Count := StrToInt(Rest);
    Taken := ExtractFilePath(First) + Stem + IntToStr(Count + 1);
    Expect<Boolean>(CreateDir(Taken)).ToBe(True);
    Second := CreateUniqueTempDir(PREFIX);
    Expect<string>(Second).ToBe(ExtractFilePath(First) + Stem + IntToStr(Count + 2));
    Expect<Boolean>(DirectoryExists(Second)).ToBe(True);
  finally
    RemoveDir(First);
    if Taken <> '' then
      RemoveDir(Taken);
    if Second <> '' then
      RemoveDir(Second);
  end;
end;

// OnGetTempDir's type returns an AnsiString
function MissingTempDir(AGlobal: Boolean): AnsiString;
begin
  Result := AnsiString(IncludeTrailingPathDelimiter(GetCurrentDir) + 'goccia-no-such-temp-dir' + PathDelim);
end;

procedure TTestingPascalLibraryTests.TestUniqueTempDirFailsAtOnceWithoutATempDir;
var
  Saved: TGetTempDirEvent;
  Message: string;
begin
  Saved := OnGetTempDir;
  OnGetTempDir := MissingTempDir;
  Message := '';
  try
    try
      CreateUniqueTempDir('goccia-unique-temp-');
    except
      on E: Exception do
        Message := E.Message;
    end;
  finally
    OnGetTempDir := Saved;
  end;
  // the first failure names the path and its cause; it does not try 100 names
  Expect<Boolean>(Pos('Could not create the temp directory ' + string(MissingTempDir(False)), Message) = 1).ToBe(True);
end;

procedure WriteTestFile(const APath, AText: string);
var
  Handle: THandle;
  Bytes: RawByteString;
begin
  Handle := FileCreate(APath);
  if Handle = THandle(-1) then
    raise Exception.CreateFmt('Could not create %s', [APath]);
  try
    Bytes := UTF8Encode(AText);
    if Length(Bytes) > 0 then
      FileWrite(Handle, Bytes[1], Length(Bytes));
  finally
    FileClose(Handle);
  end;
end;

{$IFDEF UNIX}
procedure MakeLink(const ATarget, ALinkPath: string);
begin
  if fpSymlink(PAnsiChar(AnsiString(ATarget)),
    PAnsiChar(AnsiString(ALinkPath))) <> 0 then
    raise Exception.CreateFmt('Could not link %s to %s', [ALinkPath, ATarget]);
end;

// True when something, a dangling link included, is at APath
function SomethingAt(const APath: string): Boolean;
var
  Info: Stat;
begin
  Result := fpLstat(AnsiString(APath), Info) = 0;
end;
{$ENDIF}

// A directory outside the tree a test removes, holding the file kept.txt,
// which must still be there after the removal; the test removes it itself,
// without RemoveTempTree
function CreateOutsideDir: string;
begin
  Result := CreateUniqueTempDir('goccia-remove-tree-outside-');
  WriteTestFile(Result + PathDelim + 'kept.txt', 'kept');
end;

procedure RemoveOutsideDir(const ADirectory: string);
begin
  DeleteFile(ADirectory + PathDelim + 'kept.txt');
  RemoveDir(ADirectory);
end;

procedure TTestingPascalLibraryTests.TestRemoveTempTreeRemovesFilesAndDirectories;
var
  Root: string;
begin
  Root := CreateUniqueTempDir('goccia-remove-tree-');
  WriteTestFile(Root + PathDelim + 'top.txt', 'top');
  ForceDirectories(Root + PathDelim + 'a' + PathDelim + 'b');
  WriteTestFile(Root + PathDelim + 'a' + PathDelim + 'b' + PathDelim +
    'deep.txt', 'deep');
  CreateDir(Root + PathDelim + 'empty');
  Expect<Boolean>(RemoveTempTree(Root)).ToBe(True);
  Expect<Boolean>(DirectoryExists(Root)).ToBe(False);
end;

procedure TTestingPascalLibraryTests.TestRemoveTempTreeWithNothingThereSucceeds;
var
  Root: string;
begin
  Root := CreateUniqueTempDir('goccia-remove-tree-');
  RemoveDir(Root);
  Expect<Boolean>(RemoveTempTree(Root)).ToBe(True);
end;

procedure TTestingPascalLibraryTests.TestRemoveTempTreeRemovesDanglingAndSelfLinks;
{$IFDEF UNIX}
var
  Root: string;
begin
  Root := CreateUniqueTempDir('goccia-remove-tree-');
  CreateDir(Root + PathDelim + 'sub');
  // the target was there and is gone, as after a test removed it
  CreateDir(Root + PathDelim + 'gone');
  MakeLink(Root + PathDelim + 'gone', Root + PathDelim + 'sub' + PathDelim +
    'dangling');
  RemoveDir(Root + PathDelim + 'gone');
  MakeLink(Root + PathDelim + 'self', Root + PathDelim + 'self');
  Expect<Boolean>(RemoveTempTree(Root)).ToBe(True);
  Expect<Boolean>(SomethingAt(Root)).ToBe(False);
end;
{$ELSE}
begin
end;
{$ENDIF}

procedure TTestingPascalLibraryTests.TestRemoveTempTreeLeavesALinkedDirectoryWhole;
{$IFDEF UNIX}
var
  Root, Outside: string;
begin
  Outside := CreateOutsideDir;
  try
    Root := CreateUniqueTempDir('goccia-remove-tree-');
    MakeLink(Outside, Root + PathDelim + 'to-outside');
    Expect<Boolean>(RemoveTempTree(Root)).ToBe(True);
    Expect<Boolean>(SomethingAt(Root)).ToBe(False);
    Expect<Boolean>(FileExists(Outside + PathDelim + 'kept.txt')).ToBe(True);
  finally
    RemoveOutsideDir(Outside);
  end;
end;
{$ELSE}
begin
end;
{$ENDIF}

procedure TTestingPascalLibraryTests.TestRemoveTempTreeLeavesALinkedFile;
{$IFDEF UNIX}
var
  Root, Outside: string;
begin
  Outside := CreateOutsideDir;
  try
    Root := CreateUniqueTempDir('goccia-remove-tree-');
    MakeLink(Outside + PathDelim + 'kept.txt', Root + PathDelim + 'to-kept');
    Expect<Boolean>(RemoveTempTree(Root)).ToBe(True);
    Expect<Boolean>(SomethingAt(Root)).ToBe(False);
    Expect<Boolean>(FileExists(Outside + PathDelim + 'kept.txt')).ToBe(True);
  finally
    RemoveOutsideDir(Outside);
  end;
end;
{$ELSE}
begin
end;
{$ENDIF}

procedure TTestingPascalLibraryTests.TestRemoveTempTreeRemovesALinkGivenAsThePath;
{$IFDEF UNIX}
var
  Root, Outside: string;
begin
  Outside := CreateOutsideDir;
  Root := '';
  try
    Root := CreateUniqueTempDir('goccia-remove-tree-');
    MakeLink(Outside, Root + PathDelim + 'link');
    Expect<Boolean>(RemoveTempTree(Root + PathDelim + 'link')).ToBe(True);
    Expect<Boolean>(SomethingAt(Root + PathDelim + 'link')).ToBe(False);
    Expect<Boolean>(FileExists(Outside + PathDelim + 'kept.txt')).ToBe(True);
  finally
    RemoveDir(Root);
    RemoveOutsideDir(Outside);
  end;
end;
{$ELSE}
begin
end;
{$ENDIF}

procedure TTestingPascalLibraryTests.TestRemoveTempTreeRemovesALockedDirectory;
{$IFDEF UNIX}
const
  NO_PERMISSIONS = 0;
var
  Root, Locked: string;
begin
  Root := CreateUniqueTempDir('goccia-remove-tree-');
  Locked := Root + PathDelim + 'locked';
  CreateDir(Locked);
  CreateDir(Locked + PathDelim + 'inner');
  WriteTestFile(Locked + PathDelim + 'inner' + PathDelim + 'file.txt', 'x');
  fpChmod(AnsiString(Locked + PathDelim + 'inner'), NO_PERMISSIONS);
  fpChmod(AnsiString(Locked), NO_PERMISSIONS);
  Expect<Boolean>(RemoveTempTree(Root)).ToBe(True);
  Expect<Boolean>(SomethingAt(Root)).ToBe(False);
end;
{$ELSE}
begin
end;
{$ENDIF}

procedure TTestingPascalLibraryTests.TestRemoveTempTreeReportsWhatItCannotRemove;
{$IFDEF UNIX}
const
  READ_AND_SEARCH = &500;
var
  Root, Parent, Child: string;
  Removed: Boolean;
begin
  Root := CreateUniqueTempDir('goccia-remove-tree-');
  Parent := Root + PathDelim + 'parent';
  Child := Parent + PathDelim + 'child.txt';
  CreateDir(Parent);
  WriteTestFile(Child, 'x');
  // the parent is outside the tree asked for, so it keeps its permissions and
  // the child cannot be unlinked from it
  fpChmod(AnsiString(Parent), READ_AND_SEARCH);
  Removed := RemoveTempTree(Child);
  fpChmod(AnsiString(Parent), S_IRWXU);
  // the superuser unlinks it all the same
  Expect<Boolean>(Removed).ToBe(fpGetEUid = 0);
  Expect<Boolean>(RemoveTempTree(Root)).ToBe(True);
  Expect<Boolean>(SomethingAt(Root)).ToBe(False);
end;
{$ELSE}
begin
end;
{$ENDIF}

procedure TTestingPascalLibraryTests.TestRemoveTempTreeReportsWhatItCannotRead;
{$IFDEF UNIX}
const
  NO_PERMISSIONS = 0;
var
  Root, Parent, Child: string;
  Removed: Boolean;
begin
  Root := CreateUniqueTempDir('goccia-remove-tree-');
  Parent := Root + PathDelim + 'parent';
  Child := Parent + PathDelim + 'child.txt';
  CreateDir(Parent);
  WriteTestFile(Child, 'x');
  // without search permission on the parent the child cannot even be looked
  // at, which is not the same as nothing being there
  fpChmod(AnsiString(Parent), NO_PERMISSIONS);
  Removed := RemoveTempTree(Child);
  fpChmod(AnsiString(Parent), S_IRWXU);
  Expect<Boolean>(Removed).ToBe(fpGetEUid = 0);
  Expect<Boolean>(RemoveTempTree(Root)).ToBe(True);
  Expect<Boolean>(SomethingAt(Root)).ToBe(False);
end;
{$ELSE}
begin
end;
{$ENDIF}

procedure TTestingPascalLibraryTests.TestRemoveTempTreeRemovesNamesTheCodePageCannotSpell;
{$IFDEF UNIX}
const
  // the file é.txt, by its UTF-8 bytes
  E_ACUTE_TXT: array[0..5] of Byte = ($C3, $A9, Ord('.'), Ord('t'), Ord('x'),
    Ord('t'));
var
  Root, Nested: string;
  Saved: TProcessCodePages;
  Created, CreatedAgain, Removed: Boolean;
begin
  Root := CreateUniqueTempDir('goccia-remove-tree-');
  // a directory dé with the file €.txt in it
  Nested := Root + PathDelim + 'd' + Char($00E9);
  Saved := UseProcessCodePage(CP_UTF8);
  try
    ForceDirectories(Nested);
    WriteTestFile(Nested + PathDelim + Char($20AC) + '.txt', 'nested');
    Created := CreateFileNamedByBytes(Root, E_ACUTE_TXT, 'top');
    // the name is taken now, and the helper never opens what is there
    CreatedAgain := CreateFileNamedByBytes(Root, E_ACUTE_TXT, 'again');
    // an ASCII code page lists each of these names with ? for every byte
    // above 7F, and no file has that name
    UseProcessCodePage(CP_ASCII);
    Removed := RemoveTempTree(Root);
  finally
    RestoreProcessCodePages(Saved);
  end;
  Expect<Boolean>(Created).ToBe(True);
  Expect<Boolean>(CreatedAgain).ToBe(False);
  Expect<Boolean>(Removed).ToBe(True);
  Expect<Boolean>(SomethingAt(Root)).ToBe(False);
end;
{$ELSE}
begin
end;
{$ENDIF}

procedure TTestingPascalLibraryTests.TestRemoveTempTreeRemovesANameThatIsNotUTF8;
{$IF DEFINED(UNIX) AND NOT DEFINED(DARWIN)}
const
  // é as ISO-8859-1 writes it, the one byte E9, then .txt
  NAME_NOT_UTF8: array[0..4] of Byte = ($E9, Ord('.'), Ord('t'), Ord('x'),
    Ord('t'));
var
  Root: string;
begin
  Root := CreateUniqueTempDir('goccia-remove-tree-');
  Expect<Boolean>(CreateFileNamedByBytes(Root, NAME_NOT_UTF8, 'x')).ToBe(True);
  Expect<Boolean>(RemoveTempTree(Root)).ToBe(True);
  Expect<Boolean>(SomethingAt(Root)).ToBe(False);
end;
{$ELSE}
begin
end;
{$IFEND}

procedure TTestingPascalLibraryTests.TestRemoveTempTreeRefusesARelativePath;
begin
  // nothing has this name in the working directory, so a refusal is all that
  // tells this from "nothing was there"; a relative path that named something
  // would be the working directory's own content
  Expect<Boolean>(RemoveTempTree('goccia-remove-tree-no-such-name')).ToBe(False);
  Expect<Boolean>(RemoveTempTree('goccia-remove-tree-no-such-name' + PathDelim)).ToBe(False);
end;

procedure TTestingPascalLibraryTests.TestRemoveTempTreeRefusesADotName;
var
  Root, Sub: string;
begin
  // every path here stays inside Root, so a refusal that failed could empty
  // only this test's own directory
  Root := CreateUniqueTempDir('goccia-remove-tree-');
  Sub := Root + PathDelim + 'sub';
  CreateDir(Sub);
  WriteTestFile(Root + PathDelim + 'beside.txt', 'beside');
  WriteTestFile(Sub + PathDelim + 'inside.txt', 'inside');
  // the parent of sub, which is Root
  Expect<Boolean>(RemoveTempTree(Sub + PathDelim + '..')).ToBe(False);
  Expect<Boolean>(RemoveTempTree(Sub + PathDelim + '..' + PathDelim)).ToBe(False);
  Expect<Boolean>(RemoveTempTree(Sub + PathDelim + '.')).ToBe(False);
  Expect<Boolean>(RemoveTempTree(Root + PathDelim + '.' + PathDelim + 'sub')).ToBe(False);
  {$IFDEF UNIX}
  // through a link's own '.', which names the directory the link points at
  MakeLink(Sub, Root + PathDelim + 'to-sub');
  Expect<Boolean>(RemoveTempTree(Root + PathDelim + 'to-sub' + PathDelim + '.')).ToBe(False);
  {$ENDIF}
  Expect<Boolean>(FileExists(Root + PathDelim + 'beside.txt')).ToBe(True);
  Expect<Boolean>(FileExists(Sub + PathDelim + 'inside.txt')).ToBe(True);
  Expect<Boolean>(RemoveTempTree(Root)).ToBe(True);
  Expect<Boolean>(DirectoryExists(Root)).ToBe(False);
end;

procedure TTestingPascalLibraryTests.TestRunnerTempFolderIsTheOneRead;
begin
  // a program that took its temp folder from anywhere else would leave its
  // files where the runner does not look, and the runner's check would pass
  Expect<string>(ExcludeTrailingPathDelimiter(GetTempDir(False))).ToBe(
    ExcludeTrailingPathDelimiter(GetEnvironmentVariable(RUNNER_TEMP_VARIABLE)));
end;

procedure TTestingPascalLibraryTests.TestRemoveTempTreeLeavesAJunctionTargetWhole;
{$IFDEF MSWINDOWS}
var
  Root, Outside: string;
begin
  Outside := CreateOutsideDir;
  try
    Root := CreateUniqueTempDir('goccia-remove-tree-');
    Expect<Integer>(ExecuteProcess(GetEnvironmentVariable('ComSpec'),
      '/c mklink /J "' + Root + PathDelim + 'junction" "' + Outside +
      '" >NUL')).ToBe(0);
    Expect<Boolean>(RemoveTempTree(Root)).ToBe(True);
    Expect<Boolean>(DirectoryExists(Root)).ToBe(False);
    Expect<Boolean>(FileExists(Outside + PathDelim + 'kept.txt')).ToBe(True);
  finally
    RemoveOutsideDir(Outside);
  end;
end;
{$ELSE}
begin
end;
{$ENDIF}

procedure TTestingPascalLibraryTests.TestRemoveTempTreeRemovesReadOnlyEntries;
{$IFDEF MSWINDOWS}
var
  Root, Directory: string;
begin
  Root := CreateUniqueTempDir('goccia-remove-tree-');
  Directory := Root + PathDelim + 'objects';
  CreateDir(Directory);
  WriteTestFile(Directory + PathDelim + 'only', 'only');
  WriteTestFile(Directory + PathDelim + 'archived', 'archived');
  // as git leaves an object file, with and without another attribute beside
  // read-only, in a directory that is read-only too
  Expect<Integer>(FileSetAttr(Directory + PathDelim + 'only',
    faReadOnly)).ToBe(0);
  Expect<Integer>(FileSetAttr(Directory + PathDelim + 'archived',
    faReadOnly or faArchive)).ToBe(0);
  Expect<Integer>(FileSetAttr(Directory, faReadOnly)).ToBe(0);
  // DeleteFile alone leaves such a file
  Expect<Boolean>(DeleteFile(Directory + PathDelim + 'only')).ToBe(False);
  Expect<Boolean>(RemoveTempTree(Root)).ToBe(True);
  Expect<Boolean>(DirectoryExists(Root)).ToBe(False);
end;
{$ELSE}
begin
end;
{$ENDIF}

type
  TFailedAssertionLifecycleSuite = class(TTestSuite)
  private
    FLog: string;
    FBeforeEachCount: Integer;
    FAfterEachCount: Integer;
    procedure Passes;
    procedure FailsAssertion;
    procedure FailsExplicitly;
    procedure PassesAgain;
  protected
    procedure BeforeEach; override;
    procedure AfterEach; override;
  public
    procedure SetupTests; override;
    property Log: string read FLog;
    property BeforeEachCount: Integer read FBeforeEachCount;
    property AfterEachCount: Integer read FAfterEachCount;
  end;

  TRaisedExceptionLifecycleSuite = class(TTestSuite)
  private
    FLog: string;
    FAfterEachCount: Integer;
    procedure RaisesPlainException;
    procedure RaisesDetailedError;
    procedure PassesAfter;
  protected
    procedure BeforeEach; override;
    procedure AfterEach; override;
  public
    procedure SetupTests; override;
    property Log: string read FLog;
    property AfterEachCount: Integer read FAfterEachCount;
  end;

  TBothFailLifecycleSuite = class(TTestSuite)
  private
    FAfterEachCount: Integer;
    FAfterEachMode: Integer;
    procedure FailsAssertion;
    procedure RaisesDetailedError;
    procedure FailsAssertionWithNonExceptionAfterEach;
    procedure PassesAfter;
  protected
    procedure BeforeEach; override;
    procedure AfterEach; override;
  public
    procedure SetupTests; override;
    property AfterEachCount: Integer read FAfterEachCount;
  end;

  TAfterEachFailureSuite = class(TTestSuite)
  private
    FStep: Integer;
    procedure PassesWithAssertionAfterEachFailure;
    procedure PassesWithPlainAfterEachFailure;
    procedure PassesWithDetailedAfterEachFailure;
    procedure PassesWithNonExceptionAfterEachFailure;
    procedure PassesCleanly;
  protected
    procedure BeforeEach; override;
    procedure AfterEach; override;
  public
    procedure SetupTests; override;
  end;

  TBeforeEachFailureSuite = class(TTestSuite)
  private
    FStep: Integer;
    FLog: string;
    procedure FirstTest;
    procedure SecondTest;
    procedure ThirdTest;
  protected
    procedure BeforeEach; override;
    procedure AfterEach; override;
  public
    procedure SetupTests; override;
    property Log: string read FLog;
  end;

  TSkippedAndAssertionlessSuite = class(TTestSuite)
  private
    FLog: string;
    procedure SkippedTest;
    procedure AssertionlessTest;
    procedure PassingTest;
  protected
    procedure BeforeEach; override;
    procedure AfterEach; override;
  public
    procedure SetupTests; override;
    property Log: string read FLog;
  end;

  TTempDirCleanupSuite = class(TTestSuite)
  private
    FTempDir: string;
    FLastTempDir: string;
    procedure FailingTest;
  protected
    procedure BeforeEach; override;
    procedure AfterEach; override;
  public
    procedure SetupTests; override;
    property LastTempDir: string read FLastTempDir;
  end;

  TNonExceptionRaisedObject = class(TObject)
  end;

  TNonExceptionRaiseSuite = class(TTestSuite)
  private
    FLog: string;
    FAfterEachCount: Integer;
    FRaiseInAfterEach: Boolean;
    procedure RaisesObject;
  protected
    procedure BeforeEach; override;
    procedure AfterEach; override;
  public
    procedure SetupTests; override;
    property Log: string read FLog;
    property AfterEachCount: Integer read FAfterEachCount;
    property RaiseInAfterEach: Boolean read FRaiseInAfterEach write FRaiseInAfterEach;
  end;

  TAfterAllScenario = (
    asPassAndReturn,
    asFailTestAndReturn,
    asPassAndRaiseException,
    asPassAndFailAssertion,
    asPassAndRaiseDetailedError,
    asPassAndRaiseNonException,
    asFailTestAndRaiseException,
    asEmptySuiteAndRaiseException,
    asTestRaisesNonExceptionAndReturn,
    asBeforeEachRaisesNonExceptionAndReturn,
    asTestRaisesNonExceptionAndRaiseException,
    asBeforeAllRaisesException,
    asBeforeAllRaisesNonException
  );

  TAfterAllLifecycleSuite = class(TTestSuite)
  private
    FScenario: TAfterAllScenario;
    FLog: string;
    FBeforeAllCount: Integer;
    FAfterAllCount: Integer;
    procedure ScenarioTest;
  protected
    procedure BeforeAll; override;
    procedure AfterAll; override;
    procedure BeforeEach; override;
  public
    constructor CreateWithScenario(const AName: string;
      const AScenario: TAfterAllScenario);
    procedure SetupTests; override;
    property Log: string read FLog;
    property BeforeAllCount: Integer read FBeforeAllCount;
    property AfterAllCount: Integer read FAfterAllCount;
  end;

  TFollowingLifecycleSuite = class(TTestSuite)
  private
    FBeforeAllCount: Integer;
    FTestCount: Integer;
    FAfterAllCount: Integer;
    procedure Passes;
  protected
    procedure BeforeAll; override;
    procedure AfterAll; override;
  public
    procedure SetupTests; override;
    property BeforeAllCount: Integer read FBeforeAllCount;
    property TestCount: Integer read FTestCount;
    property AfterAllCount: Integer read FAfterAllCount;
  end;

  TSimplePassingSuite = class(TTestSuite)
  private
    procedure Passes;
  public
    procedure SetupTests; override;
  end;

procedure AppendLog(var ALog: string; const AEntry: string);
begin
  if ALog <> '' then
    ALog := ALog + ';';
  ALog := ALog + AEntry;
end;

procedure TFailedAssertionLifecycleSuite.SetupTests;
begin
  Test('passes', Passes);
  Test('fails assertion', FailsAssertion);
  Test('fails explicitly', FailsExplicitly);
  Test('passes again', PassesAgain);
end;

procedure TFailedAssertionLifecycleSuite.BeforeEach;
begin
  Inc(FBeforeEachCount);
  AppendLog(FLog, 'before');
end;

procedure TFailedAssertionLifecycleSuite.AfterEach;
begin
  Inc(FAfterEachCount);
  AppendLog(FLog, 'after');
end;

procedure TFailedAssertionLifecycleSuite.Passes;
begin
  AppendLog(FLog, 'passes');
  Expect<Integer>(1).ToBe(1);
end;

procedure TFailedAssertionLifecycleSuite.FailsAssertion;
begin
  AppendLog(FLog, 'fails-assertion');
  Expect<Integer>(1).ToBe(2);
end;

procedure TFailedAssertionLifecycleSuite.FailsExplicitly;
begin
  AppendLog(FLog, 'fails-explicitly');
  Fail('explicit failure');
end;

procedure TFailedAssertionLifecycleSuite.PassesAgain;
begin
  AppendLog(FLog, 'passes-again');
  Expect<Integer>(1).ToBe(1);
end;

procedure TRaisedExceptionLifecycleSuite.SetupTests;
begin
  Test('raises plain exception', RaisesPlainException);
  Test('raises detailed error', RaisesDetailedError);
  Test('passes after', PassesAfter);
end;

procedure TRaisedExceptionLifecycleSuite.BeforeEach;
begin
  AppendLog(FLog, 'before');
end;

procedure TRaisedExceptionLifecycleSuite.AfterEach;
begin
  Inc(FAfterEachCount);
  AppendLog(FLog, 'after');
end;

procedure TRaisedExceptionLifecycleSuite.RaisesPlainException;
begin
  AppendLog(FLog, 'plain');
  raise Exception.Create('unexpected failure');
end;

procedure TRaisedExceptionLifecycleSuite.RaisesDetailedError;
begin
  AppendLog(FLog, 'detailed');
  raise EDetailedError.CreateDetailed('bad host input', 'missing file');
end;

procedure TRaisedExceptionLifecycleSuite.PassesAfter;
begin
  AppendLog(FLog, 'after-pass');
  Expect<Boolean>(True).ToBe(True);
end;

procedure TBothFailLifecycleSuite.SetupTests;
begin
  Test('fails assertion', FailsAssertion);
  Test('raises detailed', RaisesDetailedError);
  Test('fails assertion with non-Exception AfterEach',
    FailsAssertionWithNonExceptionAfterEach);
  Test('passes after', PassesAfter);
end;

procedure TBothFailLifecycleSuite.BeforeEach;
begin
  FAfterEachMode := 0;
end;

procedure TBothFailLifecycleSuite.AfterEach;
begin
  Inc(FAfterEachCount);
  case FAfterEachMode of
    1: raise Exception.Create('cleanup failed');
    2: raise EDetailedError.CreateDetailed('cleanup detailed', 'cleanup context');
    3: raise TNonExceptionRaisedObject.Create;
  end;
end;

procedure TBothFailLifecycleSuite.FailsAssertion;
begin
  FAfterEachMode := 1;
  Expect<Integer>(1).ToBe(2);
end;

procedure TBothFailLifecycleSuite.RaisesDetailedError;
begin
  FAfterEachMode := 2;
  raise EDetailedError.CreateDetailed('test detailed', 'test context');
end;

procedure TBothFailLifecycleSuite.FailsAssertionWithNonExceptionAfterEach;
begin
  FAfterEachMode := 3;
  Expect<Integer>(3).ToBe(4);
end;

procedure TBothFailLifecycleSuite.PassesAfter;
begin
  Expect<Boolean>(True).ToBe(True);
end;

procedure TAfterEachFailureSuite.SetupTests;
begin
  Test('assertion afterEach failure', PassesWithAssertionAfterEachFailure);
  Test('plain afterEach failure', PassesWithPlainAfterEachFailure);
  Test('detailed afterEach failure', PassesWithDetailedAfterEachFailure);
  Test('non-Exception afterEach failure', PassesWithNonExceptionAfterEachFailure);
  Test('clean pass', PassesCleanly);
end;

procedure TAfterEachFailureSuite.BeforeEach;
begin
  Inc(FStep);
end;

procedure TAfterEachFailureSuite.AfterEach;
begin
  if FStep = 1 then
    Expect<Integer>(1).ToBe(2)
  else if FStep = 2 then
    raise Exception.Create('cleanup broke')
  else if FStep = 3 then
    raise EDetailedError.CreateDetailed('cleanup detailed', 'leftover handle')
  else if FStep = 4 then
    raise TNonExceptionRaisedObject.Create;
end;

procedure TAfterEachFailureSuite.PassesWithAssertionAfterEachFailure;
begin
  Expect<Integer>(1).ToBe(1);
end;

procedure TAfterEachFailureSuite.PassesWithPlainAfterEachFailure;
begin
  Expect<Integer>(1).ToBe(1);
end;

procedure TAfterEachFailureSuite.PassesWithDetailedAfterEachFailure;
begin
  Expect<Integer>(1).ToBe(1);
end;

procedure TAfterEachFailureSuite.PassesWithNonExceptionAfterEachFailure;
begin
  Expect<Integer>(1).ToBe(1);
end;

procedure TAfterEachFailureSuite.PassesCleanly;
begin
  Expect<Integer>(1).ToBe(1);
end;

procedure TBeforeEachFailureSuite.SetupTests;
begin
  Test('first', FirstTest);
  Test('second', SecondTest);
  Test('third', ThirdTest);
end;

procedure TBeforeEachFailureSuite.BeforeEach;
begin
  Inc(FStep);
  AppendLog(FLog, 'before-' + IntToStr(FStep));
  if FStep = 1 then
    raise Exception.Create('setup failed')
  else if FStep = 2 then
    raise EDetailedError.CreateDetailed('setup detailed', 'setup context');
end;

procedure TBeforeEachFailureSuite.AfterEach;
begin
  AppendLog(FLog, 'after-' + IntToStr(FStep));
end;

procedure TBeforeEachFailureSuite.FirstTest;
begin
  AppendLog(FLog, 'test-1');
  Expect<Boolean>(True).ToBe(True);
end;

procedure TBeforeEachFailureSuite.SecondTest;
begin
  AppendLog(FLog, 'test-2');
  Expect<Boolean>(True).ToBe(True);
end;

procedure TBeforeEachFailureSuite.ThirdTest;
begin
  AppendLog(FLog, 'test-3');
  Expect<Boolean>(True).ToBe(True);
end;

procedure TSkippedAndAssertionlessSuite.SetupTests;
begin
  Skip('skipped', SkippedTest, 'not applicable');
  Test('assertionless', AssertionlessTest);
  Test('passing', PassingTest);
end;

procedure TSkippedAndAssertionlessSuite.BeforeEach;
begin
  AppendLog(FLog, 'before');
end;

procedure TSkippedAndAssertionlessSuite.AfterEach;
begin
  AppendLog(FLog, 'after');
end;

procedure TSkippedAndAssertionlessSuite.SkippedTest;
begin
  AppendLog(FLog, 'skipped');
  Expect<Boolean>(True).ToBe(True);
end;

procedure TSkippedAndAssertionlessSuite.AssertionlessTest;
begin
  AppendLog(FLog, 'assertionless');
end;

procedure TSkippedAndAssertionlessSuite.PassingTest;
begin
  AppendLog(FLog, 'passing');
  Expect<Boolean>(True).ToBe(True);
end;

procedure TTempDirCleanupSuite.SetupTests;
begin
  Test('failing test', FailingTest);
end;

procedure TTempDirCleanupSuite.BeforeEach;
begin
  FTempDir := CreateUniqueTempDir('goccia-aftereach-cleanup-');
  FLastTempDir := FTempDir;
end;

procedure TTempDirCleanupSuite.AfterEach;
begin
  RemoveTempTree(FTempDir);
end;

procedure TTempDirCleanupSuite.FailingTest;
begin
  WriteTestFile(FTempDir + PathDelim + 'leftover.txt', 'data');
  Expect<Integer>(1).ToBe(2);
end;

procedure TNonExceptionRaiseSuite.SetupTests;
begin
  Test('raises non-Exception object', RaisesObject);
end;

procedure TNonExceptionRaiseSuite.BeforeEach;
begin
  AppendLog(FLog, 'before');
end;

procedure TNonExceptionRaiseSuite.AfterEach;
begin
  Inc(FAfterEachCount);
  AppendLog(FLog, 'after');
  if FRaiseInAfterEach then
    raise Exception.Create('cleanup failed after non-Exception raise');
end;

procedure TNonExceptionRaiseSuite.RaisesObject;
begin
  AppendLog(FLog, 'raise');
  raise TNonExceptionRaisedObject.Create;
end;

constructor TAfterAllLifecycleSuite.CreateWithScenario(const AName: string;
  const AScenario: TAfterAllScenario);
begin
  FScenario := AScenario;
  inherited Create(AName);
end;

procedure TAfterAllLifecycleSuite.SetupTests;
begin
  if FScenario <> asEmptySuiteAndRaiseException then
    Test('scenario test', ScenarioTest);
end;

procedure TAfterAllLifecycleSuite.BeforeAll;
begin
  Inc(FBeforeAllCount);
  AppendLog(FLog, 'before-all');
  case FScenario of
    asBeforeAllRaisesException:
      raise Exception.Create('beforeAll boom');
    asBeforeAllRaisesNonException:
      raise TNonExceptionRaisedObject.Create;
  end;
end;

procedure TAfterAllLifecycleSuite.BeforeEach;
begin
  if FScenario = asBeforeEachRaisesNonExceptionAndReturn then
  begin
    AppendLog(FLog, 'before-each');
    raise TNonExceptionRaisedObject.Create;
  end;
end;

procedure TAfterAllLifecycleSuite.ScenarioTest;
begin
  AppendLog(FLog, 'test');
  case FScenario of
    asFailTestAndReturn,
    asFailTestAndRaiseException:
      Expect<Integer>(1).ToBe(2);
    asTestRaisesNonExceptionAndReturn,
    asTestRaisesNonExceptionAndRaiseException:
      raise TNonExceptionRaisedObject.Create;
  else
    Expect<Integer>(1).ToBe(1);
  end;
end;

procedure TAfterAllLifecycleSuite.AfterAll;
begin
  Inc(FAfterAllCount);
  AppendLog(FLog, 'after-all');
  case FScenario of
    asPassAndRaiseException,
    asFailTestAndRaiseException,
    asEmptySuiteAndRaiseException,
    asTestRaisesNonExceptionAndRaiseException:
      raise Exception.CreateFmt('afterAll boom #%d', [FAfterAllCount]);
    asPassAndFailAssertion:
      Expect<Integer>(1).ToBe(2);
    asPassAndRaiseDetailedError:
      raise EDetailedError.CreateDetailed('afterAll detailed', 'teardown context');
    asPassAndRaiseNonException:
      raise TNonExceptionRaisedObject.Create;
  end;
end;

procedure TFollowingLifecycleSuite.SetupTests;
begin
  Test('following passes', Passes);
end;

procedure TFollowingLifecycleSuite.BeforeAll;
begin
  Inc(FBeforeAllCount);
end;

procedure TFollowingLifecycleSuite.Passes;
begin
  Inc(FTestCount);
  Expect<Integer>(1).ToBe(1);
end;

procedure TFollowingLifecycleSuite.AfterAll;
begin
  Inc(FAfterAllCount);
end;

procedure TSimplePassingSuite.SetupTests;
begin
  Test('passes', Passes);
end;

procedure TSimplePassingSuite.Passes;
begin
  Expect<Integer>(1).ToBe(1);
end;

procedure TTestingPascalLibraryTests.TestAfterEachRunsAfterFailedAssertion;
var
  Runner: TTestRunner;
  Suite: TFailedAssertionLifecycleSuite;
begin
  Runner := TTestRunner.Create;
  try
    Runner.Silent := True;
    Suite := TFailedAssertionLifecycleSuite.Create('failed-assertion');
    Runner.AddSuite(Suite);
    Runner.Run;

    Expect<Integer>(Suite.BeforeEachCount).ToBe(4);
    Expect<Integer>(Suite.AfterEachCount).ToBe(4);
    Expect<string>(Suite.Log).ToBe(
      'before;passes;after;' +
      'before;fails-assertion;after;' +
      'before;fails-explicitly;after;' +
      'before;passes-again;after');
    Expect<Integer>(Runner.Results.Count).ToBe(4);
    Expect<Boolean>(Runner.Results[0].Status = tsPass).ToBe(True);
    Expect<Boolean>(Runner.Results[1].Status = tsFail).ToBe(True);
    Expect<string>(Runner.Results[1].ErrorMessage).ToBe('Expected 1 to be 2');
    Expect<Boolean>(Runner.Results[2].Status = tsFail).ToBe(True);
    Expect<string>(Runner.Results[2].ErrorMessage).ToBe('explicit failure');
    Expect<Boolean>(Runner.Results[3].Status = tsPass).ToBe(True);
  finally
    Runner.Free;
  end;
end;

procedure TTestingPascalLibraryTests.TestAfterEachRunsAfterRaisedException;
var
  Runner: TTestRunner;
  Suite: TRaisedExceptionLifecycleSuite;
begin
  Runner := TTestRunner.Create;
  try
    Runner.Silent := True;
    Suite := TRaisedExceptionLifecycleSuite.Create('raised-exception');
    Runner.AddSuite(Suite);
    Runner.Run;

    Expect<Integer>(Suite.AfterEachCount).ToBe(3);
    Expect<string>(Suite.Log).ToBe(
      'before;plain;after;before;detailed;after;before;after-pass;after');
    Expect<Integer>(Runner.Results.Count).ToBe(3);
    Expect<Boolean>(Runner.Results[0].Status = tsFail).ToBe(True);
    Expect<string>(Runner.Results[0].ErrorMessage).ToBe('unexpected failure');
    Expect<string>(Runner.Results[0].ErrorDetail).ToBe('');
    Expect<Boolean>(Runner.Results[1].Status = tsFail).ToBe(True);
    Expect<string>(Runner.Results[1].ErrorMessage).ToBe('bad host input');
    Expect<string>(Runner.Results[1].ErrorDetail).ToBe('missing file');
    Expect<Boolean>(Runner.Results[2].Status = tsPass).ToBe(True);
  finally
    Runner.Free;
  end;
end;

procedure TTestingPascalLibraryTests.TestOwnFailureIsReportedWhenAfterEachAlsoRaises;
var
  Runner: TTestRunner;
  Suite: TBothFailLifecycleSuite;
begin
  Runner := TTestRunner.Create;
  try
    Runner.Silent := True;
    Suite := TBothFailLifecycleSuite.Create('both-fail');
    Runner.AddSuite(Suite);
    Runner.Run;

    Expect<Integer>(Suite.AfterEachCount).ToBe(4);
    Expect<Integer>(Runner.Results.Count).ToBe(4);
    Expect<Boolean>(Runner.Results[0].Status = tsFail).ToBe(True);
    Expect<string>(Runner.Results[0].ErrorMessage).ToBe('Expected 1 to be 2');
    Expect<string>(Runner.Results[0].ErrorDetail).ToBe('');
    Expect<Boolean>(Runner.Results[1].Status = tsFail).ToBe(True);
    Expect<string>(Runner.Results[1].ErrorMessage).ToBe('test detailed');
    Expect<string>(Runner.Results[1].ErrorDetail).ToBe('test context');
    Expect<Boolean>(Runner.Results[2].Status = tsFail).ToBe(True);
    Expect<string>(Runner.Results[2].ErrorMessage).ToBe('Expected 3 to be 4');
    Expect<string>(Runner.Results[2].ErrorDetail).ToBe('');
    Expect<Boolean>(Runner.Results[3].Status = tsPass).ToBe(True);
  finally
    Runner.Free;
  end;
end;

procedure TTestingPascalLibraryTests.TestAfterEachFailureAfterPassingTestFailsThatTest;
var
  Runner: TTestRunner;
  Suite: TAfterEachFailureSuite;
begin
  Runner := TTestRunner.Create;
  try
    Runner.Silent := True;
    Suite := TAfterEachFailureSuite.Create('aftereach-failure');
    Runner.AddSuite(Suite);
    Runner.Run;

    Expect<Integer>(Runner.Results.Count).ToBe(5);
    Expect<Boolean>(Runner.Results[0].Status = tsFail).ToBe(True);
    Expect<string>(Runner.Results[0].ErrorMessage).ToBe('Expected 1 to be 2');
    Expect<string>(Runner.Results[0].ErrorDetail).ToBe('');
    Expect<Boolean>(Runner.Results[1].Status = tsFail).ToBe(True);
    Expect<string>(Runner.Results[1].ErrorMessage).ToBe('cleanup broke');
    Expect<string>(Runner.Results[1].ErrorDetail).ToBe('');
    Expect<Boolean>(Runner.Results[2].Status = tsFail).ToBe(True);
    Expect<string>(Runner.Results[2].ErrorMessage).ToBe('cleanup detailed');
    Expect<string>(Runner.Results[2].ErrorDetail).ToBe('leftover handle');
    Expect<Boolean>(Runner.Results[3].Status = tsFail).ToBe(True);
    Expect<string>(Runner.Results[3].ErrorMessage).ToBe('TNonExceptionRaisedObject');
    Expect<string>(Runner.Results[3].ErrorDetail).ToBe('');
    Expect<Boolean>(Runner.Results[4].Status = tsPass).ToBe(True);
  finally
    Runner.Free;
  end;
end;

procedure TTestingPascalLibraryTests.TestFailingBeforeEachSkipsTestAndAfterEach;
var
  Runner: TTestRunner;
  Suite: TBeforeEachFailureSuite;
begin
  Runner := TTestRunner.Create;
  try
    Runner.Silent := True;
    Suite := TBeforeEachFailureSuite.Create('beforeeach-failure');
    Runner.AddSuite(Suite);
    Runner.Run;

    Expect<string>(Suite.Log).ToBe('before-1;before-2;before-3;test-3;after-3');
    Expect<Integer>(Runner.Results.Count).ToBe(3);
    Expect<Boolean>(Runner.Results[0].Status = tsFail).ToBe(True);
    Expect<string>(Runner.Results[0].ErrorMessage).ToBe('setup failed');
    Expect<string>(Runner.Results[0].ErrorDetail).ToBe('');
    Expect<Boolean>(Runner.Results[1].Status = tsFail).ToBe(True);
    Expect<string>(Runner.Results[1].ErrorMessage).ToBe('setup detailed');
    Expect<string>(Runner.Results[1].ErrorDetail).ToBe('setup context');
    Expect<Boolean>(Runner.Results[2].Status = tsPass).ToBe(True);
  finally
    Runner.Free;
  end;
end;

procedure TTestingPascalLibraryTests.TestSkippedAndAssertionlessTestsKeepLifecycleContract;
var
  Runner: TTestRunner;
  Suite: TSkippedAndAssertionlessSuite;
begin
  Runner := TTestRunner.Create;
  try
    Runner.Silent := True;
    Suite := TSkippedAndAssertionlessSuite.Create('skipped-and-assertionless');
    Runner.AddSuite(Suite);
    Runner.Run;

    Expect<string>(Suite.Log).ToBe(
      'before;assertionless;after;before;passing;after');
    Expect<Integer>(Runner.Results.Count).ToBe(3);
    Expect<Boolean>(Runner.Results[0].Status = tsSkip).ToBe(True);
    Expect<string>(Runner.Results[0].ErrorMessage).ToBe('not applicable');
    Expect<Boolean>(Runner.Results[1].Status = tsFail).ToBe(True);
    Expect<string>(Runner.Results[1].ErrorMessage).ToBe('Test has no assertions');
    Expect<Boolean>(Runner.Results[2].Status = tsPass).ToBe(True);
  finally
    Runner.Free;
  end;
end;

procedure TTestingPascalLibraryTests.TestAfterEachRemovesTempDirAfterFailingTest;
var
  Runner: TTestRunner;
  Suite: TTempDirCleanupSuite;
  CreatedDir: string;
begin
  CreatedDir := '';
  try
    Runner := TTestRunner.Create;
    try
      Runner.Silent := True;
      Suite := TTempDirCleanupSuite.Create('temp-dir-cleanup');
      Runner.AddSuite(Suite);
      Runner.Run;
      CreatedDir := Suite.LastTempDir;
      Expect<Integer>(Runner.Results.Count).ToBe(1);
      Expect<Boolean>(Runner.Results[0].Status = tsFail).ToBe(True);
      Expect<string>(Runner.Results[0].ErrorMessage).ToBe('Expected 1 to be 2');
    finally
      Runner.Free;
    end;

    Expect<Boolean>(CreatedDir <> '').ToBe(True);
    Expect<Boolean>(DirectoryExists(CreatedDir)).ToBe(False);
  finally
    if CreatedDir <> '' then
      RemoveTempTree(CreatedDir);
  end;
end;

procedure TTestingPascalLibraryTests.TestAfterEachRunsAfterNonExceptionObjectRaise;
var
  Runner: TTestRunner;
  Suite: TNonExceptionRaiseSuite;
  CaughtObject: Boolean;
begin
  CaughtObject := False;
  Runner := TTestRunner.Create;
  try
    Runner.Silent := True;
    Suite := TNonExceptionRaiseSuite.Create('non-exception-raise');
    Runner.AddSuite(Suite);
    try
      Runner.Run;
    except
      on TNonExceptionRaisedObject do
        CaughtObject := True;
    end;

    Expect<Boolean>(CaughtObject).ToBe(True);
    Expect<Integer>(Runner.Results.Count).ToBe(0);
    Expect<Integer>(Suite.AfterEachCount).ToBe(1);
    Expect<string>(Suite.Log).ToBe('before;raise;after');
  finally
    Runner.Free;
  end;

  CaughtObject := False;
  Runner := TTestRunner.Create;
  try
    Runner.Silent := True;
    Suite := TNonExceptionRaiseSuite.Create('non-exception-raise-with-aftereach-error');
    Suite.RaiseInAfterEach := True;
    Runner.AddSuite(Suite);
    try
      Runner.Run;
    except
      on TNonExceptionRaisedObject do
        CaughtObject := True;
    end;

    Expect<Boolean>(CaughtObject).ToBe(True);
    Expect<Integer>(Runner.Results.Count).ToBe(0);
    Expect<Integer>(Suite.AfterEachCount).ToBe(1);
    Expect<string>(Suite.Log).ToBe('before;raise;after');
  finally
    Runner.Free;
  end;
end;

procedure TTestingPascalLibraryTests.TestAfterAllRunsOnceWhenAfterAllRaises;
var
  Runner: TTestRunner;
  Suite: TAfterAllLifecycleSuite;
  FollowingSuite: TFollowingLifecycleSuite;
  CaughtMessage, CaughtDetail: string;
  CaughtAssertion, CaughtNonException: Boolean;
begin
  // Passing test with AfterAll raising a plain Exception
  CaughtMessage := '';
  Runner := TTestRunner.Create;
  try
    Runner.Silent := True;
    Suite := TAfterAllLifecycleSuite.CreateWithScenario('afterall-raises-exception',
      asPassAndRaiseException);
    FollowingSuite := TFollowingLifecycleSuite.Create('following');
    Runner.AddSuite(Suite);
    Runner.AddSuite(FollowingSuite);
    try
      Runner.Run;
    except
      on E: Exception do
        CaughtMessage := E.Message;
    end;

    Expect<Integer>(Suite.BeforeAllCount).ToBe(1);
    Expect<Integer>(Suite.AfterAllCount).ToBe(1);
    Expect<string>(Suite.Log).ToBe('before-all;test;after-all');
    Expect<string>(CaughtMessage).ToBe('afterAll boom #1');
    Expect<Integer>(Runner.Results.Count).ToBe(1);
    Expect<Boolean>(Runner.Results[0].Status = tsPass).ToBe(True);
    Expect<Integer>(FollowingSuite.BeforeAllCount).ToBe(0);
    Expect<Integer>(FollowingSuite.TestCount).ToBe(0);
    Expect<Integer>(FollowingSuite.AfterAllCount).ToBe(0);
  finally
    Runner.Free;
  end;

  // Passing test with AfterAll failing an assertion
  CaughtAssertion := False;
  CaughtMessage := '';
  Runner := TTestRunner.Create;
  try
    Runner.Silent := True;
    Suite := TAfterAllLifecycleSuite.CreateWithScenario('afterall-fails-assertion',
      asPassAndFailAssertion);
    FollowingSuite := TFollowingLifecycleSuite.Create('following');
    Runner.AddSuite(Suite);
    Runner.AddSuite(FollowingSuite);
    try
      Runner.Run;
    except
      on E: ETestAssertionError do
      begin
        CaughtAssertion := True;
        CaughtMessage := E.Message;
      end;
    end;

    Expect<Boolean>(CaughtAssertion).ToBe(True);
    Expect<string>(CaughtMessage).ToBe('Expected 1 to be 2');
    Expect<Integer>(Suite.AfterAllCount).ToBe(1);
    Expect<Integer>(FollowingSuite.TestCount).ToBe(0);
  finally
    Runner.Free;
  end;

  // Passing test with AfterAll raising EDetailedError
  CaughtMessage := '';
  CaughtDetail := '';
  Runner := TTestRunner.Create;
  try
    Runner.Silent := True;
    Suite := TAfterAllLifecycleSuite.CreateWithScenario('afterall-raises-detailed',
      asPassAndRaiseDetailedError);
    FollowingSuite := TFollowingLifecycleSuite.Create('following');
    Runner.AddSuite(Suite);
    Runner.AddSuite(FollowingSuite);
    try
      Runner.Run;
    except
      on E: EDetailedError do
      begin
        CaughtMessage := E.Message;
        CaughtDetail := E.Detail;
      end;
    end;

    Expect<string>(CaughtMessage).ToBe('afterAll detailed');
    Expect<string>(CaughtDetail).ToBe('teardown context');
    Expect<Integer>(Suite.AfterAllCount).ToBe(1);
    Expect<Integer>(FollowingSuite.TestCount).ToBe(0);
  finally
    Runner.Free;
  end;

  // Passing test with AfterAll raising a non-Exception TObject
  CaughtNonException := False;
  Runner := TTestRunner.Create;
  try
    Runner.Silent := True;
    Suite := TAfterAllLifecycleSuite.CreateWithScenario('afterall-raises-object',
      asPassAndRaiseNonException);
    FollowingSuite := TFollowingLifecycleSuite.Create('following');
    Runner.AddSuite(Suite);
    Runner.AddSuite(FollowingSuite);
    try
      Runner.Run;
    except
      on TNonExceptionRaisedObject do
        CaughtNonException := True;
    end;

    Expect<Boolean>(CaughtNonException).ToBe(True);
    Expect<Integer>(Suite.AfterAllCount).ToBe(1);
    Expect<Integer>(FollowingSuite.TestCount).ToBe(0);
  finally
    Runner.Free;
  end;

  // Failing test followed by raising AfterAll
  CaughtMessage := '';
  Runner := TTestRunner.Create;
  try
    Runner.Silent := True;
    Suite := TAfterAllLifecycleSuite.CreateWithScenario('fail-test-and-afterall-raises',
      asFailTestAndRaiseException);
    FollowingSuite := TFollowingLifecycleSuite.Create('following');
    Runner.AddSuite(Suite);
    Runner.AddSuite(FollowingSuite);
    try
      Runner.Run;
    except
      on E: Exception do
        CaughtMessage := E.Message;
    end;

    Expect<string>(CaughtMessage).ToBe('afterAll boom #1');
    Expect<Integer>(Suite.AfterAllCount).ToBe(1);
    Expect<Integer>(Runner.Results.Count).ToBe(1);
    Expect<Boolean>(Runner.Results[0].Status = tsFail).ToBe(True);
    Expect<Integer>(FollowingSuite.TestCount).ToBe(0);
  finally
    Runner.Free;
  end;

  // Empty suite with raising AfterAll
  CaughtMessage := '';
  Runner := TTestRunner.Create;
  try
    Runner.Silent := True;
    Suite := TAfterAllLifecycleSuite.CreateWithScenario('empty-suite-afterall-raises',
      asEmptySuiteAndRaiseException);
    FollowingSuite := TFollowingLifecycleSuite.Create('following');
    Runner.AddSuite(Suite);
    Runner.AddSuite(FollowingSuite);
    try
      Runner.Run;
    except
      on E: Exception do
        CaughtMessage := E.Message;
    end;

    Expect<string>(CaughtMessage).ToBe('afterAll boom #1');
    Expect<Integer>(Suite.AfterAllCount).ToBe(1);
    Expect<string>(Suite.Log).ToBe('before-all;after-all');
    Expect<Integer>(Runner.Results.Count).ToBe(0);
    Expect<Integer>(FollowingSuite.TestCount).ToBe(0);
  finally
    Runner.Free;
  end;
end;

procedure TTestingPascalLibraryTests.TestAfterAllRunsOnceWhenSuiteCompletesNormally;
var
  Runner: TTestRunner;
  Suite: TAfterAllLifecycleSuite;
  FollowingSuite: TFollowingLifecycleSuite;
begin
  // Passing suite followed by a second suite
  Runner := TTestRunner.Create;
  try
    Runner.Silent := True;
    Suite := TAfterAllLifecycleSuite.CreateWithScenario('pass-and-return',
      asPassAndReturn);
    FollowingSuite := TFollowingLifecycleSuite.Create('following');
    Runner.AddSuite(Suite);
    Runner.AddSuite(FollowingSuite);
    Runner.Run;

    Expect<Integer>(Suite.AfterAllCount).ToBe(1);
    Expect<string>(Suite.Log).ToBe('before-all;test;after-all');
    Expect<Integer>(FollowingSuite.BeforeAllCount).ToBe(1);
    Expect<Integer>(FollowingSuite.TestCount).ToBe(1);
    Expect<Integer>(FollowingSuite.AfterAllCount).ToBe(1);
    Expect<Integer>(Runner.Results.Count).ToBe(2);
    Expect<Boolean>(Runner.Results[0].Status = tsPass).ToBe(True);
    Expect<Boolean>(Runner.Results[1].Status = tsPass).ToBe(True);
  finally
    Runner.Free;
  end;

  // Failing test in first suite still runs AfterAll once and continues to second suite
  Runner := TTestRunner.Create;
  try
    Runner.Silent := True;
    Suite := TAfterAllLifecycleSuite.CreateWithScenario('fail-test-and-return',
      asFailTestAndReturn);
    FollowingSuite := TFollowingLifecycleSuite.Create('following');
    Runner.AddSuite(Suite);
    Runner.AddSuite(FollowingSuite);
    Runner.Run;

    Expect<Integer>(Suite.AfterAllCount).ToBe(1);
    Expect<string>(Suite.Log).ToBe('before-all;test;after-all');
    Expect<Integer>(FollowingSuite.BeforeAllCount).ToBe(1);
    Expect<Integer>(FollowingSuite.TestCount).ToBe(1);
    Expect<Integer>(FollowingSuite.AfterAllCount).ToBe(1);
    Expect<Integer>(Runner.Results.Count).ToBe(2);
    Expect<Boolean>(Runner.Results[0].Status = tsFail).ToBe(True);
    Expect<Boolean>(Runner.Results[1].Status = tsPass).ToBe(True);
  finally
    Runner.Free;
  end;
end;

procedure TTestingPascalLibraryTests.TestAfterAllRunsOnceWhenTestLoopRaises;
var
  Runner: TTestRunner;
  Suite: TAfterAllLifecycleSuite;
  FollowingSuite: TFollowingLifecycleSuite;
  CaughtNonException: Boolean;
  CaughtMessage: string;
begin
  // Test raises a non-Exception object and AfterAll returns normally
  CaughtNonException := False;
  Runner := TTestRunner.Create;
  try
    Runner.Silent := True;
    Suite := TAfterAllLifecycleSuite.CreateWithScenario('loop-raises-test',
      asTestRaisesNonExceptionAndReturn);
    FollowingSuite := TFollowingLifecycleSuite.Create('following');
    Runner.AddSuite(Suite);
    Runner.AddSuite(FollowingSuite);
    try
      Runner.Run;
    except
      on TNonExceptionRaisedObject do
        CaughtNonException := True;
    end;

    Expect<Boolean>(CaughtNonException).ToBe(True);
    Expect<Integer>(Suite.AfterAllCount).ToBe(1);
    Expect<string>(Suite.Log).ToBe('before-all;test;after-all');
    Expect<Integer>(Runner.Results.Count).ToBe(0);
    Expect<Integer>(FollowingSuite.TestCount).ToBe(0);
  finally
    Runner.Free;
  end;

  // BeforeEach raises a non-Exception object and AfterAll returns normally
  CaughtNonException := False;
  Runner := TTestRunner.Create;
  try
    Runner.Silent := True;
    Suite := TAfterAllLifecycleSuite.CreateWithScenario('loop-raises-beforeeach',
      asBeforeEachRaisesNonExceptionAndReturn);
    FollowingSuite := TFollowingLifecycleSuite.Create('following');
    Runner.AddSuite(Suite);
    Runner.AddSuite(FollowingSuite);
    try
      Runner.Run;
    except
      on TNonExceptionRaisedObject do
        CaughtNonException := True;
    end;

    Expect<Boolean>(CaughtNonException).ToBe(True);
    Expect<Integer>(Suite.AfterAllCount).ToBe(1);
    Expect<string>(Suite.Log).ToBe('before-all;before-each;after-all');
    Expect<Integer>(Runner.Results.Count).ToBe(0);
    Expect<Integer>(FollowingSuite.TestCount).ToBe(0);
  finally
    Runner.Free;
  end;

  // Test raises a non-Exception object and AfterAll raises an Exception
  CaughtMessage := '';
  Runner := TTestRunner.Create;
  try
    Runner.Silent := True;
    Suite := TAfterAllLifecycleSuite.CreateWithScenario('loop-and-afterall-raise',
      asTestRaisesNonExceptionAndRaiseException);
    FollowingSuite := TFollowingLifecycleSuite.Create('following');
    Runner.AddSuite(Suite);
    Runner.AddSuite(FollowingSuite);
    try
      Runner.Run;
    except
      on E: Exception do
        CaughtMessage := E.Message;
    end;

    Expect<string>(CaughtMessage).ToBe('afterAll boom #1');
    Expect<Integer>(Suite.AfterAllCount).ToBe(1);
    Expect<string>(Suite.Log).ToBe('before-all;test;after-all');
    Expect<Integer>(Runner.Results.Count).ToBe(0);
    Expect<Integer>(FollowingSuite.TestCount).ToBe(0);
  finally
    Runner.Free;
  end;
end;

procedure TTestingPascalLibraryTests.TestFailingBeforeAllSkipsTestsAndAfterAll;
var
  Runner: TTestRunner;
  Suite: TAfterAllLifecycleSuite;
  FollowingSuite: TFollowingLifecycleSuite;
  CaughtMessage: string;
  CaughtNonException: Boolean;
begin
  // BeforeAll raises an Exception
  CaughtMessage := '';
  Runner := TTestRunner.Create;
  try
    Runner.Silent := True;
    Suite := TAfterAllLifecycleSuite.CreateWithScenario('beforeall-raises-exception',
      asBeforeAllRaisesException);
    FollowingSuite := TFollowingLifecycleSuite.Create('following');
    Runner.AddSuite(Suite);
    Runner.AddSuite(FollowingSuite);
    try
      Runner.Run;
    except
      on E: Exception do
        CaughtMessage := E.Message;
    end;

    Expect<string>(CaughtMessage).ToBe('beforeAll boom');
    Expect<Integer>(Suite.BeforeAllCount).ToBe(1);
    Expect<Integer>(Suite.AfterAllCount).ToBe(0);
    Expect<string>(Suite.Log).ToBe('before-all');
    Expect<Integer>(Runner.Results.Count).ToBe(0);
    Expect<Integer>(FollowingSuite.BeforeAllCount).ToBe(0);
    Expect<Integer>(FollowingSuite.TestCount).ToBe(0);
    Expect<Integer>(FollowingSuite.AfterAllCount).ToBe(0);
  finally
    Runner.Free;
  end;

  // BeforeAll raises a non-Exception object
  CaughtNonException := False;
  Runner := TTestRunner.Create;
  try
    Runner.Silent := True;
    Suite := TAfterAllLifecycleSuite.CreateWithScenario('beforeall-raises-object',
      asBeforeAllRaisesNonException);
    FollowingSuite := TFollowingLifecycleSuite.Create('following');
    Runner.AddSuite(Suite);
    Runner.AddSuite(FollowingSuite);
    try
      Runner.Run;
    except
      on TNonExceptionRaisedObject do
        CaughtNonException := True;
    end;

    Expect<Boolean>(CaughtNonException).ToBe(True);
    Expect<Integer>(Suite.BeforeAllCount).ToBe(1);
    Expect<Integer>(Suite.AfterAllCount).ToBe(0);
    Expect<string>(Suite.Log).ToBe('before-all');
    Expect<Integer>(Runner.Results.Count).ToBe(0);
    Expect<Integer>(FollowingSuite.TestCount).ToBe(0);
  finally
    Runner.Free;
  end;
end;

procedure TTestingPascalLibraryTests.TestSilentDefaultsToFalseAndSuppressesOutput;
var
  Runner: TTestRunner;
  SilentCapturePath, VerboseCapturePath: string;
  SilentText, VerboseText: string;

  procedure RunCapturingOutput(const ARunner: TTestRunner; const APath: string);
  var
    SavedOutput: Text;
    Opened: Boolean;
  begin
    Flush(Output);
    SavedOutput := Output;
    Opened := False;
    try
      AssignFile(Output, APath);
      Rewrite(Output);
      Opened := True;
      ARunner.Run;
    finally
      try
        if Opened then
          CloseFile(Output);
      finally
        Output := SavedOutput;
      end;
    end;
  end;

  function ReadAllText(const APath: string): string;
  var
    Handle: TextFile;
    Line: string;
  begin
    Result := '';
    AssignFile(Handle, APath);
    Reset(Handle);
    try
      while not EOF(Handle) do
      begin
        ReadLn(Handle, Line);
        Result := Result + Line + #10;
      end;
    finally
      CloseFile(Handle);
    end;
  end;

begin
  SilentCapturePath := UniqueTempFileName('goccia-silent-capture-');
  VerboseCapturePath := UniqueTempFileName('goccia-verbose-capture-');
  try
    Runner := TTestRunner.Create;
    try
      Expect<Boolean>(Runner.Silent).ToBe(False);
      Runner.Silent := True;
      Runner.AddSuite(TSimplePassingSuite.Create('silent-suite'));
      RunCapturingOutput(Runner, SilentCapturePath);
    finally
      Runner.Free;
    end;

    Runner := TTestRunner.Create;
    try
      Runner.AddSuite(TSimplePassingSuite.Create('verbose-suite'));
      RunCapturingOutput(Runner, VerboseCapturePath);
    finally
      Runner.Free;
    end;

    SilentText := ReadAllText(SilentCapturePath);
    VerboseText := ReadAllText(VerboseCapturePath);
    Expect<string>(SilentText).ToBe('');
    Expect<Boolean>(Pos('ALL TESTS PASSED', VerboseText) > 0).ToBe(True);
  finally
    RemoveTempTree(SilentCapturePath);
    RemoveTempTree(VerboseCapturePath);
  end;
end;

begin
  TestRunnerProgram.AddSuite(TTestingPascalLibraryTests.Create(
    'TestingPascalLibrary'));
  TestRunnerProgram.Run;

  ExitCode := TestResultToExitCode;
end.
