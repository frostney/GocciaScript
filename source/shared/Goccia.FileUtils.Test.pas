program Goccia.FileUtils.Test;

{$I Goccia.inc}

uses
  {$IFDEF UNIX}BaseUnix,{$ENDIF}
  {$IFDEF MSWINDOWS}Windows,{$ENDIF}
  Classes,
  SysUtils,

  Goccia.FileUtils,
  TestingPascalLibrary,
  TestingPascalLibrary.FileSystem,
  Goccia.TextEncoding;

type
  TFileUtilsTests = class(TTestSuite)
  private
    FTempDir: string;
    procedure CreateTempFile(const ARelPath: string);
    procedure CreateTempDir(const ARelPath: string);

    procedure TestFindsFilesWithMatchingExtension;
    procedure TestIgnoresNonMatchingExtension;
    procedure TestRecursivelyFindsInSubdirectories;
    procedure TestMultipleExtensionsFilter;
    procedure TestEmptyDirectoryReturnsEmpty;
    procedure TestResultsAreSorted;
    procedure TestNoPartialExtensionMatch;
    procedure TestDirectoryWithOnlySubdirsReturnsEmpty;
    procedure TestDeeplyNestedThreeLevels;
    procedure TestSingleExtensionOverloadDelegatesToMulti;
    procedure TestTrailingPathDelimiterHandled;
    procedure TestMultipleFilesInMultipleSubdirs;
    procedure TestNoMatchingFilesAmongMany;
    procedure TestMixedExtensionsAcrossDepths;
    procedure TestIsAbsoluteHostPathRootedForms;
    procedure TestIsAbsoluteHostPathRelativeForms;
    procedure TestARootKeepsItsTrailingSeparator;
    procedure TestHostCurrentDirectoryLeavesAPendingErrorAsItWas;
    procedure TestCanonicalHostPathIsUnknownForAMissingPath;
    procedure TestCanonicalHostPathIsStableForARealFile;
    procedure TestCanonicalHostPathFollowsASymlink;
    procedure TestReplaceHostFileCreatesWithPermissions;
    procedure TestVerifiedReplacement;
    procedure TestVerifiedReplacementRefusesDanglingLink;
    procedure TestReadSharedHostFileBytes;
    procedure TestHostPathIsRegularFile;
    procedure TestReadHostHandleBytesReadsFromTheStart;
    procedure TestReadRegularHostFileBytesRefusesWhatIsNotOne;
    procedure TestRemoveHostTreeBeneathRemovesATree;
    procedure TestRemoveHostTreeBeneathDoesNotFollowLinks;
    procedure TestTryHostFileMode;
    procedure TestRemoveHostTreeBeneathRefusesALastDotDot;
    procedure TestRemoveHostTreeBeneathRemovesJunctionsItself;
    procedure TestReplaceWhileASharedReaderHoldsTheFile;
    procedure TestForceHostDirectoriesCreatesEveryLevel;
    procedure TestForceHostDirectoriesRefusesAFileInThePath;
    procedure TestForceHostDirectoriesAcceptsAnEmptyName;
    procedure TestForceHostDirectoriesSurvivesConcurrentCreators;
    procedure TestHostPathIsWellFormed;
    procedure TestHostPathSurvivesEncoding;
    procedure TestHostPathSurvivesEncodingOfNonASCIIPaths;
    procedure TestHostPathSurvivesCodePage;
    procedure TestHostPathRefusal;
    procedure TestHostPathCodePageRefusal;
    procedure TestBeneathHelpersRefuseLoneSurrogates;
    procedure TestHostPathFromUTF8Bytes;
    procedure TestHostRealPathFromBytes;
    procedure TestHostRealPathKindOfError;
    procedure TestHostRealPathIsUnknown;
    procedure TestResolveHostRealPathTellsMissingFromPresent;
    procedure TestResolveHostRealPathOfALinkLoopIsUnresolved;
    procedure TestCanonicalHostPathOfAVolumeNamedByItsGUID;
    procedure TestListHostDirectoryReadsUTF8Names;
    procedure TestAHeldDirectoryIsReadWhateverTakesItsName;
    procedure TestAHeldDirectoryRefusesALinkBelowIt;
    procedure TestAHeldDirectoryRefusesWhatItsPathReachesThroughAJunction;
    procedure TestASpellingCacheAnswersOnlyNamesItHolds;
    procedure TestAWriteThroughASpellingCacheListsAgainForANewName;
    procedure TestListHostDirectoryMarksANameThatIsNotUTF8;
    procedure TestHostPathFromBytes;
    procedure TestHostWorkingDirectoryProblem;
    procedure TestHostWorkingDirectoryProblemOfAnUnreadName;
    procedure TestHostCallsLookUpAPathByItsUTF8Bytes;
    procedure TestFindAllFilesSkipsFifoAndDirectoryWithMatchingExtension;
    procedure TestReadFileBytesReadsNamedPipe;
    procedure TestReadStreamHandleBytesEnforcesLimitOnPipe;
    procedure TestReadFileBytesRefusesDirectoryWithPathAndReason;
    procedure TestReadStreamHandleBytesSizedPathLimitAndPosition;
    procedure TestEmbeddedNulPathIsRefusedByHostFileCalls;
    procedure TestUnpairedSurrogatePathIsRefusedByHostFileCalls;
    procedure TestHostPathIsMalformed;
    procedure TestExpandHostFileNameKeepsAMalformedSegment;
  public
    procedure SetupTests; override;
    procedure BeforeEach; override;
    procedure AfterEach; override;
  end;

{ True when the volume of this host's temporary directory finds a file
  created as Probe.txt by the name probe.txt. }
function TempVolumeFoldsCase: Boolean;
var
  Directory: string;
begin
  Directory := ExcludeTrailingPathDelimiter(CreateUniqueTempDir(
    'goccia_fileutils_probe_'));
  try
    WriteUTF8FileText(Directory + PathDelim + 'Probe.txt', 'probe');
    Result := FileExists(Directory + PathDelim + 'probe.txt');
  finally
    RemoveTempTree(Directory);
  end;
end;

procedure TFileUtilsTests.SetupTests;
begin
  Test('Finds files with matching extension in flat directory', TestFindsFilesWithMatchingExtension);
  Test('Ignores files with non-matching extension', TestIgnoresNonMatchingExtension);
  Test('Recursively finds files in nested subdirectories', TestRecursivelyFindsInSubdirectories);
  Test('Multiple extensions filter works correctly', TestMultipleExtensionsFilter);
  Test('Empty directory returns empty list', TestEmptyDirectoryReturnsEmpty);
  Test('Results are sorted alphabetically by full path', TestResultsAreSorted);
  Test('No partial extension matches (.pas does not match .pas2)', TestNoPartialExtensionMatch);
  Test('Directory with only subdirs and no files returns empty', TestDirectoryWithOnlySubdirsReturnsEmpty);
  Test('Finds files in deeply nested directories (3+ levels)', TestDeeplyNestedThreeLevels);
  Test('Single extension overload delegates to multi-extension', TestSingleExtensionOverloadDelegatesToMulti);
  Test('Trailing path delimiter on directory is handled', TestTrailingPathDelimiterHandled);
  Test('Multiple files across multiple subdirectories', TestMultipleFilesInMultipleSubdirs);
  Test('No matching files among many non-matching returns empty', TestNoMatchingFilesAmongMany);
  Test('Mixed extensions across various depths', TestMixedExtensionsAcrossDepths);
  Test('IsAbsoluteHostPath accepts the platform''s rooted spellings',
    TestIsAbsoluteHostPathRootedForms);
  Test('IsAbsoluteHostPath rejects paths read against a working directory',
    TestIsAbsoluteHostPathRelativeForms);
  Test('A filesystem root keeps its separator; other paths lose theirs',
    TestARootKeepsItsTrailingSeparator);
  Test('HostPathFromBytes reads bytes as strict UTF-8',
    TestHostPathFromBytes);
  Test('HostCurrentDirectory leaves a pending I/O error as it was',
    TestHostCurrentDirectoryLeavesAPendingErrorAsItWas);
  Test('CanonicalHostPath reports unknown for a path that does not exist',
    TestCanonicalHostPathIsUnknownForAMissingPath);
  Test('CanonicalHostPath is stable for a file that does exist',
    TestCanonicalHostPathIsStableForARealFile);
  { Creating a symlink needs an API this build only has on UNIX. }
  {$IFDEF UNIX}
  Test('CanonicalHostPath resolves a symlink to its target',
    TestCanonicalHostPathFollowsASymlink);
  {$ELSE}
  Skip('CanonicalHostPath resolves a symlink to its target',
    TestCanonicalHostPathFollowsASymlink,
    'creating a symlink is not available on this platform');
  {$ENDIF}
  {$IFDEF UNIX}
  Test('ReplaceHostFile creates the temporary with the given permissions',
    TestReplaceHostFileCreatesWithPermissions);
  {$ELSE}
  Skip('ReplaceHostFile creates the temporary with the given permissions',
    TestReplaceHostFileCreatesWithPermissions,
    'POSIX modes are not available on this platform');
  {$ENDIF}
  Test('ReplaceHostFile verifies bytes and preserves exact permissions',
    TestVerifiedReplacement);
  {$IFDEF UNIX}
  Test('ReplaceHostFile refuses a dangling temporary symlink',
    TestVerifiedReplacementRefusesDanglingLink);
  {$ENDIF}
  Test('ReadSharedHostFileBytes reads the whole file',
    TestReadSharedHostFileBytes);
  Test('HostPathIsRegularFile is true only for a regular file itself',
    TestHostPathIsRegularFile);
  Test('ReadRegularHostFileBytes reads a regular file and refuses, ' +
    'without waiting, what is not one',
    TestReadRegularHostFileBytesRefusesWhatIsNotOne);
  Test('ReadHostHandleBytes reads the whole file through its handle',
    TestReadHostHandleBytesReadsFromTheStart);
  {$IFDEF UNIX}
  Test('FindAllFiles skips a FIFO and a directory whose name matches the ' +
    'extension while keeping symlinks to regular files',
    TestFindAllFilesSkipsFifoAndDirectoryWithMatchingExtension);
  Test('ReadFileBytes reads a multi-chunk named pipe to end of file',
    TestReadFileBytesReadsNamedPipe);
  Test('ReadStreamHandleBytes enforces its byte limit on a pipe',
    TestReadStreamHandleBytesEnforcesLimitOnPipe);
  {$ELSE}
  Skip('FindAllFiles skips a FIFO and a directory whose name matches the ' +
    'extension while keeping symlinks to regular files',
    TestFindAllFilesSkipsFifoAndDirectoryWithMatchingExtension,
    'FIFOs are not available on this platform');
  Skip('ReadFileBytes reads a multi-chunk named pipe to end of file',
    TestReadFileBytesReadsNamedPipe,
    'FIFOs are not available on this platform');
  Skip('ReadStreamHandleBytes enforces its byte limit on a pipe',
    TestReadStreamHandleBytesEnforcesLimitOnPipe,
    'POSIX pipes are not available on this platform');
  {$ENDIF}
  Test('ReadFileBytes refuses a directory with its path and reason',
    TestReadFileBytesRefusesDirectoryWithPathAndReason);
  Test('ReadStreamHandleBytes reads a regular file past a chunk, at its ' +
    'limit and from its handle''s position',
    TestReadStreamHandleBytesSizedPathLimitAndPosition);
  Test('RemoveHostTreeBeneath removes a tree and refuses to climb',
    TestRemoveHostTreeBeneathRemovesATree);
  Test('RemoveHostTreeBeneath refuses a path ending in ..',
    TestRemoveHostTreeBeneathRefusesALastDotDot);
  {$IFDEF MSWINDOWS}
  Test('RemoveHostTreeBeneath removes junctions without entering them',
    TestRemoveHostTreeBeneathRemovesJunctionsItself);
  {$ENDIF}
  {$IFDEF UNIX}
  Test('RemoveHostTreeBeneath removes links without following them',
    TestRemoveHostTreeBeneathDoesNotFollowLinks);
  Test('TryHostFileMode reads the permission bits', TestTryHostFileMode);
  {$ENDIF}
  { Share modes exist only on Windows; POSIX renames over open files. }
  {$IFDEF MSWINDOWS}
  Test('ReplaceHostFile replaces a file a shared reader holds open',
    TestReplaceWhileASharedReaderHoldsTheFile);
  {$ELSE}
  Skip('ReplaceHostFile replaces a file a shared reader holds open',
    TestReplaceWhileASharedReaderHoldsTheFile,
    'share modes exist only on Windows');
  {$ENDIF}
  Test('ForceHostDirectories creates every missing level',
    TestForceHostDirectoriesCreatesEveryLevel);
  Test('ForceHostDirectories is false when a file is in the path',
    TestForceHostDirectoriesRefusesAFileInThePath);
  Test('ForceHostDirectories accepts an empty name, a bare file name''s ' +
    'directory',
    TestForceHostDirectoriesAcceptsAnEmptyName);
  {$IFDEF UNIX}
  Test('ForceHostDirectories creates its leaf while other processes create ' +
    'sibling directories', TestForceHostDirectoriesSurvivesConcurrentCreators);
  {$ELSE}
  Skip('ForceHostDirectories creates its leaf while other processes create ' +
    'sibling directories', TestForceHostDirectoriesSurvivesConcurrentCreators,
    'the test forks its concurrent creators');
  {$ENDIF}
  Test('HostPathIsWellFormed accepts ASCII, accented, and surrogate-pair ' +
    'paths and refuses NUL and lone surrogates', TestHostPathIsWellFormed);
  Test('HostPathSurvivesEncoding accepts an ASCII path and refuses NUL and ' +
    'lone surrogates', TestHostPathSurvivesEncoding);
  Test('HostPathSurvivesEncoding accepts a non-ASCII path unless a ' +
    'single-byte code page would convert it to other bytes than its UTF-8',
    TestHostPathSurvivesEncodingOfNonASCIIPaths);
  Test('HostPathSurvivesCodePage accepts a path whose characters the file ' +
    'system code page has and refuses lone surrogates',
    TestHostPathSurvivesCodePage);
  Test('HostPathRefusal names why a path is refused and is empty for a ' +
    'path that is accepted', TestHostPathRefusal);
  Test('HostPathCodePageRefusal accepts characters the code page spells and ' +
    'refuses lone surrogates and unspellable characters',
    TestHostPathCodePageRefusal);
  Test('Beneath host-file helpers refuse relative paths with lone surrogates',
    TestBeneathHelpersRefuseLoneSurrogates);
  Test('HostPathFromUTF8Bytes reads well-formed UTF-8 and gives an empty ' +
    'path for anything else', TestHostPathFromUTF8Bytes);
  Test('HostRealPathFromBytes reads well-formed UTF-8 as a resolved path ' +
    'and any other answer as an existing path with no text form',
    TestHostRealPathFromBytes);
  {$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
  Test('HostRealPathKindOfError reads ENOENT and ENOTDIR as missing, ' +
    'ENAMETOOLONG as too long and every other error as unresolved',
    TestHostRealPathKindOfError);
  {$IFEND}
  Test('HostRealPathIsUnknown is true for every answer but resolved, ' +
    'missing and unavailable', TestHostRealPathIsUnknown);
  Test('ResolveHostRealPath tells a missing path from a present one',
    TestResolveHostRealPathTellsMissingFromPresent);
  Test('Host file calls refuse a path with an embedded NUL instead of truncating it',
    TestEmbeddedNulPathIsRefusedByHostFileCalls);
  Test('Host file calls refuse a path with an unpaired surrogate instead of ' +
    'reaching the file named without it or with U+FFFD in its place',
    TestUnpairedSurrogatePathIsRefusedByHostFileCalls);
  Test('HostPathIsMalformed finds a NUL or an unpaired surrogate anywhere ' +
    'in a path, and a surrogate pair is a character',
    TestHostPathIsMalformed);
  Test('ExpandHostFileName makes a path with a NUL or an unpaired surrogate ' +
    'absolute without folding away the segment that holds it',
    TestExpandHostFileNameKeepsAMalformedSegment);
  {$IFDEF UNIX}
  Test('ResolveHostRealPath reports a link loop, and a path below one, as ' +
    'unresolved rather than missing',
    TestResolveHostRealPathOfALinkLoopIsUnresolved);
  {$ELSE}
  Skip('ResolveHostRealPath reports a link loop, and a path below one, as ' +
    'unresolved rather than missing',
    TestResolveHostRealPathOfALinkLoopIsUnresolved,
    'creating a symlink is not available on this platform');
  {$ENDIF}
  {$IFDEF MSWINDOWS}
  Test('A path that names a volume by its GUID is canonicalized as the path ' +
    'with the drive letter', TestCanonicalHostPathOfAVolumeNamedByItsGUID);
  {$ELSE}
  Skip('A path that names a volume by its GUID is canonicalized as the path ' +
    'with the drive letter', TestCanonicalHostPathOfAVolumeNamedByItsGUID,
    'only Windows names a volume by a GUID');
  {$ENDIF}
  {$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
  Test('ListHostDirectory reads each name as its UTF-8 bytes under every ' +
    'code page', TestListHostDirectoryReadsUTF8Names);
  Test('ReadRegularHostFileBytes and the UTF-8 existence checks look a path ' +
    'up by its UTF-8 bytes under every code page',
    TestHostCallsLookUpAPathByItsUTF8Bytes);
  {$ELSE}
  Skip('ListHostDirectory reads each name as its UTF-8 bytes under every ' +
    'code page', TestListHostDirectoryReadsUTF8Names,
    'only POSIX hosts take the file-name code page from the locale');
  Skip('ReadRegularHostFileBytes and the UTF-8 existence checks look a path ' +
    'up by its UTF-8 bytes under every code page',
    TestHostCallsLookUpAPathByItsUTF8Bytes,
    'only POSIX hosts take the file-name code page from the locale');
  {$IFEND}
  Test('A held directory is listed and read as itself whatever takes its ' +
    'name', TestAHeldDirectoryIsReadWhateverTakesItsName);
  {$IF DEFINED(UNIX) OR DEFINED(MSWINDOWS)}
  Test('A held directory refuses a link at a name below it, and lists it as ' +
    'a link', TestAHeldDirectoryRefusesALinkBelowIt);
  {$ELSE}
  Skip('A held directory refuses a link at a name below it, and lists it as ' +
    'a link', TestAHeldDirectoryRefusesALinkBelowIt,
    'this platform has no links');
  {$IFEND}
  {$IFDEF MSWINDOWS}
  Test('A held directory refuses a name its path reaches through a junction',
    TestAHeldDirectoryRefusesWhatItsPathReachesThroughAJunction);
  {$ELSE}
  Skip('A held directory refuses a name its path reaches through a junction',
    TestAHeldDirectoryRefusesWhatItsPathReachesThroughAJunction,
    'only Windows reaches a held directory''s names by its path; elsewhere ' +
    'they are opened from the held directory itself');
  {$ENDIF}
  Test('A spelling cache answers only the names it holds, for its own ' +
    'directory', TestASpellingCacheAnswersOnlyNamesItHolds);
  if TempVolumeFoldsCase then
    Test('A write through a spelling cache lists the directory again for a ' +
      'name the cache does not hold',
      TestAWriteThroughASpellingCacheListsAgainForANewName)
  else
    Skip('A write through a spelling cache lists the directory again for a ' +
      'name the cache does not hold',
      TestAWriteThroughASpellingCacheListsAgainForANewName,
      'the volume of this host''s temporary directory keeps letter case, so ' +
      'no name the cache lacks is refused');
  {$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
  Test('HostWorkingDirectoryProblem names a working directory whose name ' +
    'the system does not give', TestHostWorkingDirectoryProblemOfAnUnreadName);
  {$ELSE}
  Skip('HostWorkingDirectoryProblem names a working directory whose name ' +
    'the system does not give', TestHostWorkingDirectoryProblemOfAnUnreadName,
    'this host reads the working directory''s name as text');
  {$IFEND}
  {$IF DEFINED(UNIX) AND NOT DEFINED(LAKON) AND NOT DEFINED(DARWIN)}
  Test('ListHostDirectory marks a name whose bytes are not UTF-8',
    TestListHostDirectoryMarksANameThatIsNotUTF8);
  Test('HostWorkingDirectoryProblem names a working directory whose name ' +
    'is not UTF-8', TestHostWorkingDirectoryProblem);
  {$ELSE}
  Skip('HostWorkingDirectoryProblem names a working directory whose name ' +
    'is not UTF-8', TestHostWorkingDirectoryProblem,
    'this host refuses a directory name that is not UTF-8, or has none');
  Skip('ListHostDirectory marks a name whose bytes are not UTF-8',
    TestListHostDirectoryMarksANameThatIsNotUTF8,
    'this host refuses a file name that is not UTF-8, or has none');
  {$IFEND}
end;

procedure TFileUtilsTests.BeforeEach;
begin
  FTempDir := CreateUniqueTempDir('goccia_fileutils_test_');
end;

procedure TFileUtilsTests.AfterEach;
begin
  RemoveTempTree(FTempDir);
end;

procedure TFileUtilsTests.CreateTempFile(const ARelPath: string);
var
  FullPath, Dir: string;
  F: TextFile;
begin
  FullPath := FTempDir + PathDelim + ARelPath;
  Dir := ExtractFileDir(FullPath);
  if not DirectoryExists(Dir) then
    ForceDirectories(Dir);
  AssignFile(F, FullPath);
  Rewrite(F);
  CloseFile(F);
end;

procedure TFileUtilsTests.CreateTempDir(const ARelPath: string);
begin
  ForceDirectories(FTempDir + PathDelim + ARelPath);
end;

procedure TFileUtilsTests.TestFindsFilesWithMatchingExtension;
var
  Files: TStringList;
begin
  CreateTempFile('a.pas');
  CreateTempFile('b.pas');
  CreateTempFile('c.txt');
  Files := FindAllFiles(FTempDir, '.pas');
  try
    Expect<Integer>(Files.Count).ToBe(2);
  finally
    Files.Free;
  end;
end;

procedure TFileUtilsTests.TestIgnoresNonMatchingExtension;
var
  Files: TStringList;
begin
  CreateTempFile('readme.txt');
  CreateTempFile('notes.md');
  CreateTempFile('data.json');
  Files := FindAllFiles(FTempDir, '.pas');
  try
    Expect<Integer>(Files.Count).ToBe(0);
  finally
    Files.Free;
  end;
end;

procedure TFileUtilsTests.TestRecursivelyFindsInSubdirectories;
var
  Files: TStringList;
begin
  CreateTempFile('top.pas');
  CreateTempFile('sub' + PathDelim + 'nested.pas');
  CreateTempFile('sub' + PathDelim + 'deep' + PathDelim + 'deep.pas');
  Files := FindAllFiles(FTempDir, '.pas');
  try
    Expect<Integer>(Files.Count).ToBe(3);
  finally
    Files.Free;
  end;
end;

procedure TFileUtilsTests.TestMultipleExtensionsFilter;
var
  Files: TStringList;
begin
  CreateTempFile('unit.pas');
  CreateTempFile('project.dpr');
  CreateTempFile('include.inc');
  CreateTempFile('readme.txt');
  Files := FindAllFiles(FTempDir, ['.pas', '.dpr']);
  try
    Expect<Integer>(Files.Count).ToBe(2);
  finally
    Files.Free;
  end;
end;

procedure TFileUtilsTests.TestEmptyDirectoryReturnsEmpty;
var
  Files: TStringList;
begin
  Files := FindAllFiles(FTempDir, '.pas');
  try
    Expect<Integer>(Files.Count).ToBe(0);
  finally
    Files.Free;
  end;
end;

procedure TFileUtilsTests.TestResultsAreSorted;
var
  Files: TStringList;
  I: Integer;
  Sorted: Boolean;
begin
  CreateTempFile('z_file.pas');
  CreateTempFile('a_file.pas');
  CreateTempFile('m_file.pas');
  CreateTempFile('b_file.pas');
  Files := FindAllFiles(FTempDir, '.pas');
  try
    Expect<Integer>(Files.Count).ToBe(4);
    Sorted := True;
    for I := 0 to Files.Count - 2 do
      if CompareStr(Files[I], Files[I + 1]) > 0 then
      begin
        Sorted := False;
        Break;
      end;
    Expect<Boolean>(Sorted).ToBe(True);
  finally
    Files.Free;
  end;
end;

procedure TFileUtilsTests.TestNoPartialExtensionMatch;
var
  Files: TStringList;
begin
  // ExtractFileExt('file.pas2') returns '.pas2', not '.pas'
  CreateTempFile('file.pas');
  CreateTempFile('file.pas2');
  CreateTempFile('file.pascal');
  Files := FindAllFiles(FTempDir, '.pas');
  try
    Expect<Integer>(Files.Count).ToBe(1);
    Expect<string>(ExtractFileName(Files[0])).ToBe('file.pas');
  finally
    Files.Free;
  end;
end;

procedure TFileUtilsTests.TestDirectoryWithOnlySubdirsReturnsEmpty;
var
  Files: TStringList;
begin
  CreateTempDir('subdir1');
  CreateTempDir('subdir2');
  CreateTempDir('subdir3');
  Files := FindAllFiles(FTempDir, '.pas');
  try
    Expect<Integer>(Files.Count).ToBe(0);
  finally
    Files.Free;
  end;
end;

procedure TFileUtilsTests.TestDeeplyNestedThreeLevels;
var
  Files: TStringList;
begin
  CreateTempFile('level1' + PathDelim + 'level2' + PathDelim + 'level3' + PathDelim + 'deep.pas');
  CreateTempFile('level1' + PathDelim + 'level2' + PathDelim + 'mid.pas');
  CreateTempFile('level1' + PathDelim + 'shallow.pas');
  CreateTempFile('root.pas');
  Files := FindAllFiles(FTempDir, '.pas');
  try
    Expect<Integer>(Files.Count).ToBe(4);
  finally
    Files.Free;
  end;
end;

procedure TFileUtilsTests.TestSingleExtensionOverloadDelegatesToMulti;
var
  SingleResult, MultiResult: TStringList;
  I: Integer;
begin
  CreateTempFile('a.js');
  CreateTempFile('b.js');
  CreateTempFile('c.txt');
  SingleResult := FindAllFiles(FTempDir, '.js');
  MultiResult := FindAllFiles(FTempDir, ['.js']);
  try
    Expect<Integer>(SingleResult.Count).ToBe(MultiResult.Count);
    Expect<Boolean>(SingleResult.Count > 0).ToBe(True);
    for I := 0 to SingleResult.Count - 1 do
      Expect<string>(SingleResult[I]).ToBe(MultiResult[I]);
  finally
    MultiResult.Free;
    SingleResult.Free;
  end;
end;

procedure TFileUtilsTests.TestTrailingPathDelimiterHandled;
var
  Files: TStringList;
begin
  CreateTempFile('test.pas');
  Files := FindAllFiles(FTempDir + PathDelim, '.pas');
  try
    Expect<Integer>(Files.Count).ToBe(1);
  finally
    Files.Free;
  end;
end;

procedure TFileUtilsTests.TestMultipleFilesInMultipleSubdirs;
var
  Files: TStringList;
begin
  CreateTempFile('a' + PathDelim + 'one.js');
  CreateTempFile('a' + PathDelim + 'two.js');
  CreateTempFile('b' + PathDelim + 'three.js');
  CreateTempFile('b' + PathDelim + 'four.txt');
  CreateTempFile('c' + PathDelim + 'five.js');
  Files := FindAllFiles(FTempDir, '.js');
  try
    Expect<Integer>(Files.Count).ToBe(4);
  finally
    Files.Free;
  end;
end;

procedure TFileUtilsTests.TestNoMatchingFilesAmongMany;
var
  Files: TStringList;
begin
  CreateTempFile('data.json');
  CreateTempFile('config.yaml');
  CreateTempFile('readme.md');
  CreateTempFile('sub' + PathDelim + 'style.css');
  Files := FindAllFiles(FTempDir, '.pas');
  try
    Expect<Integer>(Files.Count).ToBe(0);
  finally
    Files.Free;
  end;
end;

procedure TFileUtilsTests.TestMixedExtensionsAcrossDepths;
var
  Files: TStringList;
begin
  CreateTempFile('root.pas');
  CreateTempFile('root.dpr');
  CreateTempFile('root.txt');
  CreateTempFile('sub' + PathDelim + 'unit.pas');
  CreateTempFile('sub' + PathDelim + 'project.dpr');
  CreateTempFile('sub' + PathDelim + 'deep' + PathDelim + 'inner.pas');
  CreateTempFile('sub' + PathDelim + 'deep' + PathDelim + 'notes.txt');
  Files := FindAllFiles(FTempDir, ['.pas', '.dpr']);
  try
    Expect<Integer>(Files.Count).ToBe(5);
  finally
    Files.Free;
  end;
end;

{ A ceiling directory that is classified absolute is used verbatim; one that is
  not is anchored to the directory the setting came from
  (Goccia.Modules.Configuration AnchorCeilingDirectory), so misclassifying a
  drive-relative or backslash-prefixed path silently moves the capability
  boundary. The spellings are platform-specific, so the expectations are too. }
procedure TFileUtilsTests.TestIsAbsoluteHostPathRootedForms;
begin
  { A leading '/' roots a path on both platforms. }
  Expect<Boolean>(IsAbsoluteHostPath('/usr/local/lib')).ToBe(True);
  {$IFNDEF UNIX}
  Expect<Boolean>(IsAbsoluteHostPath('C:\packages')).ToBe(True);
  Expect<Boolean>(IsAbsoluteHostPath('c:/packages')).ToBe(True);
  Expect<Boolean>(IsAbsoluteHostPath('\\server\share\pkg')).ToBe(True);
  Expect<Boolean>(IsAbsoluteHostPath('\packages')).ToBe(True);
  {$ENDIF}
end;

procedure TFileUtilsTests.TestIsAbsoluteHostPathRelativeForms;
begin
  Expect<Boolean>(IsAbsoluteHostPath('')).ToBe(False);
  Expect<Boolean>(IsAbsoluteHostPath('packages')).ToBe(False);
  Expect<Boolean>(IsAbsoluteHostPath('./packages')).ToBe(False);
  Expect<Boolean>(IsAbsoluteHostPath('../packages')).ToBe(False);
  { Drive-relative: resolved against C:'s own working directory, not the root. }
  Expect<Boolean>(IsAbsoluteHostPath('C:packages')).ToBe(False);
  Expect<Boolean>(IsAbsoluteHostPath('C:')).ToBe(False);
  {$IFDEF UNIX}
  { A backslash is an ordinary filename character on UNIX. }
  Expect<Boolean>(IsAbsoluteHostPath('\packages')).ToBe(False);
  Expect<Boolean>(IsAbsoluteHostPath('C:\packages')).ToBe(False);
  {$ENDIF}
end;

procedure TFileUtilsTests.TestHostCurrentDirectoryLeavesAPendingErrorAsItWas;
const
  PENDING_ERROR = 5;
var
  Directory: string;
  Pending: Word;
begin
  InOutRes := PENDING_ERROR;
  Directory := HostCurrentDirectory;
  Pending := InOutRes;
  InOutRes := 0;
  Expect<Integer>(Pending).ToBe(PENDING_ERROR);
  Expect<string>(Directory).ToBe(GetCurrentDir);
end;

procedure TFileUtilsTests.TestARootKeepsItsTrailingSeparator;
{$IFDEF MSWINDOWS}
const
  VOLUME = '\\?\Volume{00000000-0000-0000-0000-000000000000}';
{$ENDIF}
var
  Root: string;
begin
  { The root of the temporary directory's filesystem: `/`, or on Windows its
    drive root, such as `C:\`. }
  Root := IncludeTrailingPathDelimiter(ExtractFileDrive(FTempDir));
  Expect<Boolean>(IsHostRootPath(Root)).ToBe(True);
  Expect<string>(ExcludeTrailingHostPathDelimiter(Root)).ToBe(Root);
  Expect<string>(ExcludeTrailingHostPathDelimiter(
    ExtractFileDir(Root + 'f.txt'))).ToBe(Root);
  Expect<Boolean>(IsHostRootPath(Root + 'dir')).ToBe(False);
  Expect<string>(ExcludeTrailingHostPathDelimiter(Root + 'dir' + PathDelim))
    .ToBe(Root + 'dir');
  Expect<string>(ExcludeTrailingHostPathDelimiter(FTempDir + PathDelim))
    .ToBe(FTempDir);
  Expect<Boolean>(IsHostRootPath('')).ToBe(False);
  Expect<string>(ExcludeTrailingHostPathDelimiter('')).ToBe('');
  {$IFDEF MSWINDOWS}
  Expect<Boolean>(IsHostRootPath('C:\')).ToBe(True);
  Expect<string>(ExcludeTrailingHostPathDelimiter(ExtractFileDir('C:\f.txt')))
    .ToBe('C:\');
  { Drive-relative, not a root. }
  Expect<Boolean>(IsHostRootPath('C:')).ToBe(False);
  { A volume's own name: with its separator the root directory, without it the
    device. }
  Expect<Boolean>(IsHostRootPath(VOLUME)).ToBe(False);
  Expect<Boolean>(IsHostRootPath(VOLUME + '\')).ToBe(True);
  Expect<string>(ExcludeTrailingHostPathDelimiter(VOLUME + '\'))
    .ToBe(VOLUME + '\');
  Expect<Boolean>(IsHostRootPath(VOLUME + '\dir\')).ToBe(False);
  Expect<string>(ExcludeTrailingHostPathDelimiter(VOLUME + '\dir\'))
    .ToBe(VOLUME + '\dir');
  {$ENDIF}
end;

{$IFDEF MSWINDOWS}
{ Missing from FPC's Windows unit. }
function GetVolumeNameForVolumeMountPointW(AMountPoint, AVolumeName: PWideChar;
  ACapacity: DWORD): BOOL;
  stdcall; external 'kernel32.dll' name 'GetVolumeNameForVolumeMountPointW';
{$ENDIF}

{ A volume without a drive letter needs an administrator to make one:
  scripts/test-cli-permissions.ts does. This volume has one, and every
  spelling must give the same answer. }
procedure TFileUtilsTests.TestCanonicalHostPathOfAVolumeNamedByItsGUID;
{$IFDEF MSWINDOWS}
const
  VOLUME_NAME_CAPACITY = 64;
var
  Name: array[0..VOLUME_NAME_CAPACITY - 1] of WideChar;
  Drive, FilePath, RealPath, Root: string;
begin
  CreateTempFile('on-the-volume.txt');
  FilePath := CanonicalHostPath(FTempDir + PathDelim + 'on-the-volume.txt');
  Drive := IncludeTrailingPathDelimiter(ExtractFileDrive(FilePath));
  if not GetVolumeNameForVolumeMountPointW(PWideChar(UnicodeString(Drive)),
     @Name[0], VOLUME_NAME_CAPACITY) then
    Fail('no volume name for ' + Drive);
  Root := string(UnicodeString(PWideChar(@Name[0])));
  Expect<string>(CanonicalHostPath(Root)).ToBe(Drive);
  { What a walk up from a path in the root directory asks for. }
  Expect<string>(CanonicalHostPath(ExcludeTrailingPathDelimiter(Root)))
    .ToBe(Drive);
  Expect<string>(CanonicalHostPath(Root + Copy(FilePath, Length(Drive) + 1,
    MaxInt))).ToBe(FilePath);
  Expect<Integer>(Ord(ResolveHostRealPath(Root + 'goccia-absent\file.txt',
    RealPath))).ToBe(Ord(hrpMissing));
  { A device is in no directory. }
  Expect<Integer>(Ord(ResolveHostRealPath('NUL', RealPath))).ToBe(
    Ord(hrpMissing));
end;
{$ELSE}
begin
  Expect<Boolean>(True).ToBe(True);
end;
{$ENDIF}

procedure TFileUtilsTests.TestCanonicalHostPathIsUnknownForAMissingPath;
begin
  { '' is the "cannot answer" signal, not a path. Callers branch on it, so a
    name with nothing behind it must never come back as something. }
  Expect<string>(CanonicalHostPath('')).ToBe('');
  Expect<string>(CanonicalHostPath(FTempDir + PathDelim + 'absent.txt'))
    .ToBe('');
end;

procedure TFileUtilsTests.TestCanonicalHostPathIsStableForARealFile;
var
  Canonical: string;
begin
  CreateTempFile('present.txt');

  Canonical := CanonicalHostPath(FTempDir + PathDelim + 'present.txt');

  Expect<Boolean>(Canonical <> '').ToBe(True);
  { Canonicalizing an already-canonical path is the identity — the property the
    containment comparison relies on when neither side carries a link. }
  Expect<string>(CanonicalHostPath(Canonical)).ToBe(Canonical);
  Expect<string>(ExtractFileName(Canonical)).ToBe('present.txt');
end;

procedure TFileUtilsTests.TestCanonicalHostPathFollowsASymlink;
var
  LinkPath, TargetCanonical: string;
begin
  CreateTempDir('inner');
  CreateTempFile('inner' + PathDelim + 'target.txt');
  LinkPath := FTempDir + PathDelim + 'link.txt';
  TargetCanonical := CanonicalHostPath(
    FTempDir + PathDelim + 'inner' + PathDelim + 'target.txt');

  {$IFDEF UNIX}
  Expect<Boolean>(fpSymlink(PAnsiChar(AnsiString('inner' + PathDelim +
    'target.txt')), PAnsiChar(AnsiString(LinkPath))) = 0).ToBe(True);
  {$ENDIF}

  { The link and its target are two names for one file, and canonicalization is
    what collapses them — the whole reason a containment check can be phrased
    physically. }
  Expect<string>(CanonicalHostPath(LinkPath)).ToBe(TargetCanonical);
end;

procedure TFileUtilsTests.TestVerifiedReplacement;
var
  Target, Error: string;
  {$IFDEF UNIX}
  PreviousMask: Cardinal;
  Mode: Cardinal;
  {$ENDIF}
begin
  Target := FTempDir + PathDelim + 'verified.bin';
  {$IFDEF UNIX}
  PreviousMask := fpUmask(&077);
  try
  {$ENDIF}
    Expect<Boolean>(ReplaceHostFile(Target, Target + '.tmp',
      TEncoding.UTF8.GetBytes('verified replacement'), &751, True, True,
      Error)).ToBe(True);
    Expect<string>(TEncoding.UTF8.GetString(ReadFileBytes(Target)))
      .ToBe('verified replacement');
    {$IFDEF UNIX}
    Expect<Boolean>(TryHostFileMode(Target, Mode)).ToBe(True);
    Expect<Cardinal>(Mode).ToBe(&751);
    {$ENDIF}
    Expect<Boolean>(ReplaceHostFile(Target, Target + '.tmp', nil,
      &751, True, True, Error)).ToBe(True);
    Expect<Integer>(Length(ReadFileBytes(Target))).ToBe(0);
  {$IFDEF UNIX}
  finally
    fpUmask(PreviousMask);
  end;
  {$ENDIF}
end;

procedure TFileUtilsTests.TestVerifiedReplacementRefusesDanglingLink;
{$IFDEF UNIX}
var
  Target, Redirect, Error: string;
begin
  Target := FTempDir + PathDelim + 'original.bin';
  Redirect := FTempDir + PathDelim + 'absent.bin';
  Expect<Boolean>(ReplaceHostFile(Target, Target + '.tmp',
    TEncoding.UTF8.GetBytes('original'), Error)).ToBe(True);
  Expect<Integer>(fpSymlink(PAnsiChar(UTF8Encode(Redirect)),
    PAnsiChar(UTF8Encode(Target + '.tmp')))).ToBe(0);
  try
    Expect<Boolean>(ReplaceHostFile(Target, Target + '.tmp',
      TEncoding.UTF8.GetBytes('replacement'), &751, True, True,
      Error)).ToBe(False);
    Expect<Boolean>(Pos('symlink', Error) > 0).ToBe(True);
    Expect<string>(TEncoding.UTF8.GetString(ReadFileBytes(Target))).ToBe('original');
    Expect<Boolean>(HostPathIsRegularFile(Target)).ToBe(True);
    Expect<Boolean>(FileExists(Redirect)).ToBe(False);
    Expect<Boolean>(HostPathIsSymlink(Target + '.tmp')).ToBe(True);
  finally
    DeleteFile(Target + '.tmp');
  end;
end;
{$ELSE}
begin
end;
{$ENDIF}

procedure TFileUtilsTests.TestReadSharedHostFileBytes;
var
  Target, Error: string;
  Bytes: TBytes;
begin
  Target := FTempDir + PathDelim + 'store.json';
  Bytes := TEncoding.UTF8.GetBytes('{"version":1}');
  Expect<Boolean>(ReplaceHostFile(Target, Target + '.tmp', Bytes, Error))
    .ToBe(True);
  Expect<Integer>(Length(ReadSharedHostFileBytes(Target))).ToBe(Length(Bytes));
  Expect<Integer>(ReadSharedHostFileBytes(Target)[0]).ToBe(Ord('{'));
end;

procedure TFileUtilsTests.TestHostPathIsRegularFile;
var
  Target: string;
begin
  Target := FTempDir + PathDelim + 'regular.txt';
  CreateTempFile('regular.txt');
  Expect<Boolean>(HostPathIsRegularFile(Target)).ToBe(True);
  Expect<Boolean>(HostPathIsRegularFile(FTempDir)).ToBe(False);
  Expect<Boolean>(HostPathIsRegularFile(FTempDir + PathDelim + 'missing'))
    .ToBe(False);
  {$IFDEF UNIX}
  { A link to a regular file is not one. }
  Expect<Integer>(fpSymlink(PAnsiChar(AnsiString(Target)),
    PAnsiChar(AnsiString(FTempDir + PathDelim + 'link.txt')))).ToBe(0);
  Expect<Boolean>(HostPathIsRegularFile(FTempDir + PathDelim + 'link.txt'))
    .ToBe(False);
  {$ENDIF}
end;

{ What ReadRegularHostFileBytes made of APath: `read`, or the kind of
  refusal and why. }
function ReadRegularHostFileBytesOutcome(const APath: string): string;
var
  Bytes: TBytes;
  Error: string;
begin
  case ReadRegularHostFileBytes(APath, Bytes, Error) of
    rhfRead:
      Result := 'read';
    rhfNotRegularFile:
      Result := 'not regular: ' + Error;
    rhfLink:
      Result := 'link: ' + Error;
  else
    Result := 'failed: ' + Error;
  end;
end;

{$IFDEF UNIX}
const
  FIFO_MODE = $1B6;
  { Long enough for any open that does not wait, short enough not to stall
    the suite. }
  FIFO_DEADLINE_SECONDS = 5;

var
  { Set by the SIGALRM handler, which can reach nothing else: whether the
    deadline passed during the call under test. }
  AlarmFired: Boolean;

{ Records the alarm: a blocked open(2) that the alarm interrupts returns EINTR,
  because the handler is installed without SA_RESTART. }
procedure InterruptOnAlarm(ASignal: cint; AInfo: PSigInfo;
  AContext: PSigContext); cdecl;
begin
  AlarmFired := True;
end;

{ ReadRegularHostFileBytesOutcome for a FIFO nobody writes to, under a
  deadline: an open that waited for a writer is interrupted and reported as
  a failure instead of hanging the suite. }
function UnattendedFifoOutcome(const APath: string): string;
var
  Action, Previous: SigActionRec;
begin
  FillChar(Action, SizeOf(Action), 0);
  Action.sa_handler := SigActionHandler(@InterruptOnAlarm);
  Action.sa_flags := 0;
  if FpSigAction(SIGALRM, @Action, @Previous) <> 0 then
    Exit('the deadline could not be set');
  AlarmFired := False;
  FpAlarm(FIFO_DEADLINE_SECONDS);
  try
    Result := ReadRegularHostFileBytesOutcome(APath);
  finally
    FpAlarm(0);
    FpSigAction(SIGALRM, @Previous, nil);
  end;
  { Whatever the read returned, it waited. }
  if AlarmFired then
    Result := 'deadline passed: ' + Result;
end;
{$ENDIF}

procedure TFileUtilsTests.TestReadRegularHostFileBytesRefusesWhatIsNotOne;
var
  Target, Error, Outcome: string;
  Bytes: TBytes;
  {$IFDEF UNIX}
  Fifo: string;
  {$ENDIF}
begin
  Target := FTempDir + PathDelim + 'regular.bin';
  Expect<Boolean>(ReplaceHostFile(Target, Target + '.tmp',
    TEncoding.UTF8.GetBytes('0123456789'), Error)).ToBe(True);
  Expect<Boolean>(ReadRegularHostFileBytes(Target, Bytes, Error) = rhfRead)
    .ToBe(True);
  Expect<string>(TEncoding.UTF8.GetString(Bytes)).ToBe('0123456789');
  Expect<string>(Error).ToBe('');

  Expect<string>(ReadRegularHostFileBytesOutcome(FTempDir)).ToBe(
    'not regular: not a regular file');
  Expect<Boolean>(ReadRegularHostFileBytes(FTempDir, Bytes, Error) =
    rhfNotRegularFile).ToBe(True);
  Expect<Integer>(Length(Bytes)).ToBe(0);
  Outcome := ReadRegularHostFileBytesOutcome(FTempDir + PathDelim + 'missing');
  Expect<string>(Copy(Outcome, 1, Length('failed: '))).ToBe('failed: ');
  Expect<Boolean>(Length(Outcome) > Length('failed: ')).ToBe(True);
  {$IFDEF UNIX}
  { Nobody writes to this FIFO: opened for reading the usual way, it would
    wait for a writer forever. }
  Fifo := FTempDir + PathDelim + 'fifo';
  Expect<Integer>(FpMkfifo(PAnsiChar(AnsiString(Fifo)), FIFO_MODE)).ToBe(0);
  Expect<string>(UnattendedFifoOutcome(Fifo)).ToBe(
    'not regular: not a regular file');
  Expect<string>(ReadRegularHostFileBytesOutcome('/dev/null')).ToBe(
    'not regular: not a regular file');
  { A link to a regular file is not followed. }
  Expect<Integer>(fpSymlink(PAnsiChar(AnsiString(Target)),
    PAnsiChar(AnsiString(FTempDir + PathDelim + 'link.bin')))).ToBe(0);
  Expect<string>(ReadRegularHostFileBytesOutcome(FTempDir + PathDelim +
    'link.bin')).ToBe('link: a symbolic link');
  {$ENDIF}
end;

procedure TFileUtilsTests.TestReadHostHandleBytesReadsFromTheStart;
var
  Target, Error: string;
  Handle: THandle;
  Bytes: TBytes;
begin
  Target := FTempDir + PathDelim + 'handle.bin';
  Expect<Boolean>(ReplaceHostFile(Target, Target + '.tmp',
    TEncoding.UTF8.GetBytes('0123456789'), Error)).ToBe(True);
  Handle := FileOpen(Target, fmOpenRead);
  Expect<Boolean>(Handle <> THandle(-1)).ToBe(True);
  try
    { A handle already read part way is read again from its start. }
    FileSeek(Handle, Int64(4), fsFromBeginning);
    Expect<Boolean>(ReadHostHandleBytes(Handle, Bytes, Error)).ToBe(True);
    Expect<string>(TEncoding.UTF8.GetString(Bytes)).ToBe('0123456789');
  finally
    FileClose(Handle);
  end;
end;

procedure TFileUtilsTests.TestRemoveHostTreeBeneathRemovesATree;
var
  Error: string;
begin
  CreateTempFile('cache' + PathDelim + 'a' + PathDelim + 'b' + PathDelim +
    'x.txt');
  CreateTempFile('cache' + PathDelim + 'a' + PathDelim + 'y.txt');
  CreateTempFile('cache' + PathDelim + 'keep.txt');
  Expect<Boolean>(RemoveHostTreeBeneath(FTempDir + PathDelim + 'cache', 'a',
    Error)).ToBe(True);
  Expect<string>(Error).ToBe('');
  Expect<Boolean>(DirectoryExists(FTempDir + PathDelim + 'cache' + PathDelim +
    'a')).ToBe(False);
  Expect<Boolean>(FileExists(FTempDir + PathDelim + 'cache' + PathDelim +
    'keep.txt')).ToBe(True);
  { Nothing to remove is success. }
  Expect<Boolean>(RemoveHostTreeBeneath(FTempDir + PathDelim + 'cache',
    'missing' + PathDelim + 'deeper', Error)).ToBe(True);
  Expect<Boolean>(RemoveHostTreeBeneath(FTempDir + PathDelim + 'cache',
    '..' + PathDelim + 'cache', Error)).ToBe(False);
  Expect<Boolean>(RemoveHostTreeBeneath(FTempDir + PathDelim + 'cache', '',
    Error)).ToBe(False);
end;

{ `a\..` names the root itself; removing it would delete everything. }
procedure TFileUtilsTests.TestRemoveHostTreeBeneathRefusesALastDotDot;
var
  Error: string;
begin
  CreateTempFile('cache' + PathDelim + 'a' + PathDelim + 'x.txt');
  Expect<Boolean>(RemoveHostTreeBeneath(FTempDir + PathDelim + 'cache',
    'a' + PathDelim + '..', Error)).ToBe(False);
  Expect<Boolean>(RemoveHostTreeBeneath(FTempDir + PathDelim + 'cache',
    'a' + PathDelim + '.', Error)).ToBe(False);
  Expect<Boolean>(FileExists(FTempDir + PathDelim + 'cache' + PathDelim +
    'a' + PathDelim + 'x.txt')).ToBe(True);
end;

procedure TFileUtilsTests.TestRemoveHostTreeBeneathRemovesJunctionsItself;
{$IFDEF MSWINDOWS}
var
  Error, Outside: string;
begin
  CreateTempFile('outside' + PathDelim + 'secret.txt');
  CreateTempFile('cache' + PathDelim + 'pkg' + PathDelim + 'file.txt');
  Outside := FTempDir + PathDelim + 'outside';
  { A junction inside the tree, and one on the way to it. }
  Expect<Integer>(ExecuteProcess(GetEnvironmentVariable('ComSpec'),
    '/c mklink /J "' + FTempDir + PathDelim + 'cache' + PathDelim + 'pkg' +
    PathDelim + 'link" "' + Outside + '" >NUL')).ToBe(0);
  Expect<Integer>(ExecuteProcess(GetEnvironmentVariable('ComSpec'),
    '/c mklink /J "' + FTempDir + PathDelim + 'cache' + PathDelim + 'hop" "' +
    Outside + '" >NUL')).ToBe(0);
  Expect<Boolean>(RemoveHostTreeBeneath(FTempDir + PathDelim + 'cache',
    'hop' + PathDelim + 'secret.txt', Error)).ToBe(False);
  Expect<Boolean>(FileExists(Outside + PathDelim + 'secret.txt')).ToBe(True);
  Expect<Boolean>(RemoveHostTreeBeneath(FTempDir + PathDelim + 'cache', 'pkg',
    Error)).ToBe(True);
  Expect<string>(Error).ToBe('');
  Expect<Boolean>(FileExists(Outside + PathDelim + 'secret.txt')).ToBe(True);
  Expect<Boolean>(DirectoryExists(FTempDir + PathDelim + 'cache' + PathDelim +
    'pkg')).ToBe(False);
  { The junction removed as itself too. }
  Expect<Boolean>(RemoveHostTreeBeneath(FTempDir + PathDelim + 'cache', 'hop',
    Error)).ToBe(True);
  Expect<Boolean>(FileExists(Outside + PathDelim + 'secret.txt')).ToBe(True);
end;
{$ELSE}
begin
end;
{$ENDIF}

procedure TFileUtilsTests.TestRemoveHostTreeBeneathDoesNotFollowLinks;
{$IFDEF UNIX}
var
  Error, Outside: string;
begin
  CreateTempFile('outside' + PathDelim + 'secret.txt');
  CreateTempFile('cache' + PathDelim + 'pkg' + PathDelim + 'file.txt');
  Outside := FTempDir + PathDelim + 'outside';
  { A link inside the tree, and one on the way to it. }
  Expect<Integer>(fpSymlink(PAnsiChar(AnsiString(Outside)),
    PAnsiChar(AnsiString(FTempDir + PathDelim + 'cache' + PathDelim + 'pkg' +
    PathDelim + 'link')))).ToBe(0);
  Expect<Integer>(fpSymlink(PAnsiChar(AnsiString(Outside)),
    PAnsiChar(AnsiString(FTempDir + PathDelim + 'cache' + PathDelim +
    'hop')))).ToBe(0);
  Expect<Boolean>(RemoveHostTreeBeneath(FTempDir + PathDelim + 'cache',
    'hop' + PathDelim + 'secret.txt', Error)).ToBe(False);
  Expect<Boolean>(FileExists(Outside + PathDelim + 'secret.txt')).ToBe(True);
  Expect<Boolean>(RemoveHostTreeBeneath(FTempDir + PathDelim + 'cache', 'pkg',
    Error)).ToBe(True);
  Expect<Boolean>(FileExists(Outside + PathDelim + 'secret.txt')).ToBe(True);
  Expect<Boolean>(DirectoryExists(FTempDir + PathDelim + 'cache' + PathDelim +
    'pkg')).ToBe(False);
  { A root that is a link is refused. }
  Expect<Boolean>(RemoveHostTreeBeneath(FTempDir + PathDelim + 'cache' +
    PathDelim + 'hop', 'secret.txt', Error)).ToBe(False);
  Expect<Boolean>(FileExists(Outside + PathDelim + 'secret.txt')).ToBe(True);
end;
{$ELSE}
begin
end;
{$ENDIF}

procedure TFileUtilsTests.TestTryHostFileMode;
{$IFDEF UNIX}
var
  Mode: Cardinal;
begin
  CreateTempFile('mode.txt');
  fpChmod(PAnsiChar(AnsiString(FTempDir + PathDelim + 'mode.txt')), &640);
  Expect<Boolean>(TryHostFileMode(FTempDir + PathDelim + 'mode.txt', Mode))
    .ToBe(True);
  Expect<Integer>(Mode).ToBe(&640);
  Expect<Boolean>(TryHostFileMode(FTempDir + PathDelim + 'missing', Mode))
    .ToBe(False);
end;
{$ELSE}
begin
end;
{$ENDIF}

{ A run reads the trust store while another process's --trust replaces it.
  The reader opens it the way ReadSharedHostFileBytes does, sharing read,
  write, and delete, and the replace must still rename over it; a second
  shared reader must still open it meanwhile. }
procedure TFileUtilsTests.TestReplaceWhileASharedReaderHoldsTheFile;
{$IFDEF MSWINDOWS}
var
  Target, Error: string;
  Reader: THandle;
  Bytes: TBytes;
begin
  Target := FTempDir + PathDelim + 'store.json';
  Expect<Boolean>(ReplaceHostFile(Target, Target + '.tmp',
    TEncoding.UTF8.GetBytes('old'), Error)).ToBe(True);
  Reader := CreateFileW(PWideChar(UnicodeString(Target)), GENERIC_READ,
    FILE_SHARE_READ or FILE_SHARE_WRITE or FILE_SHARE_DELETE, nil,
    OPEN_EXISTING, FILE_ATTRIBUTE_NORMAL, 0);
  Expect<Boolean>(Reader <> INVALID_HANDLE_VALUE).ToBe(True);
  try
    Expect<Integer>(Length(ReadSharedHostFileBytes(Target))).ToBe(3);
    Expect<Boolean>(ReplaceHostFile(Target, Target + '.tmp',
      TEncoding.UTF8.GetBytes('newer'), Error)).ToBe(True);
    Expect<string>(Error).ToBe('');
  finally
    CloseHandle(Reader);
  end;
  Bytes := ReadSharedHostFileBytes(Target);
  Expect<Integer>(Length(Bytes)).ToBe(5);
  Expect<Integer>(Bytes[0]).ToBe(Ord('n'));
end;
{$ELSE}
begin
end;
{$ENDIF}

procedure TFileUtilsTests.TestReplaceHostFileCreatesWithPermissions;
{$IFDEF UNIX}
const
  PRIVATE_FILE = &600;
  PERMISSION_BITS = &777;
var
  Target, Error: string;
  Info: Stat;
  PreviousMask: TMode;
begin
  Target := FTempDir + PathDelim + 'private.json';
  { With no umask, a 0666 temporary would be world-readable until renamed;
    the mode given is applied at creation instead. }
  PreviousMask := fpUmask(0);
  try
    Expect<Boolean>(ReplaceHostFile(Target, Target + '.tmp',
      TBytes.Create(Ord('x')), PRIVATE_FILE, Error)).ToBe(True);
  finally
    fpUmask(PreviousMask);
  end;
  Expect<Integer>(FpStat(Target, Info)).ToBe(0);
  Expect<Integer>(Info.st_mode and PERMISSION_BITS).ToBe(PRIVATE_FILE);
end;
{$ELSE}
begin
end;
{$ENDIF}

procedure TFileUtilsTests.TestForceHostDirectoriesCreatesEveryLevel;
var
  Leaf: string;
begin
  Leaf := FTempDir + PathDelim + 'a' + PathDelim + 'b' + PathDelim + 'c';
  Expect<Boolean>(ForceHostDirectories(Leaf)).ToBe(True);
  Expect<Boolean>(DirectoryExists(Leaf)).ToBe(True);
  Expect<Boolean>(ForceHostDirectories(Leaf)).ToBe(True);
end;

{ ExtractFileDir('a.test.js') is '', where SysUtils.ForceDirectories raises
  "Cannot create empty directory"; the runner's write beside a test file
  given by a bare name goes through this call. }
procedure TFileUtilsTests.TestForceHostDirectoriesAcceptsAnEmptyName;
begin
  Expect<Boolean>(ForceHostDirectories(ExtractFileDir('a.test.js'))).ToBe(True);
end;

procedure TFileUtilsTests.TestForceHostDirectoriesRefusesAFileInThePath;
var
  Leaf: string;
begin
  CreateTempFile('occupied');
  Leaf := FTempDir + PathDelim + 'occupied' + PathDelim + 'below';
  Expect<Boolean>(ForceHostDirectories(Leaf)).ToBe(False);
  Expect<Boolean>(DirectoryExists(Leaf)).ToBe(False);
end;

{ Forked test262 workers each create the directory for their own profile
  under parents that do not exist yet. SysUtils.ForceDirectories gives up in
  the worker that loses the race for a shared parent, leaving that worker's
  leaf uncreated; with eight workers that happens in several percent of the
  calls, so forty rounds would not pass by chance. }
procedure TFileUtilsTests.TestForceHostDirectoriesSurvivesConcurrentCreators;
{$IFDEF UNIX}
const
  ROUNDS = 40;
  WORKERS = 8;
var
  Base, Leaf: string;
  Failures, Round, Status, Worker: Integer;
  Pid: TPid;
begin
  Failures := 0;
  for Round := 1 to ROUNDS do
  begin
    Base := FTempDir + PathDelim + 'round' + IntToStr(Round) + PathDelim +
      'shared' + PathDelim + 'parent';
    for Worker := 1 to WORKERS do
    begin
      Pid := fpFork;
      if Pid = 0 then
      begin
        Leaf := Base + PathDelim + 'leaf' + IntToStr(Worker);
        if ForceHostDirectories(Leaf) and DirectoryExists(Leaf) then
          fpExit(0);
        fpExit(1);
      end;
      if Pid < 0 then
        Inc(Failures);
    end;
    for Worker := 1 to WORKERS do
      if (fpWaitPid(-1, @Status, 0) > 0) and
         ((not wifexited(Status)) or (wexitStatus(Status) <> 0)) then
        Inc(Failures);
  end;
  Expect<Integer>(Failures).ToBe(0);
end;
{$ELSE}
begin
end;
{$ENDIF}

procedure TFileUtilsTests.TestHostPathIsWellFormed;
const
  LATIN_SMALL_E_ACUTE = Char($00E9);
  HIGH_SURROGATE = Char($D800);
  LOW_SURROGATE = Char($DC00);
begin
  Expect<Boolean>(HostPathIsWellFormed('./lib-e.dylib')).ToBe(True);
  Expect<Boolean>(HostPathIsWellFormed('./dir-' + LATIN_SMALL_E_ACUTE + '/lib-e.dylib')).ToBe(True);
  Expect<Boolean>(HostPathIsWellFormed('./lib-' + HIGH_SURROGATE + LOW_SURROGATE + '.dylib')).ToBe(True);
  Expect<Boolean>(HostPathIsWellFormed('./lib-e.dylib' + #0 + 'ignored')).ToBe(False);
  Expect<Boolean>(HostPathIsWellFormed('./lib-' + HIGH_SURROGATE + 'e.dylib')).ToBe(False);
  Expect<Boolean>(HostPathIsWellFormed('./lib-' + LOW_SURROGATE + 'e.dylib')).ToBe(False);
  Expect<Boolean>(HostPathIsWellFormed('./lib-' + LOW_SURROGATE + HIGH_SURROGATE + 'e.dylib')).ToBe(False);
end;

procedure TFileUtilsTests.TestHostPathSurvivesEncoding;
const
  HIGH_SURROGATE = Char($D800);
  LOW_SURROGATE = Char($DC00);
begin
  Expect<Boolean>(HostPathSurvivesEncoding('./lib-e.dylib')).ToBe(True);
  Expect<Boolean>(HostPathSurvivesEncoding('./lib-e.dylib' + #0 + 'ignored')).ToBe(False);
  Expect<Boolean>(HostPathSurvivesEncoding('./lib-' + HIGH_SURROGATE + 'e.dylib')).ToBe(False);
  Expect<Boolean>(HostPathSurvivesEncoding('./lib-' + LOW_SURROGATE + 'e.dylib')).ToBe(False);
  Expect<Boolean>(HostPathSurvivesEncoding('./lib-' + LOW_SURROGATE + HIGH_SURROGATE + 'e.dylib')).ToBe(False);
end;

procedure TFileUtilsTests.TestHostPathSurvivesEncodingOfNonASCIIPaths;
const
  PLAIN = './lib-e.dylib';
  LATIN_SMALL_E_ACUTE = Char($00E9);
  LATIN_CAPITAL_A_TILDE = Char($00C3);
  COPYRIGHT_SIGN = Char($00A9);
  EURO_SIGN = Char($20AC);
{$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
  CP_LATIN1 = 28591;
  CP_LATIN9 = 28605;
  SINGLE_BYTE_CODE_PAGES: array[0..2] of TSystemCodePage =
    (CP_ASCII, CP_LATIN1, CP_LATIN9);
var
  Accented, BytesOfAccented, Euro: string;
  Saved: TSystemCodePage;
  CodePage: TSystemCodePage;
begin
  Accented := './dir-' + LATIN_SMALL_E_ACUTE + '/lib-e.dylib';
  { Under Latin-1 these two characters are the bytes C3 A9, which UTF-8 reads
    as U+00E9: lossless in that code page, and another name to the judge. }
  BytesOfAccented := './dir-' + LATIN_CAPITAL_A_TILDE + COPYRIGHT_SIGN +
    '/lib-e.dylib';
  Euro := './dir-' + EURO_SIGN + '/lib-e.dylib';
  Saved := DefaultFileSystemCodePage;
  try
    DefaultFileSystemCodePage := CP_UTF8;
    Expect<Boolean>(HostPathSurvivesEncoding(PLAIN)).ToBe(True);
    Expect<Boolean>(HostPathSurvivesEncoding(Accented)).ToBe(True);
    Expect<Boolean>(HostPathSurvivesEncoding(BytesOfAccented)).ToBe(True);
    Expect<Boolean>(HostPathSurvivesEncoding(Euro)).ToBe(True);
    for CodePage in SINGLE_BYTE_CODE_PAGES do
    begin
      DefaultFileSystemCodePage := CodePage;
      Expect<Boolean>(HostPathSurvivesEncoding(PLAIN)).ToBe(True);
      Expect<Boolean>(HostPathSurvivesEncoding(Accented)).ToBe(False);
      Expect<Boolean>(HostPathSurvivesEncoding(BytesOfAccented)).ToBe(False);
      Expect<Boolean>(HostPathSurvivesEncoding(Euro)).ToBe(False);
    end;
  finally
    DefaultFileSystemCodePage := Saved;
  end;
end;
{$ELSE}
begin
  { No conversion through the locale's code page on this host: a well-formed
    path is all that is asked. }
  Expect<Boolean>(HostPathSurvivesEncoding(PLAIN)).ToBe(True);
  Expect<Boolean>(HostPathSurvivesEncoding('./dir-' + LATIN_SMALL_E_ACUTE +
    '/lib-e.dylib')).ToBe(True);
  Expect<Boolean>(HostPathSurvivesEncoding('./dir-' + LATIN_CAPITAL_A_TILDE +
    COPYRIGHT_SIGN + '/lib-e.dylib')).ToBe(True);
  Expect<Boolean>(HostPathSurvivesEncoding('./dir-' + EURO_SIGN +
    '/lib-e.dylib')).ToBe(True);
end;
{$IFEND}

procedure TFileUtilsTests.TestHostPathSurvivesCodePage;
const
  LATIN_SMALL_E_ACUTE = Char($00E9);
  LATIN_SMALL_L_STROKE = Char($0142);
  EURO_SIGN = Char($20AC);
  GRINNING_FACE = Char($D83D) + Char($DE00);
  HIGH_SURROGATE = Char($D800);
  LOW_SURROGATE = Char($DC00);
{$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
  CP_LATIN1 = 28591;
  CP_LATIN9 = 28605;
var
  Saved: TSystemCodePage;
begin
  Saved := DefaultFileSystemCodePage;
  try
    DefaultFileSystemCodePage := CP_UTF8;
    Expect<Boolean>(HostPathSurvivesCodePage('dir/plain.txt')).ToBe(True);
    Expect<Boolean>(HostPathSurvivesCodePage(LATIN_SMALL_E_ACUTE + EURO_SIGN +
      GRINNING_FACE)).ToBe(True);
    Expect<Boolean>(HostPathSurvivesCodePage('a' + HIGH_SURROGATE)).ToBe(False);
    Expect<Boolean>(HostPathSurvivesCodePage(LOW_SURROGATE + 'a')).ToBe(False);
    Expect<Boolean>(HostPathSurvivesCodePage('a' + #0 + 'b')).ToBe(False);

    DefaultFileSystemCodePage := CP_ASCII;
    Expect<Boolean>(HostPathSurvivesCodePage('dir/plain?.txt')).ToBe(True);
    Expect<Boolean>(HostPathSurvivesCodePage(LATIN_SMALL_E_ACUTE)).ToBe(False);
    Expect<Boolean>(HostPathSurvivesCodePage(GRINNING_FACE)).ToBe(False);
    Expect<Boolean>(HostPathSurvivesCodePage(HIGH_SURROGATE)).ToBe(False);

    DefaultFileSystemCodePage := CP_LATIN1;
    Expect<Boolean>(HostPathSurvivesCodePage(LATIN_SMALL_E_ACUTE)).ToBe(True);
    Expect<Boolean>(HostPathSurvivesCodePage(EURO_SIGN)).ToBe(False);
    Expect<Boolean>(HostPathSurvivesCodePage(HIGH_SURROGATE)).ToBe(False);

    DefaultFileSystemCodePage := CP_LATIN9;
    Expect<Boolean>(HostPathSurvivesCodePage(EURO_SIGN)).ToBe(True);
    Expect<Boolean>(HostPathSurvivesCodePage(LATIN_SMALL_L_STROKE)).ToBe(False);
  finally
    DefaultFileSystemCodePage := Saved;
  end;
end;
{$ELSE}
begin
  { No conversion through the locale's code page on this host: a well-formed
    path is all that is asked. }
  Expect<Boolean>(HostPathSurvivesCodePage(LATIN_SMALL_E_ACUTE + EURO_SIGN +
    LATIN_SMALL_L_STROKE + GRINNING_FACE)).ToBe(True);
  Expect<Boolean>(HostPathSurvivesCodePage('a' + HIGH_SURROGATE)).ToBe(False);
  Expect<Boolean>(HostPathSurvivesCodePage(LOW_SURROGATE + 'a')).ToBe(False);
end;
{$ENDIF}

procedure TFileUtilsTests.TestHostPathRefusal;
const
  PLAIN = './lib-e.dylib';
  RESOLVED = '/tmp/lib-e.dylib';
  HIGH_SURROGATE = Char($D800);
  LATIN_SMALL_E_ACUTE = Char($00E9);
  MALFORMED = 'the path has an embedded NUL or an unpaired surrogate';
{$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
  NOT_IN_ENCODING = 'the host would be sent other bytes for the path than ' +
    'its UTF-8';
{$IFEND}
var
  Accented: string;
{$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
  Saved: TSystemCodePage;
{$IFEND}
begin
  Expect<string>(HostPathRefusal(PLAIN, RESOLVED)).ToBe('');
  Expect<string>(HostPathRefusal(PLAIN + #0 + 'ignored', RESOLVED)).ToBe(
    MALFORMED);
  Expect<string>(HostPathRefusal('./lib-' + HIGH_SURROGATE + 'e.dylib',
    RESOLVED)).ToBe(MALFORMED);
  Expect<string>(HostPathRefusal(PLAIN, '/tmp/' + HIGH_SURROGATE +
    '/lib-e.dylib')).ToBe(MALFORMED);
  { The path as written is plain: a link or the working directory brought
    the accent into the resolved one. }
  Accented := '/tmp/dir-' + LATIN_SMALL_E_ACUTE + '/lib-e.dylib';
  {$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
  Saved := DefaultFileSystemCodePage;
  try
    DefaultFileSystemCodePage := CP_UTF8;
    Expect<string>(HostPathRefusal(PLAIN, Accented)).ToBe('');
    DefaultFileSystemCodePage := CP_ASCII;
    Expect<string>(HostPathRefusal(PLAIN, Accented)).ToBe(NOT_IN_ENCODING);
  finally
    DefaultFileSystemCodePage := Saved;
  end;
  {$ELSE}
  Expect<string>(HostPathRefusal(PLAIN, Accented)).ToBe('');
  {$IFEND}
end;

procedure TFileUtilsTests.TestHostPathCodePageRefusal;
const
  PLAIN = './out.log';
  RESOLVED = '/tmp/out.log';
  HIGH_SURROGATE = Char($D800);
  LATIN_SMALL_E_ACUTE = Char($00E9);
  EURO_SIGN = Char($20AC);
  NOT_IN_CODE_PAGE = 'the path has a character that the file-system code ' +
    'page cannot spell';
{$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
  CP_LATIN1 = 28591;
  CP_LATIN9 = 28605;
{$IFEND}
var
  Accented, Euro: string;
{$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
  Saved: TSystemCodePage;
{$IFEND}
begin
  Expect<string>(HostPathCodePageRefusal(PLAIN, RESOLVED)).ToBe('');
  Expect<string>(HostPathCodePageRefusal(PLAIN + #0 + 'x', RESOLVED)).ToBe(
    HOST_PATH_MALFORMED_REASON);
  Expect<string>(HostPathCodePageRefusal('./pwn-' + HIGH_SURROGATE + '.log',
    RESOLVED)).ToBe(HOST_PATH_MALFORMED_REASON);
  Expect<string>(HostPathCodePageRefusal(PLAIN, '/tmp/pwn-' + HIGH_SURROGATE +
    '.log')).ToBe(HOST_PATH_MALFORMED_REASON);
  Accented := '/tmp/caf' + LATIN_SMALL_E_ACUTE + '.log';
  Euro := '/tmp/' + EURO_SIGN + '.log';
  {$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
  Saved := DefaultFileSystemCodePage;
  try
    DefaultFileSystemCodePage := CP_UTF8;
    Expect<string>(HostPathCodePageRefusal(PLAIN, Accented)).ToBe('');
    Expect<string>(HostPathCodePageRefusal(PLAIN, Euro)).ToBe('');
    DefaultFileSystemCodePage := CP_ASCII;
    Expect<string>(HostPathCodePageRefusal(PLAIN, Accented)).ToBe(
      NOT_IN_CODE_PAGE);
    DefaultFileSystemCodePage := CP_LATIN1;
    Expect<string>(HostPathCodePageRefusal(PLAIN, Accented)).ToBe('');
    Expect<string>(HostPathCodePageRefusal(PLAIN, Euro)).ToBe(NOT_IN_CODE_PAGE);
    DefaultFileSystemCodePage := CP_LATIN9;
    Expect<string>(HostPathCodePageRefusal(PLAIN, Euro)).ToBe('');
  finally
    DefaultFileSystemCodePage := Saved;
  end;
  {$ELSE}
  Expect<string>(HostPathCodePageRefusal(PLAIN, Accented)).ToBe('');
  Expect<string>(HostPathCodePageRefusal(PLAIN, Euro)).ToBe('');
  {$IFEND}
end;

procedure TFileUtilsTests.TestBeneathHelpersRefuseLoneSurrogates;
const
  HIGH_SURROGATE = Char($D800);
var
  Identity, ResolvedIdentity: THostDirectoryIdentity;
  Error, BadPath: string;
  Bytes: TBytes;
begin
  Expect<Boolean>(TryHostDirectoryIdentity(FTempDir, Identity)).ToBe(True);
  BadPath := '.' + HIGH_SURROGATE + './outside/pwn.json';
  Bytes := TEncoding.UTF8.GetBytes('data');
  Expect<Boolean>(ReplaceHostFileBeneath(FTempDir, Identity, BadPath, '.tmp',
    Bytes, Error)).ToBe(False);
  Expect<string>(Error).ToBe(HOST_PATH_MALFORMED_REASON);
  Expect<Boolean>(TryHostDirectoryIdentityBeneath(FTempDir, Identity, BadPath,
    ResolvedIdentity, Error)).ToBe(False);
  Expect<string>(Error).ToBe(HOST_PATH_MALFORMED_REASON);
  Expect<Boolean>(RemoveHostTreeBeneath(FTempDir, BadPath, Error)).ToBe(False);
  Expect<string>(Error).ToBe(HOST_PATH_MALFORMED_REASON);
end;

procedure TFileUtilsTests.TestHostPathFromUTF8Bytes;
const
  LATIN_SMALL_E_ACUTE = Char($00E9);

  { '/tmp/dir-' + ABytes + '/lib-e.so', byte for byte. }
  function PathWith(const ABytes: array of Byte): RawByteString;
  const
    HEAD: AnsiString = '/tmp/dir-';
    TAIL: AnsiString = '/lib-e.so';
  var
    Index: Integer;
  begin
    Result := '';
    SetLength(Result, Length(HEAD) + Length(ABytes) + Length(TAIL));
    Move(HEAD[1], Result[1], Length(HEAD));
    for Index := 0 to High(ABytes) do
      Result[Length(HEAD) + 1 + Index] := AnsiChar(ABytes[Index]);
    Move(TAIL[1], Result[Length(HEAD) + Length(ABytes) + 1], Length(TAIL));
  end;

begin
  Expect<string>(HostPathFromUTF8Bytes(PathWith([Ord('e')]))).ToBe(
    '/tmp/dir-e/lib-e.so');
  Expect<string>(HostPathFromUTF8Bytes(PathWith([$C3, $A9]))).ToBe(
    '/tmp/dir-' + LATIN_SMALL_E_ACUTE + '/lib-e.so');
  { The one byte E9 is that letter in Latin-1 and is not UTF-8. }
  Expect<string>(HostPathFromUTF8Bytes(PathWith([$E9]))).ToBe('');
  Expect<string>(HostPathFromUTF8Bytes(PathWith([$C3]))).ToBe('');
  { An encoded surrogate is not well-formed UTF-8 either. }
  Expect<string>(HostPathFromUTF8Bytes(PathWith([$ED, $A0, $80]))).ToBe('');
  Expect<string>(HostPathFromUTF8Bytes('')).ToBe('');
end;

procedure TFileUtilsTests.TestHostRealPathFromBytes;
const
  LATIN_SMALL_E_ACUTE = Char($00E9);

  function BytesOf(const AValues: array of Byte): TBytes;
  var
    Index: Integer;
  begin
    Result := nil;
    SetLength(Result, Length(AValues));
    for Index := 0 to High(AValues) do
      Result[Index] := AValues[Index];
  end;

  { '/d-' + ABytes, byte for byte. }
  function PathWith(const ABytes: array of Byte): TBytes;
  var
    Index: Integer;
  begin
    Result := BytesOf([Ord('/'), Ord('d'), Ord('-')]);
    SetLength(Result, 3 + Length(ABytes));
    for Index := 0 to High(ABytes) do
      Result[3 + Index] := ABytes[Index];
  end;

  procedure ExpectUnrepresentable(const ABytes: TBytes);
  var
    RealPath: string;
  begin
    Expect<Integer>(Ord(HostRealPathFromBytes(ABytes, RealPath))).ToBe(
      Ord(hrpUnrepresentable));
    Expect<string>(RealPath).ToBe('');
  end;

var
  RealPath: string;
begin
  Expect<Integer>(Ord(HostRealPathFromBytes(PathWith([Ord('e')]),
    RealPath))).ToBe(Ord(hrpResolved));
  Expect<string>(RealPath).ToBe('/d-e');
  Expect<Integer>(Ord(HostRealPathFromBytes(PathWith([$C3, $A9]),
    RealPath))).ToBe(Ord(hrpResolved));
  Expect<string>(RealPath).ToBe('/d-' + LATIN_SMALL_E_ACUTE);
  { The host answered, so the path exists; the answer has no text form. The
    lone byte E9 is that letter in Latin-1 and is not UTF-8. }
  ExpectUnrepresentable(PathWith([$E9]));
  { An overlong form of '/'. }
  ExpectUnrepresentable(PathWith([$C0, $AF]));
  { A two-byte sequence cut after its lead byte. }
  ExpectUnrepresentable(PathWith([$C3]));
  { An encoded surrogate. }
  ExpectUnrepresentable(PathWith([$ED, $A0, $80]));
  { realpath always names at least the root; an empty answer is no path. }
  ExpectUnrepresentable(nil);
end;

procedure TFileUtilsTests.TestHostRealPathKindOfError;
begin
  {$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
  Expect<Integer>(Ord(HostRealPathKindOfError(ESysENOENT))).ToBe(
    Ord(hrpMissing));
  Expect<Integer>(Ord(HostRealPathKindOfError(ESysENOTDIR))).ToBe(
    Ord(hrpMissing));
  Expect<Integer>(Ord(HostRealPathKindOfError(ESysEACCES))).ToBe(
    Ord(hrpUnresolved));
  Expect<Integer>(Ord(HostRealPathKindOfError(ESysELOOP))).ToBe(
    Ord(hrpUnresolved));
  Expect<Integer>(Ord(HostRealPathKindOfError(ESysENAMETOOLONG))).ToBe(
    Ord(hrpTooLong));
  Expect<Integer>(Ord(HostRealPathKindOfError(ESysEIO))).ToBe(
    Ord(hrpUnresolved));
  {$ELSE}
  Expect<Boolean>(True).ToBe(True);
  {$IFEND}
end;

procedure TFileUtilsTests.TestHostRealPathIsUnknown;
begin
  Expect<Boolean>(HostRealPathIsUnknown(hrpUnrepresentable)).ToBe(True);
  Expect<Boolean>(HostRealPathIsUnknown(hrpUnresolved)).ToBe(True);
  Expect<Boolean>(HostRealPathIsUnknown(hrpTooLong)).ToBe(True);
  { These three let a caller fall back to the spelling or use the answer. }
  Expect<Boolean>(HostRealPathIsUnknown(hrpResolved)).ToBe(False);
  Expect<Boolean>(HostRealPathIsUnknown(hrpMissing)).ToBe(False);
  Expect<Boolean>(HostRealPathIsUnknown(hrpUnavailable)).ToBe(False);
end;

procedure TFileUtilsTests.TestResolveHostRealPathTellsMissingFromPresent;
var
  RealPath, Again: string;
begin
  CreateTempFile('present.txt');
  Expect<Integer>(Ord(ResolveHostRealPath(FTempDir + PathDelim +
    'present.txt', RealPath))).ToBe(Ord(hrpResolved));
  { The text names the file, and is a real path already: asked again, the
    host gives it back. }
  Expect<string>(ExtractFileName(RealPath)).ToBe('present.txt');
  Expect<Integer>(Ord(ResolveHostRealPath(RealPath, Again))).ToBe(
    Ord(hrpResolved));
  Expect<string>(Again).ToBe(RealPath);
  Expect<Integer>(Ord(ResolveHostRealPath(FTempDir + PathDelim +
    'absent.txt', RealPath))).ToBe(Ord(hrpMissing));
  Expect<string>(RealPath).ToBe('');
  Expect<Integer>(Ord(ResolveHostRealPath('', RealPath))).ToBe(
    Ord(hrpMissing));
  {$IFDEF UNIX}
  { A name below a regular file (ENOTDIR) has nothing behind it either. }
  Expect<Integer>(Ord(ResolveHostRealPath(FTempDir + PathDelim +
    'present.txt' + PathDelim + 'below', RealPath))).ToBe(Ord(hrpMissing));
  {$ENDIF}
end;

procedure TFileUtilsTests.TestResolveHostRealPathOfALinkLoopIsUnresolved;
{$IFDEF UNIX}
var
  LinkPath, RealPath: string;
{$ENDIF}
begin
  {$IFDEF UNIX}
  { A link to itself: realpath fails with ELOOP, which is no answer about
    whether anything is there. }
  LinkPath := FTempDir + PathDelim + 'loop';
  Expect<Boolean>(fpSymlink(PAnsiChar(AnsiString(LinkPath)),
    PAnsiChar(AnsiString(LinkPath))) = 0).ToBe(True);
  try
    Expect<Integer>(Ord(ResolveHostRealPath(LinkPath, RealPath))).ToBe(
      Ord(hrpUnresolved));
    Expect<string>(RealPath).ToBe('');
    Expect<Integer>(Ord(ResolveHostRealPath(LinkPath + PathDelim + 'new.txt',
      RealPath))).ToBe(Ord(hrpUnresolved));
    Expect<string>(CanonicalHostPath(LinkPath)).ToBe('');
  finally
    { The teardown lists the directory through a stat, which fails on a
      link to itself, so it would leave the link and its directory behind. }
    fpUnlink(PAnsiChar(AnsiString(LinkPath)));
  end;
  {$ENDIF}
end;

{$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
const
  CODE_PAGE_LATIN1 = 28591;
  CODE_PAGE_LATIN9 = 28605;
  { é as UTF-8, as one ISO-8859-1 byte, and € as UTF-8 }
  E_ACUTE_UTF8: array[0..1] of Byte = ($C3, $A9);
  EURO_UTF8: array[0..2] of Byte = ($E2, $82, $AC);

{ Creates the file ADirectory/<ANameBytes>.txt, named by exactly those bytes
  whatever the code page, holding 'host'. False when the host refuses the
  name. }
function CreateTextFileNamedByBytes(const ADirectory: string;
  const ANameBytes: array of Byte): Boolean;
const
  EXTENSION: array[0..3] of Byte = (Ord('.'), Ord('t'), Ord('x'), Ord('t'));
var
  Name: array of Byte;
begin
  SetLength(Name, Length(ANameBytes) + Length(EXTENSION));
  if Length(ANameBytes) > 0 then
    Move(ANameBytes[0], Name[0], Length(ANameBytes));
  Move(EXTENSION[0], Name[Length(ANameBytes)], Length(EXTENSION));
  Result := CreateFileNamedByBytes(ADirectory, Name, 'host');
end;

{ The entries' names in code unit order, joined with '|'; a name with no
  text is marked so. }
function EntryNames(const AEntries: THostDirectoryEntries): string;
var
  Names: array of string;
  Swap: string;
  I, J: Integer;
begin
  SetLength(Names, Length(AEntries));
  for I := 0 to High(AEntries) do
    if AEntries[I].HasText then
      Names[I] := AEntries[I].Name
    else
      Names[I] := 'no text: ' + AEntries[I].Name;
  for I := 1 to High(Names) do
    for J := I downto 1 do
      if Names[J] < Names[J - 1] then
      begin
        Swap := Names[J];
        Names[J] := Names[J - 1];
        Names[J - 1] := Swap;
      end;
  Result := '';
  for I := 0 to High(Names) do
  begin
    if I > 0 then
      Result := Result + '|';
    Result := Result + Names[I];
  end;
end;
{$IFEND}

procedure TFileUtilsTests.TestListHostDirectoryReadsUTF8Names;
{$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
const
  CODE_PAGES: array[0..3] of TSystemCodePage = (CP_UTF8, CP_ASCII,
    CODE_PAGE_LATIN1, CODE_PAGE_LATIN9);
var
  Entries: THostDirectoryEntries;
  Saved: TProcessCodePages;
  I: Integer;
  Listed: Boolean;
begin
  Expect<Boolean>(CreateTextFileNamedByBytes(FTempDir, E_ACUTE_UTF8)).ToBe(True);
  Expect<Boolean>(CreateTextFileNamedByBytes(FTempDir, EURO_UTF8)).ToBe(True);
  CreateTempFile('plain.txt');
  { the listing reads UTF-8 whatever the file-system code page is, though no
    locale gives a process another since ADR 0340 }
  for I := 0 to High(CODE_PAGES) do
  begin
    Saved := UseProcessCodePage(CODE_PAGES[I]);
    try
      Listed := ListHostDirectory(FTempDir, Entries);
    finally
      RestoreProcessCodePages(Saved);
    end;
    Expect<Boolean>(Listed).ToBe(True);
    { under ISO-8859-1 FindFirst listed é as the two characters Ã© }
    Expect<string>(EntryNames(Entries)).ToBe('plain.txt|' + Char($00E9) +
      '.txt|' + Char($20AC) + '.txt');
  end;
  Expect<Boolean>(ListHostDirectory(FTempDir + PathDelim + 'missing',
    Entries)).ToBe(False);
end;
{$ELSE}
begin
end;
{$IFEND}

{ The text of the file AName in the held directory AHold, or why not. }
function HeldFileText(const AHold: THostDirectoryHold;
  const AName: string): string;
var
  Bytes: TBytes;
  Error: string;
begin
  case ReadRegularHostFileBytesBeneath(AHold, AName, Bytes, Error) of
    rhfRead:
      Result := TEncoding.UTF8.GetString(Bytes);
    rhfLink:
      Result := 'link: ' + Error;
    rhfNotRegularFile:
      Result := 'not regular: ' + Error;
  else
    Result := 'failed: ' + Error;
  end;
end;

procedure TFileUtilsTests.TestAHeldDirectoryIsReadWhateverTakesItsName;
var
  Hold, Child: THostDirectoryHold;
  Entries: THostDirectoryEntries;
  Error: string;
  Renamed: Boolean;
begin
  CreateTempFile('held' + PathDelim + 'sub' + PathDelim + 'inside.txt');
  WriteUTF8FileText(FTempDir + PathDelim + 'held' + PathDelim + 'sub' +
    PathDelim + 'inside.txt', 'inside');
  CreateTempDir('outside' + PathDelim + 'sub');
  WriteUTF8FileText(FTempDir + PathDelim + 'outside' + PathDelim +
    'secret.txt', 'outside');
  Expect<Integer>(Ord(OpenHostDirectory(FTempDir + PathDelim + 'held', Hold,
    Error))).ToBe(Ord(hdoOpened));
  try
    { Another directory takes the held one's name. On Windows the held
      directory cannot be renamed at all. }
    Renamed := RenameFile(FTempDir + PathDelim + 'held',
      FTempDir + PathDelim + 'held.real');
    {$IFDEF MSWINDOWS}
    Expect<Boolean>(Renamed).ToBe(False);
    {$ELSE}
    Expect<Boolean>(Renamed).ToBe(True);
    Expect<Boolean>(RenameFile(FTempDir + PathDelim + 'outside',
      FTempDir + PathDelim + 'held')).ToBe(True);
    {$ENDIF}
    Expect<Boolean>(ListHeldHostDirectory(Hold, Entries, Error)).ToBe(True);
    Expect<Integer>(Length(Entries)).ToBe(1);
    Expect<string>(Entries[0].Name).ToBe('sub');
    Expect<Integer>(Ord(Entries[0].Kind)).ToBe(Ord(hekDirectory));
    Expect<Integer>(Ord(OpenHostDirectoryBeneath(Hold, 'sub', Child,
      Error))).ToBe(Ord(hdoOpened));
    try
      Expect<string>(HeldFileText(Child, 'inside.txt')).ToBe('inside');
      Expect<Boolean>(ListHeldHostDirectory(Child, Entries, Error)).ToBe(True);
      Expect<Integer>(Length(Entries)).ToBe(1);
      Expect<string>(Entries[0].Name).ToBe('inside.txt');
      Expect<Integer>(Ord(Entries[0].Kind)).ToBe(Ord(hekRegularFile));
    finally
      CloseHostDirectory(Child);
    end;
    Expect<Integer>(Ord(OpenHostDirectoryBeneath(Hold, '..', Child,
      Error))).ToBe(Ord(hdoFailed));
    Expect<Integer>(Ord(OpenHostDirectoryBeneath(Hold,
      'sub' + PathDelim + '..', Child, Error))).ToBe(Ord(hdoFailed));
  finally
    CloseHostDirectory(Hold);
  end;
end;

{$IFDEF MSWINDOWS}
{ Makes ALink a directory junction to ATarget: unlike a symbolic link, a
  junction needs no elevated rights. }
function MakeJunction(const ALink, ATarget: string): Integer;
begin
  Result := ExecuteProcess(GetEnvironmentVariable('ComSpec'),
    '/c mklink /J "' + ALink + '" "' + ATarget + '" >NUL');
end;
{$ENDIF}

procedure TFileUtilsTests.TestAHeldDirectoryRefusesALinkBelowIt;
{$IF DEFINED(UNIX) OR DEFINED(MSWINDOWS)}
var
  Hold, Child: THostDirectoryHold;
  Entries: THostDirectoryEntries;
  Error: string;
  I: Integer;
{$IFEND}
begin
  {$IFDEF MSWINDOWS}
  { a directory junction only: a file link needs elevated rights }
  CreateTempDir('held');
  CreateTempDir('outside');
  WriteUTF8FileText(FTempDir + PathDelim + 'outside' + PathDelim +
    'secret.txt', 'outside');
  Expect<Integer>(MakeJunction(FTempDir + PathDelim + 'held' + PathDelim +
    'dir-link', FTempDir + PathDelim + 'outside')).ToBe(0);
  try
    Expect<Integer>(Ord(OpenHostDirectory(FTempDir + PathDelim + 'held' +
      PathDelim + 'dir-link', Hold, Error))).ToBe(Ord(hdoLink));
    Expect<Integer>(Ord(OpenHostDirectory(FTempDir + PathDelim + 'held',
      Hold, Error))).ToBe(Ord(hdoOpened));
    try
      Expect<Boolean>(ListHeldHostDirectory(Hold, Entries, Error)).ToBe(True);
      Expect<Integer>(Length(Entries)).ToBe(1);
      for I := 0 to High(Entries) do
        Expect<Integer>(Ord(Entries[I].Kind)).ToBe(Ord(hekLink));
      Expect<Integer>(Ord(OpenHostDirectoryBeneath(Hold, 'dir-link', Child,
        Error))).ToBe(Ord(hdoLink));
      Expect<string>(HeldFileText(Hold, 'dir-link')).ToBe(
        'link: a symbolic link');
    finally
      CloseHostDirectory(Hold);
    end;
  finally
    RemoveDir(FTempDir + PathDelim + 'held' + PathDelim + 'dir-link');
  end;
  Expect<Boolean>(FileExists(FTempDir + PathDelim + 'outside' + PathDelim +
    'secret.txt')).ToBe(True);
  {$ENDIF}
  {$IFDEF UNIX}
  CreateTempDir('held');
  CreateTempDir('outside');
  WriteUTF8FileText(FTempDir + PathDelim + 'outside' + PathDelim +
    'secret.txt', 'outside');
  Expect<Integer>(fpSymlink(PAnsiChar(AnsiString(FTempDir + PathDelim +
    'outside')), PAnsiChar(AnsiString(FTempDir + PathDelim + 'held' +
    PathDelim + 'dir-link')))).ToBe(0);
  Expect<Integer>(fpSymlink(PAnsiChar(AnsiString(FTempDir + PathDelim +
    'outside' + PathDelim + 'secret.txt')), PAnsiChar(AnsiString(FTempDir +
    PathDelim + 'held' + PathDelim + 'file-link')))).ToBe(0);
  { a link as the last name of the path the hold opens }
  Expect<Integer>(Ord(OpenHostDirectory(FTempDir + PathDelim + 'held' +
    PathDelim + 'dir-link', Hold, Error))).ToBe(Ord(hdoLink));
  Expect<Integer>(Ord(OpenHostDirectory(FTempDir + PathDelim + 'held',
    Hold, Error))).ToBe(Ord(hdoOpened));
  try
    Expect<Boolean>(ListHeldHostDirectory(Hold, Entries, Error)).ToBe(True);
    Expect<Integer>(Length(Entries)).ToBe(2);
    for I := 0 to High(Entries) do
      Expect<Integer>(Ord(Entries[I].Kind)).ToBe(Ord(hekLink));
    Expect<Integer>(Ord(OpenHostDirectoryBeneath(Hold, 'dir-link', Child,
      Error))).ToBe(Ord(hdoLink));
    Expect<string>(HeldFileText(Hold, 'file-link')).ToBe(
      'link: a symbolic link');
    Expect<string>(HeldFileText(Hold, 'dir-link')).ToBe(
      'link: a symbolic link');
  finally
    CloseHostDirectory(Hold);
  end;
  {$ENDIF}
end;

{ What a held directory's path reaches through a junction put in on the way
  is not in the held directory, so it is refused as a link, not read. The
  hold's path is pointed at a junction to another directory, as it would
  reach one if the held directory's contents were replaced. }
procedure TFileUtilsTests.TestAHeldDirectoryRefusesWhatItsPathReachesThroughAJunction;
{$IFDEF MSWINDOWS}
var
  Hold, Elsewhere, Child: THostDirectoryHold;
  Bytes: TBytes;
  Error: string;
begin
  CreateTempFile('held' + PathDelim + 'f.txt');
  CreateTempDir('held' + PathDelim + 'd');
  CreateTempFile('other' + PathDelim + 'f.txt');
  CreateTempDir('other' + PathDelim + 'd');
  Expect<Integer>(MakeJunction(FTempDir + PathDelim + 'hop',
    FTempDir + PathDelim + 'other')).ToBe(0);
  try
    Expect<Integer>(Ord(OpenHostDirectory(FTempDir + PathDelim + 'held',
      Hold, Error))).ToBe(Ord(hdoOpened));
    try
      { the held directory's own names are opened and read }
      Expect<Integer>(Ord(OpenHostDirectoryBeneath(Hold, 'd', Child,
        Error))).ToBe(Ord(hdoOpened));
      CloseHostDirectory(Child);
      Expect<Integer>(Ord(ReadRegularHostFileBytesBeneath(Hold, 'f.txt',
        Bytes, Error))).ToBe(Ord(rhfRead));
      { the same names reached through the junction are refused }
      Elsewhere := Hold;
      Elsewhere.Path := FTempDir + PathDelim + 'hop';
      Expect<Integer>(Ord(OpenHostDirectoryBeneath(Elsewhere, 'd', Child,
        Error))).ToBe(Ord(hdoLink));
      Expect<string>(Error).ToBe('a symbolic link');
      Expect<Integer>(Ord(ReadRegularHostFileBytesBeneath(Elsewhere, 'f.txt',
        Bytes, Error))).ToBe(Ord(rhfLink));
      Expect<Integer>(Length(Bytes)).ToBe(0);
    finally
      CloseHostDirectory(Hold);
    end;
  finally
    RemoveDir(FTempDir + PathDelim + 'hop');
  end;
end;
{$ELSE}
begin
end;
{$ENDIF}

procedure TFileUtilsTests.TestASpellingCacheAnswersOnlyNamesItHolds;
var
  Cache: THostSpellingCache;
begin
  Cache := THostSpellingCache.Create;
  try
    Expect<Boolean>(Cache.Holds(1, 2, 'a')).ToBe(False);
    Cache.Store(1, 2, ['b', 'a', 'README.md']);
    Expect<Boolean>(Cache.Holds(1, 2, 'a')).ToBe(True);
    Expect<Boolean>(Cache.Holds(1, 2, 'b')).ToBe(True);
    Expect<Boolean>(Cache.Holds(1, 2, 'README.md')).ToBe(True);
    { byte for byte: no other case, and only its own directory }
    Expect<Boolean>(Cache.Holds(1, 2, 'readme.md')).ToBe(False);
    Expect<Boolean>(Cache.Holds(1, 3, 'a')).ToBe(False);
    Expect<Boolean>(Cache.Holds(4, 2, 'a')).ToBe(False);
    { a name a write created, in a directory listed before }
    Cache.Add(1, 2, 'c');
    Expect<Boolean>(Cache.Holds(1, 2, 'c')).ToBe(True);
    Expect<Boolean>(Cache.Holds(1, 2, 'b')).ToBe(True);
    { and in one never listed, without answering its other names }
    Cache.Add(5, 6, 'c');
    Expect<Boolean>(Cache.Holds(5, 6, 'c')).ToBe(True);
    Expect<Boolean>(Cache.Holds(5, 6, 'd')).ToBe(False);
    { a new listing replaces the old one and keeps the names written }
    Cache.Store(1, 2, ['x']);
    Expect<Boolean>(Cache.Holds(1, 2, 'a')).ToBe(False);
    Expect<Boolean>(Cache.Holds(1, 2, 'x')).ToBe(True);
    Expect<Boolean>(Cache.Holds(1, 2, 'c')).ToBe(True);
    Cache.Store(5, 6, ['e']);
    Expect<Boolean>(Cache.Holds(5, 6, 'c')).ToBe(True);
    Expect<Boolean>(Cache.Holds(5, 6, 'e')).ToBe(True);
  finally
    Cache.Free;
  end;
end;

procedure TFileUtilsTests.TestAWriteThroughASpellingCacheListsAgainForANewName;
var
  Cache: THostSpellingCache;
  Identity: THostDirectoryIdentity;
  Error: string;
  Bytes: TBytes;
begin
  Bytes := TEncoding.UTF8.GetBytes('data');
  Expect<Boolean>(TryHostDirectoryIdentity(FTempDir, Identity)).ToBe(True);
  Cache := THostSpellingCache.Create;
  try
    { a.txt is on the host, so the first write finds it and lists the
      directory into the cache, which answers the second }
    WriteUTF8FileText(FTempDir + PathDelim + 'a.txt', 'host');
    Expect<Boolean>(ReplaceHostFileBeneath(FTempDir, Identity, 'a.txt', '.tmp',
      0, Cache, Bytes, Error)).ToBe(True);
    Expect<Boolean>(ReplaceHostFileBeneath(FTempDir, Identity, 'a.txt', '.tmp',
      0, Cache, Bytes, Error)).ToBe(True);
    { B.txt appears after that listing }
    WriteUTF8FileText(FTempDir + PathDelim + 'B.txt', 'host');
    Expect<Boolean>(ReplaceHostFileBeneath(FTempDir, Identity, 'b.txt', '.tmp',
      0, Cache, Bytes, Error)).ToBe(False);
    Expect<string>(Error).ToBe('the host directory already has B.txt, ' +
      'which its volume does not tell apart from b.txt');
    Expect<string>(ReadUTF8FileText(FTempDir + PathDelim + 'B.txt')).ToBe(
      'host');
  finally
    Cache.Free;
  end;
end;

procedure TFileUtilsTests.TestListHostDirectoryMarksANameThatIsNotUTF8;
{$IF DEFINED(UNIX) AND NOT DEFINED(LAKON) AND NOT DEFINED(DARWIN)}
const
  E_ACUTE_LATIN1: array[0..0] of Byte = ($E9);
var
  Entries: THostDirectoryEntries;
begin
  Expect<Boolean>(CreateTextFileNamedByBytes(FTempDir, E_ACUTE_LATIN1)).ToBe(True);
  Expect<Boolean>(CreateTextFileNamedByBytes(FTempDir, E_ACUTE_UTF8)).ToBe(True);
  Expect<Boolean>(ListHostDirectory(FTempDir, Entries)).ToBe(True);
  Expect<string>(EntryNames(Entries)).ToBe('no text: \xE9.txt|' +
    Char($00E9) + '.txt');
end;
{$ELSE}
begin
end;
{$IFEND}

{ APrefix's bytes followed by ATail, each byte copied in place: a
  concatenation of strings or AnsiChars can go through the string manager,
  which writes a byte that is not UTF-8 as '?' under some locales }
function RawBytes(const APrefix: RawByteString;
  const ATail: array of Byte): RawByteString;
var
  I: Integer;
begin
  SetLength(Result, Length(APrefix) + Length(ATail));
  if Length(APrefix) > 0 then
    Move(APrefix[1], Result[1], Length(APrefix));
  for I := 0 to High(ATail) do
    Result[Length(APrefix) + 1 + I] := AnsiChar(ATail[I]);
end;

procedure TFileUtilsTests.TestHostPathFromBytes;
var
  Path: string;
begin
  { C3 A9, the UTF-8 of U+00E9, whatever the locale (ADR 0340) }
  Expect<Boolean>(HostPathFromBytes(RawBytes('', [Ord('/'), Ord('d'), $C3, $A9]),
    Path)).ToBe(True);
  Expect<string>(Path).ToBe('/d' + Char($00E9));
  { E9, ISO-8859-1's byte for U+00E9, is not UTF-8: no text names it }
  Expect<Boolean>(HostPathFromBytes(RawBytes('', [Ord('/'), Ord('d'), $E9]),
    Path)).ToBe(False);
  Expect<string>(Path).ToBe('');
end;

procedure TFileUtilsTests.TestHostWorkingDirectoryProblem;
{$IF DEFINED(UNIX) AND NOT DEFINED(LAKON) AND NOT DEFINED(DARWIN)}
var
  Saved: string;
  Directory: RawByteString;
  Problem, Refusal: string;
begin
  Expect<string>(HostWorkingDirectoryProblem).ToBe('');
  Expect<string>(HostWorkingDirectoryRefusal).ToBe('');
  Saved := HostCurrentDirectory;
  Directory := RawBytes(UTF8Encode(FTempDir), [Ord('/'), Ord('c'), $E9]);
  Expect<Integer>(FpMkdir(PAnsiChar(Directory), &755)).ToBe(0);
  Expect<Integer>(FpChdir(PAnsiChar(Directory))).ToBe(0);
  try
    Problem := HostWorkingDirectoryProblem;
    Refusal := HostWorkingDirectoryRefusal;
  finally
    SetCurrentDir(Saved);
  end;
  Expect<string>(Problem).ToBe('the working directory''s name is not ' +
    'UTF-8: ' + FTempDir + '/c\xE9');
  Expect<string>(Refusal).ToBe(Problem + '; run from a directory whose ' +
    'name is UTF-8');
end;
{$ELSE}
begin
end;
{$IFEND}

{ A working directory deeper than the 4,096 bytes getcwd answers on Linux
  (1,024 on macOS) has no name the system gives, and the RTL reads it as
  whatever its buffer held: it is refused, not checked from that buffer. }
procedure TFileUtilsTests.TestHostWorkingDirectoryProblemOfAnUnreadName;
{$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
const
  SEGMENT_COUNT = 22;
var
  Saved: string;
  Segment: RawByteString;
  Problem, Refusal: string;
  I, Depth: Integer;
begin
  Saved := HostCurrentDirectory;
  Segment := StringOfChar('a', 200);
  Depth := 0;
  Expect<Boolean>(SetCurrentDir(FTempDir)).ToBe(True);
  try
    for I := 1 to SEGMENT_COUNT do
    begin
      Expect<Integer>(FpMkdir(PAnsiChar(Segment), &755)).ToBe(0);
      Inc(Depth);
      Expect<Integer>(FpChdir(PAnsiChar(Segment))).ToBe(0);
    end;
    Problem := HostWorkingDirectoryProblem;
    Refusal := HostWorkingDirectoryRefusal;
  finally
    for I := 1 to Depth do
    begin
      FpChdir('..');
      FpRmdir(PAnsiChar(Segment));
    end;
    SetCurrentDir(Saved);
  end;
  Expect<string>(Copy(Problem, 1, 45)).ToBe(
    'the working directory''s name cannot be read: ');
  Expect<Boolean>(Length(Problem) > 45).ToBe(True);
  Expect<string>(Refusal).ToBe(Problem + '; run from another directory');
end;
{$ELSE}
begin
end;
{$IFEND}

procedure TFileUtilsTests.TestHostCallsLookUpAPathByItsUTF8Bytes;
{$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
const
  CODE_PAGES: array[0..2] of TSystemCodePage = (CP_ASCII, CODE_PAGE_LATIN1,
    CODE_PAGE_LATIN9);
var
  Saved: TProcessCodePages;
  Bytes: TBytes;
  Error, FilePath, DirectoryPath, MissingPath: string;
  Read: TRegularHostFileRead;
  FileFound, DirectoryFound, FileIsDirectory, DirectoryIsFile: Boolean;
  MissingIsFile, MissingIsDirectory: Boolean;
  I: Integer;
begin
  Expect<Boolean>(CreateTextFileNamedByBytes(FTempDir, E_ACUTE_UTF8)).ToBe(True);
  FilePath := FTempDir + PathDelim + Char($00E9) + '.txt';
  DirectoryPath := FTempDir + PathDelim + Char($20AC);
  { nothing has this name }
  MissingPath := FTempDir + PathDelim + Char($00E8) + '.txt';
  Expect<Boolean>(ForceDirectories(DirectoryPath)).ToBe(True);
  { these calls send UTF-8 whatever the file-system code page is, though no
    locale gives a process another since ADR 0340 }
  for I := 0 to High(CODE_PAGES) do
  begin
    Saved := UseProcessCodePage(CODE_PAGES[I]);
    try
      Read := ReadRegularHostFileBytes(FilePath, Bytes, Error);
      FileFound := UTF8HostFileExists(FilePath);
      FileIsDirectory := UTF8HostDirectoryExists(FilePath);
      DirectoryFound := UTF8HostDirectoryExists(DirectoryPath);
      DirectoryIsFile := UTF8HostFileExists(DirectoryPath);
      MissingIsFile := UTF8HostFileExists(MissingPath);
      MissingIsDirectory := UTF8HostDirectoryExists(MissingPath);
    finally
      RestoreProcessCodePages(Saved);
    end;
    Expect<string>(Error).ToBe('');
    Expect<Boolean>(Read = rhfRead).ToBe(True);
    Expect<string>(TEncoding.UTF8.GetString(Bytes)).ToBe('host');
    Expect<Boolean>(FileFound).ToBe(True);
    Expect<Boolean>(FileIsDirectory).ToBe(False);
    Expect<Boolean>(DirectoryFound).ToBe(True);
    Expect<Boolean>(DirectoryIsFile).ToBe(False);
    Expect<Boolean>(MissingIsFile).ToBe(False);
    Expect<Boolean>(MissingIsDirectory).ToBe(False);
  end;
end;
{$ELSE}
begin
end;
{$IFEND}

procedure TFileUtilsTests.TestFindAllFilesSkipsFifoAndDirectoryWithMatchingExtension;
{$IFDEF UNIX}
var
  Files: TStringList;
  FifoPath, RegularPath, LinkPath: string;
begin
  CreateTempFile('ok.js');
  CreateTempDir('subdir.js');
  RegularPath := FTempDir + PathDelim + 'ok.js';
  FifoPath := FTempDir + PathDelim + 'pipe.js';
  LinkPath := FTempDir + PathDelim + 'link.js';
  Expect<Integer>(FpMkfifo(PAnsiChar(AnsiString(FifoPath)), FIFO_MODE)).ToBe(0);
  Expect<Integer>(fpSymlink(PAnsiChar(AnsiString(RegularPath)),
    PAnsiChar(AnsiString(LinkPath)))).ToBe(0);
  Files := FindAllFiles(FTempDir, '.js');
  try
    Expect<Integer>(Files.Count).ToBe(2);
    Expect<string>(ExtractFileName(Files[0])).ToBe('link.js');
    Expect<string>(ExtractFileName(Files[1])).ToBe('ok.js');
  finally
    Files.Free;
  end;
end;
{$ELSE}
begin
end;
{$ENDIF}

procedure TFileUtilsTests.TestReadFileBytesReadsNamedPipe;
{$IFDEF UNIX}
const
  PAYLOAD_SIZE = 150000;
var
  FifoPath: string;
  Expected, Actual: TBytes;
  I, Status, WriteFd: Integer;
  Offset, Written: TSsize;
  Pid: TPid;
  Action, Previous: SigActionRec;
begin
  FifoPath := FTempDir + PathDelim + 'stream.js';
  Expect<Integer>(FpMkfifo(PAnsiChar(AnsiString(FifoPath)), FIFO_MODE)).ToBe(0);
  SetLength(Expected, PAYLOAD_SIZE);
  for I := 0 to PAYLOAD_SIZE - 1 do
    Expected[I] := Byte(Ord('a') + (I mod 26));

  Pid := fpFork;
  if Pid = 0 then
  begin
    FpAlarm(FIFO_DEADLINE_SECONDS);
    WriteFd := fpOpen(PAnsiChar(AnsiString(FifoPath)), O_WRONLY);
    if WriteFd < 0 then
      fpExit(1);
    Offset := 0;
    while Offset < PAYLOAD_SIZE do
    begin
      Written := fpWrite(WriteFd, Expected[Offset], PAYLOAD_SIZE - Offset);
      if (Written < 0) and (fpgeterrno = ESysEINTR) then
        Continue;
      if Written <= 0 then
      begin
        fpClose(WriteFd);
        fpExit(2);
      end;
      Inc(Offset, Written);
    end;
    fpClose(WriteFd);
    fpExit(0);
  end;
  Expect<Boolean>(Pid > 0).ToBe(True);

  FillChar(Action, SizeOf(Action), 0);
  Action.sa_handler := SigActionHandler(@InterruptOnAlarm);
  Action.sa_flags := 0;
  Expect<Integer>(FpSigAction(SIGALRM, @Action, @Previous)).ToBe(0);
  AlarmFired := False;
  FpAlarm(FIFO_DEADLINE_SECONDS);
  try
    Actual := ReadFileBytes(FifoPath);
  finally
    FpAlarm(0);
    FpSigAction(SIGALRM, @Previous, nil);
    if AlarmFired then
      fpKill(Pid, SIGKILL);
    fpWaitPid(Pid, @Status, 0);
  end;
  Expect<Boolean>(AlarmFired).ToBe(False);
  Expect<Integer>(Length(Actual)).ToBe(PAYLOAD_SIZE);
  Expect<Boolean>(CompareMem(@Actual[0], @Expected[0], PAYLOAD_SIZE)).ToBe(True);
end;
{$ELSE}
begin
end;
{$ENDIF}

procedure TFileUtilsTests.TestReadStreamHandleBytesEnforcesLimitOnPipe;
{$IFDEF UNIX}
const
  LIMIT_BYTES = 16;
var
  PipeFds: TFilDes;
  Payload, Bytes: TBytes;
  ExceededLimit, ReadOk: Boolean;
  I: Integer;
begin
  { Exactly at the limit succeeds. }
  SetLength(Payload, LIMIT_BYTES);
  for I := 0 to LIMIT_BYTES - 1 do
    Payload[I] := Byte(Ord('0') + (I mod 10));
  Expect<Integer>(fpPipe(PipeFds)).ToBe(0);
  try
    Expect<TSsize>(fpWrite(PipeFds[1], Payload[0], LIMIT_BYTES)).ToBe(LIMIT_BYTES);
    fpClose(PipeFds[1]);
    PipeFds[1] := -1;
    ReadOk := ReadStreamHandleBytes(THandle(PipeFds[0]), '<pipe>', LIMIT_BYTES,
      Bytes, ExceededLimit);
    Expect<Boolean>(ReadOk).ToBe(True);
    Expect<Boolean>(ExceededLimit).ToBe(False);
    Expect<Integer>(Length(Bytes)).ToBe(LIMIT_BYTES);
    Expect<Boolean>(CompareMem(@Bytes[0], @Payload[0], LIMIT_BYTES)).ToBe(True);
  finally
    if PipeFds[1] >= 0 then
      fpClose(PipeFds[1]);
    fpClose(PipeFds[0]);
  end;

  { One byte past the limit stops and reports ExceededLimit. }
  SetLength(Payload, LIMIT_BYTES + 1);
  for I := 0 to LIMIT_BYTES do
    Payload[I] := Byte(Ord('A') + (I mod 26));
  Expect<Integer>(fpPipe(PipeFds)).ToBe(0);
  try
    Expect<TSsize>(fpWrite(PipeFds[1], Payload[0], LIMIT_BYTES + 1)).ToBe(LIMIT_BYTES + 1);
    fpClose(PipeFds[1]);
    PipeFds[1] := -1;
    ReadOk := ReadStreamHandleBytes(THandle(PipeFds[0]), '<pipe>', LIMIT_BYTES,
      Bytes, ExceededLimit);
    Expect<Boolean>(ReadOk).ToBe(False);
    Expect<Boolean>(ExceededLimit).ToBe(True);
    Expect<Integer>(Length(Bytes)).ToBe(0);
  finally
    if PipeFds[1] >= 0 then
      fpClose(PipeFds[1]);
    fpClose(PipeFds[0]);
  end;
end;
{$ELSE}
begin
end;
{$ENDIF}

procedure TFileUtilsTests.TestReadFileBytesRefusesDirectoryWithPathAndReason;
var
  Raised, HasPath, HasRangeCheck: Boolean;
  MessageText: string;
begin
  Raised := False;
  HasPath := False;
  HasRangeCheck := False;
  MessageText := '';
  try
    ReadFileBytes(FTempDir);
  except
    on E: EReadError do
    begin
      Raised := True;
      MessageText := E.Message;
      HasPath := Pos(FTempDir, MessageText) > 0;
      HasRangeCheck := Pos('Range check', MessageText) > 0;
    end;
  end;
  Expect<Boolean>(Raised).ToBe(True);
  Expect<Boolean>(HasPath).ToBe(True);
  Expect<Boolean>(Pos('Is a directory', MessageText) > 0).ToBe(True);
  Expect<Boolean>(HasRangeCheck).ToBe(False);
end;

procedure TFileUtilsTests.TestReadStreamHandleBytesSizedPathLimitAndPosition;
const
  { one byte past a 64 KiB chunk }
  FILE_SIZE = 65537;
  START_OFFSET = 100;
var
  FilePath: string;
  Payload, Bytes: TBytes;
  Stream: TFileStream;
  ExceededLimit, ReadOk: Boolean;
  I: Integer;
begin
  FilePath := FTempDir + PathDelim + 'sized.bin';
  SetLength(Payload, FILE_SIZE);
  for I := 0 to FILE_SIZE - 1 do
    Payload[I] := Byte(I mod 251);
  Stream := TFileStream.Create(FilePath, fmCreate);
  try
    Stream.WriteBuffer(Payload[0], FILE_SIZE);
  finally
    Stream.Free;
  end;

  Stream := TFileStream.Create(FilePath, fmOpenRead or fmShareDenyNone);
  try
    { a file of exactly the limit's size is read whole }
    ReadOk := ReadStreamHandleBytes(Stream.Handle, FilePath, FILE_SIZE,
      Bytes, ExceededLimit);
    Expect<Boolean>(ReadOk).ToBe(True);
    Expect<Boolean>(ExceededLimit).ToBe(False);
    Expect<Integer>(Length(Bytes)).ToBe(FILE_SIZE);
    Expect<Boolean>(CompareMem(@Bytes[0], @Payload[0], FILE_SIZE)).ToBe(True);

    { one byte under its size is refused, with nothing buffered }
    Stream.Position := 0;
    ReadOk := ReadStreamHandleBytes(Stream.Handle, FilePath, FILE_SIZE - 1,
      Bytes, ExceededLimit);
    Expect<Boolean>(ReadOk).ToBe(False);
    Expect<Boolean>(ExceededLimit).ToBe(True);
    Expect<Integer>(Length(Bytes)).ToBe(0);

    { a handle past its start is read from where it stands }
    Stream.Position := START_OFFSET;
    ReadOk := ReadStreamHandleBytes(Stream.Handle, FilePath, -1,
      Bytes, ExceededLimit);
    Expect<Boolean>(ReadOk).ToBe(True);
    Expect<Integer>(Length(Bytes)).ToBe(FILE_SIZE - START_OFFSET);
    Expect<Boolean>(CompareMem(@Bytes[0], @Payload[START_OFFSET],
      FILE_SIZE - START_OFFSET)).ToBe(True);

    { at the end, or placed past it, nothing is left: no byte exceeds even a
      limit of none }
    Stream.Position := FILE_SIZE;
    ReadOk := ReadStreamHandleBytes(Stream.Handle, FilePath, 0,
      Bytes, ExceededLimit);
    Expect<Boolean>(ReadOk).ToBe(True);
    Expect<Boolean>(ExceededLimit).ToBe(False);
    Expect<Integer>(Length(Bytes)).ToBe(0);
    Stream.Position := FILE_SIZE + START_OFFSET;
    ReadOk := ReadStreamHandleBytes(Stream.Handle, FilePath, 0,
      Bytes, ExceededLimit);
    Expect<Boolean>(ReadOk).ToBe(True);
    Expect<Boolean>(ExceededLimit).ToBe(False);
    Expect<Integer>(Length(Bytes)).ToBe(0);
  finally
    Stream.Free;
  end;
end;

procedure TFileUtilsTests.TestEmbeddedNulPathIsRefusedByHostFileCalls;
var
  Bytes: TBytes;
  DirPath, ErrorMessage, FilePath, NulDirPath, NulEndPath, NulFilePath: string;
  RealPath, ReplaceTarget: string;
  Entries: THostDirectoryEntries;
  ErrorOffset: Integer;
  Raised: Boolean;
begin
  CreateTempFile('present.txt');
  CreateTempDir('subdir');
  FilePath := FTempDir + PathDelim + 'present.txt';
  DirPath := FTempDir + PathDelim + 'subdir';
  NulFilePath := FilePath + #0 + 'zzz';
  NulEndPath := FilePath + #0;
  NulDirPath := DirPath + #0 + 'zzz';

  Expect<Boolean>(TryEncodeUTF8NullTerminated('abc' + #0 + 'def', Bytes,
    ErrorOffset)).ToBe(False);
  Expect<Integer>(ErrorOffset).ToBe(3);
  Expect<Boolean>(HostPathHasNul(NulFilePath)).ToBe(True);
  Expect<Boolean>(HostPathHasNul(NulEndPath)).ToBe(True);
  Expect<Boolean>(HostPathHasNul(FilePath)).ToBe(False);

  Expect<Boolean>(HostFileExists(FilePath)).ToBe(True);
  Expect<Boolean>(HostFileExists(NulFilePath)).ToBe(False);
  Expect<Boolean>(HostFileExists(NulEndPath)).ToBe(False);
  Expect<Boolean>(HostDirectoryExists(DirPath)).ToBe(True);
  Expect<Boolean>(HostDirectoryExists(NulDirPath)).ToBe(False);
  Expect<Boolean>(UTF8HostFileExists(NulFilePath)).ToBe(False);
  Expect<Boolean>(UTF8HostDirectoryExists(NulDirPath)).ToBe(False);
  Expect<Boolean>(HostPathIsRegularFile(NulFilePath)).ToBe(False);
  Expect<Boolean>(HostPathNamesRegularFile(NulFilePath)).ToBe(False);
  Expect<Boolean>(HostPathIsSymlink(NulFilePath)).ToBe(False);
  Expect<Boolean>(ListHostDirectory(NulDirPath, Entries)).ToBe(False);

  { The file before the NUL exists, so the path is not missing: a host call
    would reach that file. }
  Expect<Integer>(Ord(ResolveHostRealPath(NulFilePath, RealPath))).ToBe(
    Ord(hrpUnresolved));
  Expect<string>(RealPath).ToBe('');
  Expect<string>(CanonicalHostPath(NulFilePath)).ToBe('');
  Expect<string>(CanonicalHostPath(NulEndPath)).ToBe('');

  Expect<Integer>(Ord(ReadRegularHostFileBytes(NulFilePath, Bytes,
    ErrorMessage))).ToBe(Ord(rhfFailed));
  Expect<string>(ErrorMessage).ToBe(HOST_PATH_MALFORMED_REASON);

  Raised := False;
  try
    ReadFileBytes(NulFilePath);
  except
    on E: EFOpenError do
    begin
      Raised := True;
      Expect<string>(E.Message).ToBe('Unable to open file "' + NulFilePath +
        '": ' + HOST_PATH_MALFORMED_REASON);
    end;
  end;
  Expect<Boolean>(Raised).ToBe(True);

  ReplaceTarget := FTempDir + PathDelim + 'truncated.txt';
  Raised := False;
  try
    WriteUTF8FileText(ReplaceTarget + #0 + 'zzz', 'should-not-write');
  except
    on E: EFCreateError do
    begin
      Raised := True;
      Expect<string>(E.Message).ToBe('Unable to create file "' +
        ReplaceTarget + #0 + 'zzz": ' + HOST_PATH_MALFORMED_REASON);
    end;
  end;
  Expect<Boolean>(Raised).ToBe(True);
  Expect<Boolean>(HostFileExists(ReplaceTarget)).ToBe(False);

  SetLength(Bytes, 2);
  Bytes[0] := Ord('o');
  Bytes[1] := Ord('k');
  Expect<Boolean>(ReplaceHostFile(ReplaceTarget + #0 + 'zzz',
    ReplaceTarget + '.tmp', Bytes, ErrorMessage)).ToBe(False);
  Expect<string>(ErrorMessage).ToBe(HOST_PATH_MALFORMED_REASON);
  Expect<Boolean>(HostFileExists(ReplaceTarget)).ToBe(False);
end;

procedure TFileUtilsTests.TestHostPathIsMalformed;
const
  HIGH_SURROGATE = Char($D800);
  HIGHEST_HIGH = Char($DBFF);
  LOW_SURROGATE = Char($DC00);
  HIGHEST_LOW = Char($DFFF);
  CHARACTERS: array[0..5] of Char = (#0, HIGH_SURROGATE, HIGHEST_HIGH,
    LOW_SURROGATE, HIGHEST_LOW, #0);
var
  I: Integer;
begin
  Expect<Boolean>(HostPathIsMalformed('')).ToBe(False);
  Expect<Boolean>(HostPathIsMalformed('./a.js')).ToBe(False);
  Expect<Boolean>(HostPathIsMalformed('./' + Char($00E9) + Char($4E2D) +
    Char($FFFD) + Char($FFFE) + Char($FFFF) + '.js')).ToBe(False);
  Expect<Boolean>(HostPathIsMalformed(HIGH_SURROGATE + LOW_SURROGATE)).ToBe(False);
  Expect<Boolean>(HostPathIsMalformed('./' + HIGHEST_HIGH + HIGHEST_LOW +
    HIGH_SURROGATE + LOW_SURROGATE + '.js')).ToBe(False);
  { each malformed code unit at the start, in the middle and at the end }
  for I := 0 to High(CHARACTERS) do
  begin
    Expect<Boolean>(HostPathIsMalformed(CHARACTERS[I] + 'a.js')).ToBe(True);
    Expect<Boolean>(HostPathIsMalformed('a' + CHARACTERS[I] + '.js')).ToBe(True);
    Expect<Boolean>(HostPathIsMalformed('a.js' + CHARACTERS[I])).ToBe(True);
  end;
  { a low surrogate before a high one, and a high one before a pair }
  Expect<Boolean>(HostPathIsMalformed('a' + LOW_SURROGATE + HIGH_SURROGATE)).ToBe(True);
  Expect<Boolean>(HostPathIsMalformed('a' + HIGH_SURROGATE + HIGH_SURROGATE +
    LOW_SURROGATE)).ToBe(True);
  Expect<Boolean>(HostPathIsMalformed('a' + HIGH_SURROGATE + LOW_SURROGATE +
    LOW_SURROGATE)).ToBe(True);
  Expect<Boolean>(HostPathIsWellFormed('a' + HIGH_SURROGATE + 'b')).ToBe(False);
end;

procedure TFileUtilsTests.TestExpandHostFileNameKeepsAMalformedSegment;
const
  HIGH_SURROGATE = Char($D800);
  FOLDED = '/../b.txt';
var
  Base: string;
begin
  Base := IncludeTrailingPathDelimiter(HostCurrentDirectory);
  { a `..` after the segment would drop it and name b.txt; kept, every later
    check still sees the malformed code unit }
  Expect<string>(ExpandHostFileName('x' + HIGH_SURROGATE + FOLDED)).ToBe(
    Base + 'x' + HIGH_SURROGATE + FOLDED);
  Expect<string>(ExpandHostFileName('x' + #0 + FOLDED)).ToBe(
    Base + 'x' + #0 + FOLDED);
  Expect<Boolean>(HostPathIsMalformed(ExpandHostFileName(
    'x' + HIGH_SURROGATE + FOLDED))).ToBe(True);
  { what comes before the segment is expanded as any path is: a `..` there
    folds, and a root-relative path takes the drive on Windows }
  Expect<string>(ExpandHostFileName('d/../e/x' + HIGH_SURROGATE + FOLDED)).ToBe(
    IncludeTrailingPathDelimiter(ExpandFileName('d/../e/')) + 'x' +
    HIGH_SURROGATE + FOLDED);
  Expect<string>(ExpandHostFileName('/x' + HIGH_SURROGATE + '.js')).ToBe(
    IncludeTrailingPathDelimiter(ExpandFileName('/')) + 'x' + HIGH_SURROGATE +
    '.js');
  {$IFDEF MSWINDOWS}
  { a drive-relative path keeps its drive, expanded against that drive's
    working directory }
  Expect<string>(ExpandHostFileName('D:bad' + HIGH_SURROGATE)).ToBe(
    IncludeTrailingPathDelimiter(ExpandFileName('D:')) + 'bad' +
    HIGH_SURROGATE);
  {$ENDIF}
  { a well-formed path is folded as before }
  Expect<string>(ExpandHostFileName('x' + FOLDED)).ToBe(
    ExpandFileName('x' + FOLDED));
  Expect<Boolean>(Pos('..', ExpandHostFileName('x' + FOLDED)) = 0).ToBe(True);
end;

procedure TFileUtilsTests.TestUnpairedSurrogatePathIsRefusedByHostFileCalls;
const
  HIGH_SURROGATE = Char($D800);
  LOW_SURROGATE = Char($DC00);
  REPLACEMENT = Char($FFFD);
  LONE: array[0..1] of Char = (HIGH_SURROGATE, LOW_SURROGATE);
var
  Bytes: TBytes;
  DirPath, ErrorMessage, RealPath, Surrogate, SurrogateDir: string;
  Entries: THostDirectoryEntries;
  Raised: Boolean;
  I: Integer;
  {$IFDEF MSWINDOWS}
  Handle: THandle;
  {$ENDIF}
begin
  { the file named without the surrogate, and the one named with U+FFFD in
    its place: a conversion that drops it or replaces it reaches one of them }
  CreateTempFile('pre-e.txt');
  CreateTempFile('pre-' + REPLACEMENT + 'e.txt');
  CreateTempDir('sub-d');
  CreateTempDir('sub-' + REPLACEMENT + 'd');
  for I := 0 to High(LONE) do
  begin
    Surrogate := FTempDir + PathDelim + 'pre-' + LONE[I] + 'e.txt';
    DirPath := FTempDir + PathDelim + 'sub-' + LONE[I] + 'd';
    SurrogateDir := DirPath + PathDelim + 'new';
    Expect<Boolean>(HostPathIsMalformed(Surrogate)).ToBe(True);
    Expect<Boolean>(HostFileExists(Surrogate)).ToBe(False);
    Expect<Boolean>(HostDirectoryExists(DirPath)).ToBe(False);
    Expect<Boolean>(UTF8HostFileExists(Surrogate)).ToBe(False);
    Expect<Boolean>(HostPathIsRegularFile(Surrogate)).ToBe(False);
    Expect<Boolean>(HostPathNamesRegularFile(Surrogate)).ToBe(False);
    Expect<Boolean>(HostPathIsSymlink(Surrogate)).ToBe(False);
    Expect<Boolean>(ListHostDirectory(DirPath, Entries)).ToBe(False);
    Expect<Boolean>(ForceHostDirectories(SurrogateDir)).ToBe(False);
    { no file holds the name, on Windows too, where NTFS would open one }
    Expect<Integer>(Ord(ResolveHostRealPath(Surrogate, RealPath))).ToBe(
      Ord(hrpMissing));
    Expect<string>(RealPath).ToBe('');

    Expect<Integer>(Ord(ReadRegularHostFileBytes(Surrogate, Bytes,
      ErrorMessage))).ToBe(Ord(rhfFailed));
    Expect<string>(ErrorMessage).ToBe(HOST_PATH_MALFORMED_REASON);

    Raised := False;
    try
      ReadFileBytes(Surrogate);
    except
      on E: EFOpenError do
        Raised := True;
    end;
    Expect<Boolean>(Raised).ToBe(True);

    Raised := False;
    try
      WriteUTF8FileText(Surrogate, 'should-not-write');
    except
      on E: EFCreateError do
        Raised := True;
    end;
    Expect<Boolean>(Raised).ToBe(True);

    SetLength(Bytes, 2);
    Bytes[0] := Ord('o');
    Bytes[1] := Ord('k');
    Expect<Boolean>(ReplaceHostFile(Surrogate, Surrogate + '.tmp', Bytes,
      ErrorMessage)).ToBe(False);
    Expect<string>(ErrorMessage).ToBe(HOST_PATH_MALFORMED_REASON);
  end;
  {$IFDEF MSWINDOWS}
  { NTFS holds a name with the lone surrogate itself, and CreateFileW opens
    it: made here through the system, the file is still not one any host
    call reaches }
  Surrogate := FTempDir + PathDelim + 'lone-' + HIGH_SURROGATE + '.txt';
  Handle := CreateFileW(PWideChar(UnicodeString(Surrogate)), GENERIC_WRITE, 0,
    nil, CREATE_NEW, FILE_ATTRIBUTE_NORMAL, 0);
  Expect<Boolean>(Handle <> INVALID_HANDLE_VALUE).ToBe(True);
  CloseHandle(Handle);
  Expect<Boolean>(GetFileAttributesW(PWideChar(UnicodeString(Surrogate))) <>
    INVALID_FILE_ATTRIBUTES).ToBe(True);
  Expect<Boolean>(HostFileExists(Surrogate)).ToBe(False);
  Expect<Boolean>(UTF8HostFileExists(Surrogate)).ToBe(False);
  Expect<Boolean>(HostPathIsRegularFile(Surrogate)).ToBe(False);
  Expect<Boolean>(HostPathNamesRegularFile(Surrogate)).ToBe(False);
  Expect<Integer>(Ord(ResolveHostRealPath(Surrogate, RealPath))).ToBe(
    Ord(hrpMissing));
  Expect<Integer>(Ord(ReadRegularHostFileBytes(Surrogate, Bytes,
    ErrorMessage))).ToBe(Ord(rhfFailed));
  Raised := False;
  try
    ReadSharedHostFileBytes(Surrogate);
  except
    on E: EFOpenError do
      Raised := True;
  end;
  Expect<Boolean>(Raised).ToBe(True);
  { removed through the system, as it was made: the test library lists a
    directory in 8-bit names, which cannot spell this one }
  Expect<Boolean>(DeleteFileW(PWideChar(UnicodeString(Surrogate)))).ToBe(True);
  {$ENDIF}
  { neither file was written, nor a directory made below either }
  Expect<Integer>(Length(ReadFileBytes(FTempDir + PathDelim + 'pre-e.txt'))).ToBe(0);
  Expect<Integer>(Length(ReadFileBytes(FTempDir + PathDelim + 'pre-' +
    REPLACEMENT + 'e.txt'))).ToBe(0);
  Expect<Boolean>(HostDirectoryExists(FTempDir + PathDelim + 'sub-d' +
    PathDelim + 'new')).ToBe(False);
  Expect<Boolean>(HostDirectoryExists(FTempDir + PathDelim + 'sub-' +
    REPLACEMENT + 'd' + PathDelim + 'new')).ToBe(False);
end;

begin
  TestRunnerProgram.AddSuite(TFileUtilsTests.Create('FileUtils'));
  TestRunnerProgram.Run;
  ExitCode := TestResultToExitCode;
end.
