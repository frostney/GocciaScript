program Goccia.SandboxHostInputs.Test;

{$I Goccia.inc}

uses
  {$IFDEF UNIX}BaseUnix,{$ENDIF}
  Classes,
  SysUtils,

  Goccia.FileUtils,
  Goccia.SandboxHostInputs,
  Goccia.SandboxVirtualFileSystem,
  Goccia.StringIndex,
  TestingPascalLibrary;

type
  { A sandbox clock that, once armed, moves a host directory away and puts a
    new, empty one in its place the first time the sandbox asks it the time:
    a copy-in asks when it writes a file it has read, so the swap lands in
    the middle of the copy. }
  TSwapDirectoryClock = class(TSandboxFsClock)
  private
    FDirectory: string;
    FArmed: Boolean;
  public
    procedure Arm(const ADirectory: string);
    function Now: TDateTime; override;
  end;

  { A sandbox clock that, once armed, replaces a host file with a FIFO the
    first time the sandbox asks it the time: a copy of a file into a new
    sandbox directory asks when it makes the directory, after copy-in has
    judged the file by its name and before it opens it. }
  TSwapToFifoClock = class(TSandboxFsClock)
  private
    FPath: string;
    FArmed: Boolean;
  public
    procedure Arm(const APath: string);
    function Now: TDateTime; override;
  end;

  {$IF DEFINED(UNIX) OR DEFINED(MSWINDOWS)}
  { A sandbox clock that, the AAsk-th time the sandbox asks it the time once
    it is armed, moves a host directory away and puts a symbolic link (a
    directory junction on Windows, which needs no elevated rights) to
    another directory in its place. Copy-in asks when it makes the sandbox
    directory for a host directory, after it judged the host directory by
    its name and before it opens it, so the swap lands in the step a swap
    in a race would have to hit. }
  TSwapToLinkClock = class(TSandboxFsClock)
  private
    FDirectory: string;
    FTarget: string;
    FCountdown: Integer;
    FFired: Boolean;
  public
    procedure Arm(const ADirectory, ATarget: string; const AAsk: Integer);
    function Now: TDateTime; override;
    property Fired: Boolean read FFired;
  end;
  {$IFEND}

  { Copy-in whose listing of one host directory fails after it has read
    that directory's names, as a listing that fails part of the way does:
    no file system fails a listing on request. }
  TFailingListingInputs = class(TSandboxHostInputs)
  private
    FFailingDirectory: string;
  protected
    function ListDirectory(const AHold: THostDirectoryHold;
      out AEntries: THostDirectoryEntries; out AError: string): Boolean;
      override;
  public
    property FailingDirectory: string read FFailingDirectory
      write FFailingDirectory;
  end;

  { Records origins as CopyIn does, without copying: for an input no test
    can copy, such as a whole filesystem root. }
  TRecordingHostInputs = class(TSandboxHostInputs)
  public
    function RecordOrigin(const AHostPath, ASandboxPath: string;
      const AIsDirectory: Boolean;
      const APin: TSandboxHostPin): TSandboxHostOrigin;
  end;

  TSandboxHostInputsTests = class(TTestSuite)
  private
    FRoot: string;
    FFs: TSandboxVirtualFileSystem;
    FInputs: TSandboxHostInputs;
    function WriteHostFile(const ARelativePath, AText: string): string;
    function HostPath(const ARelativePath: string): string;
    function ReadHostText(const ARelativePath: string): string;
    function CopyError(const AHostPath, ASandboxPath: string): string;
    procedure TestFileTargets;
    procedure TestDirectoryTargets;
    procedure TestMissingHostPath;
    procedure TestSymlinksRejected;
    function SpecialFileError(const AInputs: TSandboxHostInputs;
      const AInput, ASandboxPath: string): string;
    procedure TestFifoInsideADirectoryRejected;
    procedure TestFifoInputRejected;
    procedure TestDeviceInputRejected;
    procedure TestFifoSwappedInAfterTheNameCheckRejected;
    procedure TestEntryInsideInput;
    procedure TestLongestOriginWins;
    procedure TestWriteBackOnlyReadWriteOrigins;
    procedure TestWriteBackNewFilesInsideReadWriteDirectory;
    procedure TestWriteBackNeverDeletes;
    procedure TestWriteBackSkipsSymlinkedTarget;
    procedure TestWriteBackSkipsTargetBelowUnresolvableLink;
    procedure TestWriteBackWritesBelowAPathTooLongToResolve;
    procedure TestWriteBackRefusesReplacedRoot;
    procedure TestWriteBackRefusesDirectorySwappedAfterPlan;
    procedure TestWriteBackRefusesFileInputDirectoryReplaced;
    procedure TestOutputFileRefusesReplacedDirectory;
    procedure TestOutputFileRefusesLeafSymlink;
    function PinUnderRoot(const ARelativePath: string): TSandboxHostPin;
    procedure TestPinRefusesPathOutsideRoot;
    procedure TestPinnedInputRefusesAncestorSwappedBeforeCopy;
    procedure TestPinnedInputWritesAlongItsRoute;
    procedure TestCommandLineOutputWritesAsNamed;
    procedure TestCommandLineOutputNeverWaitsOnAFifo;
    procedure TestPinnedInputReplacedByADirectoryWritesNothing;
    procedure TestInputReplacedDuringCopyWritesNothing;
    procedure TestPinnedInputReplacedDuringCopyWritesNothing;
    procedure TestConfigFileInputTurnedDirectoryWritesNothing;
    procedure TestUnpinnedInputStopsAllWriteBack;
    procedure TestDirectoryIdentityTellsDirectoriesApart;
    procedure TestUnavailableIdentityMatchesNothing;
    procedure TestOutputFileRefusesUnidentifiedDirectory;
    procedure TestUnidentifiedInputGetsNothingWritten;
    function FilesystemRoot: string;
    procedure TestInputDirectlyUnderARootHasTheRootAsItsDirectory;
    procedure TestInputPinnedAtARootWritesBackUnderIt;
    procedure TestPathBelowARootKeepsItsFirstCharacter;
    procedure TestCopiedRootMapsItsFilesBothWays;
    procedure TestPinAtARootItselfIdentifiesTheRoot;
    function HostEntries(const ARelativePath: string): string;
    procedure TestWriteBackSkipsNamesTheCodePageCannotSpell;
    procedure TestWriteBackSkipsNamesWithAnUnpairedSurrogate;
    procedure TestWriteBackWritesNamesTheCodePageSpells;
    procedure TestWriteBackJudgesOnlyTheNamesBelowTheInput;
    procedure TestReplacedInputWithOnlyAnUnspellableNameStopsWriteBack;
    procedure TestReplacedInputWithOnlyASurrogateNameStopsWriteBack;
    procedure TestWriteBackPlanFoldsASCIICase;
    procedure WriteHostFileByUTF8Name(const ARelativePath, AText: string);
    function ReadHostTextByUTF8Name(const ARelativePath: string): string;
    procedure TestCopyInReadsANameAsItsUTF8Bytes;
    procedure TestWriteBackReachesTheFileACopiedNameCameFrom;
    procedure TestCopyInRefusesANameThatIsNotUTF8;
    procedure TestWriteBackSkipsAFileInputWhoseNameTheCodePageCannotSpell;
    procedure TestConfigInputWithAnUnspellableRouteGetsNothingWritten;
    procedure TestALinkSwappedInBelowTheInputIsRefused;
    procedure TestAnUnreadableDirectoryEndsTheCopy;
    procedure TestAListingThatFailsEndsTheCopy;
    procedure TestAnEmptyDirectoryIsCopiedEmpty;
    procedure TestWriteBackRefusesAnotherCaseOfAHostFile;
    procedure TestWriteBackWritesOneOfTwoNamesTheVolumeHoldsForOne;
    procedure TestWriteBackRefusesAnotherCaseOfAHostDirectory;
    procedure TestWriteBackRefusesARenameThatOnlyChangesCase;
    procedure TestWriteBackWritesAFileInputUnderTheNameItWasCopiedBy;
    procedure TestWriteBackChecksEveryNameBelowATwoPartRoute;
    procedure TestWriteBackRefusesAnotherNormalizationOfAHostFile;
    procedure TestWriteBackWritesBothNamesWhereTheVolumeKeepsCase;
  protected
    procedure BeforeEach; override;
    procedure AfterEach; override;
  public
    procedure SetupTests; override;
  end;

const
  { Room for the few small files the swap tests copy. }
  SWAP_TEST_QUOTA_BYTES = 1024 * 1024;

procedure TSwapDirectoryClock.Arm(const ADirectory: string);
begin
  FDirectory := ADirectory;
  FArmed := True;
end;

function TSwapDirectoryClock.Now: TDateTime;
begin
  if FArmed then
  begin
    FArmed := False;
    if not RenameFile(FDirectory, FDirectory + '.real') or
       not CreateDir(FDirectory) then
      raise Exception.Create('could not swap ' + FDirectory);
  end;
  Result := SysUtils.Now;
end;

{ A file name in two spellings a volume may hold for one name: letter case,
  and é composed (U+00E9) against e followed by a combining acute accent
  (U+0301). }
function ComposedName: string;
begin
  Result := 'caf' + Char($00E9) + '.txt';
end;

function DecomposedName: string;
begin
  Result := 'cafe' + Char($0301) + '.txt';
end;

{ Whether the volume the tests' temporary directories are on finds a file
  created as ACreated under the name ALookedUp. }
function TempVolumeFinds(const ACreated, ALookedUp: string): Boolean;
var
  Directory: string;
begin
  Directory := ExcludeTrailingPathDelimiter(CreateUniqueTempDir(
    'goccia-host-inputs-probe-'));
  try
    WriteUTF8FileText(Directory + PathDelim + ACreated, 'probe');
    Result := FileExists(Directory + PathDelim + ALookedUp);
  finally
    RemoveTempTree(Directory);
  end;
end;

function TempVolumeFoldsCase: Boolean;
begin
  Result := TempVolumeFinds('Probe.txt', 'probe.txt');
end;

function TempVolumeFoldsNormalization: Boolean;
begin
  Result := TempVolumeFinds(DecomposedName, ComposedName);
end;

procedure TSandboxHostInputsTests.SetupTests;
const
  KEEPS_CASE = 'the volume of this host''s temporary directory keeps ' +
    'letter case, so no other spelling finds a file';
  KEEPS_NORMALIZATION = 'the volume of this host''s temporary directory ' +
    'keeps Unicode normalisation apart';
  FOLDS_CASE = 'the volume of this host''s temporary directory folds ' +
    'letter case';
var
  FoldsCase, FoldsNormalization: Boolean;
begin
  FoldsCase := TempVolumeFoldsCase;
  FoldsNormalization := TempVolumeFoldsNormalization;
  Test('A file lands at its target, or inside a directory target',
    TestFileTargets);
  Test('A directory''s contents land in its target', TestDirectoryTargets);
  Test('A missing host path is refused', TestMissingHostPath);
  Test('Symbolic links are refused, at the top and inside a directory',
    TestSymlinksRejected);
  {$IFDEF UNIX}
  Test('A FIFO inside a copied directory is refused without waiting',
    TestFifoInsideADirectoryRejected);
  Test('A FIFO given as the input is refused without waiting',
    TestFifoInputRejected);
  Test('A device given as the input is refused', TestDeviceInputRejected);
  Test('A FIFO swapped in after the name check is refused the same way',
    TestFifoSwappedInAfterTheNameCheckRejected);
  {$ELSE}
  Skip('A FIFO inside a copied directory is refused without waiting',
    TestFifoInsideADirectoryRejected, 'Windows has no FIFOs in the filesystem');
  Skip('A FIFO given as the input is refused without waiting',
    TestFifoInputRejected, 'Windows has no FIFOs in the filesystem');
  Skip('A device given as the input is refused', TestDeviceInputRejected,
    'a Windows device such as NUL is not a file in a directory');
  Skip('A FIFO swapped in after the name check is refused the same way',
    TestFifoSwappedInAfterTheNameCheckRejected,
    'Windows has no FIFOs in the filesystem');
  {$ENDIF}
  Test('A host file inside a copied input maps to its sandbox path',
    TestEntryInsideInput);
  Test('The longest matching origin supplies a sandbox path',
    TestLongestOriginWins);
  Test('Write-back writes only read-write origins and reports the rest',
    TestWriteBackOnlyReadWriteOrigins);
  Test('Write-back writes new files inside a read-write directory',
    TestWriteBackNewFilesInsideReadWriteDirectory);
  Test('Write-back never deletes a host file', TestWriteBackNeverDeletes);
  Test('Write-back skips a target that became a symlink',
    TestWriteBackSkipsSymlinkedTarget);
  Test('Write-back skips a target below a link the host cannot resolve',
    TestWriteBackSkipsTargetBelowUnresolvableLink);
  Test('Write-back writes below a path too long for the host to resolve',
    TestWriteBackWritesBelowAPathTooLongToResolve);
  Test('Write-back writes nothing when an input was swapped for a link',
    TestWriteBackRefusesReplacedRoot);
  Test('Write-back does not follow a directory swapped after planning',
    TestWriteBackRefusesDirectorySwappedAfterPlan);
  Test('Write-back refuses a file input whose directory was replaced',
    TestWriteBackRefusesFileInputDirectoryReplaced);
  Test('An output file refuses a directory replaced after pinning',
    TestOutputFileRefusesReplacedDirectory);
  Test('An output file refuses a link at its own name',
    TestOutputFileRefusesLeafSymlink);
  Test('A pin refuses a path outside its root', TestPinRefusesPathOutsideRoot);
  Test('A pinned input refuses an ancestor swapped before it was copied',
    TestPinnedInputRefusesAncestorSwappedBeforeCopy);
  Test('A pinned input writes back along its route',
    TestPinnedInputWritesAlongItsRoute);
  Test('A command-line output is written as the user named it',
    TestCommandLineOutputWritesAsNamed);
  Test('A command-line output never waits on a FIFO',
    TestCommandLineOutputNeverWaitsOnAFifo);
  Test('A config input replaced by another directory gets nothing written',
    TestPinnedInputReplacedByADirectoryWritesNothing);
  Test('An input replaced while it was being copied gets nothing written',
    TestInputReplacedDuringCopyWritesNothing);
  Test('A config input replaced while it was being copied gets nothing written',
    TestPinnedInputReplacedDuringCopyWritesNothing);
  Test('A config file input that became a directory gets nothing written',
    TestConfigFileInputTurnedDirectoryWritesNothing);
  Test('An input that could not be pinned stops every input''s write-back',
    TestUnpinnedInputStopsAllWriteBack);
  Test('A directory identity tells two directories apart',
    TestDirectoryIdentityTellsDirectoriesApart);
  Test('An unavailable directory identity matches nothing',
    TestUnavailableIdentityMatchesNothing);
  Test('An output file refuses a directory that could not be identified',
    TestOutputFileRefusesUnidentifiedDirectory);
  Test('An input that could not be identified gets nothing written back',
    TestUnidentifiedInputGetsNothingWritten);
  Test('An input directly under a filesystem root has the root as its ' +
    'directory', TestInputDirectlyUnderARootHasTheRootAsItsDirectory);
  Test('An input pinned at a filesystem root writes back under it',
    TestInputPinnedAtARootWritesBackUnderIt);
  Test('A path below a filesystem root keeps its first character',
    TestPathBelowARootKeepsItsFirstCharacter);
  Test('A copied filesystem root maps its files both ways',
    TestCopiedRootMapsItsFilesBothWays);
  Test('A config pin at a filesystem root itself identifies the root',
    TestPinAtARootItselfIdentifiesTheRoot);
  { The guard of HostPathSurvivesCodePage, against a file-system code page
    other than UTF-8: only there would a write convert through one, and no
    locale gives a process one since ADR 0340. }
  {$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
  Test('Write-back skips a name the code page cannot spell and writes no ' +
    'other name in its place', TestWriteBackSkipsNamesTheCodePageCannotSpell);
  Test('Write-back writes a name the code page spells under its UTF-8 name',
    TestWriteBackWritesNamesTheCodePageSpells);
  Test('Write-back judges only the names below the input, whatever the ' +
    'input''s own sandbox path', TestWriteBackJudgesOnlyTheNamesBelowTheInput);
  Test('A replaced input whose only change is a name the code page cannot ' +
    'spell stops every input''s write-back',
    TestReplacedInputWithOnlyAnUnspellableNameStopsWriteBack);
  {$ELSE}
  Skip('Write-back skips a name the code page cannot spell and writes no ' +
    'other name in its place', TestWriteBackSkipsNamesTheCodePageCannotSpell,
    'this host writes a name without converting it to the locale''s code page');
  Skip('Write-back writes a name the code page spells under its UTF-8 name',
    TestWriteBackWritesNamesTheCodePageSpells,
    'this host writes a name without converting it to the locale''s code page');
  Skip('Write-back judges only the names below the input, whatever the ' +
    'input''s own sandbox path', TestWriteBackJudgesOnlyTheNamesBelowTheInput,
    'this host writes a name without converting it to the locale''s code page');
  Skip('A replaced input whose only change is a name the code page cannot ' +
    'spell stops every input''s write-back',
    TestReplacedInputWithOnlyAnUnspellableNameStopsWriteBack,
    'this host writes a name without converting it to the locale''s code page');
  {$IFEND}
  Test('Write-back skips a name with an unpaired surrogate',
    TestWriteBackSkipsNamesWithAnUnpairedSurrogate);
  Test('A replaced input whose only change is a name with an unpaired ' +
    'surrogate stops every input''s write-back',
    TestReplacedInputWithOnlyASurrogateNameStopsWriteBack);
  Test('Write-back plans paths in code point order with ASCII case folded',
    TestWriteBackPlanFoldsASCIICase);
  { Copy-in reads a host name as its UTF-8 bytes on POSIX hosts, the only
    ones whose file-name code page followed the locale before ADR 0340. }
  {$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
  Test('Copy-in reads a host name as its UTF-8 bytes under every code page',
    TestCopyInReadsANameAsItsUTF8Bytes);
  Test('Write-back writes a copied file''s edit to the host file it came ' +
    'from in every locale, and never to a second file',
    TestWriteBackReachesTheFileACopiedNameCameFrom);
  Test('Write-back skips a file input whose own name the code page cannot ' +
    'spell', TestWriteBackSkipsAFileInputWhoseNameTheCodePageCannotSpell);
  Test('A config input whose route the code page cannot spell gets nothing ' +
    'written, with the reason',
    TestConfigInputWithAnUnspellableRouteGetsNothingWritten);
  {$ELSE}
  Skip('Copy-in reads a host name as its UTF-8 bytes under every code page',
    TestCopyInReadsANameAsItsUTF8Bytes,
    'this host reads a name without converting it to the locale''s code page');
  Skip('Write-back writes a copied file''s edit to the host file it came ' +
    'from in every locale, and never to a second file',
    TestWriteBackReachesTheFileACopiedNameCameFrom,
    'this host reads a name without converting it to the locale''s code page');
  Skip('Write-back skips a file input whose own name the code page cannot ' +
    'spell', TestWriteBackSkipsAFileInputWhoseNameTheCodePageCannotSpell,
    'this host writes a name without converting it to the locale''s code page');
  Skip('A config input whose route the code page cannot spell gets nothing ' +
    'written, with the reason',
    TestConfigInputWithAnUnspellableRouteGetsNothingWritten,
    'this host writes a name without converting it to the locale''s code page');
  {$IFEND}
  {$IF DEFINED(UNIX) AND NOT DEFINED(LAKON) AND NOT DEFINED(DARWIN)}
  Test('Copy-in refuses a host name whose bytes are not UTF-8',
    TestCopyInRefusesANameThatIsNotUTF8);
  {$ELSE}
  Skip('Copy-in refuses a host name whose bytes are not UTF-8',
    TestCopyInRefusesANameThatIsNotUTF8,
    'this host refuses a file name that is not UTF-8, or has none');
  {$IFEND}
  {$IF DEFINED(UNIX) OR DEFINED(MSWINDOWS)}
  Test('A directory swapped for a link after copy-in judged it is refused, ' +
    'not followed, at every level below the input',
    TestALinkSwappedInBelowTheInputIsRefused);
  {$ELSE}
  Skip('A directory swapped for a link after copy-in judged it is refused, ' +
    'not followed, at every level below the input',
    TestALinkSwappedInBelowTheInputIsRefused, 'this platform has no links');
  {$IFEND}
  {$IFDEF UNIX}
  if fpGetUid = 0 then
    Skip('A directory copy-in cannot read ends the copy with the reason',
      TestAnUnreadableDirectoryEndsTheCopy,
      'root reads a directory whatever its permissions')
  else
    Test('A directory copy-in cannot read ends the copy with the reason',
      TestAnUnreadableDirectoryEndsTheCopy);
  {$ELSE}
  Skip('A directory copy-in cannot read ends the copy with the reason',
    TestAnUnreadableDirectoryEndsTheCopy,
    'chmod does not take read permission away on Windows');
  {$ENDIF}
  Test('A listing that fails part of the way ends the copy with the reason',
    TestAListingThatFailsEndsTheCopy);
  Test('An empty directory is copied as an empty directory',
    TestAnEmptyDirectoryIsCopiedEmpty);
  if FoldsCase then
  begin
    Test('Write-back refuses a new file whose name the host directory ' +
      'holds in another case', TestWriteBackRefusesAnotherCaseOfAHostFile);
    Test('Write-back writes the first of two names the volume holds for ' +
      'one and refuses the second',
      TestWriteBackWritesOneOfTwoNamesTheVolumeHoldsForOne);
    Test('Write-back refuses a directory name the host directory holds in ' +
      'another case', TestWriteBackRefusesAnotherCaseOfAHostDirectory);
    Test('Write-back refuses a rename that only changes the case of a name',
      TestWriteBackRefusesARenameThatOnlyChangesCase);
    Test('Write-back writes a file input back under the name it was copied ' +
      'by, whatever case the host holds it in',
      TestWriteBackWritesAFileInputUnderTheNameItWasCopiedBy);
    Test('Write-back checks every name below a two-part route and none of ' +
      'the route', TestWriteBackChecksEveryNameBelowATwoPartRoute);
    Skip('Write-back writes both of two names that differ only in case ' +
      'where the volume keeps case',
      TestWriteBackWritesBothNamesWhereTheVolumeKeepsCase, FOLDS_CASE);
  end
  else
  begin
    Skip('Write-back refuses a new file whose name the host directory ' +
      'holds in another case', TestWriteBackRefusesAnotherCaseOfAHostFile,
      KEEPS_CASE);
    Skip('Write-back writes the first of two names the volume holds for ' +
      'one and refuses the second',
      TestWriteBackWritesOneOfTwoNamesTheVolumeHoldsForOne, KEEPS_CASE);
    Skip('Write-back refuses a directory name the host directory holds in ' +
      'another case', TestWriteBackRefusesAnotherCaseOfAHostDirectory,
      KEEPS_CASE);
    Skip('Write-back refuses a rename that only changes the case of a name',
      TestWriteBackRefusesARenameThatOnlyChangesCase, KEEPS_CASE);
    Skip('Write-back writes a file input back under the name it was copied ' +
      'by, whatever case the host holds it in',
      TestWriteBackWritesAFileInputUnderTheNameItWasCopiedBy, KEEPS_CASE);
    Skip('Write-back checks every name below a two-part route and none of ' +
      'the route', TestWriteBackChecksEveryNameBelowATwoPartRoute, KEEPS_CASE);
    Test('Write-back writes both of two names that differ only in case ' +
      'where the volume keeps case',
      TestWriteBackWritesBothNamesWhereTheVolumeKeepsCase);
  end;
  if FoldsNormalization then
    Test('Write-back refuses a name the host directory holds in another ' +
      'Unicode normalisation',
      TestWriteBackRefusesAnotherNormalizationOfAHostFile)
  else
    Skip('Write-back refuses a name the host directory holds in another ' +
      'Unicode normalisation',
      TestWriteBackRefusesAnotherNormalizationOfAHostFile,
      KEEPS_NORMALIZATION);
end;

procedure TSandboxHostInputsTests.BeforeEach;
begin
  inherited BeforeEach;
  FRoot := ExcludeTrailingPathDelimiter(ExpandFileName(
    CreateUniqueTempDir('goccia-host-inputs-')));
  FFs := TSandboxVirtualFileSystem.Create;
  FInputs := TSandboxHostInputs.Create(FFs);
end;

procedure TSandboxHostInputsTests.AfterEach;
begin
  FInputs.Free;
  FFs.Free;
  RemoveTempTree(FRoot);
  inherited AfterEach;
end;

function TSandboxHostInputsTests.HostPath(const ARelativePath: string): string;
begin
  Result := FRoot + PathDelim + StringReplace(ARelativePath, '/', PathDelim,
    [rfReplaceAll]);
end;

function TSandboxHostInputsTests.WriteHostFile(const ARelativePath,
  AText: string): string;
begin
  Result := HostPath(ARelativePath);
  ForceDirectories(ExtractFileDir(Result));
  WriteUTF8FileText(Result, AText);
end;

function TSandboxHostInputsTests.ReadHostText(
  const ARelativePath: string): string;
begin
  Result := ReadUTF8FileText(HostPath(ARelativePath));
end;

function TSandboxHostInputsTests.CopyError(const AHostPath,
  ASandboxPath: string): string;
begin
  Result := '';
  try
    FInputs.CopyIn(AHostPath, ASandboxPath, False);
  except
    on E: ESandboxHostInputError do
      Result := E.Message;
  end;
end;

procedure TSandboxHostInputsTests.TestFileTargets;
begin
  WriteHostFile('task.txt', 'task');
  Expect<string>(FInputs.CopyIn(HostPath('task.txt'), '/task.txt', False))
    .ToBe('/task.txt');
  Expect<string>(FFs.ReadAllText('/task.txt')).ToBe('task');
  Expect<string>(FInputs.CopyIn(HostPath('task.txt'), '/inbox/', False))
    .ToBe('/inbox/task.txt');
  FFs.MakeDirectory('/existing');
  Expect<string>(FInputs.CopyIn(HostPath('task.txt'), '/existing', False))
    .ToBe('/existing/task.txt');
  Expect<string>(FInputs.CopyIn(HostPath('task.txt'), '/', False))
    .ToBe('/task.txt');
  Expect<string>(FInputs.CopyIn(HostPath('task.txt'), '/renamed.md', False))
    .ToBe('/renamed.md');
end;

procedure TSandboxHostInputsTests.TestDirectoryTargets;
begin
  WriteHostFile('src/main.js', 'main');
  WriteHostFile('src/lib/util.js', 'util');
  Expect<string>(FInputs.CopyIn(HostPath('src'), '/src', False))
    .ToBe('/src');
  Expect<string>(FFs.ReadAllText('/src/main.js')).ToBe('main');
  Expect<string>(FFs.ReadAllText('/src/lib/util.js')).ToBe('util');
  Expect<string>(FInputs.CopyIn(HostPath('src'), '/', False)).ToBe('/');
  Expect<Boolean>(FFs.IsFile('/main.js')).ToBe(True);
  Expect<Boolean>(FFs.IsFile('/lib/util.js')).ToBe(True);
end;

procedure TSandboxHostInputsTests.TestMissingHostPath;
begin
  Expect<string>(CopyError(HostPath('missing'), '/missing')).ToBe(
    'Copy path does not exist: ' + HostPath('missing'));
end;

procedure TSandboxHostInputsTests.TestSymlinksRejected;
begin
  {$IFDEF UNIX}
  WriteHostFile('real/secret.txt', 'secret');
  WriteHostFile('tree/ok.txt', 'ok');
  Expect<Integer>(FpSymlink(PAnsiChar(AnsiString(HostPath('real'))),
    PAnsiChar(AnsiString(HostPath('link'))))).ToBe(0);
  Expect<Integer>(FpSymlink(
    PAnsiChar(AnsiString(HostPath('real/secret.txt'))),
    PAnsiChar(AnsiString(HostPath('tree/leak.txt'))))).ToBe(0);
  Expect<string>(CopyError(HostPath('link'), '/link')).ToBe(
    'Copy path is a symlink (not supported): ' + HostPath('link'));
  Expect<string>(CopyError(HostPath('link') + PathDelim, '/link')).ToBe(
    'Copy path is a symlink (not supported): ' + HostPath('link'));
  Expect<string>(CopyError(HostPath('tree'), '/tree')).ToBe(
    'Copy path is a symlink (not supported): ' + HostPath('tree/leak.txt'));
  {$ELSE}
  { The scenario needs symbolic links, which Windows creates only with
    elevated rights. }
  Expect<Boolean>(True).ToBe(True);
  {$ENDIF}
end;

{$IFDEF UNIX}
const
  FIFO_MODE = $1B6;
  SPECIAL_FILE_REFUSAL = 'Copy path is not a regular file (not supported): ';
  { Long enough for any copy that does not wait, short enough not to stall
    the suite. }
  FIFO_DEADLINE_SECONDS = 5;

var
  { Set by the SIGALRM handler, which can reach nothing else: whether the
    deadline passed during the call under test. }
  AlarmFired: Boolean;

{ Records the alarm: a blocked open(2) or read(2) that the alarm interrupts
  returns EINTR, because the handler is installed without SA_RESTART. }
procedure InterruptOnAlarm(ASignal: cint; AInfo: PSigInfo;
  AContext: PSigContext); cdecl;
begin
  AlarmFired := True;
end;
{$ENDIF}

procedure TSwapToFifoClock.Arm(const APath: string);
begin
  FPath := APath;
  FArmed := True;
end;

function TSwapToFifoClock.Now: TDateTime;
begin
  if FArmed then
  begin
    FArmed := False;
    {$IFDEF UNIX}
    if not DeleteFile(FPath) or
       (FpMkfifo(PAnsiChar(AnsiString(FPath)), FIFO_MODE) <> 0) then
      raise Exception.Create('could not swap ' + FPath + ' for a FIFO');
    {$ENDIF}
  end;
  Result := SysUtils.Now;
end;

{ The refusal AInputs gives for copying AInput to ASandboxPath, under a
  deadline, so a copy that waited on a FIFO fails the test instead of hanging
  the suite. }
function TSandboxHostInputsTests.SpecialFileError(
  const AInputs: TSandboxHostInputs;
  const AInput, ASandboxPath: string): string;
{$IFDEF UNIX}
var
  Action, Previous: SigActionRec;
{$ENDIF}
begin
  Result := '';
  {$IFDEF UNIX}
  FillChar(Action, SizeOf(Action), 0);
  Action.sa_handler := SigActionHandler(@InterruptOnAlarm);
  Action.sa_flags := 0;
  Expect<Integer>(FpSigAction(SIGALRM, @Action, @Previous)).ToBe(0);
  AlarmFired := False;
  FpAlarm(FIFO_DEADLINE_SECONDS);
  try
    try
      AInputs.CopyIn(AInput, ASandboxPath, False);
    except
      on E: ESandboxHostInputError do
        Result := E.Message;
    end;
  finally
    FpAlarm(0);
    FpSigAction(SIGALRM, @Previous, nil);
  end;
  { Whatever the copy reported, it waited. }
  if AlarmFired then
    Result := 'deadline passed: ' + Result;
  {$ENDIF}
end;

procedure TSandboxHostInputsTests.TestFifoInsideADirectoryRejected;
begin
  {$IFDEF UNIX}
  WriteHostFile('in/a.txt', 'a');
  Expect<Integer>(FpMkfifo(PAnsiChar(AnsiString(HostPath('in/pipe'))),
    FIFO_MODE)).ToBe(0);
  Expect<string>(SpecialFileError(FInputs, HostPath('in'), '/in')).ToBe(SPECIAL_FILE_REFUSAL + HostPath('in/pipe'));
  Expect<Boolean>(FFs.IsFile('/in/pipe')).ToBe(False);
  {$ENDIF}
end;

procedure TSandboxHostInputsTests.TestFifoInputRejected;
begin
  {$IFDEF UNIX}
  Expect<Integer>(FpMkfifo(PAnsiChar(AnsiString(HostPath('top'))),
    FIFO_MODE)).ToBe(0);
  Expect<string>(SpecialFileError(FInputs, HostPath('top'), '/top'))
    .ToBe(SPECIAL_FILE_REFUSAL + HostPath('top'));
  Expect<Boolean>(FFs.IsFile('/top')).ToBe(False);
  {$ENDIF}
end;

procedure TSandboxHostInputsTests.TestDeviceInputRejected;
begin
  {$IFDEF UNIX}
  Expect<string>(SpecialFileError(FInputs, '/dev/null', '/null'))
    .ToBe(SPECIAL_FILE_REFUSAL + '/dev/null');
  Expect<Boolean>(FFs.IsFile('/null')).ToBe(False);
  {$ENDIF}
end;

procedure TSandboxHostInputsTests.TestFifoSwappedInAfterTheNameCheckRejected;
{$IFDEF UNIX}
var
  Clock: TSwapToFifoClock;
  Fs: TSandboxVirtualFileSystem;
  Inputs: TSandboxHostInputs;
{$ENDIF}
begin
  {$IFDEF UNIX}
  { The read checks what it opened, so the swap gets the same refusal as a
    FIFO the name check saw, and nothing waits on it. }
  WriteHostFile('later.txt', 'regular when checked');
  Clock := TSwapToFifoClock.Create;
  Fs := TSandboxVirtualFileSystem.Create(SWAP_TEST_QUOTA_BYTES, Clock);
  Inputs := TSandboxHostInputs.Create(Fs);
  try
    Clock.Arm(HostPath('later.txt'));
    Expect<string>(SpecialFileError(Inputs, HostPath('later.txt'),
      '/sub/later.txt')).ToBe(SPECIAL_FILE_REFUSAL +
      HostPath('later.txt'));
    Expect<Boolean>(Fs.IsFile('/sub/later.txt')).ToBe(False);
  finally
    Inputs.Free;
    Fs.Free;
    Clock.Free;
  end;
  {$ENDIF}
end;

procedure TSandboxHostInputsTests.TestEntryInsideInput;
var
  SandboxPath: string;
begin
  WriteHostFile('src/main.js', 'main');
  WriteHostFile('other.js', 'other');
  WriteHostFile('task.txt', 'task');
  FInputs.CopyIn(HostPath('src'), '/app', False);
  FInputs.CopyIn(HostPath('task.txt'), '/inbox/', False);
  Expect<Boolean>(FInputs.SandboxPathOfHostFile(HostPath('src/main.js'),
    SandboxPath)).ToBe(True);
  Expect<string>(SandboxPath).ToBe('/app/main.js');
  Expect<Boolean>(FInputs.SandboxPathOfHostFile(
    HostPath('src') + PathDelim + '..' + PathDelim + 'src' + PathDelim +
    'main.js', SandboxPath)).ToBe(True);
  Expect<string>(SandboxPath).ToBe('/app/main.js');
  Expect<Boolean>(FInputs.SandboxPathOfHostFile(HostPath('task.txt'),
    SandboxPath)).ToBe(True);
  Expect<string>(SandboxPath).ToBe('/inbox/task.txt');
  Expect<Boolean>(FInputs.SandboxPathOfHostFile(HostPath('other.js'),
    SandboxPath)).ToBe(False);
end;

procedure TSandboxHostInputsTests.TestLongestOriginWins;
var
  Origin: TSandboxHostOrigin;
  Path: string;
begin
  WriteHostFile('outer/a.txt', 'a');
  WriteHostFile('inner/b.txt', 'b');
  FInputs.CopyIn(HostPath('outer'), '/work', False);
  FInputs.CopyIn(HostPath('inner'), '/work/inner', True);
  Expect<Boolean>(FInputs.HostPathForSandboxPath('/work/inner/b.txt', Origin,
    Path)).ToBe(True);
  Expect<string>(Path).ToBe(HostPath('inner/b.txt'));
  Expect<Boolean>(Origin.ReadWrite).ToBe(True);
  Expect<Boolean>(FInputs.HostPathForSandboxPath('/work/a.txt', Origin,
    Path)).ToBe(True);
  Expect<string>(Path).ToBe(HostPath('outer/a.txt'));
  Expect<Boolean>(Origin.ReadWrite).ToBe(False);
  Expect<Boolean>(FInputs.HostPathForSandboxPath('/elsewhere.txt', Origin,
    Path)).ToBe(False);
end;

procedure TSandboxHostInputsTests.TestWriteBackOnlyReadWriteOrigins;
var
  Baseline: TSandboxVirtualFileSystem;
  Plan: TSandboxWriteBackPlan;
  Report: TStringList;
begin
  WriteHostFile('ro/a.txt', 'a');
  WriteHostFile('rw/b.txt', 'b');
  FInputs.CopyIn(HostPath('ro'), '/ro', False);
  FInputs.CopyIn(HostPath('rw'), '/rw', True);
  Expect<Boolean>(FInputs.HasReadWriteInput).ToBe(True);
  Baseline := FFs.Fork;
  Report := TStringList.Create;
  try
    FFs.WriteAllText('/ro/a.txt', 'A');
    FFs.WriteAllText('/rw/b.txt', 'B');
    FFs.WriteAllText('/scratch.txt', 's');
    Plan := FInputs.PlanWriteBack(Baseline);
    Expect<Integer>(Length(Plan)).ToBe(3);
    Expect<Boolean>(FInputs.ApplyWriteBack(Plan, Report)).ToBe(True);
    Expect<string>(ReadHostText('ro/a.txt')).ToBe('a');
    Expect<string>(ReadHostText('rw/b.txt')).ToBe('B');
    Expect<string>(Report.Text).ToBe(
      'write-back: /ro/a.txt was copied without write-back, skipped (use ' +
      '--copy-rw to write it back)' + sLineBreak +
      'write-back: /scratch.txt was not copied from the host, skipped' +
      sLineBreak +
      'write-back: ' + HostPath('rw/b.txt') + sLineBreak +
      'write-back: 1 file(s) written, 2 skipped' + sLineBreak);
  finally
    Report.Free;
    Baseline.Free;
  end;
end;

procedure TSandboxHostInputsTests.TestWriteBackNewFilesInsideReadWriteDirectory;
var
  Baseline: TSandboxVirtualFileSystem;
  Report: TStringList;
begin
  WriteHostFile('out/keep.txt', 'keep');
  FInputs.CopyIn(HostPath('out'), '/out', True);
  Baseline := FFs.Fork;
  Report := TStringList.Create;
  try
    FFs.MakeDirectory('/out/nested/deeper', True);
    FFs.WriteAllText('/out/nested/deeper/new.txt', 'new');
    FInputs.ApplyWriteBack(FInputs.PlanWriteBack(Baseline), Report);
    Expect<string>(ReadHostText('out/nested/deeper/new.txt')).ToBe('new');
    Expect<string>(ReadHostText('out/keep.txt')).ToBe('keep');
    Expect<string>(Report[Report.Count - 1]).ToBe(
      'write-back: 1 file(s) written, 0 skipped');
  finally
    Report.Free;
    Baseline.Free;
  end;
end;

procedure TSandboxHostInputsTests.TestWriteBackNeverDeletes;
var
  Baseline: TSandboxVirtualFileSystem;
  Report: TStringList;
begin
  WriteHostFile('out/doomed.txt', 'still here');
  FInputs.CopyIn(HostPath('out'), '/out', True);
  Baseline := FFs.Fork;
  Report := TStringList.Create;
  try
    FFs.DeletePath('/out/doomed.txt');
    Expect<Integer>(Length(FInputs.PlanWriteBack(Baseline))).ToBe(0);
    FInputs.ApplyWriteBack(FInputs.PlanWriteBack(Baseline), Report);
    Expect<string>(ReadHostText('out/doomed.txt')).ToBe('still here');
  finally
    Report.Free;
    Baseline.Free;
  end;
end;

procedure TSandboxHostInputsTests.TestWriteBackSkipsSymlinkedTarget;
{$IFDEF UNIX}
var
  Baseline: TSandboxVirtualFileSystem;
  Plan: TSandboxWriteBackPlan;
  Report: TStringList;
{$ENDIF}
begin
  {$IFDEF UNIX}
  WriteHostFile('out/sub/file.txt', 'old');
  WriteHostFile('elsewhere/file.txt', 'untouched');
  FInputs.CopyIn(HostPath('out'), '/out', True);
  Baseline := FFs.Fork;
  Report := TStringList.Create;
  try
    { After the copy, the host directory is swapped for a link that leads
      out of the input. }
    DeleteFile(HostPath('out/sub/file.txt'));
    RemoveDir(HostPath('out/sub'));
    Expect<Integer>(FpSymlink(PAnsiChar(AnsiString(HostPath('elsewhere'))),
      PAnsiChar(AnsiString(HostPath('out/sub'))))).ToBe(0);
    FFs.WriteAllText('/out/sub/file.txt', 'new');
    Plan := FInputs.PlanWriteBack(Baseline);
    Expect<Integer>(Length(Plan)).ToBe(1);
    Expect<Boolean>(Plan[0].Action = swaSkipOutside).ToBe(True);
    { Copy-in refuses links, so this one was planted during the run: the
      write is refused and the write-back fails. }
    Expect<Boolean>(FInputs.ApplyWriteBack(Plan, Report)).ToBe(False);
    Expect<string>(Report[0]).ToBe('write-back: ' + HostPath('out/sub/file.txt') +
      ' is a symlink or resolves outside its input; refused');
    Expect<string>(ReadHostText('elsewhere/file.txt')).ToBe('untouched');
  finally
    Report.Free;
    Baseline.Free;
  end;
  {$ELSE}
  { The scenario needs symbolic links, which Windows creates only with
    elevated rights. }
  Expect<Boolean>(True).ToBe(True);
  {$ENDIF}
end;

procedure TSandboxHostInputsTests.TestWriteBackSkipsTargetBelowUnresolvableLink;
{$IFDEF UNIX}
var
  Baseline: TSandboxVirtualFileSystem;
  Plan: TSandboxWriteBackPlan;
  Report: TStringList;
{$ENDIF}
begin
  {$IFDEF UNIX}
  WriteHostFile('out/sub/file.txt', 'old');
  FInputs.CopyIn(HostPath('out'), '/out', True);
  Baseline := FFs.Fork;
  Report := TStringList.Create;
  try
    { After the copy, the host directory is swapped for a link to itself:
      the host cannot say where it leads (ELOOP), which is not the same as
      a directory that is not there yet. }
    DeleteFile(HostPath('out/sub/file.txt'));
    RemoveDir(HostPath('out/sub'));
    Expect<Integer>(FpSymlink(PAnsiChar(AnsiString(HostPath('out/sub'))),
      PAnsiChar(AnsiString(HostPath('out/sub'))))).ToBe(0);
    try
      FFs.WriteAllText('/out/sub/file.txt', 'new');
      Plan := FInputs.PlanWriteBack(Baseline);
      Expect<Integer>(Length(Plan)).ToBe(1);
      Expect<Boolean>(Plan[0].Action = swaSkipUnknownRealPath).ToBe(True);
      Expect<Boolean>(FInputs.ApplyWriteBack(Plan, Report)).ToBe(False);
      Expect<string>(Report[0]).ToBe('write-back: ' +
        HostPath('out/sub/file.txt') + ' is below a path whose real path ' +
        'has no text form in this process, or the host could not resolve ' +
        'it; refused');
    finally
      { The teardown lists a directory through a stat, which fails on a
        link to itself, so it would leave the link behind. }
      FpUnlink(PAnsiChar(AnsiString(HostPath('out/sub'))));
    end;
  finally
    Report.Free;
    Baseline.Free;
  end;
  {$ELSE}
  { The scenario needs symbolic links, which Windows creates only with
    elevated rights. }
  Expect<Boolean>(True).ToBe(True);
  {$ENDIF}
end;

procedure TSandboxHostInputsTests.TestWriteBackWritesBelowAPathTooLongToResolve;
{$IFDEF UNIX}
const
  { Twenty-two names of 200 bytes pass the path limit of Linux (4,096 bytes)
    and of macOS and the BSDs (1,024). }
  LEVEL_COUNT = 22;
  LEVEL_NAME_LENGTH = 200;
var
  Baseline: TSandboxVirtualFileSystem;
  Plan: TSandboxWriteBackPlan;
  Report: TStringList;
  Level, Deep, StartDirectory, RealPath: string;
  I: Integer;

  { Walks down the levels below the input on the host, making each when
    AMake is set, and answers how many it entered. No path spells them from
    the root, so they are reached one name at a time. }
  function EnterLevels(const AMake: Boolean): Integer;
  begin
    Result := 0;
    if not SetCurrentDir(HostPath('out')) then
      Exit;
    while Result < LEVEL_COUNT do
    begin
      if AMake then
        CreateDir(Level);
      if not SetCurrentDir(Level) then
        Exit;
      Inc(Result);
    end;
  end;

  procedure RemoveLevels;
  var
    Entered: Integer;
  begin
    Entered := EnterLevels(False);
    DeleteFile('deep.txt');
    while Entered > 0 do
    begin
      SetCurrentDir('..');
      RemoveDir(Level);
      Dec(Entered);
    end;
  end;
{$ENDIF}
begin
  {$IFDEF UNIX}
  WriteHostFile('out/keep.txt', 'keep');
  FInputs.CopyIn(HostPath('out'), '/out', True);
  Baseline := FFs.Fork;
  Report := TStringList.Create;
  Level := StringOfChar('d', LEVEL_NAME_LENGTH);
  Deep := '';
  for I := 1 to LEVEL_COUNT do
    Deep := Deep + '/' + Level;
  StartDirectory := GetCurrentDir;
  try
    { The directories are on the host already, so the first ancestor asked
      exists: the host resolves no path this long, which says nothing about
      where it leads. }
    Expect<Integer>(EnterLevels(True)).ToBe(LEVEL_COUNT);
    SetCurrentDir(StartDirectory);
    Expect<Integer>(Ord(ResolveHostRealPath(HostPath('out') + Deep,
      RealPath))).ToBe(Ord(hrpTooLong));
    FFs.MakeDirectory('/out' + Deep, True);
    FFs.WriteAllText('/out' + Deep + '/deep.txt', 'deep');
    Plan := FInputs.PlanWriteBack(Baseline);
    Expect<Integer>(Length(Plan)).ToBe(1);
    Expect<Boolean>(Plan[0].Action = swaWrite).ToBe(True);
    { The write goes one name at a time from the input, so the limit does
      not hold it. }
    Expect<Boolean>(FInputs.ApplyWriteBack(Plan, Report)).ToBe(True);
    Expect<string>(Report[Report.Count - 1]).ToBe(
      'write-back: 1 file(s) written, 0 skipped');
    Expect<Integer>(EnterLevels(False)).ToBe(LEVEL_COUNT);
    Expect<string>(ReadUTF8FileText('deep.txt')).ToBe('deep');
  finally
    { The teardown removes by path and cannot name these. }
    RemoveLevels;
    SetCurrentDir(StartDirectory);
    Report.Free;
    Baseline.Free;
  end;
  {$ELSE}
  { The scenario needs a path past the POSIX limit, walked one name at a
    time. }
  Expect<Boolean>(True).ToBe(True);
  {$ENDIF}
end;

procedure TSandboxHostInputsTests.TestWriteBackRefusesReplacedRoot;
{$IFDEF UNIX}
var
  Baseline: TSandboxVirtualFileSystem;
  Report: TStringList;
{$ENDIF}
begin
  {$IFDEF UNIX}
  WriteHostFile('out/a.txt', 'orig');
  ForceDirectories(HostPath('target'));
  FInputs.CopyIn(HostPath('out'), '/out', True);
  Baseline := FFs.Fork;
  Report := TStringList.Create;
  try
    FFs.WriteAllText('/out/a.txt', 'PWNED');
    FFs.WriteAllText('/out/b.txt', 'PWNED2');
    { The copied directory is moved away and a link to elsewhere takes its
      name while the run goes on. }
    Expect<Boolean>(RenameFile(HostPath('out'), HostPath('out.real')))
      .ToBe(True);
    Expect<Integer>(FpSymlink(PAnsiChar(AnsiString(HostPath('target'))),
      PAnsiChar(AnsiString(HostPath('out'))))).ToBe(0);
    Expect<Boolean>(FInputs.ApplyWriteBack(FInputs.PlanWriteBack(Baseline),
      Report)).ToBe(False);
    Expect<Boolean>(FileExists(HostPath('target/a.txt'))).ToBe(False);
    Expect<Boolean>(FileExists(HostPath('target/b.txt'))).ToBe(False);
    Expect<string>(ReadHostText('out.real/a.txt')).ToBe('orig');
    Expect<Boolean>(Report.IndexOf('write-back: ' + HostPath('out') +
      ' was replaced during the run; nothing written') >= 0).ToBe(True);
    Expect<string>(Report[Report.Count - 1]).ToBe(
      'write-back: 0 file(s) written, 2 skipped');
  finally
    Report.Free;
    Baseline.Free;
  end;
  {$ELSE}
  { The scenario needs symbolic links, which Windows creates only with
    elevated rights. }
  Expect<Boolean>(True).ToBe(True);
  {$ENDIF}
end;

procedure TSandboxHostInputsTests.TestWriteBackRefusesDirectorySwappedAfterPlan;
{$IFDEF UNIX}
var
  Baseline: TSandboxVirtualFileSystem;
  Plan: TSandboxWriteBackPlan;
  Report: TStringList;
{$ENDIF}
begin
  {$IFDEF UNIX}
  WriteHostFile('out/sub/s.txt', 'orig');
  ForceDirectories(HostPath('elsewhere'));
  FInputs.CopyIn(HostPath('out'), '/out', True);
  Baseline := FFs.Fork;
  Report := TStringList.Create;
  try
    FFs.WriteAllText('/out/sub/s.txt', 'OVERWRITE');
    FFs.MakeDirectory('/out/fresh', True);
    FFs.WriteAllText('/out/fresh/new.txt', 'NEW');
    Plan := FInputs.PlanWriteBack(Baseline);
    Expect<Boolean>(Plan[0].Action = swaWrite).ToBe(True);
    Expect<Boolean>(Plan[1].Action = swaWrite).ToBe(True);
    { Between the plan and the write: a directory on the way becomes a
      link, and a directory the write would create appears as one. }
    DeleteFile(HostPath('out/sub/s.txt'));
    RemoveDir(HostPath('out/sub'));
    Expect<Integer>(FpSymlink(PAnsiChar(AnsiString(HostPath('elsewhere'))),
      PAnsiChar(AnsiString(HostPath('out/sub'))))).ToBe(0);
    Expect<Integer>(FpSymlink(PAnsiChar(AnsiString(HostPath('elsewhere'))),
      PAnsiChar(AnsiString(HostPath('out/fresh'))))).ToBe(0);
    Expect<Boolean>(FInputs.ApplyWriteBack(Plan, Report)).ToBe(False);
    Expect<Boolean>(FileExists(HostPath('elsewhere/s.txt'))).ToBe(False);
    Expect<Boolean>(FileExists(HostPath('elsewhere/new.txt'))).ToBe(False);
    Expect<string>(Report[Report.Count - 1]).ToBe(
      'write-back: 0 file(s) written, 2 skipped');
  finally
    Report.Free;
    Baseline.Free;
  end;
  {$ELSE}
  { The scenario needs symbolic links, which Windows creates only with
    elevated rights. }
  Expect<Boolean>(True).ToBe(True);
  {$ENDIF}
end;

procedure TSandboxHostInputsTests.TestWriteBackRefusesFileInputDirectoryReplaced;
{$IFDEF UNIX}
var
  Baseline: TSandboxVirtualFileSystem;
  Report: TStringList;
{$ENDIF}
begin
  {$IFDEF UNIX}
  WriteHostFile('dir/f.txt', 'orig');
  WriteHostFile('target/f.txt', 'secret');
  FInputs.CopyIn(HostPath('dir/f.txt'), '/f.txt', True);
  Baseline := FFs.Fork;
  Report := TStringList.Create;
  try
    FFs.WriteAllText('/f.txt', 'OVERWRITE');
    Expect<Boolean>(RenameFile(HostPath('dir'), HostPath('dir.real')))
      .ToBe(True);
    Expect<Integer>(FpSymlink(PAnsiChar(AnsiString(HostPath('target'))),
      PAnsiChar(AnsiString(HostPath('dir'))))).ToBe(0);
    Expect<Boolean>(FInputs.ApplyWriteBack(FInputs.PlanWriteBack(Baseline),
      Report)).ToBe(False);
    Expect<string>(ReadHostText('target/f.txt')).ToBe('secret');
    Expect<string>(ReadHostText('dir.real/f.txt')).ToBe('orig');
  finally
    Report.Free;
    Baseline.Free;
  end;
  {$ELSE}
  { The scenario needs symbolic links, which Windows creates only with
    elevated rights. }
  Expect<Boolean>(True).ToBe(True);
  {$ENDIF}
end;

function TSandboxHostInputsTests.PinUnderRoot(
  const ARelativePath: string): TSandboxHostPin;
var
  Problem: string;
begin
  Expect<Boolean>(TryPinBeneath(FRoot, HostPath(ARelativePath), Result,
    Problem)).ToBe(True);
end;

procedure TSandboxHostInputsTests.TestOutputFileRefusesReplacedDirectory;
var
  Output: TSandboxHostOutputFile;
  Bytes: TBytes;
  Problem: string;
begin
  ForceDirectories(HostPath('dd'));
  ForceDirectories(HostPath('victim'));
  Bytes := TEncoding.UTF8.GetBytes('{}');
  Output := TSandboxHostOutputFile.Create(HostPath('dd/nested/diff.json'),
    PinUnderRoot('dd/nested/diff.json'));
  Expect<Boolean>(Output.Write(Bytes, Problem)).ToBe(True);
  Expect<string>(ReadHostText('dd/nested/diff.json')).ToBe('{}');
  {$IFDEF UNIX}
  Output := TSandboxHostOutputFile.Create(HostPath('dd/diff.json'),
    PinUnderRoot('dd/diff.json'));
  Expect<Boolean>(RenameFile(HostPath('dd'), HostPath('dd.real')))
    .ToBe(True);
  Expect<Integer>(FpSymlink(PAnsiChar(AnsiString(HostPath('victim'))),
    PAnsiChar(AnsiString(HostPath('dd'))))).ToBe(0);
  Expect<Boolean>(Output.Write(Bytes, Problem)).ToBe(False);
  Expect<string>(Problem).ToBe('dd is a symbolic link or not a directory');
  Expect<Boolean>(FileExists(HostPath('victim/diff.json'))).ToBe(False);
  {$ENDIF}
end;

procedure TSandboxHostInputsTests.TestOutputFileRefusesLeafSymlink;
{$IFDEF UNIX}
var
  Output: TSandboxHostOutputFile;
  Problem: string;
{$ENDIF}
begin
  {$IFDEF UNIX}
  WriteHostFile('victim.txt', 'keep');
  ForceDirectories(HostPath('dd'));
  Output := TSandboxHostOutputFile.Create(HostPath('dd/diff.json'),
    PinUnderRoot('dd/diff.json'));
  Expect<Integer>(FpSymlink(PAnsiChar(AnsiString(HostPath('victim.txt'))),
    PAnsiChar(AnsiString(HostPath('dd/diff.json'))))).ToBe(0);
  Expect<Boolean>(Output.Write(TEncoding.UTF8.GetBytes('{}'), Problem))
    .ToBe(False);
  Expect<string>(Problem).ToBe(
    'the target is a symbolic link or cannot be opened');
  Expect<string>(ReadHostText('victim.txt')).ToBe('keep');
  {$ELSE}
  { The scenario needs symbolic links, which Windows creates only with
    elevated rights. }
  Expect<Boolean>(True).ToBe(True);
  {$ENDIF}
end;

procedure TSandboxHostInputsTests.TestPinRefusesPathOutsideRoot;
var
  Pin: TSandboxHostPin;
  Problem: string;
begin
  ForceDirectories(HostPath('config'));
  ForceDirectories(HostPath('outside'));
  Expect<Boolean>(TryPinBeneath(HostPath('config'), HostPath('outside/x'),
    Pin, Problem)).ToBe(False);
  { The root as the host spells it canonically (on Windows the long form of
    a short temp directory name). }
  Expect<string>(Problem).ToBe('is outside ' + ExcludeTrailingPathDelimiter(
    CanonicalHostPath(HostPath('config'))));
  Expect<Boolean>(TryPinBeneath(HostPath('config'),
    HostPath('config/new/deeper/x.json'), Pin, Problem)).ToBe(True);
  Expect<string>(Pin.Route).ToBe('new' + PathDelim + 'deeper' + PathDelim +
    'x.json');
  {$IFDEF UNIX}
  { A link inside the root that leads out is judged where it leads. }
  Expect<Integer>(FpSymlink(PAnsiChar(AnsiString(HostPath('outside'))),
    PAnsiChar(AnsiString(HostPath('config/away'))))).ToBe(0);
  Expect<Boolean>(TryPinBeneath(HostPath('config'), HostPath('config/away/x'),
    Pin, Problem)).ToBe(False);
  { A link the host cannot resolve (a link to itself) is not a missing name
    to be judged by its spelling: where it leads is unknown. }
  Expect<Integer>(FpSymlink(PAnsiChar(AnsiString(HostPath('config/loop'))),
    PAnsiChar(AnsiString(HostPath('config/loop'))))).ToBe(0);
  try
    Expect<Boolean>(TryPinBeneath(HostPath('config'),
      HostPath('config/loop/x'), Pin, Problem)).ToBe(False);
    Expect<string>(Problem).ToBe('has a real path with no text form in ' +
      'this process, or one the host could not resolve');
  finally
    { The teardown lists a directory through a stat, which fails on a link
      to itself, so it would leave the link behind. }
    FpUnlink(PAnsiChar(AnsiString(HostPath('config/loop'))));
  end;
  {$ENDIF}
end;

procedure TSandboxHostInputsTests.TestPinnedInputRefusesAncestorSwappedBeforeCopy;
{$IFDEF UNIX}
var
  Pin: TSandboxHostPin;
  Problem: string;
  Baseline: TSandboxVirtualFileSystem;
  Report: TStringList;
{$ENDIF}
begin
  {$IFDEF UNIX}
  { The config is checked and the input pinned; then, before the input is
    even copied (a long copy of another input), an ancestor on its route is
    swapped for a link out of the config's directory. }
  WriteHostFile('project/a/out/f.txt', 'orig');
  WriteHostFile('evil/out/f.txt', 'evil-orig');
  Expect<Boolean>(TryPinBeneath(HostPath('project'), HostPath('project/a/out'),
    Pin, Problem)).ToBe(True);
  Expect<Boolean>(RenameFile(HostPath('project/a'), HostPath('project/a.real')))
    .ToBe(True);
  Expect<Integer>(FpSymlink(PAnsiChar(AnsiString(HostPath('evil'))),
    PAnsiChar(AnsiString(HostPath('project/a'))))).ToBe(0);
  FInputs.CopyIn(HostPath('project/a/out'), '/out', True, Pin);
  Baseline := FFs.Fork;
  Report := TStringList.Create;
  try
    FFs.WriteAllText('/out/f.txt', 'PWNED');
    FFs.WriteAllText('/out/planted.sh', 'echo planted');
    { The route led nowhere link-free just before the copy, so there is no
      directory to compare against: nothing is written, even if the route is
      restored before write-back. }
    Expect<Boolean>(RenameFile(HostPath('project/a'), HostPath('evil.link')))
      .ToBe(True);
    Expect<Boolean>(RenameFile(HostPath('project/a.real'),
      HostPath('project/a'))).ToBe(True);
    Expect<Boolean>(FInputs.ApplyWriteBack(FInputs.PlanWriteBack(Baseline),
      Report)).ToBe(False);
    Expect<string>(ReadHostText('evil/out/f.txt')).ToBe('evil-orig');
    Expect<Boolean>(FileExists(HostPath('evil/out/planted.sh'))).ToBe(False);
    Expect<string>(ReadHostText('project/a/out/f.txt')).ToBe('orig');
    Expect<Boolean>(FileExists(HostPath('project/a/out/planted.sh')))
      .ToBe(False);
    Expect<Boolean>(Report.IndexOf('write-back: ' + HostPath('project/a/out') +
      ' could not be pinned when it was copied (a is a symbolic link or not ' +
      'a directory); nothing written') >= 0).ToBe(True);
  finally
    Report.Free;
    Baseline.Free;
  end;
  {$ELSE}
  { The scenario needs symbolic links, which Windows creates only with
    elevated rights. }
  Expect<Boolean>(True).ToBe(True);
  {$ENDIF}
end;

procedure TSandboxHostInputsTests.TestPinnedInputWritesAlongItsRoute;
var
  Pin: TSandboxHostPin;
  Problem: string;
  Baseline: TSandboxVirtualFileSystem;
  Report: TStringList;
begin
  WriteHostFile('project/a/out/f.txt', 'orig');
  Expect<Boolean>(TryPinBeneath(HostPath('project'), HostPath('project/a/out'),
    Pin, Problem)).ToBe(True);
  FInputs.CopyIn(HostPath('project/a/out'), '/out', True, Pin);
  Baseline := FFs.Fork;
  Report := TStringList.Create;
  try
    FFs.WriteAllText('/out/f.txt', 'NEW');
    FFs.MakeDirectory('/out/sub', True);
    FFs.WriteAllText('/out/sub/g.txt', 'G');
    Expect<Boolean>(FInputs.ApplyWriteBack(FInputs.PlanWriteBack(Baseline),
      Report)).ToBe(True);
    Expect<string>(ReadHostText('project/a/out/f.txt')).ToBe('NEW');
    Expect<string>(ReadHostText('project/a/out/sub/g.txt')).ToBe('G');
  finally
    Report.Free;
    Baseline.Free;
  end;
end;

procedure TSandboxHostInputsTests.TestCommandLineOutputWritesAsNamed;
begin
  { A regular file is replaced; a missing one is created. }
  WriteHostFile('out.json', 'old');
  WriteCommandLineOutputFile(HostPath('out.json'),
    TEncoding.UTF8.GetBytes('new'));
  Expect<string>(ReadHostText('out.json')).ToBe('new');
  WriteCommandLineOutputFile(HostPath('fresh.json'),
    TEncoding.UTF8.GetBytes('fresh'));
  Expect<string>(ReadHostText('fresh.json')).ToBe('fresh');
  {$IFDEF UNIX}
  { What the user named, even a device or a link, is written as named. }
  WriteCommandLineOutputFile('/dev/null', TEncoding.UTF8.GetBytes('x'));
  WriteHostFile('real.json', 'old');
  Expect<Integer>(FpSymlink(PAnsiChar(AnsiString(HostPath('real.json'))),
    PAnsiChar(AnsiString(HostPath('link.json'))))).ToBe(0);
  WriteCommandLineOutputFile(HostPath('link.json'),
    TEncoding.UTF8.GetBytes('through'));
  Expect<string>(ReadHostText('real.json')).ToBe('through');
  Expect<Boolean>(HostPathIsSymlink(HostPath('link.json'))).ToBe(True);
  {$ENDIF}
end;


procedure TSandboxHostInputsTests.TestCommandLineOutputNeverWaitsOnAFifo;
{$IFDEF UNIX}
var
  Message: string;
{$ENDIF}
begin
  {$IFDEF UNIX}
  { Opened for reading, a FIFO would wait for a writer; opened to write,
    for a reader. Nobody reads this one, so the write fails at once. }
  Expect<Integer>(FpMkfifo(PAnsiChar(AnsiString(HostPath('fifo'))),
    FIFO_MODE)).ToBe(0);
  Message := '';
  try
    WriteCommandLineOutputFile(HostPath('fifo'), TEncoding.UTF8.GetBytes('x'));
  except
    on E: EInOutError do
      Message := E.Message;
  end;
  Expect<string>(Message).ToBe(HostPath('fifo') +
    ': no process is reading this FIFO');
  {$ELSE}
  { Windows has no FIFOs in the filesystem. }
  Expect<Boolean>(True).ToBe(True);
  {$ENDIF}
end;

procedure TSandboxHostInputsTests.TestPinnedInputReplacedByADirectoryWritesNothing;
var
  Pin: TSandboxHostPin;
  Problem: string;
  Baseline: TSandboxVirtualFileSystem;
  Report: TStringList;
begin
  WriteHostFile('project/out/f.txt', 'orig');
  Expect<Boolean>(TryPinBeneath(HostPath('project'), HostPath('project/out'),
    Pin, Problem)).ToBe(True);
  FInputs.CopyIn(HostPath('project/out'), '/out', True, Pin);
  Baseline := FFs.Fork;
  Report := TStringList.Create;
  try
    FFs.WriteAllText('/out/f.txt', 'NEW');
    { During the run the input is moved away and a new, real directory takes
      its name: the route still leads to a directory, but not the one that
      was copied. }
    Expect<Boolean>(RenameFile(HostPath('project/out'),
      HostPath('project/out.real'))).ToBe(True);
    ForceDirectories(HostPath('project/out'));
    Expect<Boolean>(FInputs.ApplyWriteBack(FInputs.PlanWriteBack(Baseline),
      Report)).ToBe(False);
    Expect<Boolean>(FileExists(HostPath('project/out/f.txt'))).ToBe(False);
    Expect<string>(ReadHostText('project/out.real/f.txt')).ToBe('orig');
    Expect<Boolean>(Report.IndexOf('write-back: ' + HostPath('project/out') +
      ' was replaced during the run; nothing written') >= 0).ToBe(True);
  finally
    Report.Free;
    Baseline.Free;
  end;
end;


procedure TSandboxHostInputsTests.TestInputReplacedDuringCopyWritesNothing;
var
  Clock: TSwapDirectoryClock;
  Fs, Baseline: TSandboxVirtualFileSystem;
  Inputs: TSandboxHostInputs;
  Report: TStringList;
begin
  WriteHostFile('out/a.txt', 'orig');
  Clock := TSwapDirectoryClock.Create;
  Fs := TSandboxVirtualFileSystem.Create(SWAP_TEST_QUOTA_BYTES, Clock);
  Inputs := TSandboxHostInputs.Create(Fs);
  Baseline := nil;
  Report := TStringList.Create;
  try
    { The input is moved away and a new directory takes its name after the
      copy has begun: write-back must compare against the directory the copy
      started from, not the one that had the name when the copy ended. }
    { With /out already there, the first tick is the file write, which comes
      after the host file was read: the swap lands between reading the input
      and the end of the copy. }
    Fs.MakeDirectory('/out', True);
    Clock.Arm(HostPath('out'));
    {$IFDEF UNIX}
    Inputs.CopyIn(HostPath('out'), '/out', True);
    {$ELSE}
    { Windows will not rename a directory while the copy is listing it, so
      there the file is copied on its own and its directory is swapped once
      the file has been read and closed. }
    Inputs.CopyIn(HostPath('out/a.txt'), '/out/', True);
    {$ENDIF}
    Expect<Boolean>(DirectoryExists(HostPath('out.real'))).ToBe(True);
    Expect<string>(Fs.ReadAllText('/out/a.txt')).ToBe('orig');
    Baseline := Fs.Fork;
    Fs.WriteAllText('/out/a.txt', 'NEW');
    Expect<Boolean>(Inputs.ApplyWriteBack(Inputs.PlanWriteBack(Baseline),
      Report)).ToBe(False);
    Expect<Boolean>(FileExists(HostPath('out/a.txt'))).ToBe(False);
    Expect<string>(ReadHostText('out.real/a.txt')).ToBe('orig');
    Expect<Boolean>(Report.IndexOf('write-back: ' + HostPath('out') +
      ' was replaced during the run; nothing written') >= 0).ToBe(True);
  finally
    Report.Free;
    Baseline.Free;
    Inputs.Free;
    Fs.Free;
    Clock.Free;
  end;
end;

procedure TSandboxHostInputsTests.TestPinnedInputReplacedDuringCopyWritesNothing;
var
  Clock: TSwapDirectoryClock;
  Fs, Baseline: TSandboxVirtualFileSystem;
  Inputs: TSandboxHostInputs;
  Report: TStringList;
  Pin: TSandboxHostPin;
  Problem: string;
begin
  WriteHostFile('project/out/a.txt', 'orig');
  Expect<Boolean>(TryPinBeneath(HostPath('project'), HostPath('project/out'),
    Pin, Problem)).ToBe(True);
  Clock := TSwapDirectoryClock.Create;
  Fs := TSandboxVirtualFileSystem.Create(SWAP_TEST_QUOTA_BYTES, Clock);
  Inputs := TSandboxHostInputs.Create(Fs);
  Baseline := nil;
  Report := TStringList.Create;
  try
    Fs.MakeDirectory('/out', True);
    Clock.Arm(HostPath('project/out'));
    {$IFDEF UNIX}
    Inputs.CopyIn(HostPath('project/out'), '/out', True, Pin);
    {$ELSE}
    { As in TestInputReplacedDuringCopyWritesNothing: a file input, pinned at
      the same directory. }
    Inputs.CopyIn(HostPath('project/out/a.txt'), '/out/', True, Pin);
    {$ENDIF}
    Expect<Boolean>(DirectoryExists(HostPath('project/out.real'))).ToBe(True);
    Expect<string>(Fs.ReadAllText('/out/a.txt')).ToBe('orig');
    Baseline := Fs.Fork;
    Fs.WriteAllText('/out/a.txt', 'NEW');
    Expect<Boolean>(Inputs.ApplyWriteBack(Inputs.PlanWriteBack(Baseline),
      Report)).ToBe(False);
    Expect<Boolean>(FileExists(HostPath('project/out/a.txt'))).ToBe(False);
    Expect<string>(ReadHostText('project/out.real/a.txt')).ToBe('orig');
    Expect<Boolean>(Report.IndexOf('write-back: ' + HostPath('project/out') +
      ' was replaced during the run; nothing written') >= 0).ToBe(True);
  finally
    Report.Free;
    Baseline.Free;
    Inputs.Free;
    Fs.Free;
    Clock.Free;
  end;
end;

procedure TSandboxHostInputsTests.TestConfigFileInputTurnedDirectoryWritesNothing;
var
  Pin: TSandboxHostPin;
  Problem: string;
  Baseline: TSandboxVirtualFileSystem;
  Report: TStringList;
begin
  { Checked as a file, so pinned at its directory, project/a; by the copy it
    is a directory. Its paths must not be written under project/a. }
  WriteHostFile('project/a/out', 'a file');
  Expect<Boolean>(TryPinBeneath(HostPath('project'), HostPath('project/a'),
    Pin, Problem)).ToBe(True);
  Expect<Boolean>(DeleteFile(HostPath('project/a/out'))).ToBe(True);
  WriteHostFile('project/a/out/f.txt', 'orig');
  FInputs.CopyIn(HostPath('project/a/out'), '/out', True, Pin);
  Baseline := FFs.Fork;
  Report := TStringList.Create;
  try
    FFs.WriteAllText('/out/f.txt', 'NEW');
    Expect<Boolean>(FInputs.ApplyWriteBack(FInputs.PlanWriteBack(Baseline),
      Report)).ToBe(False);
    Expect<Boolean>(FileExists(HostPath('project/a/f.txt'))).ToBe(False);
    Expect<string>(ReadHostText('project/a/out/f.txt')).ToBe('orig');
    Expect<Boolean>(Report.IndexOf('write-back: ' + HostPath('project/a/out') +
      ' could not be pinned when it was copied (it is not the directory its ' +
      'config entry was checked against); nothing written') >= 0).ToBe(True);
  finally
    Report.Free;
    Baseline.Free;
  end;
end;

procedure TSandboxHostInputsTests.TestUnpinnedInputStopsAllWriteBack;
{$IFDEF UNIX}
var
  Pin: TSandboxHostPin;
  Problem: string;
  Baseline: TSandboxVirtualFileSystem;
  Report: TStringList;
{$ENDIF}
begin
  {$IFDEF UNIX}
  { One config input's route is a link from before the copy until after the
    run; another input is fine. A half-applied write-back is worse than
    none, so neither is written. }
  WriteHostFile('project/a/out/f.txt', 'orig');
  WriteHostFile('evil/out/f.txt', 'evil-orig');
  WriteHostFile('other/g.txt', 'orig');
  Expect<Boolean>(TryPinBeneath(HostPath('project'), HostPath('project/a/out'),
    Pin, Problem)).ToBe(True);
  Expect<Boolean>(RenameFile(HostPath('project/a'), HostPath('project/a.real')))
    .ToBe(True);
  Expect<Integer>(FpSymlink(PAnsiChar(AnsiString(HostPath('evil'))),
    PAnsiChar(AnsiString(HostPath('project/a'))))).ToBe(0);
  FInputs.CopyIn(HostPath('project/a/out'), '/out', True, Pin);
  FInputs.CopyIn(HostPath('other'), '/other', True);
  Baseline := FFs.Fork;
  Report := TStringList.Create;
  try
    FFs.WriteAllText('/out/f.txt', 'PWNED');
    FFs.WriteAllText('/other/g.txt', 'NEW');
    Expect<Boolean>(FInputs.ApplyWriteBack(FInputs.PlanWriteBack(Baseline),
      Report)).ToBe(False);
    Expect<string>(ReadHostText('evil/out/f.txt')).ToBe('evil-orig');
    Expect<string>(ReadHostText('project/a.real/out/f.txt')).ToBe('orig');
    Expect<string>(ReadHostText('other/g.txt')).ToBe('orig');
    Expect<string>(Report[Report.Count - 1]).ToBe(
      'write-back: 0 file(s) written, 2 skipped');
  finally
    Report.Free;
    Baseline.Free;
  end;
  {$ELSE}
  { The scenario needs symbolic links, which Windows creates only with
    elevated rights. }
  Expect<Boolean>(True).ToBe(True);
  {$ENDIF}
end;

procedure TSandboxHostInputsTests.TestDirectoryIdentityTellsDirectoriesApart;
var
  First, Again, Other: THostDirectoryIdentity;
begin
  ForceDirectories(HostPath('one'));
  ForceDirectories(HostPath('two'));
  Expect<Boolean>(TryHostDirectoryIdentity(HostPath('one'), First)).ToBe(True);
  Expect<Boolean>(TryHostDirectoryIdentity(HostPath('one'), Again)).ToBe(True);
  Expect<Boolean>(TryHostDirectoryIdentity(HostPath('two'), Other)).ToBe(True);
  { POSIX stat and Windows FileIdInfo both answer on the test hosts. }
  Expect<Boolean>(First.Known).ToBe(True);
  Expect<Boolean>(First.Unavailable).ToBe(False);
  Expect<Boolean>(SameDirectoryIdentity(Again, First)).ToBe(True);
  Expect<Boolean>(SameDirectoryIdentity(Other, First)).ToBe(False);
  Expect<string>(HostDirectoryIdentityProblem(HostPath('one'), First)).ToBe('');
end;

procedure TSandboxHostInputsTests.TestUnavailableIdentityMatchesNothing;
var
  Unidentified, Known, Unknown: THostDirectoryIdentity;
begin
  ForceDirectories(HostPath('one'));
  Expect<Boolean>(TryHostDirectoryIdentity(HostPath('one'), Known)).ToBe(True);
  Unidentified := Default(THostDirectoryIdentity);
  Unidentified.Unavailable := True;
  Unknown := Default(THostDirectoryIdentity);
  { Unlike an identity the host cannot give at all (Known False), which
    matches anything, an unavailable one matches nothing, even itself. }
  Expect<Boolean>(SameDirectoryIdentity(Known, Unknown)).ToBe(True);
  Expect<Boolean>(SameDirectoryIdentity(Known, Unidentified)).ToBe(False);
  Expect<Boolean>(SameDirectoryIdentity(Unidentified, Known)).ToBe(False);
  Expect<Boolean>(SameDirectoryIdentity(Unidentified, Unidentified))
    .ToBe(False);
  Expect<Boolean>(Pos('Windows gives no file ID for ' + HostPath('one'),
    HostDirectoryIdentityProblem(HostPath('one'), Unidentified)) = 1)
    .ToBe(True);
end;

procedure TSandboxHostInputsTests.TestOutputFileRefusesUnidentifiedDirectory;
var
  Pin: TSandboxHostPin;
  Output: TSandboxHostOutputFile;
  Problem: string;
begin
  ForceDirectories(HostPath('dd'));
  Pin := PinUnderRoot('dd/diff.json');
  { As when GetFileInformationByHandleEx(FileIdInfo) fails for the root. }
  Pin.RootIdentity := Default(THostDirectoryIdentity);
  Pin.RootIdentity.Unavailable := True;
  Output := TSandboxHostOutputFile.Create(HostPath('dd/diff.json'), Pin);
  Expect<Boolean>(Output.Write(TEncoding.UTF8.GetBytes('{}'), Problem))
    .ToBe(False);
  Expect<Boolean>(Pos('GetFileInformationByHandleEx FileIdInfo failed',
    Problem) > 0).ToBe(True);
  Expect<Boolean>(FileExists(HostPath('dd/diff.json'))).ToBe(False);
end;

procedure TSandboxHostInputsTests.TestUnidentifiedInputGetsNothingWritten;
var
  Pin: TSandboxHostPin;
  Problem: string;
  Baseline: TSandboxVirtualFileSystem;
  Report: TStringList;
  I: Integer;
  Refused: Boolean;
begin
  WriteHostFile('project/out/f.txt', 'orig');
  WriteHostFile('other/g.txt', 'orig');
  Expect<Boolean>(TryPinBeneath(HostPath('project'), HostPath('project/out'),
    Pin, Problem)).ToBe(True);
  Pin.RootIdentity := Default(THostDirectoryIdentity);
  Pin.RootIdentity.Unavailable := True;
  FInputs.CopyIn(HostPath('project/out'), '/out', True, Pin);
  FInputs.CopyIn(HostPath('other'), '/other', True);
  Baseline := FFs.Fork;
  Report := TStringList.Create;
  try
    FFs.WriteAllText('/out/f.txt', 'NEW');
    FFs.WriteAllText('/other/g.txt', 'NEW');
    Expect<Boolean>(FInputs.ApplyWriteBack(FInputs.PlanWriteBack(Baseline),
      Report)).ToBe(False);
    { The unidentified input is refused with the reason; the other input is
      still written. }
    Expect<string>(ReadHostText('project/out/f.txt')).ToBe('orig');
    Expect<string>(ReadHostText('other/g.txt')).ToBe('NEW');
    Refused := False;
    for I := 0 to Report.Count - 1 do
      if (Pos('write-back: ' + HostPath('project/out/f.txt') + ': Windows ' +
         'gives no file ID for ', Report[I]) = 1) then
        Refused := True;
    Expect<Boolean>(Refused).ToBe(True);
  finally
    Report.Free;
    Baseline.Free;
  end;
end;


{ The root of the filesystem the test files live on: `/`, or on Windows that
  drive's root, such as `C:\`. It is taken from the canonical path, which is
  the one a pin compares against, so a temporary directory that reaches
  another drive through a junction still lies under it. Nothing is written
  at the root itself; it is only the expected answer. }
function TSandboxHostInputsTests.FilesystemRoot: string;
var
  Canonical: string;
begin
  Canonical := CanonicalHostPath(FRoot);
  if Canonical = '' then
    Canonical := FRoot;
  Result := IncludeTrailingPathDelimiter(ExtractFileDrive(Canonical));
end;

procedure TSandboxHostInputsTests.TestInputDirectlyUnderARootHasTheRootAsItsDirectory;
var
  Origin: TSandboxHostOrigin;
begin
  { Stripping the separator from the root would leave `''` (or `C:`), which
    name the working directory (or the drive's): a file written back there
    would replace one the user never named. }
  Origin := Default(TSandboxHostOrigin);
  Origin.HostPath := FilesystemRoot + 'f.txt';
  Origin.IsDirectory := False;
  Expect<string>(OriginRootPath(Origin)).ToBe(FilesystemRoot);
  Origin.HostPath := FilesystemRoot;
  Origin.IsDirectory := True;
  Expect<string>(OriginRootPath(Origin)).ToBe(FilesystemRoot);
  Origin.HostPath := HostPath('in/f.txt');
  Origin.IsDirectory := False;
  Expect<string>(OriginRootPath(Origin)).ToBe(HostPath('in'));
end;

function TRecordingHostInputs.RecordOrigin(const AHostPath,
  ASandboxPath: string; const AIsDirectory: Boolean;
  const APin: TSandboxHostPin): TSandboxHostOrigin;
begin
  Result := TakeOrigin(AHostPath, ASandboxPath, AIsDirectory, True, APin);
  AddOrigin(Result);
end;

procedure TSandboxHostInputsTests.TestCopiedRootMapsItsFilesBothWays;
var
  Inputs: TRecordingHostInputs;
  Origin: TSandboxHostOrigin;
  Baseline: TSandboxVirtualFileSystem;
  Plan: TSandboxWriteBackPlan;
  Canonical, Below, SandboxPath, Path: string;
begin
  { As `--copy-rw /=/`: an entry file under the root runs at its path below
    the root, and a file the run changes maps back to the same host path. }
  WriteHostFile('in/d.js', 'entry');
  Canonical := CanonicalHostPath(HostPath('in/d.js'));
  Below := Copy(Canonical, Length(FilesystemRoot) + 1, MaxInt);
  Inputs := TRecordingHostInputs.Create(FFs);
  Baseline := nil;
  try
    Origin := Inputs.RecordOrigin(FilesystemRoot, '/', True,
      Default(TSandboxHostPin));
    Expect<string>(Origin.HostPath).ToBe(FilesystemRoot);
    Expect<string>(Origin.WriteRoot).ToBe(FilesystemRoot);
    Expect<string>(Origin.IdentityProblem).ToBe('');

    Expect<Boolean>(Inputs.SandboxPathOfHostFile(HostPath('in/d.js'),
      SandboxPath)).ToBe(True);
    Expect<string>(SandboxPath).ToBe('/' + StringReplace(Below, PathDelim,
      '/', [rfReplaceAll]));
    Expect<Boolean>(Inputs.HostPathForSandboxPath(SandboxPath, Origin, Path))
      .ToBe(True);
    Expect<string>(Path).ToBe(Canonical);

    Baseline := FFs.Fork;
    FFs.MakeDirectory(Copy(SandboxPath, 1, LastCharIndex('/', SandboxPath) -
      1), True);
    FFs.WriteAllText(SandboxPath, 'changed');
    Plan := Inputs.PlanWriteBack(Baseline);
    Expect<Integer>(Length(Plan)).ToBe(1);
    Expect<string>(Plan[0].HostPath).ToBe(Canonical);
    Expect<string>(Plan[0].RelativePath).ToBe(Below);
    Expect<Boolean>(Plan[0].Action = swaWrite).ToBe(True);
  finally
    Baseline.Free;
    Inputs.Free;
  end;
end;

procedure TSandboxHostInputsTests.TestPinAtARootItselfIdentifiesTheRoot;
var
  Inputs: TRecordingHostInputs;
  Pin: TSandboxHostPin;
  Problem: string;
  Origin: TSandboxHostOrigin;
begin
  { A config at the root naming the root, or a file directly under it: the
    pin's route is empty and leads to the root itself. }
  Expect<Boolean>(TryPinBeneath(FilesystemRoot, FilesystemRoot, Pin,
    Problem)).ToBe(True);
  Expect<string>(Pin.Root).ToBe(FilesystemRoot);
  Expect<string>(Pin.Route).ToBe('');
  Inputs := TRecordingHostInputs.Create(FFs);
  try
    Origin := Inputs.RecordOrigin(FilesystemRoot, '/', True, Pin);
    Expect<string>(Origin.IdentityProblem).ToBe('');
    Origin := Inputs.RecordOrigin(FilesystemRoot + 'f.txt', '/f.txt', False,
      Pin);
    Expect<string>(Origin.IdentityProblem).ToBe('');
    Expect<string>(OriginRootPath(Origin)).ToBe(FilesystemRoot);
  finally
    Inputs.Free;
  end;
end;

procedure TSandboxHostInputsTests.TestPathBelowARootKeepsItsFirstCharacter;
begin
  { Copy-in looks up an entry file under a copied root, write-back writes
    under a root, and a pin records its route from one: counting a separator
    after the root as well as the root's own would drop `w` from `work`. }
  Expect<string>(HostPathBelow(FilesystemRoot + 'work' + PathDelim + 'd.js',
    FilesystemRoot)).ToBe('work' + PathDelim + 'd.js');
  Expect<string>(HostPathBelow(FilesystemRoot + 'f.txt', FilesystemRoot))
    .ToBe('f.txt');
  Expect<string>(HostPathBelow(FilesystemRoot, FilesystemRoot)).ToBe('');
  Expect<string>(HostPathBelow(HostPath('in/sub/f.txt'), HostPath('in')))
    .ToBe('sub' + PathDelim + 'f.txt');
  Expect<string>(HostPathBelow(HostPath('in'), HostPath('in'))).ToBe('');
end;

procedure TSandboxHostInputsTests.TestInputPinnedAtARootWritesBackUnderIt;
var
  Pin: TSandboxHostPin;
  Problem: string;
  Baseline: TSandboxVirtualFileSystem;
  Report: TStringList;
begin
  WriteHostFile('rw/f.txt', 'orig');
  Expect<Boolean>(TryPinBeneath(FilesystemRoot, HostPath('rw'), Pin,
    Problem)).ToBe(True);
  Expect<string>(Problem).ToBe('');
  Expect<string>(Pin.Root).ToBe(FilesystemRoot);
  Expect<string>(IncludeTrailingPathDelimiter(Pin.Root) + Pin.Route).ToBe(
    CanonicalHostPath(HostPath('rw')));
  FInputs.CopyIn(HostPath('rw/f.txt'), '/f.txt', True, Pin);
  Baseline := FFs.Fork;
  Report := TStringList.Create;
  try
    FFs.WriteAllText('/f.txt', 'NEW');
    Expect<Boolean>(FInputs.ApplyWriteBack(FInputs.PlanWriteBack(Baseline),
      Report)).ToBe(True);
    Expect<string>(ReadHostText('rw/f.txt')).ToBe('NEW');
  finally
    Report.Free;
    Baseline.Free;
  end;
end;

const
  CP_LATIN1 = 28591;
  LATIN_SMALL_E_ACUTE = Char($00E9);
  LATIN_SMALL_U_DIAERESIS = Char($00FC);
  HIGH_SURROGATE_FIRST = Char($D800);
  HIGH_SURROGATE_SECOND = Char($D801);
  CANNOT_SPELL = ' has a character in its name that this locale''s ' +
    'encoding cannot spell, skipped (run under a UTF-8 locale to write it ' +
    'back)';
  UNPAIRED_SURROGATE = ' has an unpaired surrogate in its name, which no ' +
    'host file name spells, skipped';

{ The names in the host directory ARelativePath as the host has them, each
  byte above 7F written as \xHH, sorted and comma-separated: the bytes a
  write sent, whatever the code page would make of them. The directory's
  own path is ASCII. }
function TSandboxHostInputsTests.HostEntries(
  const ARelativePath: string): string;
var
  SearchRec: TRawByteSearchRec;
  Names: TStringList;
  Name: string;
  I: Integer;
begin
  Names := TStringList.Create;
  try
    if FindFirst(RawByteString(IncludeTrailingPathDelimiter(
      HostPath(ARelativePath)) + '*'), faAnyFile, SearchRec) = 0 then
    begin
      repeat
        if (SearchRec.Name = '.') or (SearchRec.Name = '..') then
          Continue;
        Name := '';
        for I := 1 to Length(SearchRec.Name) do
          if Ord(SearchRec.Name[I]) < $80 then
            Name := Name + Char(Ord(SearchRec.Name[I]))
          else
            Name := Name + '\x' + IntToHex(Ord(SearchRec.Name[I]), 2);
        Names.Add(Name);
      until FindNext(SearchRec) <> 0;
      FindClose(SearchRec);
    end;
    Names.Sort;
    Result := Names.CommaText;
  finally
    Names.Free;
  end;
end;

procedure TSandboxHostInputsTests.TestWriteBackSkipsNamesTheCodePageCannotSpell;
var
  Baseline: TSandboxVirtualFileSystem;
  Plan: TSandboxWriteBackPlan;
  Report: TStringList;
  Saved: TProcessCodePages;
  Written: Boolean;
begin
  WriteHostFile('rw/keep.txt', 'keep');
  FInputs.CopyIn(HostPath('rw'), '/rw', True);
  Baseline := FFs.Fork;
  Report := TStringList.Create;
  try
    { an ASCII file-system code page, which no locale gives a process since
      ADR 0340; the guard still refuses what it would mangle }
    Saved := UseFileSystemCodePage(CP_ASCII);
    try
      FFs.WriteAllText('/rw/' + LATIN_SMALL_E_ACUTE + '.txt', 'a');
      FFs.WriteAllText('/rw/' + LATIN_SMALL_U_DIAERESIS + '.txt', 'bb');
      FFs.MakeDirectory('/rw/' + LATIN_SMALL_E_ACUTE);
      FFs.WriteAllText('/rw/' + LATIN_SMALL_E_ACUTE + '/inner.txt', 'd');
      FFs.WriteAllText('/rw/plain.txt', 'ccc');
      Plan := FInputs.PlanWriteBack(Baseline);
      Expect<Integer>(Length(Plan)).ToBe(4);
      Expect<string>(Plan[0].SandboxPath).ToBe('/rw/plain.txt');
      Expect<Boolean>(Plan[0].Action = swaWrite).ToBe(True);
      Expect<string>(Plan[1].SandboxPath).ToBe('/rw/' + LATIN_SMALL_E_ACUTE +
        '.txt');
      Expect<Boolean>(Plan[1].Action = swaSkipNameNotInCodePage).ToBe(True);
      Expect<string>(Plan[2].SandboxPath).ToBe('/rw/' + LATIN_SMALL_E_ACUTE +
        '/inner.txt');
      Expect<Boolean>(Plan[2].Action = swaSkipNameNotInCodePage).ToBe(True);
      Expect<string>(Plan[3].SandboxPath).ToBe('/rw/' +
        LATIN_SMALL_U_DIAERESIS + '.txt');
      Expect<Boolean>(Plan[3].Action = swaSkipNameNotInCodePage).ToBe(True);
      Written := FInputs.ApplyWriteBack(Plan, Report);
    finally
      RestoreProcessCodePages(Saved);
    end;
    Expect<Boolean>(Written).ToBe(False);
    Expect<string>(HostEntries('rw')).ToBe('keep.txt,plain.txt');
    Expect<string>(ReadHostText('rw/plain.txt')).ToBe('ccc');
    Expect<Integer>(Report.Count).ToBe(5);
    { each report line gives the reason the name was skipped }
    Expect<Boolean>(Pos(CANNOT_SPELL, Report[0]) > 0).ToBe(True);
    Expect<Boolean>(Pos(CANNOT_SPELL, Report[1]) > 0).ToBe(True);
    Expect<Boolean>(Pos(CANNOT_SPELL, Report[2]) > 0).ToBe(True);
    Expect<string>(Report[3]).ToBe('write-back: ' + HostPath('rw/plain.txt'));
    Expect<string>(Report[4]).ToBe(
      'write-back: 1 file(s) written, 3 skipped');
  finally
    Report.Free;
    Baseline.Free;
  end;
end;

procedure TSandboxHostInputsTests.TestWriteBackSkipsNamesWithAnUnpairedSurrogate;
var
  Baseline: TSandboxVirtualFileSystem;
  Plan: TSandboxWriteBackPlan;
  Report: TStringList;
  Saved: TProcessCodePages;
  Written: Boolean;
begin
  ForceDirectories(HostPath('rw'));
  FInputs.CopyIn(HostPath('rw'), '/rw', True);
  Baseline := FFs.Fork;
  Report := TStringList.Create;
  try
    Saved := UseProcessCodePage(CP_UTF8);
    try
      FFs.WriteAllText('/rw/' + HIGH_SURROGATE_FIRST + '.txt', 'a');
      FFs.WriteAllText('/rw/' + HIGH_SURROGATE_SECOND + '.txt', 'bb');
      Plan := FInputs.PlanWriteBack(Baseline);
      Expect<Integer>(Length(Plan)).ToBe(2);
      Expect<string>(Plan[0].SandboxPath).ToBe('/rw/' + HIGH_SURROGATE_FIRST +
        '.txt');
      Expect<Boolean>(Plan[0].Action = swaSkipNameUnpairedSurrogate).ToBe(True);
      Expect<string>(Plan[1].SandboxPath).ToBe('/rw/' +
        HIGH_SURROGATE_SECOND + '.txt');
      Expect<Boolean>(Plan[1].Action = swaSkipNameUnpairedSurrogate).ToBe(True);
      Written := FInputs.ApplyWriteBack(Plan, Report);
    finally
      RestoreProcessCodePages(Saved);
    end;
    Expect<Boolean>(Written).ToBe(False);
    Expect<string>(HostEntries('rw')).ToBe('');
    Expect<Integer>(Report.Count).ToBe(3);
    Expect<Boolean>(Pos(UNPAIRED_SURROGATE, Report[0]) > 0).ToBe(True);
    Expect<Boolean>(Pos(UNPAIRED_SURROGATE, Report[1]) > 0).ToBe(True);
    Expect<string>(Report[2]).ToBe(
      'write-back: 0 file(s) written, 2 skipped');
  finally
    Report.Free;
    Baseline.Free;
  end;
end;

procedure TSandboxHostInputsTests.TestWriteBackWritesNamesTheCodePageSpells;
var
  Baseline: TSandboxVirtualFileSystem;
  Plan: TSandboxWriteBackPlan;
  Report: TStringList;
  Saved: TProcessCodePages;
  Written: Boolean;
begin
  ForceDirectories(HostPath('rw'));
  FInputs.CopyIn(HostPath('rw'), '/rw', True);
  Baseline := FFs.Fork;
  Report := TStringList.Create;
  try
    { a single-byte file-system code page that has U+00E9 }
    Saved := UseFileSystemCodePage(CP_LATIN1);
    try
      FFs.WriteAllText('/rw/' + LATIN_SMALL_E_ACUTE + '.txt', 'a');
      Plan := FInputs.PlanWriteBack(Baseline);
      Expect<Integer>(Length(Plan)).ToBe(1);
      Expect<Boolean>(Plan[0].Action = swaWrite).ToBe(True);
      Written := FInputs.ApplyWriteBack(Plan, Report);
    finally
      RestoreProcessCodePages(Saved);
    end;
    Expect<Boolean>(Written).ToBe(True);
    { the write sends a name's UTF-8 bytes whatever the code page }
    Expect<string>(HostEntries('rw')).ToBe('\xC3\xA9.txt');
    Expect<string>(Report[Report.Count - 1]).ToBe(
      'write-back: 1 file(s) written, 0 skipped');
  finally
    Report.Free;
    Baseline.Free;
  end;
end;

procedure TSandboxHostInputsTests.TestWriteBackJudgesOnlyTheNamesBelowTheInput;
var
  Baseline: TSandboxVirtualFileSystem;
  Plan: TSandboxWriteBackPlan;
  Report: TStringList;
  Saved: TProcessCodePages;
  Mount: string;
  Written: Boolean;
begin
  { an input at a sandbox path that itself holds an unpaired surrogate, as
    a config file's copy-rw entry can name one }
  Mount := '/m' + HIGH_SURROGATE_FIRST;
  ForceDirectories(HostPath('rw'));
  FInputs.CopyIn(HostPath('rw'), Mount, True);
  Baseline := FFs.Fork;
  Report := TStringList.Create;
  try
    { an ASCII file-system code page, which no locale gives a process since
      ADR 0340; the guard still refuses what it would mangle }
    Saved := UseFileSystemCodePage(CP_ASCII);
    try
      FFs.WriteAllText(Mount + '/' + LATIN_SMALL_E_ACUTE + '.txt', 'a');
      FFs.WriteAllText(Mount + '/plain.txt', 'bb');
      Plan := FInputs.PlanWriteBack(Baseline);
      Expect<Integer>(Length(Plan)).ToBe(2);
      Expect<string>(Plan[0].SandboxPath).ToBe(Mount + '/plain.txt');
      Expect<Boolean>(Plan[0].Action = swaWrite).ToBe(True);
      Expect<string>(Plan[1].SandboxPath).ToBe(Mount + '/' +
        LATIN_SMALL_E_ACUTE + '.txt');
      Expect<Boolean>(Plan[1].Action = swaSkipNameNotInCodePage).ToBe(True);
      Written := FInputs.ApplyWriteBack(Plan, Report);
    finally
      RestoreProcessCodePages(Saved);
    end;
    Expect<Boolean>(Written).ToBe(False);
    Expect<string>(HostEntries('rw')).ToBe('plain.txt');
    Expect<Integer>(Report.Count).ToBe(3);
    { the reason is the file's own name, not the input's sandbox path }
    Expect<Boolean>(Pos(CANNOT_SPELL, Report[0]) > 0).ToBe(True);
    Expect<Boolean>(Pos(UNPAIRED_SURROGATE, Report[0]) > 0).ToBe(False);
    Expect<string>(Report[1]).ToBe('write-back: ' + HostPath('rw/plain.txt'));
    Expect<string>(Report[2]).ToBe(
      'write-back: 1 file(s) written, 1 skipped');
  finally
    Report.Free;
    Baseline.Free;
  end;
end;

procedure TSandboxHostInputsTests.TestReplacedInputWithOnlyAnUnspellableNameStopsWriteBack;
var
  Baseline: TSandboxVirtualFileSystem;
  Plan: TSandboxWriteBackPlan;
  Report: TStringList;
  Saved: TProcessCodePages;
  Written: Boolean;
begin
  ForceDirectories(HostPath('out'));
  WriteHostFile('other/g.txt', 'orig');
  FInputs.CopyIn(HostPath('out'), '/out', True);
  FInputs.CopyIn(HostPath('other'), '/other', True);
  Baseline := FFs.Fork;
  Report := TStringList.Create;
  try
    { an ASCII file-system code page, which no locale gives a process since
      ADR 0340; the guard still refuses what it would mangle }
    Saved := UseFileSystemCodePage(CP_ASCII);
    try
      FFs.WriteAllText('/out/' + LATIN_SMALL_E_ACUTE + '.txt', 'a');
      FFs.WriteAllText('/other/g.txt', 'NEW');
      Plan := FInputs.PlanWriteBack(Baseline);
      Expect<Integer>(Length(Plan)).ToBe(2);
      Expect<string>(Plan[0].SandboxPath).ToBe('/other/g.txt');
      Expect<Boolean>(Plan[0].Action = swaWrite).ToBe(True);
      Expect<string>(Plan[1].SandboxPath).ToBe('/out/' + LATIN_SMALL_E_ACUTE +
        '.txt');
      Expect<Boolean>(Plan[1].Action = swaSkipNameNotInCodePage).ToBe(True);
      { During the run the input whose one changed file is skipped for its
        name is moved away and a new directory takes its name. The run still
        changed a file under it, so it counts among the inputs that must be
        the directories that were copied. }
      Expect<Boolean>(RenameFile(HostPath('out'), HostPath('out.real')))
        .ToBe(True);
      ForceDirectories(HostPath('out'));
      Written := FInputs.ApplyWriteBack(Plan, Report);
    finally
      RestoreProcessCodePages(Saved);
    end;
    Expect<Boolean>(Written).ToBe(False);
    Expect<string>(ReadHostText('other/g.txt')).ToBe('orig');
    Expect<string>(HostEntries('out')).ToBe('');
    Expect<Boolean>(Report.IndexOf('write-back: ' + HostPath('out') +
      ' was replaced during the run; nothing written') >= 0).ToBe(True);
    Expect<string>(Report[Report.Count - 1]).ToBe(
      'write-back: 0 file(s) written, 2 skipped');
  finally
    Report.Free;
    Baseline.Free;
  end;
end;

procedure TSandboxHostInputsTests.TestReplacedInputWithOnlyASurrogateNameStopsWriteBack;
var
  Baseline: TSandboxVirtualFileSystem;
  Plan: TSandboxWriteBackPlan;
  Report: TStringList;
  Saved: TProcessCodePages;
  Written: Boolean;
begin
  ForceDirectories(HostPath('out'));
  WriteHostFile('other/g.txt', 'orig');
  FInputs.CopyIn(HostPath('out'), '/out', True);
  FInputs.CopyIn(HostPath('other'), '/other', True);
  Baseline := FFs.Fork;
  Report := TStringList.Create;
  try
    Saved := UseProcessCodePage(CP_UTF8);
    try
      FFs.WriteAllText('/out/' + HIGH_SURROGATE_FIRST + '.txt', 'a');
      FFs.WriteAllText('/other/g.txt', 'NEW');
      Plan := FInputs.PlanWriteBack(Baseline);
      Expect<Integer>(Length(Plan)).ToBe(2);
      Expect<string>(Plan[0].SandboxPath).ToBe('/other/g.txt');
      Expect<Boolean>(Plan[0].Action = swaWrite).ToBe(True);
      Expect<string>(Plan[1].SandboxPath).ToBe('/out/' + HIGH_SURROGATE_FIRST +
        '.txt');
      Expect<Boolean>(Plan[1].Action = swaSkipNameUnpairedSurrogate).ToBe(True);
      { as above, with the other reason a name is skipped for }
      Expect<Boolean>(RenameFile(HostPath('out'), HostPath('out.real')))
        .ToBe(True);
      ForceDirectories(HostPath('out'));
      Written := FInputs.ApplyWriteBack(Plan, Report);
    finally
      RestoreProcessCodePages(Saved);
    end;
    Expect<Boolean>(Written).ToBe(False);
    Expect<string>(ReadHostText('other/g.txt')).ToBe('orig');
    Expect<string>(HostEntries('out')).ToBe('');
    Expect<Boolean>(Report.IndexOf('write-back: ' + HostPath('out') +
      ' was replaced during the run; nothing written') >= 0).ToBe(True);
    Expect<string>(Report[Report.Count - 1]).ToBe(
      'write-back: 0 file(s) written, 2 skipped');
  finally
    Report.Free;
    Baseline.Free;
  end;
end;

procedure TSandboxHostInputsTests.TestWriteBackPlanFoldsASCIICase;
var
  Baseline: TSandboxVirtualFileSystem;
  Plan: TSandboxWriteBackPlan;
begin
  ForceDirectories(HostPath('rw'));
  FInputs.CopyIn(HostPath('rw'), '/rw', True);
  Baseline := FFs.Fork;
  try
    FFs.WriteAllText('/rw/b.txt', 'b');
    FFs.WriteAllText('/rw/Z.txt', 'Z');
    FFs.WriteAllText('/rw/_.txt', '_');
    FFs.WriteAllText('/rw/A.txt', 'A');
    FFs.WriteAllText('/rw/' + LATIN_SMALL_E_ACUTE + '.txt', 'e');
    { three names that are one once ASCII case is folded keep code point
      order among themselves }
    FFs.WriteAllText('/rw/ab.txt', '1');
    FFs.WriteAllText('/rw/aB.txt', '2');
    FFs.WriteAllText('/rw/Ab.txt', '3');
    Plan := FInputs.PlanWriteBack(Baseline);
    Expect<Integer>(Length(Plan)).ToBe(8);
    Expect<string>(Plan[0].SandboxPath).ToBe('/rw/_.txt');
    Expect<string>(Plan[1].SandboxPath).ToBe('/rw/A.txt');
    Expect<string>(Plan[2].SandboxPath).ToBe('/rw/Ab.txt');
    Expect<string>(Plan[3].SandboxPath).ToBe('/rw/aB.txt');
    Expect<string>(Plan[4].SandboxPath).ToBe('/rw/ab.txt');
    Expect<string>(Plan[5].SandboxPath).ToBe('/rw/b.txt');
    Expect<string>(Plan[6].SandboxPath).ToBe('/rw/Z.txt');
    Expect<string>(Plan[7].SandboxPath).ToBe('/rw/' + LATIN_SMALL_E_ACUTE +
      '.txt');
  finally
    Baseline.Free;
  end;
end;

const
  CP_LATIN9 = 28605;
  EURO_SIGN = Char($20AC);
  CANNOT_SPELL_PATH = ' has a character in its path that this locale''s ' +
    'encoding cannot spell, skipped (run under a UTF-8 locale to write it ' +
    'back)';

{ WriteHostFile with the name's UTF-8 bytes, whatever the process's code
  page is while the tests run. }
procedure TSandboxHostInputsTests.WriteHostFileByUTF8Name(const ARelativePath,
  AText: string);
var
  Saved: TProcessCodePages;
begin
  Saved := UseProcessCodePage(CP_UTF8);
  try
    WriteHostFile(ARelativePath, AText);
  finally
    RestoreProcessCodePages(Saved);
  end;
end;

{ ReadHostText with the name's UTF-8 bytes, whatever the locale's code page
  is while the tests run. }
function TSandboxHostInputsTests.ReadHostTextByUTF8Name(
  const ARelativePath: string): string;
var
  Saved: TProcessCodePages;
begin
  Saved := UseProcessCodePage(CP_UTF8);
  try
    Result := ReadHostText(ARelativePath);
  finally
    RestoreProcessCodePages(Saved);
  end;
end;

{ The names in the sandbox directory ADirectory of AFs, comma-separated. }
function SandboxNames(const AFs: TSandboxVirtualFileSystem;
  const ADirectory: string): string;
var
  Listing: TSandboxFsStatArray;
  I: Integer;
begin
  Listing := AFs.SnapshotList(ADirectory);
  Result := '';
  for I := 0 to High(Listing) do
  begin
    if I > 0 then
      Result := Result + ',';
    Result := Result + Copy(Listing[I].Path, Length(ADirectory) + 2, MaxInt);
  end;
end;

procedure TSandboxHostInputsTests.TestCopyInReadsANameAsItsUTF8Bytes;
const
  CODE_PAGES: array[0..3] of TSystemCodePage = (CP_UTF8, CP_ASCII, CP_LATIN1,
    CP_LATIN9);
var
  Fs: TSandboxVirtualFileSystem;
  Inputs: TSandboxHostInputs;
  Saved: TProcessCodePages;
  I: Integer;
  Names, Text, Nested: string;
begin
  WriteHostFileByUTF8Name('tree/' + LATIN_SMALL_E_ACUTE + '.txt', 'host');
  WriteHostFileByUTF8Name('tree/d' + LATIN_SMALL_E_ACUTE + '/' + EURO_SIGN +
    '.txt', 'nested');
  for I := 0 to High(CODE_PAGES) do
  begin
    Fs := TSandboxVirtualFileSystem.Create;
    Inputs := TSandboxHostInputs.Create(Fs);
    try
      Saved := UseProcessCodePage(CODE_PAGES[I]);
      try
        Inputs.CopyIn(HostPath('tree'), '/tree', False);
      finally
        RestoreProcessCodePages(Saved);
      end;
      Names := SandboxNames(Fs, '/tree');
      Text := Fs.ReadAllText('/tree/' + LATIN_SMALL_E_ACUTE + '.txt');
      Nested := Fs.ReadAllText('/tree/d' + LATIN_SMALL_E_ACUTE + '/' +
        EURO_SIGN + '.txt');
    finally
      Inputs.Free;
      Fs.Free;
    end;
    { under ISO-8859-1 the name was the two characters U+00C3 U+00A9, and
      under ASCII the copy failed on ??.txt }
    Expect<string>(Names).ToBe('d' + LATIN_SMALL_E_ACUTE + ',' +
      LATIN_SMALL_E_ACUTE + '.txt');
    Expect<string>(Text).ToBe('host');
    Expect<string>(Nested).ToBe('nested');
  end;
end;

procedure TSandboxHostInputsTests.TestWriteBackReachesTheFileACopiedNameCameFrom;
const
  CODE_PAGES: array[0..2] of TSystemCodePage = (CP_LATIN1, CP_LATIN9,
    CP_ASCII);
var
  Fs, Baseline: TSandboxVirtualFileSystem;
  Inputs: TSandboxHostInputs;
  Report: TStringList;
  Saved: TProcessCodePages;
  Listing: TSandboxFsStatArray;
  Plan: TSandboxWriteBackPlan;
  I, J: Integer;
  Written: Boolean;
  Content: string;
begin
  for I := 0 to High(CODE_PAGES) do
  begin
    WriteHostFileByUTF8Name('tree/' + LATIN_SMALL_E_ACUTE + '.txt', 'host');
    Fs := TSandboxVirtualFileSystem.Create;
    Inputs := TSandboxHostInputs.Create(Fs);
    Report := TStringList.Create;
    Baseline := nil;
    try
      Saved := UseProcessCodePage(CODE_PAGES[I]);
      try
        Inputs.CopyIn(HostPath('tree'), '/tree', True);
        Baseline := Fs.Fork;
        { the issue's script: each name it lists gets an edit }
        Listing := Fs.SnapshotList('/tree');
        for J := 0 to High(Listing) do
          Fs.WriteAllText(Listing[J].Path, Fs.ReadAllText(Listing[J].Path) +
            '+edit');
        Plan := Inputs.PlanWriteBack(Baseline);
        Written := Inputs.ApplyWriteBack(Plan, Report);
      finally
        RestoreProcessCodePages(Saved);
      end;
      Content := ReadHostTextByUTF8Name('tree/' + LATIN_SMALL_E_ACUTE +
        '.txt');
      { one file on the host, the one copied in, written back in every
        locale: a file name is UTF-8 in each (ADR 0340), where an ASCII
        locale used to skip it }
      Expect<string>(HostEntries('tree')).ToBe('\xC3\xA9.txt');
      Expect<Integer>(Length(Plan)).ToBe(1);
      Expect<Boolean>(Plan[0].Action = swaWrite).ToBe(True);
      Expect<Boolean>(Written).ToBe(True);
      Expect<string>(Content).ToBe('host+edit');
      { the report names the file that was written }
      Expect<string>(Report[0]).ToBe('write-back: ' + HostPath('tree/' +
        LATIN_SMALL_E_ACUTE + '.txt'));
      Expect<string>(Report[Report.Count - 1]).ToBe(
        'write-back: 1 file(s) written, 0 skipped');
    finally
      Baseline.Free;
      Report.Free;
      Inputs.Free;
      Fs.Free;
    end;
  end;
end;

procedure TSandboxHostInputsTests.TestCopyInRefusesANameThatIsNotUTF8;
{$IF DEFINED(UNIX) AND NOT DEFINED(LAKON) AND NOT DEFINED(DARWIN)}
const
  CODE_PAGES: array[0..2] of TSystemCodePage = (CP_UTF8, CP_LATIN1, CP_ASCII);
  { é as ISO-8859-1 writes it, the one byte E9, then .txt }
  NAME_NOT_UTF8: array[0..4] of Byte = ($E9, Ord('.'), Ord('t'), Ord('x'),
    Ord('t'));
var
  Saved: TProcessCodePages;
  I: Integer;
  Error: string;
begin
  ForceDirectories(HostPath('tree'));
  Expect<Boolean>(CreateFileNamedByBytes(HostPath('tree'), NAME_NOT_UTF8))
    .ToBe(True);
  { the host has the name as written, the one byte E9 }
  Expect<string>(HostEntries('tree')).ToBe('\xE9.txt');
  for I := 0 to High(CODE_PAGES) do
  begin
    Saved := UseProcessCodePage(CODE_PAGES[I]);
    try
      Error := CopyError(HostPath('tree'), '/tree');
    finally
      RestoreProcessCodePages(Saved);
    end;
    Expect<string>(Error).ToBe('Copy path has a name that is not UTF-8 (not ' +
      'supported): ' + HostPath('tree') + PathDelim + '\xE9.txt');
  end;
end;
{$ELSE}
begin
end;
{$IFEND}

procedure TSandboxHostInputsTests.TestWriteBackSkipsAFileInputWhoseNameTheCodePageCannotSpell;
var
  Baseline: TSandboxVirtualFileSystem;
  Plan: TSandboxWriteBackPlan;
  Report: TStringList;
  Saved: TProcessCodePages;
  Written: Boolean;
begin
  WriteHostFileByUTF8Name('in/f' + EURO_SIGN + '.txt', 'host');
  Report := TStringList.Create;
  Baseline := nil;
  try
    { an ISO-8859-1 file-system code page, which no locale gives a process
      since ADR 0340, has no euro sign }
    Saved := UseFileSystemCodePage(CP_LATIN1);
    try
      FInputs.CopyIn(HostPath('in/f' + EURO_SIGN + '.txt'), '/x.txt', True);
      Baseline := FFs.Fork;
      FFs.WriteAllText('/x.txt', 'host+edit');
      Plan := FInputs.PlanWriteBack(Baseline);
      Written := FInputs.ApplyWriteBack(Plan, Report);
    finally
      RestoreProcessCodePages(Saved);
    end;
    Expect<Integer>(Length(Plan)).ToBe(1);
    Expect<Boolean>(Plan[0].Action = swaSkipHostPathNotInCodePage).ToBe(True);
    Expect<Boolean>(Written).ToBe(False);
    { the write split the name through the code page and wrote f?.txt }
    Expect<string>(HostEntries('in')).ToBe('f\xE2\x82\xAC.txt');
    { each report line gives the reason the name was skipped }
    Expect<string>(Copy(Report[0], 1, Length('write-back: ' +
      HostPath('in/f')))).ToBe('write-back: ' + HostPath('in/f'));
    Expect<Boolean>(Pos('.txt' + CANNOT_SPELL_PATH, Report[0]) > 0).ToBe(True);
    Expect<string>(Report[1]).ToBe('write-back: 0 file(s) written, 1 skipped');
  finally
    Report.Free;
    Baseline.Free;
  end;
end;

procedure TSandboxHostInputsTests.TestConfigInputWithAnUnspellableRouteGetsNothingWritten;
var
  Baseline: TSandboxVirtualFileSystem;
  Report: TStringList;
  Saved: TProcessCodePages;
  Pin: TSandboxHostPin;
  Problem: string;
  Pinned, Written: Boolean;
begin
  WriteHostFileByUTF8Name('d' + LATIN_SMALL_E_ACUTE + '/a.txt', 'host');
  Report := TStringList.Create;
  Baseline := nil;
  try
    { an ASCII file-system code page, which no locale gives a process since
      ADR 0340 }
    Saved := UseFileSystemCodePage(CP_ASCII);
    try
      { a config beside dé names it in its copy-rw }
      Pinned := TryPinBeneath(FRoot, HostPath('d' + LATIN_SMALL_E_ACUTE), Pin,
        Problem);
      FInputs.CopyIn(HostPath('d' + LATIN_SMALL_E_ACUTE), '/tree', True, Pin);
      Baseline := FFs.Fork;
      FFs.WriteAllText('/tree/a.txt', 'host+edit');
      Written := FInputs.ApplyWriteBack(FInputs.PlanWriteBack(Baseline),
        Report);
    finally
      RestoreProcessCodePages(Saved);
    end;
    Expect<Boolean>(Pinned).ToBe(True);
    Expect<Boolean>(Written).ToBe(False);
    Expect<string>(ReadHostTextByUTF8Name('d' + LATIN_SMALL_E_ACUTE +
      '/a.txt')).ToBe('host');
    { the route walked through the code page met d?, which is no directory;
      the report is text for the console, in the code page's spelling }
    Expect<Integer>(Report.Count).ToBe(3);
    Expect<Boolean>(Pos(CANNOT_SPELL_PATH, Report[0]) > 0).ToBe(True);
    Expect<string>(Copy(Report[1], 1, Length('write-back: ' + FRoot)))
      .ToBe('write-back: ' + FRoot);
    Expect<Boolean>(Pos(' could not be pinned when it was copied (its path ' +
      'has a character that this locale''s encoding cannot spell; run under ' +
      'a UTF-8 locale to write it back); nothing written', Report[1]) > 0)
      .ToBe(True);
    Expect<string>(Report[2]).ToBe('write-back: 0 file(s) written, 1 skipped');
  finally
    Report.Free;
    Baseline.Free;
  end;
end;

{$IF DEFINED(UNIX) OR DEFINED(MSWINDOWS)}
procedure TSwapToLinkClock.Arm(const ADirectory, ATarget: string;
  const AAsk: Integer);
begin
  FDirectory := ADirectory;
  FTarget := ATarget;
  FCountdown := AAsk;
  FFired := False;
end;

function TSwapToLinkClock.Now: TDateTime;
begin
  if FCountdown > 0 then
  begin
    Dec(FCountdown);
    if FCountdown = 0 then
    begin
      if not RenameFile(FDirectory, FDirectory + '.real') or
         {$IFDEF MSWINDOWS}
         (ExecuteProcess(GetEnvironmentVariable('ComSpec'), '/c mklink /J "' +
          FDirectory + '" "' + FTarget + '" >NUL') <> 0) then
         {$ELSE}
         (FpSymlink(PAnsiChar(AnsiString(FTarget)),
          PAnsiChar(AnsiString(FDirectory))) <> 0) then
         {$ENDIF}
        raise Exception.Create('could not swap ' + FDirectory);
      FFired := True;
    end;
  end;
  Result := SysUtils.Now;
end;
{$IFEND}

function TFailingListingInputs.ListDirectory(const AHold: THostDirectoryHold;
  out AEntries: THostDirectoryEntries; out AError: string): Boolean;
begin
  Result := inherited ListDirectory(AHold, AEntries, AError);
  if Result and (AHold.Path = FFailingDirectory) then
  begin
    AError := 'Input/output error';
    Result := False;
  end;
end;

procedure TSandboxHostInputsTests.TestALinkSwappedInBelowTheInputIsRefused;
{$IF DEFINED(UNIX) OR DEFINED(MSWINDOWS)}
const
  { The input, a directory in it, and one in that. }
  LEVELS: array[0..2] of string = ('tree', 'tree/sub', 'tree/sub/deep');
var
  Clock: TSwapToLinkClock;
  Fs: TSandboxVirtualFileSystem;
  Inputs: TSandboxHostInputs;
  Level: Integer;
  Error: string;
  Fired: Boolean;
{$IFEND}
begin
  {$IF DEFINED(UNIX) OR DEFINED(MSWINDOWS)}
  WriteHostFile('outside/secret.txt', 'outside the copied tree');
  WriteHostFile('tree/sub/deep/inside.txt', 'inside');
  for Level := 0 to High(LEVELS) do
  begin
    Clock := TSwapToLinkClock.Create;
    Fs := TSandboxVirtualFileSystem.Create(SWAP_TEST_QUOTA_BYTES, Clock);
    Inputs := TSandboxHostInputs.Create(Fs);
    try
      { The sandbox makes /tree, /tree/sub and /tree/sub/deep in turn, each
        just before the host directory is opened. }
      Clock.Arm(HostPath(LEVELS[Level]), HostPath('outside'), Level + 1);
      Error := '';
      try
        Inputs.CopyIn(HostPath('tree'), '/tree', False);
      except
        on E: ESandboxHostInputError do
          Error := E.Message;
      end;
      Expect<Boolean>(Clock.Fired).ToBe(True);
      Expect<string>(Error).ToBe('Copy path is a symlink (not supported): ' +
        HostPath(LEVELS[Level]));
      Expect<Boolean>(Fs.IsFile('/' + LEVELS[Level] + '/secret.txt'))
        .ToBe(False);
    finally
      Fired := Clock.Fired;
      Inputs.Free;
      Fs.Free;
      Clock.Free;
      if Fired then
      begin
        {$IFDEF MSWINDOWS}
        RemoveDir(HostPath(LEVELS[Level]));
        {$ELSE}
        FpUnlink(PAnsiChar(AnsiString(HostPath(LEVELS[Level]))));
        {$ENDIF}
        RenameFile(HostPath(LEVELS[Level]) + '.real', HostPath(LEVELS[Level]));
      end;
    end;
  end;
  Expect<string>(ReadHostText('outside/secret.txt')).ToBe(
    'outside the copied tree');
  {$IFEND}
end;

procedure TSandboxHostInputsTests.TestAnUnreadableDirectoryEndsTheCopy;
{$IFDEF UNIX}
const
  NO_PERMISSIONS = 0;
  DIRECTORY_MODE = $1ED;
var
  Refusal: string;
  ReadWrite: Boolean;
{$ENDIF}
begin
  {$IFDEF UNIX}
  WriteHostFile('tree/c.txt', 'c');
  WriteHostFile('tree/ok/b.txt', 'b');
  WriteHostFile('tree/sub/a.txt', 'a');
  Refusal := ' (' + SysErrorMessage(ESysEACCES) + ')';
  for ReadWrite := False to True do
  begin
    Expect<Integer>(FpChmod(PAnsiChar(AnsiString(HostPath('tree/sub'))),
      NO_PERMISSIONS)).ToBe(0);
    try
      try
        FInputs.CopyIn(HostPath('tree'), '/tree', ReadWrite);
        Fail('copy-in read past a directory it cannot list');
      except
        on E: ESandboxHostInputError do
          Expect<string>(E.Message).ToBe('Copy path could not be read: ' +
            HostPath('tree/sub') + Refusal);
      end;
      Expect<Boolean>(FFs.IsFile('/tree/sub/a.txt')).ToBe(False);
    finally
      FpChmod(PAnsiChar(AnsiString(HostPath('tree/sub'))), DIRECTORY_MODE);
    end;
    { the input itself }
    Expect<Integer>(FpChmod(PAnsiChar(AnsiString(HostPath('tree'))),
      NO_PERMISSIONS)).ToBe(0);
    try
      try
        FInputs.CopyIn(HostPath('tree'), '/input', ReadWrite);
        Fail('copy-in read past an input it cannot list');
      except
        on E: ESandboxHostInputError do
          Expect<string>(E.Message).ToBe('Copy path could not be read: ' +
            HostPath('tree') + Refusal);
      end;
    finally
      FpChmod(PAnsiChar(AnsiString(HostPath('tree'))), DIRECTORY_MODE);
    end;
  end;
  {$ENDIF}
end;

procedure TSandboxHostInputsTests.TestAListingThatFailsEndsTheCopy;
var
  Fs: TSandboxVirtualFileSystem;
  Inputs: TFailingListingInputs;
  Error: string;
begin
  WriteHostFile('tree/c.txt', 'c');
  WriteHostFile('tree/sub/a.txt', 'a');
  WriteHostFile('tree/sub/b.txt', 'b');
  Fs := TSandboxVirtualFileSystem.Create;
  Inputs := TFailingListingInputs.Create(Fs);
  try
    Inputs.FailingDirectory := HostPath('tree/sub');
    Error := '';
    try
      Inputs.CopyIn(HostPath('tree'), '/tree', True);
    except
      on E: ESandboxHostInputError do
        Error := E.Message;
    end;
    Expect<string>(Error).ToBe('Copy path could not be read: ' +
      HostPath('tree/sub') + ' (Input/output error)');
    Expect<Boolean>(Fs.IsFile('/tree/sub/a.txt')).ToBe(False);
    Expect<Boolean>(Fs.IsFile('/tree/sub/b.txt')).ToBe(False);
  finally
    Inputs.Free;
    Fs.Free;
  end;
end;

procedure TSandboxHostInputsTests.TestAnEmptyDirectoryIsCopiedEmpty;
begin
  WriteHostFile('tree/c.txt', 'c');
  ForceDirectories(HostPath('tree/empty'));
  FInputs.CopyIn(HostPath('tree'), '/tree', False);
  Expect<Boolean>(FFs.IsDirectory('/tree/empty')).ToBe(True);
  Expect<Integer>(Length(FFs.SnapshotList('/tree/empty'))).ToBe(0);
  Expect<string>(FFs.ReadAllText('/tree/c.txt')).ToBe('c');
end;

{ The names in the host directory ADirectory, in code unit order, joined
  with `|`. }
function HostNames(const ADirectory: string): string;
var
  Entries: THostDirectoryEntries;
  Swap: THostDirectoryEntry;
  I, J: Integer;
begin
  Result := '';
  if not ListHostDirectory(ADirectory, Entries) then
    Exit('(not listed)');
  for I := 1 to High(Entries) do
    for J := I downto 1 do
      if Entries[J].Name < Entries[J - 1].Name then
      begin
        Swap := Entries[J];
        Entries[J] := Entries[J - 1];
        Entries[J - 1] := Swap;
      end;
  for I := 0 to High(Entries) do
  begin
    if I > 0 then
      Result := Result + '|';
    Result := Result + Entries[I].Name;
  end;
end;

{ The report line of a write the host directory refused, for ANameInPath
  (the file, or a directory on its way) held there as AHeld. }
function SpellingRefusal(const AHostPath, AHeld, AName: string): string;
begin
  Result := 'write-back: ' + AHostPath + ': the host directory already has ' +
    AHeld + ', which its volume does not tell apart from ' + AName;
end;

procedure TSandboxHostInputsTests.TestWriteBackRefusesAnotherCaseOfAHostFile;
var
  Baseline: TSandboxVirtualFileSystem;
  Report: TStringList;
begin
  WriteHostFile('tree/README.md', 'the host file the script never wrote');
  FInputs.CopyIn(HostPath('tree'), '/tree', True);
  Baseline := FFs.Fork;
  Report := TStringList.Create;
  try
    FFs.WriteAllText('/tree/readme.md', 'new file written by the script');
    FFs.WriteAllText('/tree/other.txt', 'other');
    Expect<Boolean>(FInputs.ApplyWriteBack(FInputs.PlanWriteBack(Baseline),
      Report)).ToBe(False);
    Expect<string>(Report.Text).ToBe(
      'write-back: ' + HostPath('tree/other.txt') + sLineBreak +
      SpellingRefusal(HostPath('tree/readme.md'), 'README.md', 'readme.md') +
      sLineBreak + 'write-back: 1 file(s) written, 1 skipped' + sLineBreak);
    Expect<string>(HostNames(HostPath('tree'))).ToBe('README.md|other.txt');
    Expect<string>(ReadHostText('tree/README.md')).ToBe(
      'the host file the script never wrote');
  finally
    Report.Free;
    Baseline.Free;
  end;
end;

procedure TSandboxHostInputsTests.TestWriteBackWritesOneOfTwoNamesTheVolumeHoldsForOne;
var
  Baseline: TSandboxVirtualFileSystem;
  Report: TStringList;
begin
  ForceDirectories(HostPath('tree'));
  FInputs.CopyIn(HostPath('tree'), '/tree', True);
  Baseline := FFs.Fork;
  Report := TStringList.Create;
  try
    FFs.WriteAllText('/tree/Notes.txt', 'from Notes.txt');
    FFs.WriteAllText('/tree/notes.txt', 'from notes.txt');
    Expect<Boolean>(FInputs.ApplyWriteBack(FInputs.PlanWriteBack(Baseline),
      Report)).ToBe(False);
    { the plan's order: N before n }
    Expect<string>(Report.Text).ToBe(
      'write-back: ' + HostPath('tree/Notes.txt') + sLineBreak +
      SpellingRefusal(HostPath('tree/notes.txt'), 'Notes.txt', 'notes.txt') +
      sLineBreak + 'write-back: 1 file(s) written, 1 skipped' + sLineBreak);
    Expect<string>(HostNames(HostPath('tree'))).ToBe('Notes.txt');
    Expect<string>(ReadHostText('tree/Notes.txt')).ToBe('from Notes.txt');
  finally
    Report.Free;
    Baseline.Free;
  end;
end;

procedure TSandboxHostInputsTests.TestWriteBackRefusesAnotherCaseOfAHostDirectory;
var
  Baseline: TSandboxVirtualFileSystem;
  Report: TStringList;
begin
  WriteHostFile('tree/Docs/a.txt', 'a');
  FInputs.CopyIn(HostPath('tree'), '/tree', True);
  Baseline := FFs.Fork;
  Report := TStringList.Create;
  try
    FFs.MakeDirectory('/tree/docs', True);
    FFs.WriteAllText('/tree/docs/b.txt', 'b');
    Expect<Boolean>(FInputs.ApplyWriteBack(FInputs.PlanWriteBack(Baseline),
      Report)).ToBe(False);
    Expect<string>(Report.Text).ToBe(
      SpellingRefusal(HostPath('tree/docs/b.txt'), 'Docs', 'docs') +
      sLineBreak + 'write-back: 0 file(s) written, 1 skipped' + sLineBreak);
    Expect<string>(HostNames(HostPath('tree/Docs'))).ToBe('a.txt');
  finally
    Report.Free;
    Baseline.Free;
  end;
end;

procedure TSandboxHostInputsTests.TestWriteBackRefusesARenameThatOnlyChangesCase;
var
  Baseline: TSandboxVirtualFileSystem;
  Report: TStringList;
begin
  WriteHostFile('tree/a.txt', 'before');
  FInputs.CopyIn(HostPath('tree'), '/tree', True);
  Baseline := FFs.Fork;
  Report := TStringList.Create;
  try
    FFs.MovePath('/tree/a.txt', '/tree/A.txt');
    FFs.WriteAllText('/tree/A.txt', 'after');
    Expect<Boolean>(FInputs.ApplyWriteBack(FInputs.PlanWriteBack(Baseline),
      Report)).ToBe(False);
    Expect<string>(Report.Text).ToBe(
      SpellingRefusal(HostPath('tree/A.txt'), 'a.txt', 'A.txt') +
      sLineBreak + 'write-back: 0 file(s) written, 1 skipped' + sLineBreak);
    Expect<string>(HostNames(HostPath('tree'))).ToBe('a.txt');
    Expect<string>(ReadHostText('tree/a.txt')).ToBe('before');
  finally
    Report.Free;
    Baseline.Free;
  end;
end;

{ A file input names its host file itself: the user chose that name, so
  write-back asks no directory how it spells it. }
procedure TSandboxHostInputsTests.TestWriteBackWritesAFileInputUnderTheNameItWasCopiedBy;
var
  Baseline: TSandboxVirtualFileSystem;
  Report: TStringList;
  Names: string;
begin
  WriteHostFile('tree/README.md', 'before');
  FInputs.CopyIn(HostPath('tree/readme.md'), '/readme.md', True);
  Baseline := FFs.Fork;
  Report := TStringList.Create;
  try
    FFs.WriteAllText('/readme.md', 'after');
    Expect<Boolean>(FInputs.ApplyWriteBack(FInputs.PlanWriteBack(Baseline),
      Report)).ToBe(True);
    Expect<string>(Report.Text).ToBe(
      'write-back: ' + HostPath('tree/readme.md') + sLineBreak +
      'write-back: 1 file(s) written, 0 skipped' + sLineBreak);
    { one file, under whichever case the volume keeps after the replace }
    Names := HostNames(HostPath('tree'));
    Expect<Boolean>(SameText(Names, 'readme.md')).ToBe(True);
    Expect<string>(ReadHostText('tree/' + Names)).ToBe('after');
  finally
    Report.Free;
    Baseline.Free;
  end;
end;

{ An input pinned two directories below its root: the route's names are
  the config's and are not checked, every name below them is. The route's
  last directory is renamed to another case after the copy, which keeps it
  the same directory, so a check of the route would refuse every write. }
procedure TSandboxHostInputsTests.TestWriteBackChecksEveryNameBelowATwoPartRoute;
var
  Pin: TSandboxHostPin;
  Problem: string;
  Baseline: TSandboxVirtualFileSystem;
  Report: TStringList;
begin
  WriteHostFile('project/a/out/README.md', 'host');
  WriteHostFile('project/a/out/Docs/x.txt', 'x');
  Expect<Boolean>(TryPinBeneath(HostPath('project'), HostPath('project/a/out'),
    Pin, Problem)).ToBe(True);
  FInputs.CopyIn(HostPath('project/a/out'), '/out', True, Pin);
  Expect<Boolean>(RenameFile(HostPath('project/a/out'),
    HostPath('project/a/OUT'))).ToBe(True);
  Expect<string>(HostNames(HostPath('project/a'))).ToBe('OUT');
  Baseline := FFs.Fork;
  Report := TStringList.Create;
  try
    FFs.WriteAllText('/out/readme.md', 'new');
    FFs.MakeDirectory('/out/docs', True);
    FFs.WriteAllText('/out/docs/y.txt', 'y');
    FFs.WriteAllText('/out/ok.txt', 'ok');
    Expect<Boolean>(FInputs.ApplyWriteBack(FInputs.PlanWriteBack(Baseline),
      Report)).ToBe(False);
    Expect<string>(Report.Text).ToBe(
      SpellingRefusal(HostPath('project/a/out/docs/y.txt'), 'Docs', 'docs') +
      sLineBreak + 'write-back: ' + HostPath('project/a/out/ok.txt') +
      sLineBreak +
      SpellingRefusal(HostPath('project/a/out/readme.md'), 'README.md',
      'readme.md') + sLineBreak +
      'write-back: 1 file(s) written, 2 skipped' + sLineBreak);
    Expect<string>(ReadHostText('project/a/out/README.md')).ToBe('host');
    Expect<string>(ReadHostText('project/a/out/ok.txt')).ToBe('ok');
  finally
    Report.Free;
    Baseline.Free;
  end;
end;

procedure TSandboxHostInputsTests.TestWriteBackRefusesAnotherNormalizationOfAHostFile;
var
  Baseline: TSandboxVirtualFileSystem;
  Report: TStringList;
begin
  WriteHostFile('tree/' + DecomposedName, 'decomposed on the host');
  ForceDirectories(HostPath('empty'));
  FInputs.CopyIn(HostPath('tree'), '/tree', True);
  FInputs.CopyIn(HostPath('empty'), '/empty', True);
  Baseline := FFs.Fork;
  Report := TStringList.Create;
  try
    { a new file under the host file's other normalisation, and two new
      files under the two normalisations of one name }
    FFs.WriteAllText('/tree/' + ComposedName, 'composed');
    FFs.WriteAllText('/empty/' + ComposedName, 'composed');
    FFs.WriteAllText('/empty/' + DecomposedName, 'decomposed');
    Expect<Boolean>(FInputs.ApplyWriteBack(FInputs.PlanWriteBack(Baseline),
      Report)).ToBe(False);
    { the plan's order: e (U+0065) before U+00E9 }
    Expect<string>(Report.Text).ToBe(
      'write-back: ' + HostPath('empty/' + DecomposedName) + sLineBreak +
      SpellingRefusal(HostPath('empty/' + ComposedName), DecomposedName,
      ComposedName) + sLineBreak +
      SpellingRefusal(HostPath('tree/' + ComposedName), DecomposedName,
      ComposedName) + sLineBreak +
      'write-back: 1 file(s) written, 2 skipped' + sLineBreak);
    Expect<string>(HostNames(HostPath('tree'))).ToBe(DecomposedName);
    Expect<string>(ReadHostText('tree/' + DecomposedName)).ToBe(
      'decomposed on the host');
    Expect<string>(HostNames(HostPath('empty'))).ToBe(DecomposedName);
    Expect<string>(ReadHostText('empty/' + DecomposedName)).ToBe('decomposed');
  finally
    Report.Free;
    Baseline.Free;
  end;
end;

procedure TSandboxHostInputsTests.TestWriteBackWritesBothNamesWhereTheVolumeKeepsCase;
var
  Baseline: TSandboxVirtualFileSystem;
  Report: TStringList;
begin
  WriteHostFile('tree/README.md', 'host');
  FInputs.CopyIn(HostPath('tree'), '/tree', True);
  Baseline := FFs.Fork;
  Report := TStringList.Create;
  try
    FFs.WriteAllText('/tree/readme.md', 'new');
    FFs.WriteAllText('/tree/Notes.txt', 'from Notes.txt');
    FFs.WriteAllText('/tree/notes.txt', 'from notes.txt');
    Expect<Boolean>(FInputs.ApplyWriteBack(FInputs.PlanWriteBack(Baseline),
      Report)).ToBe(True);
    Expect<string>(Report[Report.Count - 1]).ToBe(
      'write-back: 3 file(s) written, 0 skipped');
    Expect<string>(HostNames(HostPath('tree'))).ToBe(
      'Notes.txt|README.md|notes.txt|readme.md');
    Expect<string>(ReadHostText('tree/README.md')).ToBe('host');
    Expect<string>(ReadHostText('tree/notes.txt')).ToBe('from notes.txt');
  finally
    Report.Free;
    Baseline.Free;
  end;
end;

begin
  TestRunnerProgram.AddSuite(TSandboxHostInputsTests.Create(
    'Sandbox Host Inputs'));
  TestRunnerProgram.Run;
  ExitCode := TestResultToExitCode;
end.
