program SandboxVirtualFileSystemTest;

{$I Goccia.inc}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes,
  SysUtils,

  TestingPascalLibrary,

  Goccia.SandboxVirtualFileSystem,
  Goccia.TestSetup,
  Goccia.ThreadLaunch,
  Goccia.TimingUtils;

type
  TDeterministicSandboxClock = class(TSandboxFsClock)
  private
    FCallCount: Integer;
    FValue: TDateTime;
  public
    function Now: TDateTime; override;
    property CallCount: Integer read FCallCount;
    property Value: TDateTime read FValue write FValue;
  end;

  TSandboxFsProbe = procedure of object;

  TTestSandboxVirtualFileSystem = class(TTestSuite)
  private
    FProbePath: string;
    FProbeOther: string;
    FClock: TDeterministicSandboxClock;
    FFs: TSandboxVirtualFileSystem;
    FClampCount: Integer;
    FLastClampPath: string;
    FLastClampBase: string;
    FLastCanonicalPath: string;
    function TimeAt(const AMillisecond: Integer): TDateTime;
    procedure ExpectTime(const AActual, AExpected: TDateTime);
    procedure HandleRootClamp(const APath, ABase,
      ACanonicalPath: string);
    procedure PopulateReadOnlyTree;
    function ProbeError(const AProbe: TSandboxFsProbe;
      const APath: string; const AOther: string = ''): string;
    procedure ExpectReadOnly(const AProbe: TSandboxFsProbe;
      const APath: string; const AOther: string = '';
      const AReportedPath: string = '');
    procedure ProbeRead;
    procedure ProbeOpenRead;
    procedure ProbeStat;
    procedure ProbeList;
    procedure ProbeWriteAllBytes;
    procedure ProbeWriteAllText;
    procedure ProbeAppendAllText;
    procedure ProbeOpenWrite;
    procedure ProbeOpenReadWrite;
    procedure ProbeOpenAppend;
    procedure ProbeMakeDirectory;
    procedure ProbeMakeDirectoryRecursive;
    procedure ProbeTouch;
    procedure ProbeDelete;
    procedure ProbeDeleteRecursive;
    procedure ProbeEmptyDirectory;
    procedure ProbeRename;
    procedure ProbeCopy;
    procedure ProbeCopyRecursive;
    procedure ProbeAddReadOnlyPath;
    procedure ExpectTwoEntries(const ADirectory, AFirst, ASecond: string);
  public
    procedure SetupTests; override;
    procedure BeforeEach; override;
    procedure AfterEach; override;

    procedure TestTracksIndependentFileTimestamps;
    procedure TestCopyRenameAndForkMetadata;
    procedure TestForkDoesNotReadClock;
    procedure TestSnapshotReadsDoNotAdvanceAccessTime;
    procedure TestSnapshotSameBytesComparesInPlace;
    procedure TestDirectoryEntryChangesUpdateParentMetadata;
    procedure TestRecursiveMkdirReportsFirstCreatedPath;
    procedure TestDefaultClockUsesUnixEpoch;
    procedure TestUnixNanosecondsConvertToDateTime;
    procedure TestDefaultQuotasAreBounded;
    procedure TestNodeQuotaRejectsAtomically;
    procedure TestRootClampCallback;
    procedure TestPathBelowAFileIsNotADirectory;
    procedure TestResolvePathWalksEachName;
    procedure TestResolvePathReportsAnEscapeOnce;
    procedure TestRenamePathReplacesWhatRenameDoes;
    procedure TestRefusedRenameKeepsItsTarget;
    procedure TestCopyPathNamesItsTarget;
    procedure TestEmptyDirectoryKeepsTheDirectory;
    procedure TestMakeDirectoryTreeMakesEachName;
    procedure TestReadOnlyPathsRefuseFileWrites;
    procedure TestReadOnlyPathsRefuseCreatingAndTouching;
    procedure TestReadOnlyPathsRefuseDeleting;
    procedure TestReadOnlyPathsRefuseMovingAndCopying;
    procedure TestReadOnlyPathsLeaveReadsAndOtherPaths;
    procedure TestReadOnlyPathsCoverPathsNotYetCreated;
    procedure TestReadOnlyPathsReachOpenHandlesAndForks;
    procedure TestWholeFileWritesHoldExactlyTheirBytes;
    procedure TestHandleWritesStillGrowByDoubling;
    procedure TestWriteRefusedByQuotaChangesNothing;
    procedure TestRefusedStoreMakesNoDirectory;
    procedure TestCopyOntoAnOpenFileIsRefused;
    procedure TestFileMadeShorterGivesItsBufferBack;
    procedure TestNamesHaveALongestLength;
    procedure TestPathsHaveALongestLength;
    procedure TestNamesDifferingInNonASCIICharactersAreTwoEntries;
    procedure TestNamesDifferingInUnpairedSurrogatesAreTwoEntries;
    procedure TestNamesDifferingInCaseAreTwoEntries;
    procedure TestListingIsInCodePointOrderInEveryCodePage;
    procedure TestNormalizeKeepsNamesAsWritten;
    procedure TestCompareSandboxNamesOrdersByCodePoint;
    procedure TestRenameAndCopyKeepADirectoryInOrder;
    procedure TestForkAndCopyKeepEveryEntryInItsPlace;
    procedure TestADeepTreeNeedsNoMoreOfTheStack;
  end;

  { goes over a tree as deep as a path allows, on a small stack }
  TDeepTreeThread = class(TThread)
  private
    FFailure: string;
    procedure Check(const ACondition: Boolean; const AMessage: string);
  protected
    procedure Execute; override;
  end;

const
  CP_LATIN1 = 28591;
  CP_LATIN9 = 28605;
  { Each code page a string could be converted through: the names must not
    depend on it. The RTL converts a string to an AnsiString through
    DefaultSystemCodePage, which a test sets for its own duration. }
  PROCESS_CODE_PAGES: array[0..3] of TSystemCodePage =
    (CP_UTF8, CP_ASCII, CP_LATIN1, CP_LATIN9);

  LATIN_SMALL_E_ACUTE = Char($00E9);
  LATIN_SMALL_U_DIAERESIS = Char($00FC);
  LATIN_SMALL_L_STROKE = Char($0142);
  EURO_SIGN = Char($20AC);
  CJK_MIDDLE = Char($4E2D);
  PRIVATE_USE_FIRST = Char($E000);
  REPLACEMENT_CHARACTER = Char($FFFD);
  LAST_BMP_NONCHARACTER = Char($FFFF);
  HIGH_SURROGATE_FIRST = Char($D800);
  HIGH_SURROGATE_SECOND = Char($D801);
  HIGH_SURROGATE_LAST = Char($DBFF);
  HIGH_SURROGATE_OF_EMOJI = Char($D83D);
  LOW_SURROGATE_FIRST = Char($DC00);
  LOW_SURROGATE_SECOND = Char($DC01);
  LOW_SURROGATE_LAST = Char($DFFF);
  { U+1F600 and U+1F601 }
  GRINNING_FACE = HIGH_SURROGATE_OF_EMOJI + Char($DE00);
  GRINNING_FACE_WITH_SMILING_EYES = HIGH_SURROGATE_OF_EMOJI + Char($DE01);
  { U+10000, the first code point above U+FFFF }
  LINEAR_B_SYLLABLE_A = HIGH_SURROGATE_FIRST + LOW_SURROGATE_FIRST;

function TDeterministicSandboxClock.Now: TDateTime;
begin
  Inc(FCallCount);
  Result := FValue;
end;

procedure TTestSandboxVirtualFileSystem.SetupTests;
begin
  Test('Tracks independent file timestamps',
    TestTracksIndependentFileTimestamps);
  Test('Copy, rename, and fork preserve their timestamp contracts',
    TestCopyRenameAndForkMetadata);
  Test('Fork does not read the shared clock', TestForkDoesNotReadClock);
  Test('Snapshot reads do not advance access time',
    TestSnapshotReadsDoNotAdvanceAccessTime);
  Test('SnapshotSameBytes compares files in place',
    TestSnapshotSameBytesComparesInPlace);
  Test('Directory entry changes update parent metadata',
    TestDirectoryEntryChangesUpdateParentMetadata);
  Test('Recursive mkdir reports its first created path',
    TestRecursiveMkdirReportsFirstCreatedPath);
  Test('Default clock tracks the Unix epoch', TestDefaultClockUsesUnixEpoch);
  Test('Unix nanoseconds convert to the filesystem''s TDateTime',
    TestUnixNanosecondsConvertToDateTime);
  Test('Default quotas are bounded', TestDefaultQuotasAreBounded);
  Test('Node quota rejects atomically', TestNodeQuotaRejectsAtomically);
  Test('Root clamp callback reports one attempted escape',
    TestRootClampCallback);
  Test('A path below a file is not a directory, one below nothing is missing',
    TestPathBelowAFileIsNotADirectory);
  Test('ResolvePath asks for a directory wherever the path goes on',
    TestResolvePathWalksEachName);
  Test('ResolvePath reports an attempted escape once',
    TestResolvePathReportsAnEscapeOnce);
  Test('RenamePath replaces a file with a file and an empty directory with ' +
    'a directory', TestRenamePathReplacesWhatRenameDoes);
  Test('a rename that is refused keeps the directory it would replace',
    TestRefusedRenameKeepsItsTarget);
  Test('CopyPath copies to the path it is given, never into a directory',
    TestCopyPathNamesItsTarget);
  Test('EmptyDirectory deletes all that is in a directory, or nothing',
    TestEmptyDirectoryKeepsTheDirectory);
  Test('MakeDirectoryTree makes each missing name and returns the first',
    TestMakeDirectoryTreeMakesEachName);
  Test('Read-only paths refuse writes to existing and new files',
    TestReadOnlyPathsRefuseFileWrites);
  Test('Read-only paths refuse creating directories and touching',
    TestReadOnlyPathsRefuseCreatingAndTouching);
  Test('Read-only paths refuse deleting them, what they hold, and ' +
    'their holders', TestReadOnlyPathsRefuseDeleting);
  Test('Read-only paths refuse moving and copying at or into them',
    TestReadOnlyPathsRefuseMovingAndCopying);
  Test('Read-only paths leave reads and other paths alone',
    TestReadOnlyPathsLeaveReadsAndOtherPaths);
  Test('Read-only paths cover paths not created yet',
    TestReadOnlyPathsCoverPathsNotYetCreated);
  Test('Read-only paths reach open handles and forks',
    TestReadOnlyPathsReachOpenHandlesAndForks);
  Test('Whole-file writes hold exactly their bytes',
    TestWholeFileWritesHoldExactlyTheirBytes);
  Test('Writes through a handle still grow by doubling',
    TestHandleWritesStillGrowByDoubling);
  Test('A write the quota refuses changes nothing',
    TestWriteRefusedByQuotaChangesNothing);
  Test('A refused store makes no directory', TestRefusedStoreMakesNoDirectory);
  Test('A copy onto an open file is refused', TestCopyOntoAnOpenFileIsRefused);
  Test('A file made shorter gives its buffer back',
    TestFileMadeShorterGivesItsBufferBack);
  Test('A new name has at most 255 code units', TestNamesHaveALongestLength);
  Test('A new path has at most 8,192 code units', TestPathsHaveALongestLength);
  Test('Names that differ only in a non-ASCII character are two entries ' +
    'whatever the system code page',
    TestNamesDifferingInNonASCIICharactersAreTwoEntries);
  Test('Names that differ only in an unpaired surrogate are two entries ' +
    'whatever the system code page',
    TestNamesDifferingInUnpairedSurrogatesAreTwoEntries);
  Test('Names that differ only by letter case are two entries',
    TestNamesDifferingInCaseAreTwoEntries);
  Test('A directory lists its names in code point order whatever the ' +
    'system code page', TestListingIsInCodePointOrderInEveryCodePage);
  Test('Normalize keeps every name as written whatever the system code ' +
    'page', TestNormalizeKeepsNamesAsWritten);
  Test('CompareSandboxNames orders by code point and folds only ASCII case',
    TestCompareSandboxNamesOrdersByCodePoint);
  Test('A rename or a copy to a name that sorts elsewhere keeps the ' +
    'directory in order', TestRenameAndCopyKeepADirectoryInOrder);
  Test('A fork and a copy of a tree have every entry in its place',
    TestForkAndCopyKeepEveryEntryInItsPlace);
  Test('A tree thousands of directories deep needs no more of the stack',
    TestADeepTreeNeedsNoMoreOfTheStack);
end;

procedure TTestSandboxVirtualFileSystem.BeforeEach;
begin
  FClock := TDeterministicSandboxClock.Create;
  FClock.Value := TimeAt(0);
  FFs := TSandboxVirtualFileSystem.Create(0, FClock);
  FClampCount := 0;
  FLastClampPath := '';
  FLastClampBase := '';
  FLastCanonicalPath := '';
end;

procedure TTestSandboxVirtualFileSystem.AfterEach;
begin
  FFs.Free;
  FClock.Free;
end;

function TTestSandboxVirtualFileSystem.TimeAt(
  const AMillisecond: Integer): TDateTime;
begin
  Result := EncodeDate(2026, 1, 1) +
    (AMillisecond / (24 * 60 * 60 * 1000));
end;

procedure TTestSandboxVirtualFileSystem.ExpectTime(const AActual,
  AExpected: TDateTime);
begin
  Expect<Boolean>(AActual = AExpected).ToBe(True);
end;

procedure TTestSandboxVirtualFileSystem.HandleRootClamp(
  const APath, ABase, ACanonicalPath: string);
begin
  Inc(FClampCount);
  FLastClampPath := APath;
  FLastClampBase := ABase;
  FLastCanonicalPath := ACanonicalPath;
end;

procedure TTestSandboxVirtualFileSystem.TestTracksIndependentFileTimestamps;
var
  CreatedStat: TSandboxFsStat;
  ReadStat: TSandboxFsStat;
  WrittenStat: TSandboxFsStat;
begin
  FClock.Value := TimeAt(10);
  FFs.WriteAllText('/file.txt', 'first');
  CreatedStat := FFs.Stat('/file.txt');
  ExpectTime(CreatedStat.AccessedAt, TimeAt(10));
  ExpectTime(CreatedStat.ModifiedAt, TimeAt(10));
  ExpectTime(CreatedStat.ChangedAt, TimeAt(10));
  ExpectTime(CreatedStat.BirthTime, TimeAt(10));

  FClock.Value := TimeAt(20);
  Expect<string>(FFs.ReadAllText('/file.txt')).ToBe('first');
  ReadStat := FFs.Stat('/file.txt');
  ExpectTime(ReadStat.AccessedAt, TimeAt(20));
  ExpectTime(ReadStat.ModifiedAt, TimeAt(10));
  ExpectTime(ReadStat.ChangedAt, TimeAt(10));
  ExpectTime(ReadStat.BirthTime, TimeAt(10));

  FClock.Value := TimeAt(30);
  FFs.WriteAllText('/file.txt', 'second');
  WrittenStat := FFs.Stat('/file.txt');
  ExpectTime(WrittenStat.AccessedAt, TimeAt(20));
  ExpectTime(WrittenStat.ModifiedAt, TimeAt(30));
  ExpectTime(WrittenStat.ChangedAt, TimeAt(30));
  ExpectTime(WrittenStat.BirthTime, TimeAt(10));

  FClock.Value := TimeAt(40);
  WrittenStat := FFs.Stat('/file.txt');
  ExpectTime(WrittenStat.AccessedAt, TimeAt(20));
  ExpectTime(WrittenStat.ModifiedAt, TimeAt(30));
  ExpectTime(WrittenStat.ChangedAt, TimeAt(30));
  ExpectTime(WrittenStat.BirthTime, TimeAt(10));
end;

procedure TTestSandboxVirtualFileSystem.TestCopyRenameAndForkMetadata;
var
  SourceBefore: TSandboxFsStat;
  SourceAfterCopy: TSandboxFsStat;
  CopyStat: TSandboxFsStat;
  RenamedStat: TSandboxFsStat;
  ForkedStat: TSandboxFsStat;
  Forked: TSandboxVirtualFileSystem;
begin
  FClock.Value := TimeAt(10);
  FFs.WriteAllText('/source.txt', 'source');
  FClock.Value := TimeAt(20);
  FFs.ReadAllText('/source.txt');
  SourceBefore := FFs.Stat('/source.txt');

  Forked := FFs.Fork;
  try
    ForkedStat := Forked.Stat('/source.txt');
    ExpectTime(ForkedStat.AccessedAt, SourceBefore.AccessedAt);
    ExpectTime(ForkedStat.ModifiedAt, SourceBefore.ModifiedAt);
    ExpectTime(ForkedStat.ChangedAt, SourceBefore.ChangedAt);
    ExpectTime(ForkedStat.BirthTime, SourceBefore.BirthTime);
  finally
    Forked.Free;
  end;

  FClock.Value := TimeAt(30);
  FFs.CopyPath('/source.txt', '/copy.txt');
  SourceAfterCopy := FFs.Stat('/source.txt');
  CopyStat := FFs.Stat('/copy.txt');
  ExpectTime(SourceAfterCopy.AccessedAt, TimeAt(30));
  ExpectTime(SourceAfterCopy.ModifiedAt, SourceBefore.ModifiedAt);
  ExpectTime(SourceAfterCopy.BirthTime, SourceBefore.BirthTime);
  ExpectTime(CopyStat.AccessedAt, TimeAt(30));
  ExpectTime(CopyStat.ModifiedAt, TimeAt(30));
  ExpectTime(CopyStat.ChangedAt, TimeAt(30));
  ExpectTime(CopyStat.BirthTime, TimeAt(30));

  FFs.CopyPath('/copy.txt', '/copy.txt');
  Expect<string>(FFs.ReadAllText('/copy.txt')).ToBe('source');

  FClock.Value := TimeAt(40);
  FFs.RenamePath('/source.txt', '/renamed.txt');
  RenamedStat := FFs.Stat('/renamed.txt');
  ExpectTime(RenamedStat.AccessedAt, TimeAt(30));
  ExpectTime(RenamedStat.ModifiedAt, SourceBefore.ModifiedAt);
  ExpectTime(RenamedStat.ChangedAt, TimeAt(40));
  ExpectTime(RenamedStat.BirthTime, SourceBefore.BirthTime);
end;

procedure TTestSandboxVirtualFileSystem.TestForkDoesNotReadClock;
var
  CallsBeforeFork: Integer;
  Forked: TSandboxVirtualFileSystem;
begin
  FClock.Value := TimeAt(10);
  FFs.WriteAllText('/source.txt', 'source');
  CallsBeforeFork := FClock.CallCount;

  Forked := FFs.Fork;
  try
    Expect<Integer>(FClock.CallCount).ToBe(CallsBeforeFork);
  finally
    Forked.Free;
  end;
end;

procedure TTestSandboxVirtualFileSystem.TestSnapshotReadsDoNotAdvanceAccessTime;
var
  BeforeStat: TSandboxFsStat;
  AfterStat: TSandboxFsStat;
begin
  FClock.Value := TimeAt(10);
  FFs.WriteAllText('/file.txt', 'content');
  BeforeStat := FFs.Stat('/file.txt');

  FClock.Value := TimeAt(20);
  Expect<string>(FFs.SnapshotReadAllText('/file.txt')).ToBe('content');
  Expect<Integer>(Length(FFs.SnapshotReadAllBytes('/file.txt'))).ToBe(7);
  Expect<Integer>(Length(FFs.SnapshotList('/'))).ToBe(1);
  AfterStat := FFs.Stat('/file.txt');

  ExpectTime(AfterStat.AccessedAt, BeforeStat.AccessedAt);
  ExpectTime(FFs.Stat('/').AccessedAt, TimeAt(0));
end;

procedure TTestSandboxVirtualFileSystem.TestSnapshotSameBytesComparesInPlace;
var
  Bytes, Changed: TBytes;
  Other: TSandboxVirtualFileSystem;
  Size, Index: Integer;
  BeforeStat: TSandboxFsStat;
  Raised: Boolean;
begin
  Other := TSandboxVirtualFileSystem.Create(16 * 1024 * 1024, FClock);
  try
    FClock.Value := TimeAt(10);
    // Sizes on both sides of a machine word, so the word loop and the byte
    // tail are each reached, alone and together.
    for Size := 0 to 19 do
    begin
      SetLength(Bytes, Size);
      for Index := 0 to Size - 1 do
        Bytes[Index] := Byte(Index * 37 + 11);
      FFs.WriteAllBytes('/file.bin', Bytes);
      Other.WriteAllBytes('/other.bin', Bytes);
      Expect<Boolean>(FFs.SnapshotSameBytes('/file.bin', Other,
        '/other.bin')).ToBe(True);
      Expect<Boolean>(FFs.SnapshotSameBytes('/file.bin', FFs,
        '/file.bin')).ToBe(True);
      for Index := 0 to Size - 1 do
      begin
        Changed := Copy(Bytes);
        Changed[Index] := Changed[Index] xor $80;
        Other.WriteAllBytes('/other.bin', Changed);
        Expect<Boolean>(FFs.SnapshotSameBytes('/file.bin', Other,
          '/other.bin')).ToBe(False);
      end;
      Other.WriteAllBytes('/other.bin', Copy(Bytes, 0, Size div 2));
      if Size > 0 then
        Expect<Boolean>(FFs.SnapshotSameBytes('/file.bin', Other,
          '/other.bin')).ToBe(False);
    end;

    BeforeStat := FFs.Stat('/file.bin');
    FClock.Value := TimeAt(20);
    FFs.SnapshotSameBytes('/file.bin', Other, '/other.bin');
    ExpectTime(FFs.Stat('/file.bin').AccessedAt, BeforeStat.AccessedAt);

    FFs.MakeDirectory('/directory');
    Raised := False;
    try
      FFs.SnapshotSameBytes('/directory', Other, '/other.bin');
    except
      on E: ESandboxFsIsADirectory do
        Raised := True;
    end;
    Expect<Boolean>(Raised).ToBe(True);
  finally
    Other.Free;
  end;
end;

procedure TTestSandboxVirtualFileSystem.TestDirectoryEntryChangesUpdateParentMetadata;
var
  RootStat: TSandboxFsStat;
begin
  FClock.Value := TimeAt(10);
  FFs.MakeDirectory('/directory');
  RootStat := FFs.Stat('/');
  ExpectTime(RootStat.ModifiedAt, TimeAt(10));
  ExpectTime(RootStat.ChangedAt, TimeAt(10));

  FClock.Value := TimeAt(20);
  FFs.DeletePath('/directory');
  RootStat := FFs.Stat('/');
  ExpectTime(RootStat.ModifiedAt, TimeAt(20));
  ExpectTime(RootStat.ChangedAt, TimeAt(20));
end;

procedure TTestSandboxVirtualFileSystem.TestRecursiveMkdirReportsFirstCreatedPath;
begin
  FFs.MakeDirectory('/existing');
  Expect<string>(FFs.MakeDirectoryTree('/existing/first/second', '/')).ToBe(
    '/existing/first');
  Expect<string>(FFs.MakeDirectoryTree('/existing/first/second', '/')).ToBe(
    '');
end;

procedure TTestSandboxVirtualFileSystem.TestDefaultClockUsesUnixEpoch;
var
  DefaultFs: TSandboxVirtualFileSystem;
  BeforeMilliseconds: Int64;
  AfterMilliseconds: Int64;
  ActualMilliseconds: Double;
begin
  BeforeMilliseconds := GetEpochNanoseconds div 1000000;
  DefaultFs := TSandboxVirtualFileSystem.Create;
  try
    ActualMilliseconds := SandboxDateTimeToUnixMilliseconds(
      DefaultFs.Stat('/').BirthTime);
  finally
    DefaultFs.Free;
  end;
  AfterMilliseconds := GetEpochNanoseconds div 1000000;

  Expect<Boolean>((ActualMilliseconds >= BeforeMilliseconds - 1) and
    (ActualMilliseconds <= AfterMilliseconds + 1)).ToBe(True);
end;

procedure TTestSandboxVirtualFileSystem.TestUnixNanosecondsConvertToDateTime;
var
  Milliseconds: Int64;
  Exact: Integer;
begin
  Expect<Boolean>(SandboxUnixNanosecondsToDateTime(0) =
    EncodeDate(1970, 1, 1)).ToBe(True);
  Expect<Double>(SandboxDateTimeToUnixMilliseconds(
    SandboxUnixNanosecondsToDateTime(0))).ToBe(0);
  { A day and a half second past the epoch, and the same before it. }
  Expect<Double>(SandboxDateTimeToUnixMilliseconds(
    SandboxUnixNanosecondsToDateTime(86400500000000))).ToBe(86400500);
  Expect<Double>(SandboxDateTimeToUnixMilliseconds(
    SandboxUnixNanosecondsToDateTime(-86400500000000))).ToBe(-86400500);
  { A whole millisecond comes back as itself, from 1970 to 2262. }
  Exact := 0;
  Milliseconds := 1;
  while Milliseconds < 9223372036854 do
  begin
    if SandboxDateTimeToUnixMilliseconds(SandboxUnixNanosecondsToDateTime(
      Milliseconds * 1000000)) = Milliseconds then
      Inc(Exact);
    Inc(Milliseconds, 922337203);
  end;
  Expect<Integer>(Exact).ToBe(10001);
  { and a microsecond before one does not }
  Expect<Boolean>(SandboxDateTimeToUnixMilliseconds(
    SandboxUnixNanosecondsToDateTime(1700000000122999000)) <
    1700000000123).ToBe(True);
end;

procedure TTestSandboxVirtualFileSystem.TestDefaultQuotasAreBounded;
var
  DefaultFs: TSandboxVirtualFileSystem;
begin
  DefaultFs := TSandboxVirtualFileSystem.Create;
  try
    Expect<Int64>(DefaultFs.QuotaBytes).ToBe(16 * 1024 * 1024);
    Expect<Integer>(DefaultFs.NodeQuota).ToBe(4096);
  finally
    DefaultFs.Free;
  end;
end;

procedure TTestSandboxVirtualFileSystem.TestNodeQuotaRejectsAtomically;
var
  LimitedFs: TSandboxVirtualFileSystem;
  Raised: Boolean;
begin
  LimitedFs := TSandboxVirtualFileSystem.Create(0, 1, FClock);
  try
    LimitedFs.MakeDirectory('/first');
    Raised := False;
    try
      LimitedFs.MakeDirectory('/second');
    except
      on E: ESandboxFsQuotaExceeded do
        Raised := True;
    end;
    Expect<Boolean>(Raised).ToBe(True);
    Expect<Integer>(LimitedFs.NodeCount).ToBe(1);
    Expect<Boolean>(LimitedFs.Exists('/second')).ToBe(False);
  finally
    LimitedFs.Free;
  end;

  { Only a recursive call would make the missing parent, so the count has room
    for what this one makes. }
  LimitedFs := TSandboxVirtualFileSystem.Create(0, 2, FClock);
  try
    LimitedFs.MakeDirectory('/first');
    Raised := False;
    try
      LimitedFs.MakeDirectory('/missing/child');
    except
      on E: ESandboxFsNotFound do
        Raised := True;
    end;
    Expect<Boolean>(Raised).ToBe(True);
    Raised := False;
    try
      LimitedFs.MakeDirectory('/missing/child', True);
    except
      on E: ESandboxFsQuotaExceeded do
        Raised := True;
    end;
    Expect<Boolean>(Raised).ToBe(True);
    Expect<Integer>(LimitedFs.NodeCount).ToBe(1);
  finally
    LimitedFs.Free;
  end;
end;

procedure TTestSandboxVirtualFileSystem.TestRootClampCallback;
begin
  FFs.RootClampCallback := HandleRootClamp;

  Expect<string>(FFs.Normalize('/work/..')).ToBe('/');
  Expect<Integer>(FClampCount).ToBe(0);

  Expect<string>(FFs.Normalize('../../secret.txt', '/work')).ToBe(
    '/secret.txt');
  Expect<Integer>(FClampCount).ToBe(1);
  Expect<string>(FLastClampPath).ToBe('../../secret.txt');
  Expect<string>(FLastClampBase).ToBe('/work');
  Expect<string>(FLastCanonicalPath).ToBe('/secret.txt');
end;

{ /data is read-only and holds a.txt and sub/b.txt; /work and /database.txt
  (which shares /data's prefix) stay writable, and /outer/inner, read-only,
  lies inside the writable /outer. }
procedure TTestSandboxVirtualFileSystem.PopulateReadOnlyTree;
begin
  FFs.MakeDirectory('/data/sub', True);
  FFs.WriteAllText('/data/a.txt', 'a');
  FFs.WriteAllText('/data/sub/b.txt', 'b');
  FFs.MakeDirectory('/work');
  FFs.WriteAllText('/work/w.txt', 'w');
  FFs.WriteAllText('/database.txt', 'not data');
  FFs.MakeDirectory('/outer/inner', True);
  FFs.WriteAllText('/outer/other.txt', 'o');
  FFs.WriteAllText('/outer/inner/f.txt', 'f');
  FFs.AddReadOnlyPath('/data');
  FFs.AddReadOnlyPath('/outer/inner');
end;

{ The class and message of the filesystem error the probe raised, or ''. }
function TTestSandboxVirtualFileSystem.ProbeError(
  const AProbe: TSandboxFsProbe; const APath, AOther: string): string;
begin
  FProbePath := APath;
  FProbeOther := AOther;
  Result := '';
  try
    AProbe;
  except
    on E: ESandboxFsError do
      Result := E.ClassName + ': ' + E.Message;
  end;
end;

procedure TTestSandboxVirtualFileSystem.ExpectReadOnly(
  const AProbe: TSandboxFsProbe; const APath, AOther,
  AReportedPath: string);
var
  Reported: string;
begin
  Reported := AReportedPath;
  if Reported = '' then
    Reported := APath;
  Expect<string>(ProbeError(AProbe, APath, AOther)).ToBe(
    'ESandboxFsReadOnly: ' + Reported + ': read-only file system');
end;

procedure TTestSandboxVirtualFileSystem.ProbeRead;
begin
  FFs.ReadAllBytes(FProbePath);
end;

procedure TTestSandboxVirtualFileSystem.ProbeOpenRead;
begin
  FFs.Open(FProbePath, omRead).Free;
end;

procedure TTestSandboxVirtualFileSystem.ProbeStat;
begin
  FFs.Stat(FProbePath);
end;

procedure TTestSandboxVirtualFileSystem.ProbeList;
begin
  FFs.List(FProbePath);
end;

procedure TTestSandboxVirtualFileSystem.ProbeWriteAllBytes;
begin
  FFs.WriteAllBytes(FProbePath, TBytes.Create(1, 2, 3));
end;

procedure TTestSandboxVirtualFileSystem.ProbeWriteAllText;
begin
  FFs.WriteAllText(FProbePath, 'changed');
end;

procedure TTestSandboxVirtualFileSystem.ProbeAppendAllText;
begin
  FFs.AppendAllText(FProbePath, 'more');
end;

procedure TTestSandboxVirtualFileSystem.ProbeOpenWrite;
begin
  FFs.Open(FProbePath, omWrite).Free;
end;

procedure TTestSandboxVirtualFileSystem.ProbeOpenReadWrite;
begin
  FFs.Open(FProbePath, omReadWrite).Free;
end;

procedure TTestSandboxVirtualFileSystem.ProbeOpenAppend;
begin
  FFs.Open(FProbePath, omAppend).Free;
end;

procedure TTestSandboxVirtualFileSystem.ProbeMakeDirectory;
begin
  FFs.MakeDirectory(FProbePath);
end;

procedure TTestSandboxVirtualFileSystem.ProbeMakeDirectoryRecursive;
begin
  FFs.MakeDirectory(FProbePath, True);
end;

procedure TTestSandboxVirtualFileSystem.ProbeTouch;
begin
  FFs.Touch(FProbePath);
end;

procedure TTestSandboxVirtualFileSystem.ProbeDelete;
begin
  FFs.DeletePath(FProbePath);
end;

procedure TTestSandboxVirtualFileSystem.ProbeDeleteRecursive;
begin
  FFs.DeletePath(FProbePath, True);
end;

procedure TTestSandboxVirtualFileSystem.ProbeEmptyDirectory;
begin
  FFs.EmptyDirectory(FProbePath);
end;

procedure TTestSandboxVirtualFileSystem.ProbeRename;
begin
  FFs.RenamePath(FProbePath, FProbeOther);
end;

procedure TTestSandboxVirtualFileSystem.ProbeCopy;
begin
  FFs.CopyPath(FProbePath, FProbeOther);
end;

procedure TTestSandboxVirtualFileSystem.ProbeCopyRecursive;
begin
  FFs.CopyPath(FProbePath, FProbeOther, True);
end;

procedure TTestSandboxVirtualFileSystem.ProbeAddReadOnlyPath;
begin
  FFs.AddReadOnlyPath(FProbePath);
end;

procedure TTestSandboxVirtualFileSystem.TestPathBelowAFileIsNotADirectory;

  procedure ExpectPlace(const AProbe: TSandboxFsProbe);
  begin
    Expect<string>(ProbeError(AProbe, '/file.txt/below', '/new.txt')).ToBe(
      'ESandboxFsNotADirectory: /file.txt: not a directory');
    Expect<string>(ProbeError(AProbe, '/file.txt/deep/below',
      '/new.txt')).ToBe('ESandboxFsNotADirectory: /file.txt: not a directory');
    Expect<string>(ProbeError(AProbe, '/missing/below', '/new.txt')).ToBe(
      'ESandboxFsNotFound: /missing/below: no such file or directory');
  end;

begin
  FFs.WriteAllText('/file.txt', 'kept');
  ExpectPlace(ProbeRead);
  ExpectPlace(ProbeOpenRead);
  ExpectPlace(ProbeStat);
  ExpectPlace(ProbeList);
  ExpectPlace(ProbeWriteAllBytes);
  ExpectPlace(ProbeAppendAllText);
  ExpectPlace(ProbeMakeDirectory);
  ExpectPlace(ProbeTouch);
  ExpectPlace(ProbeDelete);
  ExpectPlace(ProbeDeleteRecursive);
  ExpectPlace(ProbeRename);
  ExpectPlace(ProbeCopy);
  Expect<string>(ProbeError(ProbeRename, '/file.txt', '/file.txt/below')).ToBe(
    'ESandboxFsNotADirectory: /file.txt: not a directory');
  Expect<string>(ProbeError(ProbeCopy, '/file.txt', '/file.txt/below')).ToBe(
    'ESandboxFsNotADirectory: /file.txt: not a directory');
  Expect<string>(ProbeError(ProbeRead, '/missing')).ToBe(
    'ESandboxFsNotFound: /missing: no such file or directory');
  Expect<string>(ProbeError(ProbeMakeDirectoryRecursive,
    '/file.txt/below')).ToBe(
    'ESandboxFsNotADirectory: /file.txt: not a directory');
  Expect<string>(ProbeError(ProbeMakeDirectoryRecursive, '/file.txt')).ToBe(
    'ESandboxFsExists: /file.txt: already exists');
  Expect<Boolean>(FFs.Exists('/file.txt/below')).ToBe(False);
  Expect<string>(FFs.ReadAllText('/file.txt')).ToBe('kept');
  Expect<Integer>(FFs.NodeCount).ToBe(1);
end;

procedure TTestSandboxVirtualFileSystem.TestResolvePathWalksEachName;

  procedure ExpectResolved(const AUse: TSandboxFsPathUse;
    const APath, AExpected: string);
  var
    Actual: string;
  begin
    try
      Actual := FFs.ResolvePath(APath, '/dir', AUse);
    except
      on E: ESandboxFsError do
        Actual := E.ClassName;
    end;
    Expect<string>(APath + ' -> ' + Actual).ToBe(APath + ' -> ' + AExpected);
  end;

  procedure ExpectEveryUse(const APath, AExpected: string);
  var
    Use: TSandboxFsPathUse;
  begin
    for Use := Low(TSandboxFsPathUse) to High(TSandboxFsPathUse) do
      ExpectResolved(Use, APath, AExpected);
  end;

const
  NOT_A_DIRECTORY = 'ESandboxFsNotADirectory';
  NOT_FOUND = 'ESandboxFsNotFound';
  IS_A_DIRECTORY = 'ESandboxFsIsADirectory';
begin
  FFs.MakeDirectory('/dir/sub', True);
  FFs.WriteAllText('/file.txt', '');
  FFs.WriteAllText('/dir/in.txt', '');

  ExpectEveryUse('/file.txt', '/file.txt');
  ExpectEveryUse('/new', '/new');
  ExpectEveryUse('in.txt', '/dir/in.txt');
  ExpectEveryUse('./sub//.././../file.txt', '/file.txt');
  ExpectEveryUse('/../../dir/new', '/dir/new');
  ExpectEveryUse('', NOT_FOUND);
  ExpectEveryUse('/file.txt/new', NOT_A_DIRECTORY);
  ExpectEveryUse('/file.txt/.', NOT_A_DIRECTORY);
  ExpectEveryUse('/file.txt/..', NOT_A_DIRECTORY);
  ExpectEveryUse('/file.txt/../new', NOT_A_DIRECTORY);
  ExpectEveryUse('in.txt/../../new', NOT_A_DIRECTORY);

  { Below a missing directory }
  ExpectResolved(puFind, '/new/../file.txt', NOT_FOUND);
  ExpectResolved(puWriteFile, '/new/deep', NOT_FOUND);
  ExpectResolved(puMakeDirectory, 'new/deep', NOT_FOUND);

  { A last '/' }
  ExpectResolved(puFind, '/dir/', '/dir');
  ExpectResolved(puFind, '/file.txt/', NOT_A_DIRECTORY);
  ExpectResolved(puDeleteTree, '/file.txt/', NOT_A_DIRECTORY);
  ExpectResolved(puMakeDirectory, '/new/', '/new');
  ExpectResolved(puWriteFile, '/new/', IS_A_DIRECTORY);
  ExpectResolved(puWriteFile, '/file.txt/', IS_A_DIRECTORY);
  ExpectResolved(puWriteFile, 'sub', IS_A_DIRECTORY);

  ExpectResolved(puDeleteTree, 'sub/.', 'ESandboxFsInvalidPath');
  ExpectResolved(puDeleteTree, '.', 'ESandboxFsInvalidPath');
  ExpectResolved(puDeleteTree, './', 'ESandboxFsInvalidPath');
  ExpectResolved(puFind, 'sub/.', '/dir/sub');

  { A read-only path is refused as that by what would make something there. }
  FFs.AddReadOnlyPath('/locked');
  ExpectResolved(puWriteFile, '/locked/new/a', 'ESandboxFsReadOnly');
  ExpectResolved(puMakeDirectory, '/locked/new/a', 'ESandboxFsReadOnly');
  ExpectResolved(puWriteFile, '/locked/new/', 'ESandboxFsReadOnly');
  ExpectResolved(puWriteFile, '/locked/', 'ESandboxFsReadOnly');
  FFs.MakeDirectory('/marked');
  FFs.AddReadOnlyPath('/marked');
  ExpectResolved(puWriteFile, '/marked', IS_A_DIRECTORY);
  ExpectResolved(puWriteFile, '/marked/', IS_A_DIRECTORY);
  ExpectResolved(puFind, '/locked/new/a', NOT_FOUND);
end;

procedure TTestSandboxVirtualFileSystem.TestResolvePathReportsAnEscapeOnce;
begin
  FFs.RootClampCallback := HandleRootClamp;
  Expect<string>(FFs.ResolvePath('../../a', '/', puWriteFile)).ToBe('/a');
  Expect<Integer>(FClampCount).ToBe(1);
end;

procedure TTestSandboxVirtualFileSystem.TestRenamePathReplacesWhatRenameDoes;
begin
  FFs.WriteAllText('/a.txt', 'a');
  FFs.WriteAllText('/b.txt', 'bb');
  FFs.MakeDirectory('/empty');
  FFs.MakeDirectory('/full');
  FFs.WriteAllText('/full/in.txt', 'in');

  Expect<string>(ProbeError(ProbeRename, '/a.txt', '/empty')).ToBe(
    'ESandboxFsIsADirectory: /empty: is a directory');
  Expect<string>(ProbeError(ProbeRename, '/full', '/a.txt')).ToBe(
    'ESandboxFsNotADirectory: /a.txt: not a directory');
  Expect<string>(ProbeError(ProbeRename, '/empty', '/full')).ToBe(
    'ESandboxFsNotEmpty: /full: directory not empty');
  Expect<string>(ProbeError(ProbeRename, '/full/in.txt', '/full')).ToBe(
    'ESandboxFsNotEmpty: /full: directory not empty');
  Expect<string>(ProbeError(ProbeRename, '/full', '/full/deeper')).ToBe(
    'ESandboxFsInvalidPath: /full: cannot move a directory into itself');
  Expect<string>(ProbeError(ProbeRename, '/full', '/full')).ToBe('');
  Expect<string>(ProbeError(ProbeRename, '/a.txt', '/')).ToBe(
    'ESandboxFsInvalidPath: /: cannot replace the root');
  Expect<Integer>(FFs.NodeCount).ToBe(5);

  FFs.RenamePath('/a.txt', '/b.txt');
  Expect<string>(FFs.ReadAllText('/b.txt')).ToBe('a');
  Expect<Boolean>(FFs.Exists('/a.txt')).ToBe(False);
  FFs.RenamePath('/full', '/empty');
  Expect<string>(FFs.ReadAllText('/empty/in.txt')).ToBe('in');
  Expect<Boolean>(FFs.Exists('/full')).ToBe(False);
  Expect<Integer>(FFs.NodeCount).ToBe(3);
  Expect<Int64>(FFs.UsedBytes).ToBe(3);
end;

procedure TTestSandboxVirtualFileSystem.TestRefusedRenameKeepsItsTarget;
var
  Deep: string;
begin
  Deep := '';
  while Length(Deep) < 8000 do
    Deep := Deep + '/' + StringOfChar('n', 200);
  FFs.MakeDirectory(Deep + '/empty', True);
  FFs.MakeDirectory('/tree/' + StringOfChar('t', 200), True);
  Expect<string>(Copy(ProbeError(ProbeRename, '/tree', Deep + '/empty'), 1,
    21)).ToBe('ESandboxFsNameTooLong');
  Expect<Boolean>(FFs.IsDirectory(Deep + '/empty')).ToBe(True);
  Expect<Boolean>(FFs.IsDirectory('/tree')).ToBe(True);
end;

procedure TTestSandboxVirtualFileSystem.TestCopyPathNamesItsTarget;
begin
  FFs.WriteAllText('/a.txt', 'a');
  FFs.MakeDirectory('/from');
  FFs.MakeDirectory('/into');
  Expect<string>(ProbeError(ProbeCopy, '/a.txt', '/into')).ToBe(
    'ESandboxFsIsADirectory: /into: is a directory');
  Expect<string>(ProbeError(ProbeCopy, '/a.txt', '/')).ToBe(
    'ESandboxFsIsADirectory: /: is a directory');
  Expect<string>(ProbeError(ProbeCopyRecursive, '/from', '/into')).ToBe(
    'ESandboxFsExists: /into: already exists');
  Expect<string>(ProbeError(ProbeCopyRecursive, '/from', '/a.txt')).ToBe(
    'ESandboxFsExists: /a.txt: already exists');
  Expect<Integer>(Length(FFs.List('/into'))).ToBe(0);
  Expect<Integer>(FFs.NodeCount).ToBe(3);
end;

procedure TTestSandboxVirtualFileSystem.TestEmptyDirectoryKeepsTheDirectory;
var
  Handle: TSandboxFsFile;
begin
  FFs.MakeDirectory('/dir/a/b', True);
  FFs.MakeDirectory('/dir/z/marked', True);
  FFs.WriteAllText('/dir/f.txt', 'text');
  FFs.WriteAllText('/other.txt', 'kept');
  Expect<string>(ProbeError(ProbeEmptyDirectory, '/')).ToBe(
    'ESandboxFsInvalidPath: /: cannot empty the root');
  Expect<string>(ProbeError(ProbeEmptyDirectory, '/other.txt')).ToBe(
    'ESandboxFsNotADirectory: /other.txt: not a directory');
  Handle := FFs.Open('/dir/f.txt', omRead);
  try
    Expect<string>(ProbeError(ProbeEmptyDirectory, '/dir')).ToBe(
      'ESandboxFsBusy: /dir: resource busy (open handle)');
  finally
    Handle.Free;
  end;
  Expect<Integer>(FFs.NodeCount).ToBe(7);

  FFs.EmptyDirectory('/dir');
  Expect<Boolean>(FFs.IsDirectory('/dir')).ToBe(True);
  Expect<Integer>(FFs.NodeCount).ToBe(2);
  Expect<Int64>(FFs.UsedBytes).ToBe(4);
  FFs.EmptyDirectory('/dir');

  FFs.MakeDirectory('/dir/a', True);
  FFs.MakeDirectory('/dir/z/marked', True);
  FFs.AddReadOnlyPath('/dir/z/marked');
  ExpectReadOnly(ProbeEmptyDirectory, '/dir');
  Expect<Integer>(FFs.NodeCount).ToBe(5);
end;

{ The results are those of Node 26 on Linux. }
procedure TTestSandboxVirtualFileSystem.TestMakeDirectoryTreeMakesEachName;

  procedure ExpectMade(const APath, AExpected, AThere: string);
  var
    Actual: string;
  begin
    try
      Actual := FFs.MakeDirectoryTree(APath, '/work');
    except
      on E: ESandboxFsError do
        Actual := E.ClassName;
    end;
    Expect<string>(APath + ' -> ' + Actual).ToBe(APath + ' -> ' + AExpected);
    if AThere <> '' then
      Expect<Boolean>(FFs.IsDirectory(AThere)).ToBe(True);
  end;

var
  Nodes: Integer;
begin
  FFs.RootClampCallback := HandleRootClamp;
  FFs.MakeDirectory('/work/dir', True);
  FFs.WriteAllText('/work/f.txt', '');

  ExpectMade('a/b', 'a', '/work/a/b');
  ExpectMade('./c//d/', './c/', '/work/c/d');
  ExpectMade('t/', 't/', '/work/t');
  ExpectMade('u//', 'u//', '/work/u');
  ExpectMade('dir/../e/f', 'dir/../e', '/work/e/f');
  ExpectMade('g/../h/../i', 'g', '/work/i');
  Expect<Boolean>(FFs.IsDirectory('/work/g') and
    FFs.IsDirectory('/work/h')).ToBe(True);
  ExpectMade('j/k/../../dir/l', 'j', '/work/dir/l');
  Expect<Boolean>(FFs.IsDirectory('/work/j/k')).ToBe(True);
  ExpectMade('m/..', 'm', '/work/m');
  ExpectMade('n/.', 'n', '/work/n');
  ExpectMade('/o/p', '/o', '/o/p');
  ExpectMade('../../q', '../../q', '/q');
  Expect<Integer>(FClampCount).ToBe(1);
  ExpectMade('r/../f.txt', 'ESandboxFsExists', '/work/r');

  Nodes := FFs.NodeCount;
  ExpectMade('dir', '', '');
  ExpectMade('/', '', '');
  ExpectMade('f.txt', 'ESandboxFsExists', '');
  ExpectMade('f.txt/', 'ESandboxFsNotADirectory', '');
  ExpectMade('f.txt/s', 'ESandboxFsNotADirectory', '');
  ExpectMade('f.txt/../s', 'ESandboxFsNotADirectory', '');
  ExpectMade('', 'ESandboxFsNotFound', '');
  FFs.AddReadOnlyPath('/locked');
  ExpectMade('/locked/s/../../t', 'ESandboxFsReadOnly', '');
  FFs.WriteAllText('/marked.txt', '');
  FFs.AddReadOnlyPath('/marked.txt');
  ExpectMade('/marked.txt/s', 'ESandboxFsReadOnly', '');
  { A path without a '..' is made whole or not at all. }
  ExpectMade('s/' + StringOfChar('s', 300), 'ESandboxFsNameTooLong', '');
  FFs.DeletePath('/work', True);
  ExpectMade('s', 'ESandboxFsNotFound', '');
  Expect<Boolean>(FFs.NodeCount < Nodes).ToBe(True);
end;

procedure TTestSandboxVirtualFileSystem.TestReadOnlyPathsRefuseFileWrites;
const
  PATHS: array[0..4] of string = ('/data/a.txt', '/data/sub/b.txt',
    '/data/new.txt', '/data/missing/new.txt', '/outer/inner/f.txt');
var
  UsedBefore: Int64;
  NodesBefore: Integer;
  Index: Integer;
begin
  PopulateReadOnlyTree;
  UsedBefore := FFs.UsedBytes;
  NodesBefore := FFs.NodeCount;
  for Index := Low(PATHS) to High(PATHS) do
  begin
    ExpectReadOnly(ProbeWriteAllBytes, PATHS[Index]);
    ExpectReadOnly(ProbeWriteAllText, PATHS[Index]);
    ExpectReadOnly(ProbeAppendAllText, PATHS[Index]);
    ExpectReadOnly(ProbeOpenWrite, PATHS[Index]);
    ExpectReadOnly(ProbeOpenReadWrite, PATHS[Index]);
    ExpectReadOnly(ProbeOpenAppend, PATHS[Index]);
  end;
  { A spelling through '..' or a relative path is refused under its
    canonical name. }
  ExpectReadOnly(ProbeWriteAllText, '/work/../data/./a.txt', '',
    '/data/a.txt');
  ExpectReadOnly(ProbeWriteAllText, 'data/sub/../c.txt', '', '/data/c.txt');

  Expect<string>(FFs.ReadAllText('/data/a.txt')).ToBe('a');
  Expect<string>(FFs.ReadAllText('/data/sub/b.txt')).ToBe('b');
  Expect<string>(FFs.ReadAllText('/outer/inner/f.txt')).ToBe('f');
  Expect<Boolean>(FFs.Exists('/data/new.txt')).ToBe(False);
  Expect<Boolean>(FFs.Exists('/data/c.txt')).ToBe(False);
  Expect<Int64>(FFs.UsedBytes).ToBe(UsedBefore);
  Expect<Integer>(FFs.NodeCount).ToBe(NodesBefore);
end;

procedure TTestSandboxVirtualFileSystem.TestReadOnlyPathsRefuseCreatingAndTouching;
var
  NodesBefore: Integer;
  ModifiedBefore: TDateTime;
begin
  FClock.Value := TimeAt(10);
  PopulateReadOnlyTree;
  NodesBefore := FFs.NodeCount;
  ModifiedBefore := FFs.Stat('/data/a.txt').ModifiedAt;

  FClock.Value := TimeAt(20);
  ExpectReadOnly(ProbeMakeDirectory, '/data/new');
  ExpectReadOnly(ProbeMakeDirectoryRecursive, '/data/x/y/z');
  ExpectReadOnly(ProbeMakeDirectoryRecursive, '/outer/inner/deeper');
  ExpectReadOnly(ProbeTouch, '/data/a.txt');
  ExpectReadOnly(ProbeTouch, '/data/new.txt');
  ExpectReadOnly(ProbeTouch, '/data/sub');

  { Creating nothing is not a write: an existing directory still satisfies
    a recursive mkdir, and a plain one still reports that it exists. }
  FFs.MakeDirectory('/data', True);
  FFs.MakeDirectory('/data/sub', True);
  Expect<string>(ProbeError(ProbeMakeDirectory, '/data/sub')).ToBe(
    'ESandboxFsExists: /data/sub: already exists');
  { The writable part of a path is still created. }
  FFs.MakeDirectory('/outer/new', True);

  Expect<Integer>(FFs.NodeCount).ToBe(NodesBefore + 1);
  Expect<Boolean>(FFs.Exists('/data/x')).ToBe(False);
  ExpectTime(FFs.Stat('/data/a.txt').ModifiedAt, ModifiedBefore);
end;

procedure TTestSandboxVirtualFileSystem.TestReadOnlyPathsRefuseDeleting;
begin
  PopulateReadOnlyTree;
  ExpectReadOnly(ProbeDelete, '/data/a.txt');
  ExpectReadOnly(ProbeDeleteRecursive, '/data/sub');
  ExpectReadOnly(ProbeDeleteRecursive, '/data');
  ExpectReadOnly(ProbeDeleteRecursive, '/outer/inner');
  { A writable directory that holds a read-only one cannot be deleted
    either: the read-only one would go with it. }
  ExpectReadOnly(ProbeDeleteRecursive, '/outer');

  Expect<Boolean>(FFs.Exists('/data/a.txt')).ToBe(True);
  Expect<Boolean>(FFs.Exists('/data/sub/b.txt')).ToBe(True);
  Expect<Boolean>(FFs.Exists('/outer/inner/f.txt')).ToBe(True);
  Expect<Boolean>(FFs.Exists('/outer/other.txt')).ToBe(True);

  { Its writable contents can be. }
  FFs.DeletePath('/outer/other.txt');
  Expect<Boolean>(FFs.Exists('/outer/other.txt')).ToBe(False);
end;

procedure TTestSandboxVirtualFileSystem.TestReadOnlyPathsRefuseMovingAndCopying;
begin
  PopulateReadOnlyTree;
  { Moving out of, within, or into a read-only path. }
  ExpectReadOnly(ProbeRename, '/data/a.txt', '/work/a.txt');
  ExpectReadOnly(ProbeRename, '/data/a.txt', '/data/c.txt');
  ExpectReadOnly(ProbeRename, '/data', '/work/data');
  ExpectReadOnly(ProbeRename, '/work/w.txt', '/data/w.txt', '/data/w.txt');
  ExpectReadOnly(ProbeRename, '/work/w.txt', '/data/sub', '/data/sub');
  ExpectReadOnly(ProbeRename, '/work/w.txt', '/data/a.txt', '/data/a.txt');
  { Moving a writable directory that holds a read-only one. }
  ExpectReadOnly(ProbeRename, '/outer', '/moved');
  { A missing parent under a read-only path is EROFS, as for a write. }
  ExpectReadOnly(ProbeRename, '/work/w.txt', '/data/missing/w.txt',
    '/data/missing/w.txt');
  ExpectReadOnly(ProbeCopy, '/work/w.txt', '/data/missing/w.txt',
    '/data/missing/w.txt');

  { Copying into a read-only path; reading one to copy it elsewhere is
    allowed. }
  ExpectReadOnly(ProbeCopy, '/work/w.txt', '/data/w.txt', '/data/w.txt');
  ExpectReadOnly(ProbeCopy, '/work/w.txt', '/data/a.txt', '/data/a.txt');
  ExpectReadOnly(ProbeCopy, '/work/w.txt', '/data', '/data');
  ExpectReadOnly(ProbeCopyRecursive, '/work', '/data/work', '/data/work');
  FFs.CopyPath('/data', '/copied', True);
  FFs.CopyPath('/outer', '/outer-copy', True);

  Expect<string>(FFs.ReadAllText('/data/a.txt')).ToBe('a');
  Expect<Boolean>(FFs.Exists('/data/w.txt')).ToBe(False);
  Expect<Boolean>(FFs.Exists('/data/c.txt')).ToBe(False);
  Expect<Boolean>(FFs.Exists('/work/w.txt')).ToBe(True);
  Expect<Boolean>(FFs.Exists('/outer/inner/f.txt')).ToBe(True);
  { A copy is a new path, writable unless it is marked. }
  Expect<string>(FFs.ReadAllText('/copied/sub/b.txt')).ToBe('b');
  FFs.WriteAllText('/copied/sub/b.txt', 'changed');
  FFs.WriteAllText('/outer-copy/inner/f.txt', 'changed');

  FFs.RenamePath('/work/w.txt', '/work/renamed.txt');
  Expect<Boolean>(FFs.Exists('/work/renamed.txt')).ToBe(True);
end;

procedure TTestSandboxVirtualFileSystem.TestReadOnlyPathsLeaveReadsAndOtherPaths;
var
  Handle: TSandboxFsFile;
begin
  PopulateReadOnlyTree;
  Expect<string>(FFs.ReadAllText('/data/a.txt')).ToBe('a');
  Expect<Integer>(Length(FFs.ReadAllBytes('/data/sub/b.txt'))).ToBe(1);
  Expect<Integer>(Length(FFs.List('/data'))).ToBe(2);
  Expect<Int64>(FFs.Stat('/data/a.txt').Size).ToBe(1);
  Expect<string>(FFs.SnapshotReadAllText('/data/a.txt')).ToBe('a');
  Handle := FFs.Open('/data/a.txt', omRead);
  try
    Expect<string>(Handle.ReadText(10)).ToBe('a');
  finally
    Handle.Free;
  end;

  Expect<Boolean>(FFs.IsReadOnly('/data')).ToBe(True);
  Expect<Boolean>(FFs.IsReadOnly('/data/sub/b.txt')).ToBe(True);
  Expect<Boolean>(FFs.IsReadOnly('/data/missing')).ToBe(True);
  Expect<Boolean>(FFs.IsReadOnly('/work/../data/a.txt')).ToBe(True);
  Expect<Boolean>(FFs.IsReadOnly('/')).ToBe(False);
  Expect<Boolean>(FFs.IsReadOnly('/dat')).ToBe(False);
  Expect<Boolean>(FFs.IsReadOnly('/database.txt')).ToBe(False);
  Expect<Boolean>(FFs.IsReadOnly('/outer')).ToBe(False);
  Expect<Boolean>(FFs.IsReadOnly('/outer/inner/f.txt')).ToBe(True);

  { A path that only shares the read-only path's prefix stays writable. }
  FFs.WriteAllText('/database.txt', 'changed');
  FFs.AppendAllText('/work/w.txt', '!');
  FFs.MakeDirectory('/data2');
  Expect<string>(FFs.ReadAllText('/database.txt')).ToBe('changed');
  Expect<string>(FFs.ReadAllText('/work/w.txt')).ToBe('w!');
end;

procedure TTestSandboxVirtualFileSystem.TestReadOnlyPathsCoverPathsNotYetCreated;
var
  RootFs: TSandboxVirtualFileSystem;
  Message: string;
begin
  FFs.AddReadOnlyPath('later/../later/');
  Expect<Boolean>(FFs.IsReadOnly('/later')).ToBe(True);
  ExpectReadOnly(ProbeMakeDirectory, '/later');
  ExpectReadOnly(ProbeMakeDirectoryRecursive, '/later/x');
  ExpectReadOnly(ProbeWriteAllText, '/later');
  FFs.MakeDirectory('/lat');
  Expect<Boolean>(FFs.Exists('/later')).ToBe(False);

  { A tree moved or copied to a missing ancestor of a mark would create
    entries under it. }
  FFs.AddReadOnlyPath('/up/deep/mark');
  FFs.MakeDirectory('/up');
  FFs.MakeDirectory('/tree/mark', True);
  FFs.WriteAllText('/tree/mark/f.txt', 'f');
  ExpectReadOnly(ProbeRename, '/tree', '/up/deep', '/up/deep');
  ExpectReadOnly(ProbeCopyRecursive, '/tree', '/up/deep', '/up/deep');
  Expect<Boolean>(FFs.Exists('/up/deep')).ToBe(False);
  Expect<Boolean>(FFs.Exists('/tree/mark/f.txt')).ToBe(True);
  { A file lands only at the destination, so it may go there, as a write
    may. }
  FFs.WriteAllText('/x.txt', 'x');
  FFs.CopyPath('/x.txt', '/up/deep');
  FFs.DeletePath('/up/deep');
  FFs.RenamePath('/x.txt', '/up/deep');
  Expect<string>(FFs.ReadAllText('/up/deep')).ToBe('x');
  FFs.DeletePath('/up/deep');
  { Next to the mark is still writable. }
  FFs.RenamePath('/tree', '/up/other');
  Expect<Boolean>(FFs.Exists('/up/other/mark/f.txt')).ToBe(True);

  { An empty path would normalize to the root. }
  Expect<string>(ProbeError(ProbeAddReadOnlyPath, '')).ToBe(
    'ESandboxFsInvalidPath: read-only path is empty');
  Expect<Boolean>(FFs.IsReadOnly('/lat')).ToBe(False);

  { Marking the root makes everything read-only. }
  RootFs := TSandboxVirtualFileSystem.Create(0, FClock);
  try
    RootFs.WriteAllText('/file.txt', 'x');
    RootFs.AddReadOnlyPath('/');
    Expect<Boolean>(RootFs.IsReadOnly('/anything')).ToBe(True);
    Message := '';
    try
      RootFs.MakeDirectory('/new');
    except
      on E: ESandboxFsReadOnly do
        Message := E.Message;
    end;
    Expect<string>(Message).ToBe('/new: read-only file system');
    Message := '';
    try
      RootFs.DeletePath('/file.txt');
    except
      on E: ESandboxFsReadOnly do
        Message := E.Message;
    end;
    Expect<string>(Message).ToBe('/file.txt: read-only file system');
  finally
    RootFs.Free;
  end;
end;

procedure TTestSandboxVirtualFileSystem.TestReadOnlyPathsReachOpenHandlesAndForks;
var
  Handle: TSandboxFsFile;
  Forked: TSandboxVirtualFileSystem;
  Data: TBytes;
  Message: string;
begin
  PopulateReadOnlyTree;
  { A handle opened before its path was marked stops writing once it is. }
  Handle := FFs.Open('/work/w.txt', omReadWrite);
  try
    FFs.AddReadOnlyPath('/work');
    Data := TBytes.Create(65);
    Message := '';
    try
      Handle.Write(Data[0], 1);
    except
      on E: ESandboxFsReadOnly do
        Message := E.Message;
    end;
    Expect<string>(Message).ToBe('/work/w.txt: read-only file system');
    Message := '';
    try
      Handle.Truncate(0);
    except
      on E: ESandboxFsReadOnly do
        Message := E.Message;
    end;
    Expect<string>(Message).ToBe('/work/w.txt: read-only file system');
  finally
    Handle.Free;
  end;
  Expect<string>(FFs.ReadAllText('/work/w.txt')).ToBe('w');

  Forked := FFs.Fork;
  try
    Expect<Boolean>(Forked.IsReadOnly('/data/a.txt')).ToBe(True);
    Expect<Boolean>(Forked.IsReadOnly('/work')).ToBe(True);
    Expect<Boolean>(Forked.IsReadOnly('/database.txt')).ToBe(False);
    Message := '';
    try
      Forked.WriteAllText('/data/a.txt', 'changed');
    except
      on E: ESandboxFsReadOnly do
        Message := E.Message;
    end;
    Expect<string>(Message).ToBe('/data/a.txt: read-only file system');
  finally
    Forked.Free;
  end;
end;

function FilledBytes(const ACount: Integer): TBytes;
begin
  Result := nil;
  SetLength(Result, ACount);
  if ACount > 0 then
    FillChar(Result[0], ACount, 65);
end;

procedure TTestSandboxVirtualFileSystem.TestWholeFileWritesHoldExactlyTheirBytes;
const
  SIZES: array[0..7] of Integer = (1, 63, 64, 65, 4096, 4097,
    1024 * 1024 + 1, 0);
var
  Index: Integer;
begin
  { A size just above a power of two is the case a doubling buffer rounds
    up the most. }
  for Index := Low(SIZES) to High(SIZES) do
  begin
    FFs.WriteAllBytes('/file.bin', FilledBytes(SIZES[Index]));
    Expect<Int64>(FFs.SnapshotAllocatedBytes('/file.bin')).ToBe(
      SIZES[Index]);
    Expect<Int64>(FFs.Stat('/file.bin').Size).ToBe(SIZES[Index]);
    Expect<Int64>(FFs.UsedBytes).ToBe(SIZES[Index]);
  end;

  { A shrinking rewrite releases the larger buffer. }
  FFs.WriteAllBytes('/file.bin', FilledBytes(100000));
  FFs.WriteAllBytes('/file.bin', FilledBytes(10));
  Expect<Int64>(FFs.SnapshotAllocatedBytes('/file.bin')).ToBe(10);
  Expect<Int64>(FFs.UsedBytes).ToBe(10);
  Expect<Integer>(Length(FFs.ReadAllBytes('/file.bin'))).ToBe(10);

  { 'h', 'é' (two bytes), 'llo'. }
  FFs.WriteAllText('/file.txt', 'h' + #$C3#$A9 + 'llo');
  Expect<Int64>(FFs.SnapshotAllocatedBytes('/file.txt')).ToBe(6);
  Expect<Int64>(FFs.UsedBytes).ToBe(16);
end;

procedure TTestSandboxVirtualFileSystem.TestHandleWritesStillGrowByDoubling;
var
  Handle: TSandboxFsFile;
  Data: TBytes;
begin
  FFs.WriteAllBytes('/file.bin', FilledBytes(65));
  FFs.AppendAllText('/file.bin', 'x');
  Expect<Int64>(FFs.SnapshotAllocatedBytes('/file.bin')).ToBe(130);
  FFs.AppendAllText('/file.bin', 'y');
  Expect<Int64>(FFs.SnapshotAllocatedBytes('/file.bin')).ToBe(130);
  Expect<Int64>(FFs.Stat('/file.bin').Size).ToBe(67);
  Expect<Int64>(FFs.UsedBytes).ToBe(67);

  Data := FilledBytes(100);
  Handle := FFs.Open('/stream.bin', omWrite);
  try
    Handle.Write(Data[0], Length(Data));
  finally
    Handle.Free;
  end;
  Expect<Int64>(FFs.SnapshotAllocatedBytes('/stream.bin')).ToBe(128);
  Expect<Int64>(FFs.Stat('/stream.bin').Size).ToBe(100);
  Expect<Int64>(FFs.UsedBytes).ToBe(167);
end;

procedure TTestSandboxVirtualFileSystem.TestWriteRefusedByQuotaChangesNothing;
var
  LimitedFs: TSandboxVirtualFileSystem;

  procedure ExpectRefused(const APath: string; const AAppend: Boolean);
  var
    Raised: Boolean;
  begin
    Raised := False;
    try
      if AAppend then
        LimitedFs.AppendAllText(APath, StringOfChar('x', 1000))
      else
        LimitedFs.WriteAllBytes(APath, FilledBytes(1000));
    except
      on E: ESandboxFsQuotaExceeded do
        Raised := True;
    end;
    Expect<Boolean>(Raised).ToBe(True);
  end;

begin
  LimitedFs := TSandboxVirtualFileSystem.Create(100, FClock);
  try
    LimitedFs.WriteAllText('/file.txt', StringOfChar('a', 50));
    ExpectRefused('/file.txt', False);
    ExpectRefused('/file.txt', True);
    Expect<string>(LimitedFs.ReadAllText('/file.txt')).ToBe(
      StringOfChar('a', 50));
    Expect<Int64>(LimitedFs.SnapshotAllocatedBytes('/file.txt')).ToBe(50);
    Expect<Int64>(LimitedFs.UsedBytes).ToBe(50);

    ExpectRefused('/new.bin', False);
    ExpectRefused('/new.bin', True);
    Expect<Boolean>(LimitedFs.Exists('/new.bin')).ToBe(False);
    Expect<Integer>(LimitedFs.NodeCount).ToBe(1);

    { The new content counts instead of the old, not beside it. }
    LimitedFs.WriteAllBytes('/file.txt', FilledBytes(100));
    Expect<Int64>(LimitedFs.SnapshotAllocatedBytes('/file.txt')).ToBe(100);
    Expect<Int64>(LimitedFs.UsedBytes).ToBe(100);
  finally
    LimitedFs.Free;
  end;
end;

procedure TTestSandboxVirtualFileSystem.TestRefusedStoreMakesNoDirectory;
var
  LimitedFs: TSandboxVirtualFileSystem;

  procedure ExpectRefused(const APath: string; const ALength: Integer;
    const AError: string);
  var
    Raised: string;
  begin
    Raised := '';
    try
      LimitedFs.StoreAllBytes(APath, FilledBytes(ALength));
    except
      on E: ESandboxFsError do
        Raised := E.ClassName;
    end;
    Expect<string>(Raised).ToBe(AError);
    Expect<Integer>(LimitedFs.NodeCount).ToBe(1);
  end;

begin
  LimitedFs := TSandboxVirtualFileSystem.Create(100, 3, FClock);
  try
    { A read-only path below a new directory does not get in the way of the
      quota's error. }
    LimitedFs.AddReadOnlyPath('/new/config.json');
    LimitedFs.StoreAllBytes('/file.bin', FilledBytes(50));
    ExpectRefused('/new/big.bin', 51, 'ESandboxFsQuotaExceeded');
    ExpectRefused('/new/deep/small.bin', 1, 'ESandboxFsQuotaExceeded');
    ExpectRefused('/new/config.json', 1, 'ESandboxFsReadOnly');
    ExpectRefused('/new/' + StringOfChar('n', 256), 1,
      'ESandboxFsNameTooLong');
    ExpectRefused('/file.bin/below/small.bin', 1, 'ESandboxFsNotADirectory');
    LimitedFs.StoreAllBytes('/new/fits.bin', FilledBytes(50));
    Expect<Integer>(Length(LimitedFs.ReadAllBytes('/new/fits.bin'))).ToBe(50);
  finally
    LimitedFs.Free;
  end;
end;

procedure TTestSandboxVirtualFileSystem.TestCopyOntoAnOpenFileIsRefused;
var
  AccessedAt: TDateTime;
  Handle: TSandboxFsFile;
begin
  FFs.WriteAllText('/source.txt', 'source');
  FFs.WriteAllText('/open.txt', 'open');
  AccessedAt := FFs.Stat('/source.txt').AccessedAt;
  FClock.Value := FClock.Value + 1;
  Handle := FFs.Open('/open.txt', omRead);
  try
    Expect<string>(ProbeError(ProbeCopy, '/source.txt', '/open.txt')).ToBe(
      'ESandboxFsBusy: /open.txt: resource busy (open handle)');
  finally
    Handle.Free;
  end;
  { It is refused before the copy is made, which reads the source. }
  Expect<Boolean>(FFs.Stat('/source.txt').AccessedAt = AccessedAt).ToBe(True);
  Expect<string>(FFs.ReadAllText('/open.txt')).ToBe('open');
  Expect<Int64>(FFs.UsedBytes).ToBe(10);
end;

procedure TTestSandboxVirtualFileSystem.TestFileMadeShorterGivesItsBufferBack;
var
  Handle: TSandboxFsFile;
begin
  FFs.WriteAllBytes('/opened.bin', FilledBytes(1000));
  FFs.Open('/opened.bin', omWrite).Free;
  Expect<Int64>(FFs.SnapshotAllocatedBytes('/opened.bin')).ToBe(0);

  FFs.WriteAllBytes('/cut.bin', FilledBytes(1000));
  Handle := FFs.Open('/cut.bin', omReadWrite);
  try
    Handle.Truncate(501);
    Expect<Boolean>(FFs.SnapshotAllocatedBytes('/cut.bin') <= 2 * 501).ToBe(
      True);
    Handle.Truncate(500);
    Expect<Int64>(FFs.SnapshotAllocatedBytes('/cut.bin')).ToBe(500);
    Expect<Integer>(FFs.ReadAllBytes('/cut.bin')[499]).ToBe(
      FilledBytes(1000)[499]);
    Handle.Truncate(0);
    Expect<Int64>(FFs.SnapshotAllocatedBytes('/cut.bin')).ToBe(0);
    { What was cut off does not come back. }
    Handle.Truncate(3);
    Expect<Integer>(FFs.ReadAllBytes('/cut.bin')[2]).ToBe(0);
  finally
    Handle.Free;
  end;
  Expect<Int64>(FFs.UsedBytes).ToBe(3);
end;

procedure TTestSandboxVirtualFileSystem.TestNamesHaveALongestLength;
const
  TOO_LONG = 'ESandboxFsNameTooLong: ' +
    'nnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnn...: name too long: ' +
    '256 UTF-16 code units, at most 255 are allowed';
var
  Longest, TooLong: string;
begin
  Longest := '/' + StringOfChar('n', 255);
  TooLong := '/' + StringOfChar('n', 256);
  FFs.MakeDirectory(Longest);
  FFs.WriteAllText(Longest + Longest, 'x');
  Expect<string>(FFs.ReadAllText(Longest + Longest)).ToBe('x');
  FFs.WriteAllText('/file.txt', 'x');

  Expect<string>(ProbeError(ProbeWriteAllBytes, TooLong, '')).ToBe(TOO_LONG);
  Expect<string>(ProbeError(ProbeTouch, TooLong, '')).ToBe(TOO_LONG);
  Expect<string>(ProbeError(ProbeMakeDirectory, TooLong, '')).ToBe(TOO_LONG);
  Expect<string>(ProbeError(ProbeRename, '/file.txt', TooLong)).ToBe(TOO_LONG);
  Expect<string>(ProbeError(ProbeCopy, '/file.txt', TooLong)).ToBe(TOO_LONG);
  { No directory of a path is made when a name in it is too long. }
  Expect<string>(ProbeError(ProbeMakeDirectoryRecursive,
    '/a/b' + TooLong, '')).ToBe(
    TOO_LONG);
  Expect<Boolean>(FFs.Exists('/a')).ToBe(False);
  Expect<Boolean>(FFs.Exists(TooLong)).ToBe(False);
end;

procedure TTestSandboxVirtualFileSystem.TestPathsHaveALongestLength;
const
  TOO_LONG = 'ESandboxFsNameTooLong: ' +
    '/nnnnnnnnnnnnnnnnnnnnnnnnnnnnnnn...: path too long: ' +
    '8193 UTF-16 code units, at most 8192 are allowed';
var
  Deep: string;
  Index, Nodes: Integer;
begin
  { 31 directories, whose path has 7,936 code units }
  Deep := '';
  for Index := 1 to 31 do
    Deep := Deep + '/' + StringOfChar('n', 255);
  FFs.MakeDirectory(Deep, True);
  FFs.WriteAllText(Deep + '/' + StringOfChar('n', 255), 'x');
  FFs.DeletePath(Deep + '/' + StringOfChar('n', 255));
  FFs.MakeDirectory(Deep + '/' + StringOfChar('n', 200));
  FFs.WriteAllText('/file.txt', 'x');
  FFs.MakeDirectory('/dir');
  FFs.WriteAllText('/dir/' + StringOfChar('f', 50), 'x');
  { shorter ways down before the longest and after it }
  FFs.MakeDirectory('/dir/a/b/c', True);
  FFs.MakeDirectory('/dir/g');
  Deep := Deep + '/' + StringOfChar('n', 200) + '/';
  Nodes := FFs.NodeCount;

  { 8,138 code units so far, the last separator included }
  Expect<string>(ProbeError(ProbeWriteAllBytes, Deep + StringOfChar('a', 55),
    '')).ToBe(TOO_LONG);
  Expect<string>(ProbeError(ProbeTouch, Deep + StringOfChar('a', 55),
    '')).ToBe(TOO_LONG);
  Expect<string>(ProbeError(ProbeMakeDirectory, Deep + StringOfChar('a', 55),
    '')).ToBe(TOO_LONG);
  Expect<string>(ProbeError(ProbeMakeDirectoryRecursive,
    Deep + 'a/' + StringOfChar('a', 53), '')).ToBe(TOO_LONG);
  Expect<string>(ProbeError(ProbeRename, '/file.txt',
    Deep + StringOfChar('a', 55))).ToBe(TOO_LONG);
  Expect<string>(ProbeError(ProbeCopy, '/file.txt',
    Deep + StringOfChar('a', 55))).ToBe(TOO_LONG);
  { A directory's longest path below it counts too. }
  Expect<string>(ProbeError(ProbeRename, '/dir', Deep + 'aaaa')).ToBe(TOO_LONG);
  Expect<Integer>(FFs.NodeCount).ToBe(Nodes);

  FFs.RenamePath('/dir', Deep + 'aaa');
  Expect<Boolean>(FFs.IsFile(Deep + 'aaa/' + StringOfChar('f', 50))).ToBe(
    True);
end;

{ AFirst and ASecond, two names in ADirectory, hold their own contents, list
  under their own names in code point order, and are removed one at a time. }
procedure TTestSandboxVirtualFileSystem.ExpectTwoEntries(const ADirectory,
  AFirst, ASecond: string);
var
  Listing: TSandboxFsStatArray;
  Lower, Upper: string;
begin
  FFs.MakeDirectory(ADirectory, True);
  FFs.WriteAllText(ADirectory + '/' + AFirst, 'first');
  FFs.WriteAllText(ADirectory + '/' + ASecond, 'second');
  Expect<string>(FFs.ReadAllText(ADirectory + '/' + AFirst)).ToBe('first');
  Expect<string>(FFs.ReadAllText(ADirectory + '/' + ASecond)).ToBe('second');
  if CompareSandboxNames(AFirst, ASecond) < 0 then
  begin
    Lower := AFirst;
    Upper := ASecond;
  end
  else
  begin
    Lower := ASecond;
    Upper := AFirst;
  end;
  Listing := FFs.List(ADirectory);
  Expect<Integer>(Length(Listing)).ToBe(2);
  Expect<string>(Listing[0].Name).ToBe(Lower);
  Expect<string>(Listing[0].Path).ToBe(ADirectory + '/' + Lower);
  Expect<string>(Listing[1].Name).ToBe(Upper);
  Expect<string>(Listing[1].Path).ToBe(ADirectory + '/' + Upper);

  FFs.DeletePath(ADirectory + '/' + AFirst);
  Expect<Boolean>(FFs.Exists(ADirectory + '/' + AFirst)).ToBe(False);
  Expect<string>(FFs.ReadAllText(ADirectory + '/' + ASecond)).ToBe('second');
  Expect<Integer>(Length(FFs.List(ADirectory))).ToBe(1);
  FFs.DeletePath(ADirectory + '/' + ASecond);
  Expect<Integer>(Length(FFs.List(ADirectory))).ToBe(0);
end;

procedure TTestSandboxVirtualFileSystem.TestNamesDifferingInNonASCIICharactersAreTwoEntries;
var
  Saved, CodePage: TSystemCodePage;
  Directory: string;
begin
  Saved := DefaultSystemCodePage;
  try
    for CodePage in PROCESS_CODE_PAGES do
    begin
      DefaultSystemCodePage := CodePage;
      Directory := '/cp' + IntToStr(CodePage);
      ExpectTwoEntries(Directory + '/latin', LATIN_SMALL_E_ACUTE + '.txt',
        LATIN_SMALL_U_DIAERESIS + '.txt');
      ExpectTwoEntries(Directory + '/outside-latin-1',
        EURO_SIGN + '.txt', LATIN_SMALL_L_STROKE + '.txt');
      ExpectTwoEntries(Directory + '/astral', GRINNING_FACE + '.txt',
        GRINNING_FACE_WITH_SMILING_EYES + '.txt');
      { a name the code page has, and one with '?' where it lacks one }
      ExpectTwoEntries(Directory + '/question-mark', EURO_SIGN + '.txt',
        '?.txt');
    end;
  finally
    DefaultSystemCodePage := Saved;
  end;
end;

procedure TTestSandboxVirtualFileSystem.TestNamesDifferingInUnpairedSurrogatesAreTwoEntries;
var
  Saved, CodePage: TSystemCodePage;
  Directory: string;
begin
  Saved := DefaultSystemCodePage;
  try
    for CodePage in PROCESS_CODE_PAGES do
    begin
      DefaultSystemCodePage := CodePage;
      Directory := '/cp' + IntToStr(CodePage);
      ExpectTwoEntries(Directory + '/high', HIGH_SURROGATE_FIRST + '.txt',
        HIGH_SURROGATE_SECOND + '.txt');
      ExpectTwoEntries(Directory + '/low', LOW_SURROGATE_FIRST + '.txt',
        LOW_SURROGATE_SECOND + '.txt');
      { converted, a lone surrogate would be U+FFFD in UTF-8 and `?` in an
        ASCII or Latin code page, or nothing where a conversion drops it }
      ExpectTwoEntries(Directory + '/replaced', HIGH_SURROGATE_FIRST + '.txt',
        REPLACEMENT_CHARACTER + '.txt');
      ExpectTwoEntries(Directory + '/question', HIGH_SURROGATE_FIRST + '.txt',
        '?.txt');
      ExpectTwoEntries(Directory + '/dropped', HIGH_SURROGATE_FIRST + '.txt',
        '.txt');
    end;
  finally
    DefaultSystemCodePage := Saved;
  end;
end;

procedure TTestSandboxVirtualFileSystem.TestNamesDifferingInCaseAreTwoEntries;
begin
  ExpectTwoEntries('/ascii', 'a.txt', 'A.txt');
  ExpectTwoEntries('/latin', LATIN_SMALL_E_ACUTE + '.txt', Char($00C9) +
    '.txt');
end;

procedure TTestSandboxVirtualFileSystem.TestListingIsInCodePointOrderInEveryCodePage;
const
  { in code point order, which UTF-8 bytes have too: U+E000 to U+FFFF before
    U+10000, where UTF-16 code units would put the pairs first }
  ORDERED: array[0..10] of string = ('B', 'a', 'b', 'z',
    LATIN_SMALL_E_ACUTE, CJK_MIDDLE, PRIVATE_USE_FIRST, REPLACEMENT_CHARACTER,
    LAST_BMP_NONCHARACTER, LINEAR_B_SYLLABLE_A, GRINNING_FACE);
  { written in another order than the one they list in }
  WRITE_ORDER: array[0..10] of Integer = (8, 3, 10, 0, 5, 9, 1, 7, 2, 6, 4);
var
  Saved, CodePage: TSystemCodePage;
  Directory: string;
  Listing: TSandboxFsStatArray;
  Index: Integer;
begin
  Saved := DefaultSystemCodePage;
  try
    for CodePage in PROCESS_CODE_PAGES do
    begin
      DefaultSystemCodePage := CodePage;
      Directory := '/cp' + IntToStr(CodePage);
      FFs.MakeDirectory(Directory);
      for Index in WRITE_ORDER do
        FFs.WriteAllText(Directory + '/' + ORDERED[Index], ORDERED[Index]);
      Listing := FFs.List(Directory);
      Expect<Integer>(Length(Listing)).ToBe(Length(ORDERED));
      for Index := 0 to High(ORDERED) do
      begin
        Expect<string>(Listing[Index].Name).ToBe(ORDERED[Index]);
        Expect<string>(FFs.ReadAllText(Listing[Index].Path)).ToBe(
          ORDERED[Index]);
      end;
    end;
  finally
    DefaultSystemCodePage := Saved;
  end;
end;

procedure TTestSandboxVirtualFileSystem.TestNormalizeKeepsNamesAsWritten;
var
  Saved, CodePage: TSystemCodePage;
begin
  Saved := DefaultSystemCodePage;
  try
    for CodePage in PROCESS_CODE_PAGES do
    begin
      DefaultSystemCodePage := CodePage;
      Expect<string>(NormalizeSandboxPathSeparators('\' +
        LATIN_SMALL_E_ACUTE + '\' + HIGH_SURROGATE_FIRST)).ToBe('/' +
        LATIN_SMALL_E_ACUTE + '/' + HIGH_SURROGATE_FIRST);
      Expect<string>(FFs.Normalize('\dir\' + LATIN_SMALL_E_ACUTE +
        '\..\' + EURO_SIGN + '\' + GRINNING_FACE + '\x' +
        HIGH_SURROGATE_FIRST)).ToBe('/dir/' + EURO_SIGN + '/' +
        GRINNING_FACE + '/x' + HIGH_SURROGATE_FIRST);
      Expect<string>(FFs.Normalize(LATIN_SMALL_L_STROKE, '/' + CJK_MIDDLE)).ToBe(
        '/' + CJK_MIDDLE + '/' + LATIN_SMALL_L_STROKE);
    end;
  finally
    DefaultSystemCodePage := Saved;
  end;
end;

procedure TTestSandboxVirtualFileSystem.TestCompareSandboxNamesOrdersByCodePoint;
begin
  Expect<Integer>(CompareSandboxNames('a', 'a')).ToBe(0);
  Expect<Boolean>(CompareSandboxNames('a', 'b') < 0).ToBe(True);
  Expect<Boolean>(CompareSandboxNames('ab', 'a') > 0).ToBe(True);
  Expect<Boolean>(CompareSandboxNames('B', 'a') < 0).ToBe(True);
  { below the surrogates, code units are code points }
  Expect<Boolean>(CompareSandboxNames(LATIN_SMALL_E_ACUTE, CJK_MIDDLE) <
    0).ToBe(True);
  { U+E000 to U+FFFF sort before every pair }
  Expect<Boolean>(CompareSandboxNames(PRIVATE_USE_FIRST, LINEAR_B_SYLLABLE_A) <
    0).ToBe(True);
  Expect<Boolean>(CompareSandboxNames(LAST_BMP_NONCHARACTER,
    LINEAR_B_SYLLABLE_A) < 0).ToBe(True);
  Expect<Boolean>(CompareSandboxNames(LINEAR_B_SYLLABLE_A, GRINNING_FACE) <
    0).ToBe(True);
  Expect<Boolean>(CompareSandboxNames(GRINNING_FACE,
    GRINNING_FACE_WITH_SMILING_EYES) < 0).ToBe(True);
  { an unpaired high surrogate sorts with the pairs it would start, before
    them when no low surrogate follows; an unpaired low one after every
    pair, U+10FFFF included }
  Expect<Boolean>(CompareSandboxNames(LAST_BMP_NONCHARACTER,
    HIGH_SURROGATE_FIRST) < 0).ToBe(True);
  Expect<Boolean>(CompareSandboxNames(HIGH_SURROGATE_OF_EMOJI + '.',
    GRINNING_FACE) < 0).ToBe(True);
  Expect<Boolean>(CompareSandboxNames(LINEAR_B_SYLLABLE_A,
    HIGH_SURROGATE_OF_EMOJI) < 0).ToBe(True);
  Expect<Boolean>(CompareSandboxNames(HIGH_SURROGATE_LAST + LOW_SURROGATE_LAST,
    LOW_SURROGATE_FIRST) < 0).ToBe(True);
  { folding: only A to Z }
  Expect<Boolean>(CompareSandboxNames('B', 'a', True) > 0).ToBe(True);
  Expect<Integer>(CompareSandboxNames('a.TXT', 'A.txt', True)).ToBe(0);
  Expect<Boolean>(CompareSandboxNames('_', 'a', True) < 0).ToBe(True);
  Expect<Boolean>(CompareSandboxNames(Char($00C9), LATIN_SMALL_E_ACUTE,
    True) < 0).ToBe(True);
end;

procedure TTestSandboxVirtualFileSystem.TestRenameAndCopyKeepADirectoryInOrder;
const
  { after a.txt is renamed to z.txt and z.txt is copied to b.txt }
  ORDERED: array[0..2] of string = ('b.txt', 'm.txt', 'z.txt');
var
  Listing: TSandboxFsStatArray;
  Index: Integer;
begin
  FFs.MakeDirectory('/d');
  FFs.WriteAllText('/d/a.txt', 'first');
  FFs.WriteAllText('/d/m.txt', 'middle');
  { A lookup is a binary search of the directory's names, so a name that
    moved to the other end of the list must leave every name findable. }
  FFs.RenamePath('/d/a.txt', '/d/z.txt');
  Expect<Boolean>(FFs.Exists('/d/a.txt')).ToBe(False);
  Expect<string>(FFs.ReadAllText('/d/m.txt')).ToBe('middle');
  Expect<string>(FFs.ReadAllText('/d/z.txt')).ToBe('first');
  FFs.CopyPath('/d/z.txt', '/d/b.txt');
  Expect<string>(FFs.ReadAllText('/d/b.txt')).ToBe('first');
  Expect<string>(FFs.ReadAllText('/d/m.txt')).ToBe('middle');
  Expect<string>(FFs.ReadAllText('/d/z.txt')).ToBe('first');
  Listing := FFs.List('/d');
  Expect<Integer>(Length(Listing)).ToBe(Length(ORDERED));
  for Index := 0 to High(ORDERED) do
    Expect<string>(Listing[Index].Name).ToBe(ORDERED[Index]);
end;

procedure TTestSandboxVirtualFileSystem.TestForkAndCopyKeepEveryEntryInItsPlace;
const
  { directories that end at different depths, and entries after them }
  FILES: array[0..5] of string = ('/t/a/1.txt', '/t/a/b/c/2.txt', '/t/a/b/d/3.txt',
    '/t/e.txt', '/t/f/g/4.txt', '/t/h.txt');
var
  Forked: TSandboxVirtualFileSystem;
  Paths, ForkedPaths: TStringArray;
  Before, After: TSandboxFsStat;
  Index: Integer;
begin
  for Index := 0 to High(FILES) do
  begin
    FClock.Value := TimeAt(10 * (Index + 1));
    FFs.StoreAllBytes(FILES[Index], BytesOf(AnsiString(IntToStr(Index))));
  end;
  FFs.MakeDirectory('/t/f/empty');
  Paths := FFs.SnapshotPaths(False);
  Expect<Integer>(Length(Paths)).ToBe(FFs.NodeCount + 1);
  Expect<Integer>(Length(FFs.SnapshotPaths(True))).ToBe(Length(FILES));
  FClock.Value := TimeAt(1000);
  Forked := FFs.Fork;
  try
    ForkedPaths := Forked.SnapshotPaths(False);
    Expect<Integer>(Length(ForkedPaths)).ToBe(Length(Paths));
    for Index := 0 to High(Paths) do
    begin
      Expect<string>(ForkedPaths[Index]).ToBe(Paths[Index]);
      Before := FFs.Stat(Paths[Index]);
      After := Forked.Stat(Paths[Index]);
      ExpectTime(After.AccessedAt, Before.AccessedAt);
      ExpectTime(After.ModifiedAt, Before.ModifiedAt);
      ExpectTime(After.ChangedAt, Before.ChangedAt);
      ExpectTime(After.BirthTime, Before.BirthTime);
    end;
  finally
    Forked.Free;
  end;
  FFs.CopyPath('/t', '/copy', True);
  Expect<Integer>(FFs.NodeCount).ToBe(2 * (Length(Paths) - 1));
  Expect<Int64>(FFs.UsedBytes).ToBe(2 * Length(FILES));
  for Index := 0 to High(FILES) do
    Expect<string>(FFs.ReadAllText('/copy' + Copy(FILES[Index], 3, MaxInt)))
      .ToBe(IntToStr(Index));
  ExpectTime(FFs.Stat('/copy/a/b').ModifiedAt, TimeAt(1000));
  { A copy reads every entry of its source. }
  ExpectTime(FFs.Stat('/t/a/b/c/2.txt').AccessedAt, TimeAt(1000));
  ExpectTime(FFs.Stat('/t/f/empty').AccessedAt, TimeAt(1000));
  FFs.DeletePath('/t', True);
  Expect<Integer>(FFs.NodeCount).ToBe(Length(Paths) - 1);
  Expect<Int64>(FFs.UsedBytes).ToBe(Length(FILES));
end;

procedure TDeepTreeThread.Check(const ACondition: Boolean;
  const AMessage: string);
begin
  if not ACondition and (FFailure = '') then
    FFailure := AMessage;
end;

procedure TDeepTreeThread.Execute;
const
  DEEP = 4000;
  NODES = 4 * DEEP;
var
  Fs, Forked: TSandboxVirtualFileSystem;
  Path: string;
  Index: Integer;
begin
  Path := '';
  for Index := 1 to DEEP do
    Path := Path + '/a';
  try
    Fs := TSandboxVirtualFileSystem.Create(0, NODES);
    try
      Fs.MakeDirectory(Path, True);
      Fs.WriteAllText(Path + '/f', 'x');
      Check(Fs.Stat(Path + '/f').Path = Path + '/f', 'the path of a file');
      Forked := Fs.Fork;
      Check(Length(Forked.SnapshotPaths(False)) = DEEP + 2, 'a fork');
      Forked.Free;
      Fs.CopyPath('/a', '/b', True);
      Check(Fs.NodeCount = 2 * (DEEP + 1), 'a copy');
      Fs.RenamePath('/b', '/c');
      Check(Fs.UsedBytes = 2, 'the size after a move');
      Fs.DeletePath('/a', True);
      Check(Fs.NodeCount = DEEP + 1, 'a deletion');
    finally
      Fs.Free;
    end;
  except
    on E: Exception do
      Check(False, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TTestSandboxVirtualFileSystem.TestADeepTreeNeedsNoMoreOfTheStack;
const
  { the smallest stack that the engine supports }
  SMALL_STACK = 128 * 1024;
var
  Thread: TDeepTreeThread;
begin
  Thread := TDeepTreeThread.Create(True, SMALL_STACK);
  try
    LaunchThread(Thread);
    JoinThread(Thread);
    Expect<string>(Thread.FFailure).ToBe('');
  finally
    Thread.Free;
  end;
end;

begin
  TestRunnerProgram.AddSuite(
    TTestSandboxVirtualFileSystem.Create('SandboxVirtualFileSystem'));
  RunGocciaTests;

  ExitCode := TestResultToExitCode;
end.
