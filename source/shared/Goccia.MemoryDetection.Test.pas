program Goccia.MemoryDetection.Test;

{$I Goccia.inc}

uses
  SysUtils,

  TestingPascalLibrary,

  Goccia.MemoryDetection;

type
  TMemoryDetectionTests = class(TTestSuite)
  private
    procedure TestGetAvailableMemoryBytesIsPositive;
    procedure TestGetAvailableMemoryBytesReasonableMaximum;
    procedure TestCgroupV2PathIsTheUnifiedLine;
    procedure TestCgroupV2PathKeepsColonsAndSpaces;
    procedure TestCgroupV2PathMissingIsEmpty;
    procedure TestCgroupV1PathNamesTheMemoryController;
    procedure TestCgroupV1PathIgnoresOtherControllers;
    procedure TestCgroupPathToleratesCarriageReturnsAndJunk;
    procedure TestParentCgroupPathWalksToTheRoot;
    procedure TestFindCgroupMountReadsTheV2Mount;
    procedure TestFindCgroupMountReadsAV1ControllerMount;
    procedure TestFindCgroupMountWithoutAMatchFails;
    procedure TestCgroupDirectoryMapsPathsUnderTheMount;
    procedure TestCgroupDirectoryRejectsPathsOutsideTheMount;
    procedure TestSmallestLimitTakesTheOwnCgroupWhenTighter;
    procedure TestSmallestLimitTakesAnAncestorWhenTighter;
    procedure TestSmallestLimitIsZeroWhenNothingIsSet;
    procedure TestSmallestLimitReadsASubtreeMountAtItsOwnRoot;
    procedure TestSmallestLimitStopsAboveTheMountRoot;
    procedure TestFindCgroupMountSkipsMountsThatDoNotShowTheCgroup;
    procedure TestFindCgroupMountPrefersTheMountShowingMostAncestors;
    procedure TestFindCgroupMountDecodesOctalEscapes;
    procedure TestSmallestLimitSkipsAV1AncestorThatDoesNotChargeItsDescendants;
    procedure TestSmallestLimitCountsAV1AncestorThatChargesItsDescendants;
  public
    procedure SetupTests; override;
  end;

const
  ONE_HUNDRED_TB = Int64(100) * 1024 * 1024 * 1024 * 1024;

procedure TMemoryDetectionTests.SetupTests;
begin
  Test('GetAvailableMemoryBytes returns positive value', TestGetAvailableMemoryBytesIsPositive);
  Test('GetAvailableMemoryBytes is below 100 TB', TestGetAvailableMemoryBytesReasonableMaximum);
  Test('cgroup v2 path is the hierarchy 0 line', TestCgroupV2PathIsTheUnifiedLine);
  Test('cgroup path keeps colons and spaces', TestCgroupV2PathKeepsColonsAndSpaces);
  Test('cgroup v2 path is empty without a unified line', TestCgroupV2PathMissingIsEmpty);
  Test('cgroup v1 path names the memory controller', TestCgroupV1PathNamesTheMemoryController);
  Test('cgroup v1 path ignores other controllers', TestCgroupV1PathIgnoresOtherControllers);
  Test('cgroup path tolerates carriage returns and junk lines', TestCgroupPathToleratesCarriageReturnsAndJunk);
  Test('ParentCgroupPath walks to the root and ends there', TestParentCgroupPathWalksToTheRoot);
  Test('FindCgroupMount reads the v2 mount', TestFindCgroupMountReadsTheV2Mount);
  Test('FindCgroupMount reads a v1 controller mount', TestFindCgroupMountReadsAV1ControllerMount);
  Test('FindCgroupMount without a match fails', TestFindCgroupMountWithoutAMatchFails);
  Test('CgroupDirectory maps paths under the mount', TestCgroupDirectoryMapsPathsUnderTheMount);
  Test('CgroupDirectory rejects paths outside the mount', TestCgroupDirectoryRejectsPathsOutsideTheMount);
  Test('smallest limit takes the own cgroup when tighter', TestSmallestLimitTakesTheOwnCgroupWhenTighter);
  Test('smallest limit takes an ancestor when tighter', TestSmallestLimitTakesAnAncestorWhenTighter);
  Test('smallest limit is zero when nothing is set', TestSmallestLimitIsZeroWhenNothingIsSet);
  Test('smallest limit reads a subtree mount at its own root', TestSmallestLimitReadsASubtreeMountAtItsOwnRoot);
  Test('smallest limit stops above the mount root', TestSmallestLimitStopsAboveTheMountRoot);
  Test('FindCgroupMount skips mounts that do not show the cgroup', TestFindCgroupMountSkipsMountsThatDoNotShowTheCgroup);
  Test('FindCgroupMount prefers the mount showing most ancestors', TestFindCgroupMountPrefersTheMountShowingMostAncestors);
  Test('FindCgroupMount decodes octal escapes', TestFindCgroupMountDecodesOctalEscapes);
  Test('smallest limit skips a v1 ancestor that does not charge descendants', TestSmallestLimitSkipsAV1AncestorThatDoesNotChargeItsDescendants);
  Test('smallest limit counts a v1 ancestor that charges descendants', TestSmallestLimitCountsAV1AncestorThatChargesItsDescendants);
end;

procedure TMemoryDetectionTests.TestGetAvailableMemoryBytesIsPositive;
begin
  Expect<Boolean>(GetAvailableMemoryBytes > 0).ToBe(True);
end;

procedure TMemoryDetectionTests.TestGetAvailableMemoryBytesReasonableMaximum;
begin
  Expect<Boolean>(GetAvailableMemoryBytes < ONE_HUNDRED_TB).ToBe(True);
end;

const
  SCOPE_PATH = '/user.slice/user-1000.slice/user@1000.service/app.slice/run-u1.scope';
  GIB = Int64(1024) * 1024 * 1024;

type
  // stands in for reading the control files: only the files added exist
  TFixtureReader = class(TCgroupLimitReader)
  private
    FPaths: array of string;
    FLimits: array of Int64;
  public
    procedure AddFile(const AFilePath: string; const ALimit: Int64);
    function TryReadLimit(const AFilePath: string;
      out ALimit: Int64): Boolean; override;
  end;

procedure TFixtureReader.AddFile(const AFilePath: string; const ALimit: Int64);
begin
  SetLength(FPaths, Length(FPaths) + 1);
  SetLength(FLimits, Length(FLimits) + 1);
  FPaths[High(FPaths)] := AFilePath;
  FLimits[High(FLimits)] := ALimit;
end;

function TFixtureReader.TryReadLimit(const AFilePath: string;
  out ALimit: Int64): Boolean;
var
  I: Integer;
begin
  Result := False;
  ALimit := 0;
  for I := 0 to High(FPaths) do
    if FPaths[I] = AFilePath then
    begin
      ALimit := FLimits[I];
      Exit(True);
    end;
end;

procedure TMemoryDetectionTests.TestFindCgroupMountReadsTheV2Mount;
var
  MountRoot, MountPoint: string;
begin
  Expect<Boolean>(FindCgroupMount(
    '25 1 0:23 / /run rw - tmpfs tmpfs rw' + #10 +
    '35 25 0:30 / /sys/fs/cgroup rw,nosuid,nodev,noexec,relatime shared:9 - cgroup2 cgroup2 rw,nsdelegate' + #10,
    'cgroup2', '', '/own', MountRoot, MountPoint)).ToBe(True);
  Expect<string>(MountRoot).ToBe('/');
  Expect<string>(MountPoint).ToBe('/sys/fs/cgroup');
end;

procedure TMemoryDetectionTests.TestFindCgroupMountReadsAV1ControllerMount;
var
  MountRoot, MountPoint: string;
begin
  Expect<Boolean>(FindCgroupMount(
    '38 35 0:33 /docker/abc /sys/fs/cgroup/cpu ro,nosuid master:15 - cgroup cgroup rw,cpu,cpuacct' + #10 +
    '40 35 0:35 /docker/abc /sys/fs/cgroup/memory ro,nosuid,nodev,noexec,relatime master:17 - cgroup cgroup rw,memory' + #10,
    'cgroup', 'memory', '/docker/abc/x', MountRoot, MountPoint)).ToBe(True);
  Expect<string>(MountRoot).ToBe('/docker/abc');
  Expect<string>(MountPoint).ToBe('/sys/fs/cgroup/memory');
end;

procedure TMemoryDetectionTests.TestFindCgroupMountWithoutAMatchFails;
var
  MountRoot, MountPoint: string;
begin
  Expect<Boolean>(FindCgroupMount('', 'cgroup2', '', '/own', MountRoot, MountPoint)).ToBe(False);
  Expect<Boolean>(FindCgroupMount('25 1 0:23 / /run rw - tmpfs tmpfs rw' + #10,
    'cgroup2', '', '/own', MountRoot, MountPoint)).ToBe(False);
  // a v1 mount of another controller is not the memory hierarchy
  Expect<Boolean>(FindCgroupMount(
    '38 35 0:33 / /sys/fs/cgroup/cpu ro - cgroup cgroup rw,cpu,cpuacct' + #10,
    'cgroup', 'memory', '/own', MountRoot, MountPoint)).ToBe(False);
end;

procedure TMemoryDetectionTests.TestCgroupDirectoryMapsPathsUnderTheMount;
begin
  Expect<string>(CgroupDirectory('/', '/sys/fs/cgroup', '/a/b')).ToBe('/sys/fs/cgroup/a/b');
  Expect<string>(CgroupDirectory('/', '/sys/fs/cgroup', '/')).ToBe('/sys/fs/cgroup');
  Expect<string>(CgroupDirectory('/container', '/sys/fs/cgroup', '/container/child')).ToBe('/sys/fs/cgroup/child');
  Expect<string>(CgroupDirectory('/container', '/sys/fs/cgroup/', '/container')).ToBe('/sys/fs/cgroup');
end;

procedure TMemoryDetectionTests.TestCgroupDirectoryRejectsPathsOutsideTheMount;
begin
  Expect<string>(CgroupDirectory('/container', '/sys/fs/cgroup', '/other')).ToBe('');
  Expect<string>(CgroupDirectory('/container', '/sys/fs/cgroup', '/containers/x')).ToBe('');
  Expect<string>(CgroupDirectory('/container', '/sys/fs/cgroup', '/')).ToBe('');
end;

procedure TMemoryDetectionTests.TestSmallestLimitTakesTheOwnCgroupWhenTighter;
var
  Reader: TFixtureReader;
begin
  Reader := TFixtureReader.Create;
  try
    Reader.AddFile('/sys/fs/cgroup' + SCOPE_PATH + '/memory.max', 3 * GIB);
    Reader.AddFile('/sys/fs/cgroup/user.slice/memory.max', 40 * GIB);
    Expect<Int64>(SmallestCgroupLimit('/', '/sys/fs/cgroup', SCOPE_PATH, 'memory.max', '', Reader)).ToBe(3 * GIB);
  finally
    Reader.Free;
  end;
end;

procedure TMemoryDetectionTests.TestSmallestLimitTakesAnAncestorWhenTighter;
var
  Reader: TFixtureReader;
begin
  Reader := TFixtureReader.Create;
  try
    Reader.AddFile('/sys/fs/cgroup' + SCOPE_PATH + '/memory.max', 8 * GIB);
    Reader.AddFile('/sys/fs/cgroup/user.slice/user-1000.slice/memory.max', 2 * GIB);
    Reader.AddFile('/sys/fs/cgroup/memory.max', 100 * GIB);
    Expect<Int64>(SmallestCgroupLimit('/', '/sys/fs/cgroup', SCOPE_PATH, 'memory.max', '', Reader)).ToBe(2 * GIB);
  finally
    Reader.Free;
  end;
end;

procedure TMemoryDetectionTests.TestSmallestLimitIsZeroWhenNothingIsSet;
var
  Reader: TFixtureReader;
begin
  Reader := TFixtureReader.Create;
  try
    Expect<Int64>(SmallestCgroupLimit('/', '/sys/fs/cgroup', SCOPE_PATH, 'memory.max', '', Reader)).ToBe(0);
  finally
    Reader.Free;
  end;
end;

procedure TMemoryDetectionTests.TestSmallestLimitReadsASubtreeMountAtItsOwnRoot;
var
  Reader: TFixtureReader;
begin
  Reader := TFixtureReader.Create;
  try
    // /proc/self/cgroup says /container/child, but the mount shows /container as its top
    Reader.AddFile('/sys/fs/cgroup/child/memory.max', 3 * GIB);
    Reader.AddFile('/sys/fs/cgroup/memory.max', 6 * GIB);
    Expect<Int64>(SmallestCgroupLimit('/container', '/sys/fs/cgroup', '/container/child', 'memory.max', '', Reader)).ToBe(3 * GIB);
  finally
    Reader.Free;
  end;
end;

procedure TMemoryDetectionTests.TestSmallestLimitStopsAboveTheMountRoot;
var
  Reader: TFixtureReader;
begin
  Reader := TFixtureReader.Create;
  try
    Reader.AddFile('/sys/fs/cgroup/memory.max', 6 * GIB);
    // the host's own root file is not under the mount, and must not be read
    Reader.AddFile('/memory.max', GIB);
    Expect<Int64>(SmallestCgroupLimit('/container', '/sys/fs/cgroup', '/container', 'memory.max', '', Reader)).ToBe(6 * GIB);
    Expect<Int64>(SmallestCgroupLimit('/container', '/sys/fs/cgroup', '/other', 'memory.max', '', Reader)).ToBe(0);
  finally
    Reader.Free;
  end;
end;

procedure TMemoryDetectionTests.TestFindCgroupMountSkipsMountsThatDoNotShowTheCgroup;
var
  MountRoot, MountPoint: string;
begin
  Expect<Boolean>(FindCgroupMount(
    '50 25 0:40 /other /first rw - cgroup2 cgroup2 rw' + #10 +
    '51 25 0:41 / /sys/fs/cgroup rw - cgroup2 cgroup2 rw' + #10,
    'cgroup2', '', '/own', MountRoot, MountPoint)).ToBe(True);
  Expect<string>(MountRoot).ToBe('/');
  Expect<string>(MountPoint).ToBe('/sys/fs/cgroup');
end;

procedure TMemoryDetectionTests.TestFindCgroupMountPrefersTheMountShowingMostAncestors;
var
  MountRoot, MountPoint: string;
begin
  // the partial mount comes first, but the full one also shows /a above /a/b
  Expect<Boolean>(FindCgroupMount(
    '50 25 0:40 /a/b /partial rw - cgroup2 cgroup2 rw' + #10 +
    '51 25 0:41 / /sys/fs/cgroup rw - cgroup2 cgroup2 rw' + #10,
    'cgroup2', '', '/a/b/child', MountRoot, MountPoint)).ToBe(True);
  Expect<string>(MountRoot).ToBe('/');
  Expect<string>(MountPoint).ToBe('/sys/fs/cgroup');
  // only the partial mount shows this cgroup when the full one is gone
  Expect<Boolean>(FindCgroupMount(
    '50 25 0:40 /a/b /partial rw - cgroup2 cgroup2 rw' + #10,
    'cgroup2', '', '/a/b/child', MountRoot, MountPoint)).ToBe(True);
  Expect<string>(MountPoint).ToBe('/partial');
end;

procedure TMemoryDetectionTests.TestFindCgroupMountDecodesOctalEscapes;
var
  MountRoot, MountPoint: string;
begin
  Expect<Boolean>(FindCgroupMount(
    '50 25 0:40 /container\040name /cgroup\040mount rw - cgroup2 cgroup2 rw' + #10,
    'cgroup2', '', '/container name/child', MountRoot, MountPoint)).ToBe(True);
  Expect<string>(MountRoot).ToBe('/container name');
  Expect<string>(MountPoint).ToBe('/cgroup mount');
  Expect<string>(CgroupDirectory(MountRoot, MountPoint, '/container name/child')).ToBe('/cgroup mount/child');
end;

procedure TMemoryDetectionTests.TestCgroupV2PathIsTheUnifiedLine;
begin
  Expect<string>(CgroupPathFromProcContent('0::' + SCOPE_PATH + #10, '')).ToBe(SCOPE_PATH);
  Expect<string>(CgroupPathFromProcContent('0::/' + #10, '')).ToBe('/');
  // a hybrid host lists v1 hierarchies first and the unified one last
  Expect<string>(CgroupPathFromProcContent('4:memory:/legacy' + #10 + '0::/unified' + #10, '')).ToBe('/unified');
end;

procedure TMemoryDetectionTests.TestCgroupV2PathKeepsColonsAndSpaces;
begin
  Expect<string>(CgroupPathFromProcContent('0::/a:b/c d.scope' + #10, '')).ToBe('/a:b/c d.scope');
end;

procedure TMemoryDetectionTests.TestCgroupV2PathMissingIsEmpty;
begin
  Expect<string>(CgroupPathFromProcContent('', '')).ToBe('');
  Expect<string>(CgroupPathFromProcContent('4:memory:/legacy' + #10, '')).ToBe('');
end;

procedure TMemoryDetectionTests.TestCgroupV1PathNamesTheMemoryController;
begin
  Expect<string>(CgroupPathFromProcContent('12:cpu,cpuacct:/x' + #10 + '4:memory:/docker/abc' + #10, 'memory')).ToBe('/docker/abc');
  Expect<string>(CgroupPathFromProcContent('4:blkio,memory,pids:/shared' + #10, 'memory')).ToBe('/shared');
end;

procedure TMemoryDetectionTests.TestCgroupV1PathIgnoresOtherControllers;
begin
  Expect<string>(CgroupPathFromProcContent('4:memory2:/x' + #10 + '5:xmemory:/y' + #10 + '0::/z' + #10, 'memory')).ToBe('');
end;

procedure TMemoryDetectionTests.TestCgroupPathToleratesCarriageReturnsAndJunk;
begin
  Expect<string>(CgroupPathFromProcContent('junk' + #10 + 'a:b' + #10 + '0::/p' + #13 + #10, '')).ToBe('/p');
end;

procedure TMemoryDetectionTests.TestParentCgroupPathWalksToTheRoot;
begin
  Expect<string>(ParentCgroupPath('/a/b/c.scope')).ToBe('/a/b');
  Expect<string>(ParentCgroupPath('/a/b/')).ToBe('/a');
  Expect<string>(ParentCgroupPath('/a')).ToBe('/');
  Expect<string>(ParentCgroupPath('/')).ToBe('');
  Expect<string>(ParentCgroupPath('')).ToBe('');
end;

procedure TMemoryDetectionTests.TestSmallestLimitSkipsAV1AncestorThatDoesNotChargeItsDescendants;
var
  Reader: TFixtureReader;
begin
  Reader := TFixtureReader.Create;
  try
    // a 64 MiB parent with memory.use_hierarchy 0 (no file entry: not 1) above an 8 GiB child
    Reader.AddFile('/sys/fs/cgroup/memory/p/c/memory.limit_in_bytes', 8 * GIB);
    Reader.AddFile('/sys/fs/cgroup/memory/p/memory.limit_in_bytes', 64 * Int64(1024) * 1024);
    Expect<Int64>(SmallestCgroupLimit('/', '/sys/fs/cgroup/memory', '/p/c', 'memory.limit_in_bytes', 'memory.use_hierarchy', Reader)).ToBe(8 * GIB);
  finally
    Reader.Free;
  end;
end;

procedure TMemoryDetectionTests.TestSmallestLimitCountsAV1AncestorThatChargesItsDescendants;
var
  Reader: TFixtureReader;
begin
  Reader := TFixtureReader.Create;
  try
    Reader.AddFile('/sys/fs/cgroup/memory/p/c/memory.limit_in_bytes', 8 * GIB);
    Reader.AddFile('/sys/fs/cgroup/memory/p/memory.limit_in_bytes', 2 * GIB);
    Reader.AddFile('/sys/fs/cgroup/memory/p/memory.use_hierarchy', 1);
    Expect<Int64>(SmallestCgroupLimit('/', '/sys/fs/cgroup/memory', '/p/c', 'memory.limit_in_bytes', 'memory.use_hierarchy', Reader)).ToBe(2 * GIB);
  finally
    Reader.Free;
  end;
end;

begin
  TestRunnerProgram.AddSuite(TMemoryDetectionTests.Create('MemoryDetection'));
  TestRunnerProgram.Run;
  ExitCode := TestResultToExitCode;
end.
