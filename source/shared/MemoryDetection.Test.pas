program MemoryDetection.Test;

{$I Shared.inc}

uses
  SysUtils,

  MemoryDetection,
  TestingPascalLibrary;

type
  TMemoryDetectionTests = class(TTestSuite)
  private
    procedure TestGetAvailableMemoryBytesIsPositive;
    procedure TestGetAvailableMemoryBytesReasonableMinimum;
    procedure TestGetAvailableMemoryBytesReasonableMaximum;
    procedure TestCgroupV2PathIsTheUnifiedLine;
    procedure TestCgroupV2PathKeepsColonsAndSpaces;
    procedure TestCgroupV2PathMissingIsEmpty;
    procedure TestCgroupV1PathNamesTheMemoryController;
    procedure TestCgroupV1PathIgnoresOtherControllers;
    procedure TestCgroupPathToleratesCarriageReturnsAndJunk;
    procedure TestParentCgroupPathWalksToTheRoot;
  public
    procedure SetupTests; override;
  end;

const
  ONE_HUNDRED_MB = Int64(100) * 1024 * 1024;
  ONE_HUNDRED_TB = Int64(100) * 1024 * 1024 * 1024 * 1024;

procedure TMemoryDetectionTests.SetupTests;
begin
  Test('GetAvailableMemoryBytes returns positive value', TestGetAvailableMemoryBytesIsPositive);
  Test('GetAvailableMemoryBytes is at least 100 MB', TestGetAvailableMemoryBytesReasonableMinimum);
  Test('GetAvailableMemoryBytes is below 100 TB', TestGetAvailableMemoryBytesReasonableMaximum);
  Test('cgroup v2 path is the hierarchy 0 line', TestCgroupV2PathIsTheUnifiedLine);
  Test('cgroup path keeps colons and spaces', TestCgroupV2PathKeepsColonsAndSpaces);
  Test('cgroup v2 path is empty without a unified line', TestCgroupV2PathMissingIsEmpty);
  Test('cgroup v1 path names the memory controller', TestCgroupV1PathNamesTheMemoryController);
  Test('cgroup v1 path ignores other controllers', TestCgroupV1PathIgnoresOtherControllers);
  Test('cgroup path tolerates carriage returns and junk lines', TestCgroupPathToleratesCarriageReturnsAndJunk);
  Test('ParentCgroupPath walks to the root and ends there', TestParentCgroupPathWalksToTheRoot);
end;

procedure TMemoryDetectionTests.TestGetAvailableMemoryBytesIsPositive;
begin
  Expect<Boolean>(GetAvailableMemoryBytes > 0).ToBe(True);
end;

procedure TMemoryDetectionTests.TestGetAvailableMemoryBytesReasonableMinimum;
begin
  Expect<Boolean>(GetAvailableMemoryBytes >= ONE_HUNDRED_MB).ToBe(True);
end;

procedure TMemoryDetectionTests.TestGetAvailableMemoryBytesReasonableMaximum;
begin
  Expect<Boolean>(GetAvailableMemoryBytes < ONE_HUNDRED_TB).ToBe(True);
end;

const
  SCOPE_PATH = '/user.slice/user-1000.slice/user@1000.service/app.slice/run-u1.scope';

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

begin
  TestRunnerProgram.AddSuite(TMemoryDetectionTests.Create('MemoryDetection'));
  TestRunnerProgram.Run;
  ExitCode := TestResultToExitCode;
end.
