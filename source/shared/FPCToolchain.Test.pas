program FPCToolchain.Test;

{$I Shared.inc}

uses
  Classes,
  SysUtils,

  FPCToolchain,
  TestingPascalLibrary;

type
  TFPCToolchainTests = class(TTestSuite)
  private
    FDirectory: string;
    function Lock(const AText: string): string;
    procedure TestReadsTheIdentityLine;
    procedure TestReadsAReleaseTagAsItsBuild;
    procedure TestNamesNoBuildWithoutAnIdentity;
    procedure TestFindsOnlyAnInstalledBuild;
  public
    procedure SetupTests; override;
    procedure AfterAll; override;
  end;

procedure TFPCToolchainTests.SetupTests;
begin
  FDirectory := IncludeTrailingPathDelimiter(GetTempDir(False)) + 'goccia-fpc-toolchain-' + IntToStr(GetProcessID);
  ForceDirectories(FDirectory);
  Test('Reads the identity line', TestReadsTheIdentityLine);
  Test('Reads a release tag as its build', TestReadsAReleaseTagAsItsBuild);
  Test('Names no build without an identity', TestNamesNoBuildWithoutAnIdentity);
  Test('Finds only an installed build', TestFindsOnlyAnInstalledBuild);
end;

procedure TFPCToolchainTests.AfterAll;
begin
  DeleteFile(FDirectory + PathDelim + 'toolchain.lock');
  DeleteFile(FDirectory + PathDelim + 'toolchains' + PathDelim + '3.3.1+11' + PathDelim + 'bin' + PathDelim + 'fpc');
  RemoveDir(FDirectory + PathDelim + 'toolchains' + PathDelim + '3.3.1+11' + PathDelim + 'bin');
  RemoveDir(FDirectory + PathDelim + 'toolchains' + PathDelim + '3.3.1+11');
  RemoveDir(FDirectory + PathDelim + 'toolchains');
  RemoveDir(FDirectory);
end;

function TFPCToolchainTests.Lock(const AText: string): string;
var
  Lines: TStringList;
begin
  Result := FDirectory + PathDelim + 'toolchain.lock';
  Lines := TStringList.Create;
  try
    Lines.Text := AText;
    Lines.SaveToFile(Result);
  finally
    Lines.Free;
  end;
end;

procedure TFPCToolchainTests.TestReadsTheIdentityLine;
begin
  Expect<string>(LockedIdentity(Lock('# identity = 1.0.0+1 in a comment is not the identity' + LineEnding +
    'repo = frostney/fpc-toolchain' + LineEnding + '  identity  =  3.3.1+11  ' + LineEnding +
    'identity = 3.3.1+12'))).ToBe('3.3.1+11');
  Expect<string>(LockedIdentity(Lock('identity = "3.2.4-rc2+1"'))).ToBe('3.2.4-rc2+1');
end;

procedure TFPCToolchainTests.TestReadsAReleaseTagAsItsBuild;
begin
  Expect<string>(LockedIdentity(Lock('identity = 3.3.1-b11'))).ToBe('3.3.1+11');
  Expect<string>(LockedIdentity(Lock('identity = 3.2.4-rc2-b1'))).ToBe('3.2.4-rc2+1');
  Expect<string>(LockedIdentity(Lock('identity = 3.2.4-rc2'))).ToBe('3.2.4-rc2');
end;

procedure TFPCToolchainTests.TestNamesNoBuildWithoutAnIdentity;
begin
  Expect<string>(LockedIdentity(Lock('repo = frostney/fpc-toolchain'))).ToBe('');
  Expect<string>(LockedIdentity(FDirectory + PathDelim + 'absent.lock')).ToBe('');
end;

procedure TFPCToolchainTests.TestFindsOnlyAnInstalledBuild;
var
  Bin: string;
begin
  Expect<string>(InstalledToolchain(FDirectory, '3.3.1+11')).ToBe('');
  Bin := FDirectory + PathDelim + 'toolchains' + PathDelim + '3.3.1+11' + PathDelim + 'bin';
  ForceDirectories(Bin);
  TFileStream.Create(Bin + PathDelim + 'fpc', fmCreate).Free;
  Expect<string>(InstalledToolchain(FDirectory, '3.3.1+11')).ToBe(
    FDirectory + PathDelim + 'toolchains' + PathDelim + '3.3.1+11');
  Expect<string>(InstalledToolchain(FDirectory, '3.3.1+10')).ToBe('');
  Expect<string>(InstalledToolchain('', '3.3.1+11')).ToBe('');
  Expect<string>(InstalledToolchain(FDirectory, '')).ToBe('');
end;

begin
  TestRunnerProgram.AddSuite(TFPCToolchainTests.Create('FPCToolchain'));
  TestRunnerProgram.Run;

  ExitCode := TestResultToExitCode;
end.
