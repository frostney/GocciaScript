program Goccia.HostOutputFiles.Test;

{$I Goccia.inc}

uses
  {$IFDEF UNIX}BaseUnix,{$ENDIF}
  Classes,
  SysUtils,

  Goccia.FileUtils,
  Goccia.HostOutputFiles,
  TestingPascalLibrary,
  TestingPascalLibrary.FileSystem;

type
  THostOutputFilesTests = class(TTestSuite)
  private
    FTempDir: string;
    FProject: string;
    FOutside: string;
    function Canonical(const APath: string): string;
    procedure Register(const APath: string);
    procedure WriteText(const APath, AText: string);
    function ReadText(const APath: string): string;
    function Refused(const APath: string): Boolean;

    procedure TestUnregisteredPathWritesAsBefore;
    procedure TestConfinedPathWrites;
    procedure TestConfinedPathReplacesContent;
    procedure TestFileInsideConfinedDirectory;
    procedure TestNestedParentsRequireOptIn;
    procedure TestNestedSwappedDirectoryIsRefused;
    procedure TestNestedParentCreationRefusesLinks;
    procedure TestMissingDirectoryIsNamed;
    procedure TestSwappedDirectoryIsRefused;
    procedure TestSymlinkLeafIsRefused;
    procedure TestReplacedRootIsRefused;
    procedure TestHardLinkedLeafIsRefused;
    procedure TestEmbeddedNulOutputIsRefused;
    procedure TestMalformedPathRegistrationIsRefused;
  public
    procedure SetupTests; override;
    procedure BeforeEach; override;
    procedure AfterEach; override;
  end;

procedure THostOutputFilesTests.SetupTests;
begin
  Test('A path nobody registered is written as before',
    TestUnregisteredPathWritesAsBefore);
  Test('A confined output is written inside its directory',
    TestConfinedPathWrites);
  Test('A confined output replaces what the file held',
    TestConfinedPathReplacesContent);
  Test('A file directly inside a confined directory output is written',
    TestFileInsideConfinedDirectory);
  Test('Nested output parents are created only when requested',
    TestNestedParentsRequireOptIn);
  Test('An output under a missing directory says the directory is missing',
    TestMissingDirectoryIsNamed);
  Test('An output path with an embedded NUL is refused without creating the prefix',
    TestEmbeddedNulOutputIsRefused);
  Test('Registering a confined path with a lone surrogate is refused',
    TestMalformedPathRegistrationIsRefused);
  { Symbolic and hard links need an API this build only has on UNIX. }
  {$IFDEF UNIX}
  Test('A nested directory swapped for a link is refused',
    TestNestedSwappedDirectoryIsRefused);
  Test('Creating nested parents never follows a swapped directory link',
    TestNestedParentCreationRefusesLinks);
  Test('A directory swapped for a link after the check is refused',
    TestSwappedDirectoryIsRefused);
  Test('A link at the output''s own name is refused',
    TestSymlinkLeafIsRefused);
  Test('A config directory replaced after the check is refused',
    TestReplacedRootIsRefused);
  Test('A hard-linked output is refused before it is truncated',
    TestHardLinkedLeafIsRefused);
  {$ELSE}
  Skip('A nested directory swapped for a link is refused',
    TestNestedSwappedDirectoryIsRefused, 'links are not available on this platform');
  Skip('Creating nested parents never follows a swapped directory link',
    TestNestedParentCreationRefusesLinks, 'links are not available on this platform');
  Skip('A directory swapped for a link after the check is refused',
    TestSwappedDirectoryIsRefused, 'links are not available on this platform');
  Skip('A link at the output''s own name is refused',
    TestSymlinkLeafIsRefused, 'links are not available on this platform');
  Skip('A config directory replaced after the check is refused',
    TestReplacedRootIsRefused, 'links are not available on this platform');
  Skip('A hard-linked output is refused before it is truncated',
    TestHardLinkedLeafIsRefused, 'links are not available on this platform');
  {$ENDIF}
end;

procedure THostOutputFilesTests.BeforeEach;
begin
  ClearConfinedHostOutputs;
  FTempDir := CreateUniqueTempDir('goccia_host_output_');
  FProject := FTempDir + PathDelim + 'project';
  FOutside := FTempDir + PathDelim + 'outside';
  ForceDirectories(FProject + PathDelim + 'out');
  ForceDirectories(FOutside);
end;

procedure THostOutputFilesTests.AfterEach;
begin
  ClearConfinedHostOutputs;
  RemoveTempTree(FTempDir);
end;

function THostOutputFilesTests.Canonical(const APath: string): string;
var
  Directory: string;
begin
  { The leaf need not exist; its directory does. }
  Directory := CanonicalHostPath(ExtractFileDir(APath));
  Result := IncludeTrailingPathDelimiter(Directory) + ExtractFileName(APath);
end;

procedure THostOutputFilesTests.Register(const APath: string);
begin
  RegisterConfinedHostOutput(APath, Canonical(APath),
    CanonicalHostPath(FProject));
end;

procedure THostOutputFilesTests.WriteText(const APath, AText: string);
begin
  WriteHostOutputText(APath, AText);
end;

function THostOutputFilesTests.ReadText(const APath: string): string;
begin
  Result := ReadUTF8FileText(APath);
end;

function THostOutputFilesTests.Refused(const APath: string): Boolean;
begin
  Result := False;
  try
    WriteText(APath, 'WRITTEN');
  except
    on E: EHostOutputRefused do
      Result := True;
  end;
end;

procedure THostOutputFilesTests.TestUnregisteredPathWritesAsBefore;
var
  Path: string;
begin
  Path := FOutside + PathDelim + 'free.txt';
  WriteText(Path, 'free');
  Expect<Boolean>(IsConfinedHostOutput(Path)).ToBe(False);
  Expect<string>(ReadText(Path)).ToBe('free');
end;

procedure THostOutputFilesTests.TestConfinedPathWrites;
var
  Path: string;
begin
  Path := FProject + PathDelim + 'out' + PathDelim + 'report.json';
  Register(Path);
  Expect<Boolean>(IsConfinedHostOutput(Path)).ToBe(True);
  WriteText(Path, '{"ok":true}');
  Expect<string>(ReadText(Path)).ToBe('{"ok":true}');
end;

procedure THostOutputFilesTests.TestConfinedPathReplacesContent;
var
  Path: string;
begin
  Path := FProject + PathDelim + 'out' + PathDelim + 'report.json';
  WriteUTF8FileText(Path, 'a much longer previous content');
  Register(Path);
  WriteText(Path, 'short');
  Expect<string>(ReadText(Path)).ToBe('short');
end;

procedure THostOutputFilesTests.TestFileInsideConfinedDirectory;
var
  Directory: string;
begin
  Directory := FProject + PathDelim + 'out';
  RegisterConfinedHostOutput(Directory, CanonicalHostPath(Directory),
    CanonicalHostPath(FProject));
  WriteText(IncludeTrailingPathDelimiter(Directory) + 'main.gbc', 'bytes');
  Expect<string>(ReadText(Directory + PathDelim + 'main.gbc')).ToBe('bytes');
end;

procedure THostOutputFilesTests.TestNestedParentsRequireOptIn;
var
  Directory, Path, Other: string;
begin
  Directory := FProject + PathDelim + 'out';
  RegisterConfinedHostOutput(Directory, CanonicalHostPath(Directory),
    CanonicalHostPath(FProject));
  Path := Directory + PathDelim + 'nested' + PathDelim + 'deep' +
    PathDelim + 'main.gbc';
  Expect<Boolean>(IsConfinedHostOutput(Path)).ToBe(True);
  Expect<Boolean>(Refused(Path)).ToBe(True);
  Expect<Boolean>(DirectoryExists(ExtractFileDir(Path))).ToBe(False);
  EnsureHostOutputParent(Path);
  Expect<Boolean>(FileExists(Path)).ToBe(False);
  WriteText(Path, 'bytes');
  Expect<string>(ReadText(Path)).ToBe('bytes');
  { Opt-in is per operation; creating one tree never changes other writers. }
  Other := Directory + PathDelim + 'other' + PathDelim + 'report.json';
  Expect<Boolean>(Refused(Other)).ToBe(True);
  Expect<Boolean>(DirectoryExists(ExtractFileDir(Other))).ToBe(False);
  { A sibling sharing the prefix is not below the registered output. }
  Expect<Boolean>(IsConfinedHostOutput(Directory + '-other' + PathDelim +
    'main.gbc')).ToBe(False);
end;

procedure THostOutputFilesTests.TestNestedSwappedDirectoryIsRefused;
{$IFDEF UNIX}
var
  Directory, Nested, Path: string;
begin
  Directory := FProject + PathDelim + 'out';
  Nested := Directory + PathDelim + 'nested';
  ForceDirectories(Nested);
  RegisterConfinedHostOutput(Directory, CanonicalHostPath(Directory),
    CanonicalHostPath(FProject));
  Path := Nested + PathDelim + 'main.gbc';
  Expect<Boolean>(RenameFile(Nested, Nested + '.moved')).ToBe(True);
  Expect<Integer>(fpSymlink(PAnsiChar(AnsiString(FOutside)),
    PAnsiChar(AnsiString(Nested)))).ToBe(0);
  Expect<Boolean>(Refused(Path)).ToBe(True);
  Expect<Boolean>(FileExists(FOutside + PathDelim + 'main.gbc')).ToBe(False);
end;
{$ELSE}
begin
end;
{$ENDIF}

procedure THostOutputFilesTests.TestNestedParentCreationRefusesLinks;
{$IFDEF UNIX}
var
  Directory, Nested, Path: string;
  WasRefused: Boolean;
begin
  Directory := FProject + PathDelim + 'out';
  Nested := Directory + PathDelim + 'nested';
  ForceDirectories(Nested);
  RegisterConfinedHostOutput(Directory, CanonicalHostPath(Directory),
    CanonicalHostPath(FProject));
  Expect<Boolean>(RenameFile(Nested, Nested + '.moved')).ToBe(True);
  Expect<Integer>(fpSymlink(PAnsiChar(AnsiString(FOutside)),
    PAnsiChar(AnsiString(Nested)))).ToBe(0);
  Path := Nested + PathDelim + 'deep' + PathDelim + 'main.gbc';
  WasRefused := False;
  try
    EnsureHostOutputParent(Path);
  except
    on E: EHostOutputRefused do
      WasRefused := True;
  end;
  Expect<Boolean>(WasRefused).ToBe(True);
  Expect<Boolean>(DirectoryExists(FOutside + PathDelim + 'deep')).ToBe(False);
end;
{$ELSE}
begin
end;
{$ENDIF}

procedure THostOutputFilesTests.TestMissingDirectoryIsNamed;
var
  Path, Message: string;
begin
  Path := FProject + PathDelim + 'missing' + PathDelim + 'report.json';
  { The containment check canonicalizes the deepest existing ancestor. }
  RegisterConfinedHostOutput(Path, CanonicalHostPath(FProject) + PathDelim +
    'missing' + PathDelim + 'report.json', CanonicalHostPath(FProject));
  Message := '';
  try
    WriteText(Path, 'x');
  except
    on E: EHostOutputRefused do
      Message := E.Message;
  end;
  Expect<Boolean>(Pos('missing" does not exist', Message) > 0).ToBe(True);
  Expect<Boolean>(Pos('symbolic link', Message) > 0).ToBe(False);
end;

procedure THostOutputFilesTests.TestSwappedDirectoryIsRefused;
{$IFDEF UNIX}
var
  Path, Directory: string;
begin
  Directory := FProject + PathDelim + 'out';
  Path := Directory + PathDelim + 'report.json';
  Register(Path);
  { After the check, out/ becomes a link to a directory elsewhere. }
  Expect<Boolean>(RenameFile(Directory, Directory + '.moved')).ToBe(True);
  Expect<Integer>(fpSymlink(PAnsiChar(AnsiString(FOutside)),
    PAnsiChar(AnsiString(Directory)))).ToBe(0);
  Expect<Boolean>(Refused(Path)).ToBe(True);
  Expect<Boolean>(FileExists(FOutside + PathDelim + 'report.json'))
    .ToBe(False);
end;
{$ELSE}
begin
end;
{$ENDIF}

procedure THostOutputFilesTests.TestSymlinkLeafIsRefused;
{$IFDEF UNIX}
var
  Path, Victim: string;
begin
  Path := FProject + PathDelim + 'out' + PathDelim + 'report.json';
  Victim := FOutside + PathDelim + 'victim.txt';
  WriteUTF8FileText(Victim, 'VICTIM');
  Register(Path);
  Expect<Integer>(fpSymlink(PAnsiChar(AnsiString(Victim)),
    PAnsiChar(AnsiString(Path)))).ToBe(0);
  Expect<Boolean>(Refused(Path)).ToBe(True);
  Expect<string>(ReadText(Victim)).ToBe('VICTIM');
end;
{$ELSE}
begin
end;
{$ENDIF}

procedure THostOutputFilesTests.TestReplacedRootIsRefused;
{$IFDEF UNIX}
var
  Path: string;
begin
  Path := FProject + PathDelim + 'out' + PathDelim + 'report.json';
  Register(Path);
  { The whole project directory is moved aside and its name pointed at a
    directory with the same shape elsewhere. }
  ForceDirectories(FOutside + PathDelim + 'out');
  Expect<Boolean>(RenameFile(FProject, FProject + '.moved')).ToBe(True);
  Expect<Integer>(fpSymlink(PAnsiChar(AnsiString(FOutside)),
    PAnsiChar(AnsiString(FProject)))).ToBe(0);
  Expect<Boolean>(Refused(Path)).ToBe(True);
  Expect<Boolean>(FileExists(FOutside + PathDelim + 'out' + PathDelim +
    'report.json')).ToBe(False);
end;
{$ELSE}
begin
end;
{$ENDIF}

procedure THostOutputFilesTests.TestHardLinkedLeafIsRefused;
{$IFDEF UNIX}
var
  Path, Victim: string;
begin
  Path := FProject + PathDelim + 'out' + PathDelim + 'report.json';
  Victim := FOutside + PathDelim + 'victim.txt';
  WriteUTF8FileText(Victim, 'VICTIM');
  Register(Path);
  Expect<Integer>(fpLink(PAnsiChar(AnsiString(Victim)),
    PAnsiChar(AnsiString(Path)))).ToBe(0);
  Expect<Boolean>(Refused(Path)).ToBe(True);
  Expect<string>(ReadText(Victim)).ToBe('VICTIM');
end;
{$ELSE}
begin
end;
{$ENDIF}

procedure THostOutputFilesTests.TestEmbeddedNulOutputIsRefused;
var
  Directory, ConfinedPath, UnconfinedPath: string;
  Raised: Boolean;
begin
  { A file named beneath a confined directory output is refused, not opened
    under the name before the NUL. }
  Directory := FProject + PathDelim + 'out';
  RegisterConfinedHostOutput(Directory, CanonicalHostPath(Directory),
    CanonicalHostPath(FProject));
  ConfinedPath := Directory + PathDelim + 'report.json';
  Raised := False;
  try
    WriteText(ConfinedPath + #0 + 'zzz', 'WRITTEN');
  except
    on E: EHostOutputRefused do
    begin
      Raised := True;
      Expect<string>(E.Message).ToBe('Refusing to write "' + ConfinedPath +
        #0 + 'zzz": ' + HOST_PATH_MALFORMED_REASON + '; a config may only ' +
        'write inside its own directory');
    end;
  end;
  Expect<Boolean>(Raised).ToBe(True);
  Expect<Boolean>(HostFileExists(ConfinedPath)).ToBe(False);

  { An output nobody registered is refused before the file is created. }
  UnconfinedPath := FTempDir + PathDelim + 'unconfined.log';
  Raised := False;
  try
    WriteText(UnconfinedPath + #0 + 'zzz', 'ignored');
  except
    on E: EFCreateError do
    begin
      Raised := True;
      Expect<string>(E.Message).ToBe('Unable to create file "' +
        UnconfinedPath + #0 + 'zzz": ' + HOST_PATH_MALFORMED_REASON);
    end;
  end;
  Expect<Boolean>(Raised).ToBe(True);
  Expect<Boolean>(HostFileExists(UnconfinedPath)).ToBe(False);
end;

procedure THostOutputFilesTests.TestMalformedPathRegistrationIsRefused;
const
  HIGH_SURROGATE = Char($D800);
var
  Path, Message: string;
begin
  Path := FProject + PathDelim + 'pwn-' + HIGH_SURROGATE + '.log';
  Message := '';
  try
    RegisterConfinedHostOutput(Path, CanonicalHostPath(FProject) + PathDelim +
      'pwn-' + HIGH_SURROGATE + '.log', CanonicalHostPath(FProject));
  except
    on E: EHostOutputRefused do
      Message := E.Message;
  end;
  Expect<Boolean>(Pos('embedded NUL or an unpaired surrogate', Message) > 0)
    .ToBe(True);
  Expect<Boolean>(IsConfinedHostOutput(Path)).ToBe(False);
end;

begin
  TestRunnerProgram.AddSuite(THostOutputFilesTests.Create('HostOutputFiles'));
  TestRunnerProgram.Run;
  ExitCode := TestResultToExitCode;
end.
