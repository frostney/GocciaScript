program Goccia.CLI.SandboxMode.Test;

{$I Goccia.inc}

uses
  Classes,
  SysUtils,

  CLI.Options,
  TestingPascalLibrary,
  TestingPascalLibrary.FileSystem,

  Goccia.CLI.Application,
  Goccia.CLI.Arguments,
  Goccia.CLI.ConfigFile,
  Goccia.CLI.Options,
  Goccia.CLI.Permissions,
  Goccia.CLI.SandboxMode,
  Goccia.FileUtils,
  Goccia.ProcessEncoding,
  Goccia.Sandbox.Context;

type
  TSandboxModeTests = class(TTestSuite)
  private
    FRoot: string;
    FPaths: TStringList;
    function WriteFile(const ARelativePath, AText: string): string;
    function ParseSandboxOptions(
      const AArgs: array of string): TGocciaSandboxOptions;
    function CommandLine: TGocciaSandboxCommandLine;
    function ConfigSection(const ARelativePath,
      AText: string): TGocciaSandboxRequest;
    function ResolveError(const AArgs: array of string;
      const AConfig: TGocciaSandboxRequest;
      const ACommandLine: TGocciaSandboxCommandLine): string;
    procedure TestCopySpecDefaultTargets;
    procedure TestCopySpecExplicitTargets;
    procedure TestCopySpecRootStaysARoot;
    procedure TestCopySpecWithoutName;
    procedure TestCopySpecTargetsMustBeAbsolute;
    procedure TestDuplicateCommandLineTargetsRejected;
    procedure TestConfigEntryYieldsToPositional;
    procedure TestDuplicateConfigTargetsRejected;
    procedure TestConfigOutputsArePinnedCommandLineOnesAreNot;
    procedure TestDiffFormatInference;
    procedure TestDiffFormatValues;
    procedure TestMergeReplacesSameTarget;
    procedure TestMergeKeepsATargetWithAnUnpairedSurrogate;
    procedure TestHostModeByDefault;
    procedure TestSandboxOnlyOptionsNeedSandboxMode;
    procedure TestActivationReasons;
    procedure TestEntryRules;
    procedure TestHostCapabilitiesAndOptionsRejected;
    procedure TestConfigSectionNeedsAcceptance;
    procedure TestConfigInANonASCIIDirectoryNamesUTF8Paths;
    procedure TestConfigInputsMergeWithCommandLine;
    procedure TestConfigOutputPathsConfined;
    procedure TestDiffResolution;
    procedure TestLimits;
  protected
    procedure BeforeAll; override;
    procedure AfterAll; override;
  public
    procedure SetupTests; override;
  end;

procedure TSandboxModeTests.SetupTests;
begin
  Test('--copy lands at /<basename> by default', TestCopySpecDefaultTargets);
  Test('--copy host=sandbox names the target', TestCopySpecExplicitTargets);
  Test('--copy keeps a filesystem root a root', TestCopySpecRootStaysARoot);
  Test('A host path with no name needs an explicit target',
    TestCopySpecWithoutName);
  Test('Copy targets are absolute, non-empty, and stay in the sandbox',
    TestCopySpecTargetsMustBeAbsolute);
  Test('Two command-line inputs with one target are refused',
    TestDuplicateCommandLineTargetsRejected);
  Test('A positional entry beats the config''s entry, with a note',
    TestConfigEntryYieldsToPositional);
  Test('Two config inputs with one target are refused',
    TestDuplicateConfigTargetsRejected);
  Test('Config-named outputs are pinned; command-line ones are not',
    TestConfigOutputsArePinnedCommandLineOnesAreNot);
  Test('--diff-file infers only .json and .diff', TestDiffFormatInference);
  Test('--diff accepts json and unified', TestDiffFormatValues);
  Test('A command-line input replaces the config input with its target',
    TestMergeReplacesSameTarget);
  Test('A target with an unpaired surrogate is not the target with U+FFFD ' +
    'in its place', TestMergeKeepsATargetWithAnUnpairedSurrogate);
  Test('No sandbox option and no section is host mode',
    TestHostModeByDefault);
  Test('Sandbox-only options need sandbox mode',
    TestSandboxOnlyOptionsNeedSandboxMode);
  Test('The reason names what switched sandbox mode on',
    TestActivationReasons);
  Test('Entry: one host file or --entry, never stdin or a directory',
    TestEntryRules);
  Test('Host capabilities and host-mode options are rejected',
    TestHostCapabilitiesAndOptionsRejected);
  Test('A config section counts only once accepted',
    TestConfigSectionNeedsAcceptance);
  Test('A config in a directory with a non-ASCII name gives its sandbox ' +
    'paths under that name in every locale',
    TestConfigInANonASCIIDirectoryNamesUTF8Paths);
  Test('Config inputs resolve against the config and merge with the CLI',
    TestConfigInputsMergeWithCommandLine);
  Test('Config copy-rw and diff-file stay inside the config directory',
    TestConfigOutputPathsConfined);
  Test('Diff: explicit format beats the file extension',
    TestDiffResolution);
  Test('Filesystem limits have defaults and reject zero', TestLimits);
end;

procedure TSandboxModeTests.BeforeAll;
begin
  inherited BeforeAll;
  FRoot := ExcludeTrailingPathDelimiter(ExpandFileName(
    CreateUniqueTempDir('goccia-sandbox-mode-')));
  { Canonical, because a confinement error names the config directory with
    its links resolved: the temporary directory is a link on macOS
    (/var -> /private/var), and on Windows it can be an 8.3 short name. }
  if CanonicalHostPath(FRoot) <> '' then
    FRoot := CanonicalHostPath(FRoot);
  EnsureConfigParsersRegistered;
  FPaths := TStringList.Create;
  WriteFile('project/main.js', 'console.log(1);');
  WriteFile('project/src/lib.js', 'export const x = 1;');
  WriteFile('project/program.gbc', '');
end;

procedure TSandboxModeTests.AfterAll;
begin
  FPaths.Free;
  RemoveTempTree(FRoot);
  inherited AfterAll;
end;

function TSandboxModeTests.WriteFile(const ARelativePath,
  AText: string): string;
begin
  Result := FRoot + PathDelim + ARelativePath;
  ForceDirectories(ExtractFileDir(Result));
  WriteUTF8FileText(Result, AText);
end;

function TSandboxModeTests.ParseSandboxOptions(
  const AArgs: array of string): TGocciaSandboxOptions;
var
  Positionals: TStringList;
  Options: TOptionArray;
  I: Integer;
begin
  Result := TGocciaSandboxOptions.Create;
  Options := Result.Options;
  try
    Positionals := ParseArguments(AArgs, Options);
  except
    Result.Free;
    raise;
  end;
  try
    FPaths.Assign(Positionals);
  finally
    Positionals.Free;
  end;
  for I := 0 to High(Options) do
    if Options[I].Present then
      Options[I].MarkFromCommandLine;
end;

function TSandboxModeTests.CommandLine: TGocciaSandboxCommandLine;
begin
  Result := Default(TGocciaSandboxCommandLine);
  Result.Paths := FPaths;
  Result.WorkingDirectory := FRoot + PathDelim + 'project';
end;

function TSandboxModeTests.ConfigSection(const ARelativePath,
  AText: string): TGocciaSandboxRequest;
var
  Path: string;
begin
  Path := WriteFile(ARelativePath, AText);
  Result := ReadConfigPermissionRequest(ParseConfigFile(Path), Path).Sandbox;
end;

function TSandboxModeTests.ResolveError(const AArgs: array of string;
  const AConfig: TGocciaSandboxRequest;
  const ACommandLine: TGocciaSandboxCommandLine): string;
var
  Options: TGocciaSandboxOptions;
begin
  Result := '';
  Options := nil;
  try
    try
      Options := ParseSandboxOptions(AArgs);
      ResolveSandboxMode(Options, AConfig, True, ACommandLine);
    except
      on E: Exception do
        Result := E.ClassName + ': ' + E.Message;
    end;
  finally
    Options.Free;
  end;
end;

procedure TSandboxModeTests.TestCopySpecDefaultTargets;
var
  Input: TGocciaSandboxInput;
begin
  Input := ParseCopySpec('src', FRoot, '--copy', False);
  Expect<string>(Input.HostPath).ToBe(FRoot + PathDelim + 'src');
  Expect<string>(Input.SandboxPath).ToBe('/src');
  Expect<Boolean>(Input.ReadWrite).ToBe(False);

  Input := ParseCopySpec('data/task.txt', FRoot, '--copy-rw', True);
  Expect<string>(Input.SandboxPath).ToBe('/task.txt');
  Expect<Boolean>(Input.ReadWrite).ToBe(True);

  { A trailing separator does not change the name. }
  Input := ParseCopySpec('src/', FRoot, '--copy', False);
  Expect<string>(Input.SandboxPath).ToBe('/src');
end;

procedure TSandboxModeTests.TestCopySpecExplicitTargets;
var
  Input: TGocciaSandboxInput;
begin
  Input := ParseCopySpec('fixtures=/data', FRoot, '--copy', False);
  Expect<string>(Input.HostPath).ToBe(FRoot + PathDelim + 'fixtures');
  Expect<string>(Input.SandboxPath).ToBe('/data');

  Input := ParseCopySpec('dir=/', FRoot, '--copy', False);
  Expect<string>(Input.SandboxPath).ToBe('/');

  Input := ParseCopySpec('a.txt=/inbox/', FRoot, '--copy', False);
  Expect<string>(Input.SandboxPath).ToBe('/inbox/');

  Input := ParseCopySpec('a.txt=\inbox\a.txt', FRoot, '--copy', False);
  Expect<string>(Input.SandboxPath).ToBe('/inbox/a.txt');
end;

function CopySpecError(const ASpec, AOrigin: string): string;
begin
  Result := '';
  try
    ParseCopySpec(ASpec, GetTempDir(False), AOrigin, False);
  except
    on E: Exception do
      Result := E.ClassName + ': ' + E.Message;
  end;
end;

procedure TSandboxModeTests.TestCopySpecTargetsMustBeAbsolute;
begin
  Expect<string>(CopySpecError('rw=', '--copy')).ToBe('TCLIUsageError: ' +
    '--copy rw=: the sandbox path is empty; give an absolute sandbox path ' +
    'such as /name');
  Expect<string>(CopySpecError('rw=rel', '--copy-rw')).ToBe(
    'TCLIUsageError: --copy-rw rw=rel: "rel" is not an absolute sandbox ' +
    'path; start it with /');
  Expect<string>(CopySpecError('x=/../../etc', '--copy')).ToBe(
    'TCLIUsageError: --copy x=/../../etc: "/../../etc" climbs above the ' +
    'sandbox root');
  Expect<string>(CopySpecError('x=/a/../b', '--copy')).ToBe('');
end;

procedure TSandboxModeTests.TestDuplicateCommandLineTargetsRejected;
begin
  WriteFile('dup/a.txt', 'a');
  WriteFile('dup/b/a.txt', 'b');
  WriteFile('dup/x/y.txt', 'y');
  Expect<string>(ResolveError(['--sandbox', '--entry=/a.txt', '--copy',
    '../dup/a.txt', '--copy', '../dup/b/a.txt'],
    Default(TGocciaSandboxRequest), CommandLine)).ToBe('TCLIUsageError: ' +
    '--copy ../dup/a.txt and --copy ../dup/b/a.txt both copy to /a.txt; ' +
    'give one of them an explicit =<sandbox> path');
  Expect<string>(ResolveError(['--sandbox', '--entry=/x/y.txt', '--copy',
    '../dup/x', '--copy-rw', '../dup/x'], Default(TGocciaSandboxRequest),
    CommandLine)).ToBe('TCLIUsageError: --copy ../dup/x and --copy-rw ' +
    '../dup/x both copy to /x; give one of them an explicit =<sandbox> path');
  { Both named their path already: the advice is to change one. }
  Expect<string>(ResolveError(['--sandbox', '--entry=/x.txt', '--copy',
    '../dup/a.txt=/x.txt', '--copy', '../dup/b/a.txt=/x.txt'],
    Default(TGocciaSandboxRequest), CommandLine)).ToBe('TCLIUsageError: ' +
    '--copy ../dup/a.txt=/x.txt and --copy ../dup/b/a.txt=/x.txt both copy ' +
    'to /x.txt; give them different sandbox paths');
  { Files into one directory land on different paths. }
  Expect<string>(ResolveError(['--sandbox', '--entry=/in/a.txt', '--copy',
    '../dup/a.txt=/in/', '--copy', '../dup/x/y.txt=/in/'],
    Default(TGocciaSandboxRequest), CommandLine)).ToBe('');
end;

procedure TSandboxModeTests.TestCopySpecRootStaysARoot;
var
  Input: TGocciaSandboxInput;
  Root: string;
begin
  { A filesystem root stays a root: `/`, or on Windows a drive root such as
    `C:\`, never the drive-relative `C:`. }
  Root := IncludeTrailingPathDelimiter(ExtractFileDrive(FRoot));
  Input := ParseCopySpec(Root + '=/host', FRoot, '--copy', False);
  Expect<string>(Input.HostPath).ToBe(Root);
  Input := ParseCopySpec(Root + 'f.txt', FRoot, '--copy-rw', True);
  Expect<string>(Input.HostPath).ToBe(Root + 'f.txt');
  Expect<string>(Input.SandboxPath).ToBe('/f.txt');
end;

procedure TSandboxModeTests.TestCopySpecWithoutName;
var
  Message: string;
begin
  Message := '';
  try
    ParseCopySpec('/', FRoot, '--copy', False);
  except
    on E: TCLIUsageError do
      Message := E.Message;
  end;
  Expect<string>(Message).ToBe('--copy /: the host path has no name to use ' +
    'as its sandbox path; give one with /=<sandbox>');

  Message := '';
  try
    ParseCopySpec('=/x', FRoot, '--copy-rw', True);
  except
    on E: TCLIUsageError do
      Message := E.Message;
  end;
  Expect<string>(Message).ToBe(
    '--copy-rw needs a host path: --copy-rw <host>[=<sandbox>]');
end;

procedure TSandboxModeTests.TestDiffFormatInference;
var
  Format: TGocciaSandboxDiffFormat;
begin
  Expect<Boolean>(TryInferDiffFormat('out/changes.json', Format)).ToBe(True);
  Expect<Boolean>(Format = sdfJson).ToBe(True);
  Expect<Boolean>(TryInferDiffFormat('changes.DIFF', Format)).ToBe(True);
  Expect<Boolean>(Format = sdfUnified).ToBe(True);
  { ADR 0119: a unified diff here is not a patch, so .patch implies
    nothing (maintainer decision R1). }
  Expect<Boolean>(TryInferDiffFormat('changes.patch', Format)).ToBe(False);
  Expect<Boolean>(TryInferDiffFormat('changes.txt', Format)).ToBe(False);
  Expect<Boolean>(TryInferDiffFormat('changes', Format)).ToBe(False);
end;

procedure TSandboxModeTests.TestDiffFormatValues;
var
  Format: TGocciaSandboxDiffFormat;
begin
  Expect<Boolean>(TryParseDiffFormat('json', Format)).ToBe(True);
  Expect<Boolean>(Format = sdfJson).ToBe(True);
  Expect<Boolean>(TryParseDiffFormat('json-contents', Format)).ToBe(True);
  Expect<Boolean>(Format = sdfJsonContents).ToBe(True);
  Expect<Boolean>(TryParseDiffFormat('unified', Format)).ToBe(True);
  Expect<Boolean>(Format = sdfUnified).ToBe(True);
  Expect<Boolean>(TryParseDiffFormat('patch', Format)).ToBe(False);
  Expect<Boolean>(TryParseDiffFormat('JSON', Format)).ToBe(False);
end;

procedure TSandboxModeTests.TestMergeReplacesSameTarget;
var
  ConfigInputs, CommandLineInputs, Merged: TGocciaSandboxInputs;
begin
  SetLength(ConfigInputs, 2);
  ConfigInputs[0] := ParseCopySpec('out', FRoot, 'config', True);
  ConfigInputs[1] := ParseCopySpec('src', FRoot, 'config', False);
  SetLength(CommandLineInputs, 1);
  CommandLineInputs[0] := ParseCopySpec('out=/out/', FRoot, '--copy', False);

  Merged := MergeSandboxInputs(ConfigInputs, CommandLineInputs);
  Expect<Integer>(Length(Merged)).ToBe(2);
  Expect<string>(Merged[0].SandboxPath).ToBe('/src');
  Expect<string>(Merged[1].SandboxPath).ToBe('/out/');
  { The dry run: the command line's --copy, which is never written back,
    replaced copy-rw. }
  Expect<Boolean>(Merged[1].ReadWrite).ToBe(False);
end;

{ The targets /m<U+D800> and /m<U+FFFD> are two sandbox paths, so a
  command-line input at one does not replace a config input at the other
  (#2888): the comparison used to pass the path through a string list of
  UTF-8, where the surrogate became U+FFFD. }
procedure TSandboxModeTests.TestMergeKeepsATargetWithAnUnpairedSurrogate;
var
  ConfigInputs, CommandLineInputs, Merged: TGocciaSandboxInputs;
  Surrogate, Replacement: string;
begin
  Surrogate := '/m' + Char($D800);
  Replacement := '/m' + Char($FFFD);
  SetLength(ConfigInputs, 1);
  ConfigInputs[0] := ParseCopySpec('a=' + Surrogate, FRoot, 'config', True);
  SetLength(CommandLineInputs, 1);
  CommandLineInputs[0] := ParseCopySpec('b=' + Replacement, FRoot, '--copy',
    False);
  Merged := MergeSandboxInputs(ConfigInputs, CommandLineInputs);
  Expect<Integer>(Length(Merged)).ToBe(2);
  Expect<string>(Merged[0].SandboxPath).ToBe(Surrogate);
  Expect<string>(Merged[1].SandboxPath).ToBe(Replacement);

  { the same target, spelled with `.` and `..`, still replaces it }
  CommandLineInputs[0] := ParseCopySpec('b=/x/../m' + Char($D800) + '/.',
    FRoot, '--copy', False);
  Merged := MergeSandboxInputs(ConfigInputs, CommandLineInputs);
  Expect<Integer>(Length(Merged)).ToBe(1);
  Expect<Boolean>(Merged[0].ReadWrite).ToBe(False);
end;

procedure TSandboxModeTests.TestHostModeByDefault;
var
  Options: TGocciaSandboxOptions;
  Request: TGocciaSandboxModeRequest;
begin
  Options := ParseSandboxOptions(['main.js']);
  try
    Request := ResolveSandboxMode(Options, Default(TGocciaSandboxRequest),
      True, CommandLine);
    Expect<Boolean>(Request.Active).ToBe(False);
  finally
    Options.Free;
  end;
end;

procedure TSandboxModeTests.TestSandboxOnlyOptionsNeedSandboxMode;
begin
  Expect<string>(ResolveError(['--entry=/main.js'],
    Default(TGocciaSandboxRequest), CommandLine)).ToBe(
    'TCLIUsageError: --entry only applies in sandbox mode; enable sandbox ' +
    'mode with --sandbox or --copy <host>[=<sandbox>]');
  Expect<string>(ResolveError(['main.js', '--diff'],
    Default(TGocciaSandboxRequest), CommandLine)).ToBe(
    'TCLIUsageError: --diff only applies in sandbox mode; enable sandbox ' +
    'mode with --sandbox or --copy <host>[=<sandbox>]');
  Expect<string>(ResolveError(['main.js', '--diff-file=x.json'],
    Default(TGocciaSandboxRequest), CommandLine)).ToBe(
    'TCLIUsageError: --diff-file only applies in sandbox mode; enable ' +
    'sandbox mode with --sandbox or --copy <host>[=<sandbox>]');
  Expect<string>(ResolveError(['main.js', '--max-fs-bytes=1MiB'],
    Default(TGocciaSandboxRequest), CommandLine)).ToBe(
    'TCLIUsageError: --max-fs-bytes only applies in sandbox mode; enable ' +
    'sandbox mode with --sandbox or --copy <host>[=<sandbox>]');
end;

procedure TSandboxModeTests.TestActivationReasons;
var
  Options: TGocciaSandboxOptions;
  Request: TGocciaSandboxModeRequest;
  Config: TGocciaSandboxRequest;
begin
  Options := ParseSandboxOptions(['main.js', '--sandbox']);
  try
    Request := ResolveSandboxMode(Options, Default(TGocciaSandboxRequest),
      True, CommandLine);
    Expect<Boolean>(Request.Active).ToBe(True);
    Expect<string>(Request.Reason).ToBe('--sandbox');
    Expect<Integer>(Length(Request.Inputs)).ToBe(0);
    Expect<string>(Request.EntryHost).ToBe(FRoot + PathDelim + 'project' +
      PathDelim + 'main.js');
    Expect<string>(Request.EntrySandbox).ToBe('');
  finally
    Options.Free;
  end;

  Options := ParseSandboxOptions(['main.js', '--copy-rw', 'src']);
  try
    Request := ResolveSandboxMode(Options, Default(TGocciaSandboxRequest),
      True, CommandLine);
    Expect<string>(Request.Reason).ToBe('--copy-rw');
    Expect<Integer>(Length(Request.Inputs)).ToBe(1);
    Expect<string>(Request.Inputs[0].SandboxPath).ToBe('/src');
    Expect<Boolean>(Request.Inputs[0].ReadWrite).ToBe(True);
  finally
    Options.Free;
  end;

  Config := ConfigSection('activation/goccia.json', '{"sandbox": {}}');
  Options := ParseSandboxOptions(['main.js']);
  try
    Request := ResolveSandboxMode(Options, Config, True, CommandLine);
    Expect<Boolean>(Request.Active).ToBe(True);
    Expect<string>(Request.Reason).ToBe('the "sandbox" section of ' +
      FRoot + PathDelim + 'activation' + PathDelim + 'goccia.json');
  finally
    Options.Free;
  end;
end;

procedure TSandboxModeTests.TestEntryRules;
var
  Options: TGocciaSandboxOptions;
  Request: TGocciaSandboxModeRequest;
  Empty: TGocciaSandboxRequest;
begin
  Empty := Default(TGocciaSandboxRequest);
  Options := ParseSandboxOptions(['--sandbox', '--entry', '/tools/run.js']);
  try
    Request := ResolveSandboxMode(Options, Empty, True, CommandLine);
    Expect<string>(Request.EntrySandbox).ToBe('/tools/run.js');
    Expect<string>(Request.Cwd).ToBe('/');
    Expect<string>(Request.EntryHost).ToBe('');
  finally
    Options.Free;
  end;
  Expect<string>(ResolveError(['--sandbox', '--entry=main.js'], Empty,
    CommandLine)).ToBe('TCLIUsageError: --entry: "main.js" is not an ' +
    'absolute sandbox path; start it with /');
  Expect<string>(ResolveError(['--sandbox', '--entry=/../main.js'], Empty,
    CommandLine)).ToBe('TCLIUsageError: --entry: "/../main.js" climbs ' +
    'above the sandbox root');

  Expect<string>(ResolveError(['main.js', '--sandbox', '--entry=/x.js'],
    Empty, CommandLine)).ToBe('TCLIUsageError: --entry names the sandbox ' +
    'entry, so a host file cannot be given too; drop main.js or --entry');
  Expect<string>(ResolveError(['--sandbox'], Empty, CommandLine)).ToBe(
    'TCLIUsageError: sandbox mode needs an entry: pass a host file, or ' +
    '--entry <sandbox-path> for a copied one (sandbox mode does not read ' +
    'stdin)');
  Expect<string>(ResolveError(['-', '--sandbox'], Empty, CommandLine)).ToBe(
    'TCLIUsageError: sandbox mode does not read stdin; pass a host file, ' +
    'or --entry <sandbox-path> for a copied one');
  Expect<string>(ResolveError(['main.js', 'src/lib.js', '--sandbox'], Empty,
    CommandLine)).ToBe('TCLIUsageError: sandbox mode runs one entry file; ' +
    'got 2 inputs');
  Expect<string>(ResolveError(['src', '--sandbox'], Empty, CommandLine)).ToBe(
    'TCLIUsageError: sandbox mode runs one entry file, not a directory: ' +
    'src (copy it with --copy src and name the entry with --entry)');
  Expect<string>(ResolveError(['program.gbc', '--sandbox'], Empty,
    CommandLine)).ToBe('TCLIUsageError: sandbox mode runs source files, ' +
    'not bytecode: program.gbc');
  Expect<string>(ResolveError(['missing.js', '--sandbox'], Empty,
    CommandLine)).ToBe('Exception: Path not found: missing.js');
end;

procedure TSandboxModeTests.TestHostCapabilitiesAndOptionsRejected;
var
  Line: TGocciaSandboxCommandLine;
begin
  Line := CommandLine;
  SetLength(Line.DeniedAllowFlags, 1);
  Line.DeniedAllowFlags[0] := '--allow-read';
  Expect<string>(ResolveError(['main.js', '--copy', 'src'],
    Default(TGocciaSandboxRequest), Line)).ToBe('TCLIUsageError: ' +
    '--allow-read cannot be used in sandbox mode (enabled by --copy): the ' +
    'sandbox has no host filesystem; copy inputs with --copy');

  Line := CommandLine;
  SetLength(Line.HostOnlyOptions, 1);
  Line.HostOnlyOptions[0] := '--output';
  Expect<string>(ResolveError(['main.js', '--sandbox'],
    Default(TGocciaSandboxRequest), Line)).ToBe('TCLIUsageError: --output ' +
    'cannot be used in sandbox mode (enabled by --sandbox)');
end;

procedure TSandboxModeTests.TestConfigSectionNeedsAcceptance;
var
  Options: TGocciaSandboxOptions;
  Request: TGocciaSandboxModeRequest;
  Config: TGocciaSandboxRequest;
begin
  Config := ConfigSection('unaccepted/goccia.json',
    '{"sandbox": {"copy": ["."]}}');
  Options := ParseSandboxOptions(['main.js']);
  try
    Request := ResolveSandboxMode(Options, Config, False, CommandLine);
    Expect<Boolean>(Request.Active).ToBe(False);
  finally
    Options.Free;
  end;
end;

{ A config's relative sandbox paths are joined to its directory as text, and
  that text's UTF-8 is what the host is sent in every locale (ADR 0340): under
  ISO-8859-1 the directory c\u00E9 used to be read as the bytes 63 E9, which
  are not UTF-8, and its entries refused. }
procedure TSandboxModeTests.TestConfigInANonASCIIDirectoryNamesUTF8Paths;
const
  CODE_PAGE_LATIN1 = 28591;
  CODE_PAGE_LATIN9 = 28605;
  CODE_PAGES: array[0..3] of TSystemCodePage = (CP_UTF8, CP_ASCII,
    CODE_PAGE_LATIN1, CODE_PAGE_LATIN9);

  { The request a config with ASection gives at ALocation. The text is read
    from a real file; the location is only a path, and no directory with that
    name is needed, because the paths are joined as text. }
  function RequestAt(const ARelativePath, ASection,
    ALocation: string): TGocciaSandboxRequest;
  var
    Entries: TConfigEntryArray;
    I: Integer;
  begin
    Entries := ParseConfigFile(WriteFile(ARelativePath, ASection));
    for I := 0 to High(Entries) do
      Entries[I].SourcePath := ALocation;
    Result := ReadConfigPermissionRequest(Entries, ALocation).Sandbox;
  end;

var
  Saved: TSystemCodePage;
  Config: TGocciaSandboxRequest;
  Directory: string;
  I: Integer;
begin
  Directory := FRoot + PathDelim + 'c' + Char($E9);
  for I := 0 to High(CODE_PAGES) do
  begin
    Saved := LocaleCodePage;
    SetLocaleCodePage(CODE_PAGES[I]);
    try
      Config := RequestAt('non-ascii/both.json', '{"sandbox": {"copy": ' +
        '["tree"], "copy-rw": ["out"], "diff-file": "d.json", ' +
        '"entry": "/tree/e.js"}}', Directory + PathDelim + 'goccia.json');
    finally
      SetLocaleCodePage(Saved);
    end;
    Expect<Integer>(Length(Config.Inputs)).ToBe(2);
    Expect<string>(Config.Inputs[0].HostPath).ToBe(Directory + PathDelim +
      'tree');
    Expect<string>(Config.Inputs[1].HostPath).ToBe(Directory + PathDelim +
      'out');
    Expect<string>(Config.DiffFile).ToBe(Directory + PathDelim + 'd.json');
  end;
end;

procedure TSandboxModeTests.TestConfigInputsMergeWithCommandLine;
var
  Options: TGocciaSandboxOptions;
  Request: TGocciaSandboxModeRequest;
  Config: TGocciaSandboxRequest;
begin
  WriteFile('merge/src/a.js', '');
  WriteFile('merge/out/b.txt', '');
  WriteFile('merge/fixtures/c.json', '{}');
  Config := ConfigSection('merge/goccia.json', '{"sandbox": {' +
    '"copy": ["src", "fixtures=/data"], "copy-rw": ["out"], ' +
    '"entry": "/src/a.js"}}');
  Options := ParseSandboxOptions(['--copy',
    FRoot + PathDelim + 'merge' + PathDelim + 'out']);
  try
    Request := ResolveSandboxMode(Options, Config, True, CommandLine);
    Expect<string>(Request.Reason).ToBe('--copy');
    Expect<string>(Request.EntrySandbox).ToBe('/src/a.js');
    Expect<Integer>(Length(Request.Inputs)).ToBe(3);
    Expect<string>(Request.Inputs[0].HostPath).ToBe(FRoot + PathDelim +
      'merge' + PathDelim + 'src');
    Expect<string>(Request.Inputs[0].SandboxPath).ToBe('/src');
    Expect<Boolean>(Request.Inputs[0].FromConfig).ToBe(True);
    Expect<string>(Request.Inputs[1].SandboxPath).ToBe('/data');
    { The command line's --copy out replaced the config's copy-rw. }
    Expect<string>(Request.Inputs[2].SandboxPath).ToBe('/out');
    Expect<Boolean>(Request.Inputs[2].ReadWrite).ToBe(False);
    Expect<Boolean>(Request.Inputs[2].FromConfig).ToBe(False);
  finally
    Options.Free;
  end;
end;

procedure TSandboxModeTests.TestConfigOutputPathsConfined;
var
  Config: TGocciaSandboxRequest;
  ConfigPath: string;
begin
  WriteFile('confined/project/goccia.json', '{}');
  WriteFile('confined/outside/x.txt', '');
  ConfigPath := FRoot + PathDelim + 'confined' + PathDelim + 'project' +
    PathDelim + 'goccia.json';

  Config := ConfigSection('confined/project/goccia.json',
    '{"sandbox": {"copy-rw": ["../outside"]}}');
  Expect<string>(ResolveError(['main.js'], Config, CommandLine)).ToBe(
    'TParseError: ' + ConfigPath + ': "sandbox.copy-rw" writes to ' + FRoot +
    PathDelim + 'confined' + PathDelim + 'outside, which is outside ' +
    ExtractFileDir(ConfigPath) + '; a config may only write inside its ' +
    'own directory (pass --copy-rw on the command line to write ' +
    'elsewhere)');

  { Reading from outside is not a write. }
  Config := ConfigSection('confined/project/goccia.json',
    '{"sandbox": {"copy": ["../outside"]}}');
  Expect<string>(ResolveError(['main.js'], Config, CommandLine)).ToBe('');

  Config := ConfigSection('confined/project/goccia.json',
    '{"sandbox": {"diff-file": "../changes.json"}}');
  Expect<string>(ResolveError(['main.js'], Config, CommandLine)).ToBe(
    'TParseError: ' + ConfigPath + ': "sandbox.diff-file" writes to ' +
    FRoot + PathDelim + 'confined' + PathDelim + 'changes.json, which is ' +
    'outside ' + ExtractFileDir(ConfigPath) + '; a config may only write ' +
    'inside its own directory (pass --diff-file on the command line to ' +
    'write elsewhere)');

  { Lone surrogates in config sandbox paths are refused by their value as
    written. }
  Config := ConfigSection('confined/project/goccia.json',
    '{"sandbox": {"copy": ["./.\uD800./outside/x.txt=/s.txt"]}}');
  Expect<Boolean>(Pos('TParseError: ', ResolveError(['main.js'], Config,
    CommandLine)) = 1).ToBe(True);
  Expect<Boolean>(Pos(HOST_PATH_MALFORMED_REASON,
    ResolveError(['main.js'], Config, CommandLine)) > 0).ToBe(True);

  Config := ConfigSection('confined/project/goccia.json',
    '{"sandbox": {"copy-rw": ["./.\uD800./outside/x.txt=/s.txt"]}}');
  Expect<Boolean>(Pos('TParseError: ', ResolveError(['main.js'], Config,
    CommandLine)) = 1).ToBe(True);
  Expect<Boolean>(Pos(HOST_PATH_MALFORMED_REASON,
    ResolveError(['main.js'], Config, CommandLine)) > 0).ToBe(True);

  Config := ConfigSection('confined/project/goccia.json',
    '{"sandbox": {"diff-file": "./.\uD800./outside/changes.json"}}');
  Expect<Boolean>(Pos('TParseError: ', ResolveError(['main.js'], Config,
    CommandLine)) = 1).ToBe(True);
  Expect<Boolean>(Pos(HOST_PATH_MALFORMED_REASON,
    ResolveError(['main.js'], Config, CommandLine)) > 0).ToBe(True);
end;

procedure TSandboxModeTests.TestDiffResolution;
var
  Options: TGocciaSandboxOptions;
  Request: TGocciaSandboxModeRequest;
  Empty: TGocciaSandboxRequest;
begin
  Empty := Default(TGocciaSandboxRequest);
  Options := ParseSandboxOptions(['main.js', '--sandbox', '--diff']);
  try
    Request := ResolveSandboxMode(Options, Empty, True, CommandLine);
    Expect<Boolean>(Request.DiffRequested).ToBe(True);
    Expect<Boolean>(Request.DiffFormat = sdfJson).ToBe(True);
    Expect<string>(Request.DiffFile).ToBe('');
  finally
    Options.Free;
  end;

  Options := ParseSandboxOptions(['main.js', '--sandbox',
    '--diff-file=out/changes.diff']);
  try
    Request := ResolveSandboxMode(Options, Empty, True, CommandLine);
    Expect<Boolean>(Request.DiffRequested).ToBe(True);
    Expect<Boolean>(Request.DiffFormat = sdfUnified).ToBe(True);
    Expect<string>(Request.DiffFile).ToBe(FRoot + PathDelim + 'project' +
      PathDelim + 'out' + PathDelim + 'changes.diff');
  finally
    Options.Free;
  end;

  Options := ParseSandboxOptions(['main.js', '--sandbox', '--diff=json',
    '--diff-file=changes.patch']);
  try
    Request := ResolveSandboxMode(Options, Empty, True, CommandLine);
    Expect<Boolean>(Request.DiffFormat = sdfJson).ToBe(True);
  finally
    Options.Free;
  end;

  Expect<string>(ResolveError(['main.js', '--sandbox',
    '--diff-file=changes.patch'], Empty, CommandLine)).ToBe('TParseError: ' +
    'Cannot tell the diff format from "changes.patch": name the file .json ' +
    'or .diff, or pass --diff=json, --diff=json-contents or --diff=unified');
  Expect<string>(ResolveError(['main.js', '--sandbox', '--diff=patch'],
    Empty, CommandLine)).ToBe('TParseError: Invalid value for --diff: ' +
    'patch (use --diff=json, --diff=json-contents or --diff=unified)');
  Expect<string>(ResolveError(['main.js', '--sandbox', '--diff='], Empty,
    CommandLine)).ToBe('TCLIUsageError: --diff= needs a format: use ' +
    '--diff=json, --diff=json-contents or --diff=unified, or --diff ' +
    'alone for json');
end;

procedure TSandboxModeTests.TestLimits;
var
  Options: TGocciaSandboxOptions;
  Request: TGocciaSandboxModeRequest;
begin
  Options := ParseSandboxOptions(['main.js', '--sandbox']);
  try
    Request := ResolveSandboxMode(Options, Default(TGocciaSandboxRequest),
      True, CommandLine);
    Expect<Int64>(Request.MaxFsBytes).ToBe(16 * 1024 * 1024);
    Expect<Integer>(Request.MaxFsNodes).ToBe(4096);
  finally
    Options.Free;
  end;

  Options := ParseSandboxOptions(['main.js', '--sandbox',
    '--max-fs-bytes=2MiB', '--max-fs-nodes=10']);
  try
    Request := ResolveSandboxMode(Options, Default(TGocciaSandboxRequest),
      True, CommandLine);
    Expect<Int64>(Request.MaxFsBytes).ToBe(2 * 1024 * 1024);
    Expect<Integer>(Request.MaxFsNodes).ToBe(10);
  finally
    Options.Free;
  end;

  Expect<string>(ResolveError(['main.js', '--sandbox', '--max-fs-bytes=0'],
    Default(TGocciaSandboxRequest), CommandLine)).ToBe(
    'TParseError: --max-fs-bytes must be greater than 0.');
end;


procedure TSandboxModeTests.TestConfigEntryYieldsToPositional;
var
  Options: TGocciaSandboxOptions;
  Request: TGocciaSandboxModeRequest;
  Config: TGocciaSandboxRequest;
begin
  Config := ConfigSection('entry-note/goccia.json',
    '{"sandbox": {"entry": "/app/main.js"}}');
  Options := ParseSandboxOptions(['main.js']);
  try
    Request := ResolveSandboxMode(Options, Config, True, CommandLine);
    Expect<string>(Request.EntrySandbox).ToBe('');
    Expect<Integer>(Length(Request.Notes)).ToBe(1);
    Expect<string>(Request.Notes[0]).ToBe('Note: ' + FRoot + PathDelim +
      'entry-note' + PathDelim + 'goccia.json: "sandbox.entry" /app/main.js ' +
      'is not used; the command line names the entry (main.js)');
  finally
    Options.Free;
  end;
  { --entry beats the config's entry too, with the same note. }
  Options := ParseSandboxOptions(['--sandbox', '--entry=/other.js']);
  try
    Request := ResolveSandboxMode(Options, Config, True, CommandLine);
    Expect<string>(Request.EntrySandbox).ToBe('/other.js');
    Expect<Integer>(Length(Request.Notes)).ToBe(1);
    Expect<string>(Request.Notes[0]).ToBe('Note: ' + FRoot + PathDelim +
      'entry-note' + PathDelim + 'goccia.json: "sandbox.entry" /app/main.js ' +
      'is not used; the command line names the entry (--entry /other.js)');
  finally
    Options.Free;
  end;
end;


procedure TSandboxModeTests.TestDuplicateConfigTargetsRejected;
var
  Config: TGocciaSandboxRequest;
  ConfigPath: string;
begin
  WriteFile('config-dup/a.txt', 'a');
  WriteFile('config-dup/b/a.txt', 'b');
  ConfigPath := FRoot + PathDelim + 'config-dup' + PathDelim + 'goccia.json';
  Config := ConfigSection('config-dup/goccia.json',
    '{"sandbox": {"copy": ["a.txt"], "copy-rw": ["b/a.txt"]}}');
  Expect<string>(ResolveError(['--entry=/a.txt'], Config, CommandLine)).ToBe(
    'TCLIUsageError: ' + ConfigPath + ': "sandbox.copy" entry "a.txt" and ' +
    '"sandbox.copy-rw" entry "b/a.txt" both copy to /a.txt; ' +
    'give one of them an explicit =<sandbox> path');
  { The command line replacing a config entry for its target is not a
    duplicate. }
  Config := ConfigSection('config-dup/goccia.json',
    '{"sandbox": {"copy": ["a.txt"]}}');
  Expect<string>(ResolveError(['--entry=/a.txt', '--copy',
    '../config-dup/b/a.txt'], Config, CommandLine)).ToBe('');
end;

procedure TSandboxModeTests.TestConfigOutputsArePinnedCommandLineOnesAreNot;
var
  Options: TGocciaSandboxOptions;
  Request: TGocciaSandboxModeRequest;
  Config: TGocciaSandboxRequest;
begin
  WriteFile('pinned/out/f.txt', 'f');
  WriteFile('pinned/main.js', '1;');
  Config := ConfigSection('pinned/goccia.json',
    '{"sandbox": {"copy-rw": ["out"], "diff-file": "logs/d.json"}}');
  Options := ParseSandboxOptions(['main.js']);
  try
    Request := ResolveSandboxMode(Options, Config, True, CommandLine);
    Expect<Boolean>(Request.Inputs[0].Pin.IsSet).ToBe(True);
    Expect<string>(Request.Inputs[0].Pin.Route).ToBe('out');
    Expect<Boolean>(Request.DiffFilePin.IsSet).ToBe(True);
    Expect<string>(Request.DiffFilePin.Route).ToBe('logs' + PathDelim +
      'd.json');
  finally
    Options.Free;
  end;
  Options := ParseSandboxOptions(['main.js', '--copy-rw',
    '../pinned/out=/o', '--diff-file=../pinned/d.json']);
  try
    Request := ResolveSandboxMode(Options, Default(TGocciaSandboxRequest),
      True, CommandLine);
    Expect<Boolean>(Request.Inputs[0].Pin.IsSet).ToBe(False);
    Expect<Boolean>(Request.DiffFilePin.IsSet).ToBe(False);
  finally
    Options.Free;
  end;
end;

begin
  TestRunnerProgram.AddSuite(TSandboxModeTests.Create('CLI Sandbox Mode'));
  TestRunnerProgram.Run;
  ExitCode := TestResultToExitCode;
end.
