#!/usr/bin/env -Sinstantfpc\_-B\_"--set-cache=./build/instantfpc\_cache"\_-Fu./source/shared
{ The shebang compiles this script into the checkout's own "build/instantfpc cache";
  docs/build-system.md (Prerequisites) explains the quoted name with a space. }

{$mode delphi}
{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes,
  Process,
  SysUtils,

  ChildProcess in 'source/shared/ChildProcess.pas',
  FileUtils in 'source/shared/FileUtils.pas',
  FPCSafeSEH in 'source/shared/FPCSafeSEH.pas',
  FPCToolchain in 'source/shared/FPCToolchain.pas',
  PreludeConstant in 'source/shared/PreludeConstant.pas',
  ProcessEncoding in 'source/shared/ProcessEncoding.pas',
  ProcessorDetection in 'source/shared/ProcessorDetection.pas',

  base64;

type
  TBuildMode = (bmDev, bmProd);
  TBuildTarget = (btTests, btRunner, btLoaderBare, btFuzzHarness,
    btTestRunner, btTest262Runner, btTOMLComplianceRunner,
    btYAMLComplianceRunner,
    btBenchmarkRunner, btBundler, btREPL, btEngine, btListingScan, btGenerate);

const
  BUILD_TARGET_NAMES: array[TBuildTarget] of string = (
    'tests', 'runner', 'loaderbare', 'fuzzharness', 'testrunner',
    'test262runner', 'tomlcompliancerunner', 'yamlcompliancerunner',
    'benchmarkrunner', 'bundler', 'repl', 'engine', 'listingscan', 'generate');

  { The JS preludes compiled into the engine, as (source in source/engine/prelude, include, constant) }
  GOCCIA_PRELUDES: array[0..24, 0..2] of string = (
    ('builtins5.js', 'Goccia.Builtins5.inc', 'Builtins5Src'),
    ('disposal.js', 'Goccia.Disposal.inc', 'DisposalSrc'),
    ('iterhelpers.js', 'Goccia.IterHelpers.inc', 'IterHelpersSrc'),
    ('regexp.js', 'Goccia.RegExpPrelude.inc', 'RegExpSrc'),
    ('temporal.js', 'Goccia.Temporal.inc', 'TemporalSrc'),
    ('intl.js', 'Goccia.Intl.inc', 'IntlSrc'),
    ('testing.js', 'Goccia.Testing.inc', 'TestingSrc'),
    ('microbench.js', 'Goccia.Microbench.inc', 'MicrobenchSrc'),
    ('host.js', 'Goccia.HostPrelude.inc', 'HostSrc'),
    ('url.js', 'Goccia.UrlPrelude.inc', 'UrlSrc'),
    ('web.js', 'Goccia.WebPrelude.inc', 'WebSrc'),
    ('modules.js', 'Goccia.ModulesPrelude.inc', 'ModulesSrc'),
    ('console.js', 'Goccia.ConsolePrelude.inc', 'ConsoleSrc'),
    ('fetch.js', 'Goccia.FetchPrelude.inc', 'FetchSrc'),
    ('json5.js', 'Goccia.Json5Prelude.inc', 'Json5Src'),
    ('delimited.js', 'Goccia.DelimitedPrelude.inc', 'DelimitedSrc'),
    ('jsonl.js', 'Goccia.JsonlPrelude.inc', 'JsonlSrc'),
    ('datatree.js', 'Goccia.DataTreePrelude.inc', 'DataTreeSrc'),
    ('semver.js', 'Goccia.SemverPrelude.inc', 'SemverSrc'),
    ('asynchooks.js', 'Goccia.AsyncHooksPrelude.inc', 'AsyncHooksSrc'),
    ('events.js', 'Goccia.EventsPrelude.inc', 'EventsSrc'),
    ('timers.js', 'Goccia.TimersPrelude.inc', 'TimersSrc'),
    ('vitest.js', 'Goccia.VitestPrelude.inc', 'VitestSrc'),
    ('sandbox.js', 'Goccia.SandboxPrelude.inc', 'SandboxSrc'),
    ('test262host.js', 'Goccia.Test262Host.inc', 'Test262HostSrc'));

var
  I: Integer;
  BuildTriggers: TStringList;
  TestFilters: TStringList;
  SelectedTests: TStringList;
  TestJobs: Integer;
  RunTestsRequested: Boolean = False;
  BuildMode: TBuildMode = bmDev;
  CleanRequested: Boolean = False;
  GVersion, GCommit, GBuildDate: string;

function ComputeVersion: string;
var
  Describe: string;
  DashPos: SizeInt;
begin
  if not RunCommand('git', ['describe', '--tags', '--always', '--match', '[0-9]*'], Describe, [poRunIdle]) then
    Describe := '';
  Describe := Trim(Describe);

  if (Describe = '') or (Pos('.', Describe) = 0) then
    Result := '0.0.0-dev'
  else
  begin
    DashPos := Pos('-', Describe);
    if DashPos > 0 then
      Result := Copy(Describe, 1, DashPos - 1) + '-dev'
    else
      Result := Describe;
  end;
end;

function ComputeCommit: string;
begin
  if not RunCommand('git', ['rev-parse', '--short', 'HEAD'], Result, [poRunIdle]) then
    Result := '';
  Result := Trim(Result);
  if Result = '' then
    Result := 'unknown';
end;

{ The date baked into the programs: GOCCIA_BUILD_DATE (yyyy-mm-dd) when it is set, else today. CI's
  compile-programs.py sets it once for a whole step, whose build.pas runs start minutes apart: a step that crosses
  midnight would otherwise bake two dates, so an application's two compiles would differ (#3027) and a later run would
  rewrite the version include while other compilers read it (#3028). }
function ComputeBuildDate: string;
var
  I: Integer;
  Valid: Boolean;
  Date: TDateTime;
begin
  Result := GetEnvironmentVariable('GOCCIA_BUILD_DATE');
  if Result = '' then
    Exit(FormatDateTime('yyyy-mm-dd', Now));
  Valid := Length(Result) = 10;
  for I := 1 to Length(Result) do
    if I in [5, 8] then
      Valid := Valid and (Result[I] = '-')
    else
      Valid := Valid and (Result[I] in ['0'..'9']);
  Valid := Valid and TryEncodeDate(StrToInt(Copy(Result, 1, 4)), StrToInt(Copy(Result, 6, 2)),
    StrToInt(Copy(Result, 9, 2)), Date);
  if not Valid then
  begin
    WriteLn(ErrOutput, 'GOCCIA_BUILD_DATE must be a date as yyyy-mm-dd, not ', Result);
    Halt(1);
  end;
end;

{ Replaces APath with AText's bytes through a temporary file of this process's own (ReplaceHostFile): a build.pas
  running beside it writes another, and a compiler reading APath meanwhile sees the old file or the new one, never half
  of one }
procedure ReplaceGeneratedFile(const APath, AText: string);
var
  Bytes: TBytes;
  Error: UnicodeString;
begin
  SetLength(Bytes, Length(AText));
  if Length(AText) > 0 then
    Move(AText[1], Bytes[0], Length(AText));
  if not ReplaceHostFile(APath, APath + '.' + IntToStr(GetProcessID) + '.tmp', Bytes, Error) then
  begin
    WriteLn('Could not write ', APath, ': ', string(Error));
    Halt(1);
  end;
end;

{ written only when its text changes, through a file of this process's own renamed into place: parallel builds
  (scripts, CI's compile-programs.py) compile while another build.pas writes it, and an unchanged include then
  neither rebuilds units nor leaves a compiler reading a half-written file }
procedure GenerateVersionInclude(const AVersion, ACommit, ABuildDate: string);
var
  Path, Text: string;
  Old: TStringList;
begin
  Path := 'source' + DirectorySeparator + 'units' + DirectorySeparator + 'Goccia.Version.Generated.inc';
  Text := '// Auto-generated by build.pas — do not edit' + LineEnding + 'const' + LineEnding +
    '  BAKED_VERSION = ''' + AVersion + ''';' + LineEnding +
    '  BAKED_COMMIT = ''' + ACommit + ''';' + LineEnding +
    '  BAKED_BUILD_DATE = ''' + ABuildDate + ''';' + LineEnding;
  if FileExists(Path) then
  begin
    Old := TStringList.Create;
    try
      Old.LoadFromFile(Path);
      if Old.Text = Text then
        Exit;
    finally
      Old.Free;
    end;
  end;
  ReplaceGeneratedFile(Path, Text);
end;

procedure PrintVersion(const AVersion, ACommit, ABuildDate: string);
begin
  WriteLn('Version: ', AVersion, ' (', ACommit, ') built ', ABuildDate);
  WriteLn('');
end;

procedure StripBlockComments(var AText: string; var AInBlock: Boolean);
var
  OpenPos, ClosePos: SizeInt;
  Sub: string;
begin
  repeat
    if AInBlock then
    begin
      ClosePos := Pos('}', AText);
      if ClosePos = 0 then
        ClosePos := Pos('*)', AText);
      if ClosePos > 0 then
      begin
        if AText[ClosePos] = '*' then
          Delete(AText, 1, ClosePos + 1)
        else
          Delete(AText, 1, ClosePos);
        AText := Trim(AText);
        AInBlock := False;
      end
      else
      begin
        AText := '';
        Exit;
      end;
    end
    else
    begin
      OpenPos := Pos('{', AText);
      if (OpenPos > 0) and (Copy(AText, OpenPos, 2) <> '{$') then
      begin
        Sub := Copy(AText, OpenPos + 1, Length(AText));
        ClosePos := Pos('}', Sub);
        if ClosePos > 0 then
        begin
          Delete(AText, OpenPos, ClosePos + 1);
          AText := Trim(AText);
        end
        else
        begin
          Delete(AText, OpenPos, Length(AText));
          AText := Trim(AText);
          AInBlock := True;
          Exit;
        end;
        Continue;
      end;

      OpenPos := Pos('(*', AText);
      if OpenPos > 0 then
      begin
        Sub := Copy(AText, OpenPos + 2, Length(AText));
        ClosePos := Pos('*)', Sub);
        if ClosePos > 0 then
        begin
          Delete(AText, OpenPos, ClosePos + 3);
          AText := Trim(AText);
        end
        else
        begin
          Delete(AText, OpenPos, Length(AText));
          AText := Trim(AText);
          AInBlock := True;
          Exit;
        end;
        Continue;
      end;

      Exit;
    end;
  until AText = '';
end;

procedure CountLines(const AFileName: string; out ALOC, ASLOC: Integer);
var
  F: TextFile;
  Line, Trimmed: string;
  InBlock: Boolean;
begin
  ALOC := 0;
  ASLOC := 0;
  InBlock := False;

  AssignFile(F, AFileName);
  Reset(F);
  try
    while not EOF(F) do
    begin
      ReadLn(F, Line);
      Inc(ALOC);
      Trimmed := Trim(Line);

      StripBlockComments(Trimmed, InBlock);

      if Trimmed = '' then
        Continue;
      if Copy(Trimmed, 1, 2) = '//' then
        Continue;

      Inc(ASLOC);
    end;
  finally
    CloseFile(F);
  end;
end;

function FormatNumber(const AValue: Integer): string;
var
  S: string;
  Len, InsertPos: Integer;
begin
  S := IntToStr(AValue);
  Len := Length(S);
  InsertPos := Len - 3;
  while InsertPos > 0 do
  begin
    Insert(',', S, InsertPos + 1);
    Dec(InsertPos, 3);
  end;
  Result := S;
end;

{ FindAllFiles returns a list the caller owns (#1592). }
procedure AddFoundFiles(const AFiles: TStringList; const ADirectory,
  AExtension: string);
var
  Found: TStringList;
begin
  Found := FindAllFiles(ADirectory, AExtension);
  try
    AFiles.AddStrings(Found);
  finally
    Found.Free;
  end;
end;

procedure PrintSourceStats;
var
  Files: TStringList;
  K, FileLOC, FileSLOC, TotalLOC, TotalSLOC: Integer;
begin
  TotalLOC := 0;
  TotalSLOC := 0;

  Files := TStringList.Create;
  try
    AddFoundFiles(Files, 'source/units', '.pas');
    AddFoundFiles(Files, 'source/shared', '.pas');
    AddFoundFiles(Files, 'source/app', '.pas');
    AddFoundFiles(Files, 'source/app', '.dpr');
    AddFoundFiles(Files, 'source/units', '.inc');

    for K := 0 to Files.Count - 1 do
    begin
      CountLines(Files[K], FileLOC, FileSLOC);
      TotalLOC := TotalLOC + FileLOC;
      TotalSLOC := TotalSLOC + FileSLOC;
    end;

    WriteLn('Source: ', FormatNumber(TotalLOC), ' LOC | ', FormatNumber(TotalSLOC), ' SLOC (', Files.Count, ' files)');
    WriteLn('');
  finally
    Files.Free;
  end;
end;

{ Root of the unit caches. }
function CompiledRootDirectory: string;
begin
  Result := 'build' + DirectorySeparator + 'compiled';
end;

{ True when the build (not the host's, when AHost) targets wasm32-wasip1, which links with wasm-ld (-Xe) and uses native
  WebAssembly exceptions (-CTwasmexceptions, exnref / try_table, ADR 0255): fpc-toolchain ships wasm-ld in cross/bin
  and the matching exnref RTL/package units under units/wasm32-wasip1/exnref. wasm-ld leaves out unused functions and
  links C libraries, but cannot read the symbols FPC writes for its DWARF sections (symbol type 6, SYMTAB_FPC_CUSTOM),
  so these builds carry no debug information: a development build keeps wasm-ld's name section instead (-Xs-, over
  fpc.cfg's -Xs), so a trap names its functions (docs/webassembly.md, Building) }
function LinksWithWasmLd(const AHost: Boolean = False): Boolean;
begin
  Result := not AHost and (LowerCase(LocaleEnvironmentVariable('FPC_TARGET_OS')) = 'wasip1');
end;

{ Resolves Binaryen's wasm-opt executable for --prod wasm32-wasip1 builds.
  GOCCIA_WASM_OPT=0 disables post-link optimization; GOCCIA_WASM_OPT=1 requires
  wasm-opt on PATH (used in CI); any other non-empty value is treated as a path
  to wasm-opt. When unset, PATH is searched and missing wasm-opt is skipped. }
function ResolveWasmOptPath(out ARequired: Boolean): string;
const
  WASM_OPT_NAME = {$IFDEF MSWINDOWS}'wasm-opt.exe'{$ELSE}'wasm-opt'{$ENDIF};
var
  Setting: string;
begin
  ARequired := False;
  Setting := Trim(LocaleEnvironmentVariable('GOCCIA_WASM_OPT'));
  if Setting = '0' then
    Exit('');
  if Setting = '1' then
  begin
    ARequired := True;
    Result := ExeSearch(WASM_OPT_NAME, LocaleEnvironmentVariable('PATH'));
    Exit;
  end;
  if Setting <> '' then
  begin
    ARequired := True;
    if FileExists(Setting) then
      Result := Setting
    else if ExtractFilePath(Setting) = '' then
      Result := ExeSearch(Setting, LocaleEnvironmentVariable('PATH'))
    else
      Result := '';
    Exit;
  end;
  Result := ExeSearch(WASM_OPT_NAME, LocaleEnvironmentVariable('PATH'));
end;

{ The build of ICU (scripts/build-wasm-icu.sh) that a wasm32-wasip1 engine program links, named by GOCCIA_WASM_ICU, or ''
  for none: such a module reads ICU's data from a file its host offers, and without ICU has Intl without locale data
  (docs/webassembly.md, ICU). Other targets load ICU as a shared library and ignore the variable. }
function WasmICUDirectory: string;
begin
  Result := '';
  if LinksWithWasmLd and (LocaleEnvironmentVariable('GOCCIA_WASM_ICU') <> '') then
    Result := ExcludeTrailingPathDelimiter(ExpandFileName(LocaleEnvironmentVariable('GOCCIA_WASM_ICU')));
end;

function FPCArgs(const ASource: string;
  const AUnitOutputDirectory: string = ''): TStringArray;
var
  Arch: string;
  Args: TStringList;
  J: Integer;
begin
  Args := TStringList.Create;
  try
    Arch := LocaleEnvironmentVariable('FPC_TARGET_CPU');
    if Arch <> '' then
      Args.Add('-P' + Arch);

    Arch := LocaleEnvironmentVariable('FPC_TARGET_OS');
    if Arch <> '' then
      Args.Add('-T' + Arch);
    if LinksWithWasmLd then
    begin
      Args.Add('-Xe');
      Args.Add('-CTwasmexceptions');
    end;

    Args.Add('@config.cfg');
    if AUnitOutputDirectory <> '' then
      Args.Add('-FU' + AUnitOutputDirectory);

    if BuildMode = bmProd then
    begin
      // -O4 for aggressive optimization. The one -O4 optimization that is
      // unsafe for this engine, FASTMATH, is force-disabled at the source level
      // in Shared.inc ({$OPTIMIZATION NOFASTMATH}) because it violates the
      // IEEE-754 double semantics JavaScript requires (it miscompiled the
      // edge-case Temporal hoursInDay DST math — PR #797). Keeping the guard in
      // source rather than here makes it a compiler-enforced invariant that
      // travels with the code regardless of how fpc is invoked.
      Args.Add('-O4');
      Args.Add('-dPRODUCTION');
      Args.Add('-Xs');
      Args.Add('-CX');
      Args.Add('-XX');
      Args.Add('-B');
    end else
    begin
      Args.Add('-O-');
      if LinksWithWasmLd then
        Args.Add('-Xs-')
      else
      begin
        Args.Add('-gw');
        Args.Add('-godwarfsets');
        Args.Add('-gl');
      end;
      Args.Add('-Ct');
      Args.Add('-Cr');
      Args.Add('-Sa');
    end;

    Args.Add('-vw-n-h-i-l-d-u-t-p-c-x-');
    Args.Add(ASource);

    SetLength(Result, Args.Count);
    for J := 0 to Args.Count - 1 do
      Result[J] := Args[J];
  finally
    Args.Free;
  end;
end;

{ Query the effective compiler target, including config.cfg and cross-target
  environment overrides. The build host need not be the executable's target. }
function CompileProgram(const AArguments: TStringArray;
  out AOutput: string): Boolean;
var
  Arguments: TStringArray;
  Target, Executable, ObjectDirectory: string;
  Lines: TStringList;
  J: Integer;
begin
  Arguments := Copy(AArguments);
  SetLength(Arguments, Length(Arguments) + 1);
  Arguments[High(Arguments) - 1] := '-iTP';
  Arguments[High(Arguments)] := '-iTO';
  if not RunCommand(FPCCompiler, FPCArguments(Arguments), Target, [poRunIdle]) then
    raise Exception.Create('Cannot determine compiler target: ' + Target);
  if Trim(Target) <> 'i386 win32' then
    Exit(RunCommand(FPCCompiler, FPCArguments(AArguments), AOutput, [poRunIdle]));

  ObjectDirectory := '';
  for J := 0 to High(AArguments) do
    if Copy(AArguments[J], 1, 3) = '-FU' then
      ObjectDirectory := Copy(AArguments[J], 4, MaxInt);
  if ObjectDirectory = '' then
    raise Exception.Create('Win32 build requires its compiler-owned unit directory');
  SetLength(Arguments, Length(Arguments) + 1);
  // The ordinary build suppresses informational output. Retain the linker's
  // output path here so config.cfg output overrides are finalized correctly.
  Arguments[High(Arguments) - 2] := '-vi';
  Arguments[High(Arguments) - 1] := '-Xm';
  Arguments[High(Arguments)] := AArguments[High(AArguments)];
  Result := RunCommand(FPCCompiler, FPCArguments(Arguments), AOutput, [poRunIdle]);
  if not Result then
    Exit;
  Executable := '';
  Lines := TStringList.Create;
  try
    Lines.Text := AOutput;
    for J := 0 to Lines.Count - 1 do
      if Copy(Lines[J], 1, 8) = 'Linking ' then
        Executable := Trim(Copy(Lines[J], 9, MaxInt));
    if Executable = '' then
      raise Exception.Create('Win32 build did not report its linked executable');
    FinalizeFPCExecutable(Executable, ChangeFileExt(Executable, '.map'), ObjectDirectory);
    AOutput := AOutput + LineEnding + 'SafeSEH verified: ' + Executable;
  except
    on E: Exception do
    begin
      if Executable <> '' then
        DeleteFile(Executable);
      AOutput := AOutput + LineEnding + 'SafeSEH failed: ' + E.Message;
      Result := False;
    end;
  end;
  Lines.Free;
end;

const
  DEVELOPMENT_SUFFIX = '-dev';

function TestUnitOutputDirectory(const ATestFile: string): string;
var
  RelativePath, SafePath: string;
begin
  RelativePath := ChangeFileExt(ATestFile, '');
  SafePath := StringReplace(RelativePath, '/', DirectorySeparator, [rfReplaceAll]);
  SafePath := StringReplace(SafePath, '\', DirectorySeparator, [rfReplaceAll]);
  Result := CompiledRootDirectory + DirectorySeparator +
    'tests' + DirectorySeparator + SafePath;
end;

function TargetUnitOutputDirectory(const ATarget: string): string;
begin
  Result := CompiledRootDirectory + DirectorySeparator +
    'targets' + DirectorySeparator + ATarget;
end;

{ The unit cache of ADirectory for this build's mode, the development one beside the production one. FPC does not
  recompile a unit for new options, so one cache for both would hand a development build production units, which have
  none of its checks. }
function UnitDirectoryOfMode(const ADirectory: string): string;
begin
  Result := ADirectory;
  if BuildMode <> bmProd then
    Result := Result + DEVELOPMENT_SUFFIX;
end;

function RemoveCompiledArtifacts(const ADirectory: string): Integer; forward;

const
  COMPILER_STAMP = 'compiler-identity.txt';
  { The command that compiled a unit directory's units, its driver and then its options, one per line, for the scripts
    that compile a program against them (scripts/engine/unit-fpc.sh) }
  COMPILER_COMMAND = 'compiler-command.txt';

var
  GCompilerIdentity: string = '';

{ The selected compiler's build identity and date (fpc -iWD, such as
  "3.3.1+7 2026/11/24"), read once. FPC writes the same unit version for
  every build of one release, so it reuses units another build of it made. }
function CompilerIdentity: string;
begin
  if GCompilerIdentity = '' then
  begin
    if not RunCommand(FPCCompiler, FPCArguments(['-iWD']), GCompilerIdentity, [poRunIdle]) then
      GCompilerIdentity := '';
    GCompilerIdentity := Trim(GCompilerIdentity);
    if GCompilerIdentity = '' then
      GCompilerIdentity := 'unknown';
  end;
  Result := GCompilerIdentity;
end;

{ Stamps are read and written while test-build workers start compilers. FPC's
  TProcess hands the child every open descriptor (it closes none, and the RTL
  opens files without O_CLOEXEC), and on Unix a TFileStream holds an flock on
  its descriptor, so a stamp open at that moment stays locked for the whole
  compile. TStrings.SaveToFile locks exclusively (fmCreate), which such a
  leaked descriptor of the same stamp refuses with EAGAIN; shared locks
  (fmShareDenyNone) never refuse one another. }
const
  STAMP_SHARE = fmShareDenyNone;

function ReadStamp(const APath: string): string;
var
  Stream: TFileStream;
  Stamp: TStringList;
begin
  Stamp := TStringList.Create;
  try
    Stream := TFileStream.Create(APath, fmOpenRead or STAMP_SHARE);
    try
      Stamp.LoadFromStream(Stream);
    finally
      Stream.Free;
    end;
    Result := Trim(Stamp.Text);
  finally
    Stamp.Free;
  end;
end;

procedure WriteStamp(const APath, AText: string);
var
  Stream: TFileStream;
  Stamp: TStringList;
begin
  Stamp := TStringList.Create;
  try
    Stamp.Text := AText;
    Stream := TFileStream.Create(APath, fmCreate or STAMP_SHARE);
    try
      Stamp.SaveToStream(Stream);
    finally
      Stream.Free;
    end;
  finally
    Stamp.Free;
  end;
end;

{ Creates ADirectory and its missing parents, or stops the build naming it. Another build.pas run can be making the
  same parents at that moment, as CI's compile-programs.py's runs, several at a time, do: SysUtils's
  ForceDirectories gives up at a parent the other run created first, so ADirectory was never made and the first file
  written into it failed to open (#3035). ForceHostDirectories takes a parent that now exists as made. }
procedure EnsureDirectory(const ADirectory: string);
begin
  if not ForceHostDirectories(ADirectory) then
  begin
    WriteLn(ErrOutput, 'Cannot create the directory ', ADirectory);
    Halt(1);
  end;
end;

{ Creates ADirectory when missing. A directory whose units another compiler
  build made, or that has no stamp, is emptied first: a switch between two
  builds of one FPC release (3.3.1+6 to 3.3.1+7) otherwise links the old
  build's objects, miscompiles and all. }
function EnsureUnitOutputDirectory(const ADirectory: string): string;
var
  StampPath, Previous, Command, Option: string;
begin
  EnsureDirectory(ADirectory);
  StampPath := IncludeTrailingPathDelimiter(ADirectory) + COMPILER_STAMP;
  Previous := '';
  if FileExists(StampPath) then
    Previous := ReadStamp(StampPath);
  if Previous <> CompilerIdentity then
  begin
    if RemoveCompiledArtifacts(ADirectory) > 0 then
      if Previous = '' then
        WriteLn('No compiler stamp in ', ADirectory, ': compiling its units again with ', CompilerIdentity)
      else
        WriteLn('Units in ', ADirectory, ' were made by FPC ', Previous, ': compiling them again with ',
          CompilerIdentity);
    WriteStamp(StampPath, CompilerIdentity);
  end;
  Command := FPCCompiler;
  for Option in FPCArguments([]) do
    Command := Command + LineEnding + Option;
  StampPath := IncludeTrailingPathDelimiter(ADirectory) + COMPILER_COMMAND;
  if not FileExists(StampPath) or (ReadStamp(StampPath) <> Command) then
    WriteStamp(StampPath, Command);
  Result := ADirectory;
end;

function HasStaleArtifactSignature(const AOutput: string): Boolean;
var
  LowerOutput: string;
begin
  LowerOutput := LowerCase(AOutput);
  Result :=
    (Pos('internal error', LowerOutput) > 0) or
    (Pos('compilation raised exception internally', LowerOutput) > 0) or
    (Pos('error while compiling resources', LowerOutput) > 0) or
    ((Pos('.reslst', LowerOutput) > 0) and
     ((Pos('cannot open', LowerOutput) > 0) or
      (Pos('not found', LowerOutput) > 0) or
      (Pos('no such file', LowerOutput) > 0)));
end;

{ Deletes the compiled state FPC leaves under ADirectory (units, objects,
  resources) and returns how many files it removed. Both scoped --clean and
  the stale-state retry pass one target or test program's unit directory. }
function RemoveCompiledArtifacts(const ADirectory: string): Integer;
var
  Files: TStringList;
  K: Integer;
begin
  Files := TStringList.Create;
  try
    AddFoundFiles(Files, ADirectory, '.ppu');
    AddFoundFiles(Files, ADirectory, '.o');
    AddFoundFiles(Files, ADirectory, '.or');
    AddFoundFiles(Files, ADirectory, '.res');
    AddFoundFiles(Files, ADirectory, '.reslst');

    for K := 0 to Files.Count - 1 do
      DeleteFile(Files[K]);

    Result := Files.Count;
  finally
    Files.Free;
  end;
end;

{ AFirst and ASecond both exist and hold the same bytes }
function SameFileContent(const AFirst, ASecond: string): Boolean;
var
  First, Second: TMemoryStream;
begin
  if not FileExists(AFirst) or not FileExists(ASecond) then
    Exit(False);
  First := TMemoryStream.Create;
  Second := TMemoryStream.Create;
  try
    First.LoadFromFile(AFirst);
    Second.LoadFromFile(ASecond);
    Result := (First.Size = Second.Size) and CompareMem(First.Memory, Second.Memory, First.Size);
  finally
    First.Free;
    Second.Free;
  end;
end;

{ Copies the compiled resources units link into AUnitDirectory, each one missing there or with other bytes: a unit FPC
  reuses from its .ppu finds its resource there, not beside its source. source/shared/*.res (the Windows manifest FileUtils links) always, and
  source/generated/*.res (the engine's data) when AWithEngineData. }
procedure CopyLinkedResources(const AUnitDirectory: string; const AWithEngineData: Boolean);
var
  Res: TStringList;
  Source, Target: TFileStream;
  K: Integer;
begin
  EnsureUnitOutputDirectory(AUnitDirectory);
  Res := TStringList.Create;
  try
    if AWithEngineData then
      AddFoundFiles(Res, 'source' + DirectorySeparator + 'generated', '.res');
    AddFoundFiles(Res, 'source' + DirectorySeparator + 'shared', '.res');
    for K := 0 to Res.Count - 1 do
      if not SameFileContent(Res[K], AUnitDirectory + DirectorySeparator + ExtractFileName(Res[K])) then
      begin
        Source := TFileStream.Create(Res[K], fmOpenRead or fmShareDenyWrite);
        try
          Target := TFileStream.Create(AUnitDirectory + DirectorySeparator + ExtractFileName(Res[K]), fmCreate);
          try
            Target.CopyFrom(Source, 0);
          finally
            Target.Free;
          end;
        finally
          Source.Free;
        end;
      end;
  finally
    Res.Free;
  end;
end;

{ Runs fpc for ASource into AUnitOutputDirectory. When it fails with a
  stale-compiled-state symptom, wipes that one unit directory and runs the
  compile once more, as --clean would for it. A failure without such a symptom
  (an ordinary compile error) is returned as is, and the retry is never
  repeated: AOutput holds the output of the last run. ALabel names the thing
  being built in the message. }
function CompileWithStaleRetry(const ASource, AUnitOutputDirectory,
  ALabel: string; out AOutput: string): Boolean;
begin
  CopyLinkedResources(AUnitOutputDirectory, False);
  Result := CompileProgram(FPCArgs(ASource,
    EnsureUnitOutputDirectory(AUnitOutputDirectory)), AOutput);
  if Result or not HasStaleArtifactSignature(AOutput) then
    Exit;

  WriteLn('FPC reported a stale-state error for ', ALabel,
    '; retrying once from a clean unit directory. The first attempt:');
  { what the first attempt said: a retry that fails as well shows only its own output }
  WriteLn(AOutput);
  RemoveCompiledArtifacts(AUnitOutputDirectory);
  CopyLinkedResources(AUnitOutputDirectory, False);
  Result := CompileProgram(FPCArgs(ASource,
    EnsureUnitOutputDirectory(AUnitOutputDirectory)), AOutput);
end;

procedure PrintBuildFailureAndExit(const AOutput, AFailureMessage: string);
begin
  WriteLn(AOutput);
  if HasStaleArtifactSignature(AOutput) then
  begin
    WriteLn('');
    WriteLn('Hint: this looked like stale FPC build state, but the build ' +
      'already retried once from a clean unit directory and failed again.');
    WriteLn('Diagnose the reported source line.');
    WriteLn('');
  end;
  WriteLn(AFailureMessage);
  Halt(1);
end;

{ ---- Engine ---- }

function GocciaGeneratedDirectory: string;
begin
  Result := 'build' + DirectorySeparator + 'engine' + DirectorySeparator + 'gen';
end;

{ Writes AText to AFile unless it already holds it; True when it changed. It goes through ReplaceGeneratedFile:
  several build.pas runs at once (CI's compile-programs.py) can write the same generated file while another one's
  compiler reads it }
function WriteIfChanged(const AFile, AText: string): Boolean;
var
  Old: TStringList;
  Lines: TStringList;
begin
  Result := True;
  if FileExists(AFile) then
  begin
    Old := TStringList.Create;
    try
      Old.LoadFromFile(AFile);
      Result := Old.Text <> AText;
    finally
      Old.Free;
    end;
  end;
  if not Result then
    Exit;
  Lines := TStringList.Create;
  try
    Lines.Text := AText;
    ReplaceGeneratedFile(AFile, Lines.Text);
  finally
    Lines.Free;
  end;
end;

{ The test262 corrections (scripts/test262-patches/*.patch, in name order) as TEST262_CORRECTIONS, the
  Goccia.Test262.Corrections records GocciaTest262Runner applies to its suite, and TEST262_CORRECTION_COUNT. Each patch
  is base64-encoded, so its bytes reach git exactly as they are in the file, CR included. With no patch the array keeps
  one empty record, since a Pascal array cannot be empty, and the count is 0. Only the runner reads it, so only the
  builds that compile it and the generate and listingscan targets write it. }
procedure GenerateTest262Corrections;
const
  PATCH_DIRECTORY = 'scripts/test262-patches';
  ENCODED_LINE_LENGTH = 96;
var
  Names: TStringList;
  Search: TSearchRec;
  Text: TStringList;
  K, Offset: Integer;
  Bytes: TBytes;
  Raw: RawByteString;
  Encoded, Entry: string;
begin
  EnsureDirectory(GocciaGeneratedDirectory);
  Names := TStringList.Create;
  Text := TStringList.Create;
  try
    Names.Sorted := True;
    Names.CaseSensitive := True;
    if FindFirst(PATCH_DIRECTORY + DirectorySeparator + '*.patch', faAnyFile and not faDirectory, Search) = 0 then
    try
      repeat
        Names.Add(Search.Name);
      until FindNext(Search) <> 0;
    finally
      FindClose(Search);
    end;
    Text.Add('{ generated by build.pas from ' + PATCH_DIRECTORY + ' }');
    Text.Add('const');
    Text.Add('  TEST262_CORRECTION_COUNT = ' + IntToStr(Names.Count) + ';');
    if Names.Count = 0 then
      Text.Add('  TEST262_CORRECTIONS: array[0..0] of TTest262Correction = ((Name: ''''; EncodedPatch: ''''));')
    else
      Text.Add('  TEST262_CORRECTIONS: array[0..' + IntToStr(Names.Count - 1) + '] of TTest262Correction = (');
    for K := 0 to Names.Count - 1 do
    begin
      Bytes := ReadFileBytes(PATCH_DIRECTORY + '/' + Names[K]);
      SetLength(Raw, Length(Bytes));
      if Length(Bytes) > 0 then
        Move(Bytes[0], Raw[1], Length(Bytes));
      Encoded := EncodeStringBase64(Raw);
      Text.Add('    (Name: ''' + StringReplace(Names[K], '''', '''''', [rfReplaceAll]) + '''; EncodedPatch:');
      Offset := 1;
      repeat
        Entry := '      ''' + Copy(Encoded, Offset, ENCODED_LINE_LENGTH) + '''';
        Inc(Offset, ENCODED_LINE_LENGTH);
        if Offset <= Length(Encoded) then
          Text.Add(Entry + ' +')
        else if K < Names.Count - 1 then
          Text.Add(Entry + '),')
        else
          Text.Add(Entry + '));');
      until Offset > Length(Encoded);
    end;
    WriteIfChanged(GocciaGeneratedDirectory + DirectorySeparator + 'Goccia.Test262Corrections.inc', Text.Text);
  finally
    Text.Free;
    Names.Free;
  end;
end;

{ each JS prelude, UTF-8 text, as a Pascal UnicodeString constant, one line each (PreludeConstant). A prelude
  that is not UTF-8 stops the build with its file, line and column, in FPC's own error form and on standard error,
  so that neither a filter of the build's output for errors nor one of standard output hides it. }
procedure GenerateEnginePreludes;
var
  K: Integer;
  Path: string;
  Body: UnicodeString;
  Problem: TPreludeTextProblem;
  Text: TStringList;
begin
  EnsureDirectory(GocciaGeneratedDirectory);
  { scripts/engine/build.sh wrote the version include here, ahead of the one build.pas writes into source/units }
  DeleteFile(GocciaGeneratedDirectory + DirectorySeparator + 'Goccia.Version.Generated.inc');
  for K := 0 to High(GOCCIA_PRELUDES) do
  begin
    Path := 'source/engine/prelude/' + GOCCIA_PRELUDES[K, 0];
    if not PreludeConstantBody(ReadFileBytes(Path), Body, Problem) then
    begin
      WriteLn(ErrOutput, Path, '(', Problem.Line, ',', Problem.Column, ') Error: ', Problem.Message);
      Halt(1);
    end;
    Text := TStringList.Create;
    try
      Text.Add('{ generated by build.pas from ' + GOCCIA_PRELUDES[K, 0] + ' }');
      Text.Add('const');
      Text.Add('  ' + GOCCIA_PRELUDES[K, 2] + ' =');
      Text.Add(Body + ';');
      WriteIfChanged(GocciaGeneratedDirectory + DirectorySeparator + GOCCIA_PRELUDES[K, 1], Text.Text);
    finally
      Text.Free;
    end;
  end;
end;

{ '-' and the variant's name for a GOCCIA_VARIANT build (BuildEngineProgram), '' otherwise. A variant has its own unit
  directories, prelude snapshot and snapshot file, so it can build while the plain build of the same program runs, as
  CI's compile-programs.py does (#3027). }
function GocciaVariantSuffix: string;
begin
  Result := LowerCase(LocaleEnvironmentVariable('GOCCIA_VARIANT'));
  if Result <> '' then
    Result := '-' + Result;
end;

{ Each engine program's own prelude snapshot: a program that installs the host's preludes (the apps) compiles more of
  them than the bare engine (goccia), so they cannot share one }
function GocciaSnapshotDirectory(const ATarget: string): string;
begin
  Result := 'build' + DirectorySeparator + 'engine' + DirectorySeparator + 'snapshot-' + ATarget + GocciaVariantSuffix;
end;

{ an empty snapshot until the program has made one }
procedure EnsureEngineSnapshot(const ATarget: string);
begin
  EnsureDirectory(GocciaSnapshotDirectory(ATarget));
  if not FileExists(GocciaSnapshotDirectory(ATarget) + DirectorySeparator + 'Goccia.PreludeSnapshot.inc') then
    WriteIfChanged(GocciaSnapshotDirectory(ATarget) + DirectorySeparator + 'Goccia.PreludeSnapshot.inc',
      'const' + LineEnding + '  GocciaPreludeSnapshotSize = 0;' + LineEnding +
      '  GocciaPreludeSnapshot: array[0..0] of Byte = (0);' + LineEnding);
end;

{ The compiler arguments of an engine program. The engine always compiles optimized: its code
  is not written for the dev build's range, overflow and assertion checks. A
  dev build keeps line information instead of stripping it. }
{ FPC_TARGET_CPU and FPC_TARGET_OS name another platform than the one build.pas runs on: an engine program is then
  built for the host first, to make its prelude snapshot (which does not depend on the platform), then for the
  target with it }
function GocciaCrossBuild: Boolean;
var
  Cpu, OS: string;
begin
  Cpu := LowerCase(LocaleEnvironmentVariable('FPC_TARGET_CPU'));
  OS := LowerCase(LocaleEnvironmentVariable('FPC_TARGET_OS'));
  Result := ((Cpu <> '') and (Cpu <> LowerCase({$I %FPCTARGETCPU%}))) or
    ((OS <> '') and (OS <> LowerCase({$I %FPCTARGETOS%})));
end;

{ AOutput with .exe when the build (the host's when AHost) makes a Windows executable }
function GocciaExecutable(const AOutput: string; AHost: Boolean): string;
var
  OS: string;
begin
  OS := LowerCase(LocaleEnvironmentVariable('FPC_TARGET_OS'));
  if AHost or (OS = '') then
    OS := LowerCase({$I %FPCTARGETOS%});
  Result := AOutput;
  if ((OS = 'win32') or (OS = 'win64')) and (ExtractFileExt(Result) = '') then
    Result := Result + '.exe';
end;

{ AHost: the host build of a cross build (no target options, no GOCCIA_FPC_FLAGS) }
function GocciaArgs(const ASource, AUnitDirectory, AOutput, ATarget: string; AHost: Boolean = False): TStringArray;
var
  Args: TStringList;
  Extra, Word, Cpu: string;
  J: Integer;
  WasmOptRequired: Boolean;
begin
  Args := TStringList.Create;
  try
    if not AHost then
    begin
      if LocaleEnvironmentVariable('FPC_TARGET_CPU') <> '' then
        Args.Add('-P' + LocaleEnvironmentVariable('FPC_TARGET_CPU'));
      if LocaleEnvironmentVariable('FPC_TARGET_OS') <> '' then
        Args.Add('-T' + LocaleEnvironmentVariable('FPC_TARGET_OS'));
      if LinksWithWasmLd then
      begin
        Args.Add('-Xe');
        Args.Add('-CTwasmexceptions');
      end;
    end;
    { i386 (win32): -O1. FPC 3.3.1's -O3 and -O4 address an inlined field read through a register they never
      loaded in Goccia.VM's iterator step (an access violation on every typed array iteration), and with -O2 a
      describe.each inside a describe throws a TypeError that -O1 does not (the miscompile not yet isolated) }
    Cpu := LowerCase(LocaleEnvironmentVariable('FPC_TARGET_CPU'));
    if AHost or (Cpu = '') then
      Cpu := LowerCase({$I %FPCTARGETCPU%});
    if Cpu = 'i386' then
      Args.Add('-O1')
    else
      Args.Add('-O4');
    Args.Add('-OoNOFASTMATH');
    Args.Add('-dPRODUCTION');
    if BuildMode = bmProd then
    begin
      Args.Add('-Xs');
      if LinksWithWasmLd(AHost) then
      begin
        { Compact relocations and linker-level optimizations shrink raw and brotli
          module size even when wasm-opt is absent. Keep target_features when
          wasm-opt will run so Binaryen auto-detects the exact feature set
          emitted by FPC and ICU4C, then strips the section afterward. }
        Args.Add('-k--compress-relocations');
        Args.Add('-k-O2');
        if (ResolveWasmOptPath(WasmOptRequired) <> '') or WasmOptRequired then
          Args.Add('-k--keep-section=target_features');
      end;
    end
    else if LinksWithWasmLd(AHost) then
      Args.Add('-Xs-')
    else
      Args.Add('-gl');
    Args.Add('-Fusource/engine');
    Args.Add('-Fusource/units');
    Args.Add('-Fusource/shared');
    Args.Add('-Fusource/generated');
    Args.Add('-Fusource/app');
    Args.Add('-Fi' + GocciaSnapshotDirectory(ATarget));
    Args.Add('-Fi' + GocciaGeneratedDirectory);
    Args.Add('-Fisource/engine');
    Args.Add('-Fisource/units');
    Args.Add('-Fisource/shared');
    Args.Add('-Fisource/generated');
    Args.Add('-Fisource/app');
    Args.Add('-Fisource');
    Args.Add('-FU' + AUnitDirectory);
    Args.Add('-o' + AOutput);
    if not AHost and (WasmICUDirectory <> '') then
    begin
      Args.Add('-dGOCCIA_STATIC_ICU');
      Args.Add('-Fl' + WasmICUDirectory + DirectorySeparator + 'lib');
    end;
    Args.Add('-vw-n-h-i-l-d-u-t-p-c-x-');
    { the target's library options (CI's link libraries and SDK paths) and a variant's own flags, space-separated:
      after the defaults, so that an -O- or -g of its own replaces theirs (FPC takes an option's last value) }
    if not AHost then
    begin
      Extra := LocaleEnvironmentVariable('GOCCIA_FPC_FLAGS') + ' ';
      Word := '';
      for J := 1 to Length(Extra) do
        if Extra[J] = ' ' then
        begin
          if Word <> '' then
            Args.Add(Word);
          Word := '';
        end
        else
          Word := Word + Extra[J];
    end;
    Args.Add(ASource);
    SetLength(Result, Args.Count);
    for J := 0 to Args.Count - 1 do
      Result[J] := Args[J];
  finally
    Args.Free;
  end;
end;

{ As CompileWithStaleRetry, with an engine program's arguments }
function CompileEngineProgram(const ASource, AUnitDirectory, AOutput, ALabel: string;
  out AOutputText: string; AHost: Boolean = False): Boolean;
begin
  CopyLinkedResources(AUnitDirectory, True);
  Result := CompileProgram(GocciaArgs(ASource, AUnitDirectory, AOutput, ALabel, AHost), AOutputText);
  if Result or not HasStaleArtifactSignature(AOutputText) then
    Exit;
  WriteLn('FPC reported a stale-state error for ', ALabel, '; retrying once from a clean unit directory. The first attempt:');
  { what the first attempt said: a retry that fails as well shows only its own output }
  WriteLn(AOutputText);
  RemoveCompiledArtifacts(AUnitDirectory);
  CopyLinkedResources(AUnitDirectory, True);
  Result := CompileProgram(GocciaArgs(ASource, AUnitDirectory, AOutput, ALabel, AHost), AOutputText);
end;

{ The little-endian 32-bit integer at AAt in ABytes }
function LittleEndianInt32(const ABytes: array of Byte; const AAt: Int64): Int64;
begin
  Result := Int32(LongWord(ABytes[AAt]) or (LongWord(ABytes[AAt + 1]) shl 8) or (LongWord(ABytes[AAt + 2]) shl 16) or
    (LongWord(ABytes[AAt + 3]) shl 24));
end;

{ True when ABytes, a prelude snapshot, has an entry named AName, an ASCII name. Goccia.Snapshot writes a 32-bit magic
  number, then for each entry its name (a 32-bit count of UTF-16 code units and those units), a 64-bit source hash, a
  32-bit length and that many bytes of compiled prelude }
function SnapshotHasEntry(const ABytes: array of Byte; const AName: string): Boolean;
var
  P, NameLength, BodyLength, I: Int64;
  Matches: Boolean;
begin
  Result := False;
  P := 4;
  while P + 4 <= Length(ABytes) do
  begin
    NameLength := LittleEndianInt32(ABytes, P);
    Inc(P, 4);
    if (NameLength < 0) or (P + 2 * NameLength + 12 > Length(ABytes)) then
      Exit;
    Matches := NameLength = Length(AName);
    I := 0;
    while Matches and (I < NameLength) do
    begin
      Matches := (ABytes[P + 2 * I] = Ord(AName[I + 1])) and (ABytes[P + 2 * I + 1] = 0);
      Inc(I);
    end;
    if Matches then
      Exit(True);
    Inc(P, 2 * NameLength + 8);
    BodyLength := LittleEndianInt32(ABytes, P);
    Inc(P, 4);
    if BodyLength < 0 then
      Exit;
    Inc(P, BodyLength);
  end;
end;

{ Gives AProc the caller's environment without the variables ALeaveOut names (in upper case; a name is compared
  without regard to case, as Windows reads it). GetEnvironmentString counts from 1: index 0 answers the first entry
  again and a loop to Count - 1 never reaches the last. }
procedure AddCallerEnvironment(const AProc: TProcess; const ALeaveOut: array of string);
var
  Entry, Name: string;
  K, J: Integer;
  LeftOut: Boolean;
begin
  for K := 1 to GetEnvironmentVariableCount do
  begin
    {$IFDEF UNIX}
    Entry := TextFromLocaleBytes(RawByteString(GetEnvironmentString(K)));
    {$ELSE}
    Entry := GetEnvironmentString(K);
    {$ENDIF}
    Name := UpperCase(Copy(Entry, 1, Pos('=', Entry) - 1));
    LeftOut := False;
    for J := Low(ALeaveOut) to High(ALeaveOut) do
      if Name = ALeaveOut[J] then
        LeftOut := True;
    if not LeftOut then
      AProc.Environment.Add(Entry);
  end;
end;

const
  { the preludes that not every host uses, whose missing entry would show only as a slower start }
  RUNNER_SNAPSHOT_PRELUDES: array[0..1] of string = ('<goccia:sandbox>', '<goccia:vitest>');

{ Runs the stage-1 engine to snapshot its compiled preludes (Goccia.Snapshot) into Goccia.PreludeSnapshot.inc; True when
  the snapshot changed, so the engine is compiled again with it }
function SnapshotEnginePreludes(const AExecutable, ATarget: string): Boolean;
var
  Proc: TProcess;
  Snap, Empty, Required: string;
  F: TFileStream;
  Bytes: array of Byte;
  Text: TStringBuilder;
  K: Integer;
begin
  { each program's own file: CI's compile-programs.py builds several programs of one variant at once }
  Snap := 'build' + DirectorySeparator + 'engine' + DirectorySeparator + 'snap-' + ATarget + GocciaVariantSuffix + '.bin';
  Empty := 'build' + DirectorySeparator + 'engine' + DirectorySeparator + 'snap-empty.js';
  WriteIfChanged(Empty, 'const x = 0;' + LineEnding);
  { the benchmark runner fails a file without benchmarks: its run measures one, as briefly as the settings allow }
  if ATarget = 'benchmarkrunner' then
  begin
    Empty := 'build' + DirectorySeparator + 'engine' + DirectorySeparator + 'snap-bench.js';
    WriteIfChanged(Empty, 'import { bench } from "goccia:microbench";' + LineEnding +
      'bench("snapshot", () => 0);' + LineEnding);
  end;
  Proc := TChildProcess.Create(nil);
  try
    Proc.Executable := AExecutable;
    { with the sandbox on, the snapshot records <goccia:sandbox> beside the other host preludes (#2860) }
    if ATarget = 'runner' then
      Proc.Parameters.Add('--sandbox');
    { the bundler writes the compiled file: each variant its own, as a build of another variant runs beside it }
    if ATarget = 'bundler' then
      Proc.Parameters.Add('--output=build' + DirectorySeparator + 'engine' + DirectorySeparator + 'snap-empty' +
        GocciaVariantSuffix + '.gbc');
    Proc.Parameters.Add(Empty);
    AddCallerEnvironment(Proc, []);
    Proc.Environment.Add('GOCCIA_SNAPSHOT_OUT=' + Snap);
    if ATarget = 'benchmarkrunner' then
    begin
      Proc.Parameters.Add('--no-progress');
      Proc.Environment.Add('GOCCIA_BENCH_WARMUP=1');
      Proc.Environment.Add('GOCCIA_BENCH_CALIBRATION_MS=1');
      Proc.Environment.Add('GOCCIA_BENCH_ROUNDS=1');
    end;
    Proc.Environment.Add('GOCCIA_NO_SNAPSHOT=1');
    Proc.Options := [poWaitOnExit];
    Proc.Execute;
    if Proc.ExitStatus <> 0 then
    begin
      WriteLn('The prelude snapshot run failed (exit ', Proc.ExitStatus, ')');
      Halt(1);
    end;
  finally
    Proc.Free;
  end;
  F := TFileStream.Create(Snap, fmOpenRead);
  try
    SetLength(Bytes, F.Size);
    if F.Size > 0 then
      F.ReadBuffer(Bytes[0], F.Size);
  finally
    F.Free;
  end;
  { the runner's snapshot run has the sandbox on so that it records <goccia:sandbox>, and every standard host calls
    <goccia:vitest>: an engine compiles a prelude without an entry from source (#2860) }
  if ATarget = 'runner' then
    for Required in RUNNER_SNAPSHOT_PRELUDES do
      if not SnapshotHasEntry(Bytes, Required) then
      begin
        WriteLn('The prelude snapshot of the runner holds no ', Required, ' entry');
        Halt(1);
      end;
  Text := TStringBuilder.Create;
  try
    Text.Append('{ generated by build.pas from GOCCIA_SNAPSHOT_OUT: compiled JS preludes (see Goccia.Snapshot) }' + LineEnding);
    Text.Append('const' + LineEnding);
    Text.Append('  GocciaPreludeSnapshotSize = ' + IntToStr(Length(Bytes)) + ';' + LineEnding);
    Text.Append('  GocciaPreludeSnapshot: array[0..' + IntToStr(Length(Bytes) - 1) + '] of Byte = (' + LineEnding + '    ');
    for K := 0 to High(Bytes) do
    begin
      if K > 0 then
      begin
        Text.Append(',');
        if K mod 32 = 0 then
          Text.Append(LineEnding + '    ');
      end;
      Text.Append(IntToStr(Bytes[K]));
    end;
    Text.Append(');' + LineEnding);
    Result := WriteIfChanged(GocciaSnapshotDirectory(ATarget) + DirectorySeparator + 'Goccia.PreludeSnapshot.inc',
      Text.ToString);
  finally
    Text.Free;
  end;
end;

{ Linux x86-64: the native-TLS relocation check (scripts/engine/tlsscan.py), when python3 and binutils are there }
procedure CheckEngineThreadVarRelocations(const AUnitDirectory: string);
var
  Objects: TStringList;
  Args: array of string;
  Output: string;
  K: Integer;
begin
  {$IF defined(LINUX) and defined(CPUX86_64)}
  Objects := TStringList.Create;
  try
    AddFoundFiles(Objects, AUnitDirectory, '.o');
    SetLength(Args, Objects.Count + 1);
    Args[0] := 'scripts/engine/tlsscan.py';
    for K := 0 to Objects.Count - 1 do
      Args[K + 1] := Objects[K];
    if not RunCommand('python3', Args, Output) then
    begin
      WriteLn('Skipping the threadvar relocation check: python3 or binutils is missing');
      Exit;
    end;
    if Pos('total 0' + LineEnding, Output) <> 0 then
      WriteLn('Threadvar relocations: none broken')
    else
    begin
      WriteLn('Broken threadvar relocations:');
      WriteLn(Output);
      Halt(1);
    end;
  finally
    Objects.Free;
  end;
  {$ENDIF}
end;

function FileByteSize(const APath: string): Int64;
var
  Stream: TFileStream;
begin
  Result := 0;
  if not FileExists(APath) then
    Exit;
  Stream := TFileStream.Create(APath, fmOpenRead or fmShareDenyNone);
  try
    Result := Stream.Size;
  finally
    Stream.Free;
  end;
end;

{ Runs Binaryen wasm-opt on a linked --prod wasm32-wasip1 module (ADR 0256).
  --one-caller-inline-max-function-size=100 is required: Binaryen's default (-1)
  inlines the single-caller interpreter FastLoop into Execute, creating a ~179 KB
  function that regresses AWFY ~1.83x under V8 TurboFan. --strip-target-features
  removes the target_features section that wasm-ld kept so wasm-opt auto-detects
  the exact WebAssembly feature set emitted by FPC and ICU4C. }
procedure OptimizeWasmModule(const AModulePath: string);
var
  WasmOptPath, TempOutput, OutputText: string;
  Required: Boolean;
  BeforeBytes, AfterBytes: Int64;
begin
  WasmOptPath := ResolveWasmOptPath(Required);
  if WasmOptPath = '' then
  begin
    if Required then
    begin
      if FileExists(AModulePath) then
        DeleteFile(AModulePath);
      WriteLn('GOCCIA_WASM_OPT requires wasm-opt, but it was not found');
      Halt(1);
    end;
    if Trim(LocaleEnvironmentVariable('GOCCIA_WASM_OPT')) <> '0' then
      WriteLn('wasm-opt not found on PATH; skipping Binaryen post-link optimization');
    Exit;
  end;
  BeforeBytes := FileByteSize(AModulePath);
  TempOutput := AModulePath + '.wasm-opt.tmp';
  if FileExists(TempOutput) then
    DeleteFile(TempOutput);
  if not RunCommand(WasmOptPath, [
    '-O3',
    '--one-caller-inline-max-function-size=100',
    '--strip-target-features',
    AModulePath,
    '-o', TempOutput
  ], OutputText, [poRunIdle, poStderrToOutPut]) then
  begin
    if FileExists(TempOutput) then
      DeleteFile(TempOutput);
    if FileExists(AModulePath) then
      DeleteFile(AModulePath);
    if Trim(OutputText) <> '' then
      WriteLn(OutputText);
    WriteLn('wasm-opt failed for ', AModulePath);
    Halt(1);
  end;
  if not RenameFile(TempOutput, AModulePath) then
  begin
    if FileExists(AModulePath) then
      DeleteFile(AModulePath);
    if not RenameFile(TempOutput, AModulePath) then
    begin
      if FileExists(TempOutput) then
        DeleteFile(TempOutput);
      WriteLn('Failed to replace ', AModulePath, ' with wasm-opt output');
      Halt(1);
    end;
  end;
  AfterBytes := FileByteSize(AModulePath);
  WriteLn('Optimized ', AModulePath, ' with wasm-opt (', BeforeBytes, ' -> ', AfterBytes, ' bytes)');
end;

{ Builds ASource as an engine program: the preludes generated, stage 1 compiled, its compiled preludes snapshot, and
  the program compiled again when the snapshot changed. A cross build (GocciaCrossBuild) makes the snapshot with a
  host build of the program (build/engine/host), then compiles the target once with it. }
{ GOCCIA_VARIANT names a variant build of a program, such as fuzz.yml's AFL-instrumented or heaptrc harness: it goes
  to AOutput followed by the name (build/GocciaFuzzHarnessAfl) and compiles in a unit cache of its own, since FPC
  does not recompile a unit for new options; GOCCIA_FPC_FLAGS carries its compiler options }
procedure BuildEngineProgram(const ASource, ATarget, AOutput: string);
var
  UnitDir, Output, HostOutput, TargetOutput, Variant, Program_, WasmOptPath: string;
  WasmOptRequired: Boolean;
begin
  Variant := LocaleEnvironmentVariable('GOCCIA_VARIANT');
  Program_ := AOutput + Variant;
  WriteLn('');
  WriteLn('Building ', Program_, '...');
  if LinksWithWasmLd(False) and (BuildMode = bmProd) then
  begin
    WasmOptPath := ResolveWasmOptPath(WasmOptRequired);
    if WasmOptRequired and (WasmOptPath = '') then
    begin
      WriteLn('GOCCIA_WASM_OPT requires wasm-opt, but it was not found');
      Halt(1);
    end;
  end;
  GenerateEnginePreludes;
  EnsureEngineSnapshot(ATarget);
  UnitDir := UnitDirectoryOfMode(TargetUnitOutputDirectory(ATarget)) + GocciaVariantSuffix;
  { ICU linked in or not changes what ICU.pas compiles to, and FPC does not recompile a unit for a new define }
  if WasmICUDirectory <> '' then
  begin
    if not FileExists(WasmICUDirectory + DirectorySeparator + 'lib' + DirectorySeparator + 'libicuuc.a') then
    begin
      WriteLn('GOCCIA_WASM_ICU names ', WasmICUDirectory, ', which holds no build of ICU: ',
        'run scripts/build-wasm-icu.sh ', WasmICUDirectory);
      Halt(1);
    end;
    WriteLn('Linking ICU from ', WasmICUDirectory);
    UnitDir := UnitDir + '-icu';
  end;
  if GocciaCrossBuild then
  begin
    EnsureDirectory('build' + DirectorySeparator + 'engine' + DirectorySeparator + 'host');
    HostOutput := GocciaExecutable('build' + DirectorySeparator + 'engine' + DirectorySeparator + 'host' +
      DirectorySeparator + ExtractFileName(Program_), True);
    if not CompileEngineProgram(ASource, UnitDir + '-host', HostOutput, ATarget, Output, True) then
      PrintBuildFailureAndExit(Output, HostOutput + ' build failed');
    SnapshotEnginePreludes(HostOutput, ATarget);
    { the target's own unit cache: units compiled for another platform }
    UnitDir := UnitDir + '-' + LowerCase(LocaleEnvironmentVariable('FPC_TARGET_CPU')) + '-' +
      LowerCase(LocaleEnvironmentVariable('FPC_TARGET_OS'));
    TargetOutput := GocciaExecutable(Program_, False);
    if not CompileEngineProgram(ASource, UnitDir, TargetOutput, ATarget, Output) then
      PrintBuildFailureAndExit(Output, TargetOutput + ' build failed');
    if LinksWithWasmLd(False) and (BuildMode = bmProd) then
      OptimizeWasmModule(TargetOutput);
    WriteLn(TargetOutput, ' built successfully');
    Exit;
  end;
  { -o takes the name as it is: Windows starts no program without its .exe }
  Program_ := GocciaExecutable(Program_, False);
  if not CompileEngineProgram(ASource, UnitDir, Program_, ATarget, Output) then
  begin
    { a broken threadvar reference can be why the link failed (ld refuses a TLS mismatch): named first }
    CheckEngineThreadVarRelocations(UnitDir);
    PrintBuildFailureAndExit(Output, Program_ + ' build failed');
  end;
  CheckEngineThreadVarRelocations(UnitDir);
  if SnapshotEnginePreludes(Program_, ATarget) then
  begin
    WriteLn('Prelude snapshot changed: compiling again with it');
    DeleteFile(UnitDir + DirectorySeparator + 'Goccia.Snapshot.ppu');
    DeleteFile(UnitDir + DirectorySeparator + 'Goccia.Snapshot.o');
    if not CompileEngineProgram(ASource, UnitDir, Program_, ATarget, Output) then
    begin
      CheckEngineThreadVarRelocations(UnitDir);
      PrintBuildFailureAndExit(Output, Program_ + ' build failed');
    end;
    CheckEngineThreadVarRelocations(UnitDir);
  end;
  WriteLn(Program_, ' built successfully');
end;

{ How to build with the build toolchain.lock pins, for a build that runs another compiler: on Linux and macOS build.pas
  runs it once it is installed; elsewhere it runs the fpc on PATH, which fpc-toolchain selects }
function PinnedBuildHint: string;
begin
  if ToolchainRoot <> '' then
    Result := 'install it with fpc-toolchain''s install.sh --lock ' + TOOLCHAIN_LOCK_FILE +
      ' and build.pas uses it (docs/build-system.md, Prerequisites)'
  else
    Result := 'select it with fpc-toolchain: build.pas finds it by itself only on Linux and macOS';
end;

{ Names the compiler the build runs and, when it is the fpc on PATH and not the build toolchain.lock pins, how to get
  that build. It also chooses the compiler before any test-build worker starts one. }
procedure PrintCompiler;
var
  Pinned, Identity: string;
begin
  Identity := CompilerIdentity;
  WriteLn('Compiler: FPC ', Identity, ' (', FPCCompiler, ')');
  Pinned := LockedIdentity(TOOLCHAIN_LOCK_FILE);
  if (Pinned <> '') and (FPCCompiler = 'fpc') and (Copy(Identity, 1, Length(Pinned) + 1) <> Pinned + ' ') then
    if ToolchainRoot <> '' then
      WriteLn(TOOLCHAIN_LOCK_FILE, ' pins FPC ', Pinned, ', which is not installed in ', ToolchainRoot,
        ', so the fpc on PATH builds; to build with the pinned build, ', PinnedBuildHint)
    else
      WriteLn(TOOLCHAIN_LOCK_FILE, ' pins FPC ', Pinned, '; to build with it, ', PinnedBuildHint);
  WriteLn('');
end;

{ native-TLS threadvars and the code generator fixes the engine needs are in fpc-toolchain's 3.3.1 builds }
procedure CheckEngineCompiler;
var
  Version, Pinned: string;
begin
  if not RunCommand(FPCCompiler, FPCArguments(['-iV']), Version) or (CompareStr(Trim(Version), '3.3.1') < 0) then
  begin
    Pinned := LockedIdentity(TOOLCHAIN_LOCK_FILE);
    if Pinned <> '' then
    begin
      WriteLn('The engine needs FPC 3.3.1 from fpc-toolchain (build 3.3.1+5 or later; ', TOOLCHAIN_LOCK_FILE, ' pins ',
        Pinned, '); found ', Trim(Version));
      WriteLn('To build with the pinned build, ', PinnedBuildHint);
    end
    else
      WriteLn('The engine needs FPC 3.3.1 from fpc-toolchain (build 3.3.1+5 or later); found ', Trim(Version));
    Halt(1);
  end;
end;

procedure BuildEngine;
begin
  CheckEngineCompiler;
  EnsureDirectory('build' + DirectorySeparator + 'engine');
  BuildEngineProgram('source/engine/goccia.dpr', 'engine', 'build' + DirectorySeparator + 'engine' + DirectorySeparator + 'goccia');
end;

procedure BuildRunner;
begin
  CheckEngineCompiler;
  BuildEngineProgram('source/app/GocciaRunner.dpr', 'runner', 'build' + DirectorySeparator + 'GocciaRunner');
end;

procedure BuildTestRunner;
begin
  CheckEngineCompiler;
  BuildEngineProgram('source/app/GocciaTestRunner.dpr', 'testrunner', 'build' + DirectorySeparator + 'GocciaTestRunner');
end;

procedure BuildREPL;
begin
  CheckEngineCompiler;
  BuildEngineProgram('source/app/GocciaREPL.dpr', 'repl', 'build' + DirectorySeparator + 'GocciaREPL');
end;

procedure BuildBenchmarkRunner;
begin
  CheckEngineCompiler;
  BuildEngineProgram('source/app/GocciaBenchmarkRunner.dpr', 'benchmarkrunner', 'build' + DirectorySeparator + 'GocciaBenchmarkRunner');
end;

procedure BuildGocciaBundler;
begin
  CheckEngineCompiler;
  BuildEngineProgram('source/app/GocciaBundler.dpr', 'bundler', 'build' + DirectorySeparator + 'GocciaBundler');
end;

procedure BuildTest262Runner;
begin
  CheckEngineCompiler;
  GenerateTest262Corrections;
  BuildEngineProgram('source/app/GocciaTest262Runner.dpr', 'test262runner', 'build' + DirectorySeparator + 'GocciaTest262Runner');
end;

procedure BuildFuzzHarness;
begin
  CheckEngineCompiler;
  BuildEngineProgram('source/app/GocciaFuzzHarness.dpr', 'fuzzharness', 'build' + DirectorySeparator + 'GocciaFuzzHarness');
end;

procedure BuildScriptLoaderBare;
begin
  CheckEngineCompiler;
  BuildEngineProgram('source/app/GocciaScriptLoaderBare.dpr', 'loaderbare', 'build' + DirectorySeparator + 'GocciaScriptLoaderBare');
end;

{ generate: writes the sources the engine programs generate (the version include, which every run writes, the JS
  preludes and the test262 corrections) and builds nothing. CI's compile-programs.py runs it before it builds several
  engine programs at once: each build then finds them unchanged and writes none of them while another one's compiler
  reads them, so no build compiles a unit again because a file it read was replaced in the meantime. }
procedure GenerateEngineSources;
begin
  GenerateEnginePreludes;
  GenerateTest262Corrections;
  WriteLn('Generated the engine programs'' sources in ', GocciaGeneratedDirectory);
end;

{ listingscan: two FPC miscompiles that only the generated code shows, both fixed in fpc-toolchain's 3.3.1+10 and kept
  out by this check. Before it, 3.3.1's peephole optimizer drops the test in
  `Inc(N); if (N and 255) = 0` when N is in memory and branches on the add's own flags, so the guarded code runs only
  when N wraps (frostney/fpc-toolchain#23, scripts/engine/flagscan.py). And at -O2 and above (3.2.4 too) an Exit
  taken before the function result moves to another register returns the new register's stale value
  (frostney/fpc-toolchain#24, #2232, scripts/engine/resultscan.py). This compiles every engine program for the build's target as its build does, with
  assembler listings (-al) and without assembling or linking (-s), and fails when either script finds a case. }
procedure ScanListings;
const
  PROGRAMS: array[0..8, 0..1] of string = (
    ('source/engine/goccia.dpr', 'engine'),
    ('source/app/GocciaRunner.dpr', 'runner'),
    ('source/app/GocciaTestRunner.dpr', 'testrunner'),
    ('source/app/GocciaREPL.dpr', 'repl'),
    ('source/app/GocciaBenchmarkRunner.dpr', 'benchmarkrunner'),
    ('source/app/GocciaBundler.dpr', 'bundler'),
    ('source/app/GocciaTest262Runner.dpr', 'test262runner'),
    ('source/app/GocciaFuzzHarness.dpr', 'fuzzharness'),
    ('source/app/GocciaScriptLoaderBare.dpr', 'loaderbare'));
var
  UnitDir, Output: string;
  Args: TStringArray;
  Listings: TStringList;
  K, N: Integer;
begin
  CheckEngineCompiler;
  GenerateEnginePreludes;
  GenerateTest262Corrections;
  UnitDir := UnitDirectoryOfMode(TargetUnitOutputDirectory('listingscan'));
  if LocaleEnvironmentVariable('FPC_TARGET_CPU') <> '' then
    UnitDir := UnitDir + '-' + LowerCase(LocaleEnvironmentVariable('FPC_TARGET_CPU')) + '-' +
      LowerCase(LocaleEnvironmentVariable('FPC_TARGET_OS'));
  { every unit compiled afresh, so each listing is this compiler's and these options' }
  RemoveCompiledArtifacts(UnitDir);
  Listings := TStringList.Create;
  try
    AddFoundFiles(Listings, UnitDir, '.s');
    for K := 0 to Listings.Count - 1 do
      DeleteFile(Listings[K]);
  finally
    Listings.Free;
  end;
  CopyLinkedResources(UnitDir, True);
  for K := 0 to High(PROGRAMS) do
  begin
    WriteLn('Listing ', PROGRAMS[K, 0], '...');
    EnsureEngineSnapshot(PROGRAMS[K, 1]);
    Args := GocciaArgs(PROGRAMS[K, 0], UnitDir,
      UnitDir + DirectorySeparator + ChangeFileExt(ExtractFileName(PROGRAMS[K, 0]), ''), PROGRAMS[K, 1]);
    { -s and -al before the source, which stays last }
    N := Length(Args);
    SetLength(Args, N + 2);
    Args[N + 1] := Args[N - 1];
    Args[N - 1] := '-s';
    Args[N] := '-al';
    { No retry here, so not PrintBuildFailureAndExit, whose hint says one ran }
    if not RunCommand(FPCCompiler, FPCArguments(Args), Output, [poRunIdle, poStderrToOutPut]) then
    begin
      WriteLn(Output);
      WriteLn(PROGRAMS[K, 0], ' did not compile for the listing scan');
      Halt(1);
    end;
  end;
  if not RunCommand('python3', ['scripts/engine/flagscan.py', UnitDir], Output, [poRunIdle, poStderrToOutPut]) then
  begin
    WriteLn(Output);
    WriteLn('A masked test FPC compiled away; rewrite it as a countdown (Goccia.VM''s StringToBigIntV does)');
    Halt(1);
  end;
  Write(Output);
  if not RunCommand('python3', ['scripts/engine/resultscan.py', UnitDir], Output, [poRunIdle, poStderrToOutPut]) then
  begin
    WriteLn(Output);
    WriteLn('A function result FPC returns from the wrong place after an early Exit; give the function one exit ',
      '(Goccia.Promise''s TakeRejections does)');
    Halt(1);
  end;
  Write(Output);
end;

{ Worker threads only compile. The coordinator joins every started worker and
  reports its output before propagating failure, so no compiler is abandoned. }
type
  TTestBuildThread = class(TThread)
  private
    FTestFile: string;
  protected
    procedure Execute; override;
  public
    Output: string;
    Succeeded: Boolean;
    constructor Create(const ATestFile: string);
  end;

constructor TTestBuildThread.Create(const ATestFile: string);
begin
  inherited Create(True);
  FTestFile := ATestFile;
end;

procedure TTestBuildThread.Execute;
begin
  try
    Succeeded := CompileWithStaleRetry(FTestFile,
      UnitDirectoryOfMode(TestUnitOutputDirectory(FTestFile)), FTestFile, Output);
  except
    on E: Exception do
    begin
      Output := E.Message;
      Succeeded := False;
    end;
  end;
end;

function MatchesTestFilters(const ATestFile: string): Boolean;
var
  K: Integer;
begin
  Result := TestFilters.Count = 0;
  for K := 0 to TestFilters.Count - 1 do
    if Pos(TestFilters[K], LowerCase(StringReplace(ATestFile,
        '\', '/', [rfReplaceAll]))) > 0 then
      Exit(True);
end;

procedure DiscoverSelectedTests;
var
  AllUnitFiles: TStringList;
  K: Integer;
begin
  AllUnitFiles := TStringList.Create;
  try
    AddFoundFiles(AllUnitFiles, 'source/units', '.pas');
    AddFoundFiles(AllUnitFiles, 'source/shared', '.pas');
    AddFoundFiles(AllUnitFiles, 'source/app', '.pas');
    for K := 0 to AllUnitFiles.Count - 1 do
      if (Pos('.Test.pas', AllUnitFiles[K]) > 0) and
          MatchesTestFilters(AllUnitFiles[K]) then
        SelectedTests.Add(AllUnitFiles[K]);
    SelectedTests.Sort;
  finally
    AllUnitFiles.Free;
  end;
  if SelectedTests.Count = 0 then
  begin
    WriteLn('No Pascal test programs match --test');
    Halt(1);
  end;
end;

const
  TEST_PROGRAM_NOT_STARTED = -1;
  { The variables that name a unit test program's temp folder. Free Pascal's GetTempDir reads TEMP, then TMP, then
    TMPDIR on Linux and macOS and TEMP, then TMP on Windows; TestingPascalLibrary.Test compares the last with what
    GetTempDir answers. }
  TEST_TEMP_VARIABLES: array[0..3] of string = ('TEMP', 'TMP', 'TMPDIR', 'GOCCIA_UNIT_TEST_TEMP');

{$IFDEF MSWINDOWS}
{ SysUtils cannot set a variable of this process, and it reads them through the OEM code page }
function SetEnvironmentVariableW(AName, AValue: PWideChar): LongBool; stdcall;
  external 'kernel32.dll' name 'SetEnvironmentVariableW';
function GetEnvironmentVariableW(AName, ABuffer: PWideChar; ASize: Cardinal): Cardinal; stdcall;
  external 'kernel32.dll' name 'GetEnvironmentVariableW';

{ AValue: this process's variable AName; False when it is not set }
function ReadOwnVariable(const AName: UnicodeString; out AValue: UnicodeString): Boolean;
var
  Size: Cardinal;
begin
  AValue := '';
  { the length with its terminator, or 0 when the variable is not set }
  Size := GetEnvironmentVariableW(PWideChar(AName), nil, 0);
  Result := Size > 0;
  if Size > 1 then
  begin
    SetLength(AValue, Size - 1);
    SetLength(AValue, GetEnvironmentVariableW(PWideChar(AName), PWideChar(AValue), Size));
  end;
end;
{$ENDIF}

{ Runs the unit test program AExecutable with the variables of TEST_TEMP_VARIABLES naming ATempDir, an empty
  directory of its own; a child process the program starts inherits them. AOutput holds its output, stderr included;
  the result is its exit status, or TEST_PROGRAM_NOT_STARTED when it could not be run. scripts/run-unit-tests.sh runs
  the programs the same way. }
function RunTestProgram(const AExecutable, ATempDir: string; out AOutput: string): Integer;
var
  Proc: TProcess;
  ErrorOutput: string;
  K: Integer;
  {$IFDEF MSWINDOWS}
  Name: UnicodeString;
  Saved: array[Low(TEST_TEMP_VARIABLES)..High(TEST_TEMP_VARIABLES)] of UnicodeString;
  WasSet: array[Low(TEST_TEMP_VARIABLES)..High(TEST_TEMP_VARIABLES)] of Boolean;
  {$ENDIF}
begin
  Proc := TChildProcess.Create(nil);
  try
    Proc.Executable := AExecutable;
    {$IFDEF MSWINDOWS}
    { With an empty list the program inherits this process's environment as Windows holds it. A list would be made
      of what GetEnvironmentString answers, which loses every character the OEM code page cannot spell, so the
      variables are set in this process for the length of the run and put back after it. }
    for K := Low(TEST_TEMP_VARIABLES) to High(TEST_TEMP_VARIABLES) do
    begin
      Name := UnicodeString(TEST_TEMP_VARIABLES[K]);
      WasSet[K] := ReadOwnVariable(Name, Saved[K]);
      SetEnvironmentVariableW(PWideChar(Name), PWideChar(UnicodeString(ATempDir)));
    end;
    {$ELSE}
    AddCallerEnvironment(Proc, TEST_TEMP_VARIABLES);
    for K := Low(TEST_TEMP_VARIABLES) to High(TEST_TEMP_VARIABLES) do
      Proc.Environment.Add(TEST_TEMP_VARIABLES[K] + '=' + ATempDir);
    {$ENDIF}
    Proc.Options := [poRunIdle, poStderrToOutPut];
    try
      { RunCommandLoop answers 0 once the program has run and leaves the status unset otherwise }
      if Proc.RunCommandLoop(AOutput, ErrorOutput, Result) <> 0 then
        Result := TEST_PROGRAM_NOT_STARTED;
    finally
      {$IFDEF MSWINDOWS}
      for K := Low(TEST_TEMP_VARIABLES) to High(TEST_TEMP_VARIABLES) do
      begin
        Name := UnicodeString(TEST_TEMP_VARIABLES[K]);
        if WasSet[K] then
          SetEnvironmentVariableW(PWideChar(Name), PWideChar(Saved[K]))
        else
          SetEnvironmentVariableW(PWideChar(Name), nil);
      end;
      {$ENDIF}
    end;
  finally
    Proc.Free;
  end;
end;

{ ANames: the names in ADirectory, links included (without faSymLink FindFirst on Linux and macOS leaves out a link
  whose target is gone), separated by spaces; empty when nothing is in it. False when ADirectory cannot be listed
  (it is gone, or its permissions were taken away), which an empty ANames alone would not tell from an empty one:
  a directory that can be listed gives at least its own '.' entry. }
function ListDirectoryEntryNames(const ADirectory: string; out ANames: string): Boolean;
var
  Search: TSearchRec;
begin
  ANames := '';
  Result := DirectoryExists(ADirectory) and
    (FindFirst(IncludeTrailingPathDelimiter(ADirectory) + '*', faAnyFile or faSymLink, Search) = 0);
  if not Result then
    Exit;
  try
    repeat
      if (Search.Name <> '.') and (Search.Name <> '..') then
        ANames := Trim(ANames + ' ' + Search.Name);
    until FindNext(Search) <> 0;
  finally
    FindClose(Search);
  end;
end;

const
  TEST_TEMP_ROOT_ATTEMPTS = 100;

{ A new directory in the temp folder for this run's test programs, or '' when none could be made. CreateDir fails on
  a name that is taken, so a directory an earlier process with this id left behind is never used again. The name is
  short, and each program's folder in it is its number in the run, as in scripts/run-unit-tests.sh: a Windows program
  without long-path support cannot use a path of 260 characters or more, and the package store's tests come within
  40 of that from the temp folder alone. }
function CreateTestTempRoot: string;
var
  Attempt: Integer;
begin
  for Attempt := 1 to TEST_TEMP_ROOT_ATTEMPTS do
  begin
    Result := IncludeTrailingPathDelimiter(HostTempDirectory) + 'goccia-ut-' +
      IntToStr(GetProcessID) + '-' + IntToStr(Attempt);
    if CreateDir(Result) then
      Exit;
  end;
  Result := '';
end;

{ Removes a test program's temp folder ATempDir, named AName in ATempRoot, with whatever the program left in it. A
  directory the program took its permissions from gets them back first, as scripts/run-unit-tests.sh gives them. }
procedure RemoveTestTempDir(const ATempRoot, AName, ATempDir: string);
var
  { FileUtils is compiled in delphiunicode mode, where string is UnicodeString }
  RemoveError: UnicodeString;
  {$IFDEF UNIX}
  Ignored: string;
  {$ENDIF}
begin
  {$IFDEF UNIX}
  RunCommand('chmod', ['-R', 'u+rwx', ATempDir], Ignored);
  {$ENDIF}
  if not RemoveHostTreeBeneath(ATempRoot, AName, RemoveError) then
    WriteLn('Could not remove ', ATempDir, ': ', RemoveError);
end;

procedure BuildTests;
var
  Workers: array of TTestBuildThread;
  NextTest, K, ActiveJobs: Integer;
  Failed: Boolean;
  Output, Executable, TempRoot, TempName, TempDir, Leftovers: string;
  Status: Integer;
  Listed: Boolean;
begin
  ActiveJobs := TestJobs;
  if ActiveJobs > SelectedTests.Count then
    ActiveJobs := SelectedTests.Count;
  WriteLn('Building ', SelectedTests.Count, ' test program(s), jobs=', ActiveJobs, '...');
  SetLength(Workers, ActiveJobs);
  NextTest := 0;
  Failed := False;
  try
    repeat
      for K := 0 to High(Workers) do
      begin
        if Assigned(Workers[K]) and Workers[K].Finished then
        begin
          Workers[K].WaitFor;
          WriteLn(Workers[K].Output);
          if not Workers[K].Succeeded then
          begin
            WriteLn('Test build failed: ', Workers[K].FTestFile);
            Failed := True;
          end;
          FreeAndNil(Workers[K]);
        end;
        if not Assigned(Workers[K]) and not Failed and
            (NextTest < SelectedTests.Count) then
        begin
          { Create directories in the coordinator: compilers never race to
            create a common parent, and each receives a different -FU. }
          EnsureUnitOutputDirectory(UnitDirectoryOfMode(TestUnitOutputDirectory(SelectedTests[NextTest])));
          Workers[K] := TTestBuildThread.Create(SelectedTests[NextTest]);
          Workers[K].Start;
          Inc(NextTest);
        end;
      end;
      ActiveJobs := 0;
      for K := 0 to High(Workers) do
        if Assigned(Workers[K]) then
          Inc(ActiveJobs);
      if ActiveJobs > 0 then
        Sleep(10);
    until ActiveJobs = 0;
  finally
    for K := 0 to High(Workers) do
      if Assigned(Workers[K]) then
      begin
        Workers[K].WaitFor;
        Workers[K].Free;
      end;
  end;
  if Failed then
    Halt(1);
  WriteLn('Tests built successfully');

  if not RunTestsRequested then
    Exit;
  { Each program gets an empty temp folder of its own, and fails when it leaves anything in it. }
  TempRoot := CreateTestTempRoot;
  if TempRoot = '' then
  begin
    WriteLn('Could not create a temp folder for the test programs in ', HostTempDirectory);
    Halt(1);
  end;
  Failed := False;
  for K := 0 to SelectedTests.Count - 1 do
  begin
    Executable := 'build' + DirectorySeparator +
      ChangeFileExt(ExtractFileName(SelectedTests[K]), '');
    {$IFDEF MSWINDOWS}
    Executable := Executable + '.exe';
    {$ENDIF}
    TempName := IntToStr(K + 1);
    TempDir := TempRoot + DirectorySeparator + TempName;
    if not CreateDir(TempDir) then
    begin
      WriteLn('Could not create the temp folder ', TempDir);
      Failed := True;
      Break;
    end;
    WriteLn('Running ', Executable, '...');
    Status := RunTestProgram(Executable, TempDir, Output);
    WriteLn(Output);
    if Status = TEST_PROGRAM_NOT_STARTED then
      WriteLn('Could not run ', Executable);
    Listed := ListDirectoryEntryNames(TempDir, Leftovers);
    RemoveTestTempDir(TempRoot, TempName, TempDir);
    if not Listed then
      WriteLn('Test program removed its temp folder or took its permissions away, so it cannot be shown empty')
    else if Leftovers <> '' then
      WriteLn('Test program left this in its temp folder: ', Leftovers);
    if (Status <> 0) or not Listed or (Leftovers <> '') then
    begin
      WriteLn('Test program failed: ', SelectedTests[K]);
      Failed := True;
      Break;
    end;
  end;
  if not RemoveDir(TempRoot) then
    WriteLn('Could not remove the temp folder ', TempRoot);
  if Failed then
    Halt(1);
end;

{ A compliance runner (source/app/compliance/AProgram.dpr, build.pas target ATarget). GOCCIA_VARIANT builds a
  variant of it, as it does of an engine program (BuildEngineProgram): build/AProgram<variant>, compiled in a unit
  cache of its own with GOCCIA_FPC_FLAGS after the defaults. CI's fault build makes
  GocciaTOMLComplianceRunnerFaultInjection and GocciaYAMLComplianceRunnerFaultInjection that way. }
procedure BuildComplianceRunner(const AProgram, ATarget: string);
var
  Output, Source, UnitDir, Variant, Extra, Word: string;
  Args: TStringArray;
  J: Integer;
begin
  Source := 'source/app/compliance/' + AProgram + '.dpr';
  UnitDir := UnitDirectoryOfMode(TargetUnitOutputDirectory(ATarget));
  Variant := LocaleEnvironmentVariable('GOCCIA_VARIANT');
  WriteLn('Building ', AProgram, Variant, '...');
  if Variant = '' then
  begin
    if not CompileWithStaleRetry(Source, UnitDir, ATarget, Output) then
      PrintBuildFailureAndExit(Output, AProgram + ' build failed');
  end
  else
  begin
    UnitDir := UnitDir + '-' + LowerCase(Variant);
    CopyLinkedResources(UnitDir, False);
    Args := FPCArgs(Source, EnsureUnitOutputDirectory(UnitDir));
    SetLength(Args, Length(Args) + 1);
    Args[High(Args)] := '-o' + GocciaExecutable('build' + DirectorySeparator + AProgram + Variant, False);
    Extra := LocaleEnvironmentVariable('GOCCIA_FPC_FLAGS') + ' ';
    Word := '';
    for J := 1 to Length(Extra) do
      if Extra[J] = ' ' then
      begin
        if Word <> '' then
        begin
          SetLength(Args, Length(Args) + 1);
          Args[High(Args)] := Word;
        end;
        Word := '';
      end
      else
        Word := Word + Extra[J];
    if not CompileProgram(Args, Output) then
      PrintBuildFailureAndExit(Output, AProgram + Variant + ' build failed');
  end;
  WriteLn(Output);
  WriteLn(AProgram, Variant, ' built successfully');
end;

procedure BuildTOMLComplianceRunner;
begin
  BuildComplianceRunner('GocciaTOMLComplianceRunner', 'tomlcompliancerunner');
end;

procedure BuildYAMLComplianceRunner;
begin
  BuildComplianceRunner('GocciaYAMLComplianceRunner', 'yamlcompliancerunner');
end;

{ The library that the goccia:ffi tests load. Its script needs a Unix shell and a C compiler, which Windows does not
  have by itself: there, a build without them goes on, since no program needs the library. }
procedure BuildFFIFixture;
var
  Output: string;
begin
  WriteLn('Building FFI fixture library...');
  if not RunCommand({$IFDEF MSWINDOWS}'sh', ['./fixtures/ffi/build.sh']{$ELSE}'./fixtures/ffi/build.sh', []{$ENDIF},
    Output, [poRunIdle, poStderrToOutPut]) then
  begin
    WriteLn(Output);
    {$IFDEF MSWINDOWS}
    WriteLn('FFI fixture not built: it needs sh and gcc on the PATH. Only the FFI tests load it');
    Exit;
    {$ELSE}
    WriteLn('FFI fixture build failed');
    Halt(1);
    {$ENDIF}
  end;
  WriteLn(Output);
end;

procedure Clean;
var
  K, J, Removed: Integer;

  procedure RemoveUnitsOfBothModes(const ADirectory: string);
  begin
    Inc(Removed, RemoveCompiledArtifacts(ADirectory));
    Inc(Removed, RemoveCompiledArtifacts(ADirectory + DEVELOPMENT_SUFFIX));
  end;

begin
  Removed := 0;
  for K := 0 to BuildTriggers.Count - 1 do
    if BuildTriggers[K] = 'tests' then
      for J := 0 to SelectedTests.Count - 1 do
        RemoveUnitsOfBothModes(TestUnitOutputDirectory(SelectedTests[J]))
    else
      RemoveUnitsOfBothModes(TargetUnitOutputDirectory(BuildTriggers[K]));
  WriteLn('Cleaned selected unit caches: removed ', Removed, ' file(s)');
end;

function ResolveBuildTarget(const ATrigger: string): TBuildTarget;
var
  Target: TBuildTarget;
begin
  for Target := Low(TBuildTarget) to High(TBuildTarget) do
    if ATrigger = BUILD_TARGET_NAMES[Target] then
      Exit(Target);
  { The targets renamed or merged in 0.14.0 name their replacement
    instead of failing as unknown. }
  if ATrigger = 'loader' then
    WriteLn('Build target "loader" was renamed to "runner" in 0.14.0; ' +
      'use ./build.pas runner')
  else if ATrigger = 'sandboxrunner' then
    WriteLn('Build target "sandboxrunner" was merged into "runner" in ' +
      '0.14.0; build ./build.pas runner and use its sandbox mode ' +
      '(--sandbox, --copy, --copy-rw)')
  else
  begin
    WriteLn('Unknown build target: ', ATrigger);
    if ATrigger = 'clean' then
      WriteLn('Use --clean as an option, for example: ./build.pas --clean runner');
  end;
  Halt(1);
end;

procedure Build(const ATrigger: string);
begin
  case ResolveBuildTarget(ATrigger) of
    btTests: BuildTests;
    btRunner: BuildRunner;
    btLoaderBare: BuildScriptLoaderBare;
    btFuzzHarness: BuildFuzzHarness;
    btTestRunner:
      begin
        BuildTestRunner;
        BuildFFIFixture;
      end;
    btTest262Runner: BuildTest262Runner;
    btTOMLComplianceRunner: BuildTOMLComplianceRunner;
    btYAMLComplianceRunner: BuildYAMLComplianceRunner;
    btBenchmarkRunner: BuildBenchmarkRunner;
    btBundler: BuildGocciaBundler;
    btREPL: BuildREPL;
    btEngine: BuildEngine;
    btListingScan: ScanListings;
    btGenerate: GenerateEngineSources;
  end;
end;

begin
  EnsureDirectory(CompiledRootDirectory);

  BuildTriggers := TStringList.Create;
  TestFilters := TStringList.Create;
  SelectedTests := TStringList.Create;
  TestJobs := GetProcessorCount;
  if TestJobs < 1 then
    TestJobs := 1;
  if TestJobs > 4 then
    TestJobs := 4;

  for I := 1 to ParamCount do
  begin
    if LocaleParamStr(I) = '--dev' then
      BuildMode := bmDev
    else if LocaleParamStr(I) = '--prod' then
      BuildMode := bmProd
    else if (LocaleParamStr(I) = '--gc-stress') or (LocaleParamStr(I) = '--layout-probe') then
    begin
      { The engine has no stress build: its binaries take --gc-stress and --gc-verify, and the GOCCIA_NURSERY_KB
        environment variable shrinks the nursery (scripts/engine/gcstress.sh) }
      WriteLn(LocaleParamStr(I), ' built the old engine, which is gone; the engine''s binaries take --gc-stress and ',
        '--gc-verify at run time (scripts/engine/gcstress.sh)');
      Halt(1);
    end
    else if LocaleParamStr(I) = '--clean' then
      CleanRequested := True
    else if Copy(LocaleParamStr(I), 1, 7) = '--test=' then
    begin
      if Length(LocaleParamStr(I)) = 7 then
      begin
        WriteLn('--test requires a non-empty substring');
        Halt(1);
      end;
      TestFilters.Add(LowerCase(StringReplace(Copy(LocaleParamStr(I), 8,
        Length(LocaleParamStr(I))), '\', '/', [rfReplaceAll])));
    end
    else if LocaleParamStr(I) = '--run-tests' then
      RunTestsRequested := True
    else if Copy(LocaleParamStr(I), 1, 7) = '--jobs=' then
    begin
      if not TryStrToInt(Copy(LocaleParamStr(I), 8, Length(LocaleParamStr(I))), TestJobs) or
          (TestJobs < 1) then
      begin
        WriteLn('--jobs requires a positive integer');
        Halt(1);
      end;
      if TestJobs > Integer(GetProcessorCount) then
        TestJobs := GetProcessorCount;
      if TestJobs < 1 then
        TestJobs := 1;
    end
    else
      if BuildTriggers.IndexOf(LowerCase(LocaleParamStr(I))) < 0 then
        BuildTriggers.Add(LowerCase(LocaleParamStr(I)));
  end;

  if BuildMode = bmProd then
    WriteLn('Build mode: production')
  else
    WriteLn('Build mode: development');

  WriteLn('');
  GVersion := ComputeVersion;
  GCommit := ComputeCommit;
  GBuildDate := ComputeBuildDate;
  GenerateVersionInclude(GVersion, GCommit, GBuildDate);
  PrintVersion(GVersion, GCommit, GBuildDate);
  PrintSourceStats;
  PrintCompiler;

  { Keep every component in the full-build gate, including the fuzz harness
    so engine signature changes cannot leave the nightly harness broken. }
  if BuildTriggers.Count = 0 then
    for I := Ord(Low(TBuildTarget)) to Ord(High(TBuildTarget)) do
      { listingscan checks the compiler's output and generate writes sources each build writes anyway: neither
        builds anything, and CI and ./build.pas listingscan or generate run them }
      if not (TBuildTarget(I) in [btListingScan, btGenerate]) then
        BuildTriggers.Add(BUILD_TARGET_NAMES[TBuildTarget(I)]);

  { Resolve and validate the complete selection before removing any cache. }
  for I := 0 to BuildTriggers.Count - 1 do
    ResolveBuildTarget(BuildTriggers[I]);
  if ((TestFilters.Count > 0) or RunTestsRequested) and
      (BuildTriggers.IndexOf('tests') < 0) then
  begin
    WriteLn('--test and --run-tests require the tests target');
    Halt(1);
  end;
  if BuildTriggers.IndexOf('tests') >= 0 then
    DiscoverSelectedTests;
  if CleanRequested then
    Clean;

  for I := 0 to BuildTriggers.Count - 1 do
  begin
    Build(BuildTriggers[I]);
  end;

  SelectedTests.Free;
  TestFilters.Free;
  BuildTriggers.Free;
end.
