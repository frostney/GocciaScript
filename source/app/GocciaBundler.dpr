program GocciaBundler;
{ GocciaBundler: the command line, configs, output plan and collision checks (the
  base class and GocciaBundler.dpr's planning), each file compiled by a
  TGocciaEngine on a thread of its own (Goccia.Embed CompileArtifact) into a
  bytecode file (Goccia.Artifact), which GocciaRunner runs as an entry or
  imports with --prefer-bytecode. `lwpt build bundler` builds it as
  build/GocciaBundler. }

{$I Goccia.inc}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes,
  SysUtils,

  Goccia.ConsoleStreams,
  Goccia.HostOutputFiles,
  Goccia.TextSemantics,
  Goccia.ThreadLaunch,
  Goccia.TimingUtils,

  Goccia.CLI.ConfigFile,
  CLI.Options,
  Goccia.Application,
  Goccia.Capabilities,
  Goccia.CLI.Application,
  Goccia.CLI.FileSettings,
  Goccia.CLI.FileEngine,
  Goccia.CLI.Options,
  Goccia.CLI.OptionTraits,
  Goccia.CLI.Permissions,
  Goccia.CLI.SourceMaps,
  Goccia.CLI.Stdin,
  Goccia.DiagnosticPaths,
  Goccia.FileExtensions,
  Goccia.JSX.Transformer,
  Goccia.ScriptLoader.Input,
  Goccia.SourcePipeline,
  Goccia.Terminal.Colors,
  Goccia.TextFiles,
  Goccia.Embed,
  Goccia.EngineFault,

  Goccia.FileUtils,
  Goccia.ThreadCleanupRegistry;

type
  TBundlerOutput = record
    InputFile: string;
    OutputPath: string;
    MapOutputPath: string;
  end;

  { a file that did not compile: Message the report as GocciaRunner prints it, Detail the error alone (a
    parallel run's "Error in" line) }
  EGocciaBundleFailure = class(Exception)
  public
    Detail: string;
  end;

  TBundlerApp = class(TGocciaCLIApplication)
  private
    FOutputPath: TStringOption;
    FSourceMap: TStringOption;
    FConfigOutputSourcePath: string;
    FConfigDerivedMapKey: string;
    FPlan: array of TBundlerOutput;

    { AHidePaths: --hide-paths as the input's config resolves it }
    procedure WriteSourceMapIfEnabled(const ASource: TStringList; const AOutput: TBundlerOutput; const AHidePaths,
      AAutomaticSemicolonInsertion: Boolean);
    procedure EmitBytecode(const ASource: TStringList; const AOutput: TBundlerOutput; AQuiet: Boolean);
    function OutputPathIsDirectory: Boolean;
    function DerivedSourceMapPath(const AOutputPath: string): string;
    procedure ConfineDerivedSourceMap(const AMapPath: string);
    function ResolveOutputPath(const AInputFile, AInputRoot: string): string;
    procedure AddPlannedFiles(const AFiles: TStringList;
      const AInputRoot: string; const AStdin: Boolean);
    procedure ValidateOutputPlan;
    procedure EmitPlannedFile(const AIndex: Integer; AQuiet: Boolean);
    procedure EmitFiles(AJobCount: Integer);
  protected
    function HonoredSettings: TGocciaHonoredSettings; override;
    function HonorsUnsafeRequests: Boolean; override;
    procedure Configure; override;
    procedure ConfineConfigOutputPaths(const AEntries: TConfigEntryArray); override;
    function UsageLine: string; override;
    function StdinUsage: TGocciaStdinUsage; override;
    procedure HandleError(const AException: Exception); override;
    procedure ExecuteWithPaths(const APaths: TStringList); override;
  end;

  { one file compiled on a thread of its own: an engine's state is its thread's }
  TBundleThread = class(TThread)
  private
    FApp: TBundlerApp;
    FIndex: Integer;
    FQuiet: Boolean;
    FErrorClass: ExceptClass;
    FErrorMessage, FErrorDetail: string;
  protected
    procedure Execute; override;
  end;

procedure TBundleThread.Execute;
begin
  { its standard streams' writes take the process's lock, so no other thread's overlap them (Goccia.ConsoleStreams) }
  SerializeStandardStreams;
  { a file that would start while another thread reports a fault does not (ADR 0201) }
  StopIfEngineFaultReported;
  try
    try
      FApp.EmitPlannedFile(FIndex, FQuiet);
    except
      on E: Exception do
      begin
        { the run stops here, on this file's thread (ADR 0201) }
        if IsEngineFault(E) then
          AbortOnEngineFault(FApp.FPlan[FIndex].InputFile, E);
        FErrorClass := ExceptClass(E.ClassType);
        FErrorMessage := E.Message;
        if E is EGocciaBundleFailure then FErrorDetail := EGocciaBundleFailure(E).Detail
        else FErrorDetail := E.Message;
      end;
    end;
  finally
    { this thread's engine state: FPC does not finalize managed threadvars }
    RunThreadvarCleanupsOrAbort(FApp.FPlan[FIndex].InputFile);
  end;
end;

{ TBundlerApp - Configure }

function TBundlerApp.UsageLine: string;
begin
  Result := '[file|directory|-] [options]';
end;

function TBundlerApp.StdinUsage: TGocciaStdinUsage;
begin
  Result := suStdinDefault;
end;

{ The bundler runs no code, so it grants no capability and applies no
  limit; --timeout and the --max-* limits are usage errors. }
function TBundlerApp.HonoredSettings: TGocciaHonoredSettings;
begin
  Result := [];
end;

{ Nor does it apply unsafe-* keys, so a config requesting them needs no
  trust here; they are reported as ignored. }
function TBundlerApp.HonorsUnsafeRequests: Boolean;
begin
  Result := False;
end;

procedure TBundlerApp.Configure;
begin
  AddEngineOptions;
  FOutputPath := AddString('output',
    'Output path (single file) or output directory (multiple files)');
  FSourceMap := TStringOption(Add(TOptionalStringOption.Create('source-map',
    'Write a .map source map file (optional: explicit path)')));
  FOutputPath.WritesHostFile := True;
  FSourceMap.WritesHostFile := True;
end;

{ When a config sets output to a file and source-map derives its default path
  beside it (an empty value from config or a bare --source-map), confine and
  pin the derived .map path against the config that declared output. Directory
  outputs already cover every derived descendant through Goccia.HostOutputFiles;
  ValidateOutputPlan also checks planned derived maps in case a directory
  output vanished between config loading and planning. }
procedure TBundlerApp.ConfineConfigOutputPaths(
  const AEntries: TConfigEntryArray);
var
  OutputEntry, MapEntry: TConfigEntry;
begin
  inherited ConfineConfigOutputPaths(AEntries);
  FConfigOutputSourcePath := '';
  FConfigDerivedMapKey := '';
  if (not FOutputPath.Present) or FOutputPath.FromCommandLine or
     (FOutputPath.Value = '') then
    Exit;
  if not TryFindConfigEntry(AEntries, FOutputPath.LongName, OutputEntry) then
    Exit;
  FConfigOutputSourcePath := OutputEntry.SourcePath;
  if (not FSourceMap.FromCommandLine) and
     TryFindConfigEntry(AEntries, FSourceMap.LongName, MapEntry) and
     (MapEntry.SourcePath = OutputEntry.SourcePath) then
    FConfigDerivedMapKey := FSourceMap.LongName
  else
    FConfigDerivedMapKey := FOutputPath.LongName;
  if not OutputPathIsDirectory then
    ConfineDerivedSourceMap(DerivedSourceMapPath(FOutputPath.Value));
end;

{ a file that did not compile prints its report, as GocciaBundler prints a compile error }
procedure TBundlerApp.HandleError(const AException: Exception);
begin
  if AException is EGocciaBundleFailure then
    WriteLn(AException.Message)
  else
    inherited HandleError(AException);
end;

{ TBundlerApp - Core logic }

{ --source-map: the JSX transform's map of the file (GocciaBundler's map is its source pipeline's, the same
  transform), at the planned path; nothing for a file the transform leaves alone }
procedure TBundlerApp.WriteSourceMapIfEnabled(const ASource: TStringList; const AOutput: TBundlerOutput;
  const AHidePaths, AAutomaticSemicolonInsertion: Boolean);
var
  SourceName, Text: string;
  Transformed: TGocciaJSXTransformResult;
begin
  if AOutput.MapOutputPath = '' then
    Exit;
  if IsJSXExcludedExtension(ExtractFileExt(AOutput.InputFile)) then
    Exit;
  SourceName := AOutput.InputFile;
  if (SourceName = STDIN_FILE_NAME) and FOutputPath.Present then
    SourceName := AOutput.OutputPath;
  Text := StringListToSourceText(ASource);
  { read as the compile reads it: semicolons decide what a container's text holds }
  Transformed := TGocciaJSXTransformer.Transform(Text, AOutput.InputFile, DEFAULT_JSX_FACTORY_NAME,
    DEFAULT_JSX_FRAGMENT_NAME, False, False, AAutomaticSemicolonInsertion);
  try
    if Assigned(Transformed.SourceMap) then
      Transformed.SourceMap.SetSourceContent(0, Text);
    WriteSourceMapIfAvailable(Transformed.SourceMap, AOutput.MapOutputPath,
      AOutput.OutputPath, SourceName, EngineOptions.ShownPathWhen(AOutput.MapOutputPath, AHidePaths));
  finally
    Transformed.SourceMap.Free;
    Transformed.OriginMap.Free;
  end;
end;

{ runs on the file's own thread: a fresh engine under the file's settings compiles it }
procedure TBundlerApp.EmitBytecode(const ASource: TStringList; const AOutput: TBundlerOutput; AQuiet: Boolean);
var
  Engine: TGocciaEngine;
  FileConfig: TConfigEntryArray;
  FileConfigPath, Parent: string;
  NoUnsafe: TGocciaUnsafeRequests;
  Bytes: TBytes;
  R: TGocciaRunResult;
  StartTime, EndTime: Int64;
  Failure: EGocciaBundleFailure;
  Stream: TStream;
  SnapshotErr: UnicodeString;
  Hide: Boolean;
  Settings: TGocciaFileSettings;
begin
  StartTime := GetNanoseconds;
  { CLI flag > per-file config > root config > default }
  FileConfigPath := DiscoverFileConfigPath(AOutput.InputFile);
  if FileConfigPath <> '' then
    FileConfig := LoadFileConfig(FileConfigPath)
  else
    SetLength(FileConfig, 0);
  { the file's lines name it and its outputs as its settings say (--hide-paths) }
  Hide := ResolveFlagOption(EngineOptions.HidePaths, FileConfig);
  if not AQuiet then
    WriteLn('Compiling: ', EngineOptions.ShownPathWhen(AOutput.InputFile, Hide));
  { The bundler grants nothing, so a permissions block is only validated and
    any grant it requests reported as ignored. }
  FilePermissionRequest(FileConfigPath, AOutput.InputFile);
  NoUnsafe := [];
  Engine := TGocciaEngine.Create;
  try
    { the build snapshots the compiled preludes from a run of an empty file with GOCCIA_SNAPSHOT_OUT set: the host's
      are compiled too, so the snapshot holds what the other apps' have }
    if GetEnvironmentVariable('GOCCIA_SNAPSHOT_OUT') <> '' then
      Engine.PrepareHost(SnapshotErr);
    Settings := ResolveFileSettings(EngineOptions, FileConfig, AOutput.InputFile, NoUnsafe);
    ApplySettings(Engine, Settings);
    R := Default(TGocciaRunResult);
    if not Engine.CompileArtifact(AOutput.InputFile, UnicodeString(StringListToSourceText(ASource)), Bytes, R) then
    begin
      Failure := EGocciaBundleFailure.Create(FailureText(AOutput.InputFile, R, ASource, Engine, '', nil, True, True,
        IsColorTerminal, 0, 0));
      Failure.Detail := ToWellFormedUTF16(R.ErrorText);
      raise Failure;
    end;
  finally
    Engine.Free;
  end;
  try
    { --output may name a directory that is not there yet; without it the output goes beside its input }
    if FOutputPath.Present then
      EnsureHostOutputParent(AOutput.OutputPath);
    Stream := CreateHostOutputStream(AOutput.OutputPath);
  except
    on E: Exception do
    begin
      if (E is EFCreateError) or (E is EHostOutputRefused) then
      begin
        E.Message := MessageNamingFileAs(E.Message, AOutput.OutputPath,
          EngineOptions.ShownPathWhen(AOutput.OutputPath, Hide));
        Parent := ExtractFileDir(ExpandFileName(AOutput.OutputPath));
        E.Message := MessageNamingFileAs(E.Message, Parent, EngineOptions.ShownPathWhen(Parent, Hide));
      end;
      raise;
    end;
  end;
  try
    if Length(Bytes) > 0 then
      Stream.WriteBuffer(Bytes[0], Length(Bytes));
  finally
    Stream.Free;
  end;
  WriteSourceMapIfEnabled(ASource, AOutput, Hide, cfASI in Settings.Compatibility);
  EndTime := GetNanoseconds;
  if not AQuiet then
    WriteLn(SysUtils.Format('  Compiled to %s (%s)',
      [EngineOptions.ShownPathWhen(AOutput.OutputPath, Hide), FormatDuration(EndTime - StartTime)]));
end;

function TBundlerApp.OutputPathIsDirectory: Boolean;
begin
  { `--output=dist/` names a directory, also one that is not there yet }
  if (FOutputPath.Value <> '') and
     IsPathDelimiter(FOutputPath.Value, Length(FOutputPath.Value)) then
    Result := True
  else if IsConfinedHostOutput(FOutputPath.Value) then
    Result := UTF8HostDirectoryExists(FOutputPath.Value)
  else
    Result := DirectoryExists(FOutputPath.Value);
end;

function TBundlerApp.DerivedSourceMapPath(const AOutputPath: string): string;
begin
  Result := ChangeFileExt(AOutputPath, EXT_MAP);
end;

procedure TBundlerApp.ConfineDerivedSourceMap(const AMapPath: string);
begin
  if (FConfigOutputSourcePath = '') or (not FSourceMap.Present) or
     (FSourceMap.ValueOr('') <> '') or (AMapPath = '') or
     IsConfinedHostOutput(AMapPath) then
    Exit;
  ConfineConfigOutputPath(AMapPath, AMapPath, FConfigOutputSourcePath,
    FConfigDerivedMapKey, FSourceMap.LongName + '=<path>');
end;

function TBundlerApp.ResolveOutputPath(const AInputFile,
  AInputRoot: string): string;
var
  RelativePath: string;
begin
  if FOutputPath.Present then
  begin
    if OutputPathIsDirectory then
    begin
      if AInputRoot <> '' then
        RelativePath := ExtractRelativePath(
          IncludeTrailingPathDelimiter(ExpandFileName(AInputRoot)),
          ExpandFileName(AInputFile))
      else
        RelativePath := ExtractFileName(AInputFile);
      Result := IncludeTrailingPathDelimiter(FOutputPath.Value) +
        ChangeFileExt(RelativePath, EXT_GBC);
    end
    else
      Result := FOutputPath.Value;
  end
  else
    Result := ChangeFileExt(AInputFile, EXT_GBC);
end;

procedure TBundlerApp.EmitPlannedFile(const AIndex: Integer; AQuiet: Boolean);
var
  Source: TStringList;
begin
  Source := LoadSourceFile(FPlan[AIndex].InputFile);
  try
    EmitBytecode(Source, FPlan[AIndex], AQuiet);
  finally
    Source.Free;
  end;
end;

{ Replace characters that are illegal in filenames on Windows (< > : " /
  \ | * ?) and ASCII control characters with '_'.  Used when synthesizing
  on-disk paths from multifile section names whose synthetic basename
  contains the angle brackets of the stdin marker (e.g.
  '<stdin>[part1]').  The section name itself stays intact for diagnostic
  output; only the disk path is sanitized. }
function SanitizeFileBaseName(const ABaseName: string): string;
var
  I: Integer;
  C: Char;
begin
  SetLength(Result, Length(ABaseName));
  for I := 1 to Length(ABaseName) do
  begin
    C := ABaseName[I];
    if (C = '<') or (C = '>') or (C = ':') or (C = '"') or
       (C = '/') or (C = '\') or (C = '|') or (C = '?') or (C = '*') or
       (Ord(C) < 32) then
      Result[I] := '_'
    else
      Result[I] := C;
  end;
end;

procedure TBundlerApp.AddPlannedFiles(const AFiles: TStringList;
  const AInputRoot: string; const AStdin: Boolean);
var
  I, Index: Integer;
begin
  for I := 0 to AFiles.Count - 1 do
  begin
    if LowerCase(ExtractFileExt(AFiles[I])) = EXT_GBC then
      raise Exception.CreateFmt('Cannot compile bytecode file: %s', [ShownPathFor(AFiles[I])]);
    Index := Length(FPlan);
    SetLength(FPlan, Index + 1);
    FPlan[Index].InputFile := AFiles[I];
    if AStdin and MultifileEnabled then
      FPlan[Index].OutputPath := IncludeTrailingPathDelimiter(FOutputPath.Value) +
        ChangeFileExt(SanitizeFileBaseName(ExtractFileName(AFiles[I])), EXT_GBC)
    else if AStdin then
      FPlan[Index].OutputPath := FOutputPath.Value
    else
      FPlan[Index].OutputPath := ResolveOutputPath(AFiles[I], AInputRoot);
    if FSourceMap.Present then
    begin
      FPlan[Index].MapOutputPath := FSourceMap.ValueOr('');
      if FPlan[Index].MapOutputPath = '' then
        FPlan[Index].MapOutputPath := DerivedSourceMapPath(
          FPlan[Index].OutputPath);
    end;
  end;
end;

procedure TBundlerApp.ValidateOutputPlan;
var
  Destinations, Sources: TStringList;
  I, Index: Integer;
  ParentPath, NextParent: string;

  procedure ReserveDestination(const APath, ASource: string);
  var
    Canonical: string;
    Index: Integer;
  begin
    if APath = '' then
      Exit;
    Canonical := CanonicalCapabilityPath(APath);
    { Only a collision check, not a grant: an output whose real path is
      unknown is compared by its spelling, as before it could be resolved. }
    if Canonical = '' then
      Canonical := ExpandFileName(APath);
    if Destinations.Find(Canonical, Index) then
      raise TParseError.CreateFmt(
        'Output collision: %s and %s both write to %s',
        [Sources[PtrInt(Destinations.Objects[Index])], ASource, EngineOptions.ShownPath(APath)]);
    Destinations.AddObject(Canonical, TObject(PtrInt(Sources.Add(ASource))));
  end;

begin
  Destinations := TStringList.Create;
  Sources := TStringList.Create;
  try
    Destinations.Sorted := True;
    {$IF DEFINED(DARWIN) OR DEFINED(MSWINDOWS)}
    Destinations.CaseSensitive := False;
    {$ELSE}
    Destinations.CaseSensitive := True;
    {$IFEND}
    for I := 0 to High(FPlan) do
    begin
      { Ensure every planned derived map for a config-set output is confined
        before any worker starts, even if a directory output disappeared after
        config loading and was planned as a file path. }
      ConfineDerivedSourceMap(FPlan[I].MapOutputPath);
      { a collision names two inputs and the output they share, a line that belongs to no single file: as the
        command line and the root config say (--hide-paths, ADR 0229) }
      ReserveDestination(FPlan[I].OutputPath, EngineOptions.ShownPath(FPlan[I].InputFile) + ' (bytecode)');
      ReserveDestination(FPlan[I].MapOutputPath, EngineOptions.ShownPath(FPlan[I].InputFile) + ' (source map)');
    end;
    // A planned file cannot also be a directory needed by another output.
    // Check after collecting all destinations so input order does not matter.
    for I := 0 to Destinations.Count - 1 do
    begin
      ParentPath := ExtractFileDir(Destinations[I]);
      while ParentPath <> '' do
      begin
        if Destinations.Find(ParentPath, Index) then
          raise TParseError.CreateFmt(
            'Output collision: %s and %s require %s as both a file and a directory',
            [Sources[PtrInt(Destinations.Objects[Index])],
             Sources[PtrInt(Destinations.Objects[I])], EngineOptions.ShownPath(ParentPath)]);
        NextParent := ExtractFileDir(ParentPath);
        if NextParent = ParentPath then
          Break;
        ParentPath := NextParent;
      end;
    end;
  finally
    Sources.Free;
    Destinations.Free;
  end;
end;

{ every planned file, each on its own thread, at most AJobCount at once. One at a time (AJobCount 1), a failure
  stops the run as GocciaBundler's does; in parallel each failed file is reported and the exit code is 1. }
procedure TBundlerApp.EmitFiles(AJobCount: Integer);
var
  I, Next, Oldest, Started, Running: Integer;
  Workers: array of TBundleThread;
  Parallel: Boolean;
  ErrorClass: ExceptClass;
  ErrorMessage: string;
  Failure: EGocciaBundleFailure;
begin
  Parallel := AJobCount > 1;
  SetLength(Workers, Length(FPlan));
  Running := 0;
  Oldest := 0;
  Started := 0;
  ErrorClass := nil;
  ErrorMessage := '';
  try
    for Next := 0 to High(FPlan) do
    begin
      if Running = AJobCount then
      begin
        JoinThread(Workers[Oldest]);
        StopIfEngineFaultReported;
        Dec(Running);
        Inc(Oldest);
        if not Parallel and (Workers[Oldest - 1].FErrorClass <> nil) then
          Break;
      end;
      if not Parallel and (Next > 0) then
        WriteLn;
      Workers[Next] := TBundleThread.Create(True, FILE_THREAD_STACK);
      Workers[Next].FApp := Self;
      Workers[Next].FIndex := Next;
      Workers[Next].FQuiet := Parallel;
      LaunchThread(Workers[Next]);
      Inc(Started);
      Inc(Running);
    end;
  finally
    for I := 0 to Started - 1 do
    begin
      if I >= Oldest then
        JoinThread(Workers[I]);
      StopIfEngineFaultReported;
      if Workers[I].FErrorClass <> nil then
      begin
        if Parallel then
        begin
          WriteLn('Error in ', ShownPathFor(FPlan[I].InputFile), ': ', Workers[I].FErrorDetail);
          ExitCode := 1;
        end
        else if ErrorClass = nil then
        begin
          ErrorClass := Workers[I].FErrorClass;
          ErrorMessage := Workers[I].FErrorMessage;
        end;
      end;
      Workers[I].Free;
    end;
  end;
  if ErrorClass <> nil then
  begin
    if ErrorClass = EGocciaBundleFailure then
    begin
      Failure := EGocciaBundleFailure.Create(ErrorMessage);
      raise Failure;
    end;
    raise ErrorClass.Create(ErrorMessage);
  end;
end;

{ TBundlerApp - ExecuteWithPaths }

const
  NEW_DIRECTORY_HINT = 'End the path with "/" to name a directory that does not exist yet.';

procedure TBundlerApp.ExecuteWithPaths(const APaths: TStringList);
var
  I, Jobs: Integer;
  Inputs, Found, Files, StdinNames: TStringList;
  InputRoot: string;
begin
  if FOutputPath.Present and (FOutputPath.Value <> '') and
     not OutputPathIsDirectory and
     ((APaths.Count > 1) or
      ((APaths.Count = 1) and DirectoryExists(APaths[0]))) then
    raise TCLIUsageError.Create(
      '--output must be a directory when compiling multiple files. '
      + NEW_DIRECTORY_HINT);

  if MultifileEnabled and FOutputPath.Present and
     (FOutputPath.Value <> '') and not OutputPathIsDirectory then
    raise TCLIUsageError.Create(
      '--output=<file> cannot be combined with --multifile (an input '
      + 'may expand to multiple sections); pass a directory or omit '
      + '--output. ' + NEW_DIRECTORY_HINT);

  // Use Present rather than the value to catch the bare --source-map
  // form too — see ScriptLoader for the rationale.
  if FSourceMap.Present and MultifileEnabled then
    raise TCLIUsageError.Create(
      '--source-map cannot be combined with --multifile (an input '
      + 'may expand to multiple sections).');

  { Freeze the complete invocation before a worker may write: directory
    discovery, multifile expansion, configs and every output destination. }
  FPlan := nil;
  Inputs := TStringList.Create;
  StdinNames := nil;
  try
    if APaths.Count = 0 then
      Inputs.Add(STDIN_FILE_NAME)
    else
      Inputs.AddStrings(APaths);
    for I := 0 to Inputs.Count - 1 do
    begin
      if (APaths.Count = 0) or IsStdinPath(Inputs[I]) then
      begin
        if not FOutputPath.Present then
          raise TCLIUsageError.Create(
            '--output=<path> is required when compiling from stdin.');
        if MultifileEnabled and not OutputPathIsDirectory then
          raise TCLIUsageError.Create(
            '--output must be a directory when --multifile is set with stdin. '
            + NEW_DIRECTORY_HINT);
        if not MultifileEnabled and OutputPathIsDirectory then
          raise TCLIUsageError.Create(
            '--output must be a file when compiling from stdin.');
        ValidateFileConfig(STDIN_FILE_NAME);
        if StdinNames = nil then
          StdinNames := SplitStdinMultifile(ReadSourceFromStdin);
        AddPlannedFiles(StdinNames, '', True);
        Continue;
      end;
      InputRoot := '';
      if DirectoryExists(Inputs[I]) then
      begin
        InputRoot := Inputs[I];
        Found := FindAllFiles(InputRoot, ScriptExtensions);
      end
      else
      begin
        if not FileExists(Inputs[I]) then
          raise Exception.Create('Path not found: ' + EngineOptions.ShownPath(Inputs[I]));
        Found := TStringList.Create;
        Found.Add(Inputs[I]);
      end;
      try
        Files := ExpandMultifileFiles(Found);
        try
          AddPlannedFiles(Files, InputRoot, False);
        finally
          Files.Free;
        end;
      finally
        Found.Free;
      end;
    end;
    ValidateOutputPlan;
    Jobs := GetJobCount(Length(FPlan));
    if Jobs > 1 then
      WriteLn(SysUtils.Format('Compiling %d files with %d workers', [Length(FPlan), Jobs]));
    EmitFiles(Jobs);
  finally
    StdinNames.Free;
    Inputs.Free;
  end;
end;

{ Entry point }

var
  RunResult: Integer;
begin
  RunResult := TGocciaApplication.RunApplication(TBundlerApp, 'GocciaBundler');
  if RunResult <> 0 then
    ExitCode := RunResult;
end.
