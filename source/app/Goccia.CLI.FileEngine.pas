unit Goccia.CLI.FileEngine;

{ What the CLIs that run files (GocciaRunner, GocciaTestRunner) share for one file's engine: the console
  capture, the file's settings and host config, the file thread's stack, and the import capability over the file's
  module resolution (the node_modules and provider package grants, their audit, and the provider package checks the
  read policy and the module loader ask for, ADR 0122). }

{$I Goccia.inc}

interface

uses
  Classes,
  SysUtils,

  CLI.Options,

  Goccia.Capabilities,
  Goccia.CapabilityAudit,
  Goccia.CLI.ConfigFile,
  Goccia.CLI.FileSettings,
  Goccia.CLI.JSON.Reporter,
  Goccia.CLI.Options,
  Goccia.Embed,
  Goccia.Modules.Resolver,
  Goccia.Packages.Address,
  Goccia.SandboxVirtualFileSystem,
  Goccia.StringBuffer;

type
  { The console of a JSON run, as GocciaRunner's TScriptLoaderConsoleCapture: every line in output, and each
    method's line, without the prefix the console gave it, on its own stream }
  TGocciaConsoleCapture = class
  private
    { each line ended by sLineBreak (AppendLine); a TStringList would hold them as AnsiStrings, which lose a lone surrogate }
    FOutputLines: TStringBuffer;
    FStdoutLines: TStringBuffer;
    FStderrLines: TStringBuffer;
  public
    FileName: string;
    { the directory warnings show files relative to (--hide-paths), '' to show them as they are }
    PathRoot: string;
    { the console's lines go to the capture (a JSON report), are dropped (--silent), or go to stdout; and to the
      --log file through LogLine when it is open }
    Capturing, Silent: Boolean;
    { the capture has no use for StdoutText and StderrText, which stay empty }
    OutputOnly: Boolean;
    { every printed line on stderr, whatever its method: a structured report owns stdout }
    ToStderr: Boolean;
    LogLine: procedure(const AMethod, ALine: string) of object;
    { the engine whose lines these are: what Capturing keeps of them counts against its memory limit }
    Engine: TGocciaEngine;
    procedure Emit(const AMethod, ALine: UnicodeString);
    constructor Create;
    procedure CaptureOutput(const AMethod, ALine: UnicodeString);
    procedure Discard(const AMethod, ALine: UnicodeString);
    { a parse warning as GocciaRunner prints it (PrintPipelineWarnings); FileName set by the runner }
    procedure PrintWarning(const AMessage, ASuggestion: UnicodeString; ALine, AColumn: Integer);
    { an imported module's parse warning, printed as GocciaRunner's module loader prints it }
    procedure PrintModuleWarning(const AFileName, AMessage, ASuggestion: UnicodeString; ALine, AColumn: Integer);
    function OutputText: string;
    function StdoutText: string;
    function StderrText: string;
  end;

  { the import capability over a file's resolution, as TGocciaEngine grants it: node_modules (GrantNodeModules: the
    walk's ceiling when import grants it, a refusal when it is denied, sealed otherwise) and provider packages
    (GrantProviderPackage: an import scope covering the repository, ADR 0122), whose files are checked against
    their pins as they load }
  TGocciaImportGrant = class
  private
    FCapabilities: TGocciaCapabilities;
    procedure AuditOrFail(AKind: TGocciaCapabilityKind; AAllowed: Boolean; const ASubject, AReason: string);
  public
    { the file's engine, which audits each decision (nil: none audited) }
    Engine: TGocciaEngine;
    { the file's resolver, which materializes the provider packages }
    Resolver: TGocciaModuleResolver;
    constructor Create(const ACapabilities: TGocciaCapabilities);
    function Grant(const ASpecifier, AImportingDirectory: string; out ACeiling: string): Boolean;
    procedure GrantProvider(const ASpecifier: string; const AAddress: TGocciaProviderAddress);
    procedure AuditProvider(const AAllowed: Boolean; const ASubject, AReason: string);
    procedure CheckContent(const APath: UnicodeString; const B: RawByteString);
    function ProviderGraph(const APath, AImportingFile, APackageRoot: string): Boolean;
  end;

const
  { reserved, not committed: room for native recursion, more than the main thread usually has }
  FILE_THREAD_STACK = 64 * 1024 * 1024;

{ the host config the preludes read (Goccia.Embed ConfigJson): each switch that is on, under its option's name.
  experimental-ast installs goccia:ast }
function HostConfigJson(const AEngineOptions: TGocciaEngineOptions; const AFileConfig: TConfigEntryArray): UnicodeString;
{ a file's resolved settings on its engine: the language profile, the source type and the per-file limits; on a
  host without sockets, the fetch transport of the host's device when it offers one (Goccia.CLI.FetchDevice) }
procedure ApplySettings(const AEngine: TGocciaEngine; const ASettings: TGocciaFileSettings);
{ a file's time, instruction and stack limits, each where ASettings gives one: the others keep the engine's value,
  so a runner sets its own default first. Apart from ApplySettings because a sandbox run's limits come from its
  host, not the file's settings. }
procedure ApplyLimits(const AEngine: TGocciaEngine; const ASettings: TGocciaFileSettings);
{ --deterministic and its seed for a file, as ResolveSeedFlagOption finds them }
procedure ApplyDeterministic(const AEngine: TGocciaEngine; const AEngineOptions: TGocciaEngineOptions;
  const AFileConfig: TConfigEntryArray);

{ a path a config names, against the config's directory (Goccia.CLI.Application's ConfigInputPath) }
function ConfigInputPath(const AWritten, AConfigPath: string): string;
{ a file's globals (GocciaRunner's ApplyDataGlobalsToEngine): the root config's globals files (AConfigEntries, read
  as the script's), then the command line's, then each --global name=value }
function InjectGlobals(const AEngine: TGocciaEngine; const AConfigEntries: TConfigEntryArray;
  const AGlobalFiles, AInlineGlobals: TRepeatableOption; out AError: string): Boolean;
{ a file's virtual modules (GocciaRunner's ApplyConfiguredVirtualModules): the root config's, the file's own
  config's when it has another, then the command line's }
function DefineVirtualModules(const AEngine: TGocciaEngine; const ARootConfigPath, AFileConfigPath: string;
  const AEngineOptions: TGocciaEngineOptions; out AError: string; const ARootConfigHeld: Boolean;
  const ARootConfigText: string): Boolean;
{ the command line's --modules manifests and --module definitions, the user's own }
function DefineCommandLineVirtualModules(const AEngine: TGocciaEngine; const AEngineOptions: TGocciaEngineOptions;
  out AError: string): Boolean;

{ one file's memory report from its engine's counters and the memory manager's, before and after the file }
function FileMemoryStats(const AStart, AEnd: TGocciaMemoryStats; const AHeapStart, AHeapEnd: THeapStatus):
  TCLIJSONMemoryStats;
{ top-level memory for one or more files: a single enabled entry is returned unchanged (preserving its post-Create
  memory.heap). For multiple files, collections and allocations are summed; at once (AParallel) the engines' heaps
  coexist so their live and peak bytes add up (capped at AWorkers largest peaks), while one after another each heap is
  freed before the next so the peak is the largest and live bytes are the last file's, with memory.heap taken from the
  main thread's memory manager over the run. }
function AggregateMemoryStats(const AStats: array of TCLIJSONMemoryStats; AParallel: Boolean;
  const AHeapStart, AHeapEnd: THeapStatus; AWorkers: Integer = 0): TCLIJSONMemoryStats;

{ GocciaScript's suggestion for a runtime error's message, '' for none }
function RuntimeSuggestion(const AMessage: string): string;
{ a failed run's report as text, as GocciaRunner prints it: the error, its suggestion, where it was thrown and a code
  frame from the file it is in. AEngine says which files the run loaded; AWithheld names a file whose source no
  report shows; AFrameSource: the virtual filesystem a sandbox run's modules come from (nil: the host's files);
  AFrames: a code frame at all; ASuggestions: the host's suggestions; ATimeoutMs and AMaxInstructions: the limits
  a spent one names; ALineBreak: what ends each line }
function FailureText(const AFileName: string; const AResult: TGocciaRunResult; const ASource: TStringList;
  AEngine: TGocciaEngine; const AWithheld: string; const AFrameSource: TSandboxVirtualFileSystem;
  AFrames, ASuggestions, AColor: Boolean; ATimeoutMs, AMaxInstructions: Int64;
  const ALineBreak: string = sLineBreak): string;
{ a run or suite abort as a JSON report's error object (type, message, null line and column, fileName under
  --hide-paths), shared by ErrorInfoOf and GocciaTestRunner's suite aborts }
function AbortErrorInfoOf(const AFileName: string; const AAborted: TGocciaAbort;
  const AErrorText: UnicodeString; const AEngine: TGocciaEngine): TCLIJSONErrorInfo;
{ the run's error as a JSON report's error object (type, message, line, column, fileName under --hide-paths), shared
  by GocciaRunner and GocciaTestRunner so both report the same error fields }
function ErrorInfoOf(const AFileName: string; const AResult: TGocciaRunResult;
  const AEngine: TGocciaEngine): TCLIJSONErrorInfo;
{ after InjectGlobals or DefineVirtualModules failed: whether what the module threw says where it stands, AFailure then
  what FailureText (without frames: the module is host-owned) and ErrorInfoOf report as they report a run's. AError
  becomes the error's name and message when it has one (a refused read's PermissionDenied) and stays as it is
  otherwise. A module that a spent limit stopped has no place, as in a run (AEngine.SetupAborted says which limit). }
function LocatedSetupFailure(const AEngine: TGocciaEngine; var AError: string; out AFailure: TGocciaRunResult): Boolean;
{ after InjectGlobals or DefineVirtualModules failed: whether a spent limit stopped the set-up step
  (AEngine.SetupAborted), AFailure then the abort as a run's result, AError its text and its file the one that spent
  it (AEngine.SetupAbortFile), which FailureText and ErrorInfoOf name in place of the entry }
function SetupAbortOf(const AEngine: TGocciaEngine; const AError: string; out AFailure: TGocciaRunResult): Boolean;

{ after InjectGlobals or DefineVirtualModules failed, for a runner whose file fails with it: raises
  ELocatedSetupFailure for a spent limit (SetupAbortOf) or an error that says where it stands (LocatedSetupFailure),
  else an Exception of AError }
procedure RaiseSetupFailure(const AEngine: TGocciaEngine; const AFileName: string; AError: string);

type
  { a setup failure that says where it stands, for a runner whose file fails with it: the report FailureText gives and
    the error object of a JSON report }
  ELocatedSetupFailure = class(Exception)
  private
    FReport: string;
    FErrorInfo: TCLIJSONErrorInfo;
    FAborted: Boolean;
  public
    constructor CreateFor(const AEngine: TGocciaEngine; const AFileName, AError: string;
      const AFailure: TGocciaRunResult);
    property Report: string read FReport;
    property ErrorInfo: TCLIJSONErrorInfo read FErrorInfo;
    { a spent limit stopped the set-up (SetupAbortOf), not an error it threw }
    property Aborted: Boolean read FAborted;
  end;

implementation

uses
  Math,

  Goccia.CLI.FetchDevice,
  Goccia.ConsoleStreams,
  Goccia.Core,
  Goccia.DiagnosticPaths,
  Goccia.EngineFault,
  Goccia.Error,
  Goccia.Error.Messages,
  Goccia.Error.Suggestions,
  Goccia.FileUtils,
  Goccia.HostAPI,
  Goccia.Packages.Store,
  Goccia.ScriptLoader.Globals,
  Goccia.SourcePipeline,
  Goccia.TextEncoding,
  Goccia.TextSemantics;

function HostConfigJson(const AEngineOptions: TGocciaEngineOptions; const AFileConfig: TConfigEntryArray): UnicodeString;
var
  Flags: UnicodeString;

  procedure Add(const AOption: TFlagOption);
  begin
    if not ResolveFlagOption(AOption, AFileConfig) then
      Exit;
    if Flags <> '' then
      Flags := Flags + ',';
    Flags := Flags + '"' + UnicodeString(AOption.LongName) + '":"true"';
  end;

begin
  Flags := '';
  Add(AEngineOptions.ExperimentalAST);
  Result := '{' + Flags + '}';
end;

procedure ApplySettings(const AEngine: TGocciaEngine;
  const ASettings: TGocciaFileSettings);
var
  Profile: TLangProfile;
begin
  Profile := RecommendedProfile;
  Profile.Asi := cfASI in ASettings.Compatibility;
  Profile.VarDecl := cfVar in ASettings.Compatibility;
  Profile.FuncDecl := cfFunction in ASettings.Compatibility;
  Profile.ForLoop := cfTraditionalFor in ASettings.Compatibility;
  Profile.WhileLoop := cfWhileLoops in ASettings.Compatibility;
  Profile.LooseEq := cfLooseEquality in ASettings.Compatibility;
  Profile.NonStrict := cfNonStrictMode in ASettings.Compatibility;
  Profile.ArgumentsObject := cfArgumentsObject in ASettings.Compatibility;
  Profile.Labels := ASettings.LabelStatements;
  Profile.ForIn := ASettings.ForInLoops;
  Profile.AnnexB := cfAnnexB in ASettings.Compatibility;
  Profile.WarningUnsupported := ASettings.WarningUnsupportedFeatures;
  Profile.StrictTypes := ASettings.StrictTypes;
  Profile.FunctionCtor := ASettings.FunctionConstructor;
  Profile.ShadowRealm := ASettings.ShadowRealm;
  AEngine.Profile := Profile;
  case ASettings.SourceType of
    fstScript: AEngine.SourceKind := gskScript;
    fstModule: AEngine.SourceKind := gskModule;
  else
    AEngine.SourceKind := gskDetect;
  end;
  AEngine.FetchMaxResponseBytes := ASettings.FetchMaxResponseBytes;
  {$IFDEF GOCCIA_NO_SOCKETS}
  { no sockets: fetch() goes through the host's device when it offers one,
    and fails without connecting otherwise (Goccia.CLI.FetchDevice) }
  AEngine.FetchTransport := CreateFetchDeviceTransport;
  {$ENDIF}
  AEngine.InspectDepth := ASettings.InspectDepth;
  AEngine.DiagnosticPathRoot := ASettings.DiagnosticPathRoot;
  AEngine.JSModuleSources := ASettings.ExperimentalJSModuleSource;
  if ASettings.MaxMemorySet then
    AEngine.MaxMemory := ASettings.MaxMemory
  else
    AEngine.MaxMemory := 0;
end;

procedure ApplyLimits(const AEngine: TGocciaEngine; const ASettings: TGocciaFileSettings);
begin
  if ASettings.TimeoutSet then
    AEngine.TimeoutMs := ASettings.Timeout;
  if ASettings.MaxInstructionsSet then
    AEngine.MaxInstructions := ASettings.MaxInstructions;
  { The option's Maximum keeps the depth within Integer; a bound keeps compiled code out (Goccia.VM SetMaxFrames). }
  if ASettings.MaxStackSet then
    AEngine.MaxFrames := Integer(ASettings.MaxStack);
end;

procedure ApplyDeterministic(const AEngine: TGocciaEngine; const AEngineOptions: TGocciaEngineOptions;
  const AFileConfig: TConfigEntryArray);
var
  Seed: Int64;
begin
  AEngine.Deterministic := ResolveSeedFlagOption(AEngineOptions.Deterministic, AFileConfig, Seed);
  AEngine.DeterministicSeed := Seed;
end;

constructor TGocciaConsoleCapture.Create;
begin
  inherited Create;
  FOutputLines := TStringBuffer.Create;
  FStdoutLines := TStringBuffer.Create;
  FStderrLines := TStringBuffer.Create;
end;

function UnformatLine(const AMethod, ALine: string): string;
var
  Prefix: string;
  PrefixStart: Integer;
begin
  Prefix := '';
  if AMethod = 'warn' then
    Prefix := 'Warning: '
  else if AMethod = 'error' then
    Prefix := 'Error: '
  else if AMethod = 'info' then
    Prefix := 'Info: '
  else if AMethod = 'debug' then
    Prefix := 'Debug: '
  else if AMethod = 'trace' then
    Prefix := 'Trace: ';
  if Prefix = '' then
    Exit(ALine);
  PrefixStart := 1;
  while (PrefixStart <= Length(ALine)) and (ALine[PrefixStart] = ' ') do
    Inc(PrefixStart);
  if Copy(ALine, PrefixStart, Length(Prefix)) = Prefix then
    Result := Copy(ALine, 1, PrefixStart - 1) +
      Copy(ALine, PrefixStart + Length(Prefix), MaxInt)
  else
    Result := ALine;
end;

procedure TGocciaConsoleCapture.CaptureOutput(const AMethod, ALine: UnicodeString);
var
  Method, Line: string;

  procedure Keep(var AMethodLines: TStringBuffer; const AText: string);
  var
    Grows: Int64;
  begin
    { before either buffer grows }
    Grows := FOutputLines.GrowthFor(Length(Line) + Length(sLineBreak));
    if not OutputOnly then
      Inc(Grows, AMethodLines.GrowthFor(Length(AText) + Length(sLineBreak)));
    Engine.ChargeHostMemory(Grows);
    FOutputLines.AppendLine(Line);
    if not OutputOnly then
      AMethodLines.AppendLine(AText);
  end;

begin
  { the text the console writes: each unpaired surrogate as U+FFFD, which the report's JSON would otherwise
    escape as \uD800 }
  Method := AMethod;
  Line := ToWellFormedUTF16(ALine);
  if ConsoleMethodWritesToStderr(Method) then
    Keep(FStderrLines, UnformatLine(Method, Line))
  else
    Keep(FStdoutLines, UnformatLine(Method, Line));
end;

{ --silent }
procedure TGocciaConsoleCapture.Discard(const AMethod, ALine: UnicodeString);
begin
end;

procedure TGocciaConsoleCapture.Emit(const AMethod, ALine: UnicodeString);
begin
  { the line as it is: the --log writer and the output's encoder write an unpaired surrogate as U+FFFD, which an
    explicit UTF8Encode would drop }
  if Assigned(LogLine) then
    LogLine(AMethod, ALine);
  if Capturing then
    CaptureOutput(AMethod, ALine)
  else if not Silent then
    WriteConsoleLine(ToStderr or ConsoleMethodWritesToStderr(string(AMethod)), ALine);
end;

procedure TGocciaConsoleCapture.PrintWarning(const AMessage, ASuggestion: UnicodeString;
  ALine, AColumn: Integer);
begin
  WriteLn('Warning: ', AMessage);
  if ASuggestion <> '' then
    WriteLn('  Suggestion: ', ASuggestion);
  WriteLn(Format('  --> %s:%d:%d', [HiddenDiagnosticPath(FileName, PathRoot), ALine, AColumn]));
end;

procedure TGocciaConsoleCapture.PrintModuleWarning(const AFileName, AMessage, ASuggestion: UnicodeString;
  ALine, AColumn: Integer);
begin
  WriteLn('Warning: ', AMessage);
  if ASuggestion <> '' then
    WriteLn('  Suggestion: ', ASuggestion);
  WriteLn(Format('  --> %s:%d:%d', [HiddenDiagnosticPath(AFileName, PathRoot), ALine, AColumn]));
end;

function TGocciaConsoleCapture.OutputText: string;
begin
  Result := FOutputLines.ToString;
end;

function TGocciaConsoleCapture.StdoutText: string;
begin
  Result := FStdoutLines.ToString;
end;

function TGocciaConsoleCapture.StderrText: string;
begin
  Result := FStderrLines.ToString;
end;

constructor TGocciaImportGrant.Create(const ACapabilities: TGocciaCapabilities);
begin
  inherited Create;
  FCapabilities := ACapabilities;
end;

{ every decision is audited, as GocciaRunner's grants do; a log that cannot be written ends the run }
procedure TGocciaImportGrant.AuditOrFail(AKind: TGocciaCapabilityKind; AAllowed: Boolean;
  const ASubject, AReason: string);
begin
  if Assigned(Engine) and not Engine.Audit(AKind, AAllowed, ASubject, AReason) then
    raise EGocciaCapabilityAuditDeliveryError.Create('capability audit delivery failed');
end;

function TGocciaImportGrant.Grant(const ASpecifier, AImportingDirectory: string;
  out ACeiling: string): Boolean;
var
  Reason: string;
begin
  Result := FCapabilities.NodeModulesCeiling(AImportingDirectory, ACeiling);
  if Result then
  begin
    if ACeiling = '' then
      Reason := 'node_modules walk is unbounded'
    else
      Reason := 'node_modules walk is bounded by ' + ACeiling;
    AuditOrFail(gckImportNodeModules, True, ASpecifier, Reason);
    Exit;
  end;
  AuditOrFail(gckImportNodeModules, False, ASpecifier, 'the import capability does not grant node_modules here');
  { an outright deny refuses; a capability never granted keeps the sealed resolution's message }
  if FCapabilities.DeniesNodeModules(AImportingDirectory) then
    raise EGocciaPermissionDenied.CreateDenied(CapabilityName(gcImport), ASpecifier,
      'node_modules resolution is denied for ' + ShownHostPath(AImportingDirectory));
end;

{ a provider import needs an import scope covering its repository: github, github:<owner> or
  github:<owner>/<repo>; the PermissionDenied names the package, the suggestion the grants that would cover it or
  the deny that refused it }
procedure TGocciaImportGrant.GrantProvider(const ASpecifier: string; const AAddress: TGocciaProviderAddress);
var
  DenyScope, Owner, Suggestion: string;
begin
  if FCapabilities.AllowsProviderPackage(IMPORT_PROVIDER_GITHUB, AAddress.Owner, AAddress.Repository) then
  begin
    AuditOrFail(gckImportProvider, True, AAddress.PackageKey, 'the import capability covers ' + AAddress.ScopeText);
    Exit;
  end;
  if FCapabilities.ProviderPackageDenyScope(IMPORT_PROVIDER_GITHUB, AAddress.Owner, AAddress.Repository,
     DenyScope) then
  begin
    if DenyScope = '' then
      Suggestion := 'refused by an unscoped import deny'
    else
      Suggestion := 'refused by the import deny ' + DenyScope;
    AuditOrFail(gckImportProvider, False, AAddress.PackageKey, Suggestion);
  end
  else
  begin
    Owner := LowerCase(GITHUB_PROVIDER_PREFIX + AAddress.Owner);
    Suggestion := Format(SSuggestProviderImportNotGranted, [AAddress.ScopeText, AAddress.ScopeText, Owner]);
    AuditOrFail(gckImportProvider, False, AAddress.PackageKey,
      'the import capability does not cover ' + AAddress.ScopeText);
  end;
  raise EGocciaPermissionDenied.CreateDenied(CapabilityName(gcImport), AAddress.PackageKey, Suggestion);
end;

{ the package store's decisions: a pin it verified or refused }
procedure TGocciaImportGrant.AuditProvider(const AAllowed: Boolean; const ASubject, AReason: string);
begin
  AuditOrFail(gckImportProvider, AAllowed, ASubject, AReason);
end;

{ GocciaScript's IsProviderGraphPath: a file of a materialized package, reached through the package's import-map
  entry or imported by one of its own files }
function TGocciaImportGrant.ProviderGraph(const APath, AImportingFile, APackageRoot: string): Boolean;
var
  Package: TGocciaMaterializedPackage;
  RelativePath: string;
begin
  Result := False;
  if (APath = '') or not Assigned(Resolver) or not Assigned(Resolver.ProviderPackages) then
    Exit;
  Package := Resolver.ProviderPackages.FindPackage(APath, RelativePath);
  if not Assigned(Package) then
    Exit;
  Result := ((APackageRoot <> '') and (ExcludeTrailingPathDelimiter(APackageRoot) = Package.Root)) or
    ((AImportingFile <> '') and (Resolver.ProviderPackages.FindPackage(AImportingFile, RelativePath) = Package));
end;

{ verify on load: the bytes compiled are the bytes hashed }
procedure TGocciaImportGrant.CheckContent(const APath: UnicodeString; const B: RawByteString);
var
  HostPath: string;
  Bytes: TBytes;
begin
  if not Assigned(Resolver) then
    Exit;
  HostPath := APath;
  if not Resolver.IsProviderPackagePath(HostPath) then
    Exit;
  SetLength(Bytes, Length(B));
  if Length(B) > 0 then
    Move(B[1], Bytes[0], Length(B));
  Resolver.VerifyProviderContent(HostPath, Bytes);
end;

function IsAbsoluteFilePath(const APath: string): Boolean;
begin
  Result := (APath <> '') and ((APath[1] = PathDelim) or
    ((Length(APath) >= 2) and (APath[2] = ':')));
end;

{ a path a config names, against the config's directory (Goccia.CLI.Application's ConfigInputPath) }
function ConfigInputPath(const AWritten, AConfigPath: string): string;
begin
  if IsAbsoluteFilePath(AWritten) then
    Result := ExpandHostFileName(AWritten)
  else
    Result := ExpandHostFileName(IncludeTrailingPathDelimiter(
      ExtractFileDir(AConfigPath)) + AWritten);
end;

{ the file at APath; an error names it as diagnostics show it under ARoot (--hide-paths) }
function ReadFileUnicode(const APath, ARoot: string): UnicodeString;
var
  Lines: TStringList;
  Bytes: TBytesStream;
begin
  { A host call reads a name only up to an embedded NUL, and a conversion
    drops an unpaired surrogate or puts U+FFFD in its place, so such a path
    would read another file (ADR 0296, ADR 0372). }
  if HostPathIsMalformed(APath) then
    raise HostPathMalformedOpenError(HiddenDiagnosticPath(APath, ARoot));
  Lines := TStringList.Create;
  Bytes := nil;
  try
    try
      { read to the end, which a pipe has only once (TStrings.LoadFromFile
        stops at a pipe's first short read) }
      Bytes := TBytesStream.Create(ReadFileBytes(APath));
    except
      on E: EStreamError do
      begin
        E.Message := MessageNamingFileAs(E.Message, APath, HiddenDiagnosticPath(APath, ARoot));
        raise;
      end;
    end;
    Lines.LoadFromStream(Bytes);
    Result := UTF8DecodeKeepingNoncharacters(Lines.Text);
  finally
    Bytes.Free;
    Lines.Free;
  end;
end;

{ GocciaRunner's globals (ApplyDataGlobalsToEngine): the root config's globals files, then the command line's, then
  each --global name=value. A globals module (a .js file) gives its named exports. }
function InjectGlobals(const AEngine: TGocciaEngine; const AConfigEntries: TConfigEntryArray;
  const AGlobalFiles, AInlineGlobals: TRepeatableOption; out AError: string): Boolean;
var
  Entries: TConfigEntryArray;
  I: Integer;
  Path: string;
  Pair: TScriptLoaderGlobalPair;
  Err: UnicodeString;
begin
  Result := False;
  AError := '';
  Err := '';
  Entries := AConfigEntries;
  { a config's globals are read as the script's: under its read capability, a module evaluated in its engine }
  AEngine.BeginGuestLoads;
  try
    for I := 0 to High(Entries) do
    begin
      Path := ConfigInputPath(Entries[I].Value, Entries[I].SourcePath);
      { judged against the config that names it (an extends base names its own files) }
      AEngine.GuestScope(ExtractFileDir(ExpandFileName(Entries[I].SourcePath)));
      if IsStructuredGlobalsFile(Path) then
      begin
        if not AEngine.GuestReadAllowed(UnicodeString(Path), Err) or
           not AEngine.InjectDataGlobals(ReadFileUnicode(Path, AEngine.DiagnosticPathRoot),
           UnicodeString(ExtractFileExt(Path)),
           UnicodeString(Path), Err) then
        begin
          AError := ToWellFormedUTF16(Err);
          Exit;
        end;
      end
      else if not AEngine.InjectModuleGlobals(Path, Err) then
      begin
        AError := ToWellFormedUTF16(Err);
        Exit;
      end;
    end;
  finally
    AEngine.EndGuestLoads;
  end;
  if AGlobalFiles.FromCommandLine then
    for I := 0 to AGlobalFiles.Values.Count - 1 do
    begin
      Path := AGlobalFiles.Values[I];
      if IsStructuredGlobalsFile(Path) then
      begin
        if not AEngine.InjectDataGlobals(ReadFileUnicode(Path, AEngine.DiagnosticPathRoot),
           UnicodeString(ExtractFileExt(Path)),
           UnicodeString(Path), Err) then
        begin
          AError := ToWellFormedUTF16(Err);
          Exit;
        end;
      end
      { a globals module: its named exports, evaluated in the script's engine }
      else if not AEngine.InjectModuleGlobals(Path, Err) then
      begin
        AError := ToWellFormedUTF16(Err);
        Exit;
      end;
    end;
  for I := 0 to AInlineGlobals.Values.Count - 1 do
  begin
    Pair := ParseGlobalPair(AInlineGlobals.Values[I]);
    if not AEngine.InjectInlineGlobal(Pair.Key, Pair.ValueText, Err) then
    begin
      AError := ToWellFormedUTF16(Err);
      Exit;
    end;
  end;
  Result := True;
end;

{ GocciaRunner's virtual modules (ApplyConfiguredVirtualModules): the root config's, the file's own config's when
  it has another, then the command line's --modules manifests, which may be JavaScript or TypeScript modules, and
  --module definitions. A root config the application holds the text of (ARootConfigHeld: a pipe, which
  cannot be read again) is defined from that text. }
function DefineVirtualModules(const AEngine: TGocciaEngine; const ARootConfigPath, AFileConfigPath: string;
  const AEngineOptions: TGocciaEngineOptions; out AError: string; const ARootConfigHeld: Boolean;
  const ARootConfigText: string): Boolean;
var
  Err: UnicodeString;
  Defined: Boolean;
begin
  Result := False;
  AError := '';
  Err := '';
  { a config's manifests are read as the script's, under its read capability }
  AEngine.BeginGuestLoads;
  try
    if ARootConfigPath <> '' then
    begin
      if ARootConfigHeld then
        Defined := AEngine.DefineConfigVirtualModulesFromBytes(ARootConfigPath, RawByteString(ARootConfigText), Err)
      else
        Defined := AEngine.DefineConfigVirtualModules(ARootConfigPath, Err);
      if not Defined then
      begin
        AError := ToWellFormedUTF16(Err);
        Exit;
      end;
    end;
    { a file's own config is found by discovery, which takes regular files only }
    if (AFileConfigPath <> '') and
       (ExpandFileName(AFileConfigPath) <> ExpandFileName(ARootConfigPath)) and
       not AEngine.DefineConfigVirtualModules(AFileConfigPath, Err) then
    begin
      AError := ToWellFormedUTF16(Err);
      Exit;
    end;
  finally
    AEngine.EndGuestLoads;
  end;
  Result := DefineCommandLineVirtualModules(AEngine, AEngineOptions, AError);
end;

{ the command line's --modules manifests and --module definitions, the user's own (sandbox mode applies these and
  not a config's) }
function DefineCommandLineVirtualModules(const AEngine: TGocciaEngine; const AEngineOptions: TGocciaEngineOptions;
  out AError: string): Boolean;
var
  I: Integer;
  Path, Ext: string;
  Err: UnicodeString;
begin
  Result := False;
  AError := '';
  Err := '';
  if AEngineOptions.ModuleManifests.FromCommandLine then
    for I := 0 to AEngineOptions.ModuleManifests.Values.Count - 1 do
    begin
      Path := ExpandFileName(AEngineOptions.ModuleManifests.Values[I]);
      Ext := LowerCase(ExtractFileExt(Path));
      if (Ext = '.js') or (Ext = '.mjs') or (Ext = '.ts') or (Ext = '.mts') then
      begin
        if not AEngine.DefineModuleManifestVirtualModules(Path, Err) then
        begin
          AError := ToWellFormedUTF16(Err);
          Exit;
        end;
      end
      else if not AEngine.DefineManifestVirtualModules(Path, Err) then
      begin
        AError := ToWellFormedUTF16(Err);
        Exit;
      end;
    end;
  if AEngineOptions.ModuleDefinitions.FromCommandLine then
    for I := 0 to AEngineOptions.ModuleDefinitions.Values.Count - 1 do
      if not AEngine.DefineInlineVirtualModule(AEngineOptions.ModuleDefinitions.Values[I],
         HostCurrentDirectory, Err) then
      begin
        AError := ToWellFormedUTF16(Err);
        Exit;
      end;
  Result := True;
end;

function FileMemoryStats(const AStart, AEnd: TGocciaMemoryStats;
  const AHeapStart, AHeapEnd: THeapStatus): TCLIJSONMemoryStats;
begin
  Result := DefaultCLIJSONMemoryStats;
  Result.Enabled := True;
  Result.GCStartBytes := AStart.LiveBytes;
  Result.GCEndBytes := AEnd.LiveBytes;
  Result.GCLiveBytes := AEnd.LiveBytes;
  Result.GCPeakBytes := AEnd.PeakLiveBytes;
  Result.GCDeltaBytes := AEnd.LiveBytes - AStart.LiveBytes;
  Result.GCAllocatedDuringRunBytes := AEnd.AllocatedBytes - AStart.AllocatedBytes;
  Result.GCMaxBytes := AEnd.LimitBytes;
  Result.GCCollections := AEnd.Collections - AStart.Collections;
  Result.HeapStartAllocatedBytes := Int64(AHeapStart.TotalAllocated);
  Result.HeapEndAllocatedBytes := Int64(AHeapEnd.TotalAllocated);
  Result.HeapDeltaAllocatedBytes := Result.HeapEndAllocatedBytes - Result.HeapStartAllocatedBytes;
  Result.HeapStartFreeBytes := Int64(AHeapStart.TotalFree);
  Result.HeapEndFreeBytes := Int64(AHeapEnd.TotalFree);
  Result.HeapDeltaFreeBytes := Result.HeapEndFreeBytes - Result.HeapStartFreeBytes;
end;

{ the sum of the K largest peaks among the enabled stats }
function LargestSum(const AStats: array of TCLIJSONMemoryStats; K: Integer): Int64;
var
  Peaks: array of Int64;
  I, J, N: Integer;
  T: Int64;
begin
  SetLength(Peaks, Length(AStats));
  N := 0;
  for I := 0 to High(AStats) do
    if AStats[I].Enabled then
    begin
      Peaks[N] := AStats[I].GCPeakBytes;
      Inc(N);
    end;
  for I := 1 to N - 1 do
  begin
    T := Peaks[I];
    J := I - 1;
    while (J >= 0) and (Peaks[J] < T) do
    begin
      Peaks[J + 1] := Peaks[J];
      Dec(J);
    end;
    Peaks[J + 1] := T;
  end;
  Result := 0;
  for I := 0 to Min(K, N) - 1 do
    Inc(Result, Peaks[I]);
end;

function AggregateMemoryStats(const AStats: array of TCLIJSONMemoryStats; AParallel: Boolean;
  const AHeapStart, AHeapEnd: THeapStatus; AWorkers: Integer = 0): TCLIJSONMemoryStats;
var
  I: Integer;
  First: Boolean;
begin
  { a single file already captured its own engine and thread heap counters over the post-Create span }
  if (Length(AStats) = 1) and AStats[0].Enabled then
  begin
    Result := AStats[0];
    Exit;
  end;
  Result := DefaultCLIJSONMemoryStats;
  First := True;
  for I := 0 to High(AStats) do
  begin
    if not AStats[I].Enabled then
      Continue;
    if First or AParallel then
    begin
      if First then
        Result := AStats[I]
      else
        Result := CombineCLIJSONMemoryStats(Result, AStats[I], True);
    end
    else
    begin
      Inc(Result.GCAllocatedDuringRunBytes, AStats[I].GCAllocatedDuringRunBytes);
      Inc(Result.GCCollections, AStats[I].GCCollections);
      if AStats[I].GCPeakBytes > Result.GCPeakBytes then
        Result.GCPeakBytes := AStats[I].GCPeakBytes;
      if AStats[I].GCMaxBytes > Result.GCMaxBytes then
        Result.GCMaxBytes := AStats[I].GCMaxBytes;
      Result.GCEndBytes := AStats[I].GCEndBytes;
      Result.GCLiveBytes := AStats[I].GCLiveBytes;
      Result.GCDeltaBytes := Result.GCEndBytes - Result.GCStartBytes;
    end;
    First := False;
  end;
  { at most AWorkers engines live at once: the peak is the largest AWorkers files' peaks together, not every
    file's }
  if AParallel and (AWorkers > 0) and (Length(AStats) > AWorkers) then
    Result.GCPeakBytes := LargestSum(AStats, AWorkers);
  Result.Enabled := True;
  Result.HeapStartAllocatedBytes := Int64(AHeapStart.TotalAllocated);
  Result.HeapEndAllocatedBytes := Int64(AHeapEnd.TotalAllocated);
  Result.HeapDeltaAllocatedBytes := Result.HeapEndAllocatedBytes - Result.HeapStartAllocatedBytes;
  Result.HeapStartFreeBytes := Int64(AHeapStart.TotalFree);
  Result.HeapEndFreeBytes := Int64(AHeapEnd.TotalFree);
  Result.HeapDeltaFreeBytes := Result.HeapEndFreeBytes - Result.HeapStartFreeBytes;
end;

{$I GocciaRunner.Suggestions.inc}

{ whether a %s, %d or %x placeholder starts at AIndex of a template (scripts/check-runtime-suggestions.ts reads them
  with the same /%[sdx]/) }
function IsPlaceholderAt(const ATemplate: string; const AIndex: Integer): Boolean;
begin
  Result := (AIndex < Length(ATemplate)) and (ATemplate[AIndex] = '%') and CharInSet(ATemplate[AIndex + 1], ['s', 'd', 'x']);
end;

{ Msg is Template with each %s, %d or %x standing for any text }
function TemplateMatches(const ATemplate, AMsg: string): Boolean;
var
  T, M, StarT, StarM: Integer;
begin
  T := 1;
  M := 1;
  StarT := 0;
  StarM := 0;
  while M <= Length(AMsg) do
  begin
    if IsPlaceholderAt(ATemplate, T) then
    begin
      Inc(T, 2);
      StarT := T;
      StarM := M;
    end
    else if (T <= Length(ATemplate)) and (ATemplate[T] = AMsg[M]) then
    begin
      Inc(T);
      Inc(M);
    end
    else if StarT > 0 then
    begin
      Inc(StarM);
      M := StarM;
      T := StarT;
    end
    else
      Exit(False);
  end;
  while IsPlaceholderAt(ATemplate, T) do
    Inc(T, 2);
  Result := T > Length(ATemplate);
end;

{ the text of a template besides its %s, %d and %x placeholders, as a length }
function TemplateTextLength(const ATemplate: string): Integer;
var
  I: Integer;
begin
  Result := Length(ATemplate);
  for I := 1 to Length(ATemplate) - 1 do
    if IsPlaceholderAt(ATemplate, I) then
      Dec(Result, 2);
end;

{ GocciaScript's suggestion for a runtime error's message, '' for none: the row of the most specific template that
  matches it, the one with the most text besides its placeholders ('Symbol is not a constructor' before
  '%s is not a constructor'); the first such row on a tie }
function RuntimeSuggestion(const AMessage: string): string;
var
  I, Best, BestLength, TextLength: Integer;
begin
  Best := -1;
  BestLength := -1;
  for I := Low(RUNTIME_SUGGESTIONS) to High(RUNTIME_SUGGESTIONS) do
    if TemplateMatches(RUNTIME_SUGGESTIONS[I, 0], AMessage) then
    begin
      TextLength := TemplateTextLength(RUNTIME_SUGGESTIONS[I, 0]);
      if TextLength > BestLength then
      begin
        Best := I;
        BestLength := TextLength;
      end;
    end;
  if Best < 0 then
    Exit('');
  Result := RUNTIME_SUGGESTIONS[Best, 1];
end;

{ the key a module of APath is loaded under: a sandbox run's paths (AFrameSource assigned) are its own, rooted at /,
  as the sandbox's resolver keeps them; ExpandFileName would put a Windows drive in front of one }
function PathKey(const APath: string; const AFrameSource: TSandboxVirtualFileSystem): string;
begin
  if Assigned(AFrameSource) then
    Result := APath
  else
    Result := ExpandFileName(APath);
end;

{ The failed run's report as text (WriteLn prints it as GocciaRunner does). AEngine: the run's engine, which says
  which files it loaded; AWithheld: a file whose source no report shows (the host environment's provider);
  AFrameSource: the virtual filesystem a sandbox run's modules are read from (nil: the host's files); AFrames: a
  code frame from the source (a sandbox child's error shows only the location); ASuggestions: the host's
  suggestions (meant for the host, not for a sandbox child's caller). }
function FailureText(const AFileName: string; const AResult: TGocciaRunResult; const ASource: TStringList;
  AEngine: TGocciaEngine; const AWithheld: string; const AFrameSource: TSandboxVirtualFileSystem;
  AFrames, ASuggestions, AColor: Boolean; ATimeoutMs, AMaxInstructions: Int64;
  const ALineBreak: string = sLineBreak): string;
var
  Name, Suggestion, ErrorPath, FramePath, Resolved, Root: string;
  Source, Loaded: TStringList;
begin
  { under --hide-paths the paths the report prints are shown relative to the root (Goccia.DiagnosticPaths); the
    code frame is still found by the real ones }
  Root := '';
  if Assigned(AEngine) and not Assigned(AFrameSource) then
    Root := AEngine.DiagnosticPathRoot;
  case AResult.Aborted of
    gaTimeout:
      Result := Format('Fatal error: file timed out after %dms', [ATimeoutMs]);
    gaInstructionLimit:
      Result := Format('Fatal error: Execution exceeded instruction limit of %d', [AMaxInstructions]);
    gaMemoryLimit, gaHostAbort:
      Result := 'Fatal error: ' + ToWellFormedUTF16(AResult.ErrorText);
  end;
  if AResult.Aborted <> gaNone then
  begin
    { a limit a set-up step spent is followed by the file that spent it (SetupAbortOf) }
    if AResult.ErrorFile <> '' then
      Result := Result + ALineBreak + '  --> ' + HiddenDiagnosticPath(AResult.ErrorFile, Root);
    Exit;
  end;
  if not AResult.ErrorIsError then
    Exit(ToWellFormedUTF16(AResult.ErrorMessage));
  Name := ToWellFormedUTF16(AResult.ErrorName);
  if Name = '' then
    Name := 'Error';
  { a static import that did not load, located at its declaration (FormatHostErrorDiagnostic: no code frame) }
  if AResult.ErrorResolvedPath <> '' then
  begin
    { a virtual module's address can be a bare name, which HiddenDiagnosticPath takes for a file of that name }
    Resolved := AResult.ErrorResolvedPath;
    if IsAbsoluteHostPath(Resolved) then
      Resolved := HiddenDiagnosticPath(Resolved, Root);
    Exit(FormatErrorWithSourceContext(Name, ToWellFormedUTF16(AResult.ErrorText),
      HiddenDiagnosticPath(AResult.ErrorFile, Root), AResult.ErrorLine, AResult.ErrorColumn, nil, AColor,
      '', 1, ALineBreak) + '  Resolved to: ' + Resolved + ALineBreak);
  end;
  Suggestion := '';
  if ASuggestions then
  begin
    Suggestion := ToWellFormedUTF16(AResult.ErrorSuggestion);
    if Suggestion = '' then
      Suggestion := RuntimeSuggestion(ToWellFormedUTF16(AResult.ErrorText));
  end;
  if AResult.ErrorLine > 0 then
  begin
    { the code frame from the file the error is in: an imported module's own source, never a file the entry's run
      did not load as a module (a thrown value's stack can name any path; a module the host evaluated first, such
      as a globals module or the host environment's provider, keeps its source) }
    Source := nil;
    if AFrames then
      Source := ASource;
    Loaded := nil;
    ErrorPath := AResult.ErrorFile;
    if (ErrorPath <> '') and (ErrorPath <> AFileName) and
       (PathKey(ErrorPath, AFrameSource) <> PathKey(AFileName, AFrameSource)) then
    begin
      Source := nil;
      FramePath := '';
      if AFrames then
        FramePath := UTF8Encode(AEngine.ModuleSourcePath(UnicodeString(PathKey(ErrorPath, AFrameSource))));
      if (FramePath <> '') and ((AWithheld = '') or (PathKey(ErrorPath, AFrameSource) <> AWithheld)) then
      begin
        try
          { the file's text as UTF-8, as the module was read, not through the system code page;
            skip non-regular host paths such as pipes so reporting an error never hangs waiting for a second writer }
          if Assigned(AFrameSource) then
            Loaded := CreateFileTextLines(AFrameSource.SnapshotReadAllText(FramePath))
          else if HostPathNamesRegularFile(FramePath) then
            Loaded := CreateFileTextLines(ReadUTF8FileText(FramePath));
          Source := Loaded;
        except
          on E: Exception do
          begin
            if IsEngineFault(E) then
              AbortOnEngineFault(FramePath, E);
            FreeAndNil(Loaded);
            Source := nil;
          end;
        end;
      end;
    end;
    try
      Result := FormatErrorWithSourceContext(Name, ToWellFormedUTF16(AResult.ErrorText),
        HiddenDiagnosticPath(ErrorPath, Root), AResult.ErrorLine, AResult.ErrorColumn,
        Source, AColor, Suggestion, 1, ALineBreak);
    finally
      Loaded.Free;
    end;
  end
  else if AResult.ErrorText <> '' then
    Result := Name + ': ' + ToWellFormedUTF16(AResult.ErrorText)
  else
    Result := Name;
end;

function AbortErrorInfoOf(const AFileName: string; const AAborted: TGocciaAbort;
  const AErrorText: UnicodeString; const AEngine: TGocciaEngine): TCLIJSONErrorInfo;
begin
  Result := DefaultCLIJSONErrorInfo;
  { under --hide-paths the file is named as a diagnostic names it (Goccia.DiagnosticPaths), on every way out }
  Result.FileName := HiddenDiagnosticPath(AFileName, AEngine.DiagnosticPathRoot);
  case AAborted of
    gaTimeout:
      begin
        Result.ErrorType := 'TimeoutError';
        Result.Message := Format('file timed out after %dms', [AEngine.TimeoutMs]);
      end;
    gaInstructionLimit:
      begin
        Result.ErrorType := 'InstructionLimitError';
        Result.Message := Format('Execution exceeded instruction limit of %d',
          [AEngine.MaxInstructions]);
      end;
    gaMemoryLimit:
      begin
        { GocciaRunner's name for the refusal no script can catch (TGocciaMemoryLimitError) }
        Result.ErrorType := 'MemoryLimitError';
        Result.Message := ToWellFormedUTF16(AErrorText);
      end;
    gaHostAbort:
      begin
        { the only host abort: the audit log could not be written (GocciaRunner's delivery error) }
        Result.ErrorType := 'EGocciaCapabilityAuditDeliveryError';
        Result.Message := ToWellFormedUTF16(AErrorText);
      end;
  end;
end;

function ErrorInfoOf(const AFileName: string; const AResult: TGocciaRunResult;
  const AEngine: TGocciaEngine): TCLIJSONErrorInfo;
begin
  { a limit a set-up step spent names the file that spent it (SetupAbortOf); an entry's names the entry }
  if AResult.Aborted <> gaNone then
    if AResult.ErrorFile <> '' then
      Exit(AbortErrorInfoOf(AResult.ErrorFile, AResult.Aborted, AResult.ErrorText, AEngine))
    else
      Exit(AbortErrorInfoOf(AFileName, AResult.Aborted, AResult.ErrorText, AEngine));
  Result := DefaultCLIJSONErrorInfo;
  { under --hide-paths the file is named as a diagnostic names it (Goccia.DiagnosticPaths), on every way out }
  Result.FileName := HiddenDiagnosticPath(AFileName, AEngine.DiagnosticPathRoot);
  if not AResult.ErrorIsError then
  begin
    { a thrown value that is not an error has no location; report the same text as FailureText }
    Result.ErrorType := 'Error';
    Result.Message := ToWellFormedUTF16(AResult.ErrorMessage);
    Exit;
  end;
  Result.ErrorType := ToWellFormedUTF16(AResult.ErrorName);
  if Result.ErrorType = '' then
    Result.ErrorType := 'Error';
  Result.Message := ToWellFormedUTF16(AResult.ErrorText);
  if AResult.ErrorFile <> '' then
    Result.FileName := AResult.ErrorFile;
  { under --hide-paths the file is named as a diagnostic names it (Goccia.DiagnosticPaths) }
  Result.FileName := HiddenDiagnosticPath(Result.FileName, AEngine.DiagnosticPathRoot);
  Result.Line := AResult.ErrorLine;
  Result.Column := AResult.ErrorColumn;
end;

function LocatedSetupFailure(const AEngine: TGocciaEngine; var AError: string; out AFailure: TGocciaRunResult): Boolean;
begin
  AFailure := Default(TGocciaRunResult);
  if AEngine.SetupAborted <> gaNone then
    Exit(False);
  if not AEngine.DescribeHostError(AFailure) or not AFailure.ErrorIsError then
    Exit(False);
  if AFailure.ErrorName <> '' then
    AError := ToWellFormedUTF16(AFailure.ErrorName) + ': ' + ToWellFormedUTF16(AFailure.ErrorText);
  Result := AFailure.ErrorLine > 0;
end;

function SetupAbortOf(const AEngine: TGocciaEngine; const AError: string; out AFailure: TGocciaRunResult): Boolean;
begin
  AFailure := Default(TGocciaRunResult);
  Result := AEngine.SetupAborted <> gaNone;
  if not Result then
    Exit;
  AFailure.Aborted := AEngine.SetupAborted;
  AFailure.ErrorText := UnicodeString(AError);
  AFailure.ErrorFile := AEngine.SetupAbortFile;
end;

procedure RaiseSetupFailure(const AEngine: TGocciaEngine; const AFileName: string; AError: string);
var Failure: TGocciaRunResult;
begin
  if SetupAbortOf(AEngine, AError, Failure) then
    raise ELocatedSetupFailure.CreateFor(AEngine, AFileName, ErrorInfoOf(AFileName, Failure, AEngine).Message,
      Failure);
  if LocatedSetupFailure(AEngine, AError, Failure) then
    raise ELocatedSetupFailure.CreateFor(AEngine, AFileName, AError, Failure);
  raise Exception.Create(AError);
end;

constructor ELocatedSetupFailure.CreateFor(const AEngine: TGocciaEngine; const AFileName, AError: string;
  const AFailure: TGocciaRunResult);
begin
  inherited Create(AError);
  FReport := FailureText(AFileName, AFailure, nil, AEngine, '', nil, False, True, False, AEngine.TimeoutMs,
    AEngine.MaxInstructions);
  FErrorInfo := ErrorInfoOf(AFileName, AFailure, AEngine);
  FAborted := AFailure.Aborted <> gaNone;
end;

end.
