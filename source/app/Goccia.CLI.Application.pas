unit Goccia.CLI.Application;

{$I Goccia.inc}

interface

uses
  Classes,
  SysUtils,

  CLI.Options,

  Goccia.Application,
  Goccia.Capabilities,
  Goccia.CapabilityAudit,
  Goccia.CLI.Arguments,
  Goccia.CLI.ConfigFile,
  Goccia.CLI.FileSettings,
  Goccia.CLI.Options,
  Goccia.CLI.OptionTraits,
  Goccia.CLI.Permissions,
  Goccia.CLI.StandardDescriptors,
  Goccia.CLI.Stdin,
  Goccia.CLI.Trust,
  Goccia.CriticalSections,
  Goccia.Modules.Resolver,
  Goccia.ScriptLoader.SourceRegistry;

type
  TGocciaCLIApplication = class(TGocciaApplication)
  private
    FHelp: TFlagOption;
    FJobs: TIntegerOption;
    FLog: TStringOption;
    FAuditLog: TStringOption;
    FMultifile: TFlagOption;
    FConfig: TStringOption;
    { The --log file, written through a buffer so a chatty script does not
      cost a write per line; flushed when full and when the log closes. }
    FLogStream: TStream;
    FLogBuffer: TBytes;
    FLogBuffered: Integer;
    FLogLock: TGocciaCriticalSection;
    FLogFileOpen: Boolean;
    FAuditLogStream: TStream;
    FAuditLogLock: TGocciaCriticalSection;
    FAuditLogOpen: Boolean;
    FEngineOptions: TGocciaEngineOptions;
    FCoverageOptions: TGocciaCoverageOptions;
    FProfilerOptions: TGocciaProfilerOptions;
    FSandboxOptions: TGocciaSandboxOptions;
    FOwnedOptions: TOptionList;
    FAllOptions: TOptionArray;
    FSourceRegistry: TGocciaSourceRegistry;
    FRootConfigPath: string;
    FRootConfigKey: string;
    FRootConfigExplicit: Boolean;
    FRootConfigEntries: TConfigEntryArray;
    FRootConfigHeld: Boolean;
    FRootConfigText: string;
    FWarnLock: TGocciaCriticalSection;
    FWarned: TStringList;
    FTrust: TRepeatableOption;
    FUntrust: TRepeatableOption;
    FListTrusted: TFlagOption;
    FYes: TFlagOption;
    FAcceptConfigPermissions: TFlagOption;
    FIgnoreConfigPermissions: TFlagOption;
    FTrustStore: TStringOption;
    FTrustGate: TGocciaConfigTrustGate;
    FAuditedConfigs: TStringList;
    procedure BuildAllOptions;
    procedure CreateTrustOptions;
    function TrustOptions: TOptionArray;
    function TrustModeCount: Integer;
    procedure ValidateTrustOptions(const APaths: TStringList);
    function ResolveTrustStorePath(out AProblem: string): string;
    procedure RunTrustMode;
    procedure CreateTrustGate;
    function TrustStoreArgument: string;
    procedure AuditConfigVerdict(const AVerdict: TGocciaConfigTrustVerdict);
    procedure WarnUnreadSandboxSection(
      const AVerdict: TGocciaConfigTrustVerdict);
    function CommandLineGrantDescription: string;
    function CoverageRequested: Boolean;
    procedure ShutdownSingletons;
    procedure OpenLogFile;
    procedure CloseLogFile;
    procedure OpenAuditLog;
    procedure CloseAuditLog;
    procedure ValidateOutputPaths;
  protected
    { writes one event to --audit-log (an engine's AuditSink); raises when the write fails }
    procedure HandleCapabilityAudit(
      const AEvent: TGocciaCapabilityAuditEvent);
    procedure Configure; virtual; abstract;
    function UsageLine: string; virtual; abstract;
    { How this command relates to standard input.  suNone (the default)
      opts out of the no-argument rule entirely — for commands like
      GocciaREPL that never source a program from stdin.
      Stdin-defaulting commands override this so they get the "Input:"
      help section and the clig.dev no-argument behaviour from the shared
      base instead of restating it per binary. }
    function StdinUsage: TGocciaStdinUsage; virtual;
    { True when the command line names the program some other way than a
      path, so no path is not "no input" and the no-argument rule does not
      apply (GocciaRunner's --entry and sandbox options). Default: False. }
    function HasNonPathInput: Boolean; virtual;
    { The flag of a mode of this binary that runs on its own, as the trust
      modes do (GocciaRunner's install mode), when the command line selects
      it; '' otherwise. Combining it with a trust mode is a usage error. }
    function ExclusiveModeName: string; virtual;
    { Help text appended after the options and the Input: section. }
    function ExtraHelpText: string; virtual;
    { Checks the parsed command line before the shared capability and limit
      checks, so a binary can name a more specific problem than they would.
      Called once, after --help and the trust modes are handled. }
    procedure ValidateCommandLine(const APaths: TStringList); virtual;
    procedure Execute; override;
    procedure ExecuteWithPaths(const APaths: TStringList); virtual; abstract;
    { Sets up the run's process-wide services (coverage, profiler) before ExecuteWithPaths }
    procedure InitializeSingletons; virtual;
    procedure Validate; virtual;
    procedure AfterExecute; virtual;
    function AddEngineOptions: TGocciaEngineOptions;
    function AddCoverageOptions: TGocciaCoverageOptions;
    function AddProfilerOptions: TGocciaProfilerOptions;
    function AddSandboxOptions: TGocciaSandboxOptions;
    function AddFlag(const AName, AHelp: string): TFlagOption;
    function AddString(const AName, AHelp: string): TStringOption;
    function AddInteger(const AName, AHelp: string): TIntegerOption;
    function AddRepeatable(const AName, AHelp: string): TRepeatableOption;
    function Add(const AOption: TOptionBase): TOptionBase;
    { The capabilities this binary can grant (ADR 0122). An --allow-* flag
      for any other capability is a usage error; a config request for one is
      a warning. Default: none. }
    function HonoredCapabilities: TGocciaHonoredCapabilities; virtual;
    { The limits this binary applies. Any other limit on the command line is
      a usage error; in config it is ignored. Default: all. }
    function HonoredSettings: TGocciaHonoredSettings; virtual;
    { Whether this binary applies the unsafe-* keys (it runs code). A config
      requesting them from a binary that does not is warned about instead of
      needing trust. Default: True. }
    function HonorsUnsafeRequests: Boolean; virtual;
    { Whether this binary reads the root config's `sandbox` section
      (GocciaRunner). Where it does, that section needs trust; a section it
      does not read is warned about. Default: False. }
    function HonorsSandboxSection: Boolean; virtual;
    { Who cannot grant a config's unsupported request, in its warning.
      Default: the program name. }
    function CapabilityPolicyName: string; virtual;
    { The trust verdict of the root config, without the unsupported-request
      warnings FileConfigVerdict prints. No request when there is no root
      config. }
    function RootConfigVerdict: TGocciaConfigTrustVerdict;
    { Warns once when the config at AConfigPath declares a sandbox section
      this binary reads but that config is not the root config. }
    procedure WarnIfSandboxSectionUnread(const AConfigPath: string);
    { The engine capability set for a file: command-line grants, plus the
      permission request of the config that governs AFileName (see
      FileConfigVerdict) once the request is trusted or accepted, minus every
      deny. }
    function ResolveEngineCapabilities(const AFileConfigPath: string;
      const AFileName: string = ''): TGocciaCapabilities;
    { The engine capability set a trust verdict gives (ResolveEngineCapabilities
      for a verdict already made). }
    function VerdictCapabilities(
      const AVerdict: TGocciaConfigTrustVerdict): TGocciaCapabilities;
    { The trust verdict of the config that governs a file: its own config
      (AFileConfigPath), else the root config when RootConfigGoverns
      AFileName, else none. Requests this binary cannot honor are reported
      once on stderr. }
    function FileConfigVerdict(const AFileConfigPath: string;
      const AFileName: string = ''): TGocciaConfigTrustVerdict;
    { The permission request of FileConfigVerdict. }
    function FilePermissionRequest(const AFileConfigPath: string;
      const AFileName: string = ''): TGocciaConfigPermissionRequest;
    { Whether the root config's permissions and unsafe-* keys apply to
      AFileName: always for an explicit --config (and for AFileName = ''),
      otherwise only when the file is inside the root config's directory
      tree. A discovered config never grants to files outside its tree. }
    function RootConfigGoverns(const AFileName: string): Boolean;
    { The config whose permissions govern AFileName: its nearest config, or
      the root config when it governs the file. '' when there is neither. }
    function GoverningConfigPath(const AFileName: string): string;
    { The trust half of ValidateFileConfigs, for config paths rather than
      files: loads and validates each config, emits one config.permissions
      audit event per config that requests a grant, and raises
      EGocciaConfigTrustError with one report naming every config whose
      requests are neither trusted nor accepted for the run. }
    procedure VerifyGoverningConfigs(const AConfigPaths: TStrings);
    { ValidateFileConfigs for one input, such as STDIN_FILE_NAME or a
      session governed by the working directory's config. }
    procedure ValidateFileConfig(const AFileName: string);
    { Validates APath against AConfigPath's directory (well-formed, spellable in
      the locale's code page, not a symbolic link, inside the config directory)
      and pins it with RegisterConfinedHostOutput. Raises TParseError naming
      AKey and AConfigPath, and --AOptionLongName when the path is a symbolic
      link or outside the config directory. }
    procedure ConfineConfigOutputPath(const ARawValue, APath, AConfigPath,
      AKey, AOptionLongName: string);
    { Each WritesHostFile option whose value came from the root config (not
      the command line): a relative path is resolved against the directory of
      the config file that declared it, and the result must stay inside that
      directory, canonically. Raises TParseError naming the key and config
      otherwise. Subclasses may override to confine paths derived from
      config-set outputs. }
    procedure ConfineConfigOutputPaths(const AEntries: TConfigEntryArray); virtual;
    { Sends an event the application itself decides through the capability
      audit log, when one is open. Main thread only. }
    procedure EmitApplicationAudit(const AKind: TGocciaCapabilityKind;
      const ADecision: TGocciaCapabilityDecision;
      const ASubject, AReason: string);
    { Where an engine's capability set came from, for its
      capabilities.effective event: `cli --allow-net=example.com; config
      /repo/goccia.json trusted sha256:...`. }
    function CapabilityProvenance(
      const AVerdict: TGocciaConfigTrustVerdict): string;
    { The set for a main-thread warm-up engine: it grants ffi when any of
      AFiles would, so the FFI prototypes are warmed before workers start. }
    function WarmUpCapabilities(const AFiles: TStrings): TGocciaCapabilities;
    { Writes AMessage to stderr once per AKey for the whole run. Safe to call
      from worker threads. }
    procedure WarnOnce(const AKey, AMessage: string);
    { Parses the config at APath and rejects removed and command-line-only
      keys and malformed flag values. }
    function LoadFileConfig(const APath: string): TConfigEntryArray;
    { APath as a line that belongs to no single file shows it (a config's
      warning): by the command line's and the root config's --hide-paths
      (TGocciaEngineOptions.ShownPath) }
    function ShownPath(const APath: string): string;
    { True when AFileName's output hides paths: --hide-paths on the command
      line, else the "hide-paths" of the config nearest AFileName, else the
      root config's, as every option resolves (ResolveFileSettings,
      ADR 0229). A config that cannot be read leaves the run's setting.
      Thread-safe. }
    function HidesPathsFor(const AFileName: string): Boolean;
    { APath as a line about AFileName shows it (its progress line, a load
      error, a file it writes): hidden under the run's root when
      HidesPathsFor(AFileName), as it is otherwise }
    function ShownPathFor(const AFileName, APath: string): string; overload;
    { AFileName as its own lines show it: ShownPathFor(AFileName, AFileName) }
    function ShownPathFor(const AFileName: string): string; overload;
    { Loads and validates, on the calling thread, the config and permissions
      block of every distinct config governing AFiles (each file's nearest
      config, else the root config), so a config error stops the run before
      any file executes (a usage error exits 2 through Goccia.Application.Run)
      instead of failing one file among many. In the same pass, checks that
      each config's permission requests are trusted or accepted for the run
      (VerifyGoverningConfigs). ExpandMultifileFiles calls it. }
    procedure ValidateFileConfigs(const AFiles: TStrings);
    function ShouldApplyRootConfig(const APaths: TStringList;
      const AConfigPath: string; const AExplicitConfig: Boolean): Boolean; virtual;
    procedure HandleConsoleLog(const AMethod, ALine: string);
    { Discover the nearest goccia.json/json5/toml for a file and
      return its parsed entries.  Returns an empty array when no
      config is found.  Thread-safe: does not mutate shared state. }
    function DiscoverFileConfig(
      const AFileName: string): TConfigEntryArray;
    function DiscoverFileConfigPath(const AFileName: string): string;
    { Returns the effective job count: --jobs value, or DefaultJobCount,
      capped to AFileCount. Returns 1 when parallelism is not desired. }
    function GetJobCount(const AFileCount: Integer): Integer;
    { The job count without --jobs: the processor count. }
    function DefaultJobCount: Integer; virtual;
    { True iff --multifile was passed (or set in goccia.json). }
    function MultifileEnabled: Boolean;
    { The inputs each file's engine reads for itself, as "option=path"
      lines: none by default. A tool whose engines each read them overrides
      it (AddEngineOptionInputs adds --import-map and --modules). }
    procedure AddPerFileInputs(const AInputs: TStrings); virtual;
    { Whether one file's run can make more than one engine, each set up as
      the first and so reading the same inputs: none by default. }
    function FileRunMakesMoreEngines: Boolean; virtual;
    procedure AddEngineOptionInputs(const AInputs: TStrings);
    { The modules manifests the root config and each config it extends name
      (their "modules" paths), against the directory of the config that
      names each: the engines read every one of them that no empty list
      clears, beside the command line's --modules (Goccia.HostAPI's
      DefineConfigVirtualModules). }
    procedure AddRootConfigManifestInputs(const AInputs: TStrings);
    { AResolver's import map and aliases for a run of AEntryFileName. A
      relative alias target is a path in the directory of the config that
      declares it, or in the working directory on the command line. }
    procedure ConfigureResolver(const AResolver: TGocciaModuleResolver;
      const AEntryFileName: string);
    { each value of AOption as an "option=path" line: a command-line value
      as written, a root config's against the directory of the config that
      names it, where the engines read --globals, --modules and
      --host-environment }
    procedure AddOptionInputs(const AInputs: TStrings; const AOption: TOptionBase);
    { A pipe can be read once: a per-file input that is not a regular file
      is refused, naming its option and path, when the run can make more than
      one engine: APaths can run more than one file (more than one path, a
      directory, or --multifile), or FileRunMakesMoreEngines. }
    procedure RefuseRereadPipeInputs(const APaths: TStrings);
    { Single canonical source text loader.  All runners and workers should
      load source text through this method instead of calling
      CreateFileTextLines(ReadUTF8FileText(...)) directly.
      Returns a caller-owned TStringList — registered virtual sections
      return a fresh clone, unregistered names read from disk. }
    function SourceRegistry: TGocciaSourceRegistry;
    { SourceRegistry.Load(AFileName), whose error (a file that cannot be read,
      or is not UTF-8) names the file as ShownPathFor shows it }
    function LoadSourceFile(const AFileName: string): TStringList;
    { When --multifile is set, walks AFiles, reads each input file,
      splits on --- separators, and replaces the original entry with
      its section names.  Sections are registered with SourceRegistry
      under "<original>[partN].<ext>".  Files without separators and
      .gbc files pass through unchanged.  Returns a NEW TStringList
      that the caller owns; AFiles is not mutated. }
    function ExpandMultifileFiles(
      const AFiles: TStringList): TStringList;
    { When --multifile is set and AStdinSource contains separators,
      splits, registers each section under "<stdin>[partN]", and
      returns the section name list.  Otherwise registers
      AStdinSource under STDIN_FILE_NAME and returns a single-entry
      list.  Either way the registry takes ownership of AStdinSource
      (or a fresh derivative); the caller must not free it.
      Caller owns the returned name list. }
    function SplitStdinMultifile(
      const AStdinSource: TStringList): TStringList;
    property EngineOptions: TGocciaEngineOptions read FEngineOptions;
    { The applied root config, or ''. }
    property RootConfigPath: string read FRootConfigPath;
    { The root config's entries for AOption when the root config set it
      (not the command line), each with the file that declared it: the
      inputs a config names, which are read under the script's capability
      set rather than as the user's own. Empty otherwise. }
    function ConfigNamedEntries(const AOption: TOptionBase): TConfigEntryArray;
    property CoverageOptions: TGocciaCoverageOptions read FCoverageOptions;
    property ProfilerOptions: TGocciaProfilerOptions read FProfilerOptions;
    property RootConfigEntries: TConfigEntryArray read FRootConfigEntries;
    { Whether the root config is not a regular file (a pipe), so it was read
      once and its text is held: RootConfigText, for every later reader. }
    property RootConfigHeld: Boolean read FRootConfigHeld;
    property RootConfigText: string read FRootConfigText;
    property SandboxOptions: TGocciaSandboxOptions read FSandboxOptions;
    property LogFileOpen: Boolean read FLogFileOpen;
    { whether --audit-log is open: a host that makes its own engines installs HandleCapabilityAudit then }
    property AuditLogOpen: Boolean read FAuditLogOpen;
    property MultifileOption: TFlagOption read FMultifile;
  public
    constructor Create(const AName: string); override;
    destructor Destroy; override;
  end;

{ Registers the JSON5 and TOML config parsers. Idempotent. }
procedure EnsureConfigParsersRegistered;


{ Why a config at AConfigPath may not have a host file written at APath, or
  '' when it may: the path is a symbolic link, or it resolves (through any
  existing directories) outside the config's directory. }
function ConfigOutputPathProblem(const APath, AConfigPath: string): string;

{ Raises TParseError (exit 1) for a config output path refused before writing
  (embedded NUL, unpaired surrogate, or character outside the locale's code
  page). }
procedure RaiseConfigPathRefused(const APath, AConfigPath, AKey,
  AReason: string);


implementation

uses
  Generics.Collections,
  Math,

  CLI.Help,
  CLI.Units,

  Goccia.Coverage,
  Goccia.DataTree,
  Goccia.DiagnosticPaths,
  Goccia.EngineFault,
  Goccia.Error.Suggestions,
  Goccia.FileExtensions,
  Goccia.FileUtils,
  Goccia.FloatingPoint,
  Goccia.HostOutputFiles,
  Goccia.Keywords.Reserved,
  Goccia.Modules.Configuration,
  Goccia.ProcessEncoding,
  Goccia.ProcessorDetection,
  Goccia.Profiler,
  Goccia.Profiler.Compile,
  Goccia.ScriptLoader.Globals,
  Goccia.ScriptLoader.Input,
  Goccia.TextEncoding,
  Goccia.TextFiles,
  Goccia.TextSemantics,
  Goccia.TOML;

const
  TRUST_GROUP = 'Config trust';

type
  { `--trust <path>`: a repeatable path. }
  TPathListOption = class(TRepeatableOption)
  public
    function FormatForHelp: string; override;
  end;

  { `--trust-store=<path>`. The path attaches only with `=`, so the option
    never takes the next argument, an input file, as its value. }
  TPathOption = class(TStringOption)
  public
    procedure ApplyExplicit(const AValue: string;
      const AHasEquals: Boolean); override;
    function ConsumesSeparateValue: Boolean; override;
    function FormatForHelp: string; override;
  end;

function TPathListOption.FormatForHelp: string;
begin
  Result := '--' + LongName + ' <path>';
end;

procedure TPathOption.ApplyExplicit(const AValue: string;
  const AHasEquals: Boolean);
begin
  if (not AHasEquals) or (AValue = '') then
    raise TCLIUsageError.CreateFmt('--%s needs a path: --%s=<path>',
      [LongName, LongName]);
  Apply(AValue);
end;

function TPathOption.ConsumesSeparateValue: Boolean;
begin
  Result := False;
end;

function TPathOption.FormatForHelp: string;
begin
  Result := '--' + LongName + '=<path>';
end;

function IsAbsoluteFilePath(const APath: string): Boolean;
begin
  Result := (APath <> '') and ((APath[1] = PathDelim) or
    ((Length(APath) >= 2) and (APath[2] = ':')));
end;

{ ── Config file bridge parsers ─────────────────────────────── }

{ Extract top-level key-value pairs from a parsed TOML document, flattening
  one level of nested tables to `parent.child` keys (the ParseJSONConfig
  contract in Goccia.CLI.ConfigFile). }
procedure AppendNodeEntries(const AObject: TGocciaDataNode;
  const APrefix: string; const ANested: Boolean;
  var AEntries: TConfigEntryArray; var ACount: Integer);

  procedure AddEntry(const AKey, AValue: string;
    const AKind: TConfigValueKind; const AInArray: Boolean);
  begin
    if ACount >= Length(AEntries) then
      SetLength(AEntries, Length(AEntries) * 2 + 4);
    AEntries[ACount].Key := AKey;
    AEntries[ACount].Value := AValue;
    AEntries[ACount].SourcePath := '';
    AEntries[ACount].Kind := AKind;
    AEntries[ACount].InArray := AInArray;
    Inc(ACount);
  end;

  function TryScalarText(const ANode: TGocciaDataNode; out AText: string;
    out AKind: TConfigValueKind): Boolean;
  begin
    Result := True;
    case ANode.Kind of
      dnkString:
        begin
          AText := ANode.StringValue;
          AKind := cvkString;
        end;
      dnkNumber:
        begin
          AText := ConfigNumberText(ANode.NumberValue);
          AKind := cvkNumber;
        end;
      dnkBoolean:
        begin
          if ANode.BooleanValue then
            AText := 'true'
          else
            AText := 'false';
          AKind := cvkBoolean;
        end;
    else
      Result := False;
    end;
  end;

var
  Keys: TArray<string>;
  I, J: Integer;
  Key, Text: string;
  Kind: TConfigValueKind;
  Node: TGocciaDataNode;
begin
  Keys := AObject.OwnKeys;
  for I := 0 to High(Keys) do
  begin
    Key := APrefix + Keys[I];
    Node := AObject.GetProperty(Keys[I]);
    if not Assigned(Node) then
      Continue;

    if TryScalarText(Node, Text, Kind) then
      AddEntry(Key, Text, Kind, False)
    else if Node.Kind = dnkArray then
    begin
      if Node.Count = 0 then
        AddEntry(Key, '', cvkEmptyArray, True)
      else
        for J := 0 to Node.Count - 1 do
          if TryScalarText(Node.Items[J], Text, Kind) then
            AddEntry(Key, Text, Kind, True)
          else
            AddEntry(Key, '', cvkUnsupported, True);
    end
    else if (Node.Kind = dnkObject) and not ANested then
    begin
      AddEntry(Key, '', cvkObject, False);
      AppendNodeEntries(Node, Key + '.', True, AEntries, ACount);
    end
    else
      { deeper tables, tagged values, and anything else without a flat form. }
      AddEntry(Key, '', cvkUnsupported, False);
  end;
end;

function ParseTOMLConfig(const AContent: string): TConfigEntryArray;
var
  Parser: TGocciaTOMLParser;
  Tree: TGocciaDataTree;
  Count: Integer;
begin
  Result := nil;
  Parser := TGocciaTOMLParser.Create;
  try
    Tree := Parser.Parse(AContent);
  finally
    Parser.Free;
  end;
  try
    if Assigned(Tree.Root) and (Tree.Root.Kind = dnkObject) then
    begin
      SetLength(Result, 8);
      Count := 0;
      AppendNodeEntries(Tree.Root, '', False, Result, Count);
      SetLength(Result, Count);
    end;
  finally
    Tree.Free;
  end;
end;

var
  GConfigParsersRegistered: Boolean = False;

procedure EnsureConfigParsersRegistered;
begin
  if GConfigParsersRegistered then
    Exit;
  RegisterConfigParser(EXT_JSON5, @ParseJSON5Config);
  RegisterConfigParser(EXT_TOML, @ParseTOMLConfig);
  GConfigParsersRegistered := True;
end;

{ TGocciaCLIApplication }

constructor TGocciaCLIApplication.Create(const AName: string);
begin
  inherited Create(AName);
  FOwnedOptions := TOptionList.Create;
  FEngineOptions := nil;
  FCoverageOptions := nil;
  FProfilerOptions := nil;
  FSandboxOptions := nil;
  FHelp := nil;
  FJobs := nil;
  FLog := nil;
  FAuditLog := nil;
  FMultifile := nil;
  FConfig := nil;
  FRootConfigPath := '';
  FRootConfigKey := '';
  // Created eagerly on the main thread so worker threads that read
  // through SourceRegistry.Load never race on first-access creation.
  FSourceRegistry := TGocciaSourceRegistry.Create;
  FLogFileOpen := False;
  FAuditLogStream := nil;
  FAuditLogOpen := False;
  CriticalSectionInit(FWarnLock);
  FWarned := TStringList.Create;
  FWarned.Sorted := True;
  FTrustGate := nil;
  FAuditedConfigs := TStringList.Create;
  FAuditedConfigs.Sorted := True;
end;

destructor TGocciaCLIApplication.Destroy;
begin
  CloseAuditLog;
  CloseLogFile;
  FOwnedOptions.Free;
  FEngineOptions.Free;
  FCoverageOptions.Free;
  FProfilerOptions.Free;
  FSandboxOptions.Free;
  FHelp.Free;
  FJobs.Free;
  FLog.Free;
  FAuditLog.Free;
  FMultifile.Free;
  FConfig.Free;
  FTrust.Free;
  FUntrust.Free;
  FListTrusted.Free;
  FYes.Free;
  FAcceptConfigPermissions.Free;
  FIgnoreConfigPermissions.Free;
  FTrustStore.Free;
  FTrustGate.Free;
  FAuditedConfigs.Free;
  FSourceRegistry.Free;
  FWarned.Free;
  CriticalSectionDone(FWarnLock);
  inherited Destroy;
end;

procedure TGocciaCLIApplication.CreateTrustOptions;
begin
  FTrust := TPathListOption.Create('trust',
    'Trust the permission requests of each goccia config at or under ' +
    '<path> (asks first; see --yes)', TRUST_GROUP);
  FUntrust := TPathListOption.Create('untrust',
    'Remove stored trust for configs at or under <path>', TRUST_GROUP);
  FListTrusted := TFlagOption.Create('list-trusted',
    'List trusted configs and whether they changed since', TRUST_GROUP);
  FYes := TFlagOption.Create('yes', 'Confirm --trust without prompting',
    TRUST_GROUP);
  FAcceptConfigPermissions := TFlagOption.Create(
    ACCEPT_CONFIG_PERMISSIONS_FLAG,
    'Apply config permission requests for this run without trusting them',
    TRUST_GROUP);
  FAcceptConfigPermissions.ShortName := ACCEPT_CONFIG_PERMISSIONS_SHORT_FLAG;
  FIgnoreConfigPermissions := TFlagOption.Create(
    IGNORE_CONFIG_PERMISSIONS_FLAG,
    'Ignore config permission requests and unsafe-* keys; use command-line ' +
    'grants only', TRUST_GROUP);
  FTrustStore := TPathOption.Create(TRUST_STORE_FLAG,
    'Use this trust store file instead of the per-user default', TRUST_GROUP);
  FTrust.NamesHostPath := True;
  FUntrust.NamesHostPath := True;
  FTrustStore.NamesHostPath := True;
  FTrust.CommandLineOnly := True;
  FUntrust.CommandLineOnly := True;
  FListTrusted.CommandLineOnly := True;
  FYes.CommandLineOnly := True;
  FAcceptConfigPermissions.CommandLineOnly := True;
  FIgnoreConfigPermissions.CommandLineOnly := True;
  FTrustStore.CommandLineOnly := True;
end;

function TGocciaCLIApplication.TrustOptions: TOptionArray;
begin
  SetLength(Result, 7);
  Result[0] := FTrust;
  Result[1] := FUntrust;
  Result[2] := FListTrusted;
  Result[3] := FYes;
  Result[4] := FAcceptConfigPermissions;
  Result[5] := FIgnoreConfigPermissions;
  Result[6] := FTrustStore;
end;

function TGocciaCLIApplication.TrustModeCount: Integer;
begin
  Result := Ord(FTrust.Present) + Ord(FUntrust.Present) +
    Ord(FListTrusted.Present);
end;

procedure TGocciaCLIApplication.ValidateTrustOptions(const APaths: TStringList);
var
  ModeName: string;
begin
  if FAcceptConfigPermissions.Present and FIgnoreConfigPermissions.Present then
    raise TCLIUsageError.Create('-P and --ignore-config-permissions cannot ' +
      'be combined');
  if TrustModeCount > 1 then
    raise TCLIUsageError.Create('--trust, --untrust, and --list-trusted ' +
      'cannot be combined; run each on its own');
  if FYes.Present and not FTrust.Present then
    raise TCLIUsageError.Create('--yes only confirms --trust');
  { The store is one file; a directory would otherwise surface later as a
    read error on a run, or a failed write after --trust has asked. }
  if FTrustStore.Present and (FTrustStore.Value <> '') and
     HostDirectoryExists(ExpandFileName(FTrustStore.Value)) then
    raise Exception.CreateFmt('--%s=%s is a directory; pass the path of the ' +
      'trust store file (for example %s)', [TRUST_STORE_FLAG,
      FTrustStore.Value, IncludeTrailingPathDelimiter(FTrustStore.Value) +
      'trust.json']);
  if TrustModeCount = 0 then
    Exit;
  if FTrust.Present then
    ModeName := '--trust'
  else if FUntrust.Present then
    ModeName := '--untrust'
  else
    ModeName := '--list-trusted';
  if APaths.Count > 0 then
    raise TCLIUsageError.CreateFmt('%s cannot be combined with input files; ' +
      'run it on its own', [ModeName]);
  if ExclusiveModeName <> '' then
    raise TCLIUsageError.CreateFmt('%s cannot be combined with %s; run each ' +
      'on its own', [ModeName, ExclusiveModeName]);
  if FAcceptConfigPermissions.Present or FIgnoreConfigPermissions.Present then
    raise TCLIUsageError.CreateFmt('%s cannot be combined with -P or ' +
      '--ignore-config-permissions', [ModeName]);
end;

{ the trust store's variables hold paths: their bytes are read as UTF-8, as
  every file name is (ADR 0340) }
function GetEnvironmentValue(const AName: string): string;
begin
  Result := EnvironmentHostPath(AName);
end;

function TGocciaCLIApplication.ExclusiveModeName: string;
begin
  Result := '';
end;

function TGocciaCLIApplication.ResolveTrustStorePath(
  out AProblem: string): string;
begin
  AProblem := '';
  if FTrustStore.Present then
  begin
    Exit(ExpandFileName(FTrustStore.Value));
  end;
  Result := TGocciaTrustStore.DefaultPath(@GetEnvironmentValue);
  if Result = '' then
    AProblem := TGocciaTrustStore.DefaultPathProblem(
      CurrentTrustStorePlatform, @GetEnvironmentValue);
end;

function TGocciaCLIApplication.TrustStoreArgument: string;
begin
  if FTrustStore.Present then
    Result := FTrustStore.Value
  else
    Result := '';
end;

procedure TGocciaCLIApplication.RunTrustMode;
var
  StorePath, Problem: string;
begin
  EnsureConfigParsersRegistered;
  StorePath := ResolveTrustStorePath(Problem);
  if StorePath = '' then
    raise Exception.CreateFmt('cannot locate the per-user trust store (%s); ' +
      'pass --%s=<path>', [Problem, TRUST_STORE_FLAG]);
  if FTrust.Present then
    RunTrustCommand(StorePath, FTrust.Values, FYes.Present, LoadFileConfig,
      Name)
  else if FUntrust.Present then
    RunUntrustCommand(StorePath, FUntrust.Values)
  else
    RunListTrustedCommand(StorePath, LoadFileConfig);
end;

procedure TGocciaCLIApplication.CreateTrustGate;
var
  Mode: TGocciaConfigTrustMode;
  StorePath, Problem, SandboxConfigPath: string;
begin
  StorePath := '';
  Problem := '';
  if FAcceptConfigPermissions.Present then
    Mode := ctmAcceptForRun
  else if FIgnoreConfigPermissions.Present then
    Mode := ctmIgnoreConfig
  else
  begin
    Mode := ctmStore;
    StorePath := ResolveTrustStorePath(Problem);
  end;
  if HonorsSandboxSection then
    SandboxConfigPath := FRootConfigPath
  else
    SandboxConfigPath := '';
  FTrustGate := TGocciaConfigTrustGate.Create(StorePath, Problem, Mode,
    HonoredCapabilities, HonorsUnsafeRequests, LoadFileConfig,
    SandboxConfigPath);
end;

procedure TGocciaCLIApplication.BuildAllOptions;
var
  Combined: array of TOptionArray;
  Count: Integer;
begin
  Count := 0;
  SetLength(Combined, 5);

  if Assigned(FEngineOptions) then
  begin
    Combined[Count] := FEngineOptions.Options;
    Inc(Count);
  end;

  if Assigned(FCoverageOptions) then
  begin
    Combined[Count] := FCoverageOptions.Options;
    Inc(Count);
  end;

  if Assigned(FProfilerOptions) then
  begin
    Combined[Count] := FProfilerOptions.Options;
    Inc(Count);
  end;

  if Assigned(FSandboxOptions) then
  begin
    Combined[Count] := FSandboxOptions.Options;
    Inc(Count);
  end;

  Combined[Count] := FOwnedOptions.Options;
  Inc(Count);

  SetLength(Combined, Count);
  FAllOptions := ConcatOptions(Combined);

  SetLength(FAllOptions, Length(FAllOptions) + 1);
  FAllOptions[High(FAllOptions)] := FHelp;
end;

function TGocciaCLIApplication.AddEngineOptions: TGocciaEngineOptions;
begin
  FEngineOptions := TGocciaEngineOptions.Create;
  Result := FEngineOptions;
end;

function TGocciaCLIApplication.AddCoverageOptions: TGocciaCoverageOptions;
begin
  FCoverageOptions := TGocciaCoverageOptions.Create;
  Result := FCoverageOptions;
end;

function TGocciaCLIApplication.AddProfilerOptions: TGocciaProfilerOptions;
begin
  FProfilerOptions := TGocciaProfilerOptions.Create;
  Result := FProfilerOptions;
end;

function TGocciaCLIApplication.AddSandboxOptions: TGocciaSandboxOptions;
begin
  FSandboxOptions := TGocciaSandboxOptions.Create;
  Result := FSandboxOptions;
end;

function TGocciaCLIApplication.AddFlag(const AName, AHelp: string): TFlagOption;
begin
  Result := TFlagOption.Create(AName, AHelp);
  FOwnedOptions.Add(Result);
end;

function TGocciaCLIApplication.AddString(const AName, AHelp: string): TStringOption;
begin
  Result := TStringOption.Create(AName, AHelp);
  FOwnedOptions.Add(Result);
end;

function TGocciaCLIApplication.AddInteger(const AName, AHelp: string): TIntegerOption;
begin
  Result := TIntegerOption.Create(AName, AHelp);
  FOwnedOptions.Add(Result);
end;

function TGocciaCLIApplication.AddRepeatable(const AName, AHelp: string): TRepeatableOption;
begin
  Result := TRepeatableOption.Create(AName, AHelp);
  FOwnedOptions.Add(Result);
end;

function TGocciaCLIApplication.Add(const AOption: TOptionBase): TOptionBase;
begin
  FOwnedOptions.Add(AOption);
  Result := AOption;
end;

function TGocciaCLIApplication.DiscoverFileConfig(
  const AFileName: string): TConfigEntryArray;
var
  ConfigPath: string;
begin
  SetLength(Result, 0);
  ConfigPath := DiscoverFileConfigPath(AFileName);
  if ConfigPath <> '' then
    Result := LoadFileConfig(ConfigPath);
end;

function TGocciaCLIApplication.LoadFileConfig(
  const APath: string): TConfigEntryArray;
begin
  { A piped root config can be read once: its held text answers however its
    path is spelled (the trust gate asks by its key, whose directory has its
    links resolved), parsed under the path asked for, so each entry's
    SourcePath is that path, as reading the file gives. }
  if FRootConfigHeld and (FRootConfigPath <> '') and
     ((ExpandFileName(APath) = FRootConfigPath) or
      (TrustKeyForPath(APath) = FRootConfigKey)) then
    Result := ParseConfigText(APath, FRootConfigText)
  else
    Result := ParseConfigFile(APath);
  ValidateConfigEntries(Result, FAllOptions);
end;

function TGocciaCLIApplication.ShownPath(const APath: string): string;
begin
  if Assigned(FEngineOptions) then
    Result := FEngineOptions.ShownPath(APath)
  else
    Result := APath;
end;

function TGocciaCLIApplication.HidesPathsFor(
  const AFileName: string): Boolean;
var
  FileConfig: TConfigEntryArray;
begin
  if not Assigned(FEngineOptions) then
    Exit(False);
  if FEngineOptions.HidePaths.FromCommandLine then
    Exit(True);
  SetLength(FileConfig, 0);
  try
    FileConfig := DiscoverFileConfig(AFileName);
  except
    on E: Exception do
    begin
      if IsEngineFault(E) then
        raise;
      { the config's own error is reported where it is read }
      SetLength(FileConfig, 0);
    end;
  end;
  Result := ResolveFlagOption(FEngineOptions.HidePaths, FileConfig);
end;

function TGocciaCLIApplication.ShownPathFor(
  const AFileName, APath: string): string;
begin
  if Assigned(FEngineOptions) then
    Result := FEngineOptions.ShownPathWhen(APath, HidesPathsFor(AFileName))
  else
    Result := APath;
end;

function TGocciaCLIApplication.ShownPathFor(const AFileName: string): string;
begin
  Result := ShownPathFor(AFileName, AFileName);
end;

procedure TGocciaCLIApplication.ValidateFileConfigs(const AFiles: TStrings);
var
  ConfigPaths: TStringList;
  I: Integer;
begin
  ConfigPaths := TStringList.Create;
  try
    { Byte order, so reports list configs the same way in every locale. }
    ConfigPaths.UseLocale := False;
    ConfigPaths.CaseSensitive := True;
    ConfigPaths.Sorted := True;
    ConfigPaths.Duplicates := dupIgnore;
    for I := 0 to AFiles.Count - 1 do
      ConfigPaths.Add(GoverningConfigPath(AFiles[I]));
    VerifyGoverningConfigs(ConfigPaths);
  finally
    ConfigPaths.Free;
  end;
end;

procedure TGocciaCLIApplication.ValidateFileConfig(const AFileName: string);
var
  Files: TStringList;
begin
  Files := TStringList.Create;
  try
    Files.Add(AFileName);
    ValidateFileConfigs(Files);
  finally
    Files.Free;
  end;
end;

procedure TGocciaCLIApplication.WarnOnce(const AKey, AMessage: string);
var
  Index: Integer;
begin
  CriticalSectionEnter(FWarnLock);
  try
    if FWarned.Find(AKey, Index) then
      Exit;
    FWarned.Add(AKey);
    WriteLn(ErrOutput, AMessage);
  finally
    CriticalSectionLeave(FWarnLock);
  end;
end;

function TGocciaCLIApplication.DiscoverFileConfigPath(
  const AFileName: string): string;
var
  StartDir: string;
begin
  Result := '';
  if AFileName = '' then
    Exit;
  EnsureConfigParsersRegistered;
  StartDir := ExtractFilePath(ExpandFileName(AFileName));
  if StartDir = '' then
    StartDir := HostCurrentDirectory;
  Result := DiscoverConfigFile(StartDir,
    [CONFIG_FILE_BASE_NAME], CONFIG_FILE_EXTENSIONS);
end;

function TGocciaCLIApplication.HonoredCapabilities:
  TGocciaHonoredCapabilities;
begin
  Result := [];
end;

function TGocciaCLIApplication.HonoredSettings: TGocciaHonoredSettings;
begin
  Result := ALL_RUNTIME_SETTINGS;
end;

function TGocciaCLIApplication.HonorsUnsafeRequests: Boolean;
begin
  Result := True;
end;

function TGocciaCLIApplication.HonorsSandboxSection: Boolean;
begin
  Result := False;
end;

function TGocciaCLIApplication.CapabilityPolicyName: string;
begin
  Result := Name;
end;

function TGocciaCLIApplication.RootConfigVerdict: TGocciaConfigTrustVerdict;
begin
  if not Assigned(FTrustGate) then
    CreateTrustGate;
  Result := FTrustGate.Verify(FRootConfigPath);
end;

function TGocciaCLIApplication.WarmUpCapabilities(
  const AFiles: TStrings): TGocciaCapabilities;
var
  I: Integer;
begin
  Result := TGocciaCapabilities.None;
  if not (gcFFI in HonoredCapabilities) then
    Exit;
  for I := 0 to AFiles.Count - 1 do
    try
      if ResolveEngineCapabilities(DiscoverFileConfigPath(AFiles[I]),
         AFiles[I]).Grants(gcFFI) then
        Exit(Result.Allow(gcFFI));
    except
      { A config error belongs to that file's own run, which reports it. }
      on E: Exception do
      begin
        if IsEngineFault(E) then
          raise;
        Continue;
      end;
    end;
end;

function TGocciaCLIApplication.GoverningConfigPath(
  const AFileName: string): string;
begin
  { One config per file: the file's nearest config, else the root config
    when it governs the file. extends is the only way configs compose. }
  Result := DiscoverFileConfigPath(AFileName);
  if (Result = '') and RootConfigGoverns(AFileName) then
    Result := FRootConfigPath;
end;

function TGocciaCLIApplication.RootConfigGoverns(
  const AFileName: string): Boolean;
var
  FileDirectory: string;
begin
  if FRootConfigPath = '' then
    Exit(False);
  if FRootConfigExplicit or (AFileName = '') then
    Exit(True);
  FileDirectory := ExtractFileDir(ExpandFileName(AFileName));
  Result := IsPathWithinScope(CanonicalCapabilityPath(FileDirectory),
    CanonicalCapabilityPath(ExtractFileDir(FRootConfigPath)));
end;

function TGocciaCLIApplication.FileConfigVerdict(const AFileConfigPath: string;
  const AFileName: string): TGocciaConfigTrustVerdict;
var
  ConfigPath: string;
  Warnings: TGocciaCapabilityScopes;
  I: Integer;
begin
  ConfigPath := AFileConfigPath;
  if (ConfigPath = '') and RootConfigGoverns(AFileName) then
    ConfigPath := FRootConfigPath;
  if not Assigned(FTrustGate) then
    CreateTrustGate;
  Result := FTrustGate.Verify(ConfigPath);

  Warnings := UnsupportedRequestWarnings(Result.Request, HonoredCapabilities,
    CapabilityPolicyName, HonorsUnsafeRequests, HonorsSandboxSection);
  for I := 0 to High(Warnings) do
    WarnOnce(Result.ConfigPath + #0 + Warnings[I],
      'Warning: ' + ShownPath(Result.ConfigPath) + ' ' + Warnings[I]);
  WarnUnreadSandboxSection(Result);
end;

procedure TGocciaCLIApplication.WarnUnreadSandboxSection(
  const AVerdict: TGocciaConfigTrustVerdict);
begin
  { Only the root config's sandbox section is read. }
  if HonorsSandboxSection and AVerdict.Request.Sandbox.Declared and
     ((FRootConfigPath = '') or
      (AVerdict.ConfigPath <> TrustKeyForPath(FRootConfigPath))) then
    WarnOnce(AVerdict.ConfigPath + #0 + SANDBOX_CONFIG_KEY, Format(
      'Warning: %s declares a "%s" section, which %s reads only from the ' +
      'root config; ignoring it', [ShownPath(AVerdict.ConfigPath), SANDBOX_CONFIG_KEY,
      Name]));
end;

procedure TGocciaCLIApplication.WarnIfSandboxSectionUnread(
  const AConfigPath: string);
begin
  if AConfigPath = '' then
    Exit;
  if not Assigned(FTrustGate) then
    CreateTrustGate;
  WarnUnreadSandboxSection(FTrustGate.Verify(AConfigPath));
end;

function TGocciaCLIApplication.FilePermissionRequest(
  const AFileConfigPath: string;
  const AFileName: string): TGocciaConfigPermissionRequest;
begin
  Result := FileConfigVerdict(AFileConfigPath, AFileName).Request;
end;

function ResolveVerdictCapabilities(const AEngineOptions: TGocciaEngineOptions;
  const AVerdict: TGocciaConfigTrustVerdict;
  const AHonored: TGocciaHonoredCapabilities): TGocciaCapabilities;
var
  CapabilityOptions: TGocciaCapabilityOptions;
begin
  if Assigned(AEngineOptions) then
    CapabilityOptions := AEngineOptions.Capabilities
  else
    CapabilityOptions := nil;
  { A config's denies apply in every verdict; its allows only once trusted
    or accepted for the run. }
  Result := ResolveCapabilities(CapabilityOptions, AVerdict.Request,
    AVerdict.GrantsAccepted, AHonored, HostCurrentDirectory);
end;

function TGocciaCLIApplication.VerdictCapabilities(
  const AVerdict: TGocciaConfigTrustVerdict): TGocciaCapabilities;
begin
  Result := ResolveVerdictCapabilities(FEngineOptions, AVerdict,
    HonoredCapabilities);
end;

function TGocciaCLIApplication.ResolveEngineCapabilities(
  const AFileConfigPath: string;
  const AFileName: string): TGocciaCapabilities;
begin
  Result := ResolveVerdictCapabilities(FEngineOptions,
    FileConfigVerdict(AFileConfigPath, AFileName), HonoredCapabilities);
end;

procedure TGocciaCLIApplication.VerifyGoverningConfigs(
  const AConfigPaths: TStrings);
var
  Checked: TStringList;
  Verdict: TGocciaConfigTrustVerdict;
  I: Integer;
begin
  Checked := TStringList.Create;
  try
    for I := 0 to AConfigPaths.Count - 1 do
    begin
      if AConfigPaths[I] = '' then
        Continue;
      { A config that does not load stops the run here, before any file. }
      Verdict := FileConfigVerdict(AConfigPaths[I]);
      AuditConfigVerdict(Verdict);
      Checked.Add(AConfigPaths[I]);
    end;
    FTrustGate.RequireAccepted(Checked, Name, GetCommandLineArguments,
      TrustStoreArgument);
  finally
    Checked.Free;
  end;
end;

function ConfigOutputPathProblem(const APath, AConfigPath: string): string;
var
  Directory, Canonical: string;
begin
  Result := '';
  Directory := ExtractFileDir(AConfigPath);
  { A link at the name itself would redirect the write wherever it points. }
  if HostPathIsSymlink(APath) then
    Exit('is a symbolic link');
  { Existing directories along the path are resolved, so a symlinked parent
    cannot carry the write out of the config's tree. A path whose real path
    is unknown (CanonicalCapabilityPath gives '') cannot be shown to stay
    inside it. }
  Canonical := CanonicalCapabilityPath(APath);
  if Canonical = '' then
    Exit(HOST_PATH_REAL_PATH_UNKNOWN);
  if not IsPathWithinScope(Canonical, CanonicalCapabilityPath(Directory)) then
    Result := 'is outside ' + Directory;
end;

procedure RaiseConfigPathRefused(const APath, AConfigPath, AKey,
  AReason: string);
begin
  raise TParseError.CreateFmt('%s: "%s" writes to %s (%s)',
    [AConfigPath, AKey, APath, AReason]);
end;

procedure TGocciaCLIApplication.ConfineConfigOutputPath(const ARawValue, APath,
  AConfigPath, AKey, AOptionLongName: string);
var
  PathRefusal, Problem: string;
begin
  { Refuse embedded NULs and unpaired surrogates before confinement or
    registration can drop or replace them. The file-system code page is
    UTF-8 in every locale (ADR 0340), so every other path is written by the
    UTF-8 bytes it was judged by. }
  PathRefusal := HostPathCodePageRefusal(ARawValue, APath);
  if PathRefusal <> '' then
    RaiseConfigPathRefused(APath, AConfigPath, AKey, PathRefusal);
  Problem := ConfigOutputPathProblem(APath, AConfigPath);
  if Problem <> '' then
    raise TParseError.CreateFmt('%s: "%s" writes to %s, which %s; a ' +
      'config may only write inside its own directory (pass --%s on the ' +
      'command line to write elsewhere)',
      [AConfigPath, AKey, APath, Problem, AOptionLongName]);
  { The check above is the state now; the write may come at the end of the
    run. Pin the route so the write cannot be carried elsewhere by a
    directory swapped for a link in between (Goccia.HostOutputFiles). }
  RegisterConfinedHostOutput(APath, CanonicalCapabilityPath(APath),
    CanonicalCapabilityPath(ExtractFileDir(AConfigPath)));
end;

procedure TGocciaCLIApplication.ConfineConfigOutputPaths(
  const AEntries: TConfigEntryArray);
const
  OUTPUT_MODE_JSON = 'json';
  OUTPUT_MODE_COMPACT_JSON = 'compact-json';
var
  I: Integer;
  Option: TOptionBase;
  Entry: TConfigEntry;
  Key, Value, Path: string;
begin
  for I := 0 to High(FAllOptions) do
  begin
    Option := FAllOptions[I];
    if (not Option.WritesHostFile) or (not Option.Present) or
       Option.FromCommandLine or not (Option is TStringOption) then
      Continue;
    Value := TStringOption(Option).Value;
    { Not a path: "derive it from the input", or an output mode where the
      option has them (the test runner's --output). }
    if (Value = '') or (Option.AcceptsOutputModes and
       ((Value = OUTPUT_MODE_JSON) or (Value = OUTPUT_MODE_COMPACT_JSON))) then
      Continue;
    Key := Option.LongName;
    if (Option.ConfigName <> '') and
       TryFindConfigEntry(AEntries, Option.ConfigName, Entry) then
      Key := Option.ConfigName
    else if not TryFindConfigEntry(AEntries, Option.LongName, Entry) then
      Continue;
    { Relative to the file that wrote it, like a permission scope. }
    if IsAbsoluteFilePath(Value) then
      Path := ExpandHostFileName(Value)
    else
      Path := ExpandHostFileName(IncludeTrailingPathDelimiter(
        ExtractFileDir(Entry.SourcePath)) + Value);
    ConfineConfigOutputPath(Value, Path, Entry.SourcePath, Key,
      Option.LongName);
    TStringOption(Option).Apply(Path);
  end;
end;

function TGocciaCLIApplication.ConfigNamedEntries(
  const AOption: TOptionBase): TConfigEntryArray;
begin
  Result := nil;
  if (not AOption.Present) or AOption.FromCommandLine or
     ((AOption is TStringOption) and (TStringOption(AOption).Value = '')) then
    Exit;
  { The entries whose values ApplyConfigEntries gave the option; each carries
    the file that declared it (a base config under `extends` keeps its own). }
  Result := EffectiveConfigEntries(FRootConfigEntries, AOption);
end;

procedure TGocciaCLIApplication.EmitApplicationAudit(
  const AKind: TGocciaCapabilityKind;
  const ADecision: TGocciaCapabilityDecision;
  const ASubject, AReason: string);
var
  Event: TGocciaCapabilityAuditEvent;
begin
  if not FAuditLogOpen then
    Exit;
  Event := Default(TGocciaCapabilityAuditEvent);
  Event.Kind := AKind;
  Event.Decision := ADecision;
  Event.Subject := ASubject;
  Event.Reason := AReason;
  HandleCapabilityAudit(Event);
end;

procedure TGocciaCLIApplication.AuditConfigVerdict(
  const AVerdict: TGocciaConfigTrustVerdict);
var
  Index: Integer;
begin
  if AVerdict.State = ctsNoRequest then
    Exit;
  if FAuditedConfigs.Find(AVerdict.ConfigPath, Index) then
    Exit;
  FAuditedConfigs.Add(AVerdict.ConfigPath);
  if ConfigTrustAuditAllows(AVerdict) then
    EmitApplicationAudit(gckConfigPermissions, gcdAllow, AVerdict.ConfigPath,
      ConfigTrustAuditReason(AVerdict, Name))
  else
    EmitApplicationAudit(gckConfigPermissions, gcdDeny, AVerdict.ConfigPath,
      ConfigTrustAuditReason(AVerdict, Name));
end;

function TGocciaCLIApplication.CommandLineGrantDescription: string;

  procedure AddFlag(const AText: string);
  begin
    if Result <> '' then
      Result := Result + ' ';
    Result := Result + AText;
  end;

  procedure AddScopeOption(const AOption: TScopeListOption);
  var
    Scopes: string;
    I: Integer;
  begin
    if not AOption.Present then
      Exit;
    if AOption.Unscoped then
      AddFlag('--' + AOption.LongName);
    if AOption.Scopes.Count = 0 then
      Exit;
    Scopes := '';
    for I := 0 to AOption.Scopes.Count - 1 do
    begin
      if I > 0 then
        Scopes := Scopes + ',';
      Scopes := Scopes + AOption.Scopes[I];
    end;
    AddFlag('--' + AOption.LongName + '=' + Scopes);
  end;

var
  Capability: TGocciaCapability;
begin
  Result := '';
  if not Assigned(FEngineOptions) then
    Exit;
  for Capability := Low(TGocciaCapability) to High(TGocciaCapability) do
    AddScopeOption(FEngineOptions.Capabilities.AllowOption(Capability));
  for Capability := Low(TGocciaCapability) to High(TGocciaCapability) do
    AddScopeOption(FEngineOptions.Capabilities.DenyOption(Capability));
  if FEngineOptions.UnsafeFunctionConstructor.Present then
    AddFlag('--' + FEngineOptions.UnsafeFunctionConstructor.LongName);
  if FEngineOptions.UnsafeShadowRealm.Present then
    AddFlag('--' + FEngineOptions.UnsafeShadowRealm.LongName);
end;

function TGocciaCLIApplication.CapabilityProvenance(
  const AVerdict: TGocciaConfigTrustVerdict): string;
var
  CommandLine: string;
begin
  Result := '';
  CommandLine := CommandLineGrantDescription;
  if CommandLine <> '' then
    Result := 'cli ' + CommandLine;
  if AVerdict.State <> ctsNoRequest then
  begin
    if Result <> '' then
      Result := Result + '; ';
    Result := Result + 'config ' + AVerdict.ConfigPath + ' ' +
      ConfigTrustAuditReason(AVerdict, Name);
  end
  else if AVerdict.Request.DeclaresDenies then
  begin
    { A deny-only config needs no trust, but its denies shape the set. }
    if Result <> '' then
      Result := Result + '; ';
    Result := Result + 'config ' + AVerdict.ConfigPath + ' denies only';
  end;
  if Result = '' then
    Result := 'defaults';
end;

function TGocciaCLIApplication.ShouldApplyRootConfig(
  const APaths: TStringList; const AConfigPath: string;
  const AExplicitConfig: Boolean): Boolean;
begin
  Result := True;
end;

const
  LOG_BUFFER_BYTES = 64 * 1024;

procedure TGocciaCLIApplication.HandleConsoleLog(const AMethod, ALine: string);
var
  Line: TBytes;
begin
  Line := EncodeUTF8WithReplacement('[' + AMethod + '] ' + ALine +
    LineEnding);
  CriticalSectionEnter(FLogLock);
  try
    if FLogBuffered + Length(Line) > Length(FLogBuffer) then
    begin
      if FLogBuffered > 0 then
        FLogStream.WriteBuffer(FLogBuffer[0], FLogBuffered);
      FLogBuffered := 0;
    end;
    if Length(Line) > Length(FLogBuffer) then
      FLogStream.WriteBuffer(Line[0], Length(Line))
    else if Length(Line) > 0 then
    begin
      Move(Line[0], FLogBuffer[FLogBuffered], Length(Line));
      Inc(FLogBuffered, Length(Line));
    end;
  finally
    CriticalSectionLeave(FLogLock);
  end;
end;

{ Opened through CreateHostOutputStream, so a log a config names is created
  where the config was allowed to put it even if a directory on the way was
  swapped after the config was read. }
procedure TGocciaCLIApplication.OpenLogFile;
begin
  if FLogFileOpen then
    Exit;
  CriticalSectionInit(FLogLock);
  try
    FLogStream := CreateHostOutputStream(FLog.Value);
    SetLength(FLogBuffer, LOG_BUFFER_BYTES);
    FLogBuffered := 0;
    FLogFileOpen := True;
  except
    CriticalSectionDone(FLogLock);
    raise;
  end;
end;

procedure TGocciaCLIApplication.CloseLogFile;
begin
  if not FLogFileOpen then
    Exit;
  try
    if FLogBuffered > 0 then
      FLogStream.WriteBuffer(FLogBuffer[0], FLogBuffered);
  finally
    FreeAndNil(FLogStream);
    FLogBuffer := nil;
    FLogBuffered := 0;
    FLogFileOpen := False;
    CriticalSectionDone(FLogLock);
  end;
end;

procedure TGocciaCLIApplication.HandleCapabilityAudit(
  const AEvent: TGocciaCapabilityAuditEvent);
var
  Line: TBytes;
begin
  Line := EncodeUTF8WithReplacement(AEvent.ToJSON + sLineBreak);
  CriticalSectionEnter(FAuditLogLock);
  try
    if Length(Line) > 0 then
      FAuditLogStream.WriteBuffer(Line[0], Length(Line));
  finally
    CriticalSectionLeave(FAuditLogLock);
  end;
end;

procedure TGocciaCLIApplication.OpenAuditLog;
begin
  if FAuditLogOpen then
    Exit;
  CriticalSectionInit(FAuditLogLock);
  try
    FAuditLogStream := CreateHostOutputStream(FAuditLog.Value);
    FAuditLogOpen := True;
  except
    FAuditLogStream.Free;
    FAuditLogStream := nil;
    CriticalSectionDone(FAuditLogLock);
    raise;
  end;
end;

procedure TGocciaCLIApplication.CloseAuditLog;
begin
  if not FAuditLogOpen then
    Exit;
  try
    FreeAndNil(FAuditLogStream);
  finally
    FAuditLogOpen := False;
    CriticalSectionDone(FAuditLogLock);
  end;
end;

procedure TGocciaCLIApplication.ValidateOutputPaths;
var
  LogPath: string;
  AuditPath: string;
begin
  if not FLog.Present or not FAuditLog.Present then
    Exit;

  LogPath := ExpandFileName(FLog.Value);
  AuditPath := ExpandFileName(FAuditLog.Value);
  {$IF DEFINED(DARWIN) OR DEFINED(MSWINDOWS)}
  if SameText(LogPath, AuditPath) then
  {$ELSE}
  if LogPath = AuditPath then
  {$ENDIF}
    raise Exception.Create(
      '--log and --audit-log must write to different files');
end;

procedure TGocciaCLIApplication.Validate;
begin
  // Override point for subclasses
end;

function TGocciaCLIApplication.StdinUsage: TGocciaStdinUsage;
begin
  Result := suNone;
end;

function TGocciaCLIApplication.HasNonPathInput: Boolean;
begin
  Result := False;
end;

function TGocciaCLIApplication.ExtraHelpText: string;
begin
  Result := '';
end;

procedure TGocciaCLIApplication.ValidateCommandLine(const APaths: TStringList);
begin
  // Override point for subclasses
end;

procedure TGocciaCLIApplication.AfterExecute;
begin
  // Override point for subclasses
end;

function TGocciaCLIApplication.CoverageRequested: Boolean;
var
  TurnedOff: TConfigEntryArray;

  { Whether AOption asks for coverage. A config's `"coverage": false` holds
    against an option that this config or one it extends sets. }
  function AskedForBy(const AOption: TOptionBase): Boolean;
  var
    Named: TConfigEntryArray;
  begin
    if AOption.FromCommandLine or (TurnedOff = nil) then
      Exit(AOption.Present);
    Named := EffectiveConfigEntries(FRootConfigEntries, AOption);
    Result := (Named <> nil) and not ConfigIsOrExtends(FRootConfigEntries,
      TurnedOff[0].SourcePath, Named[0].SourcePath);
  end;

begin
  if FCoverageOptions.Enabled.Present then
    Exit(True);
  { not present, so a value that a config gives it is false }
  TurnedOff := EffectiveConfigEntries(FRootConfigEntries,
    FCoverageOptions.Enabled);
  Result := AskedForBy(FCoverageOptions.Format) or
    AskedForBy(FCoverageOptions.OutputPath);
end;

procedure ShutdownCoverageIfEnabled(const AOptions: TGocciaCoverageOptions);
begin
  if (TGocciaCoverageTracker.Instance <> nil) then
    TGocciaCoverageTracker.Shutdown;
end;

procedure InitializeProfilerIfEnabled(const AOptions: TGocciaProfilerOptions);
begin
  if AOptions.Mode.Present then
  begin
    TGocciaProfiler.Initialize;
    TGocciaProfiler.Instance.Enabled := True;

    case AOptions.Mode.Value of
      Goccia.CLI.Options.pmOpcodes:
        TGocciaProfiler.Instance.Mode := [Goccia.Profiler.pmOpcodes];
      Goccia.CLI.Options.pmFunctions:
        TGocciaProfiler.Instance.Mode := [Goccia.Profiler.pmFunctions];
      Goccia.CLI.Options.pmAll:
        TGocciaProfiler.Instance.Mode := [Goccia.Profiler.pmOpcodes,
          Goccia.Profiler.pmFunctions];
      Goccia.CLI.Options.pmCompile:
        begin
          TGocciaProfiler.Instance.Mode := [Goccia.Profiler.pmCompile];
          TGocciaCompileProfiler.Initialize;
        end;
    end;
  end;
end;

procedure ShutdownProfilerIfEnabled(const AOptions: TGocciaProfilerOptions);
begin
  if (TGocciaProfiler.Instance <> nil) then
    TGocciaProfiler.Shutdown;
  if (TGocciaCompileProfiler.Instance <> nil) then
    TGocciaCompileProfiler.Shutdown;
end;

function TGocciaCLIApplication.GetJobCount(const AFileCount: Integer): Integer;
begin
  if AFileCount <= 1 then
    Exit(1);
  if Assigned(FJobs) and FJobs.Present then
    Result := Max(1, FJobs.Value)
  else
    Result := DefaultJobCount;
  Result := Min(Result, AFileCount);
end;

function TGocciaCLIApplication.DefaultJobCount: Integer;
begin
  Result := GetProcessorCount;
end;

procedure TGocciaCLIApplication.InitializeSingletons;
begin
  if Assigned(FCoverageOptions) and CoverageRequested then
  begin
    TGocciaCoverageTracker.Initialize;
    TGocciaCoverageTracker.Instance.Enabled := True;
  end;
  if Assigned(FProfilerOptions) then
    InitializeProfilerIfEnabled(FProfilerOptions);
end;

procedure TGocciaCLIApplication.ShutdownSingletons;
begin
  if Assigned(FProfilerOptions) then
    ShutdownProfilerIfEnabled(FProfilerOptions);
  if Assigned(FCoverageOptions) then
    ShutdownCoverageIfEnabled(FCoverageOptions);
end;

function ResolveConfigStartDirectory(const APaths: TStringList): string;
var
  FirstPath: string;
begin
  if APaths.Count > 0 then
  begin
    FirstPath := ExpandFileName(APaths[0]);
    if HostDirectoryExists(FirstPath) then
      Exit(FirstPath);
    if FileExists(FirstPath) or (ExtractFilePath(FirstPath) <> '') then
      Exit(ExtractFilePath(FirstPath));
  end;
  Result := HostCurrentDirectory;
end;

function TGocciaCLIApplication.MultifileEnabled: Boolean;
begin
  Result := Assigned(FMultifile) and FMultifile.Present;
end;

procedure TGocciaCLIApplication.AddPerFileInputs(const AInputs: TStrings);
begin
end;

function TGocciaCLIApplication.FileRunMakesMoreEngines: Boolean;
begin
  Result := False;
end;

{ The path AEntry's value names, against the directory of its config file. }
function ConfigEntryPath(const AEntry: TConfigEntry): string;
begin
  if IsAbsoluteFilePath(AEntry.Value) then
    Result := ExpandHostFileName(AEntry.Value)
  else
    Result := ExpandHostFileName(IncludeTrailingPathDelimiter(
      ExtractFileDir(AEntry.SourcePath)) + AEntry.Value);
end;

procedure TGocciaCLIApplication.AddOptionInputs(const AInputs: TStrings;
  const AOption: TOptionBase);
var
  Entries: TConfigEntryArray;
  I: Integer;
begin
  if not AOption.Present then
    Exit;
  if AOption.FromCommandLine then
  begin
    if AOption is TRepeatableOption then
      for I := 0 to TRepeatableOption(AOption).Values.Count - 1 do
        AInputs.Add(AOption.LongName + '=' +
          TRepeatableOption(AOption).Values[I])
    else if AOption is TStringOption then
      AInputs.Add(AOption.LongName + '=' + TStringOption(AOption).Value);
    Exit;
  end;
  Entries := ConfigNamedEntries(AOption);
  for I := 0 to High(Entries) do
    AInputs.Add(AOption.LongName + '=' + ConfigEntryPath(Entries[I]));
end;

procedure TGocciaCLIApplication.AddEngineOptionInputs(const AInputs: TStrings);
begin
  { an import map is read against the working directory wherever it is named
    (ConfigureModuleResolver) }
  if FEngineOptions.ImportMap.Present then
    AInputs.Add(FEngineOptions.ImportMap.LongName + '=' +
      FEngineOptions.ImportMap.Value);
  if FEngineOptions.ModuleManifests.FromCommandLine then
    AddOptionInputs(AInputs, FEngineOptions.ModuleManifests);
  AddRootConfigManifestInputs(AInputs);
end;

procedure TGocciaCLIApplication.AddRootConfigManifestInputs(
  const AInputs: TStrings);
var
  Cleared: Boolean;
  Entry: TConfigEntry;
  I: Integer;
begin
  { The nearest config's entries come first. As in the engine, only an empty
    array clears the configs one extends, not another value without a path, and
    of two equal keys in one config the last decides. }
  Cleared := False;
  for I := 0 to High(FRootConfigEntries) do
  begin
    Entry := FRootConfigEntries[I];
    if Cleared and
       (Entry.SourcePath <> FRootConfigEntries[I - 1].SourcePath) then
      Break;
    if Entry.Key <> FEngineOptions.ModuleManifests.LongName then
      Continue;
    Cleared := Entry.Kind = cvkEmptyArray;
    if (Entry.Kind = cvkString) and (Entry.Value <> '') then
      AInputs.Add(FEngineOptions.ModuleManifests.LongName + '=' +
        ConfigEntryPath(Entry));
  end;
end;

procedure TGocciaCLIApplication.ConfigureResolver(
  const AResolver: TGocciaModuleResolver; const AEntryFileName: string);
var
  CommandLineAliases: TStrings;
  Entries: TConfigEntryArray;
  I: Integer;
begin
  CommandLineAliases := nil;
  if FEngineOptions.Aliases.FromCommandLine then
    CommandLineAliases := FEngineOptions.Aliases.Values;
  ConfigureModuleResolver(AResolver, AEntryFileName,
    FEngineOptions.ImportMap.ValueOr(''), CommandLineAliases,
    HostCurrentDirectory);
  Entries := ConfigNamedEntries(FEngineOptions.Aliases);
  for I := 0 to High(Entries) do
    AddInlineAlias(AResolver, Entries[I].Value,
      ExtractFilePath(ExpandHostFileName(Entries[I].SourcePath)));
end;

procedure TGocciaCLIApplication.ConfigureResolver(
  const AResolver: TGocciaModuleResolver; const AEntryFileName: string);
var
  CommandLineAliases: TStrings;
  Entries: TConfigEntryArray;
  I: Integer;
begin
  CommandLineAliases := nil;
  if FEngineOptions.Aliases.FromCommandLine then
    CommandLineAliases := FEngineOptions.Aliases.Values;
  ConfigureModuleResolver(AResolver, AEntryFileName,
    FEngineOptions.ImportMap.ValueOr(''), CommandLineAliases,
    HostCurrentDirectory);
  Entries := ConfigNamedEntries(FEngineOptions.Aliases);
  for I := 0 to High(Entries) do
    AddInlineAlias(AResolver, Entries[I].Value,
      ExtractFilePath(ExpandHostFileName(Entries[I].SourcePath)));
end;

procedure TGocciaCLIApplication.RefuseRereadPipeInputs(const APaths: TStrings);
var
  Inputs: TStringList;
  ManyFiles: Boolean;
  I: Integer;
  InputPath: string;
begin
  ManyFiles := (APaths.Count > 1) or MultifileEnabled;
  for I := 0 to APaths.Count - 1 do
    if HostDirectoryExists(APaths[I]) then
      ManyFiles := True;
  if not ManyFiles and not FileRunMakesMoreEngines then
    Exit;
  Inputs := TStringList.Create;
  try
    AddPerFileInputs(Inputs);
    for I := 0 to Inputs.Count - 1 do
    begin
      InputPath := Inputs.ValueFromIndex[I];
      if HostFileExists(InputPath) and
         not HostPathNamesRegularFile(InputPath) then
        raise TCLIUsageError.CreateFmt(
          '--%s: "%s" is not a regular file, which can be read only once, ' +
          'and this run can make more than one engine, each reading it',
          [Inputs.Names[I], ShownPath(InputPath)]);
    end;
  finally
    Inputs.Free;
  end;
end;

function TGocciaCLIApplication.SourceRegistry: TGocciaSourceRegistry;
begin
  // Eagerly constructed in Create — guaranteed non-nil, no race.
  Result := FSourceRegistry;
end;

function TGocciaCLIApplication.LoadSourceFile(
  const AFileName: string): TStringList;
var
  Shown: string;
begin
  try
    Result := FSourceRegistry.Load(AFileName);
  except
    on E: Exception do
    begin
      if IsEngineFault(E) then
        raise;
      { the message names the file, as given or expanded, in quotes }
      Shown := ShownPathFor(AFileName);
      E.Message := MessageNamingFileAs(MessageNamingFileAs(E.Message,
        ExpandFileName(AFileName), Shown), AFileName, Shown);
      raise;
    end;
  end;
end;

function TGocciaCLIApplication.ExpandMultifileFiles(
  const AFiles: TStringList): TStringList;
var
  I, PartIndex: Integer;
  FileName, Extension, SectionName: string;
  RawSource: string;
  FullSource: TStringList;
  Sections: TObjectList<TStringList>;
  Section: TStringList;

  { A pipe cannot be read a second time: its text is registered under its
    name, and the registry owns it. }
  procedure HoldPipeSource;
  begin
    if not HostPathNamesRegularFile(FileName) then
    begin
      SourceRegistry.Register(FileName, FullSource);
      FullSource := nil;
    end;
  end;

begin
  Result := TStringList.Create;
  try
    if not MultifileEnabled then
    begin
      Result.AddStrings(AFiles);
      ValidateFileConfigs(Result);
      Exit;
    end;

    for I := 0 to AFiles.Count - 1 do
    begin
      FileName := AFiles[I];
      Extension := LowerCase(ExtractFileExt(FileName));

      // .gbc files are bytecode; multifile splitting does not apply.
      if Extension = EXT_GBC then
      begin
        Result.Add(FileName);
        Continue;
      end;

      try
        RawSource := ReadUTF8FileText(FileName);
      except
        on E: Exception do
        begin
          if IsEngineFault(E) then
            raise;
          // Fall through to the runner's own load-error handling.
          Result.Add(FileName);
          Continue;
        end;
      end;

      FullSource := CreateFileTextLines(RawSource);
      Sections := nil;
      try
        // Only treat as multifile when the input actually contains the
        // separator.  Sections.Count <= 1 alone is wrong: a file with
        // separators that trims down to a single non-empty section would
        // incorrectly fall through to the pass-through branch.
        if not ContainsMultifileSeparator(FullSource) then
        begin
          HoldPipeSource;
          Result.Add(FileName);
          Continue;
        end;

        Sections := SplitMultifileSource(FullSource);

        // Pure-separator inputs (no surviving sections) pass the original
        // name through so the runner reports the source consistently —
        // matches pre-fix behaviour for that edge case.
        if Sections.Count = 0 then
        begin
          HoldPipeSource;
          Result.Add(FileName);
          Continue;
        end;

        // Always extract index 0 — extraction shifts remaining items down.
        PartIndex := 0;
        while Sections.Count > 0 do
        begin
          Section := Sections.Extract(Sections[0]);
          Inc(PartIndex);
          SectionName := BuildMultifileSectionName(FileName, PartIndex);
          SourceRegistry.Register(SectionName, Section);
          Result.Add(SectionName);
        end;
      finally
        Sections.Free;
        FullSource.Free;
      end;
    end;
    ValidateFileConfigs(Result);
  except
    Result.Free;
    raise;
  end;
end;

function TGocciaCLIApplication.SplitStdinMultifile(
  const AStdinSource: TStringList): TStringList;
var
  Sections: TObjectList<TStringList>;
  Section: TStringList;
  SectionName: string;
  PartIndex: Integer;
begin
  Result := TStringList.Create;
  try
    if not MultifileEnabled then
    begin
      SourceRegistry.Register(STDIN_FILE_NAME, AStdinSource);
      Result.Add(STDIN_FILE_NAME);
      Exit;
    end;

    // Only treat as multifile when the input actually contains the
    // separator.  See ExpandMultifileFiles for why "section count" is
    // not a reliable proxy.
    if not ContainsMultifileSeparator(AStdinSource) then
    begin
      SourceRegistry.Register(STDIN_FILE_NAME, AStdinSource);
      Result.Add(STDIN_FILE_NAME);
      Exit;
    end;

    Sections := SplitMultifileSource(AStdinSource);
    try
      if Sections.Count = 0 then
      begin
        // Pure-separator stdin: register the (now empty-ish) source
        // under the canonical stdin name to keep ownership clear.
        SourceRegistry.Register(STDIN_FILE_NAME, AStdinSource);
        Result.Add(STDIN_FILE_NAME);
        Exit;
      end;

      // Register each section, then free the original wrapper since
      // its contents have been redistributed into sections.
      // Always extract index 0 — extraction shifts remaining items down.
      PartIndex := 0;
      while Sections.Count > 0 do
      begin
        Section := Sections.Extract(Sections[0]);
        Inc(PartIndex);
        SectionName := BuildMultifileSectionName(STDIN_FILE_NAME,
          PartIndex);
        SourceRegistry.Register(SectionName, Section);
        Result.Add(SectionName);
      end;
      AStdinSource.Free;
    finally
      Sections.Free;
    end;
  except
    Result.Free;
    raise;
  end;
end;

{ Resolve an explicit --config value to a concrete file path.
  Accepts either a path to a config file or to a directory containing
  goccia.toml / goccia.json5 / goccia.json (priority order).  The
  directory form checks only that directory and does not walk upward,
  so the user gets exactly what they asked for and a typo errors out
  rather than silently picking up a parent's config.  Raises when the
  path does not exist or when a directory contains no recognised
  config file. }
function ResolveExplicitConfigPath(const AValue: string): string;
var
  Expanded, Candidate: string;
  E: Integer;
begin
  Expanded := ExpandFileName(AValue);

  if HostDirectoryExists(Expanded) then
  begin
    for E := 0 to High(CONFIG_FILE_EXTENSIONS) do
    begin
      Candidate := IncludeTrailingPathDelimiter(Expanded) +
        CONFIG_FILE_BASE_NAME + CONFIG_FILE_EXTENSIONS[E];
      { a pipe too: its text is read once and held (RootConfigText) }
      if FileExists(Candidate) then
        Exit(Candidate);
    end;
    raise Exception.CreateFmt(
      'No %s.{toml,json5,json} found in config directory: %s',
      [CONFIG_FILE_BASE_NAME, AValue]);
  end;

  if FileExists(Expanded) then
    Exit(Expanded);

  raise Exception.CreateFmt('Config path not found: %s', [AValue]);
end;

procedure TGocciaCLIApplication.Execute;
var
  Paths: TStringList;
  ConfigPath, ConfigStartDir, WorkingDirectoryRefusal: string;
  RootConfigEntries: TConfigEntryArray;
  I: Integer;

  { Built on demand — the common case never renders help at all. }
  function BuildHelpText: string;
  begin
    Result := GenerateHelpText(Name, UsageLine, FAllOptions);
    if StdinUsage <> suNone then
      Result := Result + sLineBreak + StdinUsageNote(Name, StdinUsage);
    if ExtraHelpText <> '' then
      Result := Result + sLineBreak + ExtraHelpText;
  end;

begin
  Configure;

  FHelp := TFlagOption.Create('help', 'Show this help message');
  FHelp.ShortName := 'h';

  FJobs := TIntegerOption.Create('jobs', 'Number of parallel worker threads');
  FJobs.ShortName := 'j';
  FJobs.AllowAttachedShortValue := True;

  FLog := TStringOption.Create('log', 'Write console output to a log file');
  FAuditLog := TStringOption.Create('audit-log',
    'Write capability audit events as JSON Lines');
  FLog.WritesHostFile := True;
  FAuditLog.WritesHostFile := True;

  FMultifile := TFlagOption.Create('multifile',
    'Split each input (file or stdin) on "---" lines and run each ' +
    'section as an independent file');

  FConfig := TStringOption.Create('config',
    'Path to a config file or a directory containing one (skips auto-discovery)');
  FConfig.NamesHostPath := True;

  CreateTrustOptions;

  if Assigned(FEngineOptions) then
  begin
    FEngineOptions.Capabilities.HideUnsupported(HonoredCapabilities);
    FEngineOptions.HideUnsupportedSettings(HonoredSettings);
  end;

  BuildAllOptions;
  // Append common application options after BuildAllOptions so
  // they appear in help
  SetLength(FAllOptions, Length(FAllOptions) + 5);
  FAllOptions[High(FAllOptions) - 4] := FJobs;
  FAllOptions[High(FAllOptions) - 3] := FLog;
  FAllOptions[High(FAllOptions) - 2] := FAuditLog;
  FAllOptions[High(FAllOptions) - 1] := FMultifile;
  FAllOptions[High(FAllOptions)] := FConfig;
  FAllOptions := ConcatOptions([FAllOptions, TrustOptions]);

  { Parse CLI first so we know the entry file. }
  Paths := ParseCommandLine(FAllOptions, True);
  try
    if FHelp.Present then
    begin
      Write(BuildHelpText);
      Exit;
    end;

    { A file name is the UTF-8 of its text (ADR 0340). A working directory
      whose name is not UTF-8 has no text: a path relative to it, a config
      found from it and a scope given as `.` would each name the directory
      whose name has U+FFFD in place of those bytes, so the run ends here,
      after --help and before the first relative path is resolved. }
    WorkingDirectoryRefusal := HostWorkingDirectoryRefusal;
    if WorkingDirectoryRefusal <> '' then
      raise TCLIUsageError.Create(WorkingDirectoryRefusal);

    { --trust, --untrust, and --list-trusted manage the trust store and run
      nothing, so they come before the no-argument rule. }
    ValidateTrustOptions(Paths);
    if TrustModeCount > 0 then
    begin
      RunTrustMode;
      Exit;
    end;

    { clig.dev: "If your command is expecting to have something piped
      to it and stdin is an interactive terminal, display help
      immediately and quit."  Without this, a bare invocation at a
      terminal blocks on ReadLn until the platform's end-of-input keys
      (EndOfInputKeys) are pressed and looks stuck.  Help
      goes to stderr because this is an error, not a request for help,
      which also keeps stdout clean for --output=json callers. }
    if (StdinUsage <> suNone) and
       (DecideStdinInput((Paths.Count > 0) or HasNonPathInput,
          (Paths.Count = 1) and IsStdinPath(Paths[0]),
          IsInputTerminal) = sdShowUsage) then
    begin
      Write(ErrOutput, BuildHelpText);
      WriteLn(ErrOutput);
      Write(ErrOutput, NoInputAtTerminalMessage(Name, StdinUsage));
      ExitCode := EXIT_CODE_USAGE;
      Exit;
    end;

    ValidateCommandLine(Paths);

    { Capabilities and limits this binary cannot honor are usage errors on
      the command line (ADR 0122); a malformed scope is an invalid value. }
    if Assigned(FEngineOptions) then
    begin
      FEngineOptions.Capabilities.ValidateHonored(Name, HonoredCapabilities);
      ValidateHonoredSettings(FEngineOptions, Name, HonoredSettings);
      FEngineOptions.Capabilities.ValidateScopes(HostCurrentDirectory);
    end;

    { Snapshot CLI origin: any option Present at this point was set
      by the command line.  ApplyConfigFile below may set additional
      options, but those will not be marked FromCommandLine. }
    for I := 0 to High(FAllOptions) do
      if FAllOptions[I].Present then
        FAllOptions[I].MarkFromCommandLine;

    { Resolve the root config path.  When --config is given it takes
      precedence over auto-discovery and a missing path is a hard
      error so a typo is not silently ignored.  The value may point
      to a config file directly or to a directory containing
      goccia.toml / goccia.json5 / goccia.json (priority order); the
      directory form does NOT walk upward.  Otherwise walk up from
      the entry file's directory.  Either way, CLI options are skipped
      during application. }
    EnsureConfigParsersRegistered;
    if FConfig.Present then
    begin
      ConfigPath := ResolveExplicitConfigPath(FConfig.Value);
    end
    else
    begin
      ConfigStartDir := ResolveConfigStartDirectory(Paths);
      ConfigPath := DiscoverConfigFile(ConfigStartDir,
        [CONFIG_FILE_BASE_NAME], CONFIG_FILE_EXTENSIONS);
    end;
    FRootConfigExplicit := FConfig.Present;
    if (ConfigPath <> '') and
       ShouldApplyRootConfig(Paths, ConfigPath, FConfig.Present) then
    begin
      FRootConfigPath := ConfigPath;
      FRootConfigKey := TrustKeyForPath(ConfigPath);
      { a pipe can be read once: its text is held for the engines' virtual
        modules (RootConfigText) }
      FRootConfigHeld := not HostPathNamesRegularFile(ConfigPath);
      if FRootConfigHeld then
      begin
        FRootConfigText := ReadUTF8FileText(ConfigPath);
        RootConfigEntries := ParseConfigText(ConfigPath, FRootConfigText);
      end
      else
        RootConfigEntries := ParseConfigFile(ConfigPath);
      FRootConfigEntries := RootConfigEntries;
      { unsafe-* keys are RequiresTrust and skipped here: they reach an
        engine through the governing config's trust verdict. }
      ApplyConfigEntries(RootConfigEntries, FAllOptions);
      ConfineConfigOutputPaths(RootConfigEntries);
      { A malformed permissions block fails the run before anything else. }
      ReadConfigPermissionRequest(RootConfigEntries, ConfigPath);
    end
    else
    begin
      FRootConfigPath := '';
      FRootConfigKey := '';
    end;
    { the root --hide-paths shows files relative to: the root config's
      directory, else the working directory (ADR 0225). Whether a file's paths
      are hidden resolves per file (ADR 0229); the main thread's messages,
      which belong to no single file, follow the command line and the root
      config, both applied by now (an engine sets its file's for its own
      thread) }
    if Assigned(FEngineOptions) then
    begin
      if FRootConfigPath <> '' then
        FEngineOptions.DiagnosticPathRoot :=
          DiagnosticPathRootOf(ExtractFileDir(ExpandFileName(FRootConfigPath)))
      else
        FEngineOptions.DiagnosticPathRoot := DiagnosticPathRootOf(HostCurrentDirectory);
      if FEngineOptions.HidePaths.Present then
        SetStackPathRoot(UTF8Decode(FEngineOptions.DiagnosticPathRoot))
      else
        SetStackPathRoot('');
    end;

    { Every config's permission requests are checked against the trust store
      (or -P / --ignore-config-permissions) before any file runs, in the
      ValidateFileConfigs pass. }
    CreateTrustGate;

    Validate;
    ValidateOutputPaths;
    RefuseRereadPipeInputs(Paths);

    if FLog.Present then
      OpenLogFile;
    if FAuditLog.Present then
      OpenAuditLog;

    InitializeSingletons;
    try
      ExecuteWithPaths(Paths);
      AfterExecute;
    finally
      ShutdownSingletons;
      CloseAuditLog;
      CloseLogFile;
    end;
  finally
    Paths.Free;
  end;
end;

end.
