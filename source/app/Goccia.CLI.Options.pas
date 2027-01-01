unit Goccia.CLI.Options;

{$I Goccia.inc}

interface

uses
  SysUtils,

  CLI.Options,

  Goccia.Capabilities,
  Goccia.CLI.Arguments,
  Goccia.CLI.ConfigFile,
  Goccia.CLI.OptionTraits,
  Goccia.CLI.Permissions,
  Goccia.HostOutputFiles,
  Goccia.SourcePipeline;

type
  { detect asks for the default: an .mjs or .mts entry is a Module, and any
    other entry's goal is detected from its source (ADR 0140) }
  TGocciaSourceType = (stScript, stModule, stDetect);

const
  { The release that removed --mode and the "mode" config key, when bytecode
    became the only way GocciaScript executes. }
  EXECUTION_MODE_REMOVED_IN_VERSION = '0.15.0';
  EXECUTION_MODE_REMOVED_FLAG_HINT =
    'bytecode is the only execution mode, so drop the option';
  EXECUTION_MODE_REMOVED_CONFIG_HINT =
    'bytecode is the only execution mode, so drop the key';
  { --max-stack's default as the help states it: the engine's own bound on
    nested calls (FRAME_MAX in Goccia.VM), which 0 also selects }
  DEFAULT_MAX_STACK_DEPTH = 200000;

type
  TGocciaCompatibilityFlagDescriptor = record
    OptionName: string;
    HelpText: string;
  end;

  { The limits a binary may honor. A binary that does not honor one rejects
    it on the command line and ignores it in config. }
  TGocciaRuntimeSetting = (grsTimeout, grsMaxMemory, grsMaxInstructions,
    grsMaxStack, grsMaxFetchBytes);
  TGocciaHonoredSettings = set of TGocciaRuntimeSetting;

  { The `--allow-<cap>[=scope,...]` / `--deny-<cap>[=scope,...]` grammar
    (ADR 0122). Every option is command-line-only: config files declare
    permissions in their `permissions` block instead. }
  TGocciaCapabilityOptions = class
  private
    FAllow: array[TGocciaCapability] of TScopeListOption;
    FDeny: array[TGocciaCapability] of TScopeListOption;
  public
    constructor Create;
    destructor Destroy; override;

    function Options: TOptionArray;
    function AllowOption(const ACapability: TGocciaCapability):
      TScopeListOption;
    function DenyOption(const ACapability: TGocciaCapability):
      TScopeListOption;
    { Hides the options of capabilities the binary cannot grant. They stay
      parseable, so ValidateHonored can name the problem. }
    procedure HideUnsupported(const AHonored: TGocciaHonoredCapabilities);
    { Raises TCLIUsageError for an --allow-* the binary cannot grant. A
      --deny-* is always accepted. }
    procedure ValidateHonored(const AProgramName: string;
      const AHonored: TGocciaHonoredCapabilities);
    { Raises TParseError for a command-line scope the capability does not
      accept. }
    procedure ValidateScopes(const AWorkingDirectory: string);
  end;

  TGocciaEngineOptions = class
  private
    FSourceType: TEnumOption<TGocciaSourceType>;
    FCompatibilityFlags: array[TGocciaCompatibility] of TFlagOption;
    FImportMap: TStringOption;
    FAliases: TRepeatableOption;
    FCachedOnly: TFlagOption;
    FCapabilities: TGocciaCapabilityOptions;
    FTimeout: TDurationOption;
    FMaxMemory: TByteSizeOption;
    FMaxInstructions: TCountOption;
    FMaxStack: TCountOption;
    FMaxFetchBytes: TByteSizeOption;
    FUnsafeFunctionConstructor: TFlagOption;
    FUnsafeShadowRealm: TFlagOption;
    FDeterministic: TGocciaSeedFlagOption;
    FHidePaths: TFlagOption;
    FDiagnosticPathRoot: string;
    FWarningUnsupportedFeatures: TFlagOption;
    FStrictTypes: TFlagOption;
    FExperimentalAST: TFlagOption;
    FInspectDepth: TIntegerOption;
    FModule: TRepeatableOption;
    FModules: TRepeatableOption;
    FRemoved: TOptionList;
  public
    constructor Create;
    destructor Destroy; override;

    function Options: TOptionArray;
    function CompatibilityFlagOption(
      const AFlag: TGocciaCompatibility): TFlagOption;
    function SettingOption(const ASetting: TGocciaRuntimeSetting): TOptionBase;
    { Hides the limits a binary does not apply from --help and makes config
      files ignore them without validation. }
    procedure HideUnsupportedSettings(const AHonored: TGocciaHonoredSettings);
    property SourceType: TEnumOption<TGocciaSourceType> read FSourceType;
    property ImportMap: TStringOption read FImportMap;
    property Aliases: TRepeatableOption read FAliases;
    property CachedOnly: TFlagOption read FCachedOnly;
    property Capabilities: TGocciaCapabilityOptions read FCapabilities;
    property Timeout: TDurationOption read FTimeout;
    property MaxMemory: TByteSizeOption read FMaxMemory;
    property MaxInstructions: TCountOption read FMaxInstructions;
    property MaxStack: TCountOption read FMaxStack;
    property MaxFetchBytes: TByteSizeOption read FMaxFetchBytes;
    property UnsafeFunctionConstructor: TFlagOption read FUnsafeFunctionConstructor;
    property UnsafeShadowRealm: TFlagOption read FUnsafeShadowRealm;
    property Deterministic: TGocciaSeedFlagOption read FDeterministic;
    property HidePaths: TFlagOption read FHidePaths;
    { the directory files are shown relative to when --hide-paths is on: the
      root config's, or the working directory without one. A nested config
      does not move it (ADR 0225); Goccia.CLI.Application sets it once the
      root config is read. Whether a file's paths are hidden resolves per file
      like any other option (ADR 0229): a file whose settings turn it on gets
      this root (ResolveFileSettings), so its lines and its engine thread's
      ShownHostPath agree; a sandbox engine gets '' instead, its paths being
      virtual. }
    property DiagnosticPathRoot: string read FDiagnosticPathRoot
      write FDiagnosticPathRoot;
    { APath as a line that belongs to no single file shows it (a config's
      warning, a path that is not there, an output two bundler inputs share):
      hidden relative to DiagnosticPathRoot, or as <external>/<name>
      (Goccia.DiagnosticPaths), when the command line or the root config
      turns --hide-paths on; as it is otherwise. A line about one file uses
      that file's setting instead (TGocciaCLIApplication.ShownPathFor). }
    function ShownPath(const APath: string): string;
    { APath hidden under DiagnosticPathRoot when AHide, as it is otherwise }
    function ShownPathWhen(const APath: string; const AHide: Boolean): string;
    { Shows each path that AError's message names as ShownPathWhen does. Only
      the first call for an error counts, so a file's own setting stands. }
    procedure ShowRefusedOutputWhen(const AError: EHostOutputRefused; const AHide: Boolean);
    { The same for any error from writing AOutputPath }
    procedure ShowOutputErrorWhen(const AError: Exception; const AOutputPath: string; const AHide: Boolean);
    property WarningUnsupportedFeatures: TFlagOption read FWarningUnsupportedFeatures;
    property StrictTypes: TFlagOption read FStrictTypes;
    property ExperimentalAST: TFlagOption read FExperimentalAST;
    property InspectDepth: TIntegerOption read FInspectDepth;
    property ModuleDefinitions: TRepeatableOption read FModule;
    property ModuleManifests: TRepeatableOption read FModules;
  end;

  TGocciaCoverageFormat = (cfLcov, cfJson);

  TGocciaCoverageOptions = class
  private
    FEnabled: TFlagOption;
    FFormat: TEnumOption<TGocciaCoverageFormat>;
    FOutputPath: TStringOption;
  public
    constructor Create;
    destructor Destroy; override;

    function Options: TOptionArray;

    property Enabled: TFlagOption read FEnabled;
    property Format: TEnumOption<TGocciaCoverageFormat> read FFormat;
    property OutputPath: TStringOption read FOutputPath;
  end;

  { pmAll is opcodes and functions; pmCompile (the parse and compile phase,
    Goccia.Profiler.Compile) stays out of it, so the deterministic
    benchmark profiles that CI captures with all keep their content. }
  TGocciaProfileMode = (pmOpcodes, pmFunctions, pmAll, pmCompile);
  TGocciaProfileFormat = (pfFlamegraph);

  TGocciaProfilerOptions = class
  private
    FMode: TEnumOption<TGocciaProfileMode>;
    FOutputPath: TStringOption;
    FFormat: TEnumOption<TGocciaProfileFormat>;
  public
    constructor Create;
    destructor Destroy; override;

    function Options: TOptionArray;

    { Selects the mode that the other options imply when --profile is not
      given: functions for --profile-format, all for --profile-deterministic
      (ADeterministic). Raises TCLIUsageError for an output without a mode,
      and for a flamegraph without a file or from a mode that records no call
      stacks. }
    procedure ResolveMode(const ADeterministic: Boolean);

    property Mode: TEnumOption<TGocciaProfileMode> read FMode;
    property OutputPath: TStringOption read FOutputPath;
    property Format: TEnumOption<TGocciaProfileFormat> read FFormat;
  end;

  { GocciaRunner's sandbox mode (ADR 0122). --copy, --copy-rw, --entry,
    --diff, and --diff-file are command-line-only: a config file declares the
    same inputs in its "sandbox" section, which needs trust. --sandbox is
    ConfigIgnored so that the "sandbox" key, which shares its name, is left
    to that section's reader (Goccia.CLI.Permissions) instead of being read
    as a flag. --max-fs-bytes and --max-fs-nodes are ordinary limits. }
  TGocciaSandboxOptions = class
  private
    FSandbox: TFlagOption;
    FCopy: TRepeatableOption;
    FCopyReadWrite: TRepeatableOption;
    FEntry: TStringOption;
    FCwd: TStringOption;
    FDiff: TOptionalStringOption;
    FDiffFile: TStringOption;
    FMaxFsBytes: TByteSizeOption;
    FMaxFsNodes: TCountOption;
    FRemoved: TOptionList;
  public
    constructor Create;
    destructor Destroy; override;

    function Options: TOptionArray;
    { The option that switched sandbox mode on from the command line, as the
      user spelled it: `--sandbox`, `--copy`, or `--copy-rw`. '' when none
      did. }
    function CommandLineActivation: string;
    { The first sandbox-only option given on the command line (--entry,
      --diff, --diff-file, --max-fs-*), or ''. }
    function FirstSandboxOnlyCommandLineOption: string;

    property Sandbox: TFlagOption read FSandbox;
    property Copy: TRepeatableOption read FCopy;
    property CopyReadWrite: TRepeatableOption read FCopyReadWrite;
    property Entry: TStringOption read FEntry;
    property Cwd: TStringOption read FCwd;
    property Diff: TOptionalStringOption read FDiff;
    property DiffFile: TStringOption read FDiffFile;
    property MaxFsBytes: TByteSizeOption read FMaxFsBytes;
    property MaxFsNodes: TCountOption read FMaxFsNodes;
  end;


const
  ALL_RUNTIME_SETTINGS: TGocciaHonoredSettings = [grsTimeout, grsMaxMemory,
    grsMaxInstructions, grsMaxStack, grsMaxFetchBytes];

{ Raises TCLIUsageError for a limit given on the command line that the binary
  does not honor. Call after parsing and before config is applied. }
procedure ValidateHonoredSettings(const AEngineOptions: TGocciaEngineOptions;
  const AProgramName: string; const AHonored: TGocciaHonoredSettings);

{ The engine capability set for one file (ADR 0122): command-line allows and,
  when AConfigGrantsAccepted, the config request's allows, restricted to the
  capabilities the binary honors; then every command-line and config deny,
  which always win. Command-line path scopes resolve against
  AWorkingDirectory; the request's scopes are already absolute. AOptions may
  be nil for a binary without capability flags. }
function ResolveCapabilities(const AOptions: TGocciaCapabilityOptions;
  const ARequest: TGocciaConfigPermissionRequest;
  const AConfigGrantsAccepted: Boolean;
  const AHonored: TGocciaHonoredCapabilities;
  const AWorkingDirectory: string): TGocciaCapabilities;

{ For binaries with their own argument parser: True when AArgument is an
  --allow-<cap> or --deny-<cap> flag, validated exactly as the shared parser
  validates it (scope syntax and scope values raise TParseError, a missing
  scope TCLIUsageError). An --allow-* for a capability outside AHonored raises
  TCLIUsageError; a well-formed --deny-* is accepted. }
function TryHandleCapabilityArgument(const AArgument, AProgramName: string;
  const AHonored: TGocciaHonoredCapabilities): Boolean;

{ For binaries with their own argument parser: True when AArgument is
  --deterministic or --deterministic=<seed>, and then ASeed is its seed, 0
  without one; any other argument leaves ASeed as it is. A value that is no
  seed raises the shared parser's TParseError. }
function TryHandleDeterministicArgument(const AArgument: string;
  var ASeed: Int64): Boolean;

{ For binaries with their own argument parser: raises TCLIUsageError when
  AArgument is a limit (--timeout, --max-*) outside AHonored, with the same
  message the shared application gives. }
procedure RejectUnsupportedSettingArgument(const AArgument,
  AProgramName: string; const AHonored: TGocciaHonoredSettings);
{ For binaries with their own argument parser: raises TCLIUsageError when
  AArgument is the removed --mode option, with the same message the shared
  application gives. }
procedure RejectRemovedExecutionModeArgument(const AArgument: string);

function CompatibilityFlagDescriptor(
  const AFlag: TGocciaCompatibility): TGocciaCompatibilityFlagDescriptor;
procedure ResolveCompatibilityFlags(const AEngineOptions: TGocciaEngineOptions;
  const AFileConfig: TConfigEntryArray;
  out AFlags: TGocciaCompatibilityFlags);
function TryApplyCompatibilityFlagArg(const AArg: string;
  var AFlags: TGocciaCompatibilityFlags): Boolean;

implementation

uses
  Classes,

  Goccia.DiagnosticPaths,
  Goccia.FileUtils,
  Goccia.HostEnvironment;

const
  ENGINE_FIXED_OPTION_COUNT = 19;
  PERMISSIONS_GROUP = 'Permissions';
  LIMITS_GROUP = 'Limits';
  PERMISSIONS_CONFIG_HINT =
    '; declare it in the config''s "permissions" object instead';

type
  TGocciaCapabilityOptionText = record
    Placeholder: string;
    AllowHelp: string;
    AllowUnscopedMeaning: string;
    DenyHelp: string;
    DenyUnscopedMeaning: string;
    RequiresScope: Boolean;
  end;

const
  CAPABILITY_OPTION_TEXT: array[TGocciaCapability] of
    TGocciaCapabilityOptionText = (
    (Placeholder: '<path>';
     AllowHelp: 'Allow host reads beyond the project''s module graph, ' +
       'optionally only under <path> (relative to the working directory)';
     AllowUnscopedMeaning: 'allow reading every path';
     DenyHelp: 'Deny host reads under <path>; with no scope, also refuse ' +
       'imports from the project directory';
     DenyUnscopedMeaning: 'deny every read, including project imports';
     RequiresScope: False),
    (Placeholder: '<host>';
     AllowHelp: 'Allow fetch to host, host:port, *.domain, IP, or CIDR (no ' +
       'scope: every public host); a listed IP or CIDR also reaches that ' +
       'private address, and private reaches every private and loopback ' +
       'address';
     AllowUnscopedMeaning: 'allow every public host';
     DenyHelp: 'Deny fetch to these hosts even when allowed elsewhere ' +
       '(deny always wins)';
     DenyUnscopedMeaning: 'deny every host';
     RequiresScope: False),
    (Placeholder: '<library>';
     AllowHelp: 'Allow opening native libraries, optionally only these ' +
       'paths (enables the FFI global)';
     AllowUnscopedMeaning: 'allow every library';
     DenyHelp: 'Deny opening these native libraries (deny always wins)';
     DenyUnscopedMeaning: 'deny every library';
     RequiresScope: False),
    (Placeholder: '<source>';
     AllowHelp: 'Allow module sources outside the project: ' +
       'node_modules[=<dir>], or a provider package scope: github, ' +
       'github:<owner>, or github:<owner>/<repo>';
     AllowUnscopedMeaning: '';
     DenyHelp: 'Deny these module sources (deny always wins)';
     DenyUnscopedMeaning: '';
     RequiresScope: True)
  );

  SETTING_NAMES: array[TGocciaRuntimeSetting] of string = ('timeout',
    'max-memory', 'max-instructions', 'max-stack', 'max-fetch-bytes');

{ TGocciaCapabilityOptions }

constructor TGocciaCapabilityOptions.Create;
var
  Capability: TGocciaCapability;
  Text: TGocciaCapabilityOptionText;
begin
  inherited Create;
  for Capability := Low(TGocciaCapability) to High(TGocciaCapability) do
  begin
    Text := CAPABILITY_OPTION_TEXT[Capability];
    FAllow[Capability] := TScopeListOption.Create(
      PermissionKeyName(True, Capability), Text.AllowHelp, Text.Placeholder,
      PERMISSIONS_GROUP, Text.RequiresScope, Text.AllowUnscopedMeaning,
      IMPORT_SCOPE_REQUIREMENT);
    FDeny[Capability] := TScopeListOption.Create(
      PermissionKeyName(False, Capability), Text.DenyHelp, Text.Placeholder,
      PERMISSIONS_GROUP, Text.RequiresScope, Text.DenyUnscopedMeaning,
      IMPORT_SCOPE_REQUIREMENT);
    FAllow[Capability].CommandLineOnly := True;
    FAllow[Capability].ConfigHint := PERMISSIONS_CONFIG_HINT;
    FDeny[Capability].CommandLineOnly := True;
    FDeny[Capability].ConfigHint := PERMISSIONS_CONFIG_HINT;
    { a read or ffi scope is a host path, and so is an import scope's
      node_modules=<dir> (its other forms are ASCII) }
    FAllow[Capability].NamesHostPath :=
      Capability in [gcRead, gcFFI, gcImport];
    FDeny[Capability].NamesHostPath := Capability in [gcRead, gcFFI, gcImport];
  end;
end;

destructor TGocciaCapabilityOptions.Destroy;
var
  Capability: TGocciaCapability;
begin
  for Capability := Low(TGocciaCapability) to High(TGocciaCapability) do
  begin
    FAllow[Capability].Free;
    FDeny[Capability].Free;
  end;
  inherited Destroy;
end;

function TGocciaCapabilityOptions.Options: TOptionArray;
var
  Capability: TGocciaCapability;
  Index: Integer;
begin
  SetLength(Result, 2 * (Ord(High(TGocciaCapability)) + 1));
  Index := 0;
  for Capability := Low(TGocciaCapability) to High(TGocciaCapability) do
  begin
    Result[Index] := FAllow[Capability];
    Inc(Index);
  end;
  for Capability := Low(TGocciaCapability) to High(TGocciaCapability) do
  begin
    Result[Index] := FDeny[Capability];
    Inc(Index);
  end;
end;

function TGocciaCapabilityOptions.AllowOption(
  const ACapability: TGocciaCapability): TScopeListOption;
begin
  Result := FAllow[ACapability];
end;

function TGocciaCapabilityOptions.DenyOption(
  const ACapability: TGocciaCapability): TScopeListOption;
begin
  Result := FDeny[ACapability];
end;

procedure TGocciaCapabilityOptions.HideUnsupported(
  const AHonored: TGocciaHonoredCapabilities);
var
  Capability: TGocciaCapability;
begin
  for Capability := Low(TGocciaCapability) to High(TGocciaCapability) do
  begin
    FAllow[Capability].Hidden := not (Capability in AHonored);
    FDeny[Capability].Hidden := not (Capability in AHonored);
  end;
end;

procedure TGocciaCapabilityOptions.ValidateHonored(const AProgramName: string;
  const AHonored: TGocciaHonoredCapabilities);
var
  Capability: TGocciaCapability;
begin
  for Capability := Low(TGocciaCapability) to High(TGocciaCapability) do
    if FAllow[Capability].Present and not (Capability in AHonored) then
      raise TCLIUsageError.CreateFmt(
        '%s cannot grant %s; it supports %s. Remove --%s.',
        [AProgramName, CapabilityName(Capability),
         DescribeCapabilities(AHonored), FAllow[Capability].LongName]);
end;

{ The resolved form of one command-line scope. A blank scope raises rather
  than reaching Allow/Deny, where an empty scope means the whole capability;
  the parser already rejects one, so this holds for any other route too. }
function ResolveOptionScope(const AOption: TScopeListOption;
  const ACapability: TGocciaCapability; const AIndex: Integer;
  const AWorkingDirectory: string): string;
begin
  Result := '';
  if Trim(AOption.Scopes[AIndex]) <> '' then
    Result := ResolvePermissionScope(ACapability, AOption.Scopes[AIndex],
      AWorkingDirectory);
  if Result = '' then
    raise TParseError.CreateFmt('Empty scope in --%s', [AOption.LongName]);
end;

procedure ValidateOptionScopes(const AOption: TScopeListOption;
  const ACapability: TGocciaCapability; const AWorkingDirectory: string);
var
  I: Integer;
begin
  for I := 0 to AOption.Scopes.Count - 1 do
    try
      TGocciaCapabilities.None.Allow(ACapability, ResolveOptionScope(AOption,
        ACapability, I, AWorkingDirectory));
    except
      on E: EGocciaCapabilityScopeUnresolved do
        raise TParseError.CreateFmt('Invalid scope for --%s: "%s" (%s)',
          [AOption.LongName, AOption.Scopes[I], E.Message]);
      on E: EGocciaCapabilityScopeError do
        raise TParseError.CreateFmt('Invalid scope for --%s: "%s" (%s)',
          [AOption.LongName, AOption.Scopes[I],
           PermissionScopeHint(ACapability)]);
    end;
end;

procedure TGocciaCapabilityOptions.ValidateScopes(
  const AWorkingDirectory: string);
var
  Capability: TGocciaCapability;
begin
  for Capability := Low(TGocciaCapability) to High(TGocciaCapability) do
  begin
    ValidateOptionScopes(FAllow[Capability], Capability, AWorkingDirectory);
    ValidateOptionScopes(FDeny[Capability], Capability, AWorkingDirectory);
  end;
end;

{ ── capability resolution ─────────────────────────────────────── }

function AddOptionScopes(const ACapabilities: TGocciaCapabilities;
  const AOption: TScopeListOption; const ACapability: TGocciaCapability;
  const AAllow: Boolean; const AWorkingDirectory: string):
  TGocciaCapabilities;
var
  I: Integer;
  Scope: string;
begin
  Result := ACapabilities;
  if not Assigned(AOption) then
    Exit;
  if AOption.Unscoped then
  begin
    if AAllow then
      Result := Result.Allow(ACapability)
    else
      Result := Result.Deny(ACapability);
  end;
  for I := 0 to AOption.Scopes.Count - 1 do
  begin
    Scope := ResolveOptionScope(AOption, ACapability, I, AWorkingDirectory);
    if AAllow then
      Result := Result.Allow(ACapability, Scope)
    else
      Result := Result.Deny(ACapability, Scope);
  end;
end;

function AddRequestScopes(const ACapabilities: TGocciaCapabilities;
  const AScopes: TGocciaPermissionScopes;
  const ACapability: TGocciaCapability; const AAllow: Boolean):
  TGocciaCapabilities;
var
  I: Integer;
begin
  Result := ACapabilities;
  if AScopes.Unscoped then
  begin
    if AAllow then
      Result := Result.Allow(ACapability)
    else
      Result := Result.Deny(ACapability);
  end;
  for I := 0 to High(AScopes.Scopes) do
  begin
    { ReadConfigPermissionRequest rejects a blank scope; never let one
      become the unscoped grant an empty scope means. }
    if AScopes.Scopes[I] = '' then
      raise TParseError.CreateFmt('Empty scope in %s',
        [PermissionKeyName(AAllow, ACapability)]);
    if AAllow then
      Result := Result.Allow(ACapability, AScopes.Scopes[I])
    else
      Result := Result.Deny(ACapability, AScopes.Scopes[I]);
  end;
end;

function ResolveCapabilities(const AOptions: TGocciaCapabilityOptions;
  const ARequest: TGocciaConfigPermissionRequest;
  const AConfigGrantsAccepted: Boolean;
  const AHonored: TGocciaHonoredCapabilities;
  const AWorkingDirectory: string): TGocciaCapabilities;
var
  Capability: TGocciaCapability;
begin
  Result := TGocciaCapabilities.None;
  for Capability := Low(TGocciaCapability) to High(TGocciaCapability) do
  begin
    if not (Capability in AHonored) then
      Continue;
    if Assigned(AOptions) then
      Result := AddOptionScopes(Result, AOptions.AllowOption(Capability),
        Capability, True, AWorkingDirectory);
    if AConfigGrantsAccepted then
      Result := AddRequestScopes(Result, ARequest.Allow[Capability],
        Capability, True);
  end;
  { Denies apply whether or not the capability is honored: they can only
    remove authority. }
  for Capability := Low(TGocciaCapability) to High(TGocciaCapability) do
  begin
    if Assigned(AOptions) then
      Result := AddOptionScopes(Result, AOptions.DenyOption(Capability),
        Capability, False, AWorkingDirectory);
    Result := AddRequestScopes(Result, ARequest.Deny[Capability], Capability,
      False);
  end;
end;

procedure ValidateHonoredSettings(const AEngineOptions: TGocciaEngineOptions;
  const AProgramName: string; const AHonored: TGocciaHonoredSettings);
var
  Setting: TGocciaRuntimeSetting;
begin
  if not Assigned(AEngineOptions) then
    Exit;
  for Setting := Low(TGocciaRuntimeSetting) to High(TGocciaRuntimeSetting) do
    if (not (Setting in AHonored)) and
       AEngineOptions.SettingOption(Setting).Present then
      raise TCLIUsageError.CreateFmt('%s does not support --%s. Remove it.',
        [AProgramName, SETTING_NAMES[Setting]]);
end;

function TryHandleCapabilityArgument(const AArgument, AProgramName: string;
  const AHonored: TGocciaHonoredCapabilities): Boolean;
const
  ALLOW_FLAG_PREFIX = '--allow-';
  DENY_FLAG_PREFIX = '--deny-';
var
  Name: string;
  Allow: Boolean;
  Capability: TGocciaCapability;
  EqualPos: Integer;
  Options: TGocciaCapabilityOptions;
begin
  if Copy(AArgument, 1, Length(ALLOW_FLAG_PREFIX)) = ALLOW_FLAG_PREFIX then
  begin
    Allow := True;
    Name := Copy(AArgument, Length(ALLOW_FLAG_PREFIX) + 1, MaxInt);
  end
  else if Copy(AArgument, 1, Length(DENY_FLAG_PREFIX)) = DENY_FLAG_PREFIX then
  begin
    Allow := False;
    Name := Copy(AArgument, Length(DENY_FLAG_PREFIX) + 1, MaxInt);
  end
  else
    Exit(False);
  EqualPos := Pos('=', Name);
  if EqualPos > 0 then
    Name := Copy(Name, 1, EqualPos - 1);
  if (not TryParseCapabilityName(Name, Capability)) or
     (Name <> CapabilityName(Capability)) then
    Exit(False);
  { The shared parser's order: grammar (exit 1, or 2 without a scope that is
    needed), then support (exit 2), then scope values (exit 1). }
  Options := TGocciaCapabilityOptions.Create;
  try
    ParseArguments([AArgument], Options.Options).Free;
    if Allow and not (Capability in AHonored) then
      raise TCLIUsageError.CreateFmt(
        '%s cannot grant %s; it supports %s. Remove --%s.',
        [AProgramName, CapabilityName(Capability),
         DescribeCapabilities(AHonored),
         PermissionKeyName(True, Capability)]);
    Options.ValidateScopes(HostCurrentDirectory);
  finally
    Options.Free;
  end;
  Result := True;
end;

procedure RejectUnsupportedSettingArgument(const AArgument,
  AProgramName: string; const AHonored: TGocciaHonoredSettings);
var
  Setting: TGocciaRuntimeSetting;
  Name: string;
begin
  if Copy(AArgument, 1, 2) <> '--' then
    Exit;
  Name := Copy(AArgument, 3, MaxInt);
  if Pos('=', Name) > 0 then
    Name := Copy(Name, 1, Pos('=', Name) - 1);
  for Setting := Low(TGocciaRuntimeSetting) to High(TGocciaRuntimeSetting) do
    if (Name = SETTING_NAMES[Setting]) and not (Setting in AHonored) then
      raise TCLIUsageError.CreateFmt('%s does not support --%s. Remove it.',
        [AProgramName, Name]);
end;

function CreateRemovedExecutionModeOption: TGocciaRemovedOption;
begin
  Result := TGocciaRemovedOption.Create('mode', 'mode',
    EXECUTION_MODE_REMOVED_FLAG_HINT, EXECUTION_MODE_REMOVED_CONFIG_HINT,
    EXECUTION_MODE_REMOVED_IN_VERSION);
end;

procedure RejectRemovedExecutionModeArgument(const AArgument: string);
var
  Removed: TGocciaRemovedOption;
begin
  if (AArgument <> '--mode') and (Copy(AArgument, 1, 7) <> '--mode=') then
    Exit;
  Removed := CreateRemovedExecutionModeOption;
  try
    raise TCLIUsageError.Create(Removed.RemovedMessage);
  finally
    Removed.Free;
  end;
end;

const
  SOURCE_COMPATIBILITY_FLAGS: array[TGocciaCompatibility]
    of TGocciaCompatibilityFlagDescriptor = (
    (OptionName: COMPATIBILITY_MODE_PREFIX + COMPATIBILITY_MODE_ASI;
     HelpText: 'Enable automatic semicolon insertion (compatibility)'),
    (OptionName: COMPATIBILITY_MODE_PREFIX + COMPATIBILITY_MODE_VAR;
     HelpText: 'Enable var declarations (compatibility)'),
    (OptionName: COMPATIBILITY_MODE_PREFIX + COMPATIBILITY_MODE_FUNCTION;
     HelpText: 'Enable function declarations and expressions (compatibility)'),
    (OptionName: COMPATIBILITY_MODE_PREFIX + COMPATIBILITY_MODE_TRADITIONAL_FOR_LOOP;
     HelpText: 'Enable traditional C-style for(init; test; update) loops (compatibility)'),
    (OptionName: COMPATIBILITY_MODE_PREFIX + COMPATIBILITY_MODE_WHILE_LOOPS;
     HelpText: 'Enable while and do...while loops (compatibility)'),
    (OptionName: COMPATIBILITY_MODE_PREFIX + COMPATIBILITY_MODE_LOOSE_EQUALITY;
     HelpText: 'Enable loose equality and inequality (== and !=) (compatibility)'),
    (OptionName: COMPATIBILITY_MODE_PREFIX + COMPATIBILITY_MODE_NON_STRICT_MODE;
     HelpText: 'Enable non-strict-mode compatibility semantics'),
    (OptionName: COMPATIBILITY_MODE_PREFIX + COMPATIBILITY_MODE_ARGUMENTS_OBJECT;
     HelpText: 'Enable implicit arguments objects (compatibility)'),
    (OptionName: COMPATIBILITY_MODE_PREFIX + COMPATIBILITY_MODE_LABEL;
     HelpText: 'Enable labeled break and continue targets (compatibility)'),
    (OptionName: COMPATIBILITY_MODE_PREFIX + COMPATIBILITY_MODE_FOR_IN_LOOP;
     HelpText: 'Enable for...in property enumeration loops (compatibility)'),
    (OptionName: COMPATIBILITY_MODE_PREFIX + COMPATIBILITY_MODE_ANNEX_B;
     HelpText: 'Enable the Annex B globals escape and unescape and HTML-like comments in Script code (compatibility)'),
    (OptionName: 'experimental-js-module-source';
     HelpText: 'Enable experimental JavaScript ModuleSource objects')
  );

function CompatibilityFlagCount: Integer;
begin
  Result := Ord(High(TGocciaCompatibility)) - Ord(Low(TGocciaCompatibility))
    + 1;
end;

function CompatibilityFlagDescriptor(
  const AFlag: TGocciaCompatibility): TGocciaCompatibilityFlagDescriptor;
begin
  Result := SOURCE_COMPATIBILITY_FLAGS[AFlag];
end;

procedure ResolveCompatibilityFlags(const AEngineOptions: TGocciaEngineOptions;
  const AFileConfig: TConfigEntryArray;
  out AFlags: TGocciaCompatibilityFlags);
var
  Flag: TGocciaCompatibility;
begin
  AFlags := [];
  if not Assigned(AEngineOptions) then
    Exit;

  for Flag := Low(TGocciaCompatibility) to High(TGocciaCompatibility) do
    if ResolveFlagOption(AEngineOptions.CompatibilityFlagOption(Flag),
       AFileConfig) then
      Include(AFlags, Flag);
end;

function TryApplyCompatibilityFlagArg(const AArg: string;
  var AFlags: TGocciaCompatibilityFlags): Boolean;
var
  Flag: TGocciaCompatibility;
begin
  for Flag := Low(TGocciaCompatibility) to High(TGocciaCompatibility) do
    if AArg = '--' + SOURCE_COMPATIBILITY_FLAGS[Flag].OptionName then
    begin
      Include(AFlags, Flag);
      Exit(True);
    end;

  Result := False;
end;

function CreateDeterministicOption: TGocciaSeedFlagOption;
begin
  Result := TGocciaSeedFlagOption.Create('deterministic',
    'Use fixed script-visible time, UTC, the en-US locale and seeded randomness: ' +
    'the same <seed> (default: 0) gives the same run', 'Engine');
  Result.Maximum := TGocciaHostEnvironment.MaximumDeterministicSeed;
end;

function TryHandleDeterministicArgument(const AArgument: string;
  var ASeed: Int64): Boolean;
const
  DETERMINISTIC_FLAG = '--deterministic';
var
  Option: TGocciaSeedFlagOption;
begin
  Result := (AArgument = DETERMINISTIC_FLAG) or
    (Pos(DETERMINISTIC_FLAG + '=', AArgument) = 1);
  if not Result then
    Exit;
  Option := CreateDeterministicOption;
  try
    ParseArguments([AArgument], [Option]).Free;
    ASeed := Option.Value;
  finally
    Option.Free;
  end;
end;

{ TGocciaEngineOptions }

procedure AddRemovedOptions(const AList: TOptionList);
begin
  AList.Add(TGocciaRemovedOption.Create('allowed-host', 'allowed-hosts',
    'use --allow-net=<host>[,<host>...] instead',
    'use "permissions": { "allow-net": [...] } instead'));
  AList.Add(TGocciaRemovedOption.Create('fetch-deny-private-ranges',
    'fetch-deny-private-ranges',
    'private ranges are denied by default; allow them with ' +
    '--allow-net=private, or refuse them outright with --deny-net=private',
    'private ranges are denied by default; allow them with ' +
    '"permissions": { "allow-net": ["private"] }, or refuse them outright ' +
    'with "permissions": { "deny-net": ["private"] }'));
  AList.Add(TGocciaRemovedOption.Create('fetch-max-response-bytes',
    'fetch-max-response-bytes',
    'use --max-fetch-bytes instead (units: 1MiB)',
    'use "max-fetch-bytes" instead (units: "1MiB")'));
  AList.Add(TGocciaRemovedOption.Create('unsafe-ffi', 'unsafe-ffi',
    'use --allow-ffi[=<library>,...] instead',
    'use "permissions": { "allow-ffi": true } instead'));
  AList.Add(TGocciaRemovedOption.Create('allow-node-modules', 'allow-node-modules',
    'use --allow-import=node_modules[=<dir>] instead',
    'use "permissions": { "allow-import": ["node_modules"] } instead'));
  AList.Add(TGocciaRemovedOption.Create('no-host-filesystem', 'no-host-filesystem',
    'host reads are denied by default; use --deny-read to also refuse ' +
    'imports from the project',
    'use "permissions": { "deny-read": true } instead'));
  AList.Add(TGocciaRemovedOption.Create('stack-size', 'stack-size',
    'use --max-stack instead', 'use "max-stack" instead'));
  AList.Add(CreateRemovedExecutionModeOption);
end;

constructor TGocciaEngineOptions.Create;
var
  Flag: TGocciaCompatibility;
begin
  inherited Create;
  FSourceType := TEnumOption<TGocciaSourceType>.Create('source-type',
    'Source loading kind (default: detect, which is module if the file has a top-level import or export, else script; .mjs and .mts infer module; a .cjs entry is always script)', 'Engine');
  for Flag := Low(TGocciaCompatibility) to High(TGocciaCompatibility) do
    FCompatibilityFlags[Flag] := TFlagOption.Create(
      SOURCE_COMPATIBILITY_FLAGS[Flag].OptionName,
      SOURCE_COMPATIBILITY_FLAGS[Flag].HelpText, 'Engine');
  FImportMap := TStringOption.Create('import-map',
    'Path to import map JSON file', 'Engine');
  FImportMap.NamesHostPath := True;
  FAliases := TRepeatableOption.Create('alias',
    'Import alias (e.g. @/=./src/)', 'Engine');
  FAliases.NamesHostPath := True;
  FCachedOnly := TFlagOption.Create('cached-only',
    'Refuse the network for provider packages: every pinned file must ' +
    'already be in .goccia', 'Engine');
  FCapabilities := TGocciaCapabilityOptions.Create;
  FTimeout := TDurationOption.Create('timeout',
    'Per-file timeout, its compile included: 500ms, 5s, 2m, or plain milliseconds (0 = none)',
    LIMITS_GROUP);
  FMaxMemory := TByteSizeOption.Create('max-memory',
    'GC heap limit: 64MiB, 1GiB, or plain bytes (RangeError on exceed)',
    LIMITS_GROUP);
  FMaxInstructions := TCountOption.Create('max-instructions',
    'Maximum execution steps before aborting (0 = no limit)', LIMITS_GROUP);
  FMaxStack := TCountOption.Create('max-stack',
    Format('Maximum call stack depth (default and 0: %d, the engine''s bound)',
      [DEFAULT_MAX_STACK_DEPTH]), LIMITS_GROUP);
  FMaxStack.Maximum := High(Integer);
  FMaxFetchBytes := TByteSizeOption.Create('max-fetch-bytes',
    'Maximum fetch response body: 1MiB or plain bytes (default: 8MiB; ' +
    'TypeError on exceed). At most 16 requests run at once; later ones ' +
    'wait their turn', LIMITS_GROUP);
  FMaxFetchBytes.Maximum := High(Integer);
  FUnsafeFunctionConstructor := TFlagOption.Create(
    UNSAFE_REQUEST_KEYS[gurFunctionConstructor],
    'Enable the Function constructor (dynamic code generation)', 'Engine');
  FUnsafeShadowRealm := TFlagOption.Create(UNSAFE_REQUEST_KEYS[gurShadowRealm],
    'Enable the ShadowRealm constructor (dynamic source evaluation)', 'Engine');
  { In a config file these are permission requests: they take effect once the
    config is trusted, through its trust verdict, and never from applying a
    root config to the options (ADR 0122). }
  FUnsafeFunctionConstructor.RequiresTrust := True;
  FUnsafeShadowRealm.RequiresTrust := True;
  FDeterministic := CreateDeterministicOption;
  FHidePaths := TFlagOption.Create('hide-paths',
    'Show host files in stack traces, error messages and progress lines ' +
    'relative to the root config''s directory (or the working directory), ' +
    'and files outside it as <external>/<name>', 'Engine');
  FWarningUnsupportedFeatures := TFlagOption.Create(
    'warning-unsupported-features',
    'Warn and recover for unsupported/default-disabled syntax instead of failing parsing',
    'Engine');
  FStrictTypes := TFlagOption.Create('strict-types',
    'Enforce type annotations at runtime', 'Engine');
  FExperimentalAST := TFlagOption.Create('experimental-ast',
    'Enable the experimental goccia:ast parse module', 'Runtime');
  FInspectDepth := TIntegerOption.Create('inspect-depth',
    'Maximum object inspection depth for console output (default: 5)', 'Engine');
  FModule := TRepeatableOption.Create('module',
    'Virtual module definition (name=source or name={descriptor})', 'Engine');
  { the name is matched against an import, and a relative one names a file
    beside the working directory; the source is text }
  FModule.ModuleNameBeforeEquals := True;
  FModules := TRepeatableOption.Create('modules',
    'Path to a virtual modules manifest (repeatable)', 'Engine');
  FModules.AcceptsObject := True;
  FModules.NamesHostPath := True;
  FRemoved := TOptionList.Create;
  AddRemovedOptions(FRemoved);
end;

function TGocciaEngineOptions.ShownPath(const APath: string): string;
begin
  Result := ShownPathWhen(APath, FHidePaths.Present);
end;

function TGocciaEngineOptions.ShownPathWhen(const APath: string;
  const AHide: Boolean): string;
begin
  if AHide then
    Result := HiddenDiagnosticPath(APath, FDiagnosticPathRoot)
  else
    Result := APath;
end;

procedure TGocciaEngineOptions.ShowRefusedOutputWhen(const AError: EHostOutputRefused; const AHide: Boolean);
var
  Path: string;
begin
  for Path in AError.Paths do
    AError.Message := MessageNamingFileAs(AError.Message, Path, ShownPathWhen(Path, AHide));
  AError.Paths := nil;
end;

procedure TGocciaEngineOptions.ShowOutputErrorWhen(const AError: Exception; const AOutputPath: string;
  const AHide: Boolean);
begin
  if AError is EHostOutputRefused then
    ShowRefusedOutputWhen(EHostOutputRefused(AError), AHide)
  else
    AError.Message := MessageNamingFileAs(AError.Message, AOutputPath, ShownPathWhen(AOutputPath, AHide));
end;

destructor TGocciaEngineOptions.Destroy;
var
  Flag: TGocciaCompatibility;
begin
  FSourceType.Free;
  for Flag := Low(TGocciaCompatibility) to High(TGocciaCompatibility) do
    FCompatibilityFlags[Flag].Free;
  FImportMap.Free;
  FAliases.Free;
  FCachedOnly.Free;
  FCapabilities.Free;
  FTimeout.Free;
  FMaxMemory.Free;
  FMaxInstructions.Free;
  FMaxStack.Free;
  FMaxFetchBytes.Free;
  FUnsafeFunctionConstructor.Free;
  FUnsafeShadowRealm.Free;
  FDeterministic.Free;
  FHidePaths.Free;
  FWarningUnsupportedFeatures.Free;
  FStrictTypes.Free;
  FExperimentalAST.Free;
  FInspectDepth.Free;
  FModule.Free;
  FModules.Free;
  FRemoved.Free;
  inherited Destroy;
end;

function TGocciaEngineOptions.Options: TOptionArray;
var
  Flag: TGocciaCompatibility;
  Leading, Trailing: TOptionArray;
  Index: Integer;
begin
  { Help groups appear in the order their first option does: Engine, then
    Permissions, then Limits. }
  SetLength(Leading, ENGINE_FIXED_OPTION_COUNT + CompatibilityFlagCount);
  Index := 0;
  Leading[Index] := FSourceType;
  Inc(Index);
  for Flag := Low(TGocciaCompatibility) to High(TGocciaCompatibility) do
  begin
    Leading[Index] := FCompatibilityFlags[Flag];
    Inc(Index);
  end;
  Leading[Index] := FImportMap;
  Inc(Index);
  Leading[Index] := FAliases;
  Inc(Index);
  Leading[Index] := FCachedOnly;
  Inc(Index);
  SetLength(Leading, Index);

  SetLength(Trailing, ENGINE_FIXED_OPTION_COUNT);
  Index := 0;
  Trailing[Index] := FTimeout;
  Inc(Index);
  Trailing[Index] := FMaxMemory;
  Inc(Index);
  Trailing[Index] := FMaxInstructions;
  Inc(Index);
  Trailing[Index] := FMaxStack;
  Inc(Index);
  Trailing[Index] := FMaxFetchBytes;
  Inc(Index);
  Trailing[Index] := FUnsafeFunctionConstructor;
  Inc(Index);
  Trailing[Index] := FUnsafeShadowRealm;
  Inc(Index);
  Trailing[Index] := FDeterministic;
  Inc(Index);
  Trailing[Index] := FHidePaths;
  Inc(Index);
  Trailing[Index] := FWarningUnsupportedFeatures;
  Inc(Index);
  Trailing[Index] := FStrictTypes;
  Inc(Index);
  Trailing[Index] := FExperimentalAST;
  Inc(Index);
  Trailing[Index] := FInspectDepth;
  Inc(Index);
  Trailing[Index] := FModule;
  Inc(Index);
  Trailing[Index] := FModules;
  Inc(Index);
  SetLength(Trailing, Index);

  Result := ConcatOptions([Leading, FCapabilities.Options, Trailing,
    FRemoved.Options]);
end;

function TGocciaEngineOptions.CompatibilityFlagOption(
  const AFlag: TGocciaCompatibility): TFlagOption;
begin
  Result := FCompatibilityFlags[AFlag];
end;

function TGocciaEngineOptions.SettingOption(
  const ASetting: TGocciaRuntimeSetting): TOptionBase;
begin
  case ASetting of
    grsTimeout:
      Result := FTimeout;
    grsMaxMemory:
      Result := FMaxMemory;
    grsMaxInstructions:
      Result := FMaxInstructions;
    grsMaxStack:
      Result := FMaxStack;
  else
    Result := FMaxFetchBytes;
  end;
end;

procedure TGocciaEngineOptions.HideUnsupportedSettings(
  const AHonored: TGocciaHonoredSettings);
var
  Setting: TGocciaRuntimeSetting;
begin
  for Setting := Low(TGocciaRuntimeSetting) to High(TGocciaRuntimeSetting) do
  begin
    SettingOption(Setting).Hidden := not (Setting in AHonored);
    SettingOption(Setting).ConfigIgnored := not (Setting in AHonored);
  end;
end;

{ TGocciaCoverageOptions }

constructor TGocciaCoverageOptions.Create;
begin
  inherited Create;
  FEnabled := TFlagOption.Create('coverage',
    'Enable statement, line, branch and function coverage (Istanbul definitions)', 'Coverage');
  FFormat := TEnumOption<TGocciaCoverageFormat>.Create('coverage-format',
    'Coverage output format', 'Coverage');
  FOutputPath := TStringOption.Create('coverage-output',
    'Coverage output file path', 'Coverage');
  FOutputPath.WritesHostFile := True;
end;

destructor TGocciaCoverageOptions.Destroy;
begin
  FEnabled.Free;
  FFormat.Free;
  FOutputPath.Free;
  inherited Destroy;
end;

function TGocciaCoverageOptions.Options: TOptionArray;
begin
  SetLength(Result, 3);
  Result[0] := FEnabled;
  Result[1] := FFormat;
  Result[2] := FOutputPath;
end;

{ TGocciaProfilerOptions }

constructor TGocciaProfilerOptions.Create;
begin
  inherited Create;
  FMode := TEnumOption<TGocciaProfileMode>.Create('profile',
    'Profiling mode', 'Profiler');
  FOutputPath := TStringOption.Create('profile-output',
    'Profile output file path', 'Profiler');
  FOutputPath.WritesHostFile := True;
  FFormat := TEnumOption<TGocciaProfileFormat>.Create('profile-format',
    'Profile output format', 'Profiler');
end;

destructor TGocciaProfilerOptions.Destroy;
begin
  FMode.Free;
  FOutputPath.Free;
  FFormat.Free;
  inherited Destroy;
end;

function TGocciaProfilerOptions.Options: TOptionArray;
begin
  SetLength(Result, 3);
  Result[0] := FMode;
  Result[1] := FOutputPath;
  Result[2] := FFormat;
end;

procedure TGocciaProfilerOptions.ResolveMode(const ADeterministic: Boolean);
begin
  if not FMode.Present then
  begin
    if FFormat.Present then
      FMode.Apply('functions')
    else if ADeterministic then
      FMode.Apply('all');
  end;
  if FOutputPath.Present and not FMode.Present then
    raise TCLIUsageError.Create(
      '--profile-output requires --profile=opcodes|functions|all|compile.');
  if not FFormat.Matches(pfFlamegraph) then
    Exit;
  if not (FMode.Matches(pmFunctions) or FMode.Matches(pmAll)) then
    raise TCLIUsageError.Create('--profile-format=flamegraph requires ' +
      '--profile=functions or --profile=all: the other modes record no call ' +
      'stacks.');
  if not FOutputPath.Present then
    raise TCLIUsageError.Create(
      '--profile-format=flamegraph requires --profile-output=<path>.');
end;

{ TGocciaSandboxOptions }

const
  SANDBOX_GROUP = 'Sandbox';
  SANDBOX_CONFIG_HINT =
    '; declare sandbox inputs in the config''s "sandbox" section instead';
  SANDBOX_OPTION_COUNT = 9;

type
  { A repeatable option whose help shows a placeholder of its own. }
  TSandboxRepeatableOption = class(TRepeatableOption)
  private
    FPlaceholder: string;
  public
    function FormatForHelp: string; override;
  end;

  { A string option whose help shows a placeholder of its own. }
  TSandboxStringOption = class(TStringOption)
  private
    FPlaceholder: string;
  public
    function FormatForHelp: string; override;
  end;

  { `--diff` or `--diff=json|json-contents|unified`. }
  TSandboxDiffOption = class(TOptionalStringOption)
  public
    procedure ApplyExplicit(const AValue: string;
      const AHasEquals: Boolean); override;
    function FormatForHelp: string; override;
  end;

function TSandboxRepeatableOption.FormatForHelp: string;
begin
  Result := '--' + LongName + ' ' + FPlaceholder;
end;

function TSandboxStringOption.FormatForHelp: string;
begin
  Result := '--' + LongName + ' ' + FPlaceholder;
end;

procedure TSandboxDiffOption.ApplyExplicit(const AValue: string;
  const AHasEquals: Boolean);
begin
  if AHasEquals and (AValue = '') then
    raise TCLIUsageError.Create(
      '--diff= needs a format: use --diff=json, --diff=json-contents or ' +
      '--diff=unified, or --diff alone for json');
  Apply(AValue);
end;

function TSandboxDiffOption.FormatForHelp: string;
begin
  Result := '--' + LongName + '[=json|json-contents|unified]';
end;

constructor TGocciaSandboxOptions.Create;

  function CreateRepeatable(const AName, APlaceholder,
    AHelp: string): TSandboxRepeatableOption;
  begin
    Result := TSandboxRepeatableOption.Create(AName, AHelp, SANDBOX_GROUP);
    Result.FPlaceholder := APlaceholder;
    { `<host>[=<sandbox>]`: a sandbox path is read as a host name is, so
      copy-in, the script and write-back spell it alike (ADR 0268) }
    Result.NamesHostPath := True;
    Result.CommandLineOnly := True;
    Result.ConfigHint := SANDBOX_CONFIG_HINT;
  end;

  function CreateString(const AName, APlaceholder,
    AHelp: string): TSandboxStringOption;
  begin
    Result := TSandboxStringOption.Create(AName, AHelp, SANDBOX_GROUP);
    Result.FPlaceholder := APlaceholder;
    Result.NamesHostPath := True;
    Result.CommandLineOnly := True;
    Result.ConfigHint := SANDBOX_CONFIG_HINT;
  end;

begin
  inherited Create;
  FSandbox := TFlagOption.Create('sandbox',
    'Run in sandbox mode with an empty virtual filesystem; the entry file ' +
    'is copied to /<name>', SANDBOX_GROUP);
  FSandbox.ConfigIgnored := True;
  FCopy := CreateRepeatable('copy', '<host>[=<sandbox>]',
    'Copy a host file or directory into the sandbox (default ' +
    '/<basename>); the script may change the copy, but it is never ' +
    'written back; enables sandbox mode');
  FCopyReadWrite := CreateRepeatable('copy-rw', '<host>[=<sandbox>]',
    'Copy like --copy, then write changed files back to the host after a ' +
    'successful run');
  FEntry := CreateString('entry', '<sandbox-path>',
    'Run a path inside the sandbox instead of a host file');
  FCwd := CreateString('cwd', '<sandbox-path>',
    'Directory inside the sandbox that relative paths start from ' +
    '(default: /)');
  { No key of the config's sandbox section stands in for it. }
  FCwd.ConfigHint := '';
  FDiff := TSandboxDiffOption.Create('diff',
    'Print sandbox filesystem changes after the run (default: json); ' +
    'json-contents adds each changed file''s bytes, in base64',
    SANDBOX_GROUP);
  FDiff.CommandLineOnly := True;
  FDiff.ConfigHint := SANDBOX_CONFIG_HINT;
  FDiffFile := CreateString('diff-file', '<path>',
    'Write the diff to a host file instead of printing it; format from ' +
    '.json or .diff unless --diff=<format>');
  FMaxFsBytes := TByteSizeOption.Create('max-fs-bytes',
    'Maximum bytes in the sandbox filesystem (default: 16MiB)',
    SANDBOX_GROUP);
  FMaxFsNodes := TCountOption.Create('max-fs-nodes',
    'Maximum files and directories in the sandbox filesystem ' +
    '(default: 4096)', SANDBOX_GROUP);
  FMaxFsNodes.Maximum := High(Integer);
  { Read from the root config by GocciaRunner only in sandbox mode; host mode
    ignores them without validating them. }
  FMaxFsBytes.ConfigIgnored := True;
  FMaxFsNodes.ConfigIgnored := True;

  FRemoved := TOptionList.Create;
  FRemoved.Add(TGocciaRemovedOption.Create('seed', 'seed',
    'use --copy <host>[=<sandbox>] (default sandbox path is /<basename>)',
    'use "sandbox": { "copy": ["<host>[=<sandbox>]"] } instead'));
  FRemoved.Add(TGocciaRemovedOption.Create('seed-config', 'seed-config',
    'declare inputs in the "sandbox" section of goccia.json or pass --copy',
    'declare inputs in the "sandbox" section instead'));
  FRemoved.Add(TGocciaRemovedOption.Create('write-back', 'write-back',
    'copy the inputs that may be written with --copy-rw',
    'use "sandbox": { "copy-rw": ["<host>[=<sandbox>]"] } instead'));
  FRemoved.Add(TGocciaRemovedOption.Create('diff-format', 'diff-format',
    'use --diff=json|unified',
    'use "sandbox": { "diff": "json" } or "unified" instead'));
  FRemoved.Add(TGocciaRemovedOption.Create('diff-output', 'diff-output',
    'use --diff-file=<path>',
    'use "sandbox": { "diff-file": "<path>" } instead'));
  FRemoved.Add(TGocciaRemovedOption.Create('diff-metadata', 'diff-metadata',
    'JSON diffs always include timestamp metadata; remove the flag',
    'JSON diffs always include timestamp metadata; remove the key'));
  FRemoved.Add(TGocciaRemovedOption.Create('fs-quota-bytes', 'fs-quota-bytes',
    'use --max-fs-bytes instead (units: 16MiB)',
    'use "max-fs-bytes" instead (units: "16MiB")'));
  FRemoved.Add(TGocciaRemovedOption.Create('fs-node-limit', 'fs-node-limit',
    'use --max-fs-nodes instead', 'use "max-fs-nodes" instead'));
end;

destructor TGocciaSandboxOptions.Destroy;
begin
  FSandbox.Free;
  FCopy.Free;
  FCopyReadWrite.Free;
  FEntry.Free;
  FCwd.Free;
  FDiff.Free;
  FDiffFile.Free;
  FMaxFsBytes.Free;
  FMaxFsNodes.Free;
  FRemoved.Free;
  inherited Destroy;
end;

function TGocciaSandboxOptions.Options: TOptionArray;
var
  Removed: TOptionArray;
  I: Integer;
begin
  Removed := FRemoved.Options;
  SetLength(Result, SANDBOX_OPTION_COUNT + Length(Removed));
  Result[0] := FSandbox;
  Result[1] := FCopy;
  Result[2] := FCopyReadWrite;
  Result[3] := FEntry;
  Result[4] := FCwd;
  Result[5] := FDiff;
  Result[6] := FDiffFile;
  Result[7] := FMaxFsBytes;
  Result[8] := FMaxFsNodes;
  for I := 0 to High(Removed) do
    Result[SANDBOX_OPTION_COUNT + I] := Removed[I];
end;

function TGocciaSandboxOptions.CommandLineActivation: string;
begin
  if FSandbox.Present then
    Result := '--sandbox'
  else if FCopy.Present then
    Result := '--copy'
  else if FCopyReadWrite.Present then
    Result := '--copy-rw'
  else
    Result := '';
end;

function TGocciaSandboxOptions.FirstSandboxOnlyCommandLineOption: string;
begin
  if FEntry.Present then
    Result := '--entry'
  else if FCwd.Present then
    Result := '--cwd'
  else if FDiff.Present then
    Result := '--diff'
  else if FDiffFile.Present then
    Result := '--diff-file'
  else if FMaxFsBytes.FromCommandLine then
    Result := '--max-fs-bytes'
  else if FMaxFsNodes.FromCommandLine then
    Result := '--max-fs-nodes'
  else
    Result := '';
end;

end.
