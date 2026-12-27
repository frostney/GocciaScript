unit Goccia.CLI.FileSettings;

{ The engine settings one entry file runs under, resolved from the command
  line, the file's own config and the root config, with no engine involved:
  each engine applies the record to itself. The priority of every setting is
  the command line, then the per-file config, then the root config, then the
  default. }

{$I Goccia.inc}

interface

uses
  CLI.Options,

  Goccia.CLI.ConfigFile,
  Goccia.CLI.Options,
  Goccia.CLI.OptionTraits,
  Goccia.CLI.Permissions,
  Goccia.SourcePipeline;

type
  { how the entry is compiled: as the source shows (ADR 0140), a Script or a
    Module }
  TGocciaFileSourceType = (fstDetect, fstScript, fstModule);

  TGocciaFileSettings = record
    SourceType: TGocciaFileSourceType;
    Compatibility: TGocciaCompatibilityFlags;
    LabelStatements: Boolean;
    ForInLoops: Boolean;
    ExperimentalJSModuleSource: Boolean;
    WarningUnsupportedFeatures: Boolean;
    StrictTypes: Boolean;
    { unsafe-*: the command-line flag, or the governing config's request once
      it is trusted or accepted (ADR 0122) }
    FunctionConstructor: Boolean;
    ShadowRealm: Boolean;
    { the heap limit in bytes when one is given; otherwise the engine's own
      suggested limit applies }
    MaxMemorySet: Boolean;
    MaxMemory: Int64;
    { the run's time limit in milliseconds (0: none), its instruction budget
      (0: none) and its call stack depth (0: the engine's bound), each when
      one is given; otherwise the runner's default applies }
    TimeoutSet: Boolean;
    Timeout: Int64;
    MaxInstructionsSet: Boolean;
    MaxInstructions: Int64;
    MaxStackSet: Boolean;
    MaxStack: Int64;
    { the largest fetch response in bytes, 0 for the default }
    FetchMaxResponseBytes: Integer;
    { console output's inspection depth (--inspect-depth), 0 for the default }
    InspectDepth: Integer;
    { the directory diagnostics show files relative to (--hide-paths), '' to
      show them as they are }
    DiagnosticPathRoot: string;
  end;

{ AFileConfig is the file's own config (empty when it has none); the root
  config has already been applied to AEngineOptions. AAcceptedUnsafe holds
  the unsafe-* requests of the governing config that are trusted or
  accepted. }
function ResolveFileSettings(const AEngineOptions: TGocciaEngineOptions;
  const AFileConfig: TConfigEntryArray; const AFileName: string;
  const AAcceptedUnsafe: TGocciaUnsafeRequests): TGocciaFileSettings;

{ source-type alone, by the same rules: detect, and a per-file value other
  than script, module or detect after a warning on stderr, take the default
  (.mjs and .mts are modules, and any other entry's goal is detected); the
  engine makes a .cjs entry a Script whatever this returns (ADR 0212) }
function ResolveFileSourceType(
  const AOption: TEnumOption<Goccia.CLI.Options.TGocciaSourceType>;
  const AFileConfig: TConfigEntryArray;
  const AFileName: string): TGocciaFileSourceType;

{ --inspect-depth as an engine's InspectDepth: 0 when it is not given (the
  default depth), else at least 1, as the option has always clamped it }
function InspectDepthOf(const AEngineOptions: TGocciaEngineOptions): Integer;

{ a per-file config value of a limit, parsed by the option itself with its
  units and bounds }
function ParseConfigValue(const AOption: TInt64Option;
  const AEntry: TConfigEntry): Int64;

{ a limit by the settings' priority: the command line, then the file's own
  config, then the root config (already applied to AOption). False when none
  gives it, or when the runner ignores the option in a config and only a
  config gives it. }
function ResolveLimitOption(const AOption: TInt64Option;
  const AFileConfig: TConfigEntryArray; out AValue: Int64): Boolean;

implementation

uses
  Math,
  SysUtils,

  Goccia.FileExtensions;

function DefaultSourceTypeForFileName(
  const AFileName: string): TGocciaFileSourceType;
begin
  if IsModuleSourceFileName(AFileName) then
    Exit(fstModule);
  Result := fstDetect;
end;

{ the source type a validated option value names for AFileName }
function OptionSourceType(
  const AOption: TEnumOption<Goccia.CLI.Options.TGocciaSourceType>;
  const AFileName: string): TGocciaFileSourceType;
begin
  if AOption.Matches(Goccia.CLI.Options.stModule) then
    Exit(fstModule);
  if AOption.Matches(Goccia.CLI.Options.stScript) then
    Exit(fstScript);
  Result := DefaultSourceTypeForFileName(AFileName);
end;

function ResolveFileSourceType(
  const AOption: TEnumOption<Goccia.CLI.Options.TGocciaSourceType>;
  const AFileConfig: TConfigEntryArray;
  const AFileName: string): TGocciaFileSourceType;
var
  ValueStr, NormalizedValue: string;
begin
  { command-line and root-config values were validated by TEnumOption.Apply;
    per-file values arrive as raw strings }
  if AOption.FromCommandLine then
    Exit(OptionSourceType(AOption, AFileName));

  if FindConfigEntry(AFileConfig, 'source-type', ValueStr) then
  begin
    NormalizedValue := LowerCase(Trim(ValueStr));
    if NormalizedValue = 'module' then
      Exit(fstModule);
    if NormalizedValue = 'script' then
      Exit(fstScript);
    if NormalizedValue <> 'detect' then
      WriteLn(ErrOutput, Format(
        'Warning: invalid per-file config value for "source-type": %s '
        + '(valid: script, module, detect). Falling back to file extension '
        + 'default.', [ValueStr]));
    Exit(DefaultSourceTypeForFileName(AFileName));
  end;

  if AOption.Present then
    Exit(OptionSourceType(AOption, AFileName));

  Result := DefaultSourceTypeForFileName(AFileName);
end;

function InspectDepthOf(const AEngineOptions: TGocciaEngineOptions): Integer;
begin
  if AEngineOptions.InspectDepth.Present then
    Result := Max(1, AEngineOptions.InspectDepth.Value)
  else
    Result := 0;
end;

function ParseConfigValue(const AOption: TInt64Option;
  const AEntry: TConfigEntry): Int64;
begin
  try
    Result := AOption.Parse(AEntry.Value);
  except
    on E: EOptionValueError do
      raise TParseError.CreateFmt('Invalid value for "%s" in %s: %s (%s)',
        [AEntry.Key, AEntry.SourcePath, ConfigEntryText(AEntry), E.Reason]);
    on E: TParseError do
      raise TParseError.CreateFmt('%s: %s', [AEntry.SourcePath, E.Message]);
  end;
end;

function ResolveLimitOption(const AOption: TInt64Option;
  const AFileConfig: TConfigEntryArray; out AValue: Int64): Boolean;
var
  Entry: TConfigEntry;
begin
  AValue := 0;
  Result := True;
  if AOption.FromCommandLine then
    AValue := AOption.Value
  else if (not AOption.ConfigIgnored) and
    TryFindConfigEntry(AFileConfig, AOption.LongName, Entry) then
    AValue := ParseConfigValue(AOption, Entry)
  else if AOption.Present then
    AValue := AOption.Value
  else
    Result := False;
end;

function ResolveFileSettings(const AEngineOptions: TGocciaEngineOptions;
  const AFileConfig: TConfigEntryArray; const AFileName: string;
  const AAcceptedUnsafe: TGocciaUnsafeRequests): TGocciaFileSettings;
var
  Value: Int64;
begin
  Result := Default(TGocciaFileSettings);
  Result.SourceType := ResolveFileSourceType(AEngineOptions.SourceType,
    AFileConfig, AFileName);

  ResolveCompatibilityFlags(AEngineOptions, AFileConfig,
    Result.Compatibility);
  Result.LabelStatements := ResolveFlagOption(
    AEngineOptions.CompatibilityFlagOption(cfLabel), AFileConfig);
  Result.ForInLoops := ResolveFlagOption(
    AEngineOptions.CompatibilityFlagOption(cfForIn), AFileConfig);
  Result.ExperimentalJSModuleSource := ResolveFlagOption(
    AEngineOptions.CompatibilityFlagOption(cfExperimentalJSModuleSource),
    AFileConfig);
  Result.WarningUnsupportedFeatures := ResolveFlagOption(
    AEngineOptions.WarningUnsupportedFeatures, AFileConfig);
  Result.StrictTypes := ResolveFlagOption(AEngineOptions.StrictTypes,
    AFileConfig);

  { The options are RequiresTrust, so a root config never sets them. }
  Result.FunctionConstructor :=
    AEngineOptions.UnsafeFunctionConstructor.Present or
    (gurFunctionConstructor in AAcceptedUnsafe);
  Result.ShadowRealm := AEngineOptions.UnsafeShadowRealm.Present or
    (gurShadowRealm in AAcceptedUnsafe);

  Result.MaxMemorySet := ResolveLimitOption(AEngineOptions.MaxMemory,
    AFileConfig, Result.MaxMemory);
  Result.TimeoutSet := ResolveLimitOption(AEngineOptions.Timeout,
    AFileConfig, Result.Timeout);
  Result.MaxInstructionsSet := ResolveLimitOption(
    AEngineOptions.MaxInstructions, AFileConfig, Result.MaxInstructions);
  Result.MaxStackSet := ResolveLimitOption(AEngineOptions.MaxStack,
    AFileConfig, Result.MaxStack);

  { An engine setting, not a capability; the option's Maximum keeps the value
    within Integer. }
  if ResolveLimitOption(AEngineOptions.MaxFetchBytes, AFileConfig, Value) then
    Result.FetchMaxResponseBytes := Integer(Value);

  Result.InspectDepth := InspectDepthOf(AEngineOptions);
  { on by the command line, the file's own config, then the root config, as
    every option resolves (ADR 0229); the root is the run's either way }
  if ResolveFlagOption(AEngineOptions.HidePaths, AFileConfig) then
    Result.DiagnosticPathRoot := AEngineOptions.DiagnosticPathRoot;
end;

end.
