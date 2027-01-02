unit Goccia.CLI.ConfigFile;

{$I Goccia.inc}

interface

uses
  CLI.Options,

  Goccia.CLI.OptionTraits;

type
  { What a config value was before it became text. cvkUnsupported marks a
    value with no flat form (null, an object below the first nesting level,
    an array element that is not a scalar): option application and lookups
    skip it, and a consumer that must not ignore it (a permissions block) can
    reject it. }
  TConfigValueKind = (cvkString, cvkNumber, cvkBoolean, cvkEmptyArray,
    cvkUnsupported, cvkObject);

  { A single key-value pair extracted from a configuration file. }
  TConfigEntry = record
    Key: string;
    Value: string;
    { The file that declared the entry. With `extends`, base entries keep
      their own file, so relative values resolve against where they were
      written. }
    SourcePath: string;
    Kind: TConfigValueKind;
    { True for each element of an array value. }
    InArray: Boolean;
    { A number's spelling in the file when it differs from Value (1e8 for
      Value 100000000), for messages; '' otherwise. }
    Written: string;
  end;
  TConfigEntryArray = array of TConfigEntry;

  { Callback that parses file content into flat key-value entries.
    Keys are option long names or config names (e.g. 'mode', 'timeout').
    Values are their string representations (e.g. 'bytecode', '5000').
    Boolean true produces 'true'; false produces 'false'.
    Arrays produce multiple entries with the same key; an empty array
    produces one cvkEmptyArray entry with an empty value.
    Nested objects are flattened one level: an "allow-net" array inside a
    "permissions" object produces `permissions.allow-net` entries.
    null values, deeper objects, and non-scalar array elements produce
    cvkUnsupported entries. Each flattened object is also recorded as one
    cvkObject entry under its own key, before its children, so a key whose
    value must not be an object can be rejected even when the object is
    empty. Lookups and option application skip both kinds except where an
    option accepts an object (TOptionBase.AcceptsObject). }
  TConfigParseFunc = function(const AContent: string): TConfigEntryArray;

{ The value text of a config number, the same for every config format: an
  exact whole number as plain digits (so 1e8 reads as 100000000 and an
  oversized one is reported as too large), anything else in the invariant
  float spelling. }
function ConfigNumberText(const AValue: Double): string;

{ An entry's value as the config wrote it (Written when set), for messages. }
function ConfigEntryText(const AEntry: TConfigEntry): string;

{ Register a parser for a file extension.
  The extension must include the leading dot and is matched
  case-insensitively (e.g. '.json', '.json5', '.toml'). }
procedure RegisterConfigParser(const AExtension: string;
  AParser: TConfigParseFunc);

{ Apply configuration entries to the given options.
  An option whose long name or config name is a key takes the values that
  EffectiveConfigEntries gives for it.
  Options that are already Present are skipped, so CLI options
  parsed before this call naturally take precedence. A flag's false leaves
  it unset, so that a per-file config can still turn it on.
  Unknown keys are silently skipped (config files may contain
  keys for other subsystems).
  A removed option's key or a command-line-only key raises TCLIUsageError; a
  flag whose value is not exactly true or false raises TParseError, and so
  does a seed flag (TGocciaSeedFlagOption) whose value is not a number either.
  Options marked RequiresTrust are skipped. }
procedure ApplyConfigEntries(const AEntries: TConfigEntryArray;
  const AOptions: TOptionArray);

{ The entries that decide AOption, of AEntries in ParseConfigFile's order (a
  config's own before those of the config it extends).
  An option of a single value, a flag's false included, has one: the nearest
  config's. A repeatable option has the values of every config, those of an
  extended config first, so that a reader for which the last value wins takes
  the nearest config's. A config that gives the option only empty values, such
  as an empty array, clears it: the configs it extends add nothing, and the
  result is empty when no nearer config gives a value either. }
function EffectiveConfigEntries(const AEntries: TConfigEntryArray;
  const AOption: TOptionBase): TConfigEntryArray;

{ The path that the value AWritten of the config file AConfigPath names: a
  relative one is against that config's directory. }
function ResolveConfigPath(const AWritten, AConfigPath: string): string;

{ Whether the config file AConfig is ABase or extends it, through any number of
  levels. Both are SourcePaths of AEntries, in ParseConfigFile's order. }
function ConfigIsOrExtends(const AEntries: TConfigEntryArray;
  const AConfig, ABase: string): Boolean;

{ The checks ApplyConfigEntries makes, without applying anything, plus the
  value check (CheckValue) of a TInt64Option. For per-file configs, which are read
  through FindConfigEntry instead of being applied to the options. Options
  marked ConfigIgnored are skipped entirely. }
procedure ValidateConfigEntries(const AEntries: TConfigEntryArray;
  const AOptions: TOptionArray);

{ Parse a configuration file and return its entries without
  applying them.  Handles the "extends" key: if present, the
  entries of the config it names follow the current file's own, so
  the first entry of a key is the nearest file's.  The extends path
  is resolved relative to the config file's directory.  Circular
  extends chains are detected and raise an exception. }
function ParseConfigFile(const APath: string): TConfigEntryArray;

{ As ParseConfigFile, for a config whose text AContent the caller has read
  already: a pipe, which cannot be read a second time. APath names its format
  and the directory its "extends" resolves from. }
function ParseConfigText(const APath, AContent: string): TConfigEntryArray;

{ Read, parse (with extends resolution), and apply a config file
  to the given options.  Equivalent to ApplyConfigEntries +
  ParseConfigFile.  The file format is determined by its
  extension using registered parsers.  JSON (.json) is handled
  by a built-in parser; other formats require prior registration
  via RegisterConfigParser. }
procedure ApplyConfigFile(const APath: string;
  const AOptions: TOptionArray);

{ The entries of a JSON5 config text: the JSON reader's shape (scalars, flat
  arrays, one level of nested objects) with JSON5's syntax. Not registered by
  default; a program registers it for the .json5 extension. }
function ParseJSON5Config(const AContent: string): TConfigEntryArray;

{ Walk up from AStartDirectory looking for a configuration file.
  At each directory level, tries every combination of
  ABaseNames x AExtensions in the order given (extensions are the
  inner loop, so the first extension has highest priority).
  Returns the full path of the first file found, or '' if none. }
function DiscoverConfigFile(const AStartDirectory: string;
  const ABaseNames: array of string;
  const AExtensions: array of string): string;

{ Look up a key in a config entry array.  Returns True and sets
  AValue if a matching entry exists, False otherwise.  When
  multiple entries share the same key (e.g. repeatable options),
  the first match wins. }
function FindConfigEntry(const AEntries: TConfigEntryArray;
  const AKey: string; out AValue: string): Boolean;
{ As FindConfigEntry, returning the whole entry. }
function TryFindConfigEntry(const AEntries: TConfigEntryArray;
  const AKey: string; out AEntry: TConfigEntry): Boolean;

{ Resolve an effective boolean for a flag option using the
  standard precedence: CLI flag > per-file config > root config >
  default (False).  AFlag is the parsed option and AFileConfig the
  per-file config entries.  The config key is resolved from the
  option metadata, checking ConfigName before LongName. }
function ResolveFlagOption(const AFlag: TFlagOption;
  const AFileConfig: TConfigEntryArray): Boolean;

{ As ResolveFlagOption for a flag that can carry a seed, with the seed of the
  place that turned it on: the command line's flag without a seed is seed 0,
  whatever a config says. ASeed is 0 when the flag is off. The per-file
  entries have passed ValidateConfigEntries. }
function ResolveSeedFlagOption(const AFlag: TGocciaSeedFlagOption;
  const AFileConfig: TConfigEntryArray; out ASeed: Int64): Boolean;

implementation

uses
  Classes,
  Math,
  SysUtils,

  Goccia.FileUtils,
  Goccia.JSONParser,
  Goccia.NumberBits,
  Goccia.NumericText,
  Goccia.TextSemantics;

const
  { the repeatable key whose config values are read again from the config's
    own text, as UTF-16, rather than from the option (Goccia.CLI.FileEngine's
    DefineVirtualModules): a value with an unpaired surrogate loses nothing }
  CONFIG_KEY_READ_AGAIN_FROM_CONFIG = 'module';
  { a boolean entry's Value }
  CONFIG_TRUE = 'true';
  CONFIG_FALSE = 'false';

{ ── Parser registry ────────────────────────────────────────── }

type
  TParserRegistryEntry = record
    Extension: string;
    Parser: TConfigParseFunc;
  end;

var
  GParserRegistry: array of TParserRegistryEntry;

procedure RegisterConfigParser(const AExtension: string;
  AParser: TConfigParseFunc);
var
  I, Len: Integer;
  LowerExt: string;
begin
  LowerExt := LowerCase(AExtension);
  for I := 0 to High(GParserRegistry) do
    if GParserRegistry[I].Extension = LowerExt then
    begin
      GParserRegistry[I].Parser := AParser;
      Exit;
    end;
  Len := Length(GParserRegistry);
  SetLength(GParserRegistry, Len + 1);
  GParserRegistry[Len].Extension := LowerExt;
  GParserRegistry[Len].Parser := AParser;
end;

function FindParser(const AExtension: string): TConfigParseFunc;
var
  LowerExt: string;
  I: Integer;
begin
  LowerExt := LowerCase(AExtension);
  for I := 0 to High(GParserRegistry) do
    if GParserRegistry[I].Extension = LowerExt then
    begin
      Result := GParserRegistry[I].Parser;
      Exit;
    end;
  Result := nil;
end;

{ ── Built-in JSON config parser (SAX-based) ────────────────── }

const
  NESTED_KEY_SEPARATOR = '.';

type
  { SAX parser that extracts the top-level key-value pairs of a JSON object:
    scalars, flat arrays of scalars, and one level of nested objects, whose
    keys are flattened to `parent.child`. Deeper objects and null values are
    silently skipped. }
  TConfigJSONParser = class(TAbstractJSONParser)
  private
    FEntries: TConfigEntryArray;
    FCount: Integer;
    FTopKey: string;
    FChildKey: string;
    FDepth: Integer;
    FInNestedObject: Boolean;
    FArrayDepth: Integer;
    FArrayHadElements: Boolean;
    { Depth of an unrepresentable object or array being skipped; 0 when none. }
    FSkipDepth: Integer;
    { The spelling of the number about to be added, when it differs. }
    FPendingWritten: string;
    function CurrentKey: string;
    { True, after recording it, when a container opened at FDepth has no flat
      form: an element of a collected array, or an object as a nested
      object's value. }
    function MarkUnsupportedContainer(const AIsObject: Boolean): Boolean;
    procedure AddEntry(const AValue: string; const AKind: TConfigValueKind;
      const AInArray: Boolean);
    procedure AddScalar(const AValue: string; const AKind: TConfigValueKind);
  protected
    procedure OnNull; override;
    procedure OnBoolean(const AValue: Boolean); override;
    procedure OnString(const AValue: string); override;
    procedure OnInteger(const AValue: Int64); override;
    procedure OnFloat(const AValue: Double); override;
    procedure OnBeginObject; override;
    procedure OnObjectKey(const AKey: string); override;
    procedure OnEndObject; override;
    procedure OnBeginArray; override;
    procedure OnEndArray; override;
  public
    function Parse(const AText: string): TConfigEntryArray;
  end;

function TConfigJSONParser.CurrentKey: string;
begin
  if FInNestedObject then
    Result := FTopKey + NESTED_KEY_SEPARATOR + FChildKey
  else
    Result := FTopKey;
end;

procedure TConfigJSONParser.AddEntry(const AValue: string;
  const AKind: TConfigValueKind; const AInArray: Boolean);
begin
  if FCount >= Length(FEntries) then
    SetLength(FEntries, Length(FEntries) * 2 + 8);
  FEntries[FCount].Key := CurrentKey;
  FEntries[FCount].Value := AValue;
  FEntries[FCount].SourcePath := '';
  FEntries[FCount].Kind := AKind;
  FEntries[FCount].InArray := AInArray;
  FEntries[FCount].Written := FPendingWritten;
  FPendingWritten := '';
  Inc(FCount);
end;

{ A scalar is collected when it is a top-level value, a nested object's
  value, or an element directly inside a collected array. }
procedure TConfigJSONParser.AddScalar(const AValue: string;
  const AKind: TConfigValueKind);
begin
  if FArrayDepth > 0 then
  begin
    if FDepth = FArrayDepth then
    begin
      FArrayHadElements := True;
      AddEntry(AValue, AKind, True);
    end;
  end
  else if (FDepth = 1) or ((FDepth = 2) and FInNestedObject) then
    AddEntry(AValue, AKind, False);
end;

function TConfigJSONParser.MarkUnsupportedContainer(
  const AIsObject: Boolean): Boolean;
begin
  Result := False;
  if (FArrayDepth > 0) and (FDepth = FArrayDepth + 1) then
  begin
    FArrayHadElements := True;
    AddEntry('', cvkUnsupported, True);
    Result := True;
  end
  else if AIsObject and (FArrayDepth = 0) and FInNestedObject and
    (FDepth = 3) then
  begin
    AddEntry('', cvkUnsupported, False);
    Result := True;
  end;
  if Result then
    FSkipDepth := FDepth;
end;

procedure TConfigJSONParser.OnNull;
begin
  if FSkipDepth > 0 then
    Exit;
  AddScalar('', cvkUnsupported);
end;

procedure TConfigJSONParser.OnBoolean(const AValue: Boolean);
begin
  if FSkipDepth > 0 then
    Exit;
  if AValue then
    AddScalar(CONFIG_TRUE, cvkBoolean)
  else
    AddScalar(CONFIG_FALSE, cvkBoolean);
end;

procedure TConfigJSONParser.OnString(const AValue: string);
begin
  if FSkipDepth > 0 then
    Exit;
  AddScalar(AValue, cvkString);
end;

procedure TConfigJSONParser.OnInteger(const AValue: Int64);
begin
  if FSkipDepth > 0 then
    Exit;
  AddScalar(IntToStr(AValue), cvkNumber);
end;

procedure TConfigJSONParser.OnFloat(const AValue: Double);
var
  Text: string;
begin
  if FSkipDepth > 0 then
    Exit;
  Text := ConfigNumberText(AValue);
  if (LastNumberText <> '') and (LastNumberText <> Text) then
    FPendingWritten := LastNumberText;
  AddScalar(Text, cvkNumber);
  FPendingWritten := '';
end;

procedure TConfigJSONParser.OnBeginObject;
begin
  Inc(FDepth);
  if (FSkipDepth > 0) or MarkUnsupportedContainer(True) then
    Exit;
  if (FDepth = 2) and (FArrayDepth = 0) then
  begin
    AddEntry('', cvkObject, False);
    FInNestedObject := True;
  end;
end;

procedure TConfigJSONParser.OnObjectKey(const AKey: string);
begin
  if FSkipDepth > 0 then
    Exit;
  if FDepth = 1 then
    FTopKey := AKey
  else if (FDepth = 2) and FInNestedObject then
    FChildKey := AKey;
end;

procedure TConfigJSONParser.OnEndObject;
begin
  if FSkipDepth = FDepth then
    FSkipDepth := 0
  else if (FSkipDepth = 0) and (FDepth = 2) and FInNestedObject then
    FInNestedObject := False;
  Dec(FDepth);
end;

procedure TConfigJSONParser.OnBeginArray;
begin
  Inc(FDepth);
  if (FSkipDepth > 0) or MarkUnsupportedContainer(False) then
    Exit;
  if (FArrayDepth = 0) and
     (((FDepth = 2) and not FInNestedObject) or
      ((FDepth = 3) and FInNestedObject)) then
  begin
    FArrayDepth := FDepth;
    FArrayHadElements := False;
  end;
end;

procedure TConfigJSONParser.OnEndArray;
begin
  if FSkipDepth = FDepth then
    FSkipDepth := 0
  else if (FSkipDepth = 0) and (FDepth = FArrayDepth) then
  begin
    FArrayDepth := 0;
    if not FArrayHadElements then
      AddEntry('', cvkEmptyArray, True);
  end;
  Dec(FDepth);
end;

function TConfigJSONParser.Parse(const AText: string): TConfigEntryArray;
begin
  FCount := 0;
  FDepth := 0;
  FInNestedObject := False;
  FArrayDepth := 0;
  FArrayHadElements := False;
  FSkipDepth := 0;
  FTopKey := '';
  FChildKey := '';
  SetLength(FEntries, 16);

  DoParse(AText);

  SetLength(FEntries, FCount);
  Result := FEntries;
end;

function ParseJSONConfig(const AContent: string): TConfigEntryArray;
var
  Parser: TConfigJSONParser;
begin
  Parser := TConfigJSONParser.Create;
  try
    Result := Parser.Parse(AContent);
  finally
    Parser.Free;
  end;
end;

function ParseJSON5Config(const AContent: string): TConfigEntryArray;
var
  Parser: TConfigJSONParser;
begin
  Parser := TConfigJSONParser.Create(JSONParserJSON5Capabilities);
  try
    Result := Parser.Parse(AContent);
  finally
    Parser.Free;
  end;
end;

function ConfigNumberText(const AValue: Double): string;
const
  { Beyond this a whole number has no exact digits worth showing; every
    such value is far past any limit, so digits still read as too large. }
  LARGEST_PRINTED_WHOLE = 1e300;
var
  FormatSettings: TFormatSettings;
begin
  FormatSettings := CreateInvariantFormatSettings;
  if (not IsNan(AValue)) and (not IsInfinite(AValue)) and
     IsWhole(AValue) and (Abs(AValue) < LARGEST_PRINTED_WHOLE) then
    Result := Format('%.0f', [AValue], FormatSettings)
  else
    Result := FloatToStr(AValue, FormatSettings);
end;

{ ── Apply entries to options ───────────────────────────────── }

{ True for an entry that carries a value: not an unrepresentable value and
  not the marker of an object. }
function IsValueEntry(const AEntry: TConfigEntry): Boolean;
begin
  Result := not (AEntry.Kind in [cvkUnsupported, cvkObject]);
end;

function FindOptionByName(const AOptions: TOptionArray;
  const AName: string): TOptionBase;
var
  I: Integer;
begin
  for I := 0 to High(AOptions) do
    if (AOptions[I].LongName = AName) or
       ((AOptions[I].ConfigName <> '') and
        (AOptions[I].ConfigName = AName)) then
      Exit(AOptions[I]);
  Result := nil;
end;

{ Whether AEntry carries a value for AOption. }
function IsValueEntryOf(const AEntry: TConfigEntry;
  const AOption: TOptionBase): Boolean;
begin
  Result := IsValueEntry(AEntry) and
    (((AOption.ConfigName <> '') and (AEntry.Key = AOption.ConfigName)) or
     (AEntry.Key = AOption.LongName));
end;

function FindOptionConfigEntry(const AEntries: TConfigEntryArray;
  const AOption: TOptionBase; out AValue: string): Boolean;
var
  I: Integer;
begin
  for I := 0 to High(AEntries) do
    if IsValueEntryOf(AEntries[I], AOption) then
    begin
      AValue := AEntries[I].Value;
      Exit(True);
    end;
  Result := False;
end;

function ConfigEntryLocation(const AEntry: TConfigEntry): string;
begin
  if AEntry.SourcePath <> '' then
    Result := AEntry.SourcePath
  else
    Result := 'config';
end;

function DescribeFlagValue(const AEntry: TConfigEntry): string;
begin
  if AEntry.InArray then
    Result := 'an array'
  else if AEntry.Kind = cvkObject then
    Result := 'an object'
  else if AEntry.Kind = cvkUnsupported then
    Result := 'null'
  else if AEntry.Kind = cvkString then
    Result := '"' + AEntry.Value + '"'
  else
    Result := AEntry.Value;
end;

function ConfigEntryText(const AEntry: TConfigEntry): string;
begin
  if AEntry.Written <> '' then
    Result := AEntry.Written
  else
    Result := AEntry.Value;
end;

{ Restates an option's value error in config spelling. }
procedure RaiseConfigValueError(const AEntry: TConfigEntry;
  const AError: TParseError);
begin
  if AError is EOptionValueError then
    raise TParseError.CreateFmt('Invalid value for "%s" in %s: %s (%s)',
      [AEntry.Key, ConfigEntryLocation(AEntry), ConfigEntryText(AEntry),
       EOptionValueError(AError).Reason]);
  raise TParseError.CreateFmt('%s: %s',
    [ConfigEntryLocation(AEntry), AError.Message]);
end;

{ The checks shared by ApplyConfigEntries and ValidateConfigEntries. False
  when the entry must not be applied (a RequiresTrust key). A flag takes
  exactly a boolean; any other option other than a repeatable one takes a
  single scalar. }
function CheckConfigEntry(const AEntry: TConfigEntry;
  const AOption: TOptionBase): Boolean;
begin
  if AOption.ConfigIgnored then
    Exit(False);
  if AOption is TGocciaRemovedOption then
    raise TCLIUsageError.Create(
      TGocciaRemovedOption(AOption).RemovedConfigMessage(
      ConfigEntryLocation(AEntry)));
  if AOption.CommandLineOnly then
    raise TCLIUsageError.CreateFmt(
      '%s: "%s" can only be given on the command line%s',
      [ConfigEntryLocation(AEntry), AEntry.Key, AOption.ConfigHint]);
  if (AEntry.Kind = cvkObject) and AOption.AcceptsObject then
    Exit(not AOption.RequiresTrust);
  if AOption is TFlagOption then
  begin
    if (AEntry.Kind <> cvkBoolean) or AEntry.InArray then
      raise TParseError.CreateFmt('%s: "%s" must be true or false, got %s',
        [ConfigEntryLocation(AEntry), AEntry.Key, DescribeFlagValue(AEntry)]);
  end
  else if AOption is TGocciaSeedFlagOption then
  begin
    if not (AEntry.Kind in [cvkBoolean, cvkNumber]) or AEntry.InArray then
      raise TParseError.CreateFmt(
        '%s: "%s" must be true, false or a seed, got %s',
        [ConfigEntryLocation(AEntry), AEntry.Key, DescribeFlagValue(AEntry)]);
  end
  else if AOption is TRepeatableOption then
  begin
    if AEntry.Kind in [cvkUnsupported, cvkObject] then
      raise TParseError.CreateFmt(
        '%s: "%s" must be a value or an array of values',
        [ConfigEntryLocation(AEntry), AEntry.Key]);
    { A repeatable option holds its values as 8-bit text, which puts U+FFFD
      in place of an unpaired surrogate: such a value would name another
      file, or be another text, than the one written (ADR 0372). A config's
      "module" definitions are read again from the config as UTF-16, never
      from the option, so they keep every code unit. }
    if not IsWellFormedUTF16(AEntry.Value) and
       (AEntry.Key <> CONFIG_KEY_READ_AGAIN_FROM_CONFIG) then
    begin
      if AOption.NamesHostPath then
        raise TParseError.Create(ConfigEntryLocation(AEntry) + ': "' +
          AEntry.Key + '" names ' + AEntry.Value + ' (' +
          HOST_PATH_MALFORMED_REASON + ')');
      raise TParseError.Create(ConfigEntryLocation(AEntry) + ': "' +
        AEntry.Key + '" holds an unpaired surrogate, which the option ' +
        'cannot keep: ' + AEntry.Value);
    end;
  end
  else if AEntry.Kind in [cvkUnsupported, cvkObject] then
    raise TParseError.CreateFmt(
      '%s: "%s" must be a single value, not null or an object',
      [ConfigEntryLocation(AEntry), AEntry.Key])
  else if AEntry.InArray then
    raise TParseError.CreateFmt(
      '%s: "%s" must be a single value, not an array',
      [ConfigEntryLocation(AEntry), AEntry.Key]);
  Result := not AOption.RequiresTrust;
end;

{ Whether a checked entry turns AOption on or off, as a flag's always does
  and a seed flag's does when it is no seed }
function IsFlagValue(const AEntry: TConfigEntry;
  const AOption: TOptionBase): Boolean;
begin
  Result := (AOption is TFlagOption) or
    ((AOption is TGocciaSeedFlagOption) and (AEntry.Kind = cvkBoolean));
end;

procedure ValidateConfigEntries(const AEntries: TConfigEntryArray;
  const AOptions: TOptionArray);
var
  I: Integer;
  Option: TOptionBase;
begin
  for I := 0 to High(AEntries) do
  begin
    Option := FindOptionByName(AOptions, AEntries[I].Key);
    if (Option = nil) or not CheckConfigEntry(AEntries[I], Option) then
      Continue;
    { a value of another kind of option is read, and judged, where it is used }
    if not (Option is TInt64Option) or
       (AEntries[I].Kind in [cvkEmptyArray, cvkObject]) or
       IsFlagValue(AEntries[I], Option) then
      Continue;
    try
      Option.CheckValue(AEntries[I].Value);
    except
      on E: TCLIUsageError do
        raise;
      on E: TParseError do
        RaiseConfigValueError(AEntries[I], E);
    end;
  end;
end;

function EffectiveConfigEntries(const AEntries: TConfigEntryArray;
  const AOption: TOptionBase): TConfigEntryArray;
var
  Found: TConfigEntryArray;
  FoundCount, FirstOfFile, NextFile, I, Count: Integer;
  HasValue: Boolean;
begin
  Result := nil;
  SetLength(Found, Length(AEntries));
  FoundCount := 0;
  for I := 0 to High(AEntries) do
    if IsValueEntryOf(AEntries[I], AOption) then
    begin
      Found[FoundCount] := AEntries[I];
      Inc(FoundCount);
      if not (AOption is TRepeatableOption) then
      begin
        SetLength(Found, FoundCount);
        Exit(Found);
      end;
    end;

  { The nearest config's values go to the end of the result, those of the
    config it extends before them, and so on until one clears the option. }
  SetLength(Result, FoundCount);
  Count := 0;
  FirstOfFile := 0;
  while FirstOfFile < FoundCount do
  begin
    HasValue := False;
    NextFile := FirstOfFile;
    while (NextFile < FoundCount) and
      (Found[NextFile].SourcePath = Found[FirstOfFile].SourcePath) do
    begin
      HasValue := HasValue or (Found[NextFile].Value <> '');
      Inc(NextFile);
    end;
    if not HasValue then
      Break;
    for I := NextFile - 1 downto FirstOfFile do
      if Found[I].Value <> '' then
      begin
        Inc(Count);
        Result[FoundCount - Count] := Found[I];
      end;
    FirstOfFile := NextFile;
  end;
  Result := Copy(Result, FoundCount - Count, Count);
end;

function ResolveConfigPath(const AWritten, AConfigPath: string): string;
begin
  { `C:x` is against the working directory of its drive, not the config's. }
  if IsAbsoluteHostPath(AWritten)
     {$IFNDEF UNIX}or (ExtractFileDrive(AWritten) <> ''){$ENDIF} then
    Result := ExpandHostFileName(AWritten)
  else
    Result := ExpandHostFileName(IncludeTrailingPathDelimiter(
      ExtractFileDir(AConfigPath)) + AWritten);
end;

function ConfigIsOrExtends(const AEntries: TConfigEntryArray;
  const AConfig, ABase: string): Boolean;
var
  I: Integer;
begin
  { An `extends` chain is a line: the one whose entries come first extends the
    other. }
  for I := 0 to High(AEntries) do
    if AEntries[I].SourcePath = AConfig then
      Exit(True)
    else if AEntries[I].SourcePath = ABase then
      Exit(False);
  Result := False;
end;

procedure ApplyConfigEntry(const AEntry: TConfigEntry;
  const AOption: TOptionBase);
begin
  if IsFlagValue(AEntry, AOption) then
  begin
    if AEntry.Value = CONFIG_TRUE then
      AOption.ApplyExplicit('', False);
    Exit;
  end;
  try
    { The option only counts a definition that is read again, and refuses a
      text that its list would change. }
    if AEntry.Key = CONFIG_KEY_READ_AGAIN_FROM_CONFIG then
      AOption.Apply(ToWellFormedUTF16(AEntry.Value))
    else
      AOption.Apply(AEntry.Value);
  except
    on E: TCLIUsageError do
      raise;
    on E: TParseError do
      RaiseConfigValueError(AEntry, E);
  end;
end;

procedure ApplyConfigEntries(const AEntries: TConfigEntryArray;
  const AOptions: TOptionArray);
var
  Effective: TConfigEntryArray;
  Option: TOptionBase;
  I, J: Integer;
begin
  for I := 0 to High(AEntries) do
  begin
    Option := FindOptionByName(AOptions, AEntries[I].Key);
    { An accepted object (a modules descriptor map) is read by its owner. }
    if (Option = nil) or not CheckConfigEntry(AEntries[I], Option) or
       (AEntries[I].Kind = cvkObject) or Option.Present then
      Continue;

    Effective := EffectiveConfigEntries(AEntries, Option);
    for J := 0 to High(Effective) do
    begin
      { one of these can come later in AEntries, unchecked so far }
      CheckConfigEntry(Effective[J], Option);
      ApplyConfigEntry(Effective[J], Option);
    end;
    { Cleared, by an empty array for one: present, without a value. }
    if (Option is TRepeatableOption) and (Length(Effective) = 0) then
      Option.MarkPresent;
  end;
end;

{ ── Load and parse a config file ───────────────────────────── }

function ReadFileContent(const APath: string): string;
begin
  Result := ReadUTF8FileText(APath);
end;

function ResolveParser(const AExtension: string): TConfigParseFunc;
begin
  if AExtension = '.json' then
    Result := @ParseJSONConfig
  else
  begin
    Result := FindParser(AExtension);
    if not Assigned(Result) then
      raise Exception.CreateFmt(
        'No config file parser registered for extension "%s"', [AExtension]);
  end;
end;

const
  EXTENDS_KEY = 'extends';
  MAX_EXTENDS_DEPTH = 10;

function DoParseConfigFile(const APath: string;
  const ADepth: Integer; const AHeld: Boolean = False;
  const AHeldContent: string = ''): TConfigEntryArray;
var
  Extension, Content, RawExtendsPath, ExtendsPath, BaseDir: string;
  PathRefusal: string;
  Parser: TConfigParseFunc;
  OwnEntries, BaseEntries: TConfigEntryArray;
  I, ExtendsIndex, MergedLen: Integer;
begin
  if ADepth > MAX_EXTENDS_DEPTH then
    raise Exception.Create('Circular or too-deeply-nested extends in config: ' +
      APath);

  Extension := LowerCase(ExtractFileExt(APath));
  Parser := ResolveParser(Extension);
  if AHeld then
    Content := AHeldContent
  else
    Content := ReadFileContent(APath);
  OwnEntries := Parser(Content);
  for I := 0 to High(OwnEntries) do
    OwnEntries[I].SourcePath := APath;

  { Look for an "extends" entry. }
  ExtendsIndex := -1;
  for I := 0 to High(OwnEntries) do
    if OwnEntries[I].Key = EXTENDS_KEY then
    begin
      if (OwnEntries[I].Kind <> cvkString) or OwnEntries[I].InArray then
        raise TParseError.CreateFmt('%s: "%s" must be a path',
          [APath, EXTENDS_KEY]);
      ExtendsIndex := I;
      Break;
    end;

  if ExtendsIndex < 0 then
    Exit(OwnEntries);

  { Resolve the base path relative to this config file's directory. }
  RawExtendsPath := OwnEntries[ExtendsIndex].Value;
  ExtendsPath := RawExtendsPath;
  BaseDir := ExtractFilePath(ExpandFileName(APath));
  if (ExtractFileDrive(ExtendsPath) = '') and
     not IsPathDelimiter(ExtendsPath, 1) and
     not IsAbsoluteHostPath(ExtendsPath) then
    ExtendsPath := BaseDir + ExtendsPath;
  ExtendsPath := ExpandFileName(ExtendsPath);

  { The reason is given because the path this shows may be that of a file
    that exists. }
  PathRefusal := HostPathRefusal(RawExtendsPath, ExtendsPath);
  if PathRefusal <> '' then
    raise Exception.Create('Config extends target not found: ' + ExtendsPath +
      ' (' + PathRefusal + ')');
  if not FileExists(ExtendsPath) then
    raise Exception.Create('Config extends target not found: ' + ExtendsPath);
  { a pipe would be read here and again for the config's virtual modules }
  if not HostPathNamesRegularFile(ExtendsPath) then
    raise Exception.Create('Config extends target is not a regular file: ' +
      ExtendsPath);

  BaseEntries := DoParseConfigFile(ExtendsPath, ADepth + 1);

  { The child's own entries (minus the extends key), then the base's: the
    first entry of a key is the nearest file's (EffectiveConfigEntries). }
  MergedLen := Length(OwnEntries) - 1 + Length(BaseEntries);
  SetLength(Result, MergedLen);

  MergedLen := 0;
  for I := 0 to High(OwnEntries) do
    if I <> ExtendsIndex then
    begin
      Result[MergedLen] := OwnEntries[I];
      Inc(MergedLen);
    end;

  for I := 0 to High(BaseEntries) do
  begin
    Result[MergedLen] := BaseEntries[I];
    Inc(MergedLen);
  end;

  SetLength(Result, MergedLen);
end;

function ParseConfigFile(const APath: string): TConfigEntryArray;
begin
  Result := DoParseConfigFile(ExpandFileName(APath), 0);
end;

function ParseConfigText(const APath, AContent: string): TConfigEntryArray;
begin
  Result := DoParseConfigFile(ExpandFileName(APath), 0, True, AContent);
end;

procedure ApplyConfigFile(const APath: string;
  const AOptions: TOptionArray);
var
  Entries: TConfigEntryArray;
begin
  Entries := ParseConfigFile(APath);
  ApplyConfigEntries(Entries, AOptions);
end;

{ ── Config file discovery ──────────────────────────────────── }

function DiscoverConfigFile(const AStartDirectory: string;
  const ABaseNames: array of string;
  const AExtensions: array of string): string;
var
  CurrentDirectory, ParentDirectory, CandidatePath: string;
  B, E: Integer;
begin
  if AStartDirectory <> '' then
    CurrentDirectory := ExpandFileName(AStartDirectory)
  else
    CurrentDirectory := HostCurrentDirectory;

  if not HostDirectoryExists(CurrentDirectory) then
    CurrentDirectory := ExtractFilePath(CurrentDirectory);

  CurrentDirectory := ExcludeTrailingPathDelimiter(CurrentDirectory);
  if CurrentDirectory = '' then
    CurrentDirectory := PathDelim;

  while True do
  begin
    for B := 0 to High(ABaseNames) do
      for E := 0 to High(AExtensions) do
      begin
        CandidatePath := IncludeTrailingPathDelimiter(CurrentDirectory) +
          ABaseNames[B] + AExtensions[E];
        { Only a regular file, or a link to one, is a config: reading a FIFO
          that has the name would wait for a writer before the run starts. }
        if HostPathNamesRegularFile(CandidatePath) then
          Exit(CandidatePath);
      end;

    ParentDirectory := ExtractFileDir(CurrentDirectory);
    if (ParentDirectory = '') or (ParentDirectory = CurrentDirectory) then
      Break;

    CurrentDirectory := ParentDirectory;
  end;

  Result := '';
end;

{ ── Entry lookup ───────────────────────────────────────────── }

function FindConfigEntry(const AEntries: TConfigEntryArray;
  const AKey: string; out AValue: string): Boolean;
var
  I: Integer;
begin
  for I := 0 to High(AEntries) do
    if (AEntries[I].Key = AKey) and IsValueEntry(AEntries[I]) then
    begin
      AValue := AEntries[I].Value;
      Exit(True);
    end;
  Result := False;
end;

function TryFindConfigEntry(const AEntries: TConfigEntryArray;
  const AKey: string; out AEntry: TConfigEntry): Boolean;
var
  I: Integer;
begin
  for I := 0 to High(AEntries) do
    if (AEntries[I].Key = AKey) and IsValueEntry(AEntries[I]) then
    begin
      AEntry := AEntries[I];
      Exit(True);
    end;
  AEntry := Default(TConfigEntry);
  Result := False;
end;

{ ── Flag resolution ────────────────────────────────────────── }

function ResolveFlagOption(const AFlag: TFlagOption;
  const AFileConfig: TConfigEntryArray): Boolean;
var
  ValueStr: string;
begin
  if AFlag.FromCommandLine then
    Result := True
  else if FindOptionConfigEntry(AFileConfig, AFlag, ValueStr) then
    Result := ValueStr = CONFIG_TRUE
  else
    Result := AFlag.Present;
end;

function ResolveSeedFlagOption(const AFlag: TGocciaSeedFlagOption;
  const AFileConfig: TConfigEntryArray; out ASeed: Int64): Boolean;
var
  ValueStr: string;
begin
  if AFlag.FromCommandLine or
     not FindOptionConfigEntry(AFileConfig, AFlag, ValueStr) then
  begin
    Result := AFlag.Present;
    ASeed := AFlag.ValueOr(0);
    Exit;
  end;
  Result := ValueStr <> CONFIG_FALSE;
  ASeed := 0;
  if Result and (ValueStr <> CONFIG_TRUE) then
    ASeed := AFlag.Parse(ValueStr);
end;

initialization
  SetLength(GParserRegistry, 0);
end.
