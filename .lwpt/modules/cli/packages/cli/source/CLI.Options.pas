{ CLI.Options — option-object base classes + a fluent registry.

  LWPT-canonical per ADR-0017 (descended from a GocciaScript-era
  copy; the GocciaScript-engine-specific option groups Engine /
  Coverage / Profiler were dropped during extraction because they
  describe the JS engine's CLI surface — execution mode, source
  type, coverage formats, bytecode-profiler modes — none of which
  LWPT has. Types were also un-prefixed: the `TGoccia` prefix is
  gone; types live in the CLI namespace now). See docs/contributor/packages.md.

  Surface kept:
    - TParseError                  — raised on user input errors, with
                                     TCLIUsageError for an unusable
                                     invocation and EOptionValueError for a
                                     rejected value
    - TOptionBase + subclasses     — Flag / String / OptionalString /
                                     Integer / Int64 / ByteSize / Duration /
                                     Count / ScopeList / Removed /
                                     Repeatable / Enum<T>
    - TOptionArray                 — flat array; the consumer-facing
                                     shape that ParseCommandLine eats
    - TOptionList                  — fluent registry that owns the
                                     options added to it; .Options
                                     returns a copy of their order

  No Generics.* unit: every host that uses this unit, directly or through
  CLI.Parser / CLI.Help / CLI.Subcommands, would link that unit closure
  and run its initialization at every start. TOptionList keeps its items
  in a plain array instead (#419).

  Lives under the CLI namespace (no LWPT prefix) so it can graduate
  into a standalone reusable package alongside CLI.Parser /
  CLI.Subcommands / CLI.Prompts / CLI.Help when the LWPT bootstrap
  arc lets us replace vendoring with managed deps (see ADR-0006). }
unit CLI.Options;

{$I Shared.inc}

interface

uses
  Classes,
  SysUtils,
  TypInfo;

const
  { The conventional exit status of an unusable invocation. A program that
    tells one from a failure of its own work exits with it for a
    TCLIUsageError; the package itself never exits. }
  EXIT_CODE_USAGE = 2;

  { Why a value that StringListKeeps denies is refused }
  NOT_KEPT_REASON = 'it has a character that the program''s text encoding lacks';

type
  TParseError = class(Exception);

  { The invocation itself cannot be used: a removed option, or a value given
    to a flag under prFlagsTakeNoValue (CLI.Parser). A program raises it for
    its own rules, such as two options that exclude each other. }
  TCLIUsageError = class(TParseError);

  { A value that its option rejects. Value and Reason are the parts of the
    message, for a program that reports the same error in other words, such
    as for a key in a config file. }
  EOptionValueError = class(TParseError)
  private
    FValue: string;
    FReason: string;
  public
    constructor CreateValue(const AOptionName, AValue, AReason: string);
    property Value: string read FValue;
    property Reason: string read FReason;
  end;

  TOptionBase = class
  private
    FLongName: string;
    FShortName: string;
    FConfigName: string;
    FHelpText: string;
    FGroup: string;
    FPresent: Boolean;
    FFromCommandLine: Boolean;
    FAllowAttachedShortValue: Boolean;
    FHidden: Boolean;
    FCommandLineOnly: Boolean;
    FExtension: TObject;
    procedure SetExtension(const AExtension: TObject);
  public
    constructor Create(const ALongName, AHelpText: string; const AGroup: string = '');
    destructor Destroy; override;

    procedure Apply(const AValue: string); virtual; abstract;
    { Raises TParseError when Apply would reject AValue, and applies nothing.
      For a value that is checked before it is used, such as one from a
      config file. The default accepts every value, so a subclass whose
      Apply rejects some overrides it. }
    procedure CheckValue(const AValue: string); virtual;
    { Applies one occurrence from the command line. AHasEquals tells
      `--name=` (True, empty AValue) from `--name` (False); it is False for
      a separated value (`--name value`, `-n value`) and an attached short
      value (`-nvalue`), and True for `-n=value` under
      prAttachedShortValueAfterEquals (CLI.Parser). The parser calls this, never Apply; the default
      forwards AValue to Apply, so a subclass that overrides only Apply
      keeps working. }
    procedure ApplyExplicit(const AValue: string;
      const AHasEquals: Boolean); virtual;
    { Whether the option takes the next argument as its value when it is
      named without one (`--name value`, `-n value`). True by default;
      False for a flag, an optional-value option, a scope list and a
      removed option, which then take a value only as `--name=value` (or an
      opted-in attached short value). }
    function ConsumesSeparateValue: Boolean; virtual;
    function FormatForHelp: string; virtual; abstract;
    { The option as help lists it: FormatHelpLabel of its short name and
      FormatForHelp (`-o, --output=<value>`). Every help surface built
      from an option uses it, so they cannot drift apart. }
    function HelpLabel: string;
    function ValidValues: string; virtual;

    { Mark this option as present without applying a value.
      Used by the config layer to record that a key existed in the
      config file even when no concrete values were produced (e.g.
      an empty array). A string option's earlier value is cleared, so the
      option reads as present and empty. }
    procedure MarkPresent; virtual;

    { Mark this option as having been set by the command line.
      Called after ParseCommandLine so that per-file config can
      distinguish CLI-set values from root-config-set values. }
    procedure MarkFromCommandLine;

    property LongName: string read FLongName;
    property ShortName: string read FShortName write FShortName;
    { When True, a short option other than a flag accepts its value in
      the same argument (`-dDEBUG`, `-Fusource`). A separated value stays
      available to every option whose ConsumesSeparateValue is True. }
    property AllowAttachedShortValue: Boolean read FAllowAttachedShortValue
      write FAllowAttachedShortValue;
    { Alternate name used in config files when different from LongName.
      When empty, config files use LongName as usual. }
    property ConfigName: string read FConfigName write FConfigName;
    property HelpText: string read FHelpText write FHelpText;
    property Group: string read FGroup;
    property Present: Boolean read FPresent;
    property FromCommandLine: Boolean read FFromCommandLine;
    { When True, every help surface leaves the option out. It still parses. }
    property Hidden: Boolean read FHidden write FHidden;
    { When True, the option belongs on the command line only. The package
      reads no config file: a program that does refuses the option's key
      there. }
    property CommandLineOnly: Boolean read FCommandLineOnly
      write FCommandLineOnly;
    { What a program keeps about the option that the package does not know,
      such as rules for its config files. The option owns the object: it
      frees it with itself, and when another one is set. Nil by default. }
    property Extension: TObject read FExtension write SetExtension;
  end;

  TOptionArray = array of TOptionBase;

  TFlagOption = class(TOptionBase)
  public
    procedure Apply(const AValue: string); override;
    function ConsumesSeparateValue: Boolean; override;
    function FormatForHelp: string; override;
  end;

  TStringOption = class(TOptionBase)
  private
    FValue: string;
  public
    procedure MarkPresent; override;
    procedure Apply(const AValue: string); override;
    function FormatForHelp: string; override;

    function ValueOr(const ADefault: string): string;

    property Value: string read FValue;
  end;

  { An option whose value is optional: `--hot` sets it without a value,
    `--hot=` with an empty one and `--hot=restart` with `restart`. It never
    takes the next argument as its value. Present tells whether it was
    given, HasValue whether a value came with it; Value is empty without
    one, and so is ValueOr once the option is present. A direct Apply, as
    from a config file, counts as a value; MarkPresent does not. A
    subclass may override Apply, which ApplyExplicit calls for every
    occurrence: `--hot` reaches it with an empty value, like `--hot=`, and
    HasValue is set only after it returns. A subclass that must tell the
    two apart overrides ApplyExplicit and reads AHasEquals. }
  TOptionalStringOption = class(TStringOption)
  private
    FHasValue: Boolean;
  public
    procedure MarkPresent; override;
    procedure Apply(const AValue: string); override;
    procedure ApplyExplicit(const AValue: string;
      const AHasEquals: Boolean); override;
    function ConsumesSeparateValue: Boolean; override;
    function FormatForHelp: string; override;

    property HasValue: Boolean read FHasValue;
  end;

  TIntegerOption = class(TOptionBase)
  private
    FValue: Integer;
    function ParseValue(const AValue: string): Integer;
  public
    procedure Apply(const AValue: string); override;
    procedure CheckValue(const AValue: string); override;
    function FormatForHelp: string; override;

    function ValueOr(const ADefault: Integer): Integer;

    property Value: Integer read FValue;
  end;

  TInt64Option = class(TOptionBase)
  private
    FValue: Int64;
    FMaximum: Int64;
  protected
    { The number AValue spells, or a TParseError. A kind with a spelling of
      its own overrides this alone; Maximum is checked on its result. }
    function ParseText(const AValue: string): Int64; virtual;
    procedure RaiseInvalidValue(const AValue, AReason: string);
  public
    procedure Apply(const AValue: string); override;
    procedure CheckValue(const AValue: string); override;
    function FormatForHelp: string; override;

    function ValueOr(const ADefault: Int64): Int64;
    { The value Apply would set for AValue, without setting it. }
    function Parse(const AValue: string): Int64;

    property Value: Int64 read FValue;
    { The largest value accepted; a larger one is an EOptionValueError.
      0, the default, sets no limit of its own. }
    property Maximum: Int64 read FMaximum write FMaximum;
  end;

  { A number of bytes: `65536`, `64KiB`, `64MiB` (CLI.Units). }
  TByteSizeOption = class(TInt64Option)
  protected
    function ParseText(const AValue: string): Int64; override;
  public
    function FormatForHelp: string; override;
  end;

  { A duration in milliseconds: `500`, `500ms`, `5s`, `2m` (CLI.Units). }
  TDurationOption = class(TInt64Option)
  protected
    function ParseText(const AValue: string): Int64; override;
  public
    function FormatForHelp: string; override;
    { ValueOr as an Integer, which every accepted duration fits. }
    function Milliseconds(const ADefault: Integer): Integer;
  end;

  { A whole number that is not negative (CLI.Units). }
  TCountOption = class(TInt64Option)
  protected
    function ParseText(const AValue: string): Int64; override;
  end;

  { `--name`, `--name=scope` or `--name=scope,scope`: something granted as a
    whole or for the scopes listed. Repeated occurrences add up. The option
    never takes the next argument, so `--allow-read main.x` grants reading
    as a whole and leaves `main.x` a positional. }
  TScopeListOption = class(TOptionBase)
  private
    FScopePlaceholder: string;
    FRequiresScope: Boolean;
    FUnscopedMeaning: string;
    FScopeRequirement: string;
    FUnscoped: Boolean;
    FScopes: TStringList;
    procedure AddScopes(const AValue: string; const AScopes: TStrings);
    procedure RefuseMissingScope;
  public
    { AScopePlaceholder stands for a scope in help (`--name[=<path>,...]`).
      ARequiresScope refuses `--name` without a scope, as a TCLIUsageError.
      AUnscopedMeaning ends the error for `--name=`: `omit "=" to ...`.
      AScopeRequirement ends the error for a missing scope: `--name needs a
      scope: ...`. }
    constructor Create(const ALongName, AHelpText, AScopePlaceholder: string;
      const AGroup: string = ''; const ARequiresScope: Boolean = False;
      const AUnscopedMeaning: string = '';
      const AScopeRequirement: string = '');
    destructor Destroy; override;

    { An empty AValue is an occurrence without a scope. }
    procedure Apply(const AValue: string); override;
    procedure CheckValue(const AValue: string); override;
    procedure ApplyExplicit(const AValue: string;
      const AHasEquals: Boolean); override;
    function ConsumesSeparateValue: Boolean; override;
    function FormatForHelp: string; override;

    { Whether an occurrence came without a scope. }
    property Unscoped: Boolean read FUnscoped;
    { Every scope given, in order, as written. }
    property Scopes: TStringList read FScopes;
    property RequiresScope: Boolean read FRequiresScope;
    property ScopePlaceholder: string read FScopePlaceholder;
  end;

  { An option that no longer exists. It is left out of help and still
    parses, so that using it is a TCLIUsageError naming its replacement
    (`--old was removed in Demo 2.0; use --new instead`) rather than an
    unknown option. }
  TRemovedOption = class(TOptionBase)
  private
    FReplacement: string;
    FRemovedIn: string;
  public
    { ARemovedIn names the release, the program's name included when the
      message should have it (`Demo 2.0`). AReplacement is the advice after
      it (`use --new instead`). }
    constructor Create(const ALongName, ARemovedIn, AReplacement: string);
    procedure Apply(const AValue: string); override;
    procedure CheckValue(const AValue: string); override;
    function ConsumesSeparateValue: Boolean; override;
    function FormatForHelp: string; override;
    function RemovedMessage: string;

    property RemovedIn: string read FRemovedIn;
    property Replacement: string read FReplacement;
  end;

  TRepeatableOption = class(TOptionBase)
  private
    FValues: TStringList;
  public
    constructor Create(const ALongName, AHelpText: string; const AGroup: string = '');
    destructor Destroy; override;

    procedure Apply(const AValue: string); override;
    procedure CheckValue(const AValue: string); override;
    function FormatForHelp: string; override;

    property Values: TStringList read FValues;
  end;

  TEnumOption<T> = class(TOptionBase)
  private
    FOrdinal: Integer;
    FPrefixLength: Integer;
    function JoinStrippedNames(const ASeparator: string): string;
    function StrippedNameMatches(const AEnumName: AnsiString;
      const AValue: string): Boolean;
    function OrdinalOf(const AValue: string): Integer;
  public
    constructor Create(const ALongName, AHelpText: string; const AGroup: string = '';
      const APrefixLength: Integer = 2);

    procedure Apply(const AValue: string); override;
    procedure CheckValue(const AValue: string); override;
    function FormatForHelp: string; override;
    function ValidValues: string; override;

    function Value: T;
    function ValueOr(const ADefault: T): T;
    function Matches(const AValue: T): Boolean;
  end;

  { Owns every option added to it and frees them when it is freed. }
  TOptionList = class
  private
    FItems: TOptionArray;
    FCount: Integer;
  public
    constructor Create;
    destructor Destroy; override;

    function AddFlag(const ALongName, AHelpText: string;
      const AGroup: string = ''): TFlagOption;
    function AddString(const ALongName, AHelpText: string;
      const AGroup: string = ''): TStringOption;
    function AddInteger(const ALongName, AHelpText: string;
      const AGroup: string = ''): TIntegerOption;
    function AddRepeatable(const ALongName, AHelpText: string;
      const AGroup: string = ''): TRepeatableOption;
    function Add(const AOption: TOptionBase): TOptionBase;

    function Options: TOptionArray;
  end;

function ConcatOptions(const AArrays: array of TOptionArray): TOptionArray;

{ A name as help lists it: ALongForm (`--output=<value>`), led by
  `-<AShortName>, ` when there is a short name. Option help and top-level
  flag help both use it, so the two help screens agree. }
function FormatHelpLabel(const AShortName, ALongForm: string): string;

{ Whether a TStringList returns AText as it was added. Under
  CLI_UNICODE_STRINGS the list converts it to the system code page, which
  puts U+FFFD or `?` in place of what it lacks: an unpaired surrogate under
  UTF-8, which a Windows argument can hold. A path or a scope changed like
  that names another file, so the parser and the options that keep such a
  list refuse it. }
function StringListKeeps(const AText: string): Boolean;

implementation

uses
  CLI.Units;

const
  SCOPE_SEPARATOR = ',';

{ EOptionValueError }

constructor EOptionValueError.CreateValue(const AOptionName, AValue,
  AReason: string);
begin
  inherited CreateFmt('Invalid value for --%s: %s (%s)',
    [AOptionName, AValue, AReason]);
  FValue := AValue;
  FReason := AReason;
end;

function FormatHelpLabel(const AShortName, ALongForm: string): string;
begin
  if AShortName = '' then
    Result := ALongForm
  else
    Result := '-' + AShortName + ', ' + ALongForm;
end;

function StringListKeeps(const AText: string): Boolean;
{$IFDEF CLI_UNICODE_STRINGS}
var
  Item: AnsiString;
begin
  Item := AnsiString(AText);
  Result := string(Item) = AText;
end;
{$ELSE}
begin
  Result := True;
end;
{$ENDIF}

function ConcatOptions(const AArrays: array of TOptionArray): TOptionArray;
var
  TotalLength: Integer;
  I, J, Offset: Integer;
begin
  Result := nil;
  TotalLength := 0;
  for I := 0 to High(AArrays) do
    TotalLength := TotalLength + Length(AArrays[I]);

  SetLength(Result, TotalLength);
  Offset := 0;
  for I := 0 to High(AArrays) do
    for J := 0 to High(AArrays[I]) do
    begin
      Result[Offset] := AArrays[I][J];
      Inc(Offset);
    end;
end;

{ TOptionBase }

constructor TOptionBase.Create(const ALongName, AHelpText: string;
  const AGroup: string);
begin
  inherited Create;
  FLongName := ALongName;
  FShortName := '';
  FConfigName := '';
  FHelpText := AHelpText;
  FGroup := AGroup;
  FPresent := False;
  FFromCommandLine := False;
  FAllowAttachedShortValue := False;
  FHidden := False;
  FCommandLineOnly := False;
  FExtension := nil;
end;

destructor TOptionBase.Destroy;
begin
  FExtension.Free;
  inherited Destroy;
end;

procedure TOptionBase.SetExtension(const AExtension: TObject);
begin
  if AExtension = FExtension then
    Exit;
  FExtension.Free;
  FExtension := AExtension;
end;

procedure TOptionBase.CheckValue(const AValue: string);
begin
end;

procedure TOptionBase.MarkFromCommandLine;
begin
  FFromCommandLine := True;
end;

procedure TOptionBase.MarkPresent;
begin
  FPresent := True;
end;

function TOptionBase.HelpLabel: string;
begin
  Result := FormatHelpLabel(FShortName, FormatForHelp);
end;

function TOptionBase.ValidValues: string;
begin
  Result := '';
end;

procedure TOptionBase.ApplyExplicit(const AValue: string;
  const AHasEquals: Boolean);
begin
  Apply(AValue);
end;

function TOptionBase.ConsumesSeparateValue: Boolean;
begin
  Result := True;
end;

{ TFlagOption }

procedure TFlagOption.Apply(const AValue: string);
begin
  FPresent := True;
end;

function TFlagOption.ConsumesSeparateValue: Boolean;
begin
  Result := False;
end;

function TFlagOption.FormatForHelp: string;
begin
  Result := '--' + LongName;
end;

{ TStringOption }

procedure TStringOption.MarkPresent;
begin
  FValue := '';
  inherited MarkPresent;
end;

procedure TStringOption.Apply(const AValue: string);
begin
  FValue := AValue;
  FPresent := True;
end;

function TStringOption.FormatForHelp: string;
begin
  Result := '--' + LongName + '=<value>';
end;

function TStringOption.ValueOr(const ADefault: string): string;
begin
  if FPresent then
    Result := FValue
  else
    Result := ADefault;
end;

{ TOptionalStringOption }

procedure TOptionalStringOption.MarkPresent;
begin
  FHasValue := False;
  inherited MarkPresent;
end;

procedure TOptionalStringOption.Apply(const AValue: string);
begin
  inherited Apply(AValue);
  FHasValue := True;
end;

procedure TOptionalStringOption.ApplyExplicit(const AValue: string;
  const AHasEquals: Boolean);
begin
  { The virtual Apply, so a subclass's override sees every occurrence;
    HasValue is then set from what the argument spelled. An attached
    short value (`-Hrestart`) carries a value without `=`. }
  Apply(AValue);
  FHasValue := AHasEquals or (AValue <> '');
end;

function TOptionalStringOption.ConsumesSeparateValue: Boolean;
begin
  Result := False;
end;

function TOptionalStringOption.FormatForHelp: string;
begin
  Result := '--' + LongName + '[=<value>]';
end;

{ TIntegerOption }

function TIntegerOption.ParseValue(const AValue: string): Integer;
begin
  if not TryStrToInt(AValue, Result) then
    raise TParseError.CreateFmt('Invalid integer value for --%s: %s',
      [LongName, AValue]);
end;

procedure TIntegerOption.Apply(const AValue: string);
begin
  FValue := ParseValue(AValue);
  FPresent := True;
end;

procedure TIntegerOption.CheckValue(const AValue: string);
begin
  ParseValue(AValue);
end;

function TIntegerOption.FormatForHelp: string;
begin
  Result := '--' + LongName + '=<N>';
end;

function TIntegerOption.ValueOr(const ADefault: Integer): Integer;
begin
  if FPresent then
    Result := FValue
  else
    Result := ADefault;
end;

{ TInt64Option }

procedure TInt64Option.RaiseInvalidValue(const AValue, AReason: string);
begin
  raise EOptionValueError.CreateValue(LongName, AValue, AReason);
end;

function TInt64Option.ParseText(const AValue: string): Int64;
begin
  if not TryStrToInt64(AValue, Result) then
    raise TParseError.CreateFmt('Invalid integer value for --%s: %s',
      [LongName, AValue]);
end;

function TInt64Option.Parse(const AValue: string): Int64;
begin
  Result := ParseText(AValue);
  if (FMaximum > 0) and (Result > FMaximum) then
    RaiseInvalidValue(AValue, TOO_LARGE_ERROR);
end;

procedure TInt64Option.Apply(const AValue: string);
begin
  FValue := Parse(AValue);
  FPresent := True;
end;

procedure TInt64Option.CheckValue(const AValue: string);
begin
  Parse(AValue);
end;

function TInt64Option.FormatForHelp: string;
begin
  Result := '--' + LongName + '=<N>';
end;

function TInt64Option.ValueOr(const ADefault: Int64): Int64;
begin
  if FPresent then
    Result := FValue
  else
    Result := ADefault;
end;

{ TByteSizeOption }

function TByteSizeOption.ParseText(const AValue: string): Int64;
var
  Reason: string;
begin
  if not TryParseByteSize(AValue, Result, Reason) then
    RaiseInvalidValue(AValue, Reason);
end;

function TByteSizeOption.FormatForHelp: string;
begin
  Result := '--' + LongName + '=<bytes>';
end;

{ TDurationOption }

function TDurationOption.ParseText(const AValue: string): Int64;
var
  Reason: string;
begin
  if not TryParseDurationMilliseconds(AValue, Result, Reason) then
    RaiseInvalidValue(AValue, Reason);
end;

function TDurationOption.FormatForHelp: string;
begin
  Result := '--' + LongName + '=<duration>';
end;

function TDurationOption.Milliseconds(const ADefault: Integer): Integer;
begin
  Result := Integer(ValueOr(ADefault));
end;

{ TCountOption }

function TCountOption.ParseText(const AValue: string): Int64;
var
  Reason: string;
begin
  if not TryParseNonNegativeCount(AValue, Result, Reason) then
    RaiseInvalidValue(AValue, Reason);
end;

{ TScopeListOption }

constructor TScopeListOption.Create(const ALongName, AHelpText,
  AScopePlaceholder: string; const AGroup: string;
  const ARequiresScope: Boolean; const AUnscopedMeaning: string;
  const AScopeRequirement: string);
begin
  inherited Create(ALongName, AHelpText, AGroup);
  FScopePlaceholder := AScopePlaceholder;
  FRequiresScope := ARequiresScope;
  FUnscopedMeaning := AUnscopedMeaning;
  FScopeRequirement := AScopeRequirement;
  FUnscoped := False;
  FScopes := TStringList.Create;
end;

destructor TScopeListOption.Destroy;
begin
  FScopes.Free;
  inherited Destroy;
end;

{ Adds the scopes in AValue to AScopes, or raises TParseError and adds none.
  A scope of only spaces is as empty as one between two commas. A scope that
  AScopes would change is refused (StringListKeeps). }
procedure TScopeListOption.AddScopes(const AValue: string;
  const AScopes: TStrings);
var
  Start, Index, FirstAdded: Integer;
  Scope: string;
begin
  if not StringListKeeps(AValue) then
    raise EOptionValueError.CreateValue(LongName, AValue, NOT_KEPT_REASON);
  FirstAdded := AScopes.Count;
  Start := 1;
  for Index := 1 to Length(AValue) + 1 do
    if (Index > Length(AValue)) or (AValue[Index] = SCOPE_SEPARATOR) then
    begin
      Scope := Copy(AValue, Start, Index - Start);
      if Trim(Scope) = '' then
      begin
        while AScopes.Count > FirstAdded do
          AScopes.Delete(AScopes.Count - 1);
        raise TParseError.CreateFmt('Empty scope in --%s=%s',
          [LongName, AValue]);
      end;
      AScopes.Add(Scope);
      Start := Index + 1;
    end;
end;

procedure TScopeListOption.RefuseMissingScope;
begin
  if not FRequiresScope then
    Exit;
  if FScopeRequirement <> '' then
    raise TCLIUsageError.CreateFmt('--%s needs a scope: %s',
      [LongName, FScopeRequirement]);
  raise TCLIUsageError.CreateFmt('--%s needs a scope', [LongName]);
end;

procedure TScopeListOption.Apply(const AValue: string);
begin
  ApplyExplicit(AValue, AValue <> '');
end;

procedure TScopeListOption.CheckValue(const AValue: string);
var
  Checked: TStringList;
begin
  if AValue = '' then
  begin
    RefuseMissingScope;
    Exit;
  end;
  Checked := TStringList.Create;
  try
    AddScopes(AValue, Checked);
  finally
    Checked.Free;
  end;
end;

procedure TScopeListOption.ApplyExplicit(const AValue: string;
  const AHasEquals: Boolean);
begin
  { An attached short value (`-rpath`) has a scope without `=`. }
  if AValue <> '' then
    AddScopes(AValue, FScopes)
  else
  begin
    RefuseMissingScope;
    if AHasEquals then
    begin
      if FUnscopedMeaning = '' then
        raise TParseError.CreateFmt('--%s= has an empty scope list',
          [LongName]);
      raise TParseError.CreateFmt(
        '--%s= has an empty scope list; omit "=" to %s',
        [LongName, FUnscopedMeaning]);
    end;
    FUnscoped := True;
  end;
  FPresent := True;
end;

function TScopeListOption.ConsumesSeparateValue: Boolean;
begin
  Result := False;
end;

function TScopeListOption.FormatForHelp: string;
begin
  if FRequiresScope then
    Result := '--' + LongName + '=' + FScopePlaceholder + ',...'
  else
    Result := '--' + LongName + '[=' + FScopePlaceholder + ',...]';
end;

{ TRemovedOption }

constructor TRemovedOption.Create(const ALongName, ARemovedIn,
  AReplacement: string);
begin
  inherited Create(ALongName, '');
  FRemovedIn := ARemovedIn;
  FReplacement := AReplacement;
  Hidden := True;
end;

procedure TRemovedOption.Apply(const AValue: string);
begin
  raise TCLIUsageError.Create(RemovedMessage);
end;

procedure TRemovedOption.CheckValue(const AValue: string);
begin
  raise TCLIUsageError.Create(RemovedMessage);
end;

function TRemovedOption.ConsumesSeparateValue: Boolean;
begin
  Result := False;
end;

function TRemovedOption.FormatForHelp: string;
begin
  Result := '--' + LongName;
end;

function TRemovedOption.RemovedMessage: string;
begin
  Result := Format('--%s was removed in %s; %s',
    [LongName, FRemovedIn, FReplacement]);
end;

{ TRepeatableOption }

constructor TRepeatableOption.Create(const ALongName, AHelpText: string;
  const AGroup: string);
begin
  inherited Create(ALongName, AHelpText, AGroup);
  FValues := TStringList.Create;
end;

destructor TRepeatableOption.Destroy;
begin
  FValues.Free;
  inherited Destroy;
end;

procedure TRepeatableOption.CheckValue(const AValue: string);
begin
  if not StringListKeeps(AValue) then
    raise EOptionValueError.CreateValue(LongName, AValue, NOT_KEPT_REASON);
end;

procedure TRepeatableOption.Apply(const AValue: string);
begin
  CheckValue(AValue);
  FValues.Add(AValue);
  FPresent := True;
end;

function TRepeatableOption.FormatForHelp: string;
begin
  Result := '--' + LongName + ' <value>';
end;

{ TEnumOption<T> }

constructor TEnumOption<T>.Create(const ALongName, AHelpText: string;
  const AGroup: string; const APrefixLength: Integer);
begin
  inherited Create(ALongName, AHelpText, AGroup);
  FOrdinal := 0;
  FPrefixLength := APrefixLength;
end;

function TEnumOption<T>.JoinStrippedNames(
  const ASeparator: string): string;
var
  TypeData: PTypeData;
  I: Integer;
  EnumName: string;
  Stripped: string;
begin
  TypeData := GetTypeData(TypeInfo(T));
  Result := '';
  for I := TypeData^.MinValue to TypeData^.MaxValue do
  begin
    EnumName := GetEnumName(TypeInfo(T), I);
    Stripped := LowerCase(Copy(EnumName, FPrefixLength + 1,
      Length(EnumName) - FPrefixLength));
    if Result <> '' then
      Result := Result + ASeparator;
    Result := Result + Stripped;
  end;
end;

{ Whether AEnumName without its prefix equals AValue, in any case of the
  ASCII letters. An enum name is an ASCII identifier, so its characters
  compare directly, without a string conversion for each name. }
function TEnumOption<T>.StrippedNameMatches(const AEnumName: AnsiString;
  const AValue: string): Boolean;
var
  I, NameCode, ValueCode: Integer;
begin
  Result := Length(AEnumName) - FPrefixLength = Length(AValue);
  if not Result then
    Exit;
  for I := 1 to Length(AValue) do
  begin
    NameCode := Ord(AEnumName[FPrefixLength + I]);
    ValueCode := Ord(AValue[I]);
    if (NameCode >= Ord('A')) and (NameCode <= Ord('Z')) then
      Inc(NameCode, Ord('a') - Ord('A'));
    if (ValueCode >= Ord('A')) and (ValueCode <= Ord('Z')) then
      Inc(ValueCode, Ord('a') - Ord('A'));
    if NameCode <> ValueCode then
      Exit(False);
  end;
end;

function TEnumOption<T>.OrdinalOf(const AValue: string): Integer;
var
  TypeData: PTypeData;
  I: Integer;
begin
  TypeData := GetTypeData(TypeInfo(T));
  for I := TypeData^.MinValue to TypeData^.MaxValue do
    if StrippedNameMatches(GetEnumName(TypeInfo(T), I), AValue) then
      Exit(I);
  raise TParseError.CreateFmt('Invalid value for --%s: %s (valid: %s)',
    [LongName, AValue, JoinStrippedNames(', ')]);
end;

procedure TEnumOption<T>.Apply(const AValue: string);
begin
  FOrdinal := OrdinalOf(AValue);
  FPresent := True;
end;

procedure TEnumOption<T>.CheckValue(const AValue: string);
begin
  OrdinalOf(AValue);
end;

function TEnumOption<T>.Value: T;
begin
  Move(FOrdinal, Result, SizeOf(T));
end;

function TEnumOption<T>.ValueOr(const ADefault: T): T;
begin
  if FPresent then
    Result := Value
  else
    Result := ADefault;
end;

function TEnumOption<T>.Matches(const AValue: T): Boolean;
var
  OrdinalValue: Integer;
begin
  OrdinalValue := 0;
  Move(AValue, OrdinalValue, SizeOf(T));
  Result := FPresent and (FOrdinal = OrdinalValue);
end;

function TEnumOption<T>.ValidValues: string;
begin
  Result := JoinStrippedNames(', ');
end;

function TEnumOption<T>.FormatForHelp: string;
begin
  Result := '--' + LongName + '=' + JoinStrippedNames('|');
end;

{ TOptionList }

constructor TOptionList.Create;
begin
  inherited Create;
end;

destructor TOptionList.Destroy;
var
  I: Integer;
begin
  for I := 0 to FCount - 1 do
    FItems[I].Free;
  inherited Destroy;
end;

function TOptionList.AddFlag(const ALongName, AHelpText: string;
  const AGroup: string): TFlagOption;
begin
  Result := TFlagOption.Create(ALongName, AHelpText, AGroup);
  Add(Result);
end;

function TOptionList.AddString(const ALongName, AHelpText: string;
  const AGroup: string): TStringOption;
begin
  Result := TStringOption.Create(ALongName, AHelpText, AGroup);
  Add(Result);
end;

function TOptionList.AddInteger(const ALongName, AHelpText: string;
  const AGroup: string): TIntegerOption;
begin
  Result := TIntegerOption.Create(ALongName, AHelpText, AGroup);
  Add(Result);
end;

function TOptionList.AddRepeatable(const ALongName, AHelpText: string;
  const AGroup: string): TRepeatableOption;
begin
  Result := TRepeatableOption.Create(ALongName, AHelpText, AGroup);
  Add(Result);
end;

function TOptionList.Add(const AOption: TOptionBase): TOptionBase;
begin
  { Grow geometrically so a long run of Add calls stays linear. }
  if FCount = Length(FItems) then
    SetLength(FItems, 2 * FCount + 4);
  FItems[FCount] := AOption;
  Inc(FCount);
  Result := AOption;
end;

function TOptionList.Options: TOptionArray;
begin
  Result := Copy(FItems, 0, FCount);
end;

end.
