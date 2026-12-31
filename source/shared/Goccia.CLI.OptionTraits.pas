unit Goccia.CLI.OptionTraits;

{ What GocciaScript keeps about a command-line option that lwpt's cli package
  does not know: rules for config files, for config trust, and for reading a
  host path. A class helper adds them to every option as properties, and the
  option's Extension holds them. }

{$I Goccia.inc}

interface

uses
  CLI.Options;

const
  { The release that removed the pre-ADR-0122 flags; removed-option errors
    name it unless the option gives its own release. }
  OPTIONS_REMOVED_IN_VERSION = '0.14.0';

type
  TGocciaOptionTrait = (otRequiresTrust, otConfigIgnored, otAcceptsObject,
    otWritesHostFile, otAcceptsOutputModes, otNamesHostPath,
    otModuleNameBeforeEquals);
  TGocciaOptionTraits = set of TGocciaOptionTrait;

  { The object an option's Extension holds }
  TGocciaOptionExtension = class
  public
    Traits: TGocciaOptionTraits;
    ConfigHint: string;
  end;

  TGocciaOptionTraitsHelper = class helper for TOptionBase
  private
    function GocciaExtension: TGocciaOptionExtension;
    function HasTrait(const AIndex: Integer): Boolean;
    procedure SetTrait(const AIndex: Integer; const AValue: Boolean);
    function GetNamesHostPath: Boolean;
    procedure SetNamesHostPath(const AValue: Boolean);
    function GetConfigHint: string;
    procedure SetConfigHint(const AValue: string);
  public
    { Skipped when a config file is applied: the value only takes effect once
      the config is trusted (ADR 0122). }
    property RequiresTrust: Boolean index Ord(otRequiresTrust)
      read HasTrait write SetTrait;
    { Config files may name the key, but the binary does not use it: it is
      neither validated nor applied (a limit a binary does not honor). }
    property ConfigIgnored: Boolean index Ord(otConfigIgnored)
      read HasTrait write SetTrait;
    { A config file may give the key an object, read by the option's owner
      (a virtual modules descriptor map). Any other option rejects one. }
    property AcceptsObject: Boolean index Ord(otAcceptsObject)
      read HasTrait write SetTrait;
    { The value names a host file the program writes. A config file may only
      set it to a path inside the config's own directory. }
    property WritesHostFile: Boolean index Ord(otWritesHostFile)
      read HasTrait write SetTrait;
    { With WritesHostFile: the values json and compact-json name an output
      mode, not a file. }
    property AcceptsOutputModes: Boolean index Ord(otAcceptsOutputModes)
      read HasTrait write SetTrait;
    { The value is a host path, or holds host paths (a list of scopes, a
      `<host>=<sandbox>` pair); so is every value of a WritesHostFile option.
      On the command line it is read from the argument's own bytes as UTF-8,
      not as text in the locale's code page: a file name is UTF-8 in every
      locale, so those are the bytes every file call sends for it
      (docs/adr/0340-a-file-name-is-utf-8-in-every-locale.md). A config's
      value is UTF-8 text already. }
    property NamesHostPath: Boolean read GetNamesHostPath
      write SetNamesHostPath;
    { The value is `<name>=<text>`, its name a module name an import is
      matched against (`--module`'s). On the command line the name is read
      from the argument's own bytes as UTF-8, as a NamesHostPath value is: an
      import spells it in UTF-8, a relative one names a file beside its base,
      and a config's module entries are UTF-8 text. What follows the first
      `=` stays text in the locale's code page (ADR 0280). A name whose bytes
      are not UTF-8 is refused as a path's are. }
    property ModuleNameBeforeEquals: Boolean
      index Ord(otModuleNameBeforeEquals) read HasTrait write SetTrait;
    { Appended to the command-line-only error, e.g. where the config form
      lives instead. }
    property ConfigHint: string read GetConfigHint write SetConfigHint;
  end;

  { A flag that can carry a seed: `--name`, the same as `--name=0`, or
    `--name=<seed>`. It never takes the next argument. A config file gives it
    true, false or the seed. }
  TGocciaSeedFlagOption = class(TCountOption)
  public
    procedure ApplyExplicit(const AValue: string;
      const AHasEquals: Boolean); override;
    function ConsumesSeparateValue: Boolean; override;
    function FormatForHelp: string; override;
  end;

  { A removed option that a config file may still name. AConfigName is its
    config key; each replacement is the advice for its own spelling. }
  TGocciaRemovedOption = class(TRemovedOption)
  private
    FConfigReplacement: string;
  public
    constructor Create(const ALongName, AConfigName, AFlagReplacement,
      AConfigReplacement: string;
      const ARemovedInVersion: string = OPTIONS_REMOVED_IN_VERSION);
    function RemovedConfigMessage(const AConfigPath: string): string;
  end;

implementation

uses
  SysUtils;

const
  SEED_OF_A_BARE_FLAG = '0';

{ TGocciaOptionTraitsHelper }

{ Nil until the first trait is set, so that reading one changes nothing }
function TGocciaOptionTraitsHelper.GocciaExtension: TGocciaOptionExtension;
begin
  Result := Extension as TGocciaOptionExtension;
end;

function TGocciaOptionTraitsHelper.HasTrait(const AIndex: Integer): Boolean;
begin
  Result := Assigned(Extension) and
    (TGocciaOptionTrait(AIndex) in GocciaExtension.Traits);
end;

procedure TGocciaOptionTraitsHelper.SetTrait(const AIndex: Integer;
  const AValue: Boolean);
begin
  if not Assigned(Extension) then
    Extension := TGocciaOptionExtension.Create;
  if AValue then
    Include(GocciaExtension.Traits, TGocciaOptionTrait(AIndex))
  else
    Exclude(GocciaExtension.Traits, TGocciaOptionTrait(AIndex));
end;

function TGocciaOptionTraitsHelper.GetNamesHostPath: Boolean;
begin
  Result := HasTrait(Ord(otNamesHostPath)) or WritesHostFile;
end;

procedure TGocciaOptionTraitsHelper.SetNamesHostPath(const AValue: Boolean);
begin
  SetTrait(Ord(otNamesHostPath), AValue);
end;

function TGocciaOptionTraitsHelper.GetConfigHint: string;
begin
  if Assigned(Extension) then
    Result := GocciaExtension.ConfigHint
  else
    Result := '';
end;

procedure TGocciaOptionTraitsHelper.SetConfigHint(const AValue: string);
begin
  if not Assigned(Extension) then
    Extension := TGocciaOptionExtension.Create;
  GocciaExtension.ConfigHint := AValue;
end;

{ TGocciaSeedFlagOption }

procedure TGocciaSeedFlagOption.ApplyExplicit(const AValue: string;
  const AHasEquals: Boolean);
begin
  if AHasEquals or (AValue <> '') then
    Apply(AValue)
  else
    Apply(SEED_OF_A_BARE_FLAG);
end;

function TGocciaSeedFlagOption.ConsumesSeparateValue: Boolean;
begin
  Result := False;
end;

function TGocciaSeedFlagOption.FormatForHelp: string;
begin
  Result := '--' + LongName + '[=<seed>]';
end;

{ TGocciaRemovedOption }

constructor TGocciaRemovedOption.Create(const ALongName, AConfigName,
  AFlagReplacement, AConfigReplacement: string;
  const ARemovedInVersion: string);
begin
  inherited Create(ALongName, 'GocciaScript ' + ARemovedInVersion,
    AFlagReplacement);
  if AConfigName <> ALongName then
    ConfigName := AConfigName;
  FConfigReplacement := AConfigReplacement;
end;

function TGocciaRemovedOption.RemovedConfigMessage(
  const AConfigPath: string): string;
var
  Key: string;
begin
  if ConfigName <> '' then
    Key := ConfigName
  else
    Key := LongName;
  Result := Format('%s: "%s" was removed in %s; %s',
    [AConfigPath, Key, RemovedIn, FConfigReplacement]);
end;

end.
