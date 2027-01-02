unit Goccia.ModuleResolver;

{$I Goccia.inc}

interface

uses
  SysUtils,

  Goccia.OrderedStringMap;

const
  { Script-visible resolution failures name the specifier exactly as the import
    statement wrote it. The expanded host candidate never enters the message —
    it travels in EModuleNotFound.ResolvedCandidatePath instead (ADR 0108). }
  MODULE_NOT_FOUND_MESSAGE_FORMAT = 'Module not found: "%s"';

  { Raised for a bare specifier when node_modules resolution is not enabled.
    Names no host path, so ADR 0108 leaves it as-is. }
  BARE_SPECIFIER_MESSAGE_FORMAT =
    'Cannot resolve bare module specifier "%s". Imports must start with "./" or "../"';

  { The path in this message is the package-relative one. It describes the
    package's own layout, never the host directory the package was found in,
    so it stays inside the ADR 0108 boundary; the expanded path still travels
    in ResolvedCandidatePath for host reporters. }
  COMMONJS_MODULE_MESSAGE_FORMAT =
    'Package "%s" resolved to a CommonJS file (%s); GocciaScript loads only ES modules';

  { An imported .cjs file outside a package, named by a relative, absolute or
    aliased specifier or reached through an import map. `.cjs` names CommonJS
    whatever the file holds (ADR 0223), so it is refused before it is read.
    The message names the specifier only (ADR 0108). }
  COMMONJS_FILE_MESSAGE_FORMAT =
    'Module "%s" is a CommonJS file; GocciaScript loads only ES modules';

type
  TModuleResolverExtensionArray = array of string;

  { Asked once per bare specifier before any node_modules directory is
    probed. Answers whether the walk may run for an importer in
    AImportingDirectory and, when it may, the highest directory it may reach
    (ACeiling, empty = unbounded). The engine implements it from its capability
    set; a resolver with no callback stays sealed. May raise to refuse. }
  TModuleResolverNodeModulesGrant = function(const ASpecifier,
    AImportingDirectory: string; out ACeiling: string): Boolean of object;

  { Called with each host path the resolver is about to test for existence,
    in probe order, before it tests it. May raise to stop resolution; a host
    uses it to refuse a candidate it may not read without learning whether
    that file exists. }
  TModuleResolverProbeGuard = procedure(const ACandidatePath: string) of object;

  { Whether the host has a module of its own for the file a resolution found,
    so that the file is never loaded (a vi.mock). }
  TModuleResolverReplacementTest = function(const APath: string): Boolean;

  TModuleResolver = class
  private
    FAliases: TStringStringMap;
    { the directory of each alias that was added with one of its own }
    FAliasDirectories: TStringStringMap;
    FBaseDirectory: string;
    FExtensions: TModuleResolverExtensionArray;
    FNodeModulesGrant: TModuleResolverNodeModulesGrant;
    FProbeGuard: TModuleResolverProbeGuard;
    FReplacementTest: TModuleResolverReplacementTest;
    FLastPackageDirectory: string;
    FProbePackageDirectory: string;
    FPreferBytecodeCompanions: Boolean;
    FLastCompanionSourcePath: string;
    FLastCompanionSourceExists: Boolean;
    FLastCompanionPackageName: string;
    FRunDeadline: QWord;
  protected
    function ProbeHostFile(const APath: string): Boolean;
    function TryResolveFileCandidate(const APath: string;
      out AResolvedPath: string): Boolean;
    procedure ResetCompanionResolution;
    { Whether the candidate ProbeHostFile is judging exists. The base answer is
      the host's; a resolver that knows better (a provider package, whose
      files are exactly the ones its lockfile pins) overrides it. }
    function CandidateExists(const APath: string): Boolean; virtual;
    { True for an alias target that names no path, such as a provider
      package address. ApplyAliases leaves it as it is, and Resolve hands it
      to ResolveExternalAliasTarget. }
    function IsExternalAliasTarget(const ATarget: string): Boolean; virtual;
    { Resolves AModulePath, which an alias mapped to the external target
      ATarget. The base resolver knows no external targets and refuses. }
    function ResolveExternalAliasTarget(const AModulePath, ATarget,
      AImportingFilePath: string): string; virtual;
    { Called with the expanded candidate of a relative or absolute specifier
      before any file is probed. May raise to refuse the request. }
    procedure CheckPathCandidate(const AModulePath, AImportingFilePath,
      ACandidatePath: string); virtual;
    { Records the package directory a resolution found its file in, for
      LastPackageDirectory. }
    procedure SetLastPackageDirectory(const APath: string);
    { Names the package directory ProbeGuard is judging candidates in. }
    procedure SetProbePackageDirectory(const APath: string);
    { AModulePath, a relative or absolute path, as an import map's path key
      is stored, for the two to be compared: nothing is probed. }
    function NormalizeSpecifierForMatching(const AModulePath,
      AImportingFilePath: string): string; virtual;
    function AliasMatchesModulePath(const AAlias, AModulePath,
      AImportingFilePath: string): Boolean;
    function ApplyAliases(const AModulePath, AImportingFilePath: string): string;
    function TryResolveWithExtensions(const ABasePath: string; out AResolvedPath: string): Boolean;
    { Resolves a bare specifier against node_modules. The base implementation
      is the host-filesystem one and returns False unless NodeModulesGrant
      grants the walk; resolvers over a different filesystem override it. }
    function TryResolveBareSpecifier(const AModulePath, AImportingFilePath: string;
      out AResolvedPath: string): Boolean; virtual;
  public
    constructor Create(const ABaseDirectory: string = '');
    destructor Destroy; override;

    { A relative AReplacement names a path in ADirectory, or in BaseDirectory
      without one. Replaces an earlier alias of APattern, its directory too. }
    procedure AddAlias(const APattern, AReplacement: string;
      const ADirectory: string = '');
    function ApplyAlias(const AModulePath,
      AImportingFilePath: string): string;
    function GetExtensions: TModuleResolverExtensionArray;
    function HasAlias(const AModulePath: string): Boolean;
    procedure SetExtensions(const AExtensions: array of string);
    function Resolve(const AModulePath, AImportingFilePath: string): string; virtual;
    { The target an alias maps AModulePath to, without resolving it: nothing
      is granted, fetched or probed. AIsExternal is True for one that names no
      path (a provider address). False when no alias maps AModulePath. }
    function TryAliasTarget(const AModulePath, AImportingFilePath: string;
      out ATarget: string; out AIsExternal: Boolean): Boolean; virtual;
    { Whether APath lies inside a materialized provider package, which the
      base resolver has none of. }
    function IsProviderPackagePath(const APath: string): Boolean; virtual;
    procedure ValidateCompanionSourcePath(const ASourcePath: string);

    property Aliases: TStringStringMap read FAliases;
    property BaseDirectory: string read FBaseDirectory write FBaseDirectory;
    property NodeModulesGrant: TModuleResolverNodeModulesGrant
      read FNodeModulesGrant write FNodeModulesGrant;
    property ProbeGuard: TModuleResolverProbeGuard
      read FProbeGuard write FProbeGuard;
    { Asked for a package's CommonJS file only, once the package may be imported
      and the file was probed: a replaced one resolves instead of being
      refused. The engine answers it itself while it resolves an import. }
    property ReplacementTest: TModuleResolverReplacementTest
      read FReplacementTest write FReplacementTest;
    { The package directory the last Resolve found a bare specifier in, as
      the node_modules walk spelled it; empty when that resolution did not go
      through node_modules. }
    property LastPackageDirectory: string read FLastPackageDirectory;
    { The package directory whose files a bare-specifier resolution is
      probing right now, for ProbeGuard; empty otherwise. }
    property ProbePackageDirectory: string read FProbePackageDirectory;
    property PreferBytecodeCompanions: Boolean read FPreferBytecodeCompanions
      write FPreferBytecodeCompanions;
    { The GetTickMilliseconds tick a resolution may not wait for the network past
      (a provider package's download), 0 for none: the run's deadline, which
      the engine sets while it resolves an import. }
    property RunDeadline: QWord read FRunDeadline write FRunDeadline;
    { The logical source candidate for a physical companion returned by Resolve.
      Physical package containment checks still operate on the actual file. }
    property LastCompanionSourcePath: string read FLastCompanionSourcePath;
    property LastCompanionSourceExists: Boolean read FLastCompanionSourceExists;
  end;

  { Raised when a specifier cannot be resolved. Message is safe to hand to
    untrusted script code; ResolvedCandidatePath is host-only diagnostic
    detail and is empty unless the constructor supplied one. }
  EModuleNotFound = class(Exception)
  private
    FResolvedCandidatePath: string;
  public
    constructor CreateNotFound(const ASpecifier, AResolvedCandidatePath: string);
    constructor CreateWithCandidate(const AMessage,
      AResolvedCandidatePath: string);

    property ResolvedCandidatePath: string read FResolvedCandidatePath;
  end;

  { A name that is neither a path nor known to the resolver: no alias maps it
    and no installed package has it. A host that supplies modules by name is
    asked for this one, and for no other that fails (ADR 0378). }
  EModuleNameUnknown = class(EModuleNotFound);

  { A node_modules specifier that resolved to a file GocciaScript will not
    load. Distinct from a missing module so a host can tell "the package is not
    installed" from "the package is CommonJS", and so the failure never reaches
    the parser as a SyntaxError. }
  EModuleIsCommonJS = class(EModuleNotFound)
  public
    constructor CreateCommonJS(const APackageName, APackageRelativePath,
      AResolvedCandidatePath: string);
    constructor CreateCommonJSFile(const AModulePath,
      AResolvedCandidatePath: string);
  end;

{ The refusal of an import that resolved to a .cjs file outside a package,
  naming AModulePath as the import wrote it (ADR 0223). }
function CommonJSFileMessage(const AModulePath: string): string;

implementation

uses
  Goccia.EngineFault,
  Goccia.FileExtensions,
  Goccia.FileUtils,
  Goccia.Modules.NodeResolution;

const
  ALIAS_SEGMENT_DELIMITER = '/';
  CURRENT_DIRECTORY_PREFIX = './';
  PARENT_DIRECTORY_PREFIX = '../';

function HasTrailingPathDelimiter(const APath: string): Boolean;
begin
  Result := (APath <> '') and (APath[Length(APath)] = PathDelim);
end;

function EnsureTrailingPathDelimiterIfNeeded(const APath: string;
  const ANeedsTrailingDelimiter: Boolean): string;
begin
  Result := APath;
  if ANeedsTrailingDelimiter and not HasTrailingPathDelimiter(Result) then
    Result := Result + PathDelim;
end;

function IsAbsolutePath(const APath: string): Boolean;
begin
  if Length(APath) = 0 then
    Exit(False);
  if APath[1] = '/' then
    Exit(True);
  if (Length(APath) >= 2) and (APath[2] = ':') then
    Exit(True);
  Result := Copy(APath, 1, 2) = '\\';
end;

function IsRelativeModuleSpecifier(const AModulePath: string): Boolean;
begin
  Result := (Copy(AModulePath, 1, Length(CURRENT_DIRECTORY_PREFIX)) =
      CURRENT_DIRECTORY_PREFIX) or
    (Copy(AModulePath, 1, Length(PARENT_DIRECTORY_PREFIX)) =
      PARENT_DIRECTORY_PREFIX);
end;

function IsURLLikeModuleSpecifier(const AModulePath: string): Boolean;
begin
  Result := IsAbsolutePath(AModulePath) or IsRelativeModuleSpecifier(AModulePath);
end;

{ An import map's path key is stored as a host path (LoadImportMap), which on
  Windows ends in a backslash. }
function IsPrefixAlias(const AAlias: string): Boolean;
begin
  Result := (AAlias <> '') and
    ((AAlias[Length(AAlias)] = ALIAS_SEGMENT_DELIMITER) or
     (HasTrailingPathDelimiter(AAlias) and IsURLLikeModuleSpecifier(AAlias)));
end;

constructor EModuleNotFound.CreateNotFound(const ASpecifier,
  AResolvedCandidatePath: string);
begin
  inherited CreateFmt(MODULE_NOT_FOUND_MESSAGE_FORMAT, [ASpecifier]);
  FResolvedCandidatePath := AResolvedCandidatePath;
end;

constructor EModuleNotFound.CreateWithCandidate(const AMessage,
  AResolvedCandidatePath: string);
begin
  inherited Create(AMessage);
  FResolvedCandidatePath := AResolvedCandidatePath;
end;

constructor EModuleIsCommonJS.CreateCommonJS(const APackageName,
  APackageRelativePath, AResolvedCandidatePath: string);
begin
  inherited CreateWithCandidate(Format(COMMONJS_MODULE_MESSAGE_FORMAT,
    [APackageName, APackageRelativePath]), AResolvedCandidatePath);
end;

constructor EModuleIsCommonJS.CreateCommonJSFile(const AModulePath,
  AResolvedCandidatePath: string);
begin
  inherited CreateWithCandidate(CommonJSFileMessage(AModulePath),
    AResolvedCandidatePath);
end;

function CommonJSFileMessage(const AModulePath: string): string;
begin
  Result := Format(COMMONJS_FILE_MESSAGE_FORMAT, [AModulePath]);
end;

constructor TModuleResolver.Create(const ABaseDirectory: string);
begin
  FAliases := TStringStringMap.Create;
  FAliasDirectories := TStringStringMap.Create;
  SetLength(FExtensions, 0);
  if ABaseDirectory <> '' then
    FBaseDirectory := IncludeTrailingPathDelimiter(ExpandHostFileName(ABaseDirectory))
  else
    FBaseDirectory := IncludeTrailingPathDelimiter(HostCurrentDirectory);
end;

destructor TModuleResolver.Destroy;
begin
  FAliasDirectories.Free;
  FAliases.Free;
  inherited;
end;

function TModuleResolver.IsProviderPackagePath(const APath: string): Boolean;
begin
  Result := False;
end;

procedure TModuleResolver.AddAlias(const APattern, AReplacement: string;
  const ADirectory: string);
begin
  FAliases.AddOrSetValue(APattern, AReplacement);
  if ADirectory <> '' then
    FAliasDirectories.AddOrSetValue(APattern,
      IncludeTrailingPathDelimiter(ExpandHostFileName(ADirectory)))
  else
    FAliasDirectories.Remove(APattern);
end;

function TModuleResolver.ApplyAlias(const AModulePath,
  AImportingFilePath: string): string;
begin
  Result := ApplyAliases(AModulePath, AImportingFilePath);
end;

function TModuleResolver.GetExtensions: TModuleResolverExtensionArray;
var
  I: Integer;
begin
  SetLength(Result, Length(FExtensions));
  for I := 0 to High(FExtensions) do
    Result[I] := FExtensions[I];
end;

function TModuleResolver.HasAlias(const AModulePath: string): Boolean;
var
  Pair: TStringStringMap.TKeyValuePair;
begin
  for Pair in FAliases do
    if AliasMatchesModulePath(Pair.Key, AModulePath, '') then
      Exit(True);
  Result := False;
end;

procedure TModuleResolver.SetExtensions(const AExtensions: array of string);
var
  I: Integer;
begin
  SetLength(FExtensions, Length(AExtensions));
  for I := 0 to High(AExtensions) do
    FExtensions[I] := AExtensions[I];
end;

function TModuleResolver.NormalizeSpecifierForMatching(const AModulePath,
  AImportingFilePath: string): string;
var
  BaseDirectory: string;
begin
  if IsAbsolutePath(AModulePath) then
    Result := ExpandHostFileName(AModulePath)
  else
  begin
    BaseDirectory := ExtractFilePath(AImportingFilePath);
    if BaseDirectory = '' then
      BaseDirectory := HostCurrentDirectory + PathDelim;
    Result := ExpandHostFileName(BaseDirectory + AModulePath);
  end;

  Result := EnsureTrailingPathDelimiterIfNeeded(Result, IsPrefixAlias(AModulePath));
end;

function TModuleResolver.AliasMatchesModulePath(const AAlias, AModulePath,
  AImportingFilePath: string): Boolean;
var
  MatchPath: string;
begin
  if AAlias = '' then
    Exit(False);

  if IsURLLikeModuleSpecifier(AAlias) and
    IsURLLikeModuleSpecifier(AModulePath) then
    MatchPath := NormalizeSpecifierForMatching(AModulePath, AImportingFilePath)
  else
    MatchPath := AModulePath;

  if IsPrefixAlias(AAlias) then
    Result := Copy(MatchPath, 1, Length(AAlias)) = AAlias
  else
    Result := MatchPath = AAlias;
end;

function TModuleResolver.ApplyAliases(const AModulePath,
  AImportingFilePath: string): string;
var
  Pair: TStringStringMap.TKeyValuePair;
  BestKey, BestValue, Directory, MatchPath, Replacement: string;
  Found: Boolean;
begin
  Result := AModulePath;
  Found := False;

  for Pair in FAliases do
  begin
    if AliasMatchesModulePath(Pair.Key, AModulePath, AImportingFilePath) then
    begin
      if (not Found) or (Length(Pair.Key) > Length(BestKey)) then
      begin
        BestKey := Pair.Key;
        BestValue := Pair.Value;
        Found := True;
      end;
    end;
  end;

  if Found then
  begin
    if IsURLLikeModuleSpecifier(BestKey) then
      MatchPath := NormalizeSpecifierForMatching(AModulePath, AImportingFilePath)
    else
      MatchPath := AModulePath;

    if IsPrefixAlias(BestKey) then
      Replacement := BestValue + Copy(MatchPath, Length(BestKey) + 1, MaxInt)
    else
      Replacement := BestValue;

    if IsExternalAliasTarget(Replacement) then
      Result := Replacement
    else if not IsAbsolutePath(Replacement) then
    begin
      if not FAliasDirectories.TryGetValue(BestKey, Directory) then
        Directory := FBaseDirectory;
      Result := Directory + Replacement;
    end
    else
      Result := Replacement;
  end;
end;

function TModuleResolver.ProbeHostFile(const APath: string): Boolean;
begin
  if Assigned(FProbeGuard) then
    FProbeGuard(APath);
  Result := CandidateExists(APath);
end;

procedure TModuleResolver.ResetCompanionResolution;
begin
  FLastCompanionSourcePath := '';
  FLastCompanionSourceExists := False;
  FLastCompanionPackageName := '';
end;

procedure TModuleResolver.ValidateCompanionSourcePath(const ASourcePath: string);
var
  Manifest: TGocciaPackageManifest;
begin
  if FLastCompanionPackageName = '' then
    Exit;
  if not LoadPackageManifest(FLastPackageDirectory, Manifest) then
    raise EModuleNotFound.CreateNotFound(FLastCompanionPackageName, ASourcePath);
  if IsCommonJSModuleFile(Manifest, ASourcePath) then
    raise EModuleIsCommonJS.CreateCommonJS(FLastCompanionPackageName,
      PackageRelativePath(FLastPackageDirectory, ASourcePath),
      ChangeFileExt(ASourcePath, EXT_GBC));
end;

function TModuleResolver.TryResolveFileCandidate(const APath: string;
  out AResolvedPath: string): Boolean;
var
  Companion: string;
  SourceExists: Boolean;
begin
  { Keep the source probe's read policy and provider pin filtering even when
    the artifact wins: package classification may inspect the source later. }
  SourceExists := ProbeHostFile(APath);
  if FPreferBytecodeCompanions and IsScriptExtension(ExtractFileExt(APath)) then
  begin
    Companion := ChangeFileExt(APath, EXT_GBC);
    if ProbeHostFile(Companion) then
    begin
      FLastCompanionSourcePath := APath;
      FLastCompanionSourceExists := SourceExists;
      AResolvedPath := Companion;
      Exit(True);
    end;
  end;
  Result := SourceExists;
  if Result then
    AResolvedPath := APath;
end;

function TModuleResolver.CandidateExists(const APath: string): Boolean;
begin
  Result := HostFileExists(APath);
end;

function TModuleResolver.IsExternalAliasTarget(
  const ATarget: string): Boolean;
begin
  Result := False;
end;

function TModuleResolver.ResolveExternalAliasTarget(const AModulePath,
  ATarget, AImportingFilePath: string): string;
begin
  raise EModuleNotFound.CreateNotFound(AModulePath, ATarget);
end;

procedure TModuleResolver.CheckPathCandidate(const AModulePath,
  AImportingFilePath, ACandidatePath: string);
begin
end;

procedure TModuleResolver.SetLastPackageDirectory(const APath: string);
begin
  FLastPackageDirectory := APath;
end;

procedure TModuleResolver.SetProbePackageDirectory(const APath: string);
begin
  FProbePackageDirectory := APath;
end;

function TModuleResolver.TryResolveWithExtensions(const ABasePath: string; out AResolvedPath: string): Boolean;
var
  I: Integer;
  TypeScriptCandidates: TFileExtensionArray;
begin
  if TryResolveFileCandidate(ABasePath, AResolvedPath) then
    Exit(True);

  TypeScriptCandidates := TypeScriptSourceCandidates(ABasePath);
  for I := 0 to High(TypeScriptCandidates) do
  begin
    if TryResolveFileCandidate(TypeScriptCandidates[I], AResolvedPath) then
      Exit(True);
  end;

  for I := 0 to High(FExtensions) do
  begin
    if TryResolveFileCandidate(ABasePath + FExtensions[I], AResolvedPath) then
      Exit(True);
  end;

  for I := 0 to High(FExtensions) do
  begin
    if TryResolveFileCandidate(ABasePath + PathDelim + 'index' + FExtensions[I],
       AResolvedPath) then
      Exit(True);
  end;

  Result := False;
end;

function TModuleResolver.TryResolveBareSpecifier(const AModulePath,
  AImportingFilePath: string; out AResolvedPath: string): Boolean;
var
  Ceiling: string;
  Manifest: TGocciaPackageManifest;
  ManifestPath, PackageDirectory, PackageName, StartDirectory: string;
  Subpath, Target, TargetCandidate: string;
begin
  AResolvedPath := '';
  if not Assigned(FNodeModulesGrant) then
    Exit(False);
  if not SplitBareSpecifier(AModulePath, PackageName, Subpath) then
    Exit(False);

  StartDirectory := ExtractFilePath(AImportingFilePath);
  if StartDirectory = '' then
    StartDirectory := FBaseDirectory;

  if not FNodeModulesGrant(AModulePath, StartDirectory, Ceiling) then
    Exit(False);

  if not FindPackageDirectory(StartDirectory, Ceiling, PackageName,
    PackageDirectory) then
    raise EModuleNameUnknown.CreateNotFound(AModulePath,
      IncludeTrailingPathDelimiter(ExpandHostFileName(StartDirectory)) +
        NODE_MODULES_DIRECTORY_NAME + PathDelim + PackageName);

  ManifestPath := IncludeTrailingPathDelimiter(PackageDirectory) +
    PACKAGE_MANIFEST_FILE_NAME;
  try
    if not LoadPackageManifest(PackageDirectory, Manifest) then
      raise EModuleNotFound.CreateNotFound(AModulePath, ManifestPath);
  except
    { A malformed manifest is a resolution failure like any other. Letting the
      JSON parser's own exception escape would bypass the loader's rewrapping
      and reach script as an uncatchable host error. }
    on EModuleNotFound do
      raise;
    on E: Exception do
    begin
      if IsEngineFault(E) or (E is EOutOfMemory) then
        raise;
      raise EModuleNotFound.CreateNotFound(AModulePath, ManifestPath);
    end;
  end;

  if not ResolvePackageSubpath(Manifest, Subpath, Target) then
    raise EModuleNotFound.CreateNotFound(AModulePath, PackageDirectory);

  TargetCandidate := ExpandHostFileName(
    IncludeTrailingPathDelimiter(PackageDirectory) +
    StringReplace(Target, SPECIFIER_SEGMENT_SEPARATOR, PathDelim,
      [rfReplaceAll]));
  if HostPathIsMalformed(TargetCandidate) then
    raise EModuleNotFound.CreateNotFound(AModulePath, '');
  { Containment is checked before the extension probe as well as after it, so a
    target that escaped the package is refused without the resolver stat-ing
    paths outside it. The segment validation in Goccia.Modules.NodeResolution
    rejects the specifiers and targets that are invalid on their face; this
    catches whatever any combination of them still normalized into, and is what
    makes the --allow-import=node_modules=<dir> ceiling a real boundary (ADR 0111). }
  if not IsPathInsideDirectory(TargetCandidate, PackageDirectory) then
    raise EModuleNotFound.CreateNotFound(AModulePath, TargetCandidate);

  FProbePackageDirectory := PackageDirectory;
  try
    if not TryResolveWithExtensions(TargetCandidate, AResolvedPath) then
      raise EModuleNotFound.CreateNotFound(AModulePath, TargetCandidate);
  finally
    FProbePackageDirectory := '';
  end;

  { The post-probe gate is the physical one. The candidate above is a name that
    may not exist yet, so only its spelling can be judged; by here a real file
    has been found, and a real file is what a symlinked child of the package
    would have escaped through. }
  if not IsPathPhysicallyInsideDirectory(AResolvedPath, PackageDirectory) then
    raise EModuleNotFound.CreateNotFound(AModulePath, AResolvedPath);

  { A source-free extensionless candidate may have been compiled from .mjs.
    The loader verifies its metadata before supplying the actual extension
    to ValidateCompanionSourcePath. }
  if FLastCompanionSourcePath <> '' then
    FLastCompanionPackageName := PackageName
  else if IsCommonJSModuleFile(Manifest, AResolvedPath) and
     not (Assigned(FReplacementTest) and FReplacementTest(AResolvedPath)) then
    raise EModuleIsCommonJS.CreateCommonJS(PackageName,
      PackageRelativePath(PackageDirectory, AResolvedPath), AResolvedPath);

  FLastPackageDirectory := PackageDirectory;
  Result := True;
end;

function TModuleResolver.TryAliasTarget(const AModulePath,
  AImportingFilePath: string; out ATarget: string;
  out AIsExternal: Boolean): Boolean;
begin
  AIsExternal := False;
  ATarget := ApplyAliases(AModulePath, AImportingFilePath);
  Result := ATarget <> AModulePath;
  if Result then
    AIsExternal := IsExternalAliasTarget(ATarget)
  else
    ATarget := '';
end;

function TModuleResolver.Resolve(const AModulePath, AImportingFilePath: string): string;
var
  AliasApplied, BaseDirectory, CandidatePath: string;
begin
  FLastPackageDirectory := '';
  ResetCompanionResolution;
  if HostPathIsMalformed(AModulePath) then
    raise EModuleNotFound.CreateNotFound(AModulePath, '');
  AliasApplied := ApplyAliases(AModulePath, AImportingFilePath);
  if HostPathIsMalformed(AliasApplied) then
    raise EModuleNotFound.CreateNotFound(AModulePath, '');

  if AliasApplied <> AModulePath then
  begin
    if IsExternalAliasTarget(AliasApplied) then
      Exit(ResolveExternalAliasTarget(AModulePath, AliasApplied,
        AImportingFilePath));
    CandidatePath := ExpandHostFileName(AliasApplied);
    if TryResolveWithExtensions(CandidatePath, Result) then
      Exit;
    raise EModuleNotFound.CreateNotFound(AModulePath, CandidatePath);
  end;

  if IsAbsolutePath(AModulePath) then
  begin
    CandidatePath := ExpandHostFileName(AModulePath);
    CheckPathCandidate(AModulePath, AImportingFilePath, CandidatePath);
    if TryResolveWithExtensions(CandidatePath, Result) then
      Exit;
    raise EModuleNotFound.CreateNotFound(AModulePath, CandidatePath);
  end;

  if (Copy(AModulePath, 1, 2) = './') or (Copy(AModulePath, 1, 3) = '../') then
  begin
    BaseDirectory := ExtractFilePath(AImportingFilePath);
    if BaseDirectory = '' then
      BaseDirectory := HostCurrentDirectory + PathDelim;

    CandidatePath := ExpandHostFileName(BaseDirectory + AModulePath);
    CheckPathCandidate(AModulePath, AImportingFilePath, CandidatePath);
    if TryResolveWithExtensions(CandidatePath, Result) then
      Exit;

    raise EModuleNotFound.CreateNotFound(AModulePath, CandidatePath);
  end;

  if TryResolveBareSpecifier(AModulePath, AImportingFilePath, Result) then
    Exit;

  raise EModuleNameUnknown.CreateFmt(BARE_SPECIFIER_MESSAGE_FORMAT,
    [AModulePath]);
end;

end.
