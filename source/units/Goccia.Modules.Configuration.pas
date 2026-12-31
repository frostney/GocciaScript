unit Goccia.Modules.Configuration;

{$I Goccia.inc}

interface

uses
  Classes,

  Goccia.Modules.Resolver;

procedure ConfigureModuleResolver(const AResolver: TGocciaModuleResolver;
  const AEntryFileName, AExplicitImportMapPath: string;
  const AInlineAliases: TStrings;
  const AInlineAliasBaseDirectory: string = '');

{ Adds the alias AAlias ("key=value") to AResolver. A relative value names a
  path in ABaseDirectory, or without one in the resolver's base directory. }
procedure AddInlineAlias(const AResolver: TGocciaModuleResolver;
  const AAlias, ABaseDirectory: string);

implementation

uses
  SysUtils,

  Goccia.FileUtils;

type
  TModuleAliasPair = record
    Key: string;
    ValueText: string;
  end;

function ParseAliasPair(const AArg: string): TModuleAliasPair;
var
  SeparatorIndex: Integer;
begin
  SeparatorIndex := Pos('=', AArg);
  if SeparatorIndex <= 1 then
    raise Exception.Create('Invalid --alias argument. Use --alias key=value.');

  Result.Key := Copy(AArg, 1, SeparatorIndex - 1);
  Result.ValueText := Copy(AArg, SeparatorIndex + 1, MaxInt);
end;

function ResolveEntryBaseDirectory(const AFileName: string): string;
var
  ExpandedFileName: string;
begin
  if AFileName = '' then
    Exit(HostCurrentDirectory);

  ExpandedFileName := ExpandHostFileName(AFileName);
  if HostDirectoryExists(ExpandedFileName) then
    Exit(ExpandedFileName);

  if HostFileExists(ExpandedFileName) or (ExtractFilePath(AFileName) <> '') then
    Exit(ExtractFilePath(ExpandedFileName));

  Result := HostCurrentDirectory;
end;

procedure AddInlineAlias(const AResolver: TGocciaModuleResolver;
  const AAlias, ABaseDirectory: string);
var
  AliasPair: TModuleAliasPair;
begin
  AliasPair := ParseAliasPair(AAlias);
  AResolver.AddAlias(AliasPair.Key, AliasPair.ValueText, ABaseDirectory);
end;

procedure ConfigureModuleResolver(const AResolver: TGocciaModuleResolver;
  const AEntryFileName, AExplicitImportMapPath: string;
  const AInlineAliases: TStrings;
  const AInlineAliasBaseDirectory: string);
var
  I: Integer;
  ImportMapPath: string;
begin
  if not Assigned(AResolver) then
    Exit;

  if AExplicitImportMapPath <> '' then
    ImportMapPath := ExpandHostFileName(AExplicitImportMapPath)
  else
    ImportMapPath := TGocciaModuleResolver.DiscoverProjectConfig(
      ResolveEntryBaseDirectory(AEntryFileName));

  if ImportMapPath <> '' then
    AResolver.LoadImportMap(ImportMapPath);

  if not Assigned(AInlineAliases) then
    Exit;

  for I := 0 to AInlineAliases.Count - 1 do
    AddInlineAlias(AResolver, AInlineAliases[I], AInlineAliasBaseDirectory);
end;

end.
