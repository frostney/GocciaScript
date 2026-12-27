{ Writes build/generated/Goccia.Version.Generated.inc: the version from git, the commit and the build date that this
  repository's own builds carry. The compiler finds it before the committed include in source/generated, which a project
  that compiles the engine from source gets. lwpt.toml runs it before every build and test run.

    instantfpc scripts/hooks/version-include.pas }

{$mode delphi}
{$H+}

uses
  {$IFDEF MSWINDOWS}
  Windows,
  {$ENDIF}
  Classes,
  Process,
  SysUtils;

const
  INCLUDE_DIRECTORY = 'build/generated';
  INCLUDE_NAME = 'Goccia.Version.Generated.inc';
  { where builds before ADR 0355 wrote it: beside Goccia.Version.pas, so a checkout that still has one would bake that }
  FORMER_INCLUDE = 'source/units/' + INCLUDE_NAME;

{ SysUtils's ForceDirectories gives up at a parent that a hook beside this one has just made (#3035): every try that
  fails so ends one directory further down, and no path here is as deep as the tries. }
function MakeDirectories(const APath: string): Boolean;
const
  TRIES = 32;
var
  Attempt: Integer;
begin
  for Attempt := 1 to TRIES do
    if ForceDirectories(APath) then
      Exit(True);
  Result := False;
end;

{ Puts AFrom in the place of ATo in one step: a compiler of another build beside this one reads the old include or the new
  one. Windows' own rename refuses a name that is taken. }
function ReplaceFile(const AFrom, ATo: string): Boolean;
begin
  {$IFDEF MSWINDOWS}
  Result := MoveFileExA(PAnsiChar(AFrom), PAnsiChar(ATo), MOVEFILE_REPLACE_EXISTING);
  {$ELSE}
  Result := RenameFile(AFrom, ATo);
  {$ENDIF}
end;

function GitOutput(const AArguments: array of string): string;
begin
  if not RunCommand('git', AArguments, Result, []) then
    Result := '';
  Result := Trim(Result);
end;

{ A checkout at a release tag has that version, a later commit has it with -dev }
function ComputeVersion: string;
var
  DashPos: SizeInt;
begin
  Result := GitOutput(['describe', '--tags', '--always', '--match', '[0-9]*']);
  if Pos('.', Result) = 0 then
    Exit('0.0.0-dev');
  DashPos := Pos('-', Result);
  if DashPos > 0 then
    Result := Copy(Result, 1, DashPos - 1) + '-dev';
end;

{ GOCCIA_BUILD_DATE (yyyy-mm-dd) when it is set, else today. CI sets it once for a job that compiles the programs twice
  and compares them (#3027), so a run that crosses midnight does not get two dates. }
function ComputeBuildDate: string;
var
  Date: TDateTime;
begin
  Result := GetEnvironmentVariable('GOCCIA_BUILD_DATE');
  if Result = '' then
    Exit(FormatDateTime('yyyy-mm-dd', Now));
  if (Length(Result) <> 10) or (Result[5] <> '-') or (Result[8] <> '-')
     or not TryEncodeDate(StrToIntDef(Copy(Result, 1, 4), 0), StrToIntDef(Copy(Result, 6, 2), 0),
       StrToIntDef(Copy(Result, 9, 2), 0), Date) or (FormatDateTime('yyyy-mm-dd', Date) <> Result) then
  begin
    WriteLn(StdErr, 'GOCCIA_BUILD_DATE must be a date as yyyy-mm-dd, not ', Result);
    Halt(1);
  end;
end;

var
  Commit, IncludePath, StagedPath: string;
  Lines, Existing: TStringList;
begin
  if FileExists(FORMER_INCLUDE) and not DeleteFile(FORMER_INCLUDE) then
    raise Exception.Create('Cannot delete ' + FORMER_INCLUDE);
  Commit := GitOutput(['rev-parse', '--short', 'HEAD']);
  if (Commit = '') or (Pos(' ', Commit) > 0) then
    Commit := 'unknown';
  IncludePath := INCLUDE_DIRECTORY + '/' + INCLUDE_NAME;
  Lines := TStringList.Create;
  Existing := TStringList.Create;
  try
    Lines.LineBreak := #10;
    Lines.Add('// Written by scripts/hooks/version-include.pas; do not edit');
    Lines.Add('const');
    Lines.Add('  BAKED_VERSION = ''' + ComputeVersion + ''';');
    Lines.Add('  BAKED_COMMIT = ''' + Commit + ''';');
    Lines.Add('  BAKED_BUILD_DATE = ''' + ComputeBuildDate + ''';');
    { an unchanged include keeps its time, so no unit compiles again for it }
    if FileExists(IncludePath) then
      Existing.LoadFromFile(IncludePath);
    Existing.LineBreak := #10;
    if Existing.Text = Lines.Text then
      Exit;
    if not MakeDirectories(INCLUDE_DIRECTORY) then
      raise Exception.Create('Cannot create ' + INCLUDE_DIRECTORY);
    StagedPath := IncludePath + '.' + IntToStr(GetProcessID) + '.tmp';
    Lines.SaveToFile(StagedPath);
    if not ReplaceFile(StagedPath, IncludePath) then
      raise Exception.Create('Cannot write ' + IncludePath);
  finally
    Existing.Free;
    Lines.Free;
  end;
end.
