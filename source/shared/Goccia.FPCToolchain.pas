unit Goccia.FPCToolchain;

{$I Goccia.inc}

interface

uses
  SysUtils;

const
  TOOLCHAIN_LOCK_FILE = 'toolchain.lock';

// The build a toolchain.lock pins, as `fpc -iW` prints it (3.3.1+11): its
// first `identity = ...` line, as fpc-toolchain reads it but trimmed, with a
// release tag (3.3.1-b11) taken as its build. '' when the file is missing or
// names no build.
function LockedIdentity(const ALockFile: string): string;

// fpc-toolchain's install root: $FPC_TOOLCHAIN_ROOT, else
// ~/.local/share/fpc-toolchains. '' on Windows, whose installs build.pas does
// not look up (select one with fpc-toolchain there).
function ToolchainRoot: string;

// The directory of build AIdentity in an fpc-toolchain root
// (ARoot/toolchains/AIdentity), '' when that build's driver is not installed.
function InstalledToolchain(const ARoot, AIdentity: string): string;

// The compiler a build in this checkout runs, chosen on the first call: the
// build ./toolchain.lock pins when fpc-toolchain has it installed, else the
// fpc on PATH. FPCCompiler is its driver; FPCArguments puts the options it
// always takes before AArguments. The pinned build's driver runs by its path
// with -n and only that build's fpc.cfg, as fpc-toolchain's own fpc-<version>
// front-end runs it, so neither PATH nor a ~/.fpc.cfg or ./fpc.cfg changes it.
function FPCCompiler: AnsiString;
function FPCArguments(const AArguments: array of AnsiString): TStringArray;

implementation

uses
  Classes,

  Goccia.ProcessEncoding,
  Goccia.StringIndex;

var
  GCompiler: AnsiString = '';
  GOptions: TStringArray;

function LockedIdentity(const ALockFile: string): string;
var
  Lines: TStringList;
  Line, Key: string;
  I, Equals, Build: Integer;
begin
  Result := '';
  if not FileExists(ALockFile) then
    Exit;
  Lines := TStringList.Create;
  try
    Lines.LoadFromFile(ALockFile);
    for I := 0 to Lines.Count - 1 do
    begin
      Line := Trim(Lines[I]);
      Equals := Pos('=', Line);
      if Equals = 0 then
        Continue;
      Key := Trim(Copy(Line, 1, Equals - 1));
      if Key <> 'identity' then
        Continue;
      Result := Trim(Copy(Line, Equals + 1, MaxInt));
      if (Length(Result) >= 2) and (Result[1] = '"') and (Result[Length(Result)] = '"') then
        Result := Copy(Result, 2, Length(Result) - 2);
      Build := LastCharIndex('-', Result);
      if (Build > 0) and (Copy(Result, Build + 1, 1) = 'b') and
          (StrToIntDef(Copy(Result, Build + 2, MaxInt), -1) >= 0) then
        Result := Copy(Result, 1, Build - 1) + '+' + Copy(Result, Build + 2, MaxInt);
      Exit;
    end;
  finally
    Lines.Free;
  end;
end;

function ToolchainRoot: string;
begin
  {$IFDEF UNIX}
  { paths: their bytes are read as UTF-8, as every file name is (EnvironmentHostPath, ADR 0340) }
  Result := EnvironmentHostPath('FPC_TOOLCHAIN_ROOT');
  if (Result = '') and (EnvironmentHostPath('HOME') <> '') then
    Result := IncludeTrailingPathDelimiter(EnvironmentHostPath('HOME')) + '.local/share/fpc-toolchains';
  {$ELSE}
  Result := '';
  {$ENDIF}
end;

function InstalledToolchain(const ARoot, AIdentity: string): string;
begin
  Result := '';
  if (ARoot = '') or (AIdentity = '') then
    Exit;
  Result := IncludeTrailingPathDelimiter(ARoot) + 'toolchains' + PathDelim + AIdentity;
  if not FileExists(Result + PathDelim + 'bin' + PathDelim + 'fpc') then
    Result := '';
end;

procedure ChooseCompiler;
var
  Tree: string;
begin
  Tree := InstalledToolchain(ToolchainRoot, LockedIdentity(TOOLCHAIN_LOCK_FILE));
  if Tree = '' then
  begin
    GCompiler := 'fpc';
    SetLength(GOptions, 0);
  end
  else
  begin
    GCompiler := AnsiString(Tree + PathDelim + 'bin' + PathDelim + 'fpc');
    SetLength(GOptions, 2);
    GOptions[0] := '-n';
    GOptions[1] := AnsiString('@' + Tree + PathDelim + 'etc' + PathDelim + 'fpc.cfg');
  end;
end;

function FPCCompiler: AnsiString;
begin
  if GCompiler = '' then
    ChooseCompiler;
  Result := GCompiler;
end;

function FPCArguments(const AArguments: array of AnsiString): TStringArray;
var
  I: Integer;
begin
  if GCompiler = '' then
    ChooseCompiler;
  SetLength(Result, Length(GOptions) + Length(AArguments));
  for I := 0 to High(GOptions) do
    Result[I] := GOptions[I];
  for I := 0 to High(AArguments) do
    Result[Length(GOptions) + I] := AArguments[I];
end;

end.
