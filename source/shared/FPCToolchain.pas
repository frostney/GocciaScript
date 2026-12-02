unit FPCToolchain;

{$I Shared.inc}

interface

const
  TOOLCHAIN_LOCK_FILE = 'toolchain.lock';

// The build a toolchain.lock pins, as `fpc -iW` prints it (3.3.1+11), read the
// way fpc-toolchain reads the file: its first `identity = ...` line, with a
// release tag (3.3.1-b11) taken as its build. '' when the file is missing or
// names no build.
function LockedIdentity(const ALockFile: string): string;

// fpc-toolchain's install root: $FPC_TOOLCHAIN_ROOT, else
// ~/.local/share/fpc-toolchains. '' on Windows, whose installs build.pas does
// not look up (select one with fpc-toolchain there).
function ToolchainRoot: string;

// The driver of build AIdentity in an fpc-toolchain root
// (ARoot/toolchains/AIdentity/bin/fpc), '' when that build is not installed.
function InstalledCompiler(const ARoot, AIdentity: string): string;

// The fpc a build in this checkout runs, chosen on the first call: the build
// ./toolchain.lock pins when fpc-toolchain has it installed, else the fpc on
// PATH. A driver started by its own path compiles with its own compilers and
// fpc.cfg, so the fpc on PATH does not matter then.
function FPCCompiler: string;

implementation

uses
  Classes,
  SysUtils;

var
  GCompiler: string = '';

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
      Build := LastDelimiter('-', Result);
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
  Result := GetEnvironmentVariable('FPC_TOOLCHAIN_ROOT');
  if (Result = '') and (GetEnvironmentVariable('HOME') <> '') then
    Result := IncludeTrailingPathDelimiter(GetEnvironmentVariable('HOME')) + '.local/share/fpc-toolchains';
  {$ELSE}
  Result := '';
  {$ENDIF}
end;

function InstalledCompiler(const ARoot, AIdentity: string): string;
begin
  Result := '';
  if (ARoot = '') or (AIdentity = '') then
    Exit;
  Result := IncludeTrailingPathDelimiter(ARoot) + 'toolchains' + PathDelim + AIdentity + PathDelim + 'bin' +
    PathDelim + 'fpc';
  if not FileExists(Result) then
    Result := '';
end;

function FPCCompiler: string;
begin
  if GCompiler = '' then
  begin
    GCompiler := InstalledCompiler(ToolchainRoot, LockedIdentity(TOOLCHAIN_LOCK_FILE));
    if GCompiler = '' then
      GCompiler := 'fpc';
  end;
  Result := GCompiler;
end;

end.
