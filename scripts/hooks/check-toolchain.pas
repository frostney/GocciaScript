{ Warns when the fpc on PATH is another build than toolchain.lock pins: lwpt.toml can name only the version, 3.3.1, which
  every build of it answers. An earlier build can fail later, while compiling, or generate wrong code. lwpt.toml runs it
  before every build and test run.

    instantfpc scripts/hooks/check-toolchain.pas }

{$mode delphi}
{$H+}

uses
  Classes,
  Process,
  SysUtils;

const
  LOCK_NAME = 'toolchain.lock';
  IDENTITY_KEY = 'identity = ';

function PinnedIdentity: string;
var
  Lines: TStringList;
  I: Integer;
begin
  Result := '';
  Lines := TStringList.Create;
  try
    Lines.LoadFromFile(LOCK_NAME);
    for I := 0 to Lines.Count - 1 do
      if Copy(Lines[I], 1, Length(IDENTITY_KEY)) = IDENTITY_KEY then
        Exit(Trim(Copy(Lines[I], Length(IDENTITY_KEY) + 1, MaxInt)));
  finally
    Lines.Free;
  end;
end;

var
  Installed, Pinned: string;
begin
  Pinned := PinnedIdentity;
  if Pinned = '' then
    raise Exception.Create(LOCK_NAME + ' has no identity');
  if not RunCommand('fpc', ['-iW'], Installed, [poStderrToOutPut]) then
    Installed := 'unknown';
  Installed := Trim(Installed);
  if Installed <> Pinned then
    WriteLn(StdErr, 'warning: the fpc on PATH is ', Installed, '; ', LOCK_NAME, ' pins ', Pinned,
      '. Install it as docs/build-system.md, Prerequisites, says.');
end.
