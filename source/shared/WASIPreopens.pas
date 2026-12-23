unit WASIPreopens;

{ Gives the directories a WASI host preopens under a relative name an absolute one, as the program starts.

  FreePascal's WASI runtime keeps a preopened directory's name as the host spells it and takes the first one as the
  current directory. Under Wasmtime's `--dir .` that is `.`, so ExpandFileName answers `./app.js`, which code that
  asks for an absolute path does not take for a file's: a data file a script imports is then read as JavaScript
  (docs/webassembly.md#files-the-host-preopens, #3282).

  The names lie below WASI_WORKING_DIRECTORY: `.` is that directory, `data` a directory in it and `../lib` one beside
  it, so a relative path means what it does on the host. It is two levels deep, not `/`, because ExpandFileName does
  not normalize the first level of a path on WASI (#3281).

  The runtime has no call to rename a preopened directory, so this writes its tables (rtl/wasicommon/system.pp of the
  build toolchain.lock pins); scripts/check-wasm-modules.js fails when a toolchain's differ. FileUtils uses the unit,
  so the names are set before a program reads a path. }

{ objfpc, as FPC takes a variable's external name in no Delphi mode }
{$mode objfpc}{$H+}

{$IFNDEF WASI}
  {$FATAL WASIPreopens is for a WASI host only}
{$ENDIF}

interface

const
  WASI_WORKING_DIRECTORY = '/host/cwd';

implementation

uses
  SysUtils;

type
  PPreopenedDirectory = ^TPreopenedDirectory;
  { TPreopenedDir }
  TPreopenedDirectory = record
    Name: RawByteString;
    Drive: RawByteString;
    Descriptor: LongInt;
  end;

  PCurrentDirectory = ^TCurrentDirectory;
  { TCurrentDir: the current directory of a drive, 0 being the paths without one }
  TCurrentDirectory = record
    Name: RawByteString;
    Drive: RawByteString;
  end;

var
  PreopenedCount: LongInt; external name 'U_$SYSTEM_$$_PREOPENED_DIRS_COUNT';
  Preopened: PPreopenedDirectory; external name 'U_$SYSTEM_$$_PREOPENED_DIRS';
  DriveCount: LongInt; external name 'U_$SYSTEM_$$_DRIVES_COUNT';
  CurrentDirectories: PCurrentDirectory; external name 'U_$SYSTEM_$$_CURRENT_DIRS';

procedure MakeAbsolute(var AName: RawByteString);
begin
  if (AName <> '') and not (AName[1] in AllowDirectorySeparators) then
    AName := ExcludeTrailingPathDelimiter(ExpandFileName(WASI_WORKING_DIRECTORY + '/' + AName));
end;

procedure MakePreopensAbsolute;
var
  I: Integer;
begin
  for I := 0 to PreopenedCount - 1 do
    if Preopened[I].Drive = '' then
      MakeAbsolute(Preopened[I].Name);
  if DriveCount > 0 then
    MakeAbsolute(CurrentDirectories[0].Name);
end;

initialization
  MakePreopensAbsolute;

end.
