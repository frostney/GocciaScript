unit Goccia.WASIPreopens;

{ Gives the directories a WASI host preopens under a relative name an absolute one, as the program starts.

  FreePascal's WASI runtime keeps a preopened directory's name as the host spells it and takes the first one as the
  current directory. Under Wasmtime's `--dir .` that is `.`, so ExpandFileName answers `./app.js`, which code that
  asks for an absolute path does not take for a file's: a data file a script imports is then read as JavaScript
  (docs/webassembly.md#files-the-host-preopens, #3282).

  The names lie below WASI_WORKING_DIRECTORY: `.` is that directory, `data` a directory in it and `../lib` one beside
  it, so a relative path means what it does on the host. It is two levels deep, not `/`, so that `..` and `../..` get
  names of their own; a name that climbs further gets that of `../..`, which is `/`.

  `data` is `/data` as well, as wasi-libc reads it: WasmEdge drops the leading `/` of a name before the module sees it,
  so a directory its user preopened as `/data` arrives as `data`. As the current directory it is `/data`, so a script
  given by a relative path imports the same module from `./x.js` as from `/data/x.js`.

  The runtime has no call to rename a preopened directory, so this writes its tables (rtl/wasicommon/system.pp of the
  build toolchain.lock pins); scripts/check-wasm-modules.js fails when a toolchain's differ. Goccia.FileUtils uses the unit,
  so the names are set before a program reads a path. }

{ objfpc, as FPC takes a variable's external name in no Delphi mode }
{$mode objfpc}{$H+}

{$IFNDEF WASI}
  {$FATAL Goccia.WASIPreopens is for a WASI host only}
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

function IsRelative(const AName: RawByteString): Boolean;
begin
  Result := (AName <> '') and not (AName[1] in AllowDirectorySeparators);
end;

{ `.`, `..` or a path from one of them }
function StartsWithDotSegment(const AName: RawByteString): Boolean;
var
  Segment: RawByteString;
begin
  Segment := Copy(AName, 1, Pos('/', AName + '/') - 1);
  Result := (Segment = '.') or (Segment = '..');
end;

function NameBelow(const ADirectory, AName: RawByteString): RawByteString;
begin
  Result := ExpandFileName(ADirectory + '/' + AName);
  { the runtime finds nothing below a directory without a name }
  if Result <> '/' then
    Result := ExcludeTrailingPathDelimiter(Result);
end;

function CurrentName(const AName: RawByteString): RawByteString;
begin
  if StartsWithDotSegment(AName) then
    Result := NameBelow(WASI_WORKING_DIRECTORY, AName)
  else
    Result := NameBelow('', AName);
end;

procedure AddPreopen(const AName: RawByteString; const ADescriptor: LongInt);
begin
  ReAllocMem(Preopened, (PreopenedCount + 1) * SizeOf(TPreopenedDirectory));
  FillChar(Preopened[PreopenedCount], SizeOf(TPreopenedDirectory), 0);
  Preopened[PreopenedCount].Name := AName;
  Preopened[PreopenedCount].Descriptor := ADescriptor;
  Inc(PreopenedCount);
end;

procedure MakePreopensAbsolute;
var
  I: Integer;
  Name: RawByteString;
begin
  for I := 0 to PreopenedCount - 1 do
  begin
    Name := Preopened[I].Name;
    if (Preopened[I].Drive <> '') or not IsRelative(Name) then
      Continue;
    Preopened[I].Name := NameBelow(WASI_WORKING_DIRECTORY, Name);
    if not StartsWithDotSegment(Name) then
      AddPreopen(NameBelow('', Name), Preopened[I].Descriptor);
  end;
  if (DriveCount > 0) and IsRelative(CurrentDirectories[0].Name) then
    CurrentDirectories[0].Name := CurrentName(CurrentDirectories[0].Name);
end;

initialization
  MakePreopensAbsolute;

end.
