{ TestingPascalLibrary.FileSystem - temporary files, file-system code pages
  and awkward file names for test programs.

  Nothing here is needed to write a test. A program that uses none of it
  does not compile this unit. }

unit TestingPascalLibrary.FileSystem;

{$I Shared.inc}

interface

{ A new, empty directory under the system temporary directory. Its name is
  APrefix, the process id and a count of the names this process has tried, so
  no other running process can pick it. A random name is not enough:
  Randomize seeds from the clock in whole seconds on Linux and macOS, so
  processes started in the same second draw the same numbers, and
  GetTempFileName's Unix names (TMP00000.tmp, ...) are the first free one for
  every process. CreateDir claims the name, so a directory that a dead run
  with the same process id left behind is never used; the next name is. }
function CreateUniqueTempDir(const APrefix: string): string;

{ A path under the system temporary directory, named as CreateUniqueTempDir
  names a directory, that nothing is at yet. The caller creates the file and
  deletes it. }
function UniqueTempFileName(const APrefix: string): string;

{ Removes APath and everything below it. True when nothing is left at APath,
  also when nothing was there.

  A link is removed as a link and never followed, so its target keeps its
  content. On Unix the names below APath are read and removed as the bytes the
  system has them by, so a name that the locale's code page cannot spell goes
  too, and one that is no text at all. A directory whose owner lost read,
  write or search permission gets them back before it is listed. On Windows a
  read-only entry loses that attribute first.

  False when something is still at APath or cannot be shown to be gone. A path
  that is not absolute ('.', 'build'), that is a root ('/', 'C:\') or that
  has a '.' or '..' among its names ('<dir>/sub/..', '<link>/.') is never a
  test's temporary tree: nothing is removed and the answer is False. An empty
  path names nothing, so there the answer is True. }
function RemoveTempTree(const APath: string): Boolean;

type
  { The three RTL code pages, as UseProcessCodePage found them. }
  TProcessCodePages = record
    System, FileSystem, RTLFileSystem: TSystemCodePage;
  end;

{ Sets the file-system code pages to ACodePage, as a process started under
  such a locale has them, and returns the three code pages as they were. The
  system code page stays. A test sets them for its own duration and puts them
  back with RestoreProcessCodePages in a finally block. }
function UseProcessCodePage(
  const ACodePage: TSystemCodePage): TProcessCodePages;
procedure RestoreProcessCodePages(const ASaved: TProcessCodePages);

{$IFDEF UNIX}
{ Creates the file ADirectory/<ANameBytes> holding AContent, named by exactly
  those bytes whatever the locale's code page is. For a test that needs a name
  the code page cannot spell, or one that is not UTF-8. False when the system
  refuses the name, as macOS does for one that is not UTF-8, when something
  has that name already (a link is not followed), or when the content cannot
  be written. }
function CreateFileNamedByBytes(const ADirectory: string;
  const ANameBytes: array of Byte;
  const AContent: RawByteString = ''): Boolean;
{$ENDIF}

implementation

uses
  {$IFDEF UNIX}
  BaseUnix,
  {$ENDIF}
  SysUtils;

const
  UNIQUE_TEMP_ATTEMPTS = 100;

  NOTHING_AT_PATH = -1;
  { An entry that may be there and cannot be read. It is removed as a file is,
    and RemoveTempTree answers False while it cannot be shown to be gone. }
  UNREADABLE_ENTRY = 0;

type
  { The path as the system has it: bytes on Unix, UTF-16 on Windows. }
  {$IFDEF UNIX}
  THostPath = RawByteString;
  {$ELSE}
  THostPath = UnicodeString;
  {$ENDIF}

var
  UniqueTempNameCount: Integer = 0;

function NextUniqueTempName(const APrefix: string): string;
begin
  Result := IncludeTrailingPathDelimiter(GetTempDir(False)) + APrefix
    + IntToStr(GetProcessID) + '-'
    + IntToStr(InterLockedIncrement(UniqueTempNameCount));
end;

function UseProcessCodePage(
  const ACodePage: TSystemCodePage): TProcessCodePages;
begin
  Result.System := DefaultSystemCodePage;
  Result.FileSystem := DefaultFileSystemCodePage;
  Result.RTLFileSystem := DefaultRTLFileSystemCodePage;
  DefaultFileSystemCodePage := ACodePage;
  DefaultRTLFileSystemCodePage := ACodePage;
end;

procedure RestoreProcessCodePages(const ASaved: TProcessCodePages);
begin
  DefaultSystemCodePage := ASaved.System;
  DefaultFileSystemCodePage := ASaved.FileSystem;
  DefaultRTLFileSystemCodePage := ASaved.RTLFileSystem;
end;

{$IFDEF UNIX}
const
  { The first room RemoveDirectory makes for names; it doubles from there. }
  DIRECTORY_NAMES_INITIAL_CAPACITY = 16;

const
  ALREADY_EXISTS_ERROR = ESysEEXIST;

function HostPath(const APath: string): THostPath;
begin
  Result := ToSingleByteFileSystemEncodedFileName(APath);
end;

{ The attributes of the entry at APath itself, a link not followed.
  NOTHING_AT_PATH only when the system says that no such entry exists: after
  any other failure, such as a parent without search permission, the entry
  may exist. }
function EntryAttributes(const APath: THostPath): LongInt;
var
  Info: Stat;
begin
  if FpLstat(PAnsiChar(APath), @Info) <> 0 then
  begin
    if (FpGetErrno = ESysENOENT) or (FpGetErrno = ESysENOTDIR) then
      Exit(NOTHING_AT_PATH);
    Exit(UNREADABLE_ENTRY);
  end;
  {$WARN SYMBOL_PLATFORM OFF}
  if FpS_ISLNK(Info.st_mode) then Result := faSymLink
  {$WARN SYMBOL_PLATFORM ON}
  else if FpS_ISDIR(Info.st_mode) then Result := faDirectory
  else Result := 0;
end;

{ ADirectory, a separator and AName as one path of bytes. Joining them as
  strings would take the name through a code page. }
function ChildPath(const ADirectory: THostPath;
  const AName: PAnsiChar): THostPath;
var
  NameLength: SizeInt;
begin
  NameLength := StrLen(AName);
  SetLength(Result, Length(ADirectory) + 1 + NameLength);
  Move(ADirectory[1], Result[1], Length(ADirectory));
  Result[Length(ADirectory) + 1] := PathDelim;
  if NameLength > 0 then
    Move(AName^, Result[Length(ADirectory) + 2], NameLength);
end;

{ The names are read before any is removed, because removing entries while a
  directory is read may leave some out. }
procedure RemoveDirectory(const APath: THostPath);
var
  Children: array of THostPath;
  Count, i: Integer;
  Directory: PDir;
  Entry: PDirent;
  Name: PAnsiChar;
begin
  FpChmod(PAnsiChar(APath), S_IRWXU);
  Children := nil;
  Count := 0;
  Directory := FpOpendir(PAnsiChar(APath));
  if Directory <> nil then
  try
    repeat
      Entry := FpReaddir(Directory^);
      if Entry = nil then Break;
      Name := PAnsiChar(@Entry^.d_name[0]);
      if (StrComp(Name, '.') = 0) or (StrComp(Name, '..') = 0) then Continue;
      if Count = Length(Children) then
        SetLength(Children, Count * 2 + DIRECTORY_NAMES_INITIAL_CAPACITY);
      Children[Count] := ChildPath(APath, Name);
      Inc(Count);
    until False;
  finally
    FpClosedir(Directory^);
  end;
  for i := 0 to Count - 1 do
    if EntryAttributes(Children[i]) = faDirectory then
      RemoveDirectory(Children[i])
    else
      FpUnlink(PAnsiChar(Children[i]));
  FpRmdir(PAnsiChar(APath));
end;

procedure RemoveEntry(const APath: THostPath; const AAttributes: LongInt);
begin
  if AAttributes = faDirectory then RemoveDirectory(APath)
  else FpUnlink(PAnsiChar(APath));
end;

function CreateFileNamedByBytes(const ADirectory: string;
  const ANameBytes: array of Byte; const AContent: RawByteString): Boolean;
const
  OWNER_READ_WRITE_OTHERS_READ = &644;
var
  Directory, Path: THostPath;
  Handle: cint;
begin
  Directory := HostPath(IncludeTrailingPathDelimiter(ADirectory));
  SetLength(Path, Length(Directory) + Length(ANameBytes));
  Move(Directory[1], Path[1], Length(Directory));
  if Length(ANameBytes) > 0 then
    Move(ANameBytes[0], Path[Length(Directory) + 1], Length(ANameBytes));
  Handle := FpOpen(PAnsiChar(Path), O_WRONLY or O_CREAT or O_EXCL,
    OWNER_READ_WRITE_OTHERS_READ);
  if Handle < 0 then Exit(False);
  Result := (AContent = '')
    or (FpWrite(Handle, AContent[1], Length(AContent)) = Length(AContent));
  FpClose(Handle);
end;
{$ELSE}
const
  ALREADY_EXISTS_ERROR = 183;

function HostPath(const APath: string): THostPath;
begin
  Result := UnicodeString(APath);
end;

{ FileGetAttr reads a junction or a symbolic link itself, never its target,
  and gives FILE_ATTRIBUTE_REPARSE_POINT, which is faSymLink. }
function EntryAttributes(const APath: THostPath): LongInt;
const
  FILE_NOT_FOUND_ERROR = 2;
  PATH_NOT_FOUND_ERROR = 3;
var
  Error: Integer;
begin
  Result := FileGetAttr(APath);
  if Result <> -1 then Exit;
  Error := GetLastOSError;
  if (Error = FILE_NOT_FOUND_ERROR) or (Error = PATH_NOT_FOUND_ERROR) then
    Result := NOTHING_AT_PATH
  else
    Result := UNREADABLE_ENTRY;
end;

{$WARN SYMBOL_PLATFORM OFF}
procedure RemoveEntry(const APath: THostPath; const AAttributes: LongInt);
var
  Search: TUnicodeSearchRec;
  Writable: LongInt;
begin
  if (AAttributes and faSymLink) <> 0 then
  begin
    { RemoveDir removes a junction or a link to a directory and leaves its
      target. }
    if (AAttributes and faDirectory) <> 0 then RemoveDir(APath)
    else DeleteFile(APath);
    Exit;
  end;
  { Windows removes neither a file nor a directory that is read-only, which
    git makes every object file it writes. A link went above: setting its
    attributes could reach the target. }
  if (AAttributes and faReadOnly) <> 0 then
  begin
    Writable := AAttributes and not (faReadOnly or faDirectory);
    if Writable = 0 then Writable := faNormal;
    FileSetAttr(APath, Writable);
  end;
  if (AAttributes and faDirectory) = 0 then
  begin
    DeleteFile(APath);
    Exit;
  end;
  if FindFirst(IncludeTrailingPathDelimiter(APath) + '*',
    faAnyFile or faSymLink, Search) = 0 then
  try
    repeat
      if (Search.Name <> '.') and (Search.Name <> '..') then
        RemoveEntry(IncludeTrailingPathDelimiter(APath) + Search.Name,
          Search.Attr);
    until FindNext(Search) <> 0;
  finally
    FindClose(Search);
  end;
  RemoveDir(APath);
end;
{$WARN SYMBOL_PLATFORM ON}
{$ENDIF}

function UniqueTempFileName(const APrefix: string): string;
var
  Attempt: Integer;
begin
  for Attempt := 1 to UNIQUE_TEMP_ATTEMPTS do
  begin
    Result := NextUniqueTempName(APrefix);
    if EntryAttributes(HostPath(Result)) = NOTHING_AT_PATH then Exit;
  end;
  raise Exception.CreateFmt('Could not name a temp file %s... in %s: '
    + 'every name tried was taken', [APrefix, GetTempDir(False)]);
end;

function CreateUniqueTempDir(const APrefix: string): string;
var
  Attempt, Error: Integer;
begin
  for Attempt := 1 to UNIQUE_TEMP_ATTEMPTS do
  begin
    Result := NextUniqueTempName(APrefix);
    if CreateDir(Result) then Exit;
    { Only a taken name is worth another try, whatever has it. Anything else,
      such as a missing or read-only temporary directory, fails the same way
      every time. }
    Error := GetLastOSError;
    if Error <> ALREADY_EXISTS_ERROR then
      raise Exception.CreateFmt('Could not create the temp directory %s: %s',
        [Result, SysErrorMessage(Error)]);
  end;
  raise Exception.CreateFmt('Could not create a temp directory named %s... '
    + 'in %s: every name tried was taken', [APrefix, GetTempDir(False)]);
end;

{ On Unix a backslash is a character of a name. }
function IsPathSeparator(const AChar: Char): Boolean;
begin
  {$IFDEF UNIX}
  Result := AChar = PathDelim;
  {$ELSE}
  Result := AChar in AllowDirectorySeparators;
  {$ENDIF}
end;

{ Whether APath, which ends in no separator, is absolute and names something
  below a root. }
function IsBelowARoot(const APath: string): Boolean;
{$IFDEF UNIX}
begin
  Result := (Length(APath) > 1) and IsPathSeparator(APath[1]);
end;
{$ELSE}
var
  Drive: string;
begin
  { 'C:' or '\\server\share'; empty for a path relative to the working
    directory or to the current drive. }
  Drive := ExtractFileDrive(APath);
  Result := (Drive <> '') and (Length(APath) > Length(Drive) + 1)
    and IsPathSeparator(APath[Length(Drive) + 1]);
end;
{$ENDIF}

{ Whether AName stands for a directory or its parent. Windows drops the dots
  and spaces a name ends in, so '...' and '.. ' do so there too. }
function IsDotName(const AName: string): Boolean;
{$IFDEF UNIX}
begin
  Result := (AName = '.') or (AName = '..');
end;
{$ELSE}
var
  Last: Integer;
begin
  Last := Length(AName);
  while (Last > 0) and (AName[Last] in ['.', ' ']) do Dec(Last);
  Result := (AName <> '') and (Last = 0);
end;
{$ENDIF}

{ A path with a dot name can name a root ('/.'), another tree than its last
  name suggests ('<dir>/sub/..'), or what a link points at ('<link>/.'). }
function HasDotName(const APath: string): Boolean;
var
  i, NameStart: Integer;
begin
  Result := False;
  NameStart := 1;
  for i := 1 to Length(APath) + 1 do
    if (i > Length(APath)) or IsPathSeparator(APath[i]) then
    begin
      if IsDotName(Copy(APath, NameStart, i - NameStart)) then Exit(True);
      NameStart := i + 1;
    end;
end;

function RemoveTempTree(const APath: string): Boolean;
var
  Attributes: LongInt;
  Host: THostPath;
  Path: string;
begin
  if APath = '' then Exit(True);
  { Every trailing separator goes, so '//' is seen as the root it is. }
  Path := APath;
  while (Path <> '') and IsPathSeparator(Path[Length(Path)]) do
    SetLength(Path, Length(Path) - 1);
  if not IsBelowARoot(Path) or HasDotName(Path) then Exit(False);
  Host := HostPath(Path);
  Attributes := EntryAttributes(Host);
  if Attributes <> NOTHING_AT_PATH then RemoveEntry(Host, Attributes);
  Result := EntryAttributes(Host) = NOTHING_AT_PATH;
end;

end.
