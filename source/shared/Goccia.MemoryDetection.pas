unit Goccia.MemoryDetection;

{$I Goccia.inc}

interface

// Returns the effective memory available to this process in bytes.
// On Linux, returns the smallest memory limit of the process's own cgroup and
// of each cgroup above it (a systemd scope or service, a container) when one
// is set; otherwise returns host physical RAM. Returns 0 on detection failure.
function GetAvailableMemoryBytes: Int64;

// The cgroup path that the content of /proc/<pid>/cgroup names for a
// controller: '' picks the cgroup v2 line (hierarchy 0, no controllers), a
// name such as 'memory' picks the cgroup v1 line that lists it. Returns ''
// when no line matches.
function CgroupPathFromProcContent(const AContent, AController: string): string;

// The cgroup that contains APath: '/a/b' gives '/a', '/a' gives '/', and '/'
// (the root) gives ''.
function ParentCgroupPath(const APath: string): string;

// The mount of a cgroup hierarchy in the content of /proc/<pid>/mountinfo that
// shows ACgroupPath: AFileSystem is 'cgroup2' for the v2 hierarchy or
// 'cgroup' with AController (such as 'memory') for a v1 one.  AMountRoot is
// the cgroup path that the mount shows as its top, AMountPoint where it is
// mounted, both with the table's octal escapes decoded.  Mounts that do not
// show ACgroupPath are skipped, and of those that do the one with the
// shortest root wins: it shows the most of the cgroup's ancestors.
function FindCgroupMount(const AMountInfo, AFileSystem, AController,
  ACgroupPath: string; out AMountRoot, AMountPoint: string): Boolean;

// The directory under a mount that holds ACgroupPath's control files, or ''
// when ACgroupPath lies outside what the mount shows.
function CgroupDirectory(const AMountRoot, AMountPoint,
  ACgroupPath: string): string;

type
  // Reads the limit a memory control file holds; TryReadLimit is False when
  // the file is missing, unreadable, unlimited ("max") or not a positive
  // number.
  TCgroupLimitReader = class
  public
    function TryReadLimit(const AFilePath: string;
      out ALimit: Int64): Boolean; virtual; abstract;
  end;

// The smallest limit set on ACgroupPath or on a cgroup above it that the
// mount shows, 0 when none is set.  AHierarchyFileName names, for cgroup v1,
// the file that says whether a cgroup charges its descendants (memory.use_hierarchy):
// an ancestor's limit counts only when that file holds 1.  Pass '' for v2,
// where every ancestor's limit applies.
function SmallestCgroupLimit(const AMountRoot, AMountPoint, ACgroupPath,
  AFileName, AHierarchyFileName: string;
  const AReader: TCgroupLimitReader): Int64;

implementation

{$IFDEF UNIX}
function libc_sysconf(Name: Integer): Int64; cdecl; external 'c' name 'sysconf';
{$ENDIF}

// Windows: GlobalMemoryStatusEx with MEMORYSTATUSEX is declared inline
// because the standard FPC 3.2.2 Windows unit only provides the older
// GlobalMemoryStatus/TMemoryStatus API. Microsoft documents that
// GlobalMemoryStatus caps dwTotalPhys at 2 GB on x86 systems with
// 2-4 GB of RAM. We use GlobalMemoryStatusEx which has 64-bit fields
// (DWORDLONG) that report correctly on all systems.
{$IFDEF MSWINDOWS}
type
  DWORDLONG = UInt64;
  TMemoryStatusEx = record
    dwLength: LongWord;
    dwMemoryLoad: LongWord;
    ullTotalPhys: DWORDLONG;
    ullAvailPhys: DWORDLONG;
    ullTotalPageFile: DWORDLONG;
    ullAvailPageFile: DWORDLONG;
    ullTotalVirtual: DWORDLONG;
    ullAvailVirtual: DWORDLONG;
    ullAvailExtendedVirtual: DWORDLONG;
  end;

function GlobalMemoryStatusEx(var ALpBuffer: TMemoryStatusEx): LongBool;
  stdcall; external 'kernel32.dll' name 'GlobalMemoryStatusEx';
{$ENDIF}

function GetPhysicalMemoryBytes: Int64;
{$IFDEF UNIX}
const
  {$IFDEF DARWIN}
  SC_PHYS_PAGES = 200;
  SC_PAGESIZE   = 29;
  {$ELSE}
  SC_PHYS_PAGES = 85;  { Linux }
  SC_PAGESIZE   = 30;
  {$ENDIF}
var
  Pages, PageSize: Int64;
{$ENDIF}
{$IFDEF MSWINDOWS}
var
  MemStatus: TMemoryStatusEx;
{$ENDIF}
begin
  {$IFDEF UNIX}
  Pages := libc_sysconf(SC_PHYS_PAGES);
  PageSize := libc_sysconf(SC_PAGESIZE);
  if (Pages > 0) and (PageSize > 0) then
    Result := Pages * PageSize
  else
    Result := 0;
  {$ENDIF}
  {$IFDEF MSWINDOWS}
  FillChar(MemStatus, SizeOf(MemStatus), 0);
  MemStatus.dwLength := SizeOf(MemStatus);
  if GlobalMemoryStatusEx(MemStatus) then
    Result := Int64(MemStatus.ullTotalPhys)
  else
    Result := 0;
  {$ENDIF}
end;

// True when the comma-separated AList names AController.
function ListsController(const AList, AController: string): Boolean;
var
  ItemStart, ItemEnd: Integer;
begin
  Result := False;
  ItemStart := 1;
  while ItemStart <= Length(AList) + 1 do
  begin
    ItemEnd := ItemStart;
    while (ItemEnd <= Length(AList)) and (AList[ItemEnd] <> ',') do
      Inc(ItemEnd);
    if Copy(AList, ItemStart, ItemEnd - ItemStart) = AController then
      Exit(True);
    ItemStart := ItemEnd + 1;
  end;
end;

// /proc/<pid>/mountinfo writes a space, tab, newline or backslash in a path as
// a backslash and three octal digits ("\040").
function DecodeMountEscapes(const AText: string): string;
var
  I: Integer;
  Value: Integer;
begin
  Result := '';
  I := 1;
  while I <= Length(AText) do
  begin
    if (AText[I] = '\') and (I + 3 <= Length(AText)) and
       (AText[I + 1] in ['0'..'3']) and (AText[I + 2] in ['0'..'7']) and
       (AText[I + 3] in ['0'..'7']) then
    begin
      Value := (Ord(AText[I + 1]) - 48) * 64 + (Ord(AText[I + 2]) - 48) * 8 +
        (Ord(AText[I + 3]) - 48);
      Result := Result + Chr(Value);
      Inc(I, 4);
    end
    else
    begin
      Result := Result + AText[I];
      Inc(I);
    end;
  end;
end;

function CgroupPathFromProcContent(const AContent, AController: string): string;
var
  LineStart, LineEnd, FirstColon, SecondColon: Integer;
  Line, Controllers: string;
  Found: Boolean;


begin
  Result := '';
  LineStart := 1;
  while LineStart <= Length(AContent) do
  begin
    LineEnd := LineStart;
    while (LineEnd <= Length(AContent)) and (AContent[LineEnd] <> #10) do
      Inc(LineEnd);
    Line := Copy(AContent, LineStart, LineEnd - LineStart);
    LineStart := LineEnd + 1;
    if (Length(Line) > 0) and (Line[Length(Line)] = #13) then
      SetLength(Line, Length(Line) - 1);
    // hierarchy-ID:controller-list:cgroup-path, and the path may hold colons
    FirstColon := Pos(':', Line);
    if FirstColon = 0 then
      Continue;
    SecondColon := FirstColon + Pos(':', Copy(Line, FirstColon + 1, MaxInt));
    if SecondColon = FirstColon then
      Continue;
    Controllers := Copy(Line, FirstColon + 1, SecondColon - FirstColon - 1);
    if AController = '' then
      Found := (Copy(Line, 1, FirstColon - 1) = '0') and (Controllers = '')
    else
      Found := ListsController(Controllers, AController);
    if Found then
      Exit(Copy(Line, SecondColon + 1, MaxInt));
  end;
end;

function ParentCgroupPath(const APath: string): string;
var
  Trimmed: string;
  I: Integer;
begin
  Trimmed := APath;
  while (Length(Trimmed) > 1) and (Trimmed[Length(Trimmed)] = '/') do
    SetLength(Trimmed, Length(Trimmed) - 1);
  if (Trimmed = '') or (Trimmed = '/') then
    Exit('');
  I := Length(Trimmed);
  while (I > 1) and (Trimmed[I] <> '/') do
    Dec(I);
  if I <= 1 then
    Result := '/'
  else
    Result := Copy(Trimmed, 1, I - 1);
end;

function FindCgroupMount(const AMountInfo, AFileSystem, AController,
  ACgroupPath: string; out AMountRoot, AMountPoint: string): Boolean;
var
  LineStart, LineEnd, Count, I, TokenStart, SeparatorIndex: Integer;
  Line, Root, Point: string;
  Tokens: array of string;
begin
  Result := False;
  AMountRoot := '';
  AMountPoint := '';
  LineStart := 1;
  while LineStart <= Length(AMountInfo) do
  begin
    LineEnd := LineStart;
    while (LineEnd <= Length(AMountInfo)) and (AMountInfo[LineEnd] <> #10) do
      Inc(LineEnd);
    Line := Copy(AMountInfo, LineStart, LineEnd - LineStart);
    LineStart := LineEnd + 1;
    // id parent major:minor root mount-point options [optional...] - type source super-options
    SetLength(Tokens, 0);
    Count := 0;
    TokenStart := 1;
    for I := 1 to Length(Line) + 1 do
      if (I > Length(Line)) or (Line[I] = ' ') then
      begin
        if I > TokenStart then
        begin
          SetLength(Tokens, Count + 1);
          Tokens[Count] := Copy(Line, TokenStart, I - TokenStart);
          Inc(Count);
        end;
        TokenStart := I + 1;
      end;
    SeparatorIndex := -1;
    for I := 6 to Count - 1 do
      if Tokens[I] = '-' then
      begin
        SeparatorIndex := I;
        Break;
      end;
    if (SeparatorIndex < 0) or (SeparatorIndex + 3 > Count - 1) then
      Continue;
    if Tokens[SeparatorIndex + 1] <> AFileSystem then
      Continue;
    if (AController <> '') and
       not ListsController(Tokens[SeparatorIndex + 3], AController) then
      Continue;
    Root := DecodeMountEscapes(Tokens[3]);
    Point := DecodeMountEscapes(Tokens[4]);
    // a mount that shows another part of the hierarchy cannot hold the limits
    if CgroupDirectory(Root, Point, ACgroupPath) = '' then
      Continue;
    if (not Result) or (Length(Root) < Length(AMountRoot)) then
    begin
      AMountRoot := Root;
      AMountPoint := Point;
      Result := True;
    end;
  end;
end;

function CgroupDirectory(const AMountRoot, AMountPoint,
  ACgroupPath: string): string;
var
  MountRoot, MountPoint, Relative: string;
begin
  MountRoot := AMountRoot;
  while (Length(MountRoot) > 0) and (MountRoot[Length(MountRoot)] = '/') do
    SetLength(MountRoot, Length(MountRoot) - 1);
  MountPoint := AMountPoint;
  while (Length(MountPoint) > 0) and (MountPoint[Length(MountPoint)] = '/') do
    SetLength(MountPoint, Length(MountPoint) - 1);
  if MountRoot = '' then
    Relative := ACgroupPath
  else if ACgroupPath = MountRoot then
    Relative := ''
  else if Copy(ACgroupPath, 1, Length(MountRoot) + 1) = MountRoot + '/' then
    Relative := Copy(ACgroupPath, Length(MountRoot) + 1, MaxInt)
  else
    Exit('');
  if Relative = '/' then
    Relative := '';
  Result := MountPoint + Relative;
end;

function SmallestCgroupLimit(const AMountRoot, AMountPoint, ACgroupPath,
  AFileName, AHierarchyFileName: string;
  const AReader: TCgroupLimitReader): Int64;
var
  Path, Directory: string;
  Limit, Charges: Int64;
begin
  Result := 0;
  Path := ACgroupPath;
  while Path <> '' do
  begin
    Directory := CgroupDirectory(AMountRoot, AMountPoint, Path);
    // above the top of what the mount shows, nothing more can be read
    if Directory = '' then
      Break;
    // an ancestor that does not charge its descendants does not limit them
    if (Path <> ACgroupPath) and (AHierarchyFileName <> '') and
       not AReader.TryReadLimit(Directory + '/' + AHierarchyFileName, Charges) then
      Limit := 0
    else if not AReader.TryReadLimit(Directory + '/' + AFileName, Limit) then
      Limit := 0;
    if (Limit > 0) and ((Result = 0) or (Limit < Result)) then
      Result := Limit;
    Path := ParentCgroupPath(Path);
  end;
end;

// Linux cgroup memory limit detection for container-aware defaults.
// Inside a container the host physical RAM is visible via sysconf, which
// overstates the memory actually available to the process.  Check cgroup
// v2 and v1 limits first and fall back to physical RAM when no valid
// cgroup limit is found.
{$IFDEF LINUX}
const
  PROC_SELF_CGROUP = '/proc/self/cgroup';
  PROC_SELF_MOUNTINFO = '/proc/self/mountinfo';
  CGROUP_V2_MOUNT_POINT = '/sys/fs/cgroup';
  CGROUP_V2_MEMORY_FILE = 'memory.max';
  CGROUP_V1_MOUNT_POINT = '/sys/fs/cgroup/memory';
  CGROUP_V1_MEMORY_FILE = 'memory.limit_in_bytes';
  CGROUP_V1_HIERARCHY_FILE = 'memory.use_hierarchy';
  CGROUP_UNLIMITED = 'max';

type
  TCgroupFileReader = class(TCgroupLimitReader)
  public
    function TryReadLimit(const AFilePath: string;
      out ALimit: Int64): Boolean; override;
  end;

function TCgroupFileReader.TryReadLimit(const AFilePath: string;
  out ALimit: Int64): Boolean;
var
  F: TextFile;
  Line: string;
  Code: Integer;
  Err: Integer;
begin
  Result := False;
  ALimit := 0;
  {$I-}
  AssignFile(F, AFilePath);
  Reset(F);
  if IOResult <> 0 then
    Exit;
  ReadLn(F, Line);
  Err := IOResult;
  CloseFile(F);
  Err := Err or IOResult;
  {$I+}
  if Err <> 0 then
    Exit;
  if (Line = '') or (Line = CGROUP_UNLIMITED) then
    Exit;
  Val(Line, ALimit, Code);
  if (Code <> 0) or (ALimit <= 0) then
  begin
    ALimit := 0;
    Exit;
  end;
  Result := True;
end;

function ReadWholeFile(const AFilePath: string): string;
var
  F: TextFile;
  Line: string;
  Err: Integer;
begin
  Result := '';
  {$I-}
  AssignFile(F, AFilePath);
  Reset(F);
  if IOResult <> 0 then
    Exit;
  Err := 0;
  while Err = 0 do
  begin
    // Eof can leave an error pending, which would make CloseFile skip closing
    if Eof(F) then
    begin
      Err := IOResult;
      Break;
    end;
    ReadLn(F, Line);
    Err := IOResult;
    if Err = 0 then
      Result := Result + Line + #10;
  end;
  CloseFile(F);
  Err := Err or IOResult;
  {$I+}
  if Err <> 0 then
    Result := '';
end;

procedure TakeSmaller(var ALimit: Int64; const ACandidate: Int64);
begin
  if (ACandidate > 0) and ((ALimit = 0) or (ACandidate < ALimit)) then
    ALimit := ACandidate;
end;

// The smallest limit on one hierarchy's path from the process's cgroup up to
// the top its mount shows.  The mount's own root and point come from
// /proc/self/mountinfo, so a mount that shows only a subtree (a container
// without its own cgroup namespace) is read at the right directory; where the
// mount cannot be found the usual place is assumed.
function HierarchyLimit(const AMountInfo, AProcCgroup, AFileSystem,
  AController, ADefaultMountPoint, AFileName, AHierarchyFileName: string): Int64;
var
  MountRoot, MountPoint, Path: string;
  Reader: TCgroupFileReader;
begin
  if AFileSystem = 'cgroup2' then
    Path := CgroupPathFromProcContent(AProcCgroup, '')
  else
    Path := CgroupPathFromProcContent(AProcCgroup, AController);
  if Path = '' then
    Path := '/';
  if not FindCgroupMount(AMountInfo, AFileSystem, AController, Path, MountRoot,
    MountPoint) then
  begin
    MountRoot := '/';
    MountPoint := ADefaultMountPoint;
  end;
  Reader := TCgroupFileReader.Create;
  try
    Result := SmallestCgroupLimit(MountRoot, MountPoint, Path, AFileName,
      AHierarchyFileName, Reader);
  finally
    Reader.Free;
  end;
end;

// A process is limited by its own cgroup's memory.max and by each ancestor's,
// not by the root cgroup's file alone: /sys/fs/cgroup/memory.max is the
// process's limit only when the process sits at the top of its mount.  Read
// /proc/self/cgroup for the path, walk up from it, and keep the smallest
// limit.
function GetCgroupMemoryLimitBytes: Int64;
var
  ProcCgroup, MountInfo: string;
begin
  Result := 0;
  ProcCgroup := ReadWholeFile(PROC_SELF_CGROUP);
  MountInfo := ReadWholeFile(PROC_SELF_MOUNTINFO);
  TakeSmaller(Result, HierarchyLimit(MountInfo, ProcCgroup, 'cgroup2', '',
    CGROUP_V2_MOUNT_POINT, CGROUP_V2_MEMORY_FILE, ''));
  TakeSmaller(Result, HierarchyLimit(MountInfo, ProcCgroup, 'cgroup', 'memory',
    CGROUP_V1_MOUNT_POINT, CGROUP_V1_MEMORY_FILE, CGROUP_V1_HIERARCHY_FILE));
end;
{$ENDIF}

function GetAvailableMemoryBytes: Int64;
{$IFDEF LINUX}
var
  Physical: Int64;
{$ENDIF}
begin
  {$IFDEF LINUX}
  Result := GetCgroupMemoryLimitBytes;
  if Result > 0 then
  begin
    // cgroup v1 reports "no limit" as a number near 2^63
    Physical := GetPhysicalMemoryBytes;
    if (Physical > 0) and (Result > Physical) then
      Result := Physical;
    Exit;
  end;
  {$ENDIF}
  Result := GetPhysicalMemoryBytes;
end;

end.
