unit MemoryDetection;

{$I Shared.inc}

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

function CgroupPathFromProcContent(const AContent, AController: string): string;
var
  LineStart, LineEnd, FirstColon, SecondColon: Integer;
  Line, Controllers: string;
  Found: Boolean;

  function ListsController(const AList: string): Boolean;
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
      Found := ListsController(Controllers);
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

// Linux cgroup memory limit detection for container-aware defaults.
// Inside a container the host physical RAM is visible via sysconf, which
// overstates the memory actually available to the process.  Check cgroup
// v2 and v1 limits first and fall back to physical RAM when no valid
// cgroup limit is found.
{$IFDEF LINUX}
const
  PROC_SELF_CGROUP = '/proc/self/cgroup';
  CGROUP_V2_ROOT = '/sys/fs/cgroup';
  CGROUP_V2_MEMORY_FILE = 'memory.max';
  CGROUP_V1_ROOT = '/sys/fs/cgroup/memory';
  CGROUP_V1_MEMORY_FILE = 'memory.limit_in_bytes';
  CGROUP_UNLIMITED = 'max';

function TryReadCgroupMemoryLimit(const APath: string;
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
  AssignFile(F, APath);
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

function ReadProcSelfCgroup: string;
var
  F: TextFile;
  Line: string;
  Err: Integer;
begin
  Result := '';
  {$I-}
  AssignFile(F, PROC_SELF_CGROUP);
  Reset(F);
  if IOResult <> 0 then
    Exit;
  while not Eof(F) do
  begin
    ReadLn(F, Line);
    if IOResult <> 0 then
      Break;
    Result := Result + Line + #10;
  end;
  CloseFile(F);
  Err := IOResult;
  {$I+}
  if Err <> 0 then
    Result := '';
end;

// The smallest limit set on ACgroupPath or on a cgroup above it, read from
// ARoot (the cgroup file system's mount point for that hierarchy), or 0 when
// none is set or readable.
function SmallestCgroupLimit(const ARoot, ACgroupPath, AFileName: string): Int64;
var
  Path, Directory: string;
  Limit: Int64;
begin
  Result := 0;
  Path := ACgroupPath;
  while Path <> '' do
  begin
    if Path = '/' then
      Directory := ARoot
    else
      Directory := ARoot + Path;
    if TryReadCgroupMemoryLimit(Directory + '/' + AFileName, Limit) and
       ((Result = 0) or (Limit < Result)) then
      Result := Limit;
    Path := ParentCgroupPath(Path);
  end;
end;

procedure TakeSmaller(var ALimit: Int64; ACandidate: Int64);
begin
  if (ACandidate > 0) and ((ALimit = 0) or (ACandidate < ALimit)) then
    ALimit := ACandidate;
end;

// A process is limited by its own cgroup's memory.max and by each ancestor's,
// not by the root cgroup's file alone: /sys/fs/cgroup/memory.max is the
// process's limit only when the process sits in the root of its cgroup
// namespace, as in a container.  Read /proc/self/cgroup for the path, walk up
// from it, and keep the smallest limit; the namespace root's file is always
// one candidate.
function GetCgroupMemoryLimitBytes: Int64;
var
  Content, Path: string;
begin
  Result := 0;
  Content := ReadProcSelfCgroup;
  Path := CgroupPathFromProcContent(Content, '');
  if Path = '' then
    Path := '/';
  TakeSmaller(Result, SmallestCgroupLimit(CGROUP_V2_ROOT, Path, CGROUP_V2_MEMORY_FILE));
  Path := CgroupPathFromProcContent(Content, 'memory');
  if Path = '' then
    Path := '/';
  TakeSmaller(Result, SmallestCgroupLimit(CGROUP_V1_ROOT, Path, CGROUP_V1_MEMORY_FILE));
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
