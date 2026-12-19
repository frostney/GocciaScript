unit ChildProcess;

{$I Shared.inc}

{ FPC's TProcess on Unix forks and execs without closing the descriptors the
  child inherits, and the RTL opens files and TProcess creates pipes without
  close-on-exec (FD_CLOEXEC). Every such descriptor the parent has open at the
  fork, in any of its threads, stays open in the child until it exits;
  docs/contributing/tooling.md ("Starting a Child Process on Unix") describes
  what that breaks.

  TChildProcess closes every descriptor above standard error in the child,
  after TProcess has set up the child's standard input, output and error and
  before it execs the program: on Linux with one close_range(2) call, on
  macOS each descriptor the child lists itself as holding, and elsewhere one
  by one up to the descriptor limit. Between the fork and that close the
  child still holds them, so a lock can refuse the parent for that moment,
  but no longer for the child's lifetime. Using this unit also makes it the class that
  Process.RunCommand and its variants create (DefaultTProcess), so every
  process a program starts through them gets the same treatment. Windows
  needs nothing: TProcess there makes only the child's ends of its pipes
  inheritable, and the RTL opens files non-inheritable. }

interface

uses
  Classes,
  Process;

type
  {$IFDEF DARWIN}
  { struct proc_fdinfo (<sys/proc_info.h>): one open descriptor, as
    proc_pidinfo's PROC_PIDLISTFDS lists it }
  TProcFdInfo = record
    ProcFd: Int32;
    ProcFdType: UInt32;
  end;
  {$ENDIF}

  TChildProcess = class(TProcess)
  {$IFDEF UNIX}
  private
    FDescriptorsInUse: LongInt;
    {$IFDEF DARWIN}
    { room for the child's list of its open descriptors, made before the fork
      since the child may not allocate }
    FOpenDescriptors: array of TProcFdInfo;
    {$ENDIF}
    procedure CloseInheritedDescriptors(ASender: TObject);
  protected
    { Closes every descriptor from AFirst up without trying each number below
      the descriptor limit and returns True, or returns False where the system
      offers no way to, and the child then closes descriptors one by one. On
      Linux 5.9 and later, on the architectures whose system call number is
      known here, it is one close_range(2) call. On macOS the child lists the
      descriptors it holds (proc_pidinfo with PROC_PIDLISTFDS) and closes
      those. It runs in the forked child, so an override makes system calls
      only. }
    function CloseDescriptorsFrom(const AFirst: LongInt): Boolean; virtual;
  {$ENDIF}
  public
    constructor Create(AOwner: TComponent); override;
    {$IFDEF UNIX}
    { Starts the program with its executable, working directory, parameters
      and environment in the locale's code page, as the system takes them;
      their strings hold UTF-8, as all text the process keeps
      (docs/adr/0280-process-text-is-utf-8-in-every-locale.md). }
    procedure Execute; override;
    {$ENDIF}
  end;

implementation

{$IF DEFINED(LINUX) AND (DEFINED(CPUX86_64) OR DEFINED(CPUI386) OR DEFINED(CPUAARCH64))}
  {$DEFINE GOCCIA_CHILD_PROCESS_CLOSE_RANGE}
{$IFEND}

{$IFDEF UNIX}
uses
  BaseUnix,
  {$IFDEF GOCCIA_CHILD_PROCESS_CLOSE_RANGE}
  Syscall,
  {$ENDIF}
  SysUtils;

const
  FIRST_INHERITED_DESCRIPTOR = 3;
  // How far the one-by-one close goes, at least, when the descriptor limit is
  // unlimited or unknown, or the parent's descriptors could not be listed.
  UNBOUNDED_DESCRIPTOR_FALLBACK = 65536;
  // FDescriptorsInUse when the listing failed.
  DESCRIPTORS_UNLISTED = -1;
  { The directory naming each open descriptor of the reading process. Linux's
    /proc/self/fd and Darwin's /dev/fd name every one. FreeBSD's /dev/fd names
    only 0 to 2 unless fdescfs is mounted, and other systems' may name fewer,
    so there the listing only raises the bound the descriptor limit sets. }
  {$IFDEF LINUX}
  OPEN_DESCRIPTOR_DIRECTORY = '/proc/self/fd';
  {$ELSE}
  OPEN_DESCRIPTOR_DIRECTORY = '/dev/fd';
  {$ENDIF}

{$IFDEF DARWIN}
const
  PROC_PIDLISTFDS = 1;

{ libproc's wrapper of the proc_info system call: it fills ABuffer and returns
  the bytes filled, or 0 on failure, and allocates nothing }
function HostProcPidInfo(APid: cint; AFlavor: cint; AArgument: UInt64;
  ABuffer: Pointer; ABufferSize: cint): cint; cdecl;
  external 'c' name 'proc_pidinfo';
{$ENDIF}

{$IFDEF GOCCIA_CHILD_PROCESS_CLOSE_RANGE}
const
  // close_range(2). x86-64, i386 and AArch64 share the number; other ABIs,
  // such as MIPS, offset theirs and take the one-by-one close.
  SYSCALL_NR_CLOSE_RANGE = 436;
{$ENDIF}

{ One above the highest descriptor the process has open, or
  DESCRIPTORS_UNLISTED when its descriptors cannot be listed. The entries are
  read as names only: SysUtils.FindFirst would also look up each entry's
  metadata and skip one whose lookup fails. }
function DescriptorsInUseBound: LongInt;
var
  Directory: PDir;
  Entry: PDirent;
  Descriptor: LongInt;
begin
  Directory := FpOpendir(OPEN_DESCRIPTOR_DIRECTORY);
  if Directory = nil then
    Exit(DESCRIPTORS_UNLISTED);
  Result := 0;
  try
    // readdir returns nil at the end and on an error alike; only errno tells
    // them apart.
    repeat
      FpSetErrno(0);
      Entry := FpReaddir(Directory^);
      if Entry = nil then
        Break;
      Descriptor := StrToIntDef(string(PAnsiChar(@Entry^.d_name[0])), -1);
      if Descriptor >= Result then
        Result := Descriptor + 1;
    until False;
    if FpGetErrno <> 0 then
      Result := DESCRIPTORS_UNLISTED;
  finally
    FpClosedir(Directory^);
  end;
end;
{$ENDIF}

constructor TChildProcess.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  {$IFDEF UNIX}
  OnForkEvent := CloseInheritedDescriptors;
  {$ENDIF}
end;

{$IFDEF UNIX}
{ A descriptor opened before the soft descriptor limit was lowered can lie
  above the limit, so the one-by-one close goes up to the highest descriptor
  the parent has open as well. It is listed here, before the fork, since the
  child may not allocate. A descriptor another thread opens after the listing
  is below the limit in force when it was opened, which the child reads. }
{ AText, which holds UTF-8 as every AnsiString the process keeps, as the
  locale's bytes (a character the locale lacks becomes '?'). The result is
  labelled with the system code page again, so storing it in an AnsiString
  keeps those bytes, and TProcess hands them to the system as they are. }
function InLocaleBytes(const AText: AnsiString): AnsiString;
var
  Bytes: RawByteString;
begin
  Result := AText;
  if DefaultFileSystemCodePage = DefaultSystemCodePage then
    Exit;
  Bytes := AText;
  SetCodePage(Bytes, DefaultFileSystemCodePage, True);
  SetCodePage(Bytes, DefaultSystemCodePage, False);
  Result := Bytes;
end;

procedure ConvertToLocaleBytes(const AStrings: TStrings);
var
  I: Integer;
begin
  for I := 0 to AStrings.Count - 1 do
    AStrings[I] := InLocaleBytes(AStrings[I]);
end;

procedure TChildProcess.Execute;
var
  SavedExecutable, SavedDirectory: AnsiString;
  SavedParameters, SavedEnvironment: TStringList;
{$IFDEF DARWIN}
  Needed: cint;
{$ENDIF}
begin
  FDescriptorsInUse := DescriptorsInUseBound;
  {$IFDEF DARWIN}
  { without a buffer, the bytes for the size of the descriptor table plus 20
    entries: room for every descriptor open now. A table that grows past it
    before the fork fills the buffer, which the child takes as a list that may
    be cut short. }
  Needed := HostProcPidInfo(FpGetpid, PROC_PIDLISTFDS, 0, nil, 0);
  if Needed > 0 then
    SetLength(FOpenDescriptors, Needed div SizeOf(TProcFdInfo))
  else
    SetLength(FOpenDescriptors, 0);
  {$ENDIF}
  SavedExecutable := Executable;
  SavedDirectory := CurrentDirectory;
  SavedParameters := TStringList.Create;
  SavedEnvironment := TStringList.Create;
  try
    SavedParameters.Assign(Parameters);
    SavedEnvironment.Assign(Environment);
    Executable := InLocaleBytes(Executable);
    CurrentDirectory := InLocaleBytes(CurrentDirectory);
    ConvertToLocaleBytes(Parameters);
    ConvertToLocaleBytes(Environment);
    try
      inherited Execute;
    finally
      Executable := SavedExecutable;
      CurrentDirectory := SavedDirectory;
      Parameters.Assign(SavedParameters);
      Environment.Assign(SavedEnvironment);
    end;
  finally
    SavedEnvironment.Free;
    SavedParameters.Free;
  end;
end;

function TChildProcess.CloseDescriptorsFrom(const AFirst: LongInt): Boolean;
{$IFDEF DARWIN}
var
  Filled, Listed, I: cint;
{$ENDIF}
begin
  {$IF DEFINED(GOCCIA_CHILD_PROCESS_CLOSE_RANGE)}
  Result := Do_SysCall(SYSCALL_NR_CLOSE_RANGE, TSysParam(AFirst),
    TSysParam(High(Cardinal)), 0) = 0;
  {$ELSEIF DEFINED(DARWIN)}
  { a descriptor limit of 1,048,576, which Bun sets for the processes it
    starts, made the one-by-one close take half a second per child on an
    idle macOS runner and over two under load }
  Result := False;
  if Length(FOpenDescriptors) = 0 then
    Exit;
  Filled := HostProcPidInfo(FpGetpid, PROC_PIDLISTFDS, 0, @FOpenDescriptors[0],
    Length(FOpenDescriptors) * SizeOf(TProcFdInfo));
  Listed := Filled div SizeOf(TProcFdInfo);
  { a full buffer may have left descriptors out }
  if (Filled <= 0) or (Listed >= Length(FOpenDescriptors)) then
    Exit;
  for I := 0 to Listed - 1 do
    if FOpenDescriptors[I].ProcFd >= AFirst then
      FpClose(FOpenDescriptors[I].ProcFd);
  Result := True;
  {$ELSE}
  Result := False;
  {$IFEND}
end;

{ Runs in the forked child, so it makes system calls only: no allocation and
  no lock another thread of the parent may have held at the fork. }
procedure TChildProcess.CloseInheritedDescriptors(ASender: TObject);
var
  Limit: TRLimit;
  Last, Descriptor: cint;
begin
  if CloseDescriptorsFrom(FIRST_INHERITED_DESCRIPTOR) then
    Exit;
  // An unlimited soft limit (RLIM_INFINITY, all ones on Linux and 2^63 - 1 on
  // Darwin and the BSDs) is at least High(cint).
  if (FpGetRLimit(RLIMIT_NOFILE, @Limit) = 0) and
     (QWord(Limit.rlim_cur) < QWord(High(cint))) then
    Last := cint(Limit.rlim_cur) - 1
  else
    Last := UNBOUNDED_DESCRIPTOR_FALLBACK - 1;
  if (FDescriptorsInUse = DESCRIPTORS_UNLISTED) and
     (Last < UNBOUNDED_DESCRIPTOR_FALLBACK - 1) then
    Last := UNBOUNDED_DESCRIPTOR_FALLBACK - 1;
  if FDescriptorsInUse - 1 > Last then
    Last := FDescriptorsInUse - 1;
  for Descriptor := FIRST_INHERITED_DESCRIPTOR to Last do
    FpClose(Descriptor);
end;
{$ENDIF}

initialization
  DefaultTProcess := TChildProcess;

end.
