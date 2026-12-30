unit Goccia.ChildProcess;

{$I Goccia.inc}

{ FPC's TProcess on Unix forks and execs without closing the descriptors the
  child inherits, and the RTL opens files and TProcess creates pipes without
  close-on-exec (FD_CLOEXEC). Every such descriptor the parent has open at the
  fork, in any of its threads, stays open in the child until it exits;
  docs/contributing/tooling.md ("Starting a Child Process on Unix") describes
  what that breaks.

  TChildProcess closes every descriptor above standard error in the child,
  after TProcess has set up the child's standard input, output and error and
  before the program is exec'd: on Linux with one close_range(2) call, on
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

  {$IFDEF UNIX}
  TRawByteStringArray = array of RawByteString;
  {$ENDIF}

  TChildProcess = class(TProcess)
  {$IFDEF UNIX}
  private
    FDescriptorsInUse: LongInt;
    { What the child starts with, as bytes made before the fork since the
      child may not convert or allocate: the program's path, the
      directory to start in ('' for the parent's), and argv and envp, each
      ending with nil, pointing into FChildStrings. An envp of length 0 is the
      parent's environment. }
    FChildPath, FChildDirectory: RawByteString;
    { False for a program TProcess starts from ApplicationName or CommandLine,
      or in a new console, whose argv it makes itself; it then starts it }
    FStartsItself: Boolean;
    FChildStrings: array of RawByteString;
    FChildArgv, FChildEnvp: array of PAnsiChar;
    { True once InheritEnvironment has run: the child then gets
      FInheritedEnvironment, the entries of this process's environment it
      kept, as the bytes this process was given }
    FInheritsEnvironment: Boolean;
    FInheritedEnvironment: array of RawByteString;
    {$IFDEF DARWIN}
    { room for the child's list of its open descriptors, made before the fork
      since the child may not allocate }
    FOpenDescriptors: array of TProcFdInfo;
    {$ENDIF}
    procedure CloseInheritedDescriptors;
    procedure StartInChild(ASender: TObject);
    procedure PrepareChild(const AProgram: string);
    { True when Environment[AIndex] holds a path AddEnvironmentPath added }
    function PathEntry(const AIndex: Integer): Boolean;
    function EnvironmentEntryBytes(const AIndex: Integer): RawByteString;
    function KeptInheritedEntries(
      const AOwn: array of RawByteString): TRawByteStringArray;
    procedure ExecuteWithInheritedText;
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
    { InheritEnvironment with the entries AEntries lists, ending with nil,
      in place of this process's: a test gives it entries the process was
      not started with }
    procedure InheritEnvironmentFrom(const AEntries: PPAnsiChar;
      const ALeaveOut: array of string);
  {$ENDIF}
  public
    constructor Create(AOwner: TComponent); override;
    { Gives the child this process's environment, without the variables
      ALeaveOut names, and the entries Environment holds after it. On Linux
      and macOS an inherited entry keeps the bytes this process was given,
      in every locale, the C locale included: it is not read as text, so a
      value in another code page than the locale's, such as a path's UTF-8,
      reaches the child as it came. An entry Environment holds replaces the
      inherited one of its name. On Windows the entries are added to
      Environment as GetEnvironmentString reads them, a name compared without
      regard to case. }
    procedure InheritEnvironment(const ALeaveOut: array of string);
    { Adds AName=APath to Environment for a variable that holds a path, such
      as TMPDIR or GIT_INDEX_FILE. On Linux and macOS the child gets the path
      as its UTF-8, as it gets a parameter: a file name is UTF-8 in every
      locale, and a program reads such a variable so (EnvironmentHostPath,
      docs/adr/0340-a-file-name-is-utf-8-in-every-locale.md). Every other
      entry in Environment is text, which the child gets in the locale's
      code page. }
    procedure AddEnvironmentPath(const AName, APath: string);
    {$IFDEF UNIX}
    { Starts the program with its executable, working directory and
      parameters as UTF-8, as every file name and every path given on a
      command line is in every locale
      (docs/adr/0340-a-file-name-is-utf-8-in-every-locale.md), the
      environment's text in the locale's code page, as the system takes text
      (docs/adr/0280-process-text-is-utf-8-in-every-locale.md), a path added
      with AddEnvironmentPath as UTF-8, and an inherited entry as the bytes
      this process was given (InheritEnvironment). TProcess
      passes the parameters and environment as the bytes the strings hold,
      and converts the directory's and the program's names in the forked
      child, where a conversion can wait forever on a lock another thread of
      the parent held at the fork (TProcess's own comment on its directory
      says so). So the child changes directory and execs the program itself,
      from bytes made before the fork. }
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
  SysUtils,

  Goccia.ProcessEncoding;
{$ELSE}
uses
  SysUtils;
{$ENDIF}

{$IFDEF UNIX}
var
  { What Environment.Objects holds for an entry AddEnvironmentPath added:
    its address, which no object has }
  PathEntryMark: Byte;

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
  OnForkEvent := StartInChild;
  {$ENDIF}
end;

{$IFDEF UNIX}
{ AText, which holds UTF-8 as an AnsiString made from text does, as UTF-8
  bytes: a file name, or a parameter, which a program takes as the bytes of a
  path when it names one }
function UTF8Bytes(const AText: AnsiString): RawByteString;
begin
  Result := AText;
  SetCodePage(Result, CP_UTF8, True);
end;

{ The name of AEntry, a NAME=value entry's bytes: the bytes before its first
  '=' (all of them when it has none) }
function EntryName(const AEntry: RawByteString): RawByteString;
var
  I: Integer;
begin
  for I := 1 to Length(AEntry) do
    if AEntry[I] = '=' then
      Exit(Copy(AEntry, 1, I - 1));
  Result := AEntry;
end;

{ True when A and B hold the same bytes, whatever code page each is marked
  with }
function SameBytes(const A, B: RawByteString): Boolean;
begin
  Result := (Length(A) = Length(B)) and
    ((Length(A) = 0) or (CompareByte(A[1], B[1], Length(A)) = 0));
end;

function TChildProcess.PathEntry(const AIndex: Integer): Boolean;
begin
  Result := Environment.Objects[AIndex] = TObject(@PathEntryMark);
end;

procedure TChildProcess.InheritEnvironment(const ALeaveOut: array of string);
begin
  InheritEnvironmentFrom(envp, ALeaveOut);
end;

procedure TChildProcess.InheritEnvironmentFrom(const AEntries: PPAnsiChar;
  const ALeaveOut: array of string);
var
  Entry: PPAnsiChar;
  Bytes, Name: RawByteString;
  Count, Length_, J: Integer;
  LeftOut: Boolean;
begin
  FInheritsEnvironment := True;
  SetLength(FInheritedEnvironment, 0);
  Count := 0;
  Entry := AEntries;
  while (Entry <> nil) and (Entry^ <> nil) do
  begin
    Length_ := StrLen(Entry^);
    Bytes := '';
    SetLength(Bytes, Length_);
    if Length_ > 0 then
      Move(Entry^^, Bytes[1], Length_);
    Name := EntryName(Bytes);
    LeftOut := Length_ = 0;
    for J := Low(ALeaveOut) to High(ALeaveOut) do
      if SameBytes(Name, UTF8Bytes(ALeaveOut[J])) then
        LeftOut := True;
    if not LeftOut then
    begin
      if Count = Length(FInheritedEnvironment) then
        SetLength(FInheritedEnvironment, 2 * Count + 16);
      FInheritedEnvironment[Count] := Bytes;
      Inc(Count);
    end;
    Inc(Entry);
  end;
  SetLength(FInheritedEnvironment, Count);
end;

procedure TChildProcess.AddEnvironmentPath(const AName, APath: string);
begin
  Environment.AddObject(AName + '=' + APath, TObject(@PathEntryMark));
end;
{$ELSE}
procedure TChildProcess.InheritEnvironment(const ALeaveOut: array of string);
var
  Entry, Name: string;
  K, J: Integer;
  LeftOut: Boolean;
begin
  { GetEnvironmentString counts from 1: index 0 answers the first entry
    again and a loop to Count - 1 never reaches the last }
  for K := 1 to GetEnvironmentVariableCount do
  begin
    Entry := GetEnvironmentString(K);
    Name := Copy(Entry, 1, Pos('=', Entry) - 1);
    LeftOut := Entry = '';
    for J := Low(ALeaveOut) to High(ALeaveOut) do
      if SameText(Name, ALeaveOut[J]) then
        LeftOut := True;
    if not LeftOut then
      Environment.Add(Entry);
  end;
end;

procedure TChildProcess.AddEnvironmentPath(const AName, APath: string);
begin
  Environment.Add(AName + '=' + APath);
end;
{$ENDIF}

{$IFDEF UNIX}
{ The program to exec: Executable when it names a file, else the file of that
  name on PATH, as TProcess finds it; '' when there is none }
function ResolveExecutable(const AExecutable: string): string;
begin
  if FileExists(AExecutable) then
    Result := AExecutable
  else
    Result := ExeSearch(AExecutable, EnvironmentHostPath('PATH'));
end;

{ The bytes the child gets for Environment[AIndex]: a path's UTF-8, or text
  in the locale's code page }
function TChildProcess.EnvironmentEntryBytes(
  const AIndex: Integer): RawByteString;
begin
  if PathEntry(AIndex) then
    Result := UTF8Bytes(Environment[AIndex])
  else
    Result := LocaleBytesOfText(Environment[AIndex]);
end;

{ The inherited entries the child gets: those whose name no entry in
  Environment has, which AOwn holds as the child gets them }
function TChildProcess.KeptInheritedEntries(
  const AOwn: array of RawByteString): TRawByteStringArray;
var
  I, J, Count: Integer;
  Name: RawByteString;
  Replaced: Boolean;
begin
  SetLength(Result, Length(FInheritedEnvironment));
  Count := 0;
  for I := 0 to High(FInheritedEnvironment) do
  begin
    Name := EntryName(FInheritedEnvironment[I]);
    Replaced := False;
    for J := 0 to High(AOwn) do
      if SameBytes(Name, EntryName(AOwn[J])) then
        Replaced := True;
    if not Replaced then
    begin
      Result[Count] := FInheritedEnvironment[I];
      Inc(Count);
    end;
  end;
  SetLength(Result, Count);
end;

{ AProgram: the path the child execs }
procedure TChildProcess.PrepareChild(const AProgram: string);
var
  I, First, EntryCount: Integer;
  Own, Inherited_: TRawByteStringArray;
begin
  FChildPath := UTF8Bytes(AProgram);
  FChildDirectory := UTF8Bytes(CurrentDirectory);
  SetLength(Own, Environment.Count);
  for I := 0 to Environment.Count - 1 do
    Own[I] := EnvironmentEntryBytes(I);
  Inherited_ := KeptInheritedEntries(Own);
  EntryCount := Length(Inherited_) + Length(Own);
  First := 1 + Parameters.Count;
  SetLength(FChildStrings, First + EntryCount);
  FChildStrings[0] := UTF8Bytes(Executable);
  for I := 0 to Parameters.Count - 1 do
    FChildStrings[1 + I] := UTF8Bytes(Parameters[I]);
  for I := 0 to High(Inherited_) do
    FChildStrings[First + I] := Inherited_[I];
  for I := 0 to High(Own) do
    FChildStrings[First + Length(Inherited_) + I] := Own[I];
  SetLength(FChildArgv, Parameters.Count + 2);
  for I := 0 to Parameters.Count do
    FChildArgv[I] := PAnsiChar(FChildStrings[I]);
  FChildArgv[Parameters.Count + 1] := nil;
  if (EntryCount = 0) and not FInheritsEnvironment then
    SetLength(FChildEnvp, 0)
  else
  begin
    SetLength(FChildEnvp, EntryCount + 1);
    for I := 0 to EntryCount - 1 do
      FChildEnvp[I] := PAnsiChar(FChildStrings[First + I]);
    FChildEnvp[EntryCount] := nil;
  end;
end;

{ In the forked child, after TProcess has set up its standard input, output
  and error: system calls only, on bytes made before the fork. A directory it
  cannot change to, or a program it cannot exec, ends it with 127, as
  TProcess does. }
procedure TChildProcess.StartInChild(ASender: TObject);
var
  ChildEnvironment: PPAnsiChar;
begin
  if FStartsItself and (FChildDirectory <> '') and (FpChdir(PAnsiChar(FChildDirectory)) <> 0) then
    FpExit(127);
  CloseInheritedDescriptors;
  if not FStartsItself then
    Exit;
  if poRunSuspended in Options then
    FpKill(FpGetpid, SIGSTOP);
  if Length(FChildEnvp) = 0 then
    ChildEnvironment := envp
  else
    ChildEnvironment := @FChildEnvp[0];
  FpExecve(PAnsiChar(FChildPath), @FChildArgv[0], ChildEnvironment);
  FpExit(127);
end;

{ Runs TProcess's own start, which makes the child's environment from
  Environment's text, with the inherited entries it keeps put before
  Environment's own, as text, for the length of the start: a program started
  from ApplicationName or CommandLine, or in a new console, still gets the
  environment InheritEnvironment gave it, though not byte for byte. }
procedure TChildProcess.ExecuteWithInheritedText;
var
  Saved: TStringList;
  Own: TRawByteStringArray;
  Inherited_: TRawByteStringArray;
  I: Integer;
begin
  if not FInheritsEnvironment then
  begin
    inherited Execute;
    Exit;
  end;
  Saved := TStringList.Create;
  try
    Saved.Assign(Environment);
    SetLength(Own, Environment.Count);
    for I := 0 to Environment.Count - 1 do
      Own[I] := EnvironmentEntryBytes(I);
    Inherited_ := KeptInheritedEntries(Own);
    for I := High(Inherited_) downto 0 do
      Environment.Insert(0, TextFromLocaleBytes(Inherited_[I]));
    try
      inherited Execute;
    finally
      Environment.Assign(Saved);
    end;
  finally
    Saved.Free;
  end;
end;

{ A descriptor opened before the soft descriptor limit was lowered can lie
  above the limit, so the one-by-one close goes up to the highest descriptor
  the parent has open as well. It is listed here, before the fork, since the
  child may not allocate. A descriptor another thread opens after the listing
  is below the limit in force when it was opened, which the child reads. }
procedure TChildProcess.Execute;
var
  SavedExecutable, SavedDirectory, Resolved: AnsiString;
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
  { TProcess finds the program again by its name as text, so it gets the
    path found here; with none found it reports the program missing. With no
    directory it neither changes to one nor converts its name after the
    fork; the child does both from its bytes. }
  {$PUSH}{$WARN SYMBOL_DEPRECATED OFF}
  FStartsItself := (Executable <> '') and (ApplicationName = '') and
    (CommandLine = '') and not (poNewConsole in Options);
  {$POP}
  if not FStartsItself then
  begin
    ExecuteWithInheritedText;
    Exit;
  end;
  Resolved := ResolveExecutable(Executable);
  if Resolved <> '' then
    PrepareChild(Resolved)
  else
    PrepareChild(Executable);
  SavedExecutable := Executable;
  SavedDirectory := CurrentDirectory;
  try
    if Resolved <> '' then
      Executable := Resolved;
    CurrentDirectory := '';
    inherited Execute;
  finally
    Executable := SavedExecutable;
    CurrentDirectory := SavedDirectory;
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
procedure TChildProcess.CloseInheritedDescriptors;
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
