unit Goccia.NativeStackBounds;

{$I Goccia.inc}
// On Windows the runtime library's StackBottom is below 0 for a thread whose stack is near the start of memory. The sum
// that wraps is the right one. Whether a stack holds a frame is asked with comparisons and not with a difference that
// wraps: a 32-bit target subtracts two NativeUInts as an Int64, which is then negative.
{$overflowchecks off}
{$IFDEF DARWIN}
  // For `external` after a variable, and only here does the compiler take it.
  {$MODESWITCH CVAR}
{$ENDIF}

interface

const
  // What a native stack keeps free for the error path once a check refuses to
  // go deeper (Goccia.StackLimit explains how the engine uses it).
  NATIVE_STACK_RESERVE = 256 * 1024;
  // What a pass over a syntax tree and the sandbox's shell keep free
  // (NativeStackWalkLimit).
  NATIVE_STACK_WALK_RESERVE = 64 * 1024;

type
  // What the system says of the stack that its caller runs on.
  TNativeStackKind = (
    // Nothing, and the runtime library knows no bounds either.
    nskNothingKnown,
    // It is the calling thread's own, whose bounds stay for as long as the thread lives.
    nskThread,
    // It is another one, such as a fiber's, or a coroutine's that the program made and that ends at memory that nobody
    // may touch.
    nskOther,
    // It is another one, and nothing tells where it ends. Its bounds are then those of the smallest stack.
    nskWithoutEnd);

  TNativeStack = record
    Kind: TNativeStackKind;
    // The stack's addresses, from Low to before High. Of a stack that is not the thread's own, High is a little above
    // the frame that asked, but on Windows: what lies further up can be other memory.
    Low, High: NativeUInt;
    // The lowest address that code can use. On Windows it is above Low by what the system keeps to report an overflow.
    Bottom: NativeUInt;
  end;

  // What the limits below hold for one engine, to put back after it ran on another stack.
  TNativeStackLimits = record
    Bottom, Size, Limit: NativeUInt;
    IsSmall, IsFound: Boolean;
  end;

const
  // The smallest stack that the engine's margins are made for.
  SMALLEST_NATIVE_STACK = 128 * 1024;

// The stack that the caller runs on. It asks the system each time, which on Linux reads the memory map.
function FindNativeStack: TNativeStack;
// Whether the caller runs on another stack than one FindNativeStack found on the calling thread. On Windows it asks the
// system for the running fiber's, which takes a few instructions; elsewhere it compares addresses.
function RunsOffNativeStack(const ALow, AHigh: NativeUInt): Boolean; {$IFNDEF MSWINDOWS}inline;{$ENDIF}
// The lowest address that code can use of the stack the caller runs on, and what there is from it: the system's bounds
// where it gives them, else the runtime library's. False when neither is known.
function TryGetThreadStackBounds(out ALow, ASize: NativeUInt): Boolean;
// The address of a local in a frame called from the caller's, which is where
// the native stack currently ends.
function NativeStackPosition: NativeUInt;
// The lowest native stack address code may reach: NATIVE_STACK_RESERVE above
// the bottom of the stack, or a quarter of the stack above it on a stack
// smaller than four reserves. 0 when the bounds of the stack cannot be found.
// Found once, for the stack that the thread runs on then (UseNativeStack).
function NativeStackLimit: NativeUInt;
// Whether that stack is a small one, whose NativeStackLimit
// keeps less than the full reserve, or less than the engine's full margin
// where an engine set it (SetNativeStackLimit).
function NativeStackIsSmall: Boolean;
// The lowest address a pass over a syntax tree, or the sandbox's shell, may
// reach. Neither check guards a script's calls, so they may use most of what
// NativeStackLimit keeps for those. They leave NATIVE_STACK_WALK_RESERVE, or
// an eighth of a stack smaller than eight of them, and what an exception
// takes. 0 when the bounds of the stack cannot be
// found, and where calls use a stack of the host's that the program cannot see.
function NativeStackWalkLimit: NativeUInt;
// Whether more than a quarter of that native stack is used.
function NativeStackQuarterUsed: Boolean;
// Finds the stack again when the limits above are for another one than the caller runs on, or for none.
procedure RefreshNativeStack;
// The limits above are AStack's from now on, for as long as the thread runs on it.
procedure UseNativeStack(const AStack: TNativeStack);
// The next question finds the stack again.
procedure ForgetNativeStack;
// Sets NativeStackLimit, for an engine that keeps its own
// floors on the stack (Goccia.Core's StackGuardReserve): the checks of the shared
// parser and pattern compiler (Goccia.NestingLimit) then refuse where that
// engine could no longer run what they produce.
procedure SetNativeStackLimit(const ALimit: NativeUInt; const AIsSmall: Boolean);
function NativeStackLimitsNow: TNativeStackLimits;
procedure RestoreNativeStackLimits(const ALimits: TNativeStackLimits);

implementation

uses
  {$IFDEF MSWINDOWS}Windows,{$ENDIF}
  {$IF DEFINED(LINUX) AND NOT DEFINED(LAKON)}BaseUnix, Syscall, UnixType,{$IFEND}
  Goccia.ThreadState;

const
  // What an exception takes of the stack where that is much: Windows puts the
  // processor's registers there, 18 KiB with those of AMX.
  EXCEPTION_STACK = {$IFDEF MSWINDOWS}24 * 1024{$ELSE}0{$ENDIF};

{$IFDEF FPC}{$OPTIMIZATION NOAUTOINLINE}{$ENDIF}
function NativeStackPosition: NativeUInt;
var
  Marker: Byte;
begin
  Result := NativeUInt(@Marker);
end;
{$IFDEF PRODUCTION}
  {$IFDEF FPC}
    {$OPTIMIZATION AUTOINLINE}
  {$ENDIF}
{$ENDIF}

const
  // How far above the asking frame a stack that is not the thread's own counts as the same one: less than what lies
  // between two stacks, where the upper one's guard is.
  FRAME_SLACK = 4096;

function NothingKnown: TNativeStack;
begin
  Result.Kind := nskNothingKnown;
  Result.Low := 0;
  Result.High := High(NativeUInt);
  Result.Bottom := 0;
end;

function KnownStack(const AKind: TNativeStackKind; const ALow, AHigh: NativeUInt): TNativeStack;
begin
  Result.Kind := AKind;
  Result.Low := ALow;
  Result.High := AHigh;
  Result.Bottom := ALow;
end;

// A stack that is not the thread's own, with the frame APosition. AHigh is where its memory ends at the latest.
function OtherStack(const ALow, APosition, AHigh: NativeUInt): TNativeStack;
begin
  Result := KnownStack(nskOther, ALow, AHigh);
  if AHigh - APosition > FRAME_SLACK then
    Result.High := APosition + FRAME_SLACK;
end;

function StackWithoutEnd(const APosition: NativeUInt): TNativeStack;
begin
  Result := KnownStack(nskWithoutEnd, APosition + FRAME_SLACK - SMALLEST_NATIVE_STACK, APosition + FRAME_SLACK);
end;

// FindSystemStack finds the stack that holds the frame APosition, as the
// operating system reserved it.
{$IF DEFINED(LAKON)}
function FindSystemStack(const APosition: NativeUInt): TNativeStack;
begin
  Result := NothingKnown;
end;
{$ELSEIF DEFINED(MSWINDOWS)}
const
  // What Windows keeps at the end of a stack besides the guarantee of its
  // thread or fiber (SetThreadStackGuarantee): the guard page that the
  // guarantee stands on, and the last page, which is never accessible. It
  // keeps SMALLEST_KEPT at least. Once a program is that close to the end, it
  // gets a stack overflow, however much of the guarantee is free.
  STACK_PAGE = 4096;
  SMALLEST_KEPT = 16 * 1024;

type
  TGetCurrentThreadStackLimits = procedure(out ALowLimit,
    AHighLimit: NativeUInt); stdcall;
  TSetThreadStackGuarantee = function(var ABytes: LongWord): LongBool; stdcall;

var
  // Windows 8 and later. Looked up rather than imported, so the program
  // still starts where it is missing and falls back to the count.
  GetCurrentThreadStackLimits: TGetCurrentThreadStackLimits;
  SetThreadStackGuarantee: TSetThreadStackGuarantee;

procedure LookUpStackFunctions;
var
  Kernel: HMODULE;
begin
  Kernel := GetModuleHandleW(PWideChar(WideString('kernel32.dll')));
  GetCurrentThreadStackLimits := TGetCurrentThreadStackLimits(GetProcAddress(Kernel,
    PAnsiChar('GetCurrentThreadStackLimits')));
  SetThreadStackGuarantee := TSetThreadStackGuarantee(GetProcAddress(Kernel, PAnsiChar('SetThreadStackGuarantee')));
end;

// The system answers for the fiber that runs. The runtime library recorded a
// frame near the top of the thread's own stack when the thread began.
function IsThreadsStack(const ALow, AHigh: NativeUInt): Boolean;
var
  Recorded: NativeUInt;
begin
  if StackBottom = nil then
    Exit(True);
  // (the bottom can be below 0, and the sum is right again)
  Recorded := NativeUInt(StackBottom) + StackLength;
  Result := (Recorded > ALow) and (Recorded <= AHigh);
end;

function FindSystemStack(const APosition: NativeUInt): TNativeStack;
var
  Low, High, Kept: NativeUInt;
  Guarantee: LongWord;
begin
  if not Assigned(GetCurrentThreadStackLimits) then
    Exit(NothingKnown);
  GetCurrentThreadStackLimits(Low, High);
  if (APosition < Low) or (APosition >= High) then
    Exit(StackWithoutEnd(APosition));
  Result := KnownStack(nskThread, Low, High);
  if not IsThreadsStack(Low, High) then
    Result.Kind := nskOther;
  // 0 asks for the guarantee and leaves it as it is.
  Guarantee := 0;
  if not Assigned(SetThreadStackGuarantee) or not SetThreadStackGuarantee(Guarantee) then
    Guarantee := 0;
  Kept := (NativeUInt(Guarantee) + STACK_PAGE - 1) div STACK_PAGE * STACK_PAGE + 2 * STACK_PAGE;
  if Kept < SMALLEST_KEPT then
    Kept := SMALLEST_KEPT;
  if Kept < High - Low then
    Result.Bottom := Low + Kept;
end;
{$ELSEIF DEFINED(DARWIN)}
const
  VM_REGION_BASIC_INFO_64 = 9;
  VM_REGION_EXTENDED_INFO = 13;
  VM_PROT_READ_WRITE = 3;
  // The tags that the system's malloc gives its memory, and the one among
  // them that is not malloc's (mach/vm_statistics.h).
  VM_MEMORY_MALLOC = 1;
  VM_MEMORY_MALLOC_PROB_GUARD = 13;
  VM_MEMORY_ANALYSIS_TOOL = 10;

type
  // The first fields of vm_region_basic_info_64 and vm_region_extended_info,
  // and room for the rest of either.
  TRegionInfo = record
    Protection: LongInt;
    TagOrMaximum: LongWord;
    Rest: array[0..15] of LongWord;
  end;

  TRegion = record
    Low, High: NativeUInt;
    Info: TRegionInfo;
  end;

var
  mach_task_self_: LongWord; external name '_mach_task_self_';

function pthread_self: Pointer; cdecl; external 'c' name 'pthread_self';
function Pthread_get_stackaddr_np(AThread: Pointer): Pointer; cdecl;
  external 'c' name 'pthread_get_stackaddr_np';
function Pthread_get_stacksize_np(AThread: Pointer): NativeUInt; cdecl;
  external 'c' name 'pthread_get_stacksize_np';
function mach_vm_region(ATask: LongWord; var AAddress, ASize: QWord;
  AFlavor: LongInt; out AInfo: TRegionInfo; var ACount: LongWord;
  out AObject: LongWord): LongInt; cdecl; external 'c' name 'mach_vm_region';

// The region of memory that holds AAddress.
function TryGetRegion(const AAddress: NativeUInt; const AFlavor: LongInt;
  out ARegion: TRegion): Boolean;
const
  // Both structures have nine words (their _COUNT in mach/vm_region.h).
  INFO_WORDS = 9;
var
  Start, Size: QWord;
  Count, Unused: LongWord;
begin
  Start := AAddress;
  Size := 0;
  Count := INFO_WORDS;
  Result := (mach_vm_region(mach_task_self_, Start, Size, AFlavor,
    ARegion.Info, Count, Unused) = 0) and (Start <= AAddress);
  ARegion.Low := Start;
  ARegion.High := Start + Size;
end;

function IsOfMalloc(const ATag: LongWord): Boolean;
begin
  Result := (ATag >= VM_MEMORY_MALLOC) and
    (ATag <= VM_MEMORY_MALLOC_PROB_GUARD) and (ATag <> VM_MEMORY_ANALYSIS_TOOL);
end;

function FindSystemStack(const APosition: NativeUInt): TNativeStack;
var
  Thread: Pointer;
  StackTop, StackSize: NativeUInt;
  Region, Below: TRegion;
begin
  Thread := pthread_self;
  // The address is the top of the stack.
  StackTop := NativeUInt(Pthread_get_stackaddr_np(Thread));
  StackSize := Pthread_get_stacksize_np(Thread);
  if (StackTop > StackSize) and (StackTop - APosition <= StackSize) then
    Exit(KnownStack(nskThread, StackTop - StackSize, StackTop));
  if not TryGetRegion(APosition, VM_REGION_EXTENDED_INFO, Region) or
     IsOfMalloc(Region.Info.TagOrMaximum) then
    Exit(StackWithoutEnd(APosition));
  // The system splits a mapping of more than 128 MiB into regions. One with
  // another tag is other memory, such as the stack of a thread.
  while TryGetRegion(Region.Low - 1, VM_REGION_BASIC_INFO_64, Below) do
  begin
    if Below.Info.Protection = 0 then
      Exit(OtherStack(Region.Low, APosition, Region.High));
    if (Below.Info.Protection and VM_PROT_READ_WRITE <> VM_PROT_READ_WRITE) or
       not TryGetRegion(Region.Low - 1, VM_REGION_EXTENDED_INFO, Below) or
       (Below.Info.TagOrMaximum <> Region.Info.TagOrMaximum) then
      Break;
    Region.Low := Below.Low;
  end;
  Result := StackWithoutEnd(APosition);
end;
{$ELSEIF DEFINED(LINUX)}
const
  // The kernel keeps a growing stack this far above the mapping below it
  // (stack_guard_gap, 256 pages by default).
  STACK_GUARD_GAP = 1024 * 1024;
  // glibc's malloc reserves this much for each heap of a thread other than the
  // main one, at a multiple of it, and makes the first part of it accessible.
  MALLOC_HEAP = 64 * 1024 * 1024;
  // The same number on every Linux architecture this project builds for.
  OPEN_CLOEXEC = $80000;

  MAPS_FILE = '/proc/self/maps';

type
  // The mapping of the program's memory that holds a frame.
  TMappedStack = record
    Low, High: NativeUInt;
    // Where the memory below ends. Only TryFindMappedStack finds it.
    PreviousEnd: NativeUInt;
    // The memory directly below is there to be touched by nobody.
    HasGuard: Boolean;
    // The kernel calls it the main thread's.
    IsMainStack: Boolean;
  end;

  TMapping = record
    Low, High: NativeUInt;
    CanReadAndWrite: Boolean;
    IsForNobody: Boolean;
    IsMainStack: Boolean;
  end;

// Reads the mapping of one line: "start-end rwxp offset device inode path".
function TryParseMapping(const ALine: PAnsiChar; const ALength: Integer; out AMapping: TMapping): Boolean;
var
  At: Integer;

  function Number: NativeUInt;
  begin
    Result := 0;
    while At < ALength do
    begin
      case ALine[At] of
        '0'..'9': Result := Result * 16 + NativeUInt(Ord(ALine[At]) - Ord('0'));
        'a'..'f': Result := Result * 16 + NativeUInt(Ord(ALine[At]) - Ord('a') + 10);
      else
        Break;
      end;
      Inc(At);
    end;
  end;

  procedure SkipWord;
  begin
    while (At < ALength) and (ALine[At] <> ' ') do
      Inc(At);
    while (At < ALength) and (ALine[At] = ' ') do
      Inc(At);
  end;

const
  MAIN_STACK: array[0..6] of AnsiChar = '[stack]';
  PERMISSION_LETTERS = 4;
var
  Permissions: PAnsiChar;
  IsOfFile: Boolean;
begin
  At := 0;
  AMapping.Low := Number;
  if (At >= ALength) or (ALine[At] <> '-') then
    Exit(False);
  Inc(At);
  AMapping.High := Number;
  if (AMapping.High <= AMapping.Low) or (ALength - At <= PERMISSION_LETTERS) or (ALine[At] <> ' ') then
    Exit(False);
  Permissions := ALine + At + 1;
  // The permissions, the offset and the device.
  Inc(At);
  SkipWord;
  SkipWord;
  SkipWord;
  // Zero digits only where no file is behind the mapping.
  IsOfFile := Number <> 0;
  SkipWord;
  AMapping.CanReadAndWrite := (Permissions[0] = 'r') and (Permissions[1] = 'w');
  AMapping.IsForNobody := (Permissions[0] = '-') and (Permissions[1] = '-') and (Permissions[2] = '-') and
    not IsOfFile;
  AMapping.IsMainStack := (ALength - At = Length(MAIN_STACK)) and
    (CompareByte(ALine[At], MAIN_STACK[0], Length(MAIN_STACK)) = 0);
  Result := True;
end;

// Finds the memory that holds APosition in /proc/self/maps, which lists the
// mappings from the lowest. False when it cannot be read or has none.
function TryFindMappedStack(const APosition: NativeUInt; out AStack: TMappedStack): Boolean;
var
  Buffer: array[0..8191] of AnsiChar;
  Handle, Filled, Start, Finish: Integer;
  Count: TSsize;
  Mapping, Before, Earlier: TMapping;
begin
  Result := False;
  AStack := Default(TMappedStack);
  Before := Default(TMapping);
  Earlier := Default(TMapping);
  Handle := FpOpen(PAnsiChar(MAPS_FILE), O_RDONLY or OPEN_CLOEXEC);
  if Handle < 0 then
    Exit;
  Filled := 0;
  repeat
    Count := FpRead(Handle, @Buffer[Filled], SizeOf(Buffer) - Filled);
    if Count > 0 then
      Inc(Filled, Count);
    Start := 0;
    while not Result do
    begin
      Finish := Start;
      while (Finish < Filled) and (Buffer[Finish] <> #10) do
        Inc(Finish);
      // The rest of the line is still to come.
      if Finish = Filled then
        Break;
      if TryParseMapping(@Buffer[Start], Finish - Start, Mapping) then
      begin
        if APosition < Mapping.High then
        begin
          if APosition < Mapping.Low then
          begin
            Count := 0;
            Break;
          end;
          AStack.Low := Mapping.Low;
          AStack.High := Mapping.High;
          AStack.PreviousEnd := Before.High;
          AStack.IsMainStack := Mapping.IsMainStack;
          // The rest of a heap below is no guard of the memory above it, which
          // is the next heap.
          AStack.HasGuard := (Before.High = Mapping.Low) and Before.IsForNobody and
            not (Earlier.CanReadAndWrite and (Earlier.High = Before.Low) and (Earlier.Low mod MALLOC_HEAP = 0) and
            (Mapping.Low - Earlier.Low = MALLOC_HEAP));
          Result := True;
          Break;
        end;
        Earlier := Before;
        Before := Mapping;
      end;
      Start := Finish + 1;
    end;
    Dec(Filled, Start);
    if Filled > 0 then
      Move(Buffer[Start], Buffer[0], Filled);
    // (a line that fills the buffer leaves no room to read more: Count is 0)
  until Result or (Count <= 0);
  FpClose(Handle);
end;

type
  // struct procmap_query (linux/fs.h).
  TMapQuery = record
    Size, Flags, Address: QWord;
    Low, High, Permissions, PageSize, Offset, Inode: QWord;
    DeviceMajor, DeviceMinor, NameSize, BuildIdSize: LongWord;
    Name, BuildId: QWord;
  end;

// The same without TMappedStack.PreviousEnd, from a kernel that answers for one address (PROCMAP_QUERY, Linux 6.11 and
// later). The list is longer the more memory a program maps, and a program can call from a coroutine often. False when
// the kernel does not answer.
function TryQueryMappedStack(const APosition: NativeUInt; out AStack: TMappedStack): Boolean;
const
  // _IOWR('f', 17, struct procmap_query)
  PROCMAP_QUERY = $C0686611;
  PERMISSION_READ = 1;
  PERMISSION_WRITE = 2;
  PERMISSION_ANY = 7;
  READ_WRITE = PERMISSION_READ or PERMISSION_WRITE;
  MAIN_STACK = '[stack]';
var
  Handle: cint;
  Query: TMapQuery;
  Name: array[0..255] of AnsiChar;

  // The mapping that holds AAddress.
  function TryQuery(const AAddress: NativeUInt; const AWithName: Boolean): Boolean;
  begin
    Query := Default(TMapQuery);
    Query.Size := SizeOf(Query);
    Query.Address := AAddress;
    if AWithName then
    begin
      Name[0] := #0;
      Query.Name := QWord(NativeUInt(@Name));
      Query.NameSize := SizeOf(Name);
    end;
    Result := FpIOCtl(Handle, TIOCtlRequest(PROCMAP_QUERY), @Query) = 0;
  end;

begin
  AStack := Default(TMappedStack);
  Handle := FpOpen(PAnsiChar(MAPS_FILE), O_RDONLY or OPEN_CLOEXEC);
  if Handle < 0 then
    Exit(False);
  Result := TryQuery(APosition, True);
  if Result then
  begin
    AStack.IsMainStack := (Query.NameSize = Length(MAIN_STACK) + 1) and
      (CompareByte(Name[0], PAnsiChar(MAIN_STACK)^, Length(MAIN_STACK)) = 0);
    AStack.Low := Query.Low;
    AStack.High := Query.High;
    AStack.HasGuard := TryQuery(AStack.Low - 1, False) and (Query.Permissions and PERMISSION_ANY = 0) and
      (Query.Inode = 0);
    // As in TryFindMappedStack, the rest of a heap below is no guard.
    if AStack.HasGuard and (AStack.Low mod MALLOC_HEAP = 0) and TryQuery(Query.Low - 1, False) and
       (Query.Permissions and READ_WRITE = READ_WRITE) and (Query.Low = AStack.Low - MALLOC_HEAP) then
      AStack.HasGuard := False;
  end;
  FpClose(Handle);
end;

// The main thread's id is the process id. Asked through the system call, so
// that it does not depend on the thread manager.
function IsMainThread: Boolean;
begin
  Result := Do_SysCall(syscall_nr_gettid) = TSysResult(FpGetPid);
end;

// glibc 2.34 and later define these in libc; earlier versions, such as the
// ones the Linux release builds link against, only in libpthread. Naming libpthread
// links it in either case, as the cthreads unit does.
type
  PPthreadAttr = ^pthread_attr_t;

function pthread_self: pthread_t; cdecl; external 'pthread'
  name 'pthread_self';
function pthread_getattr_np(AThread: pthread_t;
  AAttr: PPthreadAttr): cint; cdecl; external 'pthread'
  name 'pthread_getattr_np';
function pthread_attr_getstack(AAttr: PPthreadAttr; AStackAddr: PPointer;
  AStackSize: psize_t): cint; cdecl; external 'pthread'
  name 'pthread_attr_getstack';
function Pthread_attr_destroy(AAttr: PPthreadAttr): cint; cdecl;
  external 'pthread' name 'pthread_attr_destroy';

// Asks the thread library for the stack it gave the calling thread, which is
// right when it holds APosition. For a
// thread it created, glibc answers from its own record of the stack and
// leaves the guard pages out: the lowest address is the first one above the
// guard, and the size runs from there to the top, where the thread's static
// TLS and its descriptor take the first bytes. For the main thread it reads
// /proc/self/maps and RLIMIT_STACK itself.
function TryGetThreadLibraryStack(const APosition: NativeUInt; out ALow, AHigh: NativeUInt): Boolean;
var
  Attr: pthread_attr_t;
  StackAddr: Pointer;
  StackSize: size_t;
begin
  ALow := 0;
  AHigh := 0;
  Result := False;
  if pthread_getattr_np(pthread_self, @Attr) <> 0 then
    Exit;
  if (pthread_attr_getstack(@Attr, @StackAddr, @StackSize) = 0) and
     (StackSize > 0) then
  begin
    ALow := NativeUInt(StackAddr);
    AHigh := ALow + NativeUInt(StackSize);
    Result := (APosition > ALow) and (APosition < AHigh);
  end;
  Pthread_attr_destroy(@Attr);
end;

// The main thread's stack grows down to RLIMIT_STACK below its top, but not
// into the guard gap above the mapping beneath it.
function TryGetMainStack(const AMapped: TMappedStack; out ALow, AHigh: NativeUInt): Boolean;
var
  Limits: TRLimit;
  Size: NativeUInt;
begin
  ALow := 0;
  AHigh := AMapped.High;
  if (FpGetRLimit(RLIMIT_STACK, @Limits) = 0) and
     (Limits.rlim_cur <> High(rlim_t)) then
    Size := NativeUInt(Limits.rlim_cur)
  else
    Size := StackLength;
  if AHigh - AMapped.PreviousEnd < Size + STACK_GUARD_GAP then
  begin
    if AHigh - AMapped.PreviousEnd <= STACK_GUARD_GAP then
      Exit(False);
    Size := AHigh - AMapped.PreviousEnd - STACK_GUARD_GAP;
  end;
  Result := (Size > 0) and (Size <= AHigh);
  ALow := AHigh - Size;
end;

function getauxval(AType: PtrUInt): PtrUInt; cdecl; external 'c' name 'getauxval';

// The main thread's stack where /proc/self/maps cannot be read. The kernel puts the program's file name at its top, with
// one word above it. False when the kernel does not tell where the name is.
function TryGetUnlistedMainStack(out ALow, AHigh: NativeUInt): Boolean;
const
  AT_PAGESZ = 6;
  AT_EXECFN = 31;
  // The kernel leaves at least 128 MiB between the top of the stack and the mappings below it, whatever the limit is.
  MOST = 120 * 1024 * 1024;
  // Without a limit, as much as the usual one.
  USUAL = 8 * 1024 * 1024;
var
  Limits: TRLimit;
  Name, Page, Size: NativeUInt;
begin
  ALow := 0;
  AHigh := 0;
  Name := getauxval(AT_EXECFN);
  Page := getauxval(AT_PAGESZ);
  if (Name = 0) or (Page = 0) then
    Exit(False);
  AHigh := (Name + NativeUInt(StrLen(PAnsiChar(Name))) + 1 + SizeOf(Pointer) + Page - 1) div Page * Page;
  Size := USUAL;
  if (FpGetRLimit(RLIMIT_STACK, @Limits) = 0) and (Limits.rlim_cur <> High(rlim_t)) then
    if Limits.rlim_cur < MOST then
      Size := NativeUInt(Limits.rlim_cur)
    else
      Size := MOST;
  ALow := AHigh - Size;
  Result := True;
end;

// Another thread's bounds come from the thread library, which knows the
// stack it gave the thread, and not from /proc/self/maps alone: glibc 2.42
// and later install a thread's guard page inside its stack's mapping
// (MADV_GUARD_INSTALL, Linux 6.13 and later) instead of as a mapping of its
// own, and the kernel merges two thread stacks that lie next to each other
// into one mapping. /proc/self/maps then cannot tell a thread's own stack from
// a neighbour's: a 512 KiB stack mapped just below a 4 MiB one reads as
// 4.5 MiB. glibc before 2.34 keeps pthread_getattr_np in libpthread, so every
// Linux program that uses this unit links it. The thread library's bounds are
// still narrowed to the mapping that holds the running frame: for a stack the
// host supplied, glibc reports the whole buffer, including any pages the host
// protected at its bottom.
//
// The main thread's are read from /proc/self/maps, where the kernel marks its
// stack [stack]. Valgrind gives its program a main stack of its own, which is
// not marked and starts a few pages long, so the thread library is asked
// whether it is the main thread's. Without /proc the top of the stack is found
// from what the kernel put there.
//
// Where the running frame is in neither, the program runs on a stack of its
// own making, such as a coroutine's. It is the mapping that holds the frame,
// and has to stand on one that nobody may touch. Without a guard of its own the
// stack can still look as if it had one: where other memory lies directly
// below, which has one, the kernel can list both as one mapping. That memory is
// lost to a recursion then, so the host has to provide the guard (ADR 0445).
function FindSystemStack(const APosition: NativeUInt): TNativeStack;
var
  Mapped: TMappedStack;
  IsMain, IsOwn, IsMapped: Boolean;
  Low, High: NativeUInt;
begin
  IsMain := IsMainThread;
  IsOwn := not IsMain and TryGetThreadLibraryStack(APosition, Low, High);
  if not IsOwn and TryQueryMappedStack(APosition, Mapped) and Mapped.HasGuard and not Mapped.IsMainStack then
    Exit(OtherStack(Mapped.Low, APosition, Mapped.High));
  IsMapped := TryFindMappedStack(APosition, Mapped);
  if IsOwn then
  begin
    // Both hold the running frame, so they overlap.
    if IsMapped and (Mapped.Low > Low) then
      Low := Mapped.Low;
    if IsMapped and (Mapped.High < High) then
      High := Mapped.High;
    Exit(KnownStack(nskThread, Low, High));
  end;
  if IsMain then
  begin
    if not IsMapped then
    begin
      if not TryGetUnlistedMainStack(Low, High) then
        Exit(NothingKnown);
      if (APosition > Low) and (APosition < High) then
        Exit(KnownStack(nskThread, Low, High));
      Exit(StackWithoutEnd(APosition));
    end;
    if Mapped.IsMainStack or TryGetThreadLibraryStack(APosition, Low, High) then
    begin
      if TryGetMainStack(Mapped, Low, High) then
        Exit(KnownStack(nskThread, Low, High));
      Exit(NothingKnown);
    end;
  end;
  if not IsMapped then
    Result := StackWithoutEnd(APosition)
  else if Mapped.HasGuard then
    Result := OtherStack(Mapped.Low, APosition, Mapped.High)
  else
    Result := StackWithoutEnd(APosition);
end;
{$ELSE}
function FindSystemStack(const APosition: NativeUInt): TNativeStack;
begin
  Result := NothingKnown;
end;
{$IFEND}

// The system's bounds where it gives them, else the RTL's. On Darwin the
// RTL's StackBottom and StackLength are not used at all: on x86_64-darwin they
// describe the 256 KiB the compiler defaults to instead of the 8 MiB main
// thread.
//
// StackBottom can lie above the bottom of the stack the thread has. The RTL
// records no more than RLIMIT_STACK for a thread on Linux, and always the
// executable's stack reserve on Windows, and glibc can hand a thread a cached
// stack larger than the one asked for. On Linux it is also at most StackLength,
// 8 MiB, for the main thread. Code compiled with stack checking
// ({$S+} in Goccia.inc: a build without -dPRODUCTION, such as a development
// build of the Pascal tests) raises EStackOverflow past StackBottom, so there
// it is the bottom. The engine's programs are built with -dPRODUCTION in both
// modes and use the whole stack.
function FindNativeStack: TNativeStack;
var
  Position: NativeUInt;
  {$IF DEFINED(FPC) AND NOT DEFINED(DARWIN) AND NOT DEFINED(LAKON)}
  RTLLow, RTLHigh: NativeUInt;
  {$IFEND}
begin
  Position := NativeStackPosition;
  Result := FindSystemStack(Position);
  {$IF DEFINED(FPC) AND NOT DEFINED(DARWIN) AND NOT DEFINED(LAKON)}
  RTLLow := NativeUInt(StackBottom);
  if (RTLLow = 0) or (StackLength = 0) then
    Exit;
  if Result.Kind = nskNothingKnown then
  begin
    // The RTL takes the top of a stack that the system started from the frame
    // it is first asked in, and a later one can lie above.
    RTLHigh := RTLLow + StackLength;
    if (Position < RTLLow) or (Position - RTLLow >= 2 * StackLength) then
      Exit(StackWithoutEnd(Position));
    if Position >= RTLHigh then
      RTLHigh := Position + FRAME_SLACK;
    Exit(KnownStack(nskThread, RTLLow, RTLHigh));
  end;
  {$IFOPT S+}
  if (RTLLow > Result.Bottom) and (RTLLow < Result.High) then
    Result.Bottom := RTLLow;
  {$ENDIF}
  {$IFEND}
end;

function RunsOffNativeStack(const ALow, AHigh: NativeUInt): Boolean;
var
  Marker: Byte;
  {$IFDEF MSWINDOWS}
  Low, High: NativeUInt;
  {$ENDIF}
begin
  Result := (NativeUInt(@Marker) < ALow) or (NativeUInt(@Marker) >= AHigh);
  {$IFDEF MSWINDOWS}
  // Two fibers can have had the same addresses for a part of their stacks.
  if Result or not Assigned(GetCurrentThreadStackLimits) then
    Exit;
  GetCurrentThreadStackLimits(Low, High);
  Result := (Low <> ALow) or (High <> AHigh);
  {$ENDIF}
end;

function TryGetThreadStackBounds(out ALow, ASize: NativeUInt): Boolean;
var
  Stack: TNativeStack;
begin
  Stack := FindNativeStack;
  Result := Stack.Kind <> nskNothingKnown;
  ALow := 0;
  ASize := 0;
  if Result then
  begin
    ALow := Stack.Bottom;
    ASize := Stack.High - Stack.Bottom;
  end;
end;

threadvar
  { pre-engine: an engine's, whose own stack and reserve they follow, and the thread's without one }
  GNativeStackLimit: NativeUInt;
  { pre-engine: an engine's, whose own stack and reserve they follow, and the thread's without one }
  GNativeStackIsSmall: Boolean;
  { pre-engine: an engine's, whose own stack and reserve they follow, and the thread's without one }
  GNativeStackBottom: NativeUInt;
  { pre-engine: an engine's, whose own stack and reserve they follow, and the thread's without one }
  GNativeStackSize: NativeUInt;
  { pre-engine: an engine's, whose own stack and reserve they follow, and the thread's without one }
  GNativeStackLimitFound: Boolean;

procedure UseNativeStack(const AStack: TNativeStack);
var
  Size, Reserve: NativeUInt;
begin
  GNativeStackLimitFound := True;
  GNativeStackIsSmall := False;
  GNativeStackLimit := 0;
  GNativeStackBottom := 0;
  GNativeStackSize := 0;
  if AStack.Kind = nskNothingKnown then
    Exit;
  Size := AStack.High - AStack.Bottom;
  Reserve := NATIVE_STACK_RESERVE;
  if Size < 4 * Reserve then
  begin
    Reserve := Size div 4;
    GNativeStackIsSmall := True;
  end;
  GNativeStackBottom := AStack.Bottom;
  GNativeStackSize := Size;
  GNativeStackLimit := AStack.Bottom + Reserve;
end;

procedure ForgetNativeStack;
begin
  GNativeStackLimitFound := False;
end;

procedure NeedNativeStack;
begin
  if not GNativeStackLimitFound then
    UseNativeStack(FindNativeStack);
end;

procedure RefreshNativeStack;
var
  Position: NativeUInt;
begin
  Position := NativeStackPosition;
  if (GNativeStackSize <> 0) and
     ((Position < GNativeStackBottom) or (Position >= GNativeStackBottom + GNativeStackSize)) then
    ForgetNativeStack;
  NeedNativeStack;
end;

procedure SetNativeStackLimit(const ALimit: NativeUInt; const AIsSmall: Boolean);
begin
  NeedNativeStack;
  GNativeStackLimit := ALimit;
  GNativeStackIsSmall := AIsSmall;
end;

function NativeStackLimitsNow: TNativeStackLimits;
begin
  Result.Bottom := GNativeStackBottom;
  Result.Size := GNativeStackSize;
  Result.Limit := GNativeStackLimit;
  Result.IsSmall := GNativeStackIsSmall;
  Result.IsFound := GNativeStackLimitFound;
end;

procedure RestoreNativeStackLimits(const ALimits: TNativeStackLimits);
begin
  GNativeStackBottom := ALimits.Bottom;
  GNativeStackSize := ALimits.Size;
  GNativeStackLimit := ALimits.Limit;
  GNativeStackIsSmall := ALimits.IsSmall;
  GNativeStackLimitFound := ALimits.IsFound;
end;

function NativeStackLimit: NativeUInt;
begin
  NeedNativeStack;
  Result := GNativeStackLimit;
end;

function NativeStackIsSmall: Boolean;
begin
  NeedNativeStack;
  Result := GNativeStackIsSmall;
end;

function NativeStackWalkLimit: NativeUInt;
{$IFDEF GOCCIA_HIDDEN_CALL_STACK}
begin
  Result := 0;
end;
{$ELSE}
var
  Reserve: NativeUInt;
begin
  NeedNativeStack;
  Reserve := NATIVE_STACK_WALK_RESERVE;
  if GNativeStackSize < 8 * Reserve then
    Reserve := GNativeStackSize div 8;
  if (Reserve < EXCEPTION_STACK) and (GNativeStackBottom <> 0) then
    Reserve := EXCEPTION_STACK;
  Result := GNativeStackBottom + Reserve;
end;
{$ENDIF}

function NativeStackQuarterUsed: Boolean;
begin
  NeedNativeStack;
  Result := (GNativeStackBottom <> 0) and
    (NativeStackPosition < GNativeStackBottom + GNativeStackSize - GNativeStackSize div 4);
end;

initialization
  {$I Goccia.NativeStackBounds.ThreadState.inc}
  {$IFDEF MSWINDOWS}
  LookUpStackFunctions;
  {$ENDIF}

end.
