unit Goccia.Clone;
{ Engine images (ADR 0274): an engine set up once, copied into each thread that needs one, instead of built again.

  An image is captured from three builds of the same engine, each on a thread of its own with every allocation it
  makes put into an arena of its own: arenas sit 2^35 bytes apart at fixed addresses, and the threads' threadvar
  blocks sit wherever the threads put them. Comparing the three word by word sorts every word: equal in all three is
  data; apart by the arenas' distance is a pointer into the engine's own memory; apart by the threads' distance is a
  pointer to a threadvar. A word that is neither refuses the image (Reason names it): a pointer the engine keeps that
  a clone cannot fix up, or state that differs from build to build. The image is the first arena's bytes (its
  nonzero runs, the nursery's dead room left out), the registered threadvars' bytes (Goccia.ThreadState) and the two
  lists of pointers.

  A clone maps an arena of its own, copies the runs into it and the threadvars into the calling thread, moves each
  listed pointer by the clone's distance from the first capture, then makes what an engine's thread needs of its own
  (EngineAttachClone: stacks, stack guard, floating-point masks, time origin). The clone's later allocations go to
  the process's memory manager as any engine's do; a block of the arena it frees is only marked free, and the arena's
  memory is kept for the image's next clone when the clone has freed all of it (ADR 0328), or goes back to the
  system.

  What a clone shares with no other engine: nothing. Its memory is its arena's copy and its own allocations, its
  threadvars its thread's. What the image depends on: the engine's set-up writes nothing outside its own memory and
  threadvars (a capture is refused when it frees memory it did not allocate, when a global of the program points
  into its arena, when an unregistered threadvar does, or when its arena is not empty after its teardown), and a hash
  of an address uses only the address bits below 35 (SpecSlot, the megamorphic cache), which every clone shares with
  its capture.

  64-bit Unix only (the arenas' fixed addresses); elsewhere EngineCloningSupported is False and an image is never
  available. The memory manager is wrapped when the first image is made: a program that installs its own memory
  manager does so before. }

{$mode delphiunicode}{$H+}
{$I Goccia.Checks.inc}

interface

uses
  SysUtils;

type
  { builds the calling thread's engine as every clone of the image is to start (EngineInit and any set-up after
    it); False with Err set stops the capture. Runs on a thread of the image's own. A word equal in every build is
    kept as it is, so a pointer to memory the build did not allocate (static data, a process-wide cache) is shared by
    every clone and never released by one: the build copies each value it hands the engine from outside (a string, a
    buffer, an object) rather than lend the caller's }
  TEngineImageBuild = function(Data: Pointer; var Err: UnicodeString): Boolean;
  { tears the calling thread's engine down (EngineDone and whatever the build set up around it) }
  TEngineImageTeardown = procedure(Data: Pointer);

  TEngineImageStats = record
    ArenaBytes: PtrUInt;        { what the engine's set-up left allocated in its arena }
    ImageBytes: PtrUInt;        { the arena's bytes the image keeps (its nonzero runs) }
    Runs: Integer;
    ArenaPointers: Integer;     { pointers into the arena a clone moves }
    ThreadPointers: Integer;    { pointers to threadvars a clone moves }
    ThreadBytes: PtrUInt;       { the registered threadvars' nonzero bytes the image keeps }
    ThreadSpan: PtrUInt;        { the registered threadvars' bytes in all }
    CaptureNs: Int64;
  end;

  TEngineImage = class
  private
    FAvailable: Boolean;
    FReason: UnicodeString;
    FStats: TEngineImageStats;
    FUsed: PtrUInt;
    FLive: LongInt;
    FBase0: PtrUInt;
    FTls0: PtrUInt;
    FRunOff, FRunLen: array of Cardinal;
    FData: array of Byte;
    FArenaRel: array of Cardinal;     { arena offsets holding a pointer into the arena }
    FArenaTlsRel: array of Cardinal;  { arena offsets holding a pointer to a threadvar }
    FClearOff, FClearLen: array of PtrInt;   { the threadvar ranges restored, from ThreadStateBase }
    FTlsOff, FTlsLen: array of PtrInt;   { their nonzero runs }
    FTlsData: array of Byte;
    FTlsArenaRel: array of PtrInt;    { threadvar offsets holding a pointer into the arena }
    FTlsTlsRel: array of PtrInt;      { threadvar offsets holding a pointer to a threadvar }
    FDeadLo, FDeadHi: PtrUInt;        { the nursery's free room, from the arena's base }
    {$IF DEFINED(UNIX) AND DEFINED(CPU64) AND NOT DEFINED(CPUWASM)}
    function KeptNurseryEnd: PtrUInt;
    procedure ZeroGap(S: Integer; Lo, Hi: PtrUInt);
    {$ENDIF}
    procedure Capture(Build: TEngineImageBuild; Teardown: TEngineImageTeardown; Data: Pointer);
  public
    { captures the image (three builds and a warm-up build, each on a thread of its own; it waits for them) }
    constructor Create(Build: TEngineImageBuild; Teardown: TEngineImageTeardown; Data: Pointer);
    { whether clones can be made: False on a platform without cloning, or when the capture was refused (Reason) }
    property Available: Boolean read FAvailable;
    property Reason: UnicodeString read FReason;
    property Stats: TEngineImageStats read FStats;
    { gives back the arenas kept for this image's clones; the clones that still run keep theirs until they end }
    destructor Destroy; override;
    { makes the calling thread's engine a clone of the image; the thread must have no engine. False (Err why) when the
      image is not available or no arena is free: the caller builds its engine instead }
    function Clone(var Err: UnicodeString): Boolean;
  end;

{ whether this platform can clone engines at all }
function EngineCloningSupported: Boolean;
{ the clones made in this process, and the arenas they hold now (for tests and diagnostics) }
function EngineClonesMade: Int64;
function EngineCloneArenasHeld: Integer;
{ the arenas no engine holds that are kept for the next clones of their images }
function EngineCloneArenasKept: Integer;
{ for tests: a hash of the arena the calling thread's engine was cloned into; 0 when that engine is no clone. Right
  after Clone it is the same for every clone the thread makes in that arena, fresh or kept }
function EngineCloneArenaHash: QWord;
{ the arenas left mapped for good because a capture's blocks outlived its teardown }
function EngineCloneArenasBroken: Integer;

implementation

uses
  {$IFDEF UNIX}BaseUnix, {$ENDIF}
  Classes,
  Goccia.Core,
  Goccia.Engine,
  Goccia.EngineFault,
  Goccia.Instructions,
  Goccia.ThreadCleanupRegistry,
  Goccia.ThreadState,
  Goccia.VM,
  Goccia.TimingUtils;

{$IF DEFINED(UNIX) AND DEFINED(CPU64) AND NOT DEFINED(CPUWASM)}
  {$DEFINE GOCCIA_CLONE_ARENAS}
{$ENDIF}

const
  SLOT_SHIFT = 35;                      { arenas 32 GiB apart: an address's bits below 35 are the same in every one }
  REGION_BASE = PtrUInt(1) shl 44;
  ARENA_BYTES = PtrUInt(256) shl 20;    { what one arena maps (address space only, until touched) }
  MAX_SLOTS = 256;
  HDR = 16;                             { a block's header: its size, then whether it is live }
  BUCKET_COUNT = 4096;                       { free blocks by size / 16; the last holds the larger ones }
  { a run of the image ends at this many zero bytes }
  RUN_GAP = 512;
  { this many bytes or more are zeroed by giving their pages back to the system, and fewer by a fill }
  ZERO_BY_SYSTEM = 65536;
  { the emptied arenas kept, in the process: a host rarely makes more engines at once, and each holds about 2 MB. Only
    on Linux, where the gain was measured and a range of an arena's pages is given back and zeroed by one call }
  KEPT_ARENAS_MAX = {$IFDEF LINUX}8{$ELSE}0{$ENDIF};
  { of the nursery's free room, what a kept arena holds on to: a short script uses no more }
  KEPT_NURSERY = 256 * 1024;

  SLOT_FREE = 0;
  SLOT_BUSY = 1;      { being taken or released }
  SLOT_CAPTURE = 2;
  SLOT_CLONE = 3;
  SLOT_BROKEN = 4;    { its blocks outlived their engine: left mapped, never reused }
  SLOT_KEPT = 5;      { emptied, its pages kept for the next clone of its image }

type
  TSlot = record
    State: LongInt;
    Mapped: Boolean;
    Top: PtrUInt;       { the end of what was handed out, from the base }
    Live: LongInt;
    Image: TEngineImage;  { what a clone's arena was copied from; nil once that image is freed }
  end;

var
  { KeptArenas, and each slot's Image and SLOT_KEPT, change with KeptLock held, or while the slot is SLOT_BUSY in its
    owner's hands }
  KeptLock: TRTLCriticalSection;
  KeptArenas: Integer;
  Slots: array[0..MAX_SLOTS - 1] of TSlot;
  OldMM, NewMM: TMemoryManager;
  Installed: Boolean;
  { one capture at a time in the process; CaptureSlot >= 0 while a capture thread builds }
  CaptureLock: TRTLCriticalSection;
  CaptureSlot: LongInt = -1;
  CaptureThread: TThreadID;
  CaptureOverflow: LongInt;
  CaptureForeignFrees: LongInt;
  Buckets: array[0..BUCKET_COUNT] of Pointer;
  ClonesMade: Int64;
  NextSlot: LongInt;

function SlotBase(I: Integer): PByte; inline;
begin
  Result := PByte(REGION_BASE + (PtrUInt(I) shl SLOT_SHIFT));
end;

{ the slot an arena block is in, or -1: a slot of ours, mapped, the block inside what it handed out }
function SlotOf(P: Pointer): Integer; inline;
var I: PtrUInt;
begin
  Result := -1;
  if PtrUInt(P) < REGION_BASE then Exit;
  I := (PtrUInt(P) - REGION_BASE) shr SLOT_SHIFT;
  if I >= MAX_SLOTS then Exit;
  if not Slots[I].Mapped then Exit;
  if PtrUInt(P) - PtrUInt(SlotBase(I)) >= ARENA_BYTES then Exit;
  Result := I;
end;

function EngineCloningSupported: Boolean;
begin
  {$IFDEF GOCCIA_CLONE_ARENAS}
  Result := True;
  {$ELSE}
  Result := False;
  {$ENDIF}
end;

function EngineClonesMade: Int64;
begin
  Result := ClonesMade;
end;

function EngineCloneArenasHeld: Integer;
var I: Integer;
begin
  Result := 0;
  for I := 0 to MAX_SLOTS - 1 do
    if Slots[I].State in [SLOT_CLONE, SLOT_CAPTURE, SLOT_BUSY] then Inc(Result);
end;

function EngineCloneArenasKept: Integer;
begin
  {$IFDEF GOCCIA_CLONE_ARENAS}Result := KeptArenas;{$ELSE}Result := 0;{$ENDIF}
end;

function EngineCloneArenaHash: QWord;
{$IFDEF GOCCIA_CLONE_ARENAS}
var S: Integer; Off: PtrUInt;
{$ENDIF}
begin
  Result := 0;
  {$IFDEF GOCCIA_CLONE_ARENAS}
  S := SlotOf(NurseryStart);
  if S < 0 then Exit;
  Result := QWord($CBF29CE484222325);
  Off := 0;
  while Off < Slots[S].Top do
  begin
    Result := (Result xor PQWord(SlotBase(S) + Off)^) * QWord($100000001B3);
    Inc(Off, SizeOf(QWord));
  end;
  {$ENDIF}
end;

function EngineCloneArenasBroken: Integer;
var I: Integer;
begin
  Result := 0;
  for I := 0 to MAX_SLOTS - 1 do
    if Slots[I].State = SLOT_BROKEN then Inc(Result);
end;

{$IFDEF GOCCIA_CLONE_ARENAS}

{$IFDEF LINUX}
const
  MAP_NORESERVE_FLAG = $4000;
  MADV_DONTNEED_ADVICE = 4;
function madvise(Addr: Pointer; Len: SizeUInt; Advice: LongInt): LongInt; cdecl; external 'c';
{$ELSE}
const
  MAP_NORESERVE_FLAG = 0;
{$ENDIF}

{ maps slot I at its address; False when the system put it elsewhere (another mapping holds the address) }
function MapSlot(I: Integer): Boolean;
var Want, Got: Pointer;
begin
  if Slots[I].Mapped then Exit(True);
  Want := SlotBase(I);
  Got := Fpmmap(Want, ARENA_BYTES, PROT_READ or PROT_WRITE, MAP_PRIVATE or MAP_ANONYMOUS or MAP_NORESERVE_FLAG,
    -1, 0);
  if Got = Pointer(-1) then Exit(False);
  if Got <> Want then
  begin
    Fpmunmap(Got, ARENA_BYTES);
    Exit(False);
  end;
  Slots[I].Mapped := True;
  Result := True;
end;

{ gives an emptied slot's memory back (its pages read as zeros after) and frees it for the next clone }
procedure ReleaseSlot(I: Integer);
var Len: PtrUInt;
begin
  Len := (Slots[I].Top + 65535) and not PtrUInt(65535);
  {$IFDEF LINUX}
  if (Len > 0) and (madvise(SlotBase(I), Len, MADV_DONTNEED_ADVICE) <> 0) then
  begin
    Fpmunmap(SlotBase(I), ARENA_BYTES);
    Slots[I].Mapped := False;
  end;
  {$ELSE}
  Fpmunmap(SlotBase(I), ARENA_BYTES);
  Slots[I].Mapped := False;
  {$ENDIF}
  Slots[I].Top := 0;
  Slots[I].Live := 0;
  Slots[I].Image := nil;
  System.WriteBarrier;
  Slots[I].State := SLOT_FREE;
end;

{ slot I's bytes from Lo to Hi made zeros }
procedure ZeroRange(I: Integer; Lo, Hi: PtrUInt);
{$IFDEF LINUX}
var First, Last: PtrUInt;
{$ENDIF}
begin
  if Lo >= Hi then Exit;
  {$IFDEF LINUX}
  if Hi - Lo >= ZERO_BY_SYSTEM then
  begin
    First := (Lo + 4095) and not PtrUInt(4095);
    Last := Hi and not PtrUInt(4095);
    if madvise(SlotBase(I) + First, Last - First, MADV_DONTNEED_ADVICE) = 0 then
    begin
      FillChar(SlotBase(I)[Lo], First - Lo, 0);
      FillChar(SlotBase(I)[Last], Hi - Last, 0);
      Exit;
    end;
  end;
  {$ENDIF}
  FillChar(SlotBase(I)[Lo], Hi - Lo, 0);
end;

{ a clone's slot whose last block was freed: kept for the next clone of its image, which then finds its pages mapped
  (a fresh arena faults each one in), or released }
procedure RetireSlot(I: Integer);
begin
  EnterCriticalSection(KeptLock);
  if (Slots[I].Image <> nil) and (KeptArenas < KEPT_ARENAS_MAX) then
  begin
    Inc(KeptArenas);
    ZeroRange(I, Slots[I].Image.KeptNurseryEnd, Slots[I].Image.FDeadHi);
    System.WriteBarrier;
    Slots[I].State := SLOT_KEPT;
  end
  else ReleaseSlot(I);
  LeaveCriticalSection(KeptLock);
end;

{ a slot kept for the image's clones, taken; -1 when there is none }
function TakeKeptSlot(Image: TEngineImage): Integer;
var I: Integer;
begin
  Result := -1;
  EnterCriticalSection(KeptLock);
  if KeptArenas > 0 then
    for I := 0 to MAX_SLOTS - 1 do
      if (Slots[I].State = SLOT_KEPT) and (Slots[I].Image = Image) then
      begin
        Dec(KeptArenas);
        Slots[I].State := SLOT_BUSY;
        Result := I;
        Break;
      end;
  LeaveCriticalSection(KeptLock);
end;

{ the image is being freed: its kept slots released, and its running clones' slots to be released as they empty }
procedure ForgetImage(Image: TEngineImage);
var I: Integer;
begin
  EnterCriticalSection(KeptLock);
  for I := 0 to MAX_SLOTS - 1 do
    if Slots[I].Image = Image then
    begin
      Slots[I].Image := nil;
      if Slots[I].State = SLOT_KEPT then
      begin
        Dec(KeptArenas);
        ReleaseSlot(I);
      end;
    end;
  LeaveCriticalSection(KeptLock);
end;

{ a free slot taken for State, mapped; -1 when none is }
function TakeSlot(State: LongInt): Integer;
var K, I: Integer;
begin
  for K := 0 to MAX_SLOTS - 1 do
  begin
    I := (InterLockedIncrement(NextSlot) and $7FFFFFFF) mod MAX_SLOTS;
    if (Slots[I].State = SLOT_FREE) and (InterlockedCompareExchange(Slots[I].State, SLOT_BUSY, SLOT_FREE) = SLOT_FREE) then
    begin
      if not MapSlot(I) then
      begin
        Slots[I].State := SLOT_BROKEN;
        Continue;
      end;
      Slots[I].Top := 0;
      Slots[I].Live := 0;
      System.WriteBarrier;
      Slots[I].State := State;
      Exit(I);
    end;
  end;
  Result := -1;
end;

{ ---- the memory manager wrapper ---- }

function Capturing: Boolean; inline;
begin
  Result := (CaptureSlot >= 0) and (GetCurrentThreadId = CaptureThread);
end;

{ a block of the capture's arena: a free one of the size first, so the three captures allocate alike }
function ArenaGet(Size: PtrUInt): Pointer;
var Sz, B: PtrUInt; Base, P: PByte; Prev, Q: PPointer; S: Integer;
begin
  S := CaptureSlot;
  Sz := (Size + 15) and not PtrUInt(15);
  if Sz = 0 then Sz := 16;
  B := Sz shr 4;
  if B < BUCKET_COUNT then
  begin
    if Buckets[B] <> nil then
    begin
      Result := Buckets[B];
      Buckets[B] := PPointer(Result)^;
      PPointer(Result)^ := nil;
      PPtrUInt(PByte(Result) - 8)^ := 1;
      Inc(Slots[S].Live);
      Exit;
    end;
  end
  else
  begin
    Prev := @Buckets[BUCKET_COUNT];
    Q := Prev^;
    while Q <> nil do
    begin
      if PPtrUInt(PByte(Q) - HDR)^ = Sz then
      begin
        Prev^ := Q^;
        Q^ := nil;
        PPtrUInt(PByte(Q) - 8)^ := 1;
        Inc(Slots[S].Live);
        Exit(Q);
      end;
      Prev := Q;
      Q := Q^;
    end;
  end;
  if Slots[S].Top + HDR + Sz > ARENA_BYTES then
  begin
    { the arena is full: the block comes from the system, and the capture is refused }
    InterLockedIncrement(CaptureOverflow);
    Exit(OldMM.GetMem(Size));
  end;
  Base := SlotBase(S);
  P := Base + Slots[S].Top;
  PPtrUInt(P)^ := Sz;
  PPtrUInt(P + 8)^ := 1;
  Inc(Slots[S].Top, HDR + Sz);
  Inc(Slots[S].Live);
  Result := P + HDR;
end;

{ an arena block freed: while its capture builds, zeroed and kept for the next block of its size; otherwise marked
  free, the arena kept or released with its last block }
procedure ArenaPut(S: Integer; P: Pointer);
var Sz, B: PtrUInt;
begin
  if PPtrUInt(PByte(P) - 8)^ <> 1 then Exit;   { freed already }
  Sz := PPtrUInt(PByte(P) - HDR)^;
  if Capturing and (S = CaptureSlot) then
  begin
    FillChar(P^, Sz, 0);
    PPtrUInt(PByte(P) - 8)^ := 0;
    B := Sz shr 4;
    if B >= BUCKET_COUNT then B := BUCKET_COUNT;
    PPointer(P)^ := Buckets[B];
    Buckets[B] := P;
    Dec(Slots[S].Live);
    Exit;
  end;
  PPtrUInt(PByte(P) - 8)^ := 0;
  if (InterLockedDecrement(Slots[S].Live) = 0) and (Slots[S].State = SLOT_CLONE) and
     (InterlockedCompareExchange(Slots[S].State, SLOT_BUSY, SLOT_CLONE) = SLOT_CLONE) then
    RetireSlot(S);
end;

function WGetMem(Size: PtrUInt): Pointer;
begin
  if Capturing then Result := ArenaGet(Size) else Result := OldMM.GetMem(Size);
end;

function WFreeMem(P: Pointer): PtrUInt;
var S: Integer;
begin
  if P = nil then Exit(0);
  S := SlotOf(P);
  if S >= 0 then
  begin
    Result := PPtrUInt(PByte(P) - HDR)^;
    ArenaPut(S, P);
  end
  else
  begin
    { a capture frees only what it allocated: anything else was the process's }
    if Capturing then InterLockedIncrement(CaptureForeignFrees);
    Result := OldMM.FreeMem(P);
  end;
end;

function WFreeMemSize(P: Pointer; Size: PtrUInt): PtrUInt;
begin
  if (P <> nil) and (SlotOf(P) >= 0) then Result := WFreeMem(P)
  else
  begin
    if (P <> nil) and Capturing then InterLockedIncrement(CaptureForeignFrees);
    Result := OldMM.FreeMemSize(P, Size);
  end;
end;

function WAllocMem(Size: PtrUInt): Pointer;
begin
  if Capturing then
  begin
    Result := ArenaGet(Size);
    FillChar(Result^, Size, 0);
  end
  else Result := OldMM.AllocMem(Size);
end;

function WMemSize(P: Pointer): PtrUInt;
begin
  if SlotOf(P) >= 0 then Result := PPtrUInt(PByte(P) - HDR)^ else Result := OldMM.MemSize(P);
end;

function WReAllocMem(var P: Pointer; Size: PtrUInt): Pointer;
var N: Pointer; Old: PtrUInt;
begin
  if (SlotOf(P) < 0) and not Capturing then Exit(OldMM.ReAllocMem(P, Size));
  if Size = 0 then
  begin
    WFreeMem(P);
    P := nil;
    Exit(nil);
  end;
  if P = nil then
  begin
    P := WGetMem(Size);
    Exit(P);
  end;
  if (SlotOf(P) < 0) and Capturing then
    { a block from before the capture grown by it: the process's }
    InterLockedIncrement(CaptureForeignFrees);
  N := WGetMem(Size);
  Old := WMemSize(P);
  if Old > Size then Old := Size;
  Move(P^, N^, Old);
  WFreeMem(P);
  P := N;
  Result := N;
end;

{ wraps the memory manager in place now (once): later managers would not know the arenas' blocks. The wrappers read
  OldMM with no barrier while other threads allocate, so OldMM is taken at start-up (this unit's initialization),
  before the threads that can call them exist, and never written again: a thread sees it as it was when the thread
  was made. A manager installed after start-up (OldMM no longer the one in use) is not wrapped, and no image is made }
function InstallWrapper: Boolean;
var Cur: TMemoryManager;
begin
  if Installed then Exit(True);
  GetMemoryManager(Cur);
  if (@Cur.GetMem <> @OldMM.GetMem) or (@Cur.FreeMem <> @OldMM.FreeMem) or
     (@Cur.FreeMemSize <> @OldMM.FreeMemSize) or (@Cur.AllocMem <> @OldMM.AllocMem) or
     (@Cur.ReAllocMem <> @OldMM.ReAllocMem) or (@Cur.MemSize <> @OldMM.MemSize) then
    Exit(False);
  NewMM := OldMM;
  NewMM.GetMem := @WGetMem;
  NewMM.FreeMem := @WFreeMem;
  NewMM.FreeMemSize := @WFreeMemSize;
  NewMM.AllocMem := @WAllocMem;
  NewMM.ReAllocMem := @WReAllocMem;
  NewMM.MemSize := @WMemSize;
  SetMemoryManager(NewMM);
  Installed := True;
  Result := True;
end;

function WrapperInPlace: Boolean;
var Cur: TMemoryManager;
begin
  GetMemoryManager(Cur);
  Result := Installed and (@Cur.GetMem = @WGetMem) and (@Cur.FreeMem = @WFreeMem) and
    (@Cur.ReAllocMem = @WReAllocMem);
end;

{$IFDEF LINUX}
{ ---- the program's globals: none may point into a capture's arena ---- }
type
  TElfPhdr = record
    p_type, p_flags: Cardinal;
    p_offset, p_vaddr, p_paddr, p_filesz, p_memsz, p_align: QWord;
  end;
  PElfPhdr = ^TElfPhdr;
  TDlPhdrInfo = record
    dlpi_addr: PtrUInt;
    dlpi_name: PAnsiChar;
    dlpi_phdr: PElfPhdr;
    dlpi_phnum: Word;
  end;
  PDlPhdrInfo = ^TDlPhdrInfo;
  TPhdrCallback = function(Info: PDlPhdrInfo; Size: SizeUInt; Data: Pointer): LongInt; cdecl;

function dl_iterate_phdr(Callback: TPhdrCallback; Data: Pointer): LongInt; cdecl; external 'c';

const
  PT_LOAD = 1;
  PF_W = 2;

type
  TGlobalSegment = record
    Base: PPtrUInt;
    Words: PtrInt;
    Copy: array of PtrUInt;
  end;
  TGlobalCopy = array of TGlobalSegment;
  PGlobalCopy = ^TGlobalCopy;

{ the writable segments of every loaded module, word-aligned }
function CopyModule(Info: PDlPhdrInfo; Size: SizeUInt; Data: Pointer): LongInt; cdecl;
var I, N: Integer; Ph: PElfPhdr; P, E: PtrUInt; Copy: PGlobalCopy;
begin
  Copy := Data;
  for I := 0 to Info^.dlpi_phnum - 1 do
  begin
    Ph := PElfPhdr(PByte(Info^.dlpi_phdr) + I * SizeOf(TElfPhdr));
    if (Ph^.p_type <> PT_LOAD) or (Ph^.p_flags and PF_W = 0) then Continue;
    P := (Info^.dlpi_addr + Ph^.p_vaddr + 7) and not PtrUInt(7);
    E := (Info^.dlpi_addr + Ph^.p_vaddr + Ph^.p_memsz) and not PtrUInt(7);
    if E <= P then Continue;
    N := Length(Copy^);
    SetLength(Copy^, N + 1);
    Copy^[N].Base := PPtrUInt(P);
    Copy^[N].Words := (E - P) div SizeOf(PtrUInt);
    SetLength(Copy^[N].Copy, Copy^[N].Words);
    Move(Pointer(P)^, Copy^[N].Copy[0], Copy^[N].Words * SizeOf(PtrUInt));
  end;
  Result := 0;
end;

{ a copy of the program's globals, taken before the capture's builds }
function CopyGlobals: TGlobalCopy;
begin
  Result := nil;
  dl_iterate_phdr(@CopyModule, @Result);
end;

type
  TGlobalScan = record
    Before: PGlobalCopy;
    Lo, Hi: PtrUInt;
    Found: TArray<PtrUInt>;
  end;
  PGlobalScan = ^TGlobalScan;

{ one loaded module's writable segments against their copies. It runs inside dl_iterate_phdr, which holds the loader's
  lock, so a module listed here stays mapped while it is read: a module another thread unloaded since the copy (an FFI
  library closed, say) is not listed and not read. A segment is compared only where the copy has one at the same
  address and size }
function ScanModule(Info: PDlPhdrInfo; Size: SizeUInt; Data: Pointer): LongInt; cdecl;
var I, S: Integer; J: PtrInt; Ph: PElfPhdr; P, E, W: PtrUInt; Scan: PGlobalScan; Seg: ^TGlobalSegment;
begin
  Scan := Data;
  for I := 0 to Info^.dlpi_phnum - 1 do
  begin
    Ph := PElfPhdr(PByte(Info^.dlpi_phdr) + I * SizeOf(TElfPhdr));
    if (Ph^.p_type <> PT_LOAD) or (Ph^.p_flags and PF_W = 0) then Continue;
    P := (Info^.dlpi_addr + Ph^.p_vaddr + 7) and not PtrUInt(7);
    E := (Info^.dlpi_addr + Ph^.p_vaddr + Ph^.p_memsz) and not PtrUInt(7);
    if E <= P then Continue;
    for S := 0 to High(Scan^.Before^) do
    begin
      Seg := @Scan^.Before^[S];
      if (PtrUInt(Seg^.Base) <> P) or (Seg^.Words <> PtrInt((E - P) div SizeOf(PtrUInt))) then Continue;
      for J := 0 to Seg^.Words - 1 do
      begin
        W := Seg^.Base[J];
        if (W <> Seg^.Copy[J]) and (W >= Scan^.Lo) and (W < Scan^.Hi) then
        begin
          SetLength(Scan^.Found, Length(Scan^.Found) + 1);
          Scan^.Found[High(Scan^.Found)] := PtrUInt(@Seg^.Base[J]);
        end;
      end;
      Break;
    end;
  end;
  Result := 0;
end;

{ the globals the builds changed to an address in [Lo, Hi). Only a changed word counts: the program's constant tables
  hold words that read as arena addresses by chance (two 32-bit code points near U+1000 make one), and a build that
  wrote no global left none pointing at its memory. The copy's addresses are read again only for the modules still
  loaded (ScanModule) }
function GlobalsPointingInto(const Before: TGlobalCopy; Lo, Hi: PtrUInt): TArray<PtrUInt>;
var Scan: TGlobalScan;
begin
  Scan.Before := @Before;
  Scan.Lo := Lo;
  Scan.Hi := Hi;
  Scan.Found := nil;
  dl_iterate_phdr(@ScanModule, @Scan);
  Result := Scan.Found;
end;

{ the words of A that B has too }
function InBoth(const A, B: TArray<PtrUInt>): TArray<PtrUInt>;
var I, J: Integer;
begin
  Result := nil;
  for I := 0 to High(A) do
    for J := 0 to High(B) do
      if A[I] = B[J] then
      begin
        SetLength(Result, Length(Result) + 1);
        Result[High(Result)] := A[I];
        Break;
      end;
end;
{$ENDIF}

{ ---- capture ---- }

type
  TCaptureThread = class(TThread)
  protected
    procedure Execute; override;
  public
    Build: TEngineImageBuild;
    Teardown: TEngineImageTeardown;
    Data: Pointer;
    Slot: Integer;          { -1: the warm-up build, outside any arena }
    Ok: Boolean;
    Err: UnicodeString;
    Captured, Release: PRTLEvent;
    Tls: array of Byte;     { the registered threadvars' block, [TlsLo, TlsHi) from ThreadStateBase }
    TlsLo, TlsHi: PtrInt;
    TlsBase: PtrUInt;
    DeadLo, DeadHi: PtrUInt;   { the nursery's free room, from the arena's base }
    Overflow, ForeignFrees: LongInt;
  end;

procedure TCaptureThread.Execute;
var Built: Boolean; Reason: UnicodeString;
begin
  Built := False;
  { an image holds no machine code: what its set-up runs stays in the interpreter }
  JitInterpretThread(True);
  try
    try
      if Slot < 0 then
      begin
        Built := True;
        Ok := Build(Data, Err);
        Exit;
      end;
      CaptureThread := GetCurrentThreadId;
      LimitTimersEnd := True;
      CaptureOverflow := 0;
      CaptureForeignFrees := 0;
      FillChar(Buckets, SizeOf(Buckets), 0);
      System.WriteBarrier;
      CaptureSlot := Slot;
      try
        Built := True;
        Ok := Build(Data, Err);
        if Ok then
        begin
          { forget what records when it was made: cached add transitions hold the process's prototype epoch }
          ForgetAddTransitions;
          DeadLo := PtrUInt(NurseryTop) - PtrUInt(SlotBase(Slot));
          DeadHi := PtrUInt(NurseryLimit) - PtrUInt(SlotBase(Slot));
        end;
      finally
        CaptureSlot := -1;
        System.WriteBarrier;
        { the free blocks' list points into the arena: no global may when the image checks the program's }
        FillChar(Buckets, SizeOf(Buckets), 0);
      end;
      { a refusal's reason, made in the arena, copied out of it: the image keeps it after the arena's blocks are
        counted, and one left there would hold the arena for good }
      if Err <> '' then
      begin
        SetString(Reason, PWideChar(Err), Length(Err));
        Err := Reason;
      end;
      Overflow := CaptureOverflow;
      ForeignFrees := CaptureForeignFrees;
      TlsBase := PtrUInt(ThreadStateBase);
      SetLength(Tls, TlsHi - TlsLo);
      if TlsHi > TlsLo then Move((ThreadStateBase + TlsLo)^, Tls[0], TlsHi - TlsLo);
    except
      on E: Exception do
      begin
        if IsEngineFault(E) then AbortOnEngineFault('engine image capture', E);
        Ok := False;
        Err := 'engine image capture: ' + UnicodeString(E.Message);
      end;
    end;
  finally
    if Captured <> nil then RTLEventSetEvent(Captured);
    if Release <> nil then RTLEventWaitFor(Release);
    if Built then Teardown(Data);
    RunThreadvarCleanupsOrAbort('engine image capture');
  end;
end;

type
  TRange = record Lo, Hi: PtrInt; end;

{ the registered threadvars an image restores, merged into ranges: those EngineAttachClone sets left out }
function RestoredRanges: TArray<TRange>;
var
  Attached: TArray<Pointer>;
  Skip: array of TRange;
  Base: PByte;
  I, J, N: Integer;
  V: TThreadStateVar;
  Lo, Hi: PtrInt;
  Items: array of TRange;
  T: TRange;
begin
  Base := ThreadStateBase;
  Attached := EngineAttachedVars;
  SetLength(Skip, Length(Attached));
  for I := 0 to High(Attached) do
  begin
    J := ThreadStateFind(Attached[I]);
    if J < 0 then raise Exception.Create('engine image: an attached threadvar is not registered');
    V := ThreadStateAt(J);
    Skip[I].Lo := V.Offset;
    Skip[I].Hi := V.Offset + V.Size;
  end;
  SetLength(Items, 0);
  for I := 0 to ThreadStateCount - 1 do
  begin
    V := ThreadStateAt(I);
    if V.Size <= 0 then Continue;
    Lo := V.Offset;
    Hi := V.Offset + V.Size;
    for J := 0 to High(Skip) do
      if (Lo = Skip[J].Lo) and (Hi = Skip[J].Hi) then Lo := Hi;
    if Lo >= Hi then Continue;
    SetLength(Items, Length(Items) + 1);
    Items[High(Items)].Lo := Lo;
    Items[High(Items)].Hi := Hi;
  end;
  { sort by offset (insertion: a few hundred, once per image) and merge what touches }
  for I := 1 to High(Items) do
  begin
    T := Items[I];
    J := I - 1;
    while (J >= 0) and (Items[J].Lo > T.Lo) do
    begin
      Items[J + 1] := Items[J];
      Dec(J);
    end;
    Items[J + 1] := T;
  end;
  N := 0;
  SetLength(Result, Length(Items));
  for I := 0 to High(Items) do
    if (N > 0) and (Items[I].Lo <= Result[N - 1].Hi) then
    begin
      if Items[I].Hi > Result[N - 1].Hi then Result[N - 1].Hi := Items[I].Hi;
    end
    else
    begin
      Result[N] := Items[I];
      Inc(N);
    end;
  SetLength(Result, N);
  if Base = nil then;
end;

function DescribeTls(Off: PtrInt): UnicodeString;
var I: Integer;
begin
  I := ThreadStateFind(ThreadStateBase + Off);
  if I < 0 then Exit(UnicodeString(Format('threadvar block +%d', [Off])));
  Result := UnicodeString(Format('%s+%d', [ThreadStateAt(I).Name, Off - ThreadStateAt(I).Offset]));
end;

{ the arena block holding offset Off of slot S: its offset and size }
function DescribeArena(S: Integer; Off: PtrUInt): UnicodeString;
var P, Sz: PtrUInt; Base: PByte;
begin
  Base := SlotBase(S);
  P := 0;
  while P < Slots[S].Top do
  begin
    Sz := PPtrUInt(Base + P)^;
    if (Off >= P) and (Off < P + HDR + Sz) then
      Exit(UnicodeString(Format('arena block +%d (%d bytes), word +%d', [P, Sz, PtrInt(Off) - PtrInt(P) - HDR])));
    Inc(P, HDR + Sz);
  end;
  Result := UnicodeString(Format('arena +%d', [Off]));
end;

procedure TEngineImage.Capture(Build: TEngineImageBuild; Teardown: TEngineImageTeardown; Data: Pointer);
const
  NONE = High(PtrUInt);
var
  T: array[0..2] of TCaptureThread;
  Warm: TCaptureThread;
  Ranges: TArray<TRange>;
  TlsLo, TlsHi: PtrInt;
  I, K, Odd: Integer;
  DA, DT: array[1..2] of PtrInt;
  B0, B: array[0..2] of PByte;
  Off, Run0, L: PtrUInt;
  W0, W1, W2: PtrUInt;
  InRun: Boolean;
  Covered: array of Boolean;
  R: TRange;
  Len, J, X, C: PtrInt;
  Msg: UnicodeString;
  Started: Int64;
  {$IFDEF LINUX}
  Globals: TGlobalCopy;
  Leaks: TArray<PtrUInt>;
  {$ENDIF}
  procedure Refuse(const Why: UnicodeString);
  begin
    if FReason = '' then FReason := Why;
  end;
  function Classify(D1, D2: PtrInt; out Kind: Integer): Boolean;
  begin
    Kind := 0;
    if (D1 = 0) and (D2 = 0) then Exit(True);
    if (D1 = DA[1]) and (D2 = DA[2]) then Kind := 1
    else if (D1 = DT[1]) and (D2 = DT[2]) then Kind := 2
    else Exit(False);
    Result := True;
  end;
  function InDead(Off: PtrUInt): Boolean; inline;
  begin
    Result := (Off >= T[0].DeadLo) and (Off < T[0].DeadHi);
  end;
var Kind: Integer;
begin
  Started := GetNanoseconds;
  for K := 0 to 2 do T[K] := nil;
  Warm := nil;
  Ranges := RestoredRanges;
  if Length(Ranges) = 0 then
  begin
    Refuse('engine image: no registered threadvars');
    Exit;
  end;
  TlsLo := Ranges[0].Lo;
  TlsHi := Ranges[High(Ranges)].Hi;
  { one block per thread: registered addresses spread wider were not threadvars }
  if TlsHi - TlsLo > 64 * 1024 * 1024 then
  begin
    Refuse(UnicodeString(Format('engine image: the registered threadvars span %d bytes', [TlsHi - TlsLo])));
    Exit;
  end;
  EnterCriticalSection(CaptureLock);
  try
    if not InstallWrapper then
    begin
      Refuse('engine image: the memory manager was replaced after start-up');
      Exit;
    end;
    { the warm-up: the process's own caches (Goccia.HostAPI's and the others made on first use) filled outside any
      arena, so no capture makes them }
    Warm := TCaptureThread.Create(True);
    Warm.FreeOnTerminate := False;
    Warm.Build := Build; Warm.Teardown := Teardown; Warm.Data := Data; Warm.Slot := -1;
    Warm.Start;
    Warm.WaitFor;
    if not Warm.Ok then
    begin
      Refuse(Warm.Err);
      Exit;
    end;
    {$IFDEF LINUX}
    Globals := CopyGlobals;
    Leaks := nil;
    {$ENDIF}
    for K := 0 to 2 do
    begin
      T[K] := TCaptureThread.Create(True);
      T[K].FreeOnTerminate := False;
      T[K].Build := Build; T[K].Teardown := Teardown; T[K].Data := Data;
      T[K].TlsLo := TlsLo; T[K].TlsHi := TlsHi;
      T[K].Captured := RTLEventCreate;
      T[K].Release := RTLEventCreate;
      T[K].Slot := TakeSlot(SLOT_CAPTURE);
      if T[K].Slot < 0 then
      begin
        T[K].Slot := -2;
        Refuse('engine image: no arena could be mapped');
        Break;
      end;
      T[K].Start;
      RTLEventWaitFor(T[K].Captured);
      if not T[K].Ok then
      begin
        Refuse(T[K].Err);
        Break;
      end;
      {$IFDEF LINUX}
      { a global that holds a build's memory points into each build's arena once that build is made. One that does so
        for a single arena holds a number that reads as an address by chance, as the RTL heap's map of its free blocks
        can. Memory that a single build keeps is refused below: its blocks differ from the others' }
      W0 := PtrUInt(SlotBase(T[K].Slot));
      if K = 0 then Leaks := GlobalsPointingInto(Globals, W0, W0 + Slots[T[K].Slot].Top)
      else if Leaks <> nil then Leaks := InBoth(Leaks, GlobalsPointingInto(Globals, W0, W0 + Slots[T[K].Slot].Top));
      {$ENDIF}
      if T[K].Overflow > 0 then Refuse('engine image: the engine''s set-up outgrew its arena');
      if T[K].ForeignFrees > 0 then
        Refuse(UnicodeString(Format('engine image: the engine''s set-up freed %d blocks it did not allocate (state '
          + 'outside the engine)', [T[K].ForeignFrees])));
    end;
    if FReason = '' then
    begin
      for K := 0 to 2 do
      begin
        B0[K] := SlotBase(T[K].Slot);
        B[K] := B0[K];
      end;
      for K := 1 to 2 do
      begin
        DA[K] := PtrInt(PtrUInt(B0[K]) - PtrUInt(B0[0]));
        DT[K] := PtrInt(T[K].TlsBase - T[0].TlsBase);
      end;
      if (DA[1] = DT[1]) and (DA[2] = DT[2]) then Refuse('engine image: the arenas and threadvar blocks moved alike');
      FUsed := Slots[T[0].Slot].Top;
      FLive := Slots[T[0].Slot].Live;
      for K := 1 to 2 do
        if (Slots[T[K].Slot].Top <> FUsed) or (Slots[T[K].Slot].Live <> FLive) then
          Refuse(UnicodeString(Format('engine image: the builds allocated differently (%d bytes in %d blocks, then '
            + '%d in %d)', [FUsed, FLive, Slots[T[K].Slot].Top, Slots[T[K].Slot].Live])));
      if (T[1].DeadLo <> T[0].DeadLo) or (T[2].DeadLo <> T[0].DeadLo) then
        Refuse('engine image: the builds left their nurseries differently');
    end;
    {$IFDEF LINUX}
    if Leaks <> nil then
      Refuse(UnicodeString(Format('engine image: %d word(s) of the program''s globals were set to point into the engine''s '
        + 'memory (the first at $%s)', [Length(Leaks), HexStr(Leaks[0], 16)])));
    {$ENDIF}
    if FReason = '' then
    begin
      { the arena, word by word }
      Odd := 0;
      Msg := '';
      SetLength(FArenaRel, 0);
      SetLength(FArenaTlsRel, 0);
      Off := 0;
      while Off + 8 <= FUsed do
      begin
        if not InDead(Off) then
        begin
          W0 := PPtrUInt(B[0] + Off)^; W1 := PPtrUInt(B[1] + Off)^; W2 := PPtrUInt(B[2] + Off)^;
          if not Classify(PtrInt(W1 - W0), PtrInt(W2 - W0), Kind) then
          begin
            Inc(Odd);
            if Odd <= 4 then Msg := Msg + '; ' + DescribeArena(T[0].Slot, Off);
          end
          else if Kind = 1 then
          begin
            SetLength(FArenaRel, Length(FArenaRel) + 1);
            FArenaRel[High(FArenaRel)] := Off;
          end
          else if Kind = 2 then
          begin
            SetLength(FArenaTlsRel, Length(FArenaTlsRel) + 1);
            FArenaTlsRel[High(FArenaTlsRel)] := Off;
          end;
        end;
        Inc(Off, 8);
      end;
      if Odd > 0 then
        Refuse(UnicodeString(Format('engine image: %d word(s) of the engine''s memory differ between builds', [Odd]))
          + Msg);
    end;
    if FReason = '' then
    begin
      { the registered threadvars, word by word at their real alignment: a whole word restored is classified as the
        arena's are; a word only partly restored cannot hold a pointer, so its restored bytes must agree; a word not
        restored at all must not point into the engine }
      Len := TlsHi - TlsLo;
      SetLength(Covered, Len);
      for I := 0 to High(Ranges) do
        for J := Ranges[I].Lo - TlsLo to Ranges[I].Hi - TlsLo - 1 do Covered[J] := True;
      Odd := 0;
      Msg := '';
      J := -PtrInt((T[0].TlsBase + PtrUInt(TlsLo)) and 7);
      while J < Len do
      begin
        C := 0;
        for X := J to J + 7 do
          if (X >= 0) and (X < Len) and Covered[X] then Inc(C);
        if (C = 8) then
        begin
          W0 := PPtrUInt(@T[0].Tls[J])^; W1 := PPtrUInt(@T[1].Tls[J])^; W2 := PPtrUInt(@T[2].Tls[J])^;
          if not Classify(PtrInt(W1 - W0), PtrInt(W2 - W0), Kind) then
          begin
            Inc(Odd);
            if Odd <= 4 then Msg := Msg + '; ' + DescribeTls(J + TlsLo);
          end
          else if Kind = 1 then
          begin
            SetLength(FTlsArenaRel, Length(FTlsArenaRel) + 1);
            FTlsArenaRel[High(FTlsArenaRel)] := J + TlsLo;
          end
          else if Kind = 2 then
          begin
            SetLength(FTlsTlsRel, Length(FTlsTlsRel) + 1);
            FTlsTlsRel[High(FTlsTlsRel)] := J + TlsLo;
          end;
        end
        else if C > 0 then
        begin
          for X := J to J + 7 do
            if (X >= 0) and (X < Len) and Covered[X] and
               ((T[0].Tls[X] <> T[1].Tls[X]) or (T[0].Tls[X] <> T[2].Tls[X])) then
            begin
              Inc(Odd);
              if Odd <= 4 then Msg := Msg + '; ' + DescribeTls(X + TlsLo);
              Break;
            end;
        end
        else if (J >= 0) and (J + 8 <= Len) and (PPtrUInt(@T[0].Tls[J])^ >= PtrUInt(B0[0])) and
          (PPtrUInt(@T[0].Tls[J])^ < PtrUInt(B0[0]) + FUsed) then
        begin
          Inc(Odd);
          if Odd <= 4 then Msg := Msg + '; unregistered ' + DescribeTls(J + TlsLo);
        end;
        Inc(J, 8);
      end;
      if Odd > 0 then
        Refuse(UnicodeString(Format('engine image: %d threadvar word(s) differ between builds or point into the engine '
          + 'unregistered', [Odd])) + Msg);
    end;
    if FReason = '' then
    begin
      { the image: the first arena's nonzero runs, the nursery's free room left out; the threadvars' ranges }
      FBase0 := PtrUInt(B0[0]);
      FTls0 := T[0].TlsBase;
      FDeadLo := T[0].DeadLo;
      FDeadHi := T[0].DeadHi;
      SetLength(FRunOff, 0);
      SetLength(FRunLen, 0);
      SetLength(FData, 0);
      InRun := False;
      Run0 := 0;
      L := 0;
      Off := 0;
      while Off <= FUsed do
      begin
        if (Off < FUsed) and not InDead(Off) and (B[0][Off] <> 0) then
        begin
          if not InRun then
          begin
            InRun := True;
            Run0 := Off;
          end;
          L := Off + 1;
        end
        else if InRun and ((Off = FUsed) or InDead(Off) or (Off - L >= RUN_GAP)) then
        begin
          InRun := False;
          SetLength(FRunOff, Length(FRunOff) + 1);
          SetLength(FRunLen, Length(FRunLen) + 1);
          FRunOff[High(FRunOff)] := Run0;
          FRunLen[High(FRunLen)] := L - Run0;
          K := Length(FData);
          SetLength(FData, K + Integer(L - Run0));
          Move(B[0][Run0], FData[K], L - Run0);
        end;
        Inc(Off);
      end;
      { the threadvars: each range, to clear on a thread an engine used before; its nonzero runs, to copy }
      SetLength(FClearOff, Length(Ranges));
      SetLength(FClearLen, Length(Ranges));
      for I := 0 to High(Ranges) do
      begin
        FClearOff[I] := Ranges[I].Lo;
        FClearLen[I] := Ranges[I].Hi - Ranges[I].Lo;
      end;
      SetLength(FTlsOff, 0);
      SetLength(FTlsLen, 0);
      SetLength(FTlsData, 0);
      for I := 0 to High(Ranges) do
      begin
        R := Ranges[I];
        InRun := False;
        Run0 := 0;
        L := 0;
        for J := R.Lo - TlsLo to R.Hi - TlsLo do
          if (J < R.Hi - TlsLo) and (T[0].Tls[J] <> 0) then
          begin
            if not InRun then
            begin
              InRun := True;
              Run0 := J;
            end;
            L := J + 1;
          end
          else if InRun and ((J = R.Hi - TlsLo) or (PtrUInt(J) - L >= RUN_GAP)) then
          begin
            InRun := False;
            SetLength(FTlsOff, Length(FTlsOff) + 1);
            SetLength(FTlsLen, Length(FTlsLen) + 1);
            FTlsOff[High(FTlsOff)] := PtrInt(Run0) + TlsLo;
            FTlsLen[High(FTlsLen)] := PtrInt(L - Run0);
            K := Length(FTlsData);
            SetLength(FTlsData, K + Integer(L - Run0));
            Move(T[0].Tls[Run0], FTlsData[K], L - Run0);
          end;
      end;
      FStats.ArenaBytes := FUsed;
      FStats.ImageBytes := Length(FData);
      FStats.Runs := Length(FRunOff);
      FStats.ArenaPointers := Length(FArenaRel) + Length(FArenaTlsRel);
      FStats.ThreadPointers := Length(FTlsArenaRel) + Length(FTlsTlsRel);
      FStats.ThreadBytes := Length(FTlsData);
      for I := 0 to High(FClearLen) do Inc(FStats.ThreadSpan, FClearLen[I]);
    end;
  finally
    { every capture thread tears its engine down and ends; its arena must then be empty }
    for K := 0 to 2 do
      if T[K] <> nil then
      begin
        if T[K].Slot = -2 then
          T[K].Slot := -1
        else
        begin
          if T[K].Release <> nil then RTLEventSetEvent(T[K].Release);
          if not T[K].Suspended then T[K].WaitFor;
        end;
      end;
    for K := 0 to 2 do
      if T[K] <> nil then
      begin
        if T[K].Slot >= 0 then
        begin
          if Slots[T[K].Slot].Live <> 0 then
          begin
            Refuse(UnicodeString(Format('engine image: %d block(s) of the engine''s memory outlived its teardown',
              [Slots[T[K].Slot].Live])));
            Slots[T[K].Slot].State := SLOT_BROKEN;
          end
          else
          begin
            Slots[T[K].Slot].State := SLOT_BUSY;
            ReleaseSlot(T[K].Slot);
          end;
        end;
        if T[K].Captured <> nil then RTLEventDestroy(T[K].Captured);
        if T[K].Release <> nil then RTLEventDestroy(T[K].Release);
        T[K].Free;
      end;
    Warm.Free;
    LeaveCriticalSection(CaptureLock);
  end;
  FStats.CaptureNs := GetNanoseconds - Started;
  FAvailable := FReason = '';
end;

{ the end of what a kept arena holds on to of the nursery's free room, from the arena's base }
function TEngineImage.KeptNurseryEnd: PtrUInt;
begin
  Result := FDeadLo + KEPT_NURSERY;
  if Result > FDeadHi then Result := FDeadHi;
end;

{ a kept arena's bytes from Lo to Hi, between two runs of the image, made the zeros a fresh arena has there. The rest
  of the nursery's free room was zeroed as the arena was kept (RetireSlot) }
procedure TEngineImage.ZeroGap(S: Integer; Lo, Hi: PtrUInt);
begin
  if (Lo <= FDeadLo) and (Hi >= FDeadHi) then
  begin
    FillChar(SlotBase(S)[Lo], KeptNurseryEnd - Lo, 0);
    Lo := FDeadHi;
  end;
  ZeroRange(S, Lo, Hi);
end;

function TEngineImage.Clone(var Err: UnicodeString): Boolean;
var S, I: Integer; Base, Tb: PByte; D, DT: PtrUInt; Src: PByte; K, Done: PtrUInt; Dirty, Kept: Boolean;
begin
  Result := False;
  if not FAvailable then
  begin
    Err := 'engine image not available: ' + FReason;
    Exit;
  end;
  if not WrapperInPlace then
  begin
    Err := 'engine image: the memory manager was replaced after the image was made';
    Exit;
  end;
  if NurseryStart <> nil then
  begin
    Err := 'engine image: the thread has an engine';
    Exit;
  end;
  { what the thread's last engine left in its threadvars goes first: the image overwrites them }
  Dirty := ThreadHadEngine;
  if Dirty then RunThreadvarCleanups;
  S := TakeKeptSlot(Self);
  Kept := S >= 0;
  if not Kept then S := TakeSlot(SLOT_BUSY);
  if S < 0 then
  begin
    Err := 'engine image: no free arena';
    Exit;
  end;
  Base := SlotBase(S);
  Src := @FData[0];
  K := 0;
  Done := 0;
  for I := 0 to High(FRunOff) do
  begin
    { a kept arena still holds what its last engine wrote between the runs }
    if Kept then ZeroGap(S, Done, FRunOff[I]);
    Done := FRunOff[I] + FRunLen[I];
    Move(Src[K], Base[FRunOff[I]], FRunLen[I]);
    Inc(K, FRunLen[I]);
  end;
  if Kept then ZeroGap(S, Done, FUsed);
  Tb := ThreadStateBase;
  D := PtrUInt(Base) - FBase0;
  DT := PtrUInt(Tb) - FTls0;
  for I := 0 to High(FArenaRel) do Inc(PPtrUInt(Base + FArenaRel[I])^, D);
  for I := 0 to High(FArenaTlsRel) do Inc(PPtrUInt(Base + FArenaTlsRel[I])^, DT);
  if Dirty then
    for I := 0 to High(FClearOff) do FillChar((Tb + FClearOff[I])^, FClearLen[I], 0);
  K := 0;
  for I := 0 to High(FTlsOff) do
  begin
    Move(FTlsData[K], (Tb + FTlsOff[I])^, FTlsLen[I]);
    Inc(K, FTlsLen[I]);
  end;
  for I := 0 to High(FTlsArenaRel) do Inc(PPtrUInt(Tb + FTlsArenaRel[I])^, D);
  for I := 0 to High(FTlsTlsRel) do Inc(PPtrUInt(Tb + FTlsTlsRel[I])^, DT);
  Slots[S].Top := FUsed;
  Slots[S].Live := FLive;
  Slots[S].Image := Self;
  System.WriteBarrier;
  Slots[S].State := SLOT_CLONE;
  EngineAttachClone;
  MarkThreadHadEngine;
  InterLockedIncrement64(ClonesMade);
  Result := True;
end;

{$ELSE}

procedure TEngineImage.Capture(Build: TEngineImageBuild; Teardown: TEngineImageTeardown; Data: Pointer);
begin
  FReason := 'engine images are not supported on this platform';
end;

function TEngineImage.Clone(var Err: UnicodeString): Boolean;
begin
  Err := 'engine image not available: ' + FReason;
  Result := False;
end;

{$ENDIF}

constructor TEngineImage.Create(Build: TEngineImageBuild; Teardown: TEngineImageTeardown; Data: Pointer);
begin
  inherited Create;
  Capture(Build, Teardown, Data);
end;

destructor TEngineImage.Destroy;
begin
  {$IFDEF GOCCIA_CLONE_ARENAS}ForgetImage(Self);{$ENDIF}
  inherited Destroy;
end;

initialization
  InitCriticalSection(CaptureLock);
  {$IFDEF GOCCIA_CLONE_ARENAS}
  InitCriticalSection(KeptLock);
  { the manager the wrappers forward to, taken before any thread can call them (InstallWrapper) }
  GetMemoryManager(OldMM);
  {$ENDIF}

end.
