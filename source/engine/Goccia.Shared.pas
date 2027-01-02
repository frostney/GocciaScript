unit Goccia.Shared;
{ Memory shared between engines on different threads: the data blocks of SharedArrayBuffers, atomic
  operations on them, and the waiter lists of Atomics.wait / Atomics.notify.

  Each engine is single-threaded and owns its heap; a SharedArrayBuffer object lives in one engine's heap and
  points at a TSharedBlock outside every heap. A block is reference-counted: each SharedArrayBuffer object
  that refers to it (in any engine) holds one reference, released when that object is collected
  (RegisterSharedBuffer). A block's data never moves: a growable buffer reserves its maximum length up front.

  ES2026 25.2 (SharedArrayBuffer), 25.4 (Atomics), 29 (memory model). The waiter lists follow 25.4.3
  (WaiterList): one critical section guards all of them, which is the spec's critical section per list,
  coarsened. }
{$mode delphiunicode}{$H+}
{$I Goccia.Checks.inc}
{$MINFPCONSTPREC 64}
{$POINTERMATH ON}

interface

uses
  SysUtils, Goccia.Core;

type
  PSharedBlock = ^TSharedBlock;
  TSharedBlock = record
    RefCount: Integer;      { atomic: the buffers and messages that use its bytes }
    Holds: Integer;         { atomic: 1 for those, and 1 for each async waiter, which holds this record alone }
    ByteLength: Int64;      { atomic: a growable buffer's length only grows }
    MaxByteLength: Int64;   { -1: fixed length }
    Data: PByte;            { MaxByteLength (or ByteLength) bytes, zeroed, 16-byte aligned }
    Reserved: Int64;        { the bytes it counts against the memory ceiling (HeapExternalBytes) }
    GrowLock: LongInt;      { atomic: held while a grow zeroes the new bytes and publishes the length }
  end;

{ the tick count a wait of TimeoutMs milliseconds ends at, shared by Atomics.wait and Atomics.waitAsync: High(QWord)
  for an infinite timeout alone, and the tick before it for one past 1e15 ms (some 31,000 years), which no run
  outlives and which would make DCeil and the sum overflow }
function WaitDeadline(TimeoutMs: Double): QWord;
function NewSharedBlock(Len, MaxLen: Int64): PSharedBlock;   { nil when the memory cannot be had }
procedure RetainBlock(B: PSharedBlock);
procedure ReleaseBlock(B: PSharedBlock);
function BlockLength(B: PSharedBlock): Int64; inline;
{ grows B to NewLen (<= MaxByteLength); False if another thread grew it past NewLen first }
function GrowBlock(B: PSharedBlock; NewLen: Int64): Boolean;

{ This engine's SharedArrayBuffer objects: a block reference is released when its object is collected. }
{ room for one more, without which RegisterSharedBuffer must not be called }
procedure ReserveSharedBuffer;
procedure RegisterSharedBuffer(O: PObj; B: PSharedBlock);
{ the engine ends (EngineDone, before its heap goes): the references its objects still hold are released, and the
  thread's async waiters and mailbox go }
procedure SharedDone;

type
  TAtomicOp = (aoAdd, aoAnd, aoExchange, aoOr, aoSub, aoXor);

{ Read-modify-write on the Width-byte (1, 2, 4, 8) integer at P, sequentially consistent; returns the old
  value's bits, zero-extended. 1- and 2-byte cells use a compare-and-swap on their aligned 4-byte word. }
function AtomicRMW(P: PByte; Width: Integer; Op: TAtomicOp; Operand: QWord): QWord;
function AtomicCompareExchange(P: PByte; Width: Integer; Expected, Replacement: QWord): QWord;
function AtomicLoad(P: PByte; Width: Integer): QWord;
procedure AtomicStore(P: PByte; Width: Integer; V: QWord);

type
  TWaitResult = (wrOk, wrNotEqual, wrTimedOut);
  { evaluated inside the waiter-list critical section: True if the cell still holds the expected value }
  TWaitCheck = function(Data: Pointer): Boolean;
  TAsyncEventWait = procedure(AEvent: PRTLEvent; ATimeoutMs: Cardinal);

{ Atomics.wait: suspends the calling thread on (Block, ByteIndex) if Check holds, until notified or
  TimeoutMs passes. TimeoutMs is +Infinity or >= 0 (25.4.13: NaN is +Infinity, a negative time 0).
  When InterruptWord is set, end the wait once the engine raises that flag, and wait through AWait when it is given
  (the run's wait, which the deadline's timer ends as it raises the flag). The caller delivers the abort. }
function SharedWait(Block: PSharedBlock; ByteIndex: Int64; Check: TWaitCheck; CheckData: Pointer;
  TimeoutMs: Double; InterruptWord: PLongInt; AWait: TAsyncEventWait = nil): TWaitResult;
{ Atomics.waitAsync: adds an async waiter for this thread with Token if Check holds (wrOk), else wrNotEqual.
  A notify posts Token to this thread's mailbox (SharedAsyncPoll). }
function SharedWaitAsyncAdd(Block: PSharedBlock; ByteIndex: Int64; Check: TWaitCheck; CheckData: Pointer;
  Token: Integer): TWaitResult;
{ removes this thread's async waiter Token if it is still waiting (its timeout fired first): True if removed }
function SharedAsyncCancel(Token: Integer): Boolean;

{ waits up to TimeoutMs for this thread's async waiters to be notified; returns their tokens }
function SharedAsyncPoll(TimeoutMs: Cardinal; AWait: TAsyncEventWait): TBoundArray;
{ the first Count of those tokens are settled. Until then they stay: refused memory for a promise's settling, the next
  poll has its token again }
procedure SharedAsyncTaken(Count: Integer);
{ whether an async waiter of this thread was notified and not yet polled for }
function SharedAsyncNotified: Boolean;
{ while a host that runs pending work in steps waits for every kind of work at once, a notified async waiter of this
  thread sets its event E too; nil once it waits no longer }
procedure SharedAsyncAlsoWakes(E: PRTLEvent);
{ the tokens of this thread's async waiters on blocks that no buffer and no message uses any more: nothing can notify
  them }
function SharedAsyncUnreachable: TBoundArray;
{ drops this thread's async waiters and notifications without settling their promises }
procedure SharedAsyncDiscard;
{ Atomics.notify: wakes up to Count (negative: all) waiters on (Block, ByteIndex), oldest first, sync and
  async alike; returns how many it woke }
function SharedNotify(Block: PSharedBlock; ByteIndex: Int64; Count: Int64): Int64;

implementation

uses
  Math, Goccia.CriticalSections, Goccia.ThreadCleanupRegistry,
  Goccia.TimingUtils, Goccia.ThreadState;

function WaitDeadline(TimeoutMs: Double): QWord;
const LongestWaitMs = 1e15;
begin
  if IsInfinite(TimeoutMs) then Exit(High(QWord));
  if TimeoutMs > LongestWaitMs then Exit(High(QWord) - 1);
  if TimeoutMs <= 0 then Exit(GetTickMilliseconds);
  Result := GetTickMilliseconds + QWord(Trunc(DCeil(TimeoutMs)));
end;

{ ---------------- blocks ---------------- }

function NewSharedBlock(Len, MaxLen: Int64): PSharedBlock;
var Cap: Int64; Raw: PByte;
begin
  Result := nil;
  if MaxLen >= 0 then Cap := MaxLen else Cap := Len;
  if (Len < 0) or (Cap < Len) or (Cap > High(PtrInt) - 64) then Exit;
  Raw := nil;
  try
    Raw := AllocMem(Cap + 1);   { +1: a zero-length block still has an address }
    if Raw = nil then Exit;
    New(Result);
  except
    on EOutOfMemory do   { the caller throws a RangeError (25.2.2.1 CreateByteDataBlock) }
    begin
      FreeMem(Raw);
      Exit(nil);
    end;
  end;
  Result^.RefCount := 1;
  Result^.Holds := 1;
  Result^.GrowLock := 0;
  Result^.ByteLength := Len;
  Result^.MaxByteLength := MaxLen;
  Result^.Data := Raw;
  Result^.Reserved := Cap + 1;
  HeapExternalAdd(Result^.Reserved);
end;

procedure RetainBlock(B: PSharedBlock);
begin
  InterLockedIncrement(B^.RefCount);
end;

procedure ReleaseHold(B: PSharedBlock);
begin
  if AtomicDecrementInt32(B^.Holds) = 0 then Dispose(B);
end;

procedure ReleaseBlock(B: PSharedBlock);
begin
  { fenced: another agent's last access to the block happens before this free }
  if AtomicDecrementInt32(B^.RefCount) = 0 then
  begin
    HeapExternalAdd(-B^.Reserved);
    FreeMem(B^.Data);
    B^.Data := nil;
    ReleaseHold(B);
  end;
end;

function BlockLength(B: PSharedBlock): Int64; inline;
begin
  Result := InterlockedCompareExchange64(B^.ByteLength, 0, 0);
end;

{ the new bytes are zero (25.2.2.3 HostGrowSharedArrayBuffer): zeroed before the length that exposes them is
  published, since native code (FFI) can write past the length into the reserved bytes; the grows of one block are
  serialized so that no grow zeroes bytes another has already exposed }
function GrowBlock(B: PSharedBlock; NewLen: Int64): Boolean;
var Cur: Int64;
begin
  while InterlockedCompareExchange(B^.GrowLock, 1, 0) <> 0 do ThreadSwitch;
  try
    Cur := BlockLength(B);
    if NewLen < Cur then Exit(False);
    if NewLen > Cur then
    begin
      FillChar((B^.Data + Cur)^, NewLen - Cur, 0);
      InterlockedExchange64(B^.ByteLength, NewLen);
    end;
    Result := True;
  finally
    InterlockedExchange(B^.GrowLock, 0);
  end;
end;

{ ---------------- this engine's SharedArrayBuffer objects ---------------- }

threadvar
  SharedObjs: array of PObj;
  SharedBlocks: array of PSharedBlock;
  SharedCount: Integer;

procedure SharedFinalizeHook;
var I, J: Integer; P: Pointer;
begin
  J := 0;
  for I := 0 to SharedCount - 1 do
  begin
    P := SharedObjs[I];
    if GCSurvives(P) then
    begin
      SharedObjs[J] := PObj(P);
      SharedBlocks[J] := SharedBlocks[I];
      Inc(J);
    end
    else
      ReleaseBlock(SharedBlocks[I]);
  end;
  SharedCount := J;
end;

procedure ReserveSharedBuffer;
begin
  if SharedCount = Length(SharedObjs) then
  begin
    SetLength(SharedBlocks, SharedCount * 2 + 16);
    { last: it is asked for the room }
    SetLength(SharedObjs, SharedCount * 2 + 16);
  end;
end;

procedure RegisterSharedBuffer(O: PObj; B: PSharedBlock);
begin
  SharedObjs[SharedCount] := O;
  SharedBlocks[SharedCount] := B;
  Inc(SharedCount);
  AddGCFinalizeHook(@SharedFinalizeHook);
end;


{ ---------------- atomics ---------------- }

function Width4Mask(Shift, Width: Integer): Cardinal; inline;
begin
  if Width = 1 then Result := Cardinal($FF) shl Shift else Result := Cardinal($FFFF) shl Shift;
end;

function Apply(Op: TAtomicOp; Old, Operand: QWord): QWord; inline;
begin
  case Op of
    aoAdd: Result := Old + Operand;
    aoSub: Result := Old - Operand;
    aoAnd: Result := Old and Operand;
    aoOr: Result := Old or Operand;
    aoXor: Result := Old xor Operand;
  else Result := Operand;
  end;
end;

{ 1- and 2-byte cells: a CAS on the aligned 4-byte word that holds them }
function SubWordUpdate(P: PByte; Width: Integer; Op: TAtomicOp; Operand: QWord; IsCAS: Boolean;
  Expected: QWord): QWord;
var W: PLongInt; Shift: Integer; Mask: Cardinal; Old, New_: LongInt; Cell, NewCell: Cardinal;
begin
  W := PLongInt(PtrUInt(P) and not PtrUInt(3));
  Shift := (PtrUInt(P) and 3) * 8;
  Mask := Width4Mask(Shift, Width);
  repeat
    Old := W^;
    Cell := (Cardinal(Old) and Mask) shr Shift;
    if IsCAS then
    begin
      if Cell <> (Cardinal(Expected) and (Mask shr Shift)) then Exit(Cell);
      NewCell := Cardinal(Operand);
    end
    else
      NewCell := Cardinal(Apply(Op, Cell, Operand));
    New_ := LongInt((Cardinal(Old) and not Mask) or ((NewCell shl Shift) and Mask));
  until InterlockedCompareExchange(W^, New_, Old) = Old;
  Result := Cell;
end;

function AtomicRMW(P: PByte; Width: Integer; Op: TAtomicOp; Operand: QWord): QWord;
var Old32, New32: LongInt; Old64, New64: Int64;
begin
  case Width of
    1, 2: Result := SubWordUpdate(P, Width, Op, Operand, False, 0);
    4:
      repeat
        Old32 := PLongInt(P)^;
        New32 := LongInt(Cardinal(Apply(Op, Cardinal(Old32), Operand)));
        Result := Cardinal(Old32);
      until InterlockedCompareExchange(PLongInt(P)^, New32, Old32) = Old32;
  else
    repeat
      Old64 := PInt64(P)^;
      New64 := Int64(Apply(Op, QWord(Old64), Operand));
      Result := QWord(Old64);
    until InterlockedCompareExchange64(PInt64(P)^, New64, Old64) = Old64;
  end;
end;

function AtomicCompareExchange(P: PByte; Width: Integer; Expected, Replacement: QWord): QWord;
begin
  case Width of
    1, 2: Result := SubWordUpdate(P, Width, aoExchange, Replacement, True, Expected);
    4: Result := Cardinal(InterlockedCompareExchange(PLongInt(P)^, LongInt(Cardinal(Replacement)),
         LongInt(Cardinal(Expected))));
  else Result := QWord(InterlockedCompareExchange64(PInt64(P)^, Int64(Replacement), Int64(Expected)));
  end;
end;

function AtomicLoad(P: PByte; Width: Integer): QWord;
begin
  { an aligned load is atomic on x86-64; the barrier orders it after earlier stores (seq_cst) }
  ReadWriteBarrier;
  case Width of
    1: Result := P^;
    2: Result := PWord(P)^;
    4: Result := PCardinal(P)^;
  else Result := InterlockedCompareExchange64(PInt64(P)^, 0, 0);
  end;
  ReadWriteBarrier;
end;

procedure AtomicStore(P: PByte; Width: Integer; V: QWord);
begin
  case Width of
    1, 2: SubWordUpdate(P, Width, aoExchange, V, False, 0);
    4: InterLockedExchange(PLongInt(P)^, LongInt(Cardinal(V)));
  else InterLockedExchange64(PInt64(P)^, Int64(V));
  end;
end;

{ ---------------- waiters ---------------- }

type
  PWaiter = ^TWaiter;
  PMailbox = ^TMailbox;
  TMailbox = record
    Event: PRTLEvent;
    Done: TBoundArray;   { tokens of notified async waiters, guarded by WaitLock }
    DoneCount: Integer;
    AlsoWakes: PRTLEvent;   { SharedAsyncAlsoWakes' event, guarded by WaitLock }
  end;

  TWaiter = record
    Block: PSharedBlock;
    ByteIndex: Int64;
    Event: PRTLEvent;     { a sync waiter's }
    Notified: Boolean;
    Next: PWaiter;
    Mailbox: PMailbox;    { an async waiter's owner; nil for a sync waiter }
    Token: Integer;
  end;

var
  WaitLock: TRTLCriticalSection;
  WaitHead, WaitTail: PWaiter;   { all waiters, oldest first }

threadvar
  { where the notifies of this engine's Atomics.waitAsync waiters arrive }
  MyMailbox: PMailbox;

function Mailbox: PMailbox;
var M: PMailbox;
begin
  if MyMailbox = nil then
  begin
    New(M);
    M^.Done := nil;
    M^.DoneCount := 0;
    M^.AlsoWakes := nil;
    try
      M^.Event := RTLEventCreate;
    except
      Dispose(M);
      raise;
    end;
    MyMailbox := M;
  end;
  Result := MyMailbox;
end;

procedure Unlink(W: PWaiter);
var P, Prev: PWaiter;
begin
  Prev := nil; P := WaitHead;
  while (P <> nil) and (P <> W) do begin Prev := P; P := P^.Next; end;
  if P = nil then Exit;
  if Prev = nil then WaitHead := W^.Next else Prev^.Next := W^.Next;
  if WaitTail = W then WaitTail := Prev;
end;

{ an async waiter taken off the list, under WaitLock }
procedure FreeAsyncWaiter(W: PWaiter);
begin
  Unlink(W);
  ReleaseHold(W^.Block);
  Dispose(W);
end;

function SharedWait(Block: PSharedBlock; ByteIndex: Int64; Check: TWaitCheck; CheckData: Pointer;
  TimeoutMs: Double; InterruptWord: PLongInt; AWait: TAsyncEventWait): TWaitResult;
const InterruptCheckMs = 10;
  { the longest one wait for the event: a far deadline is waited for in pieces }
  LongestWaitPieceMs = 1000000;
var W: TWaiter; Ms: Cardinal; Deadline, Now_: QWord; Notified: Boolean;
begin
  { nothing asks for memory with the lock held: refused it, every other agent would wait for the lock without end }
  W.Event := RTLEventCreate;
  EnterCriticalSection(WaitLock);
  if not Check(CheckData) then
  begin
    LeaveCriticalSection(WaitLock);
    RTLEventDestroy(W.Event);
    Exit(wrNotEqual);
  end;
  W.Block := Block; W.ByteIndex := ByteIndex; W.Notified := False; W.Next := nil; W.Mailbox := nil; W.Token := 0;
  if WaitTail = nil then WaitHead := @W else WaitTail^.Next := @W;
  WaitTail := @W;
  LeaveCriticalSection(WaitLock);
  Deadline := WaitDeadline(TimeoutMs);
  repeat
    EnterCriticalSection(WaitLock);
    Notified := W.Notified;
    LeaveCriticalSection(WaitLock);
    if Notified then Break;
    if (InterruptWord <> nil) and (InterruptWord^ <> 0) then Break;
    Now_ := GetTickMilliseconds;
    if Now_ >= Deadline then Break;
    {$IFDEF GOCCIA_NO_THREADS}
    { no other agent can notify on a host without threads, and its events do not wait: the time passes asleep }
    if Deadline - Now_ > LongestWaitPieceMs then Ms := LongestWaitPieceMs else Ms := Deadline - Now_;
    Sleep(Ms);
    {$ELSE}
    if (InterruptWord = nil) and (Deadline = High(QWord)) then RTLEventWaitFor(W.Event)
    else
    begin
      if Deadline - Now_ > LongestWaitPieceMs then Ms := LongestWaitPieceMs else Ms := Deadline - Now_;
      if (InterruptWord <> nil) and (Ms > InterruptCheckMs) then Ms := InterruptCheckMs;
      if (InterruptWord <> nil) and Assigned(AWait) then AWait(W.Event, Ms) else RTLEventWaitFor(W.Event, Ms);
    end;
    {$ENDIF}
  until False;
  EnterCriticalSection(WaitLock);
  if W.Notified then Result := wrOk
  else
  begin
    Unlink(@W);
    Result := wrTimedOut;
  end;
  LeaveCriticalSection(WaitLock);
  RTLEventDestroy(W.Event);
end;

function SharedWaitAsyncAdd(Block: PSharedBlock; ByteIndex: Int64; Check: TWaitCheck; CheckData: Pointer;
  Token: Integer): TWaitResult;
var W: PWaiter; M: PMailbox; Room, Old: TBoundArray; I: Integer;
begin
  M := Mailbox;
  { a place for every token up to this one, so that a notify, which another agent may make, asks for no memory. Only
    this thread changes the length }
  Room := nil;
  if Token >= Length(M^.Done) then SetLength(Room, Token * 2 + 8);
  New(W);
  EnterCriticalSection(WaitLock);
  if Room <> nil then
  begin
    for I := 0 to M^.DoneCount - 1 do Room[I] := M^.Done[I];
    Old := M^.Done;
    M^.Done := Room;
  end;
  if not Check(CheckData) then
  begin
    LeaveCriticalSection(WaitLock);
    Dispose(W);
    Exit(wrNotEqual);
  end;
  W^.Block := Block; W^.ByteIndex := ByteIndex; W^.Event := nil; W^.Notified := False; W^.Next := nil;
  W^.Mailbox := M; W^.Token := Token;
  { the script may drop the buffer while the wait goes on: its bytes go, and no other block takes this one's address,
    by which a notify finds its waiters }
  InterLockedIncrement(Block^.Holds);
  if WaitTail = nil then WaitHead := W else WaitTail^.Next := W;
  WaitTail := W;
  LeaveCriticalSection(WaitLock);
  Result := wrOk;
end;

function SharedAsyncCancel(Token: Integer): Boolean;
var P: PWaiter; M: PMailbox;
begin
  M := Mailbox;
  Result := False;
  EnterCriticalSection(WaitLock);
  P := WaitHead;
  while P <> nil do
  begin
    if (P^.Mailbox = M) and (P^.Token = Token) then
    begin
      FreeAsyncWaiter(P);
      Result := True;
      Break;
    end;
    P := P^.Next;
  end;
  LeaveCriticalSection(WaitLock);
end;

function SharedAsyncPoll(TimeoutMs: Cardinal; AWait: TAsyncEventWait): TBoundArray;
var M: PMailbox; I: Integer;
begin
  M := Mailbox;
  if (TimeoutMs > 0) and not SharedAsyncNotified then AWait(M^.Event, TimeoutMs);
  EnterCriticalSection(WaitLock);
  try
    SetLength(Result, M^.DoneCount);
    for I := 0 to M^.DoneCount - 1 do Result[I] := M^.Done[I];
  finally
    LeaveCriticalSection(WaitLock);
  end;
end;

procedure SharedAsyncTaken(Count: Integer);
var M: PMailbox; I: Integer;
begin
  M := MyMailbox;
  if (M = nil) or (Count = 0) then Exit;
  EnterCriticalSection(WaitLock);
  Dec(M^.DoneCount, Count);
  for I := 0 to M^.DoneCount - 1 do M^.Done[I] := M^.Done[I + Count];
  LeaveCriticalSection(WaitLock);
end;

function SharedAsyncNotified: Boolean;
begin
  if MyMailbox = nil then Exit(False);
  EnterCriticalSection(WaitLock);
  Result := MyMailbox^.DoneCount > 0;
  LeaveCriticalSection(WaitLock);
end;

procedure SharedAsyncAlsoWakes(E: PRTLEvent);
begin
  if MyMailbox = nil then Exit;
  EnterCriticalSection(WaitLock);
  MyMailbox^.AlsoWakes := E;
  LeaveCriticalSection(WaitLock);
end;

function SharedAsyncUnreachable: TBoundArray;
var P: PWaiter; N: Integer;
begin
  Result := nil;
  if MyMailbox = nil then Exit;
  N := 0;
  EnterCriticalSection(WaitLock);
  try
    P := WaitHead;
    while P <> nil do
    begin
      if (P^.Mailbox = MyMailbox) and (InterlockedCompareExchange(P^.Block^.RefCount, 0, 0) = 0) then
      begin
        if N = Length(Result) then SetLength(Result, N * 2 + 8);
        Result[N] := P^.Token;
        Inc(N);
      end;
      P := P^.Next;
    end;
  finally
    LeaveCriticalSection(WaitLock);
  end;
  SetLength(Result, N);
end;

function SharedNotify(Block: PSharedBlock; ByteIndex: Int64; Count: Int64): Int64;
var P, Nx: PWaiter; M: PMailbox;
begin
  Result := 0;
  EnterCriticalSection(WaitLock);
  try
    P := WaitHead;
    while (P <> nil) and ((Count < 0) or (Result < Count)) do
    begin
      Nx := P^.Next;
      if (P^.Block = Block) and (P^.ByteIndex = ByteIndex) then
      begin
        if P^.Mailbox <> nil then
        begin
          { an async waiter: hand its token to the owning thread }
          M := P^.Mailbox;
          { SharedWaitAsyncAdd made the place }
          M^.Done[M^.DoneCount] := P^.Token;
          Inc(M^.DoneCount);
          RTLEventSetEvent(M^.Event);
          if M^.AlsoWakes <> nil then RTLEventSetEvent(M^.AlsoWakes);
          FreeAsyncWaiter(P);
        end
        else
        begin
          Unlink(P);
          P^.Notified := True;
          RTLEventSetEvent(P^.Event);
        end;
        Inc(Result);
      end;
      P := Nx;
    end;
  finally
    LeaveCriticalSection(WaitLock);
  end;
end;

{ this thread's mailbox goes, with its async waiters still in the list (their promises are the ending engine's) }
procedure SharedAsyncDiscard;
var P, Nx: PWaiter; M: PMailbox;
begin
  M := MyMailbox;
  if M = nil then Exit;
  EnterCriticalSection(WaitLock);
  P := WaitHead;
  while P <> nil do
  begin
    Nx := P^.Next;
    if P^.Mailbox = M then FreeAsyncWaiter(P);
    P := Nx;
  end;
  LeaveCriticalSection(WaitLock);
  RTLEventDestroy(M^.Event);
  M^.Done := nil;
  Dispose(M);
  MyMailbox := nil;
end;

procedure SharedDone;
var I: Integer;
begin
  for I := 0 to SharedCount - 1 do ReleaseBlock(SharedBlocks[I]);
  SharedCount := 0;
  SharedObjs := nil;
  SharedBlocks := nil;
  SharedAsyncDiscard;
end;

{ the managed threadvars of this unit, released when the thread ends (Goccia.ThreadCleanupRegistry): FPC does not
  finalize a threadvar, and every engine thread leaves its strings, arrays and objects behind otherwise }
procedure GocciaSharedThreadvarCleanup;
begin
  SharedObjs := nil;
  SharedBlocks := nil;
  SharedAsyncDiscard;
end;

initialization
  {$I Goccia.Shared.ThreadState.inc}
  RegisterThreadvarCleanup(@GocciaSharedThreadvarCleanup);
  InitCriticalSection(WaitLock);

finalization
  { this unit finalizes before Goccia.ThreadCleanupRegistry, whose finalization runs GocciaSharedThreadvarCleanup on
    the main thread: release the main thread's mailbox while WaitLock still exists }
  SharedAsyncDiscard;
  DoneCriticalSection(WaitLock);

end.
