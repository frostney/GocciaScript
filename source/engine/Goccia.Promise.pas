unit Goccia.Promise;
{ Promise objects, their jobs and the microtask queue (ES2026 27.2), and the await machinery of async functions
  (27.7).

  A promise is an okPromise object: Aux1 the result, Aux2 its reactions (undefined, one reaction, or a chain of
  them, Goccia.ValueChain, so that adding one copies none of the others: #3715; once rejected, an integer when an entry
  gave it to the host or a look found it held, THostHolds. That the host ever had a handle of it, as a function's
  argument, is HostHadHandle), Pad the state, OFlags bit 1 [[PromiseIsHandled]], bit 2 in the global's outstanding
  rejected promises (HTML 8.1.4.7) and bit 4 its unhandledrejection event canceled (ADR 0282).
  A reaction is a value array [kind, onFulfilled, onRejected, capability]. The capability is undefined (none),
  a promise object (a capability of %Promise% itself, settled directly: no resolving functions are made), or a
  value array [promise, resolve, reject] from NewPromiseCapability of another constructor. An await reaction
  holds the suspended async function instead of handlers and resumes it.
  Jobs are quads [kind, a, b, c] in a chain of segments of JOB_SEG_JOBS jobs each, so queueing a job allocates
  nothing until a segment fills, and then only one small segment: the queue never copies what it holds, and its
  growth is a cell as small as the nursery's, which the memory limit's collections test as any other (#3669). A
  promise settled with several reactions queues one quad for all of them, [jkReactions, its reaction chain, value,
  state], whose reactions run one job each, in order, before the quad leaves the queue: settling allocates nothing
  however many reactions wait, and JobCount counts each reaction. }
{$mode delphiunicode}{$H+}
{$I Goccia.Checks.inc}
{$MINFPCONSTPREC 64}
{$POINTERMATH ON}
{$Q-}{$R-}

interface

uses
  Goccia.Core;

procedure InitPromise;
function RunMicrotasks: Boolean;
{ 27.2.1.9 HostPromiseRejectionTracker, as a host that reports at the end of a run: the reason of the first promise
  rejected with no handler that still has none (False when every rejection was handled) }
function TakeUnhandledRejection(var Reason: TValue): Boolean;
{ the test runner's attribution of host work to the describe body, hook or test that left it (GocciaTestRunner's
  per-unit accounting): RejectionMark counts the promises rejected without a handler so far, TakeRejections removes
  those tracked since a mark and returns them (an opaque list), FirstUnhandledOf goes through such a list for the first
  promise that is rejected, has no handler and had no report of it canceled, takes it and those before it off the list
  and gives its reason, so that the next call goes on behind it; with
  JobErrorsToHost a queued callback that throws is recorded (TakeJobErrors, which gives the first and drops the rest)
  instead of ending the run; DiscardJobs drops every queued job }
function RejectionMark: Integer;
function TakeRejections(From: Integer): TValue;
function FirstUnhandledOf(List: TValue; var Reason: TValue): Boolean;
function TakeJobErrors(out First: TValue): Boolean;
procedure DiscardJobs;
{ drops, without running them, the jobs queued after the oldest Keep }
procedure DiscardJobsAfter(Keep: Integer);
type
  { whether the host holds the promise P: it can still ask what became of it, so P is not one that nothing handled yet
    (ADR 0444). APlace is where it was found to hold P the last time, -1 for nowhere, and where it is found now }
  THostHolds = function(P: TValue; var APlace: Int32): Boolean of object;
{ clears unhandled rejections without allocating the report that TakeRejections returns, and the rejection events
  not yet fired. ForgetRejections says which stay tracked }
procedure DiscardRejections(const AHolds: THostHolds);
{ HTML 8.1.6.4 HostPromiseRejectionTracker and 8.1.4.7 "notify about rejected promises", for a host whose global object
  fires unhandledrejection and rejectionhandled (ADR 0282). With SetRejectionEvents on, a promise rejected with no
  handler joins the about-to-be-notified list, and one in the outstanding set that gets a handler queues a
  rejectionhandled task. RejectionCheckpoint, at the end of a microtask checkpoint, moves the list into a task;
  TakeRejectionTask takes the oldest task, a list of promises to notify about, which NextRejected takes one by one, or
  the promise now handled.
  MarkRejectionNotified records what the notification found: a promise still unhandled is outstanding, and one whose
  unhandledrejection event was canceled no longer fails the run (TakeUnhandledRejection, FirstUnhandledOf skip it).
  RejectionsPending is whether the list or the tasks hold anything yet to notify about.
  DiscardRejectionTasks drops the list and the tasks. }
procedure SetRejectionEvents(On: Boolean);
procedure RejectionCheckpoint;
function RejectionsPending: Boolean;
function TakeRejectionTask(var Task: TValue): Boolean;
function NextRejected(Task: TValue; out P: TValue): Boolean;
function PromiseIsHandled(P: TValue): Boolean;
procedure MarkRejectionNotified(P: TValue; Canceled: Boolean);
procedure DiscardRejectionTasks;
{ the jobs queued and not yet run }
function PendingJobCount: Integer;
{ the first exception a queued callback threw that was kept (JobErrorsToHost), taken off the list; False for none }
function TakeJobError(out E: TValue): Boolean;
function JobErrorHeld: Boolean;
{ whether E is one of those. AFrom is where the search starts and where it found it, 0 at first }
function JobErrorIs(E: TValue; var AFrom: Integer): Boolean;
{ the first promise rejected with no handler, as TakeUnhandledRejection finds it, that the host does not hold. It is no
  longer tracked, nor are those before it that no longer count: a host that runs pending work in steps reports each once }
function TakeFirstRejection(const AHolds: THostHolds; out Reason: TValue): Boolean;
{ TakeFirstRejection for a caller that takes them all: each call goes on where the one before it stopped, or starts at
  the first again after StartRejectionWalk or when something else moved the rejections meanwhile, such as a walk of an
  event loop inside this one. False at the end, and the next call starts at the first. The one it finds stays tracked
  until TakeFoundRejection, which comes before anything else touches the rejections: a caller that has no memory to tell
  of it leaves it for the next walk }
function FindNextRejection(const AHolds: THostHolds; out Reason: TValue): Boolean;
procedure TakeFoundRejection;
procedure StartRejectionWalk;
{ whether TakeFirstRejection would find one; those that no longer count are forgotten, so that a host whose scripts handle
  their rejections late keeps no list of them }
function RejectionLeft(const AHolds: THostHolds): Boolean;
{ the tracked rejections forgotten, but not that of a promise that the host holds, or that it held at an earlier look and
  let go of: it is told of those (AHolds nil: all are). The events about them still fire }
procedure ForgetRejections(const AHolds: THostHolds);
{ P's alone. TakeRejection: False when nobody is to be told of it, or somebody was }
procedure ForgetRejection(P: TValue);
function TakeRejection(P: TValue; out Reason: TValue): Boolean;
{ the host gets a new handle of P: HostHadHandle is true from now on, and from the second one on HostHadHandles }
procedure NoteHandle(P: TValue); inline;
function HostHadHandle(P: TValue): Boolean; inline;
function HostHadHandles(P: TValue): Boolean; inline;
{ the host gets P as the result of an entry, so that its rejection stays when a later entry ends with a limit }
procedure NoteGiven(P: TValue);
{ P's rejection, made or still to come, is the host's: no longer reported as one without a handler, by event or error }
procedure MarkRejectionHandled(P: TValue);
threadvar
  JobErrorsToHost: Boolean;
  { while a test file's suites are collected, a recorded job error drops the jobs behind it (the runner's own work
    is not queued yet), and the host the pending timers, fetch tasks and waiting imports too, before the next runs }
  JobErrorsDropWork: Boolean;
  JobErrorDropsTimers, JobErrorDropsHostTasks: Boolean;
{ memory for more jobs, so that the next ones are queued without asking for any: a promise's resolving function that is
  refused it has been called, and cannot be called again }
procedure ReserveJobRoom;
{ a pending promise of this engine, and settling one from native code (Goccia.Atomics' waitAsync) }
function NewPendingPromise: TValue;
procedure ResolvePendingPromise(P, V: TValue);
function IsPromiseValue(V: TValue): Boolean;
procedure RejectPendingPromise(P, Reason: TValue);
{ whether P stays pending because an exception of the host's ended what would have rejected it }
function PromiseCutShort(P: TValue): Boolean;
{ P is one of those from now on }
procedure CutPromiseShort(P: TValue);
var
  { called when an exception (the system had no memory) leaves a reaction's job, which does not run again: with the async
    generator whose await the job was to resume, or the handler it ran. It allocates nothing }
  ReactionStopped: procedure(Target: TValue) = nil;
{ 0 pending, 1 fulfilled, 2 rejected; the result (value or reason) once settled }
function PromiseStatus(P: TValue; var Result_: TValue): Integer;
{ a job that calls F with no arguments, after the current job (Goccia.Modules: import()'s loading) }
procedure EnqueueCallback(F: TValue);
{ the same in the async context Ctx, a value GetAsyncContext gave }
procedure EnqueueCallbackIn(F, Ctx: TValue);
{ 27.2.5.4.1 PerformPromiseThen(P, OnF, OnR, Cap) for a promise P of this engine; Cap a pending promise
  (Goccia.ShadowRealm's importValue) }
procedure PromiseThenNative(P, OnF, OnR, Cap: TValue);
{ a native that carries the value Data (its Aux1), which it reads with SelfData before it calls anything else }
function NewDataNative(Fn: TNativeFn; Length: Integer; Data: TValue): TValue;
function SelfData: TValue; inline;
{ %AsyncGeneratorPrototype%.next as the engine made it, whatever a script put in its place }
function AsyncGeneratorNext: TValue; noinline;
{ the async context (the AsyncContext proposal's snapshot, a host's value: node:async_hooks' store map): a
  promise reaction made by then or await keeps the one current when it was made and runs in it }
function GetAsyncContext: TValue;
procedure SetAsyncContext(V: TValue);
{ the context as an entry of the host's finds it, for the one that a limit or a stop request ends in the middle of a
  callback: no script code runs after that to put it back }
procedure KeepAsyncContext;
procedure RestoreAsyncContext;

implementation

uses
  SysUtils, Math, Goccia.Error.Messages, Goccia.Instructions, Goccia.VM, Goccia.Builtins, Goccia.Weak,
  Goccia.ValueChain, Goccia.ThreadState;

const
  okPromise = 20;
  psPending = 0; psFulfilled = 1; psRejected = 2;
  { a promise's OFlags: [[PromiseIsHandled]], in the outstanding rejected promises set, its report canceled,
    PromiseCutShort, HostHadHandle, HostHadHandles }
  pfHandled = 1; pfOutstanding = 2; pfReportCanceled = 4; pfCutShort = 16; pfHadHandle = 32; pfHadHandles = 128;
  rkThen = 0; rkAwait = 1;
  jkReaction = 1; jkThenable = 2; jkCallback = 3; jkReactions = 4;
  { a job segment: slot 0 the next segment (undefined for none), then JOB_SEG_JOBS quads, 4,088 bytes in all, so
    that it starts in a nursery of 64 KiB (a sixteenth of it, AllocCell) }
  JOB_SEG_JOBS = 127;
  JOB_SEG_SLOTS = 1 + 4 * JOB_SEG_JOBS;

type
  TArgs = PValue;

threadvar
  { Jobs the oldest segment, JobTail the newest, JobSpare one drained segment kept for the next growth }
  PromiseProto, PromiseCtor, ThenFn, AsyncGenNextFn, Jobs, JobTail, JobSpare, Scratch: TValue;
  AsyncCtx: TValue;
  { KeepAsyncContext's }
  EntryAsyncCtx: TValue;
  AsyncCtxRootedGen: Integer;
  { JobHead the first quad's index in Jobs (JOB_SEG_JOBS once Jobs is drained), JobTailN the quads in JobTail,
    JobCount the jobs in all (a jkReactions quad's reactions left each count) }
  JobHead, JobTailN, JobCount: Integer;
  AtomThen, AtomResolve: PStr;

function Arg(Args: TArgs; Argc, I: Integer): TValue; inline;
begin
  if I <= Argc then Result := Args[I] else Result := VUndefined;
end;

function IsPromise(V: TValue): Boolean; inline;
begin
  Result := IsObject(V) and (ObjOf(V)^.OKind = okPromise);
end;

function IsPromiseValue(V: TValue): Boolean;
begin
  Result := IsPromise(V);
end;

{ the exception a failed call left behind, cleared so execution goes on }
function TakePending: TValue;
begin
  Result := Pending;
  Pending := VUndefined;
end;

function VA(V: TValue): PValueArray; inline;
begin
  Result := PValueArray(PtrOf(V));
end;

function NewQuad(A, B, C, D: TValue): TValue;
var Q: PValueArray;
begin
  PushRoot(A); PushRoot(B); PushRoot(C); PushRoot(D);
  Q := NewValueArray(4);
  Q^.Len := 4;
  Q^.Data[0] := RootAt(TempTop - 4); Q^.Data[1] := RootAt(TempTop - 3);
  Q^.Data[2] := RootAt(TempTop - 2); Q^.Data[3] := RootAt(TempTop - 1);
  PopRoots(4);
  Result := MkPtr(Q);
end;

function NewQuint(A, B, C, D, E: TValue): TValue;
var Q: PValueArray;
begin
  PushRoot(A); PushRoot(B); PushRoot(C); PushRoot(D); PushRoot(E);
  Q := NewValueArray(5);
  Q^.Len := 5;
  Q^.Data[0] := RootAt(TempTop - 5); Q^.Data[1] := RootAt(TempTop - 4); Q^.Data[2] := RootAt(TempTop - 3);
  Q^.Data[3] := RootAt(TempTop - 2); Q^.Data[4] := RootAt(TempTop - 1);
  PopRoots(5);
  Result := MkPtr(Q);
end;

function GetAsyncContext: TValue;
begin
  Result := AsyncCtx;
end;

procedure SetAsyncContext(V: TValue);
begin
  AsyncCtx := V;
end;

procedure KeepAsyncContext;
begin
  EntryAsyncCtx := AsyncCtx;
end;

procedure RestoreAsyncContext;
begin
  AsyncCtx := EntryAsyncCtx;
end;

{ ---------------- jobs ---------------- }

function PendingJobCount: Integer;
begin
  Result := JobCount;
end;

{ an empty job segment }
function NewJobSegment: PValueArray;
begin
  { its slots undefined, as NewValueArray makes them }
  Result := NewValueArray(JOB_SEG_SLOTS);
  Result^.Len := JOB_SEG_SLOTS;
end;

procedure ReserveJobRoom;
var S: TValue;
begin
  if JobSpare <> VUndefined then Exit;
  S := MkPtr(NewJobSegment);
  JobSpare := S;
end;

{ whether the next job needs memory for more }
function JobRoomSpent: Boolean; inline;
begin
  Result := (JobTailN = JOB_SEG_JOBS) and (JobSpare = VUndefined);
end;

{ a quad that holds Count jobs (1 but for jkReactions) }
procedure EnqueueJobs(Kind: Integer; A, B, C: TValue; Count: Integer);
var Q, N: PValueArray; J: Integer;
begin
  if JobTailN = JOB_SEG_JOBS then
  begin
    { the newest segment is full: a segment linked after it, the spare one or a new one (nothing is copied) }
    if JobSpare <> VUndefined then
    begin
      N := VA(JobSpare);
      JobSpare := VUndefined;
    end
    else
    begin
      PushRoot(A); PushRoot(B); PushRoot(C);
      N := NewJobSegment;
      C := RootAt(TempTop - 1); B := RootAt(TempTop - 2); A := RootAt(TempTop - 3);
      PopRoots(3);
    end;
    ValueArrayStore(VA(JobTail), 0, MkPtr(N));
    JobTail := MkPtr(N);
    JobTailN := 0;
  end;
  Q := VA(JobTail);
  J := 1 + JobTailN * 4;
  Q^.Data[J] := MkInt(Kind);
  ValueArrayStore(Q, J + 1, A);
  ValueArrayStore(Q, J + 2, B);
  ValueArrayStore(Q, J + 3, C);
  Inc(JobTailN);
  Inc(JobCount, Count);
end;

procedure EnqueueJob(Kind: Integer; A, B, C: TValue);
begin
  EnqueueJobs(Kind, A, B, C, 1);
end;

{ the queue empty, in one segment (the newest), its slots cleared from the first job's on }
procedure ResetJobs;
var Q: PValueArray; I: Integer;
begin
  Jobs := JobTail;
  Q := VA(Jobs);
  Q^.Data[0] := VUndefined;
  for I := 1 to JOB_SEG_SLOTS - 1 do Q^.Data[I] := VUndefined;
  JobHead := 0;
  JobTailN := 0;
  JobCount := 0;
end;

{ ---------------- promise core ---------------- }

function NewPromiseObj(Proto: TValue): TValue;
var O: PObj;
begin
  PushRoot(Proto);
  O := NewObject(RootShapeFor(RootAt(TempTop - 1)), 0, okPromise);
  O^.Aux1 := VUndefined;
  O^.Aux2 := VUndefined;
  O^.Pad := psPending;
  O^.OFlags := 0;
  PopRoots(1);
  Result := MkPtr(O);
end;

{ 27.2.1.4 FulfillPromise / 27.2.1.7 RejectPromise, then 27.2.1.8 TriggerPromiseReactions }
threadvar
  { the promises rejected while they had no handler, in order (a chain, Goccia.ValueChain); RejectedMark the last
    position RejectionMark gave out that the chain still holds; RejectedWalked how many places FindNextRejection has
    passed and RejectedKept how many it kept of those, both 0 once anything else moves a place }
  Rejected: TValue;
  RejectedMark, RejectedWalked, RejectedKept: Integer;
  RejectedRootedGen: Integer;
  { HTML's about-to-be-notified rejected promises list (a chain) and the rejection tasks queued (a chain of such
    chains and of promises now handled), while the host fires the rejection events (RejectionEventsGen the engine
    that turned them on) }
  AboutToNotify, RejectionTasks: TValue;
  RejectionRootsGen, RejectionEventsGen: Integer;
  RejectionEventsSet: Boolean;

function RejectionEventsOn: Boolean; inline;
begin
  Result := RejectionEventsSet and SameEngine(RejectionEventsGen);
end;

procedure SetRejectionEvents(On: Boolean);
begin
  RejectionEventsSet := False;
  if not On then Exit;
  RootInEngine(RejectionRootsGen, [@AboutToNotify, @RejectionTasks]);
  AboutToNotify := VUndefined;
  RejectionTasks := VUndefined;
  RejectionEventsGen := RejectionRootsGen;
  RejectionEventsSet := True;
end;

{ an object a host's prelude holds a chain of promises by (TakeRejections, TakeRejectionTask): Aux1 the chain }
const
  REJECTION_LIST_MAGIC = $524C5354;   { a plain object's Pad: 'RLST' }

function NewRejectionList(Chain: TValue): TValue;
var O: PObj;
begin
  PushRoot(Chain);
  O := NewPlainObject(VNull, 0);
  O^.Pad := REJECTION_LIST_MAGIC;
  O^.Aux1 := RootAt(TempTop - 1);
  PopRoots(1);
  Result := MkPtr(O);
end;

function IsRejectionList(V: TValue): Boolean;
begin
  Result := IsObject(V) and (ObjOf(V)^.OKind = okPlain) and (ObjOf(V)^.Pad = REJECTION_LIST_MAGIC);
end;

procedure StartRejectionWalk;
begin
  RejectedWalked := 0;
  RejectedKept := 0;
end;

procedure TrackRejection(P: TValue); noinline;
begin
  if RootInEngine(RejectedRootedGen, [@Rejected]) then
  begin
    RejectedMark := 0;
    StartRejectionWalk;
  end;
  PushRoot(P);
  ChainAdd(Rejected, RootAt(TempTop - 1));
  { HTML 8.1.6.4 "reject": appended to the about-to-be-notified list }
  if RejectionEventsOn then ChainAdd(AboutToNotify, RootAt(TempTop - 1));
  PopRoots(1);
end;

{ P taken out of the chain at Root. The newest value leaves the chain, with the undefined places before it, down to the
  first Keep; so does the oldest, with those after it, when no place is to be kept: rejections are handled mostly in
  the order they were made, or each at once. Another's place becomes undefined, so the values after it keep theirs.
  False when it was not there }
function ChainForget(var Root: TValue; P: TValue; Keep: Integer): Boolean;
var At: TChainPos; Left: Integer; V: TValue;
begin
  Result := True;
  if ChainLast(Root, At) and (ChainAt(At) = P) then
  begin
    if Keep > 0 then Left := ChainCount(Root) - Keep else Left := MaxInt;
    if Left > 0 then
    begin
      repeat
        ChainDropLast(Root);
        Dec(Left);
      until (Left = 0) or not ChainLast(Root, At) or (ChainAt(At) <> VUndefined);
      Exit;
    end;
  end;
  if (Keep <= 0) and ChainFirst(Root, At) and (ChainAt(At) = P) then
  begin
    repeat
      ChainTake(Root, V, Root);
    until not ChainFirst(Root, At) or (ChainAt(At) <> VUndefined);
    Exit;
  end;
  Result := ChainFindLast(Root, P, At);
  if Result then ChainPut(At, VUndefined);
end;

{ HTML 8.1.6.4 HostPromiseRejectionTracker(P, "handle"): a promise in the about-to-be-notified list leaves it, so the
  list no longer keeps it and its reason alive; one in the outstanding rejected promises set leaves the set, and a
  task fires rejectionhandled }
procedure RejectionHandled(P: TValue); noinline;
begin
  if (ObjOf(P)^.OFlags and pfOutstanding) <> 0 then
  begin
    ObjOf(P)^.OFlags := ObjOf(P)^.OFlags and not pfOutstanding;
    if RejectionEventsOn then ChainAdd(RejectionTasks, P);
    Exit;
  end;
  if RejectionEventsOn then ChainForget(AboutToNotify, P, 0);
end;

procedure RejectionCheckpoint;
begin
  if not RejectionEventsOn or ChainIsEmpty(AboutToNotify) then Exit;
  { the list itself becomes the task; the next rejection starts a new one }
  ChainAdd(RejectionTasks, AboutToNotify);
  AboutToNotify := VUndefined;
end;

function RejectionsPending: Boolean;
begin
  Result := RejectionEventsOn and not (ChainIsEmpty(AboutToNotify) and ChainIsEmpty(RejectionTasks));
end;

function TakeRejectionTask(var Task: TValue): Boolean;
begin
  Result := RejectionEventsOn and ChainTake(RejectionTasks, Task, RejectionTasks);
  if Result and IsChain(Task) then Task := NewRejectionList(Task);
end;

function NextRejected(Task: TValue; out P: TValue): Boolean;
var Next: TValue;
begin
  P := VUndefined;
  Result := False;
  while not Result and IsRejectionList(Task) and ChainTake(ObjOf(Task)^.Aux1, P, Next) do
  begin
    ObjOf(Task)^.Aux1 := Next;
    WriteBarrier(@ObjOf(Task)^.Hdr, Next);
    Result := P <> VUndefined;   { (one handled since it was listed left an undefined place) }
  end;
end;

function PromiseIsHandled(P: TValue): Boolean;
begin
  Result := IsPromise(P) and ((ObjOf(P)^.OFlags and pfHandled) <> 0);
end;

procedure MarkRejectionNotified(P: TValue; Canceled: Boolean);
var O: PObj;
begin
  if not IsPromise(P) then Exit;
  O := ObjOf(P);
  if (O^.Pad <> psRejected) or ((O^.OFlags and pfHandled) <> 0) then Exit;
  O^.OFlags := O^.OFlags or pfOutstanding;
  if Canceled then O^.OFlags := O^.OFlags or pfReportCanceled;
end;

procedure DiscardRejectionTasks;
begin
  if not RejectionEventsOn then Exit;
  AboutToNotify := VUndefined;
  RejectionTasks := VUndefined;
end;

{ whether a tracked place holds a promise that still counts: no handler, and its report not canceled }
function StillUnhandled(P: TValue): Boolean; inline;
begin
  Result := IsObject(P) and ((ObjOf(P)^.OFlags and (pfHandled or pfReportCanceled)) = 0);
end;

{ 27.2.1.9 HostPromiseRejectionTracker(P, "handle"): a tracked promise that has a handler now is forgotten, so the
  list no longer keeps it and its reason alive. The places up to the mark the host took (RejectionMark) and up to where a
  walk has come (FindNextRejection) stay, so that both keep naming the same promises. }
function UntrackRejection(P: TValue): Boolean; noinline;
begin
  Result := SameEngine(RejectedRootedGen) and ChainForget(Rejected, P, Max(RejectedMark, RejectedWalked));
end;

{ the tracked rejections after the first Count dropped, which may have moved }
procedure KeepRejections(Count: Integer);
begin
  if not SameEngine(RejectedRootedGen) then Exit;
  ChainTruncate(Rejected, Count);
  RejectedMark := Min(RejectedMark, Count);
  StartRejectionWalk;
end;

function TakeUnhandledRejection(var Reason: TValue): Boolean;
var At: TChainPos; Found: Boolean;
begin
  Result := False;
  if not SameEngine(RejectedRootedGen) then Exit;
  Found := ChainFirst(Rejected, At);
  while Found and not StillUnhandled(ChainAt(At)) do Found := ChainNext(At);
  if not Found then Exit;
  Reason := ObjOf(ChainAt(At))^.Aux1;
  Result := True;
end;

function RejectionMark: Integer;
begin
  if not SameEngine(RejectedRootedGen) then Exit(0);
  Result := ChainCount(Rejected);
  RejectedMark := Result;
end;

{ one exit, not an Exit before the split: with one, FPC 3.2.4, and 3.3.1 before 3.3.1+10, at -O2 and above moved the
  result to another register for a loop and returned that register's stale value on the early path (a callee-saved
  register's value from the caller on x86_64-linux, an unwritten stack slot on x86_64-darwin; #2232,
  frostney/fpc-toolchain#24; scripts/engine/resultscan.py) }
function TakeRejections(From: Integer): TValue;
var Taken: TValue;
begin
  Taken := VUndefined;
  if SameEngine(RejectedRootedGen) then
  begin
    ChainSplit(Rejected, From, Taken);
    RejectedMark := Min(RejectedMark, Max(From, 0));
    StartRejectionWalk;
  end;
  Result := NewRejectionList(Taken);
end;

{ the reactions of a rejected promise are gone, so their field says that the host has had it, and in which slot (-1: not
  known): the next look, one at each checkpoint while it holds it, need not search all that it holds }
function HeldByHost(const AHolds: THostHolds; P: TValue): Boolean;
var Place: Int32;
begin
  if not Assigned(AHolds) then Exit(False);
  if IsInt(ObjOf(P)^.Aux2) then Place := IntOf(ObjOf(P)^.Aux2) else Place := -1;
  Result := AHolds(P, Place);
  if Result and (Place >= 0) then ObjOf(P)^.Aux2 := MkInt(Place);
end;

procedure NoteGiven(P: TValue);
begin
  if IsPromise(P) and (ObjOf(P)^.Pad = psRejected) and not IsInt(ObjOf(P)^.Aux2) then ObjOf(P)^.Aux2 := MkInt(-1);
end;

procedure NoteHandle(P: TValue); inline;
begin
  if not IsPromise(P) then Exit;
  if HostHadHandle(P) then ObjOf(P)^.OFlags := ObjOf(P)^.OFlags or pfHadHandles
  else ObjOf(P)^.OFlags := ObjOf(P)^.OFlags or pfHadHandle;
end;

function HostHadHandle(P: TValue): Boolean; inline;
begin
  Result := (ObjOf(P)^.OFlags and pfHadHandle) <> 0;
end;

function HostHadHandles(P: TValue): Boolean; inline;
begin
  Result := (ObjOf(P)^.OFlags and pfHadHandles) <> 0;
end;

{ The walk moves what stays down over what does not. A place that it moved one from is undefined until it ends, so that a
  walk that stops half-way leaves each tracked once, and one that starts again takes none twice. Between two calls script
  and the host run, which add rejections at the end and take some out: RejectedWalked keeps the places that the walk has
  passed. }
function FindNextRejection(const AHolds: THostHolds; out Reason: TValue): Boolean;
var At, Free: TChainPos; Found: Boolean; P: TValue;
begin
  Reason := VUndefined;
  Result := False;
  if not SameEngine(RejectedRootedGen) then Exit;
  Found := ChainSeek(Rejected, RejectedWalked, At);
  if Found then ChainSeek(Rejected, RejectedKept, Free);
  while Found do
  begin
    P := ChainAt(At);
    Inc(RejectedWalked);
    if StillUnhandled(P) then
    begin
      if not HeldByHost(AHolds, P) then
      begin
        Reason := ObjOf(P)^.Aux1;
        Exit(True);
      end;
      ChainPut(At, VUndefined);
      ChainPut(Free, P);
      ChainNext(Free);
      Inc(RejectedKept);
    end;
    Found := ChainNext(At);
  end;
  KeepRejections(RejectedKept);
end;

procedure TakeFoundRejection;
var At: TChainPos;
begin
  if (RejectedWalked > 0) and ChainSeek(Rejected, RejectedWalked - 1, At) then ChainPut(At, VUndefined);
end;

function TakeFirstRejection(const AHolds: THostHolds; out Reason: TValue): Boolean;
var At: TChainPos; P: TValue;
begin
  { those at the front that no longer count leave at once, so that a host that takes one after the other does not pass
    them again }
  if SameEngine(RejectedRootedGen) then
    while ChainFirst(Rejected, At) and not StillUnhandled(ChainAt(At)) do ChainTake(Rejected, P, Rejected);
  StartRejectionWalk;
  Result := FindNextRejection(AHolds, Reason);
  if Result then TakeFoundRejection;
  StartRejectionWalk;
end;

function RejectionLeft(const AHolds: THostHolds): Boolean;
var At, Free: TChainPos; Found: Boolean; N: Integer;
begin
  Result := False;
  if not SameEngine(RejectedRootedGen) then Exit;
  N := 0;
  Found := ChainFirst(Rejected, At);
  Free := At;
  while Found do
  begin
    if StillUnhandled(ChainAt(At)) then
    begin
      { each is looked at, so that each that the host holds now is known to have been held }
      if not HeldByHost(AHolds, ChainAt(At)) then Result := True;
      ChainPut(Free, ChainAt(At));
      ChainNext(Free);
      Inc(N);
    end;
    Found := ChainNext(At);
  end;
  KeepRejections(N);
end;

procedure ForgetRejections(const AHolds: THostHolds);
var At, Free: TChainPos; Found: Boolean; N: Integer; P: TValue;
begin
  if not SameEngine(RejectedRootedGen) then Exit;
  N := 0;
  if Assigned(AHolds) then
  begin
    Found := ChainFirst(Rejected, At);
    Free := At;
    while Found do
    begin
      P := ChainAt(At);
      if StillUnhandled(P) and (IsInt(ObjOf(P)^.Aux2) or HeldByHost(AHolds, P)) then
      begin
        ChainPut(Free, P);
        ChainNext(Free);
        Inc(N);
      end;
      Found := ChainNext(At);
    end;
  end;
  KeepRejections(N);
end;

procedure ForgetRejection(P: TValue);
begin
  if IsPromise(P) and (ObjOf(P)^.Pad = psRejected) then UntrackRejection(P);
end;

function TakeRejection(P: TValue; out Reason: TValue): Boolean;
begin
  Reason := VUndefined;
  Result := IsPromise(P) and (ObjOf(P)^.Pad = psRejected) and StillUnhandled(P) and UntrackRejection(P);
  if Result then Reason := ObjOf(P)^.Aux1;
end;

procedure MarkRejectionHandled(P: TValue);
begin
  if not IsPromise(P) or ((ObjOf(P)^.OFlags and pfHandled) <> 0) then Exit;
  ObjOf(P)^.OFlags := ObjOf(P)^.OFlags or pfHandled;
  if ObjOf(P)^.Pad <> psRejected then Exit;
  UntrackRejection(P);
  RejectionHandled(P);
end;

procedure DiscardRejections(const AHolds: THostHolds);
begin
  ForgetRejections(AHolds);
  DiscardRejectionTasks;
end;

function FirstUnhandledOf(List: TValue; var Reason: TValue): Boolean;
var P: TValue;
begin
  Result := False;
  while not Result and NextRejected(List, P) do
  begin
    Result := StillUnhandled(P);
    if Result then Reason := ObjOf(P)^.Aux1;
  end;
end;

threadvar
  JobErrors: TValue;   { a chain }
  JobErrorsRootedGen: Integer;

procedure RecordJobError(E: TValue);
begin
  RootInEngine(JobErrorsRootedGen, [@JobErrors]);
  ChainAdd(JobErrors, E);
end;

function TakeJobErrors(out First: TValue): Boolean;
begin
  Result := TakeJobError(First);
  if Result then JobErrors := VUndefined;
end;

function JobErrorHeld: Boolean;
begin
  Result := SameEngine(JobErrorsRootedGen) and not ChainIsEmpty(JobErrors);
end;

function JobErrorIs(E: TValue; var AFrom: Integer): Boolean;
var At: TChainPos; I, Left: Integer;
begin
  Result := False;
  if not JobErrorHeld then Exit;
  I := AFrom;
  if not ChainSeek(JobErrors, I, At) then
  begin
    I := 0;
    ChainFirst(JobErrors, At);
  end;
  for Left := ChainCount(JobErrors) downto 1 do
  begin
    if ChainAt(At) = E then
    begin
      AFrom := I;
      Exit(True);
    end;
    Inc(I);
    if not ChainNext(At) then
    begin
      I := 0;
      ChainFirst(JobErrors, At);
    end;
  end;
end;

function TakeJobError(out E: TValue): Boolean;
begin
  E := VUndefined;
  Result := SameEngine(JobErrorsRootedGen) and ChainTake(JobErrors, E, JobErrors);
end;

procedure DiscardJobs;
begin
  if JobCount = 0 then Exit;
  ResetJobs;
end;

procedure DiscardJobsAfter(Keep: Integer);
var S: TValue; Q: PValueArray; L, I, N, C: Integer;
begin
  if Keep < 0 then Keep := 0;
  if JobCount <= Keep then Exit;
  if Keep = 0 then begin ResetJobs; Exit; end;
  { the quads from the oldest, each with the jobs it holds (a jkReactions quad its reactions left), up to the one the
    Keepth job is in, which becomes the queue's end: a jkReactions quad cut there keeps its first reactions (the
    chain is the quad's own), and the quads after it, and the segments after those, are dropped }
  S := Jobs;
  L := JobHead;
  N := Keep;
  while True do
  begin
    if L = JOB_SEG_JOBS then
    begin
      S := VA(S)^.Data[0];
      L := 0;
    end;
    Q := VA(S);
    if IntOf(Q^.Data[1 + L * 4]) = jkReactions then C := ChainCount(Q^.Data[2 + L * 4]) else C := 1;
    Inc(L);
    if N <= C then
    begin
      if N < C then ChainTruncate(Q^.Data[2 + (L - 1) * 4], N);
      Break;
    end;
    Dec(N, C);
  end;
  Q := VA(S);
  Q^.Data[0] := VUndefined;
  for I := 1 + L * 4 to JOB_SEG_SLOTS - 1 do Q^.Data[I] := VUndefined;
  JobTail := S;
  JobTailN := L;
  JobCount := Keep;
end;

procedure Settle(P: TValue; State: Integer; V: TValue);
var O: PObj; R: TValue;
begin
  O := ObjOf(P);
  if O^.Pad <> psPending then Exit;
  { the room for its reactions' jobs before anything changes: refused it, the promise is still pending, and whoever
    settles it can settle it again }
  if JobRoomSpent and (O^.Aux2 <> VUndefined) then
  begin
    PushRoot(P); PushRoot(V);
    ReserveJobRoom;
    V := RootAt(TempTop - 1); P := RootAt(TempTop - 2);
    PopRoots(2);
    O := ObjOf(P);
  end;
  O^.Pad := State;
  O^.Aux1 := V;
  WriteBarrier(@O^.Hdr, V);
  { rejected with no handler yet: the host checks again at the end of the run }
  if (State = psRejected) and ((O^.OFlags and 1) = 0) and not IsNoFailure(V) then
  begin
    PushRoot(P);
    TrackRejection(P);
    P := RootAt(TempTop - 1);
    PopRoots(1);
    O := ObjOf(P);
    V := O^.Aux1;   { the tracking allocated: the reason as the promise holds it now }
  end;
  R := O^.Aux2;
  O^.Aux2 := VUndefined;
  if R = VUndefined then Exit;
  { 27.2.1.8 TriggerPromiseReactions: a job for each reaction, in order; several in one quad that holds their chain
    (no other holds it now), so that settling allocates nothing in proportion to them }
  if IsChain(R) then EnqueueJobs(jkReactions, R, V, MkInt(State), ChainCount(R))
  else EnqueueJob(jkReaction, R, V, MkInt(State));
end;

procedure RejectPromise(P, Reason: TValue);
begin
  { an exception of the host's ends the script, which sees nothing of it }
  if HostExceptionHeld then ObjOf(P)^.OFlags := ObjOf(P)^.OFlags or pfCutShort
  else Settle(P, psRejected, Reason);
end;

{ 27.2.1.3.2 Promise Resolve Functions, steps 7-16 }
procedure ResolvePromise(P, V: TValue);
var T, E: TValue;
begin
  if V = P then
  begin
    PushRoot(P);
    E := MakeError(TypeErrorProto, 'Chaining cycle detected for promise');
    RejectPromise(RootAt(TempTop - 1), E);
    PopRoots(1);
    Exit;
  end;
  if not IsObject(V) then begin Settle(P, psFulfilled, V); Exit; end;
  PushRoot(P); PushRoot(V);
  if not GetV(V, AtomThen, T) then
  begin
    T := TakePending;
    RejectPromise(RootAt(TempTop - 2), T);
    PopRoots(2);
    Exit;
  end;
  if IsCallable(T) then EnqueueJob(jkThenable, RootAt(TempTop - 2), RootAt(TempTop - 1), T)
  else Settle(RootAt(TempTop - 2), psFulfilled, RootAt(TempTop - 1));
  PopRoots(2);
end;

{ ---------------- natives with data (Aux1 of the function object, read through NativeSelf) ---------------- }

function NewDataNative(Fn: TNativeFn; Length: Integer; Data: TValue): TValue;
begin
  PushRoot(Data);
  Result := NewNativeFunction(Fn, '', Length);
  ObjOf(Result)^.Aux1 := RootAt(TempTop - 1);
  WriteBarrier(@ObjOf(Result)^.Hdr, RootAt(TempTop - 1));
  PopRoots(1);
end;

function SelfData: TValue; inline;
begin
  Result := ObjOf(NativeSelf)^.Aux1;
end;

{ 27.2.1.3 CreateResolvingFunctions: data [promise, alreadyResolved] shared by both. Refused memory for it, a resolving
  function counts as not called, and whoever settles the promise can call it again }
function Resolve_N(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var D: PValueArray; Root: Integer;
begin
  D := VA(SelfData);
  Res := VUndefined;
  if D^.Data[1] = VTrue then Exit(True);
  PushRoot(MkPtr(D));
  Root := TempTop - 1;
  if JobRoomSpent then ReserveJobRoom;
  D := VA(RootAt(Root));
  D^.Data[1] := VTrue;
  if IsObject(Arg(Args, Argc, 1)) then
    try
      { it reads the value's then }
      ResolvePromise(D^.Data[0], Arg(Args, Argc, 1));
    except
      on EOutOfMemory do
      begin
        VA(RootAt(Root))^.Data[1] := VFalse;
        raise;
      end;
    end
  else ResolvePromise(D^.Data[0], Arg(Args, Argc, 1));
  PopRoots(1);
  Result := True;
end;

function Reject_N(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var D: PValueArray;
begin
  D := VA(SelfData);
  Res := VUndefined;
  if D^.Data[1] = VTrue then Exit(True);
  if JobRoomSpent then
  begin
    PushRoot(MkPtr(D));
    ReserveJobRoom;
    D := VA(RootAt(TempTop - 1));
    PopRoots(1);
  end;
  D^.Data[1] := VTrue;
  RejectPromise(D^.Data[0], Arg(Args, Argc, 1));
  Result := True;
end;

procedure MakeResolvingFunctions(P: TValue; var ResFn, RejFn: TValue);
var D: TValue;
begin
  D := NewQuad(P, VFalse, VUndefined, VUndefined);
  PushRoot(D);
  ResFn := NewDataNative(Resolve_N, 1, RootAt(TempTop - 1));
  PushRoot(ResFn);
  RejFn := NewDataNative(Reject_N, 1, RootAt(TempTop - 2));
  ResFn := RootAt(TempTop - 1);
  PopRoots(2);
end;

{ ---------------- capabilities ---------------- }

{ 27.2.1.5 GetCapabilitiesExecutor: data [resolve, reject] }
function CapExecutor_N(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var D: PValueArray;
begin
  D := VA(SelfData);
  if D^.Data[0] <> VUndefined then Exit(ThrowTypeError('Promise executor has already been invoked with non-undefined arguments'));
  if D^.Data[1] <> VUndefined then Exit(ThrowTypeError('Promise executor has already been invoked with non-undefined arguments'));
  ValueArrayStore(D, 0, Arg(Args, Argc, 1));
  ValueArrayStore(D, 1, Arg(Args, Argc, 2));
  Res := VUndefined;
  Result := True;
end;

{ 27.2.1.5 NewPromiseCapability(C): a promise object for C = %Promise% (settled directly), else
  [promise, resolve, reject] }
function NewPromiseCapability(C: TValue; var Cap: TValue): Boolean;
var D, Ex, P: TValue;
begin
  if C = PromiseCtor then begin Cap := NewPromiseObj(PromiseProto); Exit(True); end;
  if not IsConstructorV(C) then Exit(ThrowTypeError('Promise resolve or reject function is not callable'));
  PushRoot(C);
  D := NewQuad(VUndefined, VUndefined, VUndefined, VUndefined);
  PushRoot(D);
  Ex := NewDataNative(CapExecutor_N, 2, D);
  PushRoot(Ex);
  if not Construct(RootAt(TempTop - 3), @Ex, 1, RootAt(TempTop - 3), P) then begin PopRoots(3); Exit(False); end;
  D := RootAt(TempTop - 2);
  if not IsCallable(VA(D)^.Data[0]) then begin PopRoots(3); Exit(ThrowTypeError('Promise resolve function is not callable')); end;
  if not IsCallable(VA(D)^.Data[1]) then begin PopRoots(3); Exit(ThrowTypeError('Promise reject function is not callable')); end;
  PushRoot(P);
  Cap := NewQuad(RootAt(TempTop - 1), VA(RootAt(TempTop - 3))^.Data[0], VA(RootAt(TempTop - 3))^.Data[1], VUndefined);
  PopRoots(4);
  Result := True;
end;

function CapPromise(Cap: TValue): TValue; inline;
begin
  if IsObject(Cap) then Result := Cap else Result := VA(Cap)^.Data[0];
end;

{ resolve (Which 0) or reject (1) a capability; False if its function threw }
function CapSettle(Cap: TValue; Which: Integer; V: TValue): Boolean;
var R: TValue;
begin
  if Cap = VUndefined then Exit(True);
  if IsObject(Cap) then
  begin
    if Which = 0 then ResolvePromise(Cap, V) else RejectPromise(Cap, V);
    Exit(True);
  end;
  Result := CallValue(VA(Cap)^.Data[1 + Which], VUndefined, @V, 1, R);
end;

{ IfAbruptRejectPromise: the pending exception rejects the capability; Res its promise }
function RejectWithPending(Cap: TValue; var Res: TValue): Boolean;
var E: TValue;
begin
  E := TakePending;
  PushRoot(Cap);
  if not CapSettle(Cap, 1, E) then begin PopRoots(1); Exit(False); end;
  Res := CapPromise(RootAt(TempTop - 1));
  PopRoots(1);
  Result := True;
end;

{ 27.2.5.4.1 PerformPromiseThen }
procedure PerformThen(P: TValue; Kind: Integer; OnF, OnR, Cap: TValue);
var Rec, Old: TValue; O: PObj;
begin
  if not IsCallable(OnF) and (Kind = rkThen) then OnF := VUndefined;
  if not IsCallable(OnR) and (Kind = rkThen) then OnR := VUndefined;
  PushRoot(P);
  Rec := NewQuint(MkInt(Kind), OnF, OnR, Cap, AsyncCtx);
  PushRoot(Rec);
  O := ObjOf(RootAt(TempTop - 2));
  if O^.Pad = psPending then
  begin
    Old := O^.Aux2;
    if Old = VUndefined then
    begin
      O^.Aux2 := RootAt(TempTop - 1);
      WriteBarrier(@O^.Hdr, O^.Aux2);
    end
    else
    begin
      { the second reaction starts a chain with the first }
      if not IsChain(Old) then Old := ChainAppend(VUndefined, Old);
      Old := ChainAppend(Old, RootAt(TempTop - 1));
      O := ObjOf(RootAt(TempTop - 2));
      O^.Aux2 := Old;
      WriteBarrier(@O^.Hdr, Old);
    end;
  end
  else
    EnqueueJob(jkReaction, RootAt(TempTop - 1), O^.Aux1, MkInt(O^.Pad));
  O := ObjOf(RootAt(TempTop - 2));
  if (O^.Pad = psRejected) and ((O^.OFlags and 1) = 0) then
  begin
    UntrackRejection(RootAt(TempTop - 2));
    RejectionHandled(RootAt(TempTop - 2));
  end;
  ObjOf(RootAt(TempTop - 2))^.OFlags := ObjOf(RootAt(TempTop - 2))^.OFlags or 1;
  PopRoots(2);
end;

procedure PromiseThenNative(P, OnF, OnR, Cap: TValue);
begin
  PerformThen(P, rkThen, OnF, OnR, Cap);
end;

{ 7.3.22 SpeciesConstructor(O, %Promise%) }
function SpeciesCtor(O: TValue; var C: TValue): Boolean;
var Ctor, S: TValue;
begin
  if not GetV(O, AtomConstructor, Ctor) then Exit(False);
  if Ctor = VUndefined then begin C := PromiseCtor; Exit(True); end;
  if not IsObject(Ctor) then Exit(ThrowTypeError('object.constructor is not an object'));
  if not GetElemV(Ctor, SymSpecies, S) then Exit(False);
  if IsNullish(S) then begin C := PromiseCtor; Exit(True); end;
  if not IsConstructorV(S) then Exit(ThrowTypeError('object.constructor[Symbol.species] is not a constructor'));
  C := S;
  Result := True;
end;

{ 27.2.4.7.1 PromiseResolve(C, x) }
function PromiseResolveC(C, X: TValue; var Res: TValue): Boolean;
var Ctor, Cap: TValue;
begin
  if IsPromise(X) then
  begin
    PushRoot(C); PushRoot(X);
    if not GetV(X, AtomConstructor, Ctor) then begin PopRoots(2); Exit(False); end;
    X := RootAt(TempTop - 1); C := RootAt(TempTop - 2);
    PopRoots(2);
    if Ctor = C then begin Res := X; Exit(True); end;
  end;
  PushRoot(X);
  if not NewPromiseCapability(C, Cap) then begin PopRoots(1); Exit(False); end;
  PushRoot(Cap);
  if not CapSettle(Cap, 0, RootAt(TempTop - 2)) then begin PopRoots(2); Exit(False); end;
  Res := CapPromise(RootAt(TempTop - 1));
  PopRoots(2);
  Result := True;
end;

{ ---------------- async functions (27.7.5) ---------------- }

{ resumes the async function G with V (Mode 0) or throws V into it (Mode 1), until its next await or its end }
procedure AsyncStep(G, V: TValue; Mode: Integer);
var T: PFuncTemplate; P, Res, Aw: TValue; Done, Ok: Boolean;
begin
  T := PFuncTemplate(ObjOf(ObjOf(G)^.Aux1)^.Native);
  P := VA(ObjOf(G)^.Aux2)^.Data[T^.AsyncReg];
  { the compiler never writes the promise's register, but a bytecode file's code can (the verifier checks operands,
    not which register an instruction writes): a function whose promise is gone is not resumed, since settling
    something else would corrupt it }
  if not IsPromise(P) then Exit;
  PushRoot(G); PushRoot(P);
  Ok := GeneratorResume(G, V, Mode, Res, Done);
  if not Ok and ResumeRefused and not Aborting then
  begin
    { refused before the body ran, with the function left suspended at its await: a memory refusal delivered at the
      frame's push (the next call after the collection that refused), or the call limit. The error is thrown into the
      body at the await, where its own handlers see it, as at a safe point inside it; refused again, it rejects }
    Res := TakePending;
    Ok := GeneratorResume(RootAt(TempTop - 2), Res, 1, Res, Done);
  end;
  if not Ok then RejectPromise(RootAt(TempTop - 1), TakePending)
  else if Done then ResolvePromise(RootAt(TempTop - 1), Res)
  else
  begin
    { 27.7.5.3 Await(value): PromiseResolve(%Promise%, value), then resume on its settlement }
    if PromiseResolveC(PromiseCtor, Res, Aw) then PerformThen(Aw, rkAwait, RootAt(TempTop - 2), VUndefined, VUndefined)
    else
    begin
      { an abrupt PromiseResolve throws into the async function at once }
      Res := TakePending;
      G := RootAt(TempTop - 2);   { (the body ran and PromiseResolve allocated: G read again from its root) }
      PopRoots(2);
      AsyncStep(G, Res, 1);
      Exit;
    end;
  end;
  PopRoots(2);
end;

{ the call of an async function: its frame is suspended in G; returns its promise }
function AsyncStart(G: TValue): TValue;
var T: PFuncTemplate; P: TValue;
begin
  PushRoot(G);
  P := NewPromiseObj(PromiseProto);
  G := RootAt(TempTop - 1);
  T := PFuncTemplate(ObjOf(ObjOf(G)^.Aux1)^.Native);
  ValueArrayStore(VA(ObjOf(G)^.Aux2), T^.AsyncReg, P);
  PushRoot(P);
  AsyncStep(RootAt(TempTop - 2), VUndefined, 0);
  Result := RootAt(TempTop - 1);
  PopRoots(2);
end;

{ ---------------- async generators (27.6) ----------------
  An async generator is an okAsyncGen object run by the generator machinery. Its request queue (a chain of
  [kind, value, promise] quads, Goccia.ValueChain; kind 0 next, 1 throw, 2 return) is an internal-key property. Its state is in
  OFlags beside the bits every object has (KindFlags): 0 suspended-start, 1 suspended-yield, 2 executing,
  3 completed, 4 awaiting-return. }
const
  agStart = 0; agYield = 1; agExec = 2; agDone = 3; agAwaitReturn = 4;
  rkAwaitReturn = 2;      { AsyncGeneratorAwaitReturn: settles the front request }
  rkYieldReturn = 3;      { a return() resumption at a yield: the awaited value, then the return }

threadvar
  AtomAGQueue: PStr;

function AGQueue(G: TValue): TValue; inline;
begin
  Result := GetSlot(ObjOf(G), ShapeLookup(ObjOf(G)^.Shape, AtomAGQueue));
end;

procedure SetAGQueue(G, Queue: TValue); inline;
begin
  SetSlot(ObjOf(G), ShapeLookup(ObjOf(G)^.Shape, AtomAGQueue), Queue);
end;

function NewIterResult(V: TValue; Done: Boolean): TValue;
var O: TValue;
begin
  PushRoot(V);
  O := MkPtr(NewPlainObject(ObjectProto, 4));
  PushRoot(O);
  DefineOwn(O, AtomValue, RootAt(TempTop - 2), pfDefault);
  DefineOwn(RootAt(TempTop - 1), AtomDone, MkBool(Done), pfDefault);
  Result := RootAt(TempTop - 1);
  PopRoots(2);
end;

procedure AsyncGenResume(G, V: TValue; Mode: Integer); forward;
procedure AsyncGenDrain(G: TValue); forward;

{ 27.6.3.4 AsyncGeneratorCompleteStep: the front request settles with a throw (Throwing) or an iterator result }
procedure AGCompleteStep(G: TValue; Throwing: Boolean; V: TValue; Done: Boolean);
var Queue, Req, P: TValue; Module: Boolean;
begin
  if not ChainTake(AGQueue(G), Req, Queue) then Exit;
  SetAGQueue(G, Queue);
  Module := PFuncTemplate(ObjOf(ObjOf(G)^.Aux1)^.Native)^.TopLevel;
  P := VA(Req)^.Data[2];
  if Throwing then RejectPromise(P, V)
  else
  begin
    PushRoot(P);
    V := NewIterResult(V, Done);
    { a module's function: only the engine sees its end (16.2.1.6.1.3.2 ExecuteAsyncModule), so no then of
      Object.prototype's is looked up on it }
    if Module then Settle(RootAt(TempTop - 1), psFulfilled, V)
    else ResolvePromise(RootAt(TempTop - 1), V);
    PopRoots(1);
  end;
end;

function AGFront(G: TValue; var Req: TValue): Boolean;
var At: TChainPos;
begin
  Result := ChainFirst(AGQueue(G), At);
  if Result then Req := ChainAt(At);
end;

{ 27.6.3.9 AsyncGeneratorAwaitReturn }
procedure AsyncGenAwaitReturn(G: TValue);
var Req, P: TValue;
begin
  if not AGFront(G, Req) then Exit;
  PushRoot(G);
  if not PromiseResolveC(PromiseCtor, VA(Req)^.Data[1], P) then
  begin
    SetKindFlags(ObjOf(RootAt(TempTop - 1)), agDone);
    AGCompleteStep(RootAt(TempTop - 1), True, TakePending, True);
    AsyncGenDrain(RootAt(TempTop - 1));
    PopRoots(1);
    Exit;
  end;
  PerformThen(P, rkAwaitReturn, RootAt(TempTop - 1), VUndefined, VUndefined);
  PopRoots(1);
end;

{ 27.6.3.10 AsyncGeneratorDrainQueue (the generator is completed) }
procedure AsyncGenDrain(G: TValue);
var Req: TValue; K: Integer;
begin
  PushRoot(G);
  while AGFront(RootAt(TempTop - 1), Req) do
  begin
    K := IntOf(VA(Req)^.Data[0]);
    if K = 2 then
    begin
      SetKindFlags(ObjOf(RootAt(TempTop - 1)), agAwaitReturn);
      AsyncGenAwaitReturn(RootAt(TempTop - 1));
      Break;
    end;
    if K = 1 then AGCompleteStep(RootAt(TempTop - 1), True, VA(Req)^.Data[1], True)
    else AGCompleteStep(RootAt(TempTop - 1), False, VUndefined, True);
  end;
  PopRoots(1);
end;

{ a request taken up when the generator is suspended at a yield (27.6.3.8 AsyncGeneratorYield steps 9-12 and
  27.6.3.7 AsyncGeneratorUnwrapYieldResumption): a return is awaited first }
procedure AGResumeWith(G, Req: TValue);
var K: Integer; P: TValue;
begin
  K := IntOf(VA(Req)^.Data[0]);
  if K <> 2 then begin AsyncGenResume(G, VA(Req)^.Data[1], K); Exit; end;
  PushRoot(G);
  SetKindFlags(ObjOf(G), agExec);
  if PromiseResolveC(PromiseCtor, VA(Req)^.Data[1], P) then
    PerformThen(P, rkYieldReturn, RootAt(TempTop - 1), VUndefined, VUndefined)
  else
  begin
    SetKindFlags(ObjOf(RootAt(TempTop - 1)), agYield);
    AsyncGenResume(RootAt(TempTop - 1), TakePending, 1);
  end;
  PopRoots(1);
end;

{ runs the body from its suspension with V (Mode 0 next, 1 throw, 2 return) until it awaits, yields or ends }
procedure AsyncGenResume(G, V: TValue; Mode: Integer);
var Res, Aw, Req: TValue; Done, Ok, AtAwait: Boolean;
begin
  { a body given up while it awaited (Goccia.Modules SupersedeStoppedModules): the rest of it does not run }
  if KindFlags(ObjOf(G)) = agDone then Exit;
  PushRoot(G);
  { agExec here: the body awaits (its await's job resumes it), rather than waiting at a yield for the next request }
  AtAwait := KindFlags(ObjOf(G)) = agExec;
  SetKindFlags(ObjOf(G), agYield * Ord(KindFlags(ObjOf(G)) <> agStart));   { GeneratorResume's states: 0 start, 1 suspended }
  Ok := GeneratorResume(G, V, Mode, Res, Done);
  G := RootAt(TempTop - 1);
  if not Ok and ResumeRefused and AtAwait and not Aborting then
  begin
    { refused at the body's await, before the body ran (as AsyncStep's): thrown into the body there, where its own
      handlers see it. Left suspended, the next request would resume the await with that request's value }
    Res := TakePending;
    Ok := GeneratorResume(G, Res, 1, Res, Done);
    G := RootAt(TempTop - 1);
  end;
  if not Ok and ResumeRefused and not AtAwait then
  begin
    { refused before the body ran (the call limit, the native stack): the request is rejected, and the generator
      stays as it was for the next one }
    AGCompleteStep(G, True, TakePending, False);
    if AGFront(RootAt(TempTop - 1), Req) then AGResumeWith(RootAt(TempTop - 1), Req);
  end
  else if not Ok then
  begin
    SetKindFlags(ObjOf(G), agDone);
    AGCompleteStep(G, True, TakePending, True);
    AsyncGenDrain(RootAt(TempTop - 1));
  end
  else if Done then
  begin
    SetKindFlags(ObjOf(G), agDone);
    AGCompleteStep(G, False, Res, True);
    AsyncGenDrain(RootAt(TempTop - 1));
  end
  else if SuspendedByAwait then
  begin
    SetKindFlags(ObjOf(G), agExec);
    if PromiseResolveC(PromiseCtor, Res, Aw) then PerformThen(Aw, rkAwait, RootAt(TempTop - 1), VUndefined, VUndefined)
    else
    begin
      Res := TakePending;
      G := RootAt(TempTop - 1);   { (PromiseResolve allocated: G read again from its root) }
      PopRoots(1);
      AsyncGenResume(G, Res, 1);
      Exit;
    end;
  end
  else
  begin
    { a yield: the front request gets an iterator result (done false); the next one, if any, resumes the body }
    SetKindFlags(ObjOf(G), agYield);
    AGCompleteStep(G, False, Res, False);
    if AGFront(RootAt(TempTop - 1), Req) then AGResumeWith(RootAt(TempTop - 1), Req);
  end;
  PopRoots(1);
end;

procedure AGEnqueue(G: TValue; Kind: Integer; V, P: TValue);
var Req: TValue;
begin
  PushRoot(G);
  Req := NewQuad(MkInt(Kind), V, P, VUndefined);
  Req := ChainAppend(AGQueue(RootAt(TempTop - 1)), Req);
  SetAGQueue(RootAt(TempTop - 1), Req);
  PopRoots(1);
end;

{ 27.6.1.2-27.6.1.4 AsyncGenerator.prototype.next / return / throw (NativeData 0 / 2 / 1) }
function AsyncGen_Method(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var G, P, V, E: TValue; Kind, State: Integer;
begin
  Kind := NativeData;
  G := Args[0];
  V := Arg(Args, Argc, 1);
  PushRoot(G); PushRoot(V);
  P := NewPromiseObj(PromiseProto);
  PushRoot(P);
  G := RootAt(TempTop - 3);
  if not IsObject(G) or (ObjOf(G)^.OKind <> okAsyncGen) then
  begin
    { 27.6.3.2 AsyncGeneratorValidate: a rejected promise, not an exception }
    E := MakeError(TypeErrorProto, 'AsyncGenerator method called on incompatible receiver');
    RejectPromise(RootAt(TempTop - 1), E);
    Res := RootAt(TempTop - 1);
    PopRoots(3);
    Exit(True);
  end;
  State := KindFlags(ObjOf(G));
  if Kind = 1 then
  begin
    if State = agStart then begin SetKindFlags(ObjOf(G), agDone); State := agDone; end;
    if State = agDone then
    begin
      RejectPromise(RootAt(TempTop - 1), RootAt(TempTop - 2));
      Res := RootAt(TempTop - 1);
      PopRoots(3);
      Exit(True);
    end;
  end
  else if (Kind = 0) and (State = agDone) then
  begin
    V := NewIterResult(VUndefined, True);
    ResolvePromise(RootAt(TempTop - 1), V);
    Res := RootAt(TempTop - 1);
    PopRoots(3);
    Exit(True);
  end;
  AGEnqueue(RootAt(TempTop - 3), Kind, RootAt(TempTop - 2), RootAt(TempTop - 1));
  G := RootAt(TempTop - 3);
  if Kind = 2 then
  begin
    if (State = agStart) or (State = agDone) then
    begin
      SetKindFlags(ObjOf(G), agAwaitReturn);
      AsyncGenAwaitReturn(G);
    end
    else if State = agYield then
    begin
      AGFront(G, E);   { suspended at a yield, the queue held nothing else: this request is its front }
      AGResumeWith(G, E);
    end;
  end
  else if (State = agStart) or (State = agYield) then
    AsyncGenResume(G, RootAt(TempTop - 2), Kind);
  Res := RootAt(TempTop - 1);
  PopRoots(3);
  Result := True;
end;

{ the call of an async generator function: G is its suspended frame }
function AsyncGenStart(G: TValue): TValue;
begin
  PushRoot(G);
  ObjOf(G)^.OKind := okAsyncGen;
  SetKindFlags(ObjOf(G), agStart);
  AddProperty(ObjOf(G), AtomAGQueue, VUndefined, 0);
  Result := RootAt(TempTop - 1);
  PopRoots(1);
end;

{ ---------------- CreateAsyncFromSyncIterator (27.1.6) ----------------
  An okAsyncFromSync object: Aux1 the sync iterator, Aux2 its next method. }
const
  okAsyncFromSync = 27;

function ASUnwrap_N(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
begin
  { onFulfilled of the continuation: data [done] }
  Res := NewIterResult(Arg(Args, Argc, 1), VA(SelfData)^.Data[0] = VTrue);
  Result := True;
end;

function ASCloseReject_N(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var It, E: TValue;
begin
  { onRejected that closes the sync iterator first: data [unused, iterator] }
  It := VA(SelfData)^.Data[1];
  E := Arg(Args, Argc, 1);
  PushRoot(E);
  Pending := E;
  IteratorCloseV(It, True);
  PopRoots(1);
  Result := False;
end;

{ 27.1.6.4 AsyncFromSyncIteratorContinuation }
function ASContinuation(Result_, Cap, It: TValue; CloseOnRejection: Boolean; var Res: TValue): Boolean;
var DoneV, V, W, OnF, OnR, D: TValue; Done: Boolean;
begin
  PushRoot(Cap); PushRoot(It); PushRoot(Result_);
  if not GetV(Result_, AtomDone, DoneV) then begin Result := RejectWithPending(RootAt(TempTop - 3), Res); PopRoots(3); Exit; end;
  Done := ToBool(DoneV);
  if not GetV(RootAt(TempTop - 1), AtomValue, V) then begin Result := RejectWithPending(RootAt(TempTop - 3), Res); PopRoots(3); Exit; end;
  if not PromiseResolveC(PromiseCtor, V, W) then
  begin
    if not Done and CloseOnRejection then
    begin
      V := Pending;
      IteratorCloseV(RootAt(TempTop - 2), True);
    end;
    Result := RejectWithPending(RootAt(TempTop - 3), Res);
    PopRoots(3);
    Exit;
  end;
  PushRoot(W);
  D := NewQuad(MkBool(Done), RootAt(TempTop - 3), VUndefined, VUndefined);
  PushRoot(D);
  OnF := NewDataNative(ASUnwrap_N, 1, RootAt(TempTop - 1));
  PushRoot(OnF);
  if Done or not CloseOnRejection then OnR := VUndefined
  else OnR := NewDataNative(ASCloseReject_N, 1, RootAt(TempTop - 2));
  { roots: Cap -6, It -5, Result_ -4, W -3, D -2, OnF -1 }
  PerformThen(RootAt(TempTop - 3), rkThen, RootAt(TempTop - 1), OnR, RootAt(TempTop - 6));
  Res := CapPromise(RootAt(TempTop - 6));
  PopRoots(6);
  Result := True;
end;

{ %AsyncFromSyncIteratorPrototype%.next / return / throw (NativeData 0 / 2 / 1) }
function ASMethod(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
const
  { the roots below the method's: the wrapper, its argument, the promise capability, the sync iterator. The
    capability's allocation, the lookups (a getter) and the calls can move all four, so each is read from its root }
  NRoots = 4;
var It, M, R, A: TValue; Kind: Integer;

  function Reject: Boolean;
  begin
    Result := RejectWithPending(RootAt(TempTop - 2), Res);
    PopRoots(NRoots);
  end;

begin
  Kind := NativeData;
  PushRoot(Args[0]);
  PushRoot(Arg(Args, Argc, 1));
  PushRoot(NewPromiseObj(PromiseProto));
  PushRoot(ObjOf(RootAt(TempTop - 3))^.Aux1);
  case Kind of
    0:
      begin
        A := RootAt(TempTop - 3);
        { IteratorNext's Call of the sync iterator's next: the text every other step gives, as a rejection
          (IfAbruptRejectPromise) }
        if not IsCallable(ObjOf(RootAt(TempTop - 4))^.Aux2) then
        begin
          ThrowTypeError('iterator.next is not a function');
          Exit(Reject);
        end;
        if Argc >= 1 then Result := CallValue(ObjOf(RootAt(TempTop - 4))^.Aux2, RootAt(TempTop - 1), @A, 1, R)
        else Result := CallValue(ObjOf(RootAt(TempTop - 4))^.Aux2, RootAt(TempTop - 1), nil, 0, R);
        if not Result then Exit(Reject);
      end;
    2:
      begin
        It := RootAt(TempTop - 1);
        if not GetV(It, AtomOf('return'), M) then Exit(Reject);
        A := RootAt(TempTop - 3);
        if IsNullish(M) then
        begin
          R := NewIterResult(A, True);
          ResolvePromise(RootAt(TempTop - 2), R);
          Res := RootAt(TempTop - 2);
          PopRoots(NRoots);
          Exit(True);
        end;
        { %AsyncFromSyncIteratorPrototype%.return: GetMethod refuses a return that is not callable (a rejection) }
        if not IsCallable(M) then
        begin
          ThrowTypeError(SErrorIteratorReturnMustBeCallable);
          Exit(Reject);
        end;
        if Argc >= 1 then Result := CallValue(M, RootAt(TempTop - 1), @A, 1, R)
        else Result := CallValue(M, RootAt(TempTop - 1), nil, 0, R);
        if not Result then Exit(Reject);
      end;
  else
    begin
      It := RootAt(TempTop - 1);
      if not GetV(It, AtomOf('throw'), M) then Exit(Reject);
      if IsNullish(M) then
      begin
        { no throw method: close the sync iterator, then a TypeError }
        if not IteratorCloseV(RootAt(TempTop - 1), False) then Exit(Reject);
        ThrowTypeError('The iterator does not provide a ''throw'' method');
        Exit(Reject);
      end;
      { %AsyncFromSyncIteratorPrototype%.throw: GetMethod refuses a throw that is not callable, with yield*'s catalogue text }
      if not IsCallable(M) then
      begin
        ThrowTypeError(Format(SErrorIteratorMethodNotCallable, ['throw']));
        Exit(Reject);
      end;
      A := RootAt(TempTop - 3);
      if not CallValue(M, RootAt(TempTop - 1), @A, 1, R) then Exit(Reject);
    end;
  end;
  if not IsObject(R) then
  begin
    ThrowIterResultNotObject(R);
    Exit(Reject);
  end;
  Result := ASContinuation(R, RootAt(TempTop - 2), RootAt(TempTop - 1), Kind <> 2, Res);
  PopRoots(NRoots);
end;

function AsyncFromSync(It, NextM: TValue; var Res: TValue): Boolean;
var O: PObj;
begin
  PushRoot(It); PushRoot(NextM);
  O := NewObject(RootShapeFor(AsyncFromSyncIterProto), 0, okAsyncFromSync);
  O^.Aux1 := RootAt(TempTop - 2);
  O^.Aux2 := RootAt(TempTop - 1);
  PopRoots(2);
  Res := MkPtr(O);
  Result := True;
end;

{ ---------------- running jobs ---------------- }

{ 27.2.2.1 NewPromiseReactionJob }
procedure RunReactionJobIn(Rec, V: TValue; State: Integer); forward;

{ a reaction job, in the async context its reaction was made in }
procedure RunReactionJob(Rec, V: TValue; State: Integer);
begin
  PushRoot(AsyncCtx);
  AsyncCtx := VA(Rec)^.Data[4];
  RunReactionJobIn(Rec, V, State);
  AsyncCtx := RootAt(TempTop - 1);
  PopRoots(1);
end;

procedure RunReactionJobIn(Rec, V: TValue; State: Integer);
var H, R, Cap: TValue; Ok: Boolean;
begin
  case IntOf(VA(Rec)^.Data[0]) of
    rkAwait:
      begin
        if ObjOf(VA(Rec)^.Data[1])^.OKind = okAsyncGen then AsyncGenResume(VA(Rec)^.Data[1], V, Ord(State = psRejected))
        else AsyncStep(VA(Rec)^.Data[1], V, Ord(State = psRejected));
        Exit;
      end;
    rkAwaitReturn:
      begin
        H := VA(Rec)^.Data[1];
        PushRoot(H);
        SetKindFlags(ObjOf(H), agDone);
        AGCompleteStep(H, State = psRejected, V, True);
        AsyncGenDrain(RootAt(TempTop - 1));
        PopRoots(1);
        Exit;
      end;
    rkYieldReturn:
      begin
        H := VA(Rec)^.Data[1];
        SetKindFlags(ObjOf(H), agYield);
        if State = psRejected then AsyncGenResume(H, V, 1) else AsyncGenResume(H, V, 2);
        Exit;
      end;
  end;
  PushRoot(Rec); PushRoot(V);
  if State = psFulfilled then H := VA(Rec)^.Data[1] else H := VA(Rec)^.Data[2];
  if H = VUndefined then
  begin
    { the default handlers pass the value or the reason on }
    CapSettle(VA(RootAt(TempTop - 2))^.Data[3], Ord(State = psRejected), RootAt(TempTop - 1));
  end
  else if IsObject(H) and not (ObjOf(H)^.OKind in [okNative, okProxy, okBound]) then
  begin
    { a handler written in script: the call copies the value into the handler's frame before it allocates, and the
      job lets go of it there, so a handler that drops its parameter lets a collection reclaim it (27.2.2.1
      NewPromiseReactionJob). A native, bound or proxy handler keeps it rooted for the whole call. }
    V := RootAt(TempTop - 1);
    PopRoots(1);
    Ok := CallValue(H, VUndefined, @V, 1, R);
    V := VUndefined;
    if not Ok then R := TakePending;
    Cap := VA(RootAt(TempTop - 1))^.Data[3];
    CapSettle(Cap, Ord(not Ok), R);
    if Pending <> VUndefined then Pending := VUndefined;
    PopRoots(1);
    Exit;
  end
  else
  begin
    { a built-in meets no call or back edge: a refusal of the memory limit, or a spent limit, stops it here }
    Ok := PollInterrupt and CallValue(H, VUndefined, @V, 1, R);
    if not Ok then R := TakePending;
    Cap := VA(RootAt(TempTop - 2))^.Data[3];
    CapSettle(Cap, Ord(not Ok), R);
  end;
  if Pending <> VUndefined then Pending := VUndefined;   { a capability function that threw: nothing observes it }
  PopRoots(2);
end;

{ 27.2.2.2 NewPromiseResolveThenableJob, whose resolving functions are the two newest temp roots, which it pops }
procedure RunThenableJob(Thenable, Then_: TValue);
var Fns: array[0..1] of TValue; R, E: TValue;
begin
  Fns[0] := RootAt(TempTop - 2); Fns[1] := RootAt(TempTop - 1);
  { a promise's own then meets no call or back edge: a refusal of the memory limit rejects the promise in its place }
  if not (PollInterrupt and CallValue(Then_, Thenable, @Fns[0], 2, R)) then
  begin
    E := TakePending;
    CallValue(RootAt(TempTop - 1), VUndefined, @E, 1, R);
  end;
  PopRoots(2);
end;

{ RunMicrotasks, with the reaction whose job runs in the temp root Running, undefined for a job of another kind }
function RunJobs(Running: Integer): Boolean;
var Q: PValueArray; J, Kind: Integer; A, B, C, R: TValue; Last: Boolean;
begin
  Result := True;
  while JobCount > 0 do
  begin
    if MemoryRefusalBetweenJobs then Exit(False);
    Q := VA(Jobs);
    if JobHead = JOB_SEG_JOBS then
    begin
      { the oldest segment is drained: the next one is the oldest, and this one the spare (or garbage) }
      Jobs := Q^.Data[0];
      Q^.Data[0] := VUndefined;
      if JobSpare = VUndefined then JobSpare := MkPtr(Q);
      JobHead := 0;
      Q := VA(Jobs);
    end;
    J := 1 + JobHead * 4;
    Kind := IntOf(Q^.Data[J]);
    { 9.10 ClearKeptObjects: the previous job's synchronous run is over }
    ClearKeptObjects;
    if Kind = jkThenable then
    begin
      { while the job is in the queue: refused the memory for them, it is the next one again }
      MakeResolvingFunctions(Q^.Data[J + 1], A, R);
      PushRoot(A); PushRoot(R);
      Q := VA(Jobs);
    end;
    B := Q^.Data[J + 2]; C := Q^.Data[J + 3];
    if Kind = jkReactions then
    begin
      { a settled promise's next reaction: the quad stays the oldest until its last one is taken, and its slot is
        cleared, so a reaction that has run (its derived promise and result) is not kept alive by the ones after it }
      ChainTake(Q^.Data[J + 1], A, R);
      ValueArrayStore(Q, J + 1, R);
      Last := ChainIsEmpty(R);
      Kind := jkReaction;
    end
    else
    begin
      A := Q^.Data[J + 1];
      Last := True;
    end;
    if Last then
    begin
      Q^.Data[J + 1] := VUndefined; Q^.Data[J + 2] := VUndefined; Q^.Data[J + 3] := VUndefined;
      Inc(JobHead);
    end;
    Dec(JobCount);
    { the queue empty: the jobs this one queues start its segment again (it is the newest) }
    if JobCount = 0 then begin JobHead := 0; JobTailN := 0; end;
    { a spent execution limit ends the run: the job that met it may have caught the abort (a reaction rejects) }
    if Aborting then
    begin
      if Kind = jkThenable then PopRoots(2);
      Exit(False);
    end;
    if Kind = jkReaction then TempRoots[Running] := A else TempRoots[Running] := VUndefined;
    case Kind of
      jkReaction: RunReactionJob(A, B, IntOf(C));
      jkThenable: RunThenableJob(B, C);
      jkCallback:
        begin
          { in the async context it was queued in }
          PushRoot(AsyncCtx);
          AsyncCtx := B;
          { a built-in that the script queued, as a built-in handler. The engine's own look at the limits themselves,
            an import to reject its promise (EnqueueCallbackIn) }
          Result := ((C = VTrue) or not (ObjOf(A)^.OKind in [okNative, okProxy, okBound]) or PollInterrupt) and
            CallValue(A, VUndefined, nil, 0, R);
          AsyncCtx := RootAt(TempTop - 1);
          PopRoots(1);
          if not Result and not Aborting and IsNoFailure(Pending) then
          begin
            Pending := VUndefined;
            Result := True;
          end;
          { the test runner attributes it to the unit that queued it }
          if not Result and JobErrorsToHost and not Aborting then
          begin
            RecordJobError(Pending);
            Pending := VUndefined;
            Result := True;
            { the jobs behind it, and the timers, go with it (GocciaTestRunner's DiscardPendingHostWork) }
            if JobErrorsDropWork then
            begin
              DiscardJobs;
              JobErrorDropsTimers := True;
              JobErrorDropsHostTasks := True;
              Exit(True);
            end;
          end;
          if not Result then Exit(False);   { reported like an uncaught exception }
        end;
    end;
    if Aborting then Exit(False);
  end;
end;

function RunMicrotasks: Boolean;
var Running: Integer;
begin
  Running := TempTop;
  PushRoot(VUndefined);
  try
    Result := RunJobs(Running);
  except
    if Assigned(ReactionStopped) and (TempRoots[Running] <> VUndefined) then
      ReactionStopped(VA(TempRoots[Running])^.Data[1]);
    raise;
  end;
  PopRoots(TempTop - Running);
end;

{ ---------------- constructor and statics ---------------- }

function Promise_Ctor(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var P, Proto, ResFn, RejFn, R, E: TValue; Fns: array[0..1] of TValue;
begin
  if CurNewTarget = VUndefined then Exit(ThrowTypeError('Promise constructor cannot be invoked without ''new'''));
  if not IsCallable(Arg(Args, Argc, 1)) then Exit(ThrowTypeError('Promise resolver is not a function'));
  { OrdinaryCreateFromConstructor(newTarget, %Promise.prototype%) }
  if CurNewTarget = PromiseCtor then Proto := PromiseProto
  else if not ProtoFromNewTarget(PromiseProto, Proto) then Exit(False);
  P := NewPromiseObj(Proto);
  PushRoot(P);
  MakeResolvingFunctions(P, ResFn, RejFn);
  PushRoot(ResFn); PushRoot(RejFn);
  Fns[0] := RootAt(TempTop - 2); Fns[1] := RootAt(TempTop - 1);
  if not CallValue(Args[1], VUndefined, @Fns[0], 2, R) then
  begin
    E := TakePending;
    if not CallValue(RootAt(TempTop - 1), VUndefined, @E, 1, R) then begin PopRoots(3); Exit(False); end;
  end;
  Res := RootAt(TempTop - 3);
  PopRoots(3);
  Result := True;
end;

function Promise_Then(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var C, Cap: TValue;
begin
  if not IsPromise(Args[0]) then Exit(ThrowTypeError('Promise.prototype.then called on incompatible receiver'));
  if not SpeciesCtor(Args[0], C) then Exit(False);
  if not NewPromiseCapability(C, Cap) then Exit(False);
  PushRoot(Cap);
  PerformThen(Args[0], rkThen, Arg(Args, Argc, 1), Arg(Args, Argc, 2), RootAt(TempTop - 1));
  Res := CapPromise(RootAt(TempTop - 1));
  PopRoots(1);
  Result := True;
end;

{ 27.2.5.1 Promise.prototype.catch: Invoke(promise, "then", undefined, onRejected) }
function Promise_Catch(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var F: TValue; A: array[0..1] of TValue;
begin
  if not GetV(Args[0], AtomThen, F) then Exit(False);
  if not IsCallable(F) then Exit(ThrowTypeError('then is not a function'));
  A[0] := VUndefined; A[1] := Arg(Args, Argc, 1);
  Result := CallValue(F, Args[0], @A[0], 2, Res);
end;

{ 27.2.5.3 Promise.prototype.finally: data of the closures [onFinally, C] }
function ValueThunk_N(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
begin
  Res := SelfData;
  Result := True;
end;

function Thrower_N(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
begin
  Pending := SelfData;
  Result := False;
end;

function FinallyStep(Args: TArgs; Argc: Integer; var Res: TValue; Throwing: Boolean): Boolean;
var D, R, P, F, Thunk: TValue; A: TValue;
begin
  D := SelfData;
  PushRoot(D); PushRoot(Arg(Args, Argc, 1));
  if not CallValue(VA(D)^.Data[0], VUndefined, nil, 0, R) then begin PopRoots(2); Exit(False); end;
  if not PromiseResolveC(VA(RootAt(TempTop - 2))^.Data[1], R, P) then begin PopRoots(2); Exit(False); end;
  PushRoot(P);
  if Throwing then Thunk := NewDataNative(Thrower_N, 0, RootAt(TempTop - 2))
  else Thunk := NewDataNative(ValueThunk_N, 0, RootAt(TempTop - 2));
  PushRoot(Thunk);
  if not GetV(RootAt(TempTop - 2), AtomThen, F) then begin PopRoots(4); Exit(False); end;
  A := RootAt(TempTop - 1);
  Result := CallValue(F, RootAt(TempTop - 2), @A, 1, Res);
  PopRoots(4);
end;

function ThenFinally_N(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
begin
  Result := FinallyStep(Args, Argc, Res, False);
end;

function CatchFinally_N(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
begin
  Result := FinallyStep(Args, Argc, Res, True);
end;

function Promise_Finally(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var C, D, F, OnF: TValue; A: array[0..1] of TValue;
begin
  if not IsObject(Args[0]) then Exit(ThrowTypeError('Promise.prototype.finally called on a non-object'));
  if not SpeciesCtor(Args[0], C) then Exit(False);
  OnF := Arg(Args, Argc, 1);
  PushRoot(OnF); PushRoot(C);
  if not IsCallable(OnF) then
  begin
    A[0] := OnF; A[1] := OnF;
  end
  else
  begin
    D := NewQuad(OnF, C, VUndefined, VUndefined);
    PushRoot(D);
    A[0] := NewDataNative(ThenFinally_N, 1, RootAt(TempTop - 1));
    PushRoot(A[0]);
    A[1] := NewDataNative(CatchFinally_N, 1, RootAt(TempTop - 2));
    A[0] := RootAt(TempTop - 1);
    PopRoots(2);
  end;
  PushRoot(A[0]); PushRoot(A[1]);
  if not GetV(Args[0], AtomThen, F) then begin PopRoots(4); Exit(False); end;
  if not IsCallable(F) then begin PopRoots(4); Exit(ThrowTypeError('then is not a function')); end;
  A[0] := RootAt(TempTop - 2); A[1] := RootAt(TempTop - 1);
  Result := CallValue(F, Args[0], @A[0], 2, Res);
  PopRoots(4);
end;

function Promise_Resolve(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
begin
  if not IsObject(Args[0]) then Exit(ThrowTypeError('Promise.resolve called on a non-object'));
  Result := PromiseResolveC(Args[0], Arg(Args, Argc, 1), Res);
end;

function Promise_Reject(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var Cap: TValue;
begin
  if not NewPromiseCapability(Args[0], Cap) then Exit(False);
  PushRoot(Cap);
  if not CapSettle(Cap, 1, Arg(Args, Argc, 1)) then begin PopRoots(1); Exit(False); end;
  Res := CapPromise(RootAt(TempTop - 1));
  PopRoots(1);
  Result := True;
end;

{ 27.2.4.8 Promise.try }
function Promise_Try(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var Cap, R: TValue;
begin
  if not IsObject(Args[0]) then Exit(ThrowTypeError('Promise.try called on a non-object'));
  { the callback first; its value through PromiseResolve (a promise of this constructor comes back as is), its
    throw through a new capability's reject }
  if CallValue(Arg(Args, Argc, 1), VUndefined, @Args[2], Max(0, Argc - 1), R) then
    Exit(PromiseResolveC(Args[0], R, Res));
  PushRoot(TakePending);
  if not NewPromiseCapability(Args[0], Cap) then begin PopRoots(1); Exit(False); end;
  PushRoot(Cap);
  if not CapSettle(RootAt(TempTop - 1), 1, RootAt(TempTop - 2)) then begin PopRoots(2); Exit(False); end;
  Res := CapPromise(RootAt(TempTop - 1));
  PopRoots(2);
  Result := True;
end;

{ 27.2.4.9 Promise.withResolvers }
function Promise_WithResolvers(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var Cap, O, ResFn, RejFn: TValue;
begin
  if Args[0] = PromiseCtor then
  begin
    { the fast capability has no functions: make them }
    Cap := NewPromiseObj(PromiseProto);
    PushRoot(Cap);
    MakeResolvingFunctions(Cap, ResFn, RejFn);
    PushRoot(ResFn); PushRoot(RejFn);
    Cap := NewQuad(RootAt(TempTop - 3), RootAt(TempTop - 2), RootAt(TempTop - 1), VUndefined);
    PopRoots(3);
  end
  else if not NewPromiseCapability(Args[0], Cap) then Exit(False);
  PushRoot(Cap);
  O := MkPtr(NewPlainObject(ObjectProto, 4));
  PushRoot(O);
  DefineOwn(O, AtomOf('promise'), VA(RootAt(TempTop - 2))^.Data[0], pfDefault);
  DefineOwn(RootAt(TempTop - 1), AtomResolve, VA(RootAt(TempTop - 2))^.Data[1], pfDefault);
  DefineOwn(RootAt(TempTop - 1), AtomOf('reject'), VA(RootAt(TempTop - 2))^.Data[2], pfDefault);
  Res := RootAt(TempTop - 1);
  PopRoots(2);
  Result := True;
end;

function Promise_Species(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
begin
  Res := Args[0];
  Result := True;
end;

{ ---------------- combinators (27.2.4.1-27.2.4.5) ----------------
  State shared by one call's element functions: a value array [values array, remaining (int), capability,
  kind]. An element function's data: [state, index, alreadyCalled, unused]. }
const
  ckAll = 0; ckAllSettled = 1; ckAny = 2;

function FinishCombinator(St: TValue): Boolean;
var E: TValue; O: PObj;
begin
  if IntOf(VA(St)^.Data[3]) = ckAny then
  begin
    { 27.2.4.3.1 steps 5.b.ii.1 and 5.e.vii.1: a new AggregateError whose errors property holds the reasons }
    PushRoot(St);
    E := AggregateErrorPrototype;
    O := NewObject(RootShapeFor(E), 4, okError);
    PushRoot(MkPtr(O));
    E := StrFromUnicode('All promises were rejected');
    DefineOwn(RootAt(TempTop - 1), AtomMessage, E, pfHidden);
    DefineOwn(RootAt(TempTop - 1), AtomOf('errors'), VA(RootAt(TempTop - 2))^.Data[0], pfHidden);
    AttachStack(RootAt(TempTop - 1));
    Result := CapSettle(VA(RootAt(TempTop - 2))^.Data[2], 1, RootAt(TempTop - 1));
    PopRoots(2);
    Exit;
  end;
  Result := CapSettle(VA(St)^.Data[2], 0, VA(St)^.Data[0]);
end;

{ a resolve (Settled 0) or reject (1) element function; data [state, index, alreadyCalled] }
function ElementFn(Args: TArgs; Argc: Integer; var Res: TValue; Settled: Integer): Boolean;
var D, St, V, O: TValue; Kind, N: Integer;
begin
  D := SelfData;
  Res := VUndefined;
  if VA(D)^.Data[2] = VTrue then Exit(True);
  VA(D)^.Data[2] := VTrue;
  St := VA(D)^.Data[0];
  Kind := IntOf(VA(St)^.Data[3]);
  PushRoot(D); PushRoot(St);
  V := Arg(Args, Argc, 1);
  if Kind = ckAllSettled then
  begin
    PushRoot(V);
    O := MkPtr(NewPlainObject(ObjectProto, 4));
    PushRoot(O);
    if Settled = 0 then
    begin
      DefineOwn(O, AtomOf('status'), MkPtr(AtomOf('fulfilled')), pfDefault);
      DefineOwn(RootAt(TempTop - 1), AtomValue, RootAt(TempTop - 2), pfDefault);
    end
    else
    begin
      DefineOwn(O, AtomOf('status'), MkPtr(AtomOf('rejected')), pfDefault);
      DefineOwn(RootAt(TempTop - 1), AtomOf('reason'), RootAt(TempTop - 2), pfDefault);
    end;
    V := RootAt(TempTop - 1);
    PopRoots(2);
  end;
  PushRoot(V);
  if not SetElemV(VA(RootAt(TempTop - 2))^.Data[0], MkInt(IntOf(VA(RootAt(TempTop - 3))^.Data[1])), V) then
  begin
    PopRoots(3);
    Exit(False);
  end;
  St := RootAt(TempTop - 2);
  N := IntOf(VA(St)^.Data[1]) - 1;
  VA(St)^.Data[1] := MkInt(N);
  Result := True;
  if N = 0 then Result := FinishCombinator(St);
  PopRoots(3);
end;

function AllResolve_N(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
begin
  Result := ElementFn(Args, Argc, Res, 0);
end;

function AllReject_N(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
begin
  Result := ElementFn(Args, Argc, Res, 1);
end;

{ 27.2.4.1-27.2.4.5: the loop over the iterable (Kind 3: race). The state shared by the element functions is
  [values or errors array, remaining count, capability, kind]. }
function CombinatorIn(CB, Kind: Integer; var Res: TValue): Boolean;
var Cap, Resolve, It, V, NextP, OnF, OnR, D, F, R, ResFn, RejFn, St: TValue; Index: Integer; Done, IterDone: Boolean;
  A: array[0..1] of TValue;
begin
  if not NewPromiseCapability(RootAt(CB), Cap) then Exit(False);
  if IsObject(Cap) then
  begin
    { a %Promise% capability gets its resolving functions now: every element shares their state }
    PushRoot(Cap);
    MakeResolvingFunctions(Cap, ResFn, RejFn);
    PushRoot(ResFn); PushRoot(RejFn);
    Cap := NewQuad(RootAt(TempTop - 3), RootAt(TempTop - 2), RootAt(TempTop - 1), VUndefined);
    PopRoots(3);
  end;
  PushRoot(Cap);
  { GetPromiseResolve(RootAt(CB)) }
  if not GetV(RootAt(CB), AtomResolve, Resolve) then
  begin
    Result := RejectWithPending(RootAt(TempTop - 1), Res);
    PopRoots(1);
    Exit;
  end;
  if not IsCallable(Resolve) then
  begin
    ThrowTypeError('Promise resolve is not a function');
    Result := RejectWithPending(RootAt(TempTop - 1), Res);
    PopRoots(1);
    Exit;
  end;
  PushRoot(Resolve);
  if not GetIterator(RootAt(CB + 1), It) then
  begin
    Result := RejectWithPending(RootAt(TempTop - 2), Res);
    PopRoots(2);
    Exit;
  end;
  PushRoot(It);
  St := MkPtr(NewArray(0, 4));
  St := NewQuad(St, MkInt(1), RootAt(TempTop - 3), MkInt(Kind));
  PushRoot(St);
  { roots: Cap -4, Resolve -3, It -2, St -1 }
  Index := 0;
  IterDone := False;
  while True do
  begin
    { nothing in a step reaches a back edge or a call to script when the iterable and Resolve are built in (an
      array, %Promise%), so the loop polls: a collection that found the heap over the limit is refused here,
      rejecting the result, rather than at the script's next call after a million steps }
    if not PollInterrupt then Break;
    if not IteratorStep(RootAt(TempTop - 2), V, Done) then begin IterDone := True; Break; end;
    if Done then
    begin
      IterDone := True;
      if Kind <> 3 then
      begin
        St := RootAt(TempTop - 1);
        VA(St)^.Data[1] := MkInt(IntOf(VA(St)^.Data[1]) - 1);
        if IntOf(VA(St)^.Data[1]) = 0 then
          if not FinishCombinator(St) then Break;
      end;
      Res := CapPromise(RootAt(TempTop - 4));
      PopRoots(4);
      Exit(True);
    end;
    PushRoot(V);
    { the values list's growth reserved first (ArrayPushChecked), so that the list stays within the memory limit }
    if (Kind <> 3) and not ArrayPushChecked(ObjOf(VA(RootAt(TempTop - 2))^.Data[0]), VUndefined) then
    begin
      PopRoots(1);
      Break;
    end;
    A[0] := RootAt(TempTop - 1);
    if not CallValue(RootAt(TempTop - 4), RootAt(CB), @A[0], 1, NextP) then begin PopRoots(1); Break; end;
    PushRoot(NextP);
    { roots: Cap -6, Resolve -5, It -4, St -3, V -2, NextP -1 }
    Cap := RootAt(TempTop - 6);
    if Kind = 3 then
    begin
      OnF := VA(Cap)^.Data[1];
      OnR := VA(Cap)^.Data[2];
    end
    else
    begin
      D := NewQuad(RootAt(TempTop - 3), MkInt(Index), VFalse, VUndefined);
      PushRoot(D);
      case Kind of
        ckAll:
          begin
            OnF := NewDataNative(AllResolve_N, 1, RootAt(TempTop - 1));
            OnR := VA(RootAt(TempTop - 7))^.Data[2];
          end;
        ckAllSettled:
          begin
            OnF := NewDataNative(AllResolve_N, 1, RootAt(TempTop - 1));
            PushRoot(OnF);
            OnR := NewDataNative(AllReject_N, 1, RootAt(TempTop - 2));
            OnF := RootAt(TempTop - 1);
            PopRoots(1);
          end;
      else
        begin
          OnR := NewDataNative(AllReject_N, 1, RootAt(TempTop - 1));
          OnF := VA(RootAt(TempTop - 7))^.Data[1];
        end;
      end;
      PopRoots(1);
      St := RootAt(TempTop - 3);
      VA(St)^.Data[1] := MkInt(IntOf(VA(St)^.Data[1]) + 1);
    end;
    { Invoke(nextPromise, "then", onFulfilled, onRejected) }
    PushRoot(OnF); PushRoot(OnR);
    if not GetV(RootAt(TempTop - 3), AtomThen, F) then begin PopRoots(4); Break; end;
    A[0] := RootAt(TempTop - 2); A[1] := RootAt(TempTop - 1);
    if not CallValue(F, RootAt(TempTop - 3), @A[0], 2, R) then begin PopRoots(4); Break; end;
    PopRoots(4);
    Inc(Index);
  end;
  { abrupt: close the iterator unless it failed itself, then reject }
  if not IterDone then IteratorCloseV(RootAt(TempTop - 2), True);
  Result := RejectWithPending(RootAt(TempTop - 4), Res);
  PopRoots(4);
end;

{ C and Iterable are rooted for the whole loop: the capability's constructor and every step run script, which can
  collect (and move them) }
function Combinator(C, Iterable: TValue; Kind: Integer; var Res: TValue): Boolean;
var CB: Integer;
begin
  CB := TempTop;
  PushRoot(C);
  PushRoot(Iterable);
  Result := CombinatorIn(CB, Kind, Res);
  PopRoots(2);
end;

function Promise_All(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
begin
  Result := Combinator(Args[0], Arg(Args, Argc, 1), ckAll, Res);
end;

function Promise_AllSettled(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
begin
  Result := Combinator(Args[0], Arg(Args, Argc, 1), ckAllSettled, Res);
end;

function Promise_Any(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
begin
  Result := Combinator(Args[0], Arg(Args, Argc, 1), ckAny, Res);
end;

function Promise_Race(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
begin
  Result := Combinator(Args[0], Arg(Args, Argc, 1), 3, Res);
end;

function QueueMicrotask(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
begin
  if not IsCallable(Arg(Args, Argc, 1)) then Exit(ThrowTypeError('queueMicrotask argument must be a function'));
  EnqueueJob(jkCallback, Args[1], AsyncCtx, VUndefined);
  Res := VUndefined;
  Result := True;
end;

procedure InitPromise;
var Q: PValueArray; F: TValue;
  { the function is made before the target is read: an argument list that read it first would keep its old cell
    when the allocation moves it (i386-win32 reads arguments in that order, #2662) }
  procedure Def(var Target: TValue; Key: PStr; Fn: TNativeFn; const Name: UnicodeString; Data: UInt32);
  var Fun: TValue;
  begin
    Fun := NewNativeFunctionData(Fn, Name, 1, Data);
    DefineOwn(Target, Key, Fun, pfHidden);
  end;
begin
  AddRoot(@PromiseProto); AddRoot(@PromiseCtor); AddRoot(@ThenFn); AddRoot(@AsyncGenNextFn); AddRoot(@Jobs); AddRoot(@JobTail); AddRoot(@JobSpare);
  AddRoot(@Scratch);
  RootInEngine(AsyncCtxRootedGen, [@AsyncCtx, @EntryAsyncCtx]);
  AtomThen := AtomOf('then');
  AtomResolve := AtomOf('resolve');
  RealmVals([@PromiseProto, @PromiseCtor, @ThenFn, @AsyncGenNextFn, @Scratch]);
  { the agent's job queue (9.5): all realms share it }
  if not RealmInit then
  begin
    Q := NewJobSegment;
    Jobs := MkPtr(Q);
    JobTail := Jobs;
    JobSpare := VUndefined;
    JobHead := 0; JobTailN := 0; JobCount := 0;
    { a test runner's attribution is its engine's: an engine made after a test host on this thread reports a
      throwing callback as uncaught }
    JobErrorsToHost := False;
    JobErrorsDropWork := False;
    JobErrorDropsTimers := False;
    JobErrorDropsHostTasks := False;
  end;
  AsyncStartHook := @AsyncStart;
  AsyncGenStartHook := @AsyncGenStart;
  AsyncFromSyncHook := @AsyncFromSync;
  if not RealmInit then AtomAGQueue := NewKeyAtom('asyncGeneratorQueue', kfInternal);   { one per agent }
  Def(AsyncGeneratorProto, AtomNext, AsyncGen_Method, 'next', 0);
  GetV(AsyncGeneratorProto, AtomNext, AsyncGenNextFn);
  Def(AsyncGeneratorProto, AtomOf('return'), AsyncGen_Method, 'return', 2);
  Def(AsyncGeneratorProto, AtomOf('throw'), AsyncGen_Method, 'throw', 1);
  Def(AsyncFromSyncIterProto, AtomNext, ASMethod, 'next', 0);
  Def(AsyncFromSyncIterProto, AtomOf('return'), ASMethod, 'return', 2);
  Def(AsyncFromSyncIterProto, AtomOf('throw'), ASMethod, 'throw', 1);

  PromiseProto := MkPtr(NewPlainObject(ObjectProto, 8));
  PromiseCtor := NewNativeFunction(Promise_Ctor, 'Promise', 1);
  DefineOwn(PromiseCtor, AtomPrototype, PromiseProto, 0);
  DefineOwn(PromiseProto, AtomConstructor, PromiseCtor, pfHidden);
  DefineOwn(GlobalObj, AtomOf('Promise'), PromiseCtor, pfHidden);
  DefineNative(PromiseProto, 'then', Promise_Then, 2);
  DefineNative(PromiseProto, 'catch', Promise_Catch, 1);
  DefineNative(PromiseProto, 'finally', Promise_Finally, 1);
  DefineOwn(PromiseProto, SymKey(SymToStringTagW), MkPtr(AtomOf('Promise')), pfConfigurable);
  DefineNative(PromiseCtor, 'resolve', Promise_Resolve, 1);
  DefineNative(PromiseCtor, 'reject', Promise_Reject, 1);
  DefineNative(PromiseCtor, 'all', Promise_All, 1);
  DefineNative(PromiseCtor, 'allSettled', Promise_AllSettled, 1);
  DefineNative(PromiseCtor, 'any', Promise_Any, 1);
  DefineNative(PromiseCtor, 'race', Promise_Race, 1);
  DefineNative(PromiseCtor, 'try', Promise_Try, 1);
  DefineNative(PromiseCtor, 'withResolvers', Promise_WithResolvers, 0);
  DefineNativeGetterKey(PromiseCtor, SymKey(SymSpecies), 'get [Symbol.species]', Promise_Species);
  { HTML §8.2 WindowOrWorkerGlobalScope / Web IDL §3.7.7: global operation is enumerable }
  F := NewNativeFunction(QueueMicrotask, 'queueMicrotask', 1);
  DefineOwn(GlobalObj, AtomOf('queueMicrotask'), F, pfDefault);
end;

function AsyncGeneratorNext: TValue;
begin
  Result := AsyncGenNextFn;
end;

function NewPendingPromise: TValue;
begin
  Result := NewPromiseObj(PromiseProto);
end;

procedure RejectPendingPromise(P, Reason: TValue);
begin
  RejectPromise(P, Reason);
end;

function PromiseCutShort(P: TValue): Boolean;
begin
  Result := (ObjOf(P)^.OFlags and pfCutShort) <> 0;
end;

procedure CutPromiseShort(P: TValue);
begin
  ObjOf(P)^.OFlags := ObjOf(P)^.OFlags or pfCutShort;
end;

function PromiseStatus(P: TValue; var Result_: TValue): Integer;
begin
  Result := ObjOf(P)^.Pad;
  Result_ := ObjOf(P)^.Aux1;
end;

procedure EnqueueCallback(F: TValue);
begin
  EnqueueCallbackIn(F, AsyncCtx);
end;

procedure EnqueueCallbackIn(F, Ctx: TValue);
begin
  EnqueueJob(jkCallback, F, Ctx, VTrue);
end;

procedure ResolvePendingPromise(P, V: TValue);
begin
  ResolvePromise(P, V);
end;

initialization
  {$I Goccia.Promise.ThreadState.inc}

end.
