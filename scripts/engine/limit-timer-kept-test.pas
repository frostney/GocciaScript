program LimitTimerKeptTest;

{ A run's deadline is kept by a thread that waits for the next run once its own has ended (Goccia.VM's
  IdleLimitTimers). Each run here is an engine of its own.

  One thread. Runs under a deadline one after another leave one thread behind, not one each. More runs at once than
  the 32 timers a process keeps leave 32 (both counted on Linux).

  The ended run's fire. The system can suspend the timer thread after its look at the clock, or after it has found
  its deadline unchanged and before its stores (LimitTimerHoldsFire, LimitTimerKeepsLockMs). A run ends there, and
  the next one takes the timer: the ended run's fire must not reach it, however long the timer thread was away.

  The next run's deadline. A kept timer sleeps until the ended run's deadline, or until it is woken when that
  deadline had fired. A run that takes it and never ends by itself is stopped at its own deadline, and not before it,
  after a run whose deadline was much later, after one whose deadline is still to come but sooner, and after one
  whose deadline had fired.

  Another thread's run. The next run is on the same thread or on another one: each of these is checked both ways.

  A forked child (on Linux). A child made by a plain fork inherits the list of kept timers and none of their threads:
  its runs must still stop at their deadlines.

  A run that is not stopped would never end, so a thread of the test's own watches those and ends the process with the
  name of the case.

  Prints "Kept deadline timers: passed". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  {$IFDEF UNIX}BaseUnix,{$ENDIF}
  {$IFDEF WINDOWS}Windows,{$ENDIF}
  SysUtils,
  Classes,
  Goccia.Core,
  Goccia.Embed,
  Goccia.ThreadCleanupRegistry,
  Goccia.VM;

const
  RUNS_IN_A_ROW = 50;
  SHORT_MS = 50;
  { a run under NEAR_MS ends well before it, and the one after it is still going then }
  NEAR_MS = 1000;
  PAST_NEAR_MS = 2500;
  FAR_MS = 600000;
  { the timers a process keeps, and more runs at once than that }
  KEPT_MOST = 32;
  RUNS_AT_ONCE = 40;
  { how long a script waits for the timer thread to be at its fire or past it, on a busy machine }
  HOLD_WAIT_MS = 20000;
  { longer than the stop of a run under SHORT_MS takes on a busy machine, and far shorter than FAR_MS }
  STOPPED_WITHIN_MS = 60000;
  ENDLESS = 'while (true) {}';
  WORK = 'const a = new Array(500).fill(1); let n = 0; for (const i of a) for (const j of a) n += j; ' +
    'if (n !== 250000) throw new Error("n is " + n);';

var
  GaveUp, Arrived: LongInt;
  { the case that runs a script without an end, and the number of such cases so far; Watched is 0 between them }
  WatchedName: string;
  Watched, WatchedCases: LongInt;

procedure Check(ACondition: Boolean; const AMessage: string);
begin
  if not ACondition then raise Exception.Create(AMessage);
end;

{ untilTimerHolds(): returns once the timer thread is at its fire }
function UntilTimerHolds(AArgs: PValue; AArgc: Integer; var AValue: TValue): Boolean;
var Started: QWord;
begin
  Started := GetTickCount64;
  while (LimitTimerHolding = 0) and (GetTickCount64 - Started < HOLD_WAIT_MS) do Sleep(1);
  if LimitTimerHolding = 0 then Inc(GaveUp);
  AValue := VUndefined;
  Result := True;
end;

{ untilTimerLetsGo(): returns once the timer thread is past its fire, made or not }
function UntilTimerLetsGo(AArgs: PValue; AArgc: Integer; var AValue: TValue): Boolean;
var Started: QWord;
begin
  Started := GetTickCount64;
  while (LimitTimerHolding <> 0) and (GetTickCount64 - Started < HOLD_WAIT_MS) do Sleep(1);
  if LimitTimerHolding <> 0 then Inc(GaveUp);
  AValue := VUndefined;
  Result := True;
end;

{ everyoneIsHere(): returns once every run of RUNS_AT_ONCE has called it }
function EveryoneIsHere(AArgs: PValue; AArgc: Integer; var AValue: TValue): Boolean;
var Started: QWord;
begin
  InterLockedIncrement(Arrived);
  Started := GetTickCount64;
  while (Arrived < RUNS_AT_ONCE) and (GetTickCount64 - Started < HOLD_WAIT_MS) do Sleep(1);
  if Arrived < RUNS_AT_ONCE then InterLockedIncrement(GaveUp);
  AValue := VUndefined;
  Result := True;
end;

function RunUnder(ATimeoutMs: Int64; const ASource: UnicodeString): TGocciaRunResult;
var
  Engine: TGocciaEngine;
  ErrorText: UnicodeString;
  Profile: TLangProfile;
begin
  Engine := TGocciaEngine.Create;
  try
    Profile := Engine.Profile;
    Profile.WhileLoop := True;
    Engine.Profile := Profile;
    Engine.TimeoutMs := ATimeoutMs;
    if not Engine.PrepareHost(ErrorText) then raise Exception.Create('host setup: ' + string(ErrorText));
    DefineNative(GlobalObj, 'untilTimerHolds', @UntilTimerHolds, 0);
    DefineNative(GlobalObj, 'untilTimerLetsGo', @UntilTimerLetsGo, 0);
    DefineNative(GlobalObj, 'everyoneIsHere', @EveryoneIsHere, 0);
    Result := Engine.Run('kept-timer.js', ASource);
  finally
    Engine.Free;
  end;
end;

type
  { a run on a thread of its own }
  TRunThread = class(TThread)
  protected
    procedure Execute; override;
  public
    TimeoutMs: Int64;
    Source: UnicodeString;
    RunResult: TGocciaRunResult;
    Raised: string;
  end;

procedure TRunThread.Execute;
begin
  try
    RunResult := RunUnder(TimeoutMs, Source);
  except
    on E: Exception do Raised := E.Message;
  end;
  RunThreadvarCleanups;
end;

function StartRun(ATimeoutMs: Int64; const ASource: UnicodeString): TRunThread;
begin
  Result := TRunThread.Create(True, 64 * 1024 * 1024);
  Result.TimeoutMs := ATimeoutMs;
  Result.Source := ASource;
  Result.Start;
end;

function EndRun(AThread: TRunThread): TGocciaRunResult;
var Raised: string;
begin
  AThread.WaitFor;
  Result := AThread.RunResult;
  Raised := AThread.Raised;
  AThread.Free;
  if Raised <> '' then raise Exception.Create('a run on another thread: ' + Raised);
end;

{ the run on this thread, or with AElsewhere on another one }
function RunWhere(AElsewhere: Boolean; ATimeoutMs: Int64; const ASource: UnicodeString): TGocciaRunResult;
begin
  if AElsewhere then Result := EndRun(StartRun(ATimeoutMs, ASource)) else Result := RunUnder(ATimeoutMs, ASource);
end;

procedure ExpectOk(const AName: string; ATimeoutMs: Int64; const ASource: UnicodeString; AElsewhere: Boolean = False);
var R: TGocciaRunResult;
begin
  R := RunWhere(AElsewhere, ATimeoutMs, ASource);
  Check(R.Ok, Format('%s should run to its end: aborted=%d, %s', [AName, Ord(R.Aborted), string(R.ErrorMessage)]));
end;

type
  { ends the process when a case is still going STOPPED_WITHIN_MS after it began }
  TWatchThread = class(TThread)
  protected
    procedure Execute; override;
  end;

procedure TWatchThread.Execute;
var Seen, Current: LongInt; Since: QWord;
begin
  Seen := 0;
  Since := 0;
  while not Terminated do
  begin
    Sleep(50);
    Current := InterLockedExchangeAdd(Watched, 0);
    if Current <> Seen then
    begin
      Seen := Current;
      Since := GetTickCount64;
    end
    else if (Current <> 0) and (GetTickCount64 - Since > STOPPED_WITHIN_MS) then
    begin
      WriteLn('Kept deadline timers: ', WatchedName, ' should be stopped at its deadline, and still runs');
      Flush(Output);
      { not Halt: it would wait for the run }
      {$IFDEF WINDOWS}TerminateProcess(GetCurrentProcess, 1);{$ELSE}FpExit(1);{$ENDIF}
    end;
  end;
end;

procedure ExpectStopped(const AName: string; ATimeoutMs: Int64; AElsewhere: Boolean);
var R: TGocciaRunResult; Started: QWord; Elapsed: Int64;
begin
  Started := GetTickCount64;
  WatchedName := AName;
  if AElsewhere then WatchedName := WatchedName + ', on another thread';
  Inc(WatchedCases);
  InterLockedExchange(Watched, WatchedCases);
  try
    R := RunWhere(AElsewhere, ATimeoutMs, ENDLESS);
  finally
    InterLockedExchange(Watched, 0);
  end;
  Elapsed := GetTickCount64 - Started;
  Check(not R.Ok and (R.Aborted = gaTimeout) and (Elapsed >= ATimeoutMs) and (Elapsed <= STOPPED_WITHIN_MS),
    Format('%s should be stopped at its deadline: ok=%s, aborted=%d, after %d ms, %s', [AName, BoolToStr(R.Ok, True),
    Ord(R.Aborted), Elapsed, string(R.ErrorMessage)]));
end;

{$IFDEF LINUX}
function ThreadCount: Integer;
var Entry: TSearchRec;
begin
  Result := 0;
  if FindFirst('/proc/self/task/*', faAnyFile, Entry) = 0 then
  begin
    repeat
      if Entry.Name[1] <> '.' then Inc(Result);
    until FindNext(Entry) <> 0;
    FindClose(Entry);
  end;
end;

{ the process has ACount threads: one that was joined is gone from the list a moment later }
procedure ExpectThreads(ACount: Integer; const AWhat: string);
var Started: QWord;
begin
  Started := GetTickCount64;
  while (ThreadCount <> ACount) and (GetTickCount64 - Started < HOLD_WAIT_MS) do Sleep(5);
  Check(ThreadCount = ACount, Format('%s: %d threads, not %d', [AWhat, ThreadCount, ACount]));
end;

{ more runs at once than the timers a process keeps }
procedure ManyAtOnce(ABefore: Integer);
var Threads: array[1..RUNS_AT_ONCE] of TRunThread; I: Integer; R: TGocciaRunResult;
begin
  for I := 1 to RUNS_AT_ONCE do Threads[I] := StartRun(FAR_MS, 'everyoneIsHere();');
  for I := 1 to RUNS_AT_ONCE do
  begin
    R := EndRun(Threads[I]);
    Check(R.Ok, Format('run %d of many at once should run to its end: %s', [I, string(R.ErrorMessage)]));
  end;
  Check(GaveUp = 0, 'the runs should all go on at once');
  ExpectThreads(ABefore + KEPT_MOST, 'the timers many runs at once leave');
end;

{ a child of this process, with a timer kept in it, whose run never ends by itself }
procedure ForkedChild;
var Child: TPid; Status: cint; Started: QWord;
begin
  Child := FpFork;
  Check(Child >= 0, 'the process should fork');
  if Child = 0 then
  begin
    if RunUnder(SHORT_MS, ENDLESS).Aborted = gaTimeout then FpExit(0) else FpExit(1);
  end;
  Started := GetTickCount64;
  Status := 0;
  while FpWaitPid(Child, Status, WNOHANG) = 0 do
  begin
    if GetTickCount64 - Started > STOPPED_WITHIN_MS then
    begin
      FpKill(Child, SIGKILL);
      FpWaitPid(Child, Status, 0);
      raise Exception.Create('a run in a forked child should be stopped at its deadline, and went on');
    end;
    Sleep(5);
  end;
  Check(WIFEXITED(Status) and (WEXITSTATUS(Status) = 0),
    Format('a run in a forked child should be stopped at its deadline: status %d', [Status]));
end;
{$ENDIF}

{ a run that ends with its timer thread at its fire, then one that takes the timer and must not be stopped by it }
procedure LateFire(AKeepsLock, AElsewhere: Boolean);
const NEXT = 'untilTimerLetsGo(); ' + WORK;
var MoveWaits: LongInt; Where: string;
begin
  if AKeepsLock then Where := 'before its stores' else Where := 'after its look at the clock';
  LimitTimerHoldsFire := not AKeepsLock;
  if AKeepsLock then LimitTimerKeepsLockMs := HOLD_WAIT_MS div 2;
  MoveWaits := LimitTimerMoveWaits;
  try
    ExpectOk('a run whose timer thread is held ' + Where, SHORT_MS, 'untilTimerHolds();');
    ExpectOk('the run after one whose timer thread was held ' + Where, FAR_MS, NEXT, AElsewhere);
  finally
    LimitTimerHoldsFire := False;
    LimitTimerKeepsLockMs := 0;
  end;
  Check(GaveUp = 0, 'the timer thread should come to its fire ' + Where + ' and go past it');
  if AKeepsLock then
    Check(LimitTimerMoveWaits > MoveWaits, 'the end of the run should wait for a timer thread that is at its stores');
end;

var
  I: Integer;
  Elsewhere: Boolean;
  Watch: TWatchThread;
{$IFDEF LINUX}
  Before: Integer;
{$ENDIF}

begin
  try
    Watch := TWatchThread.Create(False);
    {$IFDEF LINUX}Before := ThreadCount;{$ENDIF}
    for I := 1 to RUNS_IN_A_ROW do ExpectOk('run ' + IntToStr(I), FAR_MS, '1 + 1;');
    {$IFDEF LINUX}ExpectThreads(Before + 1, 'the timers runs one after another leave');{$ENDIF}
    for Elsewhere := False to True do
    begin
      LateFire(False, Elsewhere);
      LateFire(True, Elsewhere);
      ExpectOk('a run under a far deadline', FAR_MS, '1 + 1;');
      ExpectStopped('a run after one under a far deadline', SHORT_MS, Elsewhere);
      ExpectStopped('a run after one its deadline stopped', SHORT_MS, Elsewhere);
      ExpectOk('a run under a near deadline', NEAR_MS, '1 + 1;');
      ExpectStopped('a run after one under a near deadline', PAST_NEAR_MS, Elsewhere);
      ExpectOk('a run after ones their deadlines stopped', FAR_MS, WORK);
    end;
    {$IFDEF LINUX}
    ExpectThreads(Before + 1, 'the timers runs on two threads leave');
    ForkedChild;
    ManyAtOnce(Before);
    {$ENDIF}
    Watch.Terminate;
    Watch.WaitFor;
    Watch.Free;
    WriteLn('Kept deadline timers: passed');
  except
    on E: Exception do
    begin
      WriteLn('Kept deadline timers: ', E.Message);
      Halt(1);
    end;
  end;
end.
