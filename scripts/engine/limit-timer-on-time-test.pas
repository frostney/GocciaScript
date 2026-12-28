program LimitTimerOnTimeTest;

{ A run under a deadline stops at the deadline, not when the system lets a late timed wait end (ADR 0314). Two parts.
  CI runs it on Linux and on both macOS runner types.

  On every platform with threads: the timer's fire ends a wait the engine's thread is in. A native waits for an event
  that nothing sets, for 20 s in one wait (Goccia.NativeLimits' WaitForNativeEvent), under a deadline of 200 ms: the
  run must end as a timeout within two seconds, however busy the machine is. An engine whose fire does not end the
  wait holds the run for the 20 s. A native that goes on waiting past the fire, in slices, still sleeps: its waits do
  not return at once, and a long wait it starts then is cut short. A deadline far off (2e13 ms, which macOS refuses
  as a kqueue timer) leaves the timer thread asleep: a run of 300 ms under it takes little processor time. On Linux
  and macOS that deadline is counted on the monotonic clock, which setting the machine's time does not move (#3774).

  On macOS: the timer thread sleeps on a critical kqueue timer, which the system barely delays. The run holds one
  kqueue more than the process held before it, that kqueue closes on exec, and it is closed when the run ends. A
  loop, calls, native work, an Atomics.wait and the native wait then run under a deadline of 200 ms, where macOS
  lets a plain timed wait end up to 75 ms late. In each the timer must fire within 20 ms of the deadline in three of
  five attempts, and every attempt must end as a timeout. A loop that starts with no file descriptor left, so that
  its timer makes no kqueue, must still end as a timeout, with no kqueue more. With --plain-wait every timer sleeps
  in the plain timed wait (Goccia.VM's LimitTimerPlainWait), as main's did.

  Prints "Limit timer on time: passed". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads, BaseUnix,{$ENDIF}
  SysUtils,
  Classes,
  Goccia.Core,
  Goccia.Embed,
  Goccia.NativeLimits,
  Goccia.TimingUtils,
  Goccia.VM;

const
  DEADLINE_MS = 200;
  { the latest the timer may fire after the deadline (Goccia.VM's LimitTimerFiredLateMs): on hosted runners the
    critical timer woke more than 20 ms late in 1 of 169 attempts, and the plain timed wait in about two of three.
    The timer's fire, not the run's end, which also waits for the engine's own thread to reach its next look. At
    normal priority, because at background priority macOS can run the timer thread late on Apple silicon, with the
    critical timer too }
  FIRE_LATE_MOST_MS = 20;
  { on time in three of five attempts: a hosted runner can hold the whole process up for an attempt or two, and the
    plain timed wait has to come in time in every case to pass }
  ON_TIME_NEEDED = 3;
  ON_TIME_TRIES = 5;
  { a wait the fire does not end: 20 s, so that three attempts stay inside the CI step's time limit }
  LONG_WAIT_MS = 20000;
  { how long nativeWaitOn() goes on waiting, past the deadline, without looking at the run's interrupt }
  WAIT_ON_MS = 500;
  { the most waits nativeWaitOn() may make: waits of a millisecond or more once the deadline has fired, and of 50 ms
    before. A wait that returned at once would make millions }
  WAIT_ON_MOST_CALLS = 2000;
  { the latest a run whose wait the fire ends may take, however busy the machine is }
  WOKEN_BOUND_MS = 2000;
  { a deadline further off than the system's longest kqueue timer, and how long nativeIdle() keeps the run under it }
  FAR_DEADLINE_MS = 20000000000000;
  IDLE_MS = 300;
  { the most processor time the process may use while the run idles: a timer thread that did not sleep would use
    all of IDLE_MS }
  IDLE_MOST_CPU_MS = 100;
  { the longest the run under the far deadline may take, with its engine's end: main's timer thread, given a nap past
    2^31 ms, could fail to stop, and the end of the run waited for it }
  FAR_RUN_MOST_MS = 10000;

{$IFDEF DARWIN}

type
  TTimeSpec = record
    Sec: PtrInt;
    NSec: PtrInt;
  end;

function kevent(AKQ: LongInt; AChanges: Pointer; ANChanges: LongInt; AEvents: Pointer; ANEvents: LongInt;
  ATimeout: Pointer): LongInt; cdecl; external 'c' name 'kevent';

const
  { the descriptors looked at for kqueues: the test opens few }
  LOOKED_AT_FILES = 1024;
  RLIMIT_NOFILE = 8;
  { the file descriptors the process may hold while the run has none left }
  FEW_FILES = 64;
{$ENDIF}

{$IFDEF UNIX}
{ the process's processor time, in CLOCKS_PER_SEC }
function clock: PtrUInt; cdecl; external 'c' name 'clock';

const
  { as XSI fixes it, on macOS and Linux alike }
  CLOCKS_PER_SEC = 1000000;
{$ENDIF}

type
  { ends the process with a failure when the run under the far deadline has not ended in FAR_RUN_MOST_MS }
  TFarWatchdog = class(TThread)
  protected
    procedure Execute; override;
  end;

var
  FarDone: PRTLEvent;

procedure TFarWatchdog.Execute;
begin
  RTLEventWaitFor(FarDone, FAR_RUN_MOST_MS);
  if Terminated then Exit;
  WriteLn('Limit timer on time: FAILED: a run under a deadline of ', FAR_DEADLINE_MS, ' ms did not end within ',
    FAR_RUN_MOST_MS, ' ms: the timer thread did not stop');
  Flush(Output);
  Halt(1);
end;

procedure Check(ACondition: Boolean; const AMessage: string);
begin
  if ACondition then Exit;
  raise Exception.Create(AMessage);
end;

var
  { the event nativeWait() waits for: nothing sets it }
  NeverSet: PRTLEvent;
  WaitReturned: Boolean;
  { the waits nativeWaitOn() made }
  WaitOnCalls: Int64;
  { the deadline RunTimed's runs are under }
  RunDeadlineMs: Int64 = DEADLINE_MS;
  { the processor time the process used while nativeIdle() slept }
  IdleCpuMs: Int64;
  { what is left of the run's deadline when nativeIdle() starts, by the monotonic clock }
  LeftAtIdleMs: Int64;
  { macOS: the run starts with no file descriptor left, so its timer makes no kqueue }
  NoFilesLeft: Boolean;
  { macOS: what nativeQueues() saw during the run: the kqueues open, and how many of them close on exec }
  QueuesInRun, CloseOnExecQueuesInRun: Integer;

{ nativeWait(): one wait of LONG_WAIT_MS for an event nothing sets, as a unit below the engine waits for its worker }
function NativeWait(AArgs: PValue; AArgc: Integer; var AValue: TValue): Boolean;
begin
  WaitForNativeEvent(NeverSet, LONG_WAIT_MS);
  WaitReturned := True;
  AValue := VUndefined;
  Result := True;
end;

{ nativeWaitOn(): waits in slices of 50 ms for WAIT_ON_MS, looking at nothing but the clock, as a provider's download
  waits for its worker until its own deadline, then once for LONG_WAIT_MS }
function NativeWaitOn(AArgs: PValue; AArgc: Integer; var AValue: TValue): Boolean;
var Started: QWord;
begin
  Started := GetTickCount64;
  WaitOnCalls := 0;
  while GetTickCount64 - Started < WAIT_ON_MS do
  begin
    WaitForNativeEvent(NeverSet, 50);
    Inc(WaitOnCalls);
  end;
  WaitForNativeEvent(NeverSet, LONG_WAIT_MS);
  AValue := VUndefined;
  Result := True;
end;

{$IFDEF UNIX}
{ nativeIdle(): notes the deadline, sleeps IDLE_MS, and measures the processor time the process used meanwhile }
function NativeIdle(AArgs: PValue; AArgc: Integer; var AValue: TValue): Boolean;
var Before: PtrUInt;
begin
  LeftAtIdleMs := Int64(LimitDeadline) - GetMilliseconds;
  Before := clock;
  Sleep(IDLE_MS);
  IdleCpuMs := Int64(clock - Before) * 1000 div CLOCKS_PER_SEC;
  AValue := VUndefined;
  Result := True;
end;
{$ENDIF}

{$IFDEF DARWIN}
{ the kqueues the process holds, and how many of them close on exec: a kevent call with no change and no event
  returns 0 on a kqueue, and fails on any other descriptor }
function CountQueues(out ACloseOnExec: Integer): Integer;
var Fd: LongInt; Zero: TTimeSpec;
begin
  Zero.Sec := 0;
  Zero.NSec := 0;
  Result := 0;
  ACloseOnExec := 0;
  for Fd := 0 to LOOKED_AT_FILES - 1 do
    if (FpFcntl(Fd, F_GETFD) >= 0) and (kevent(Fd, nil, 0, nil, 0, @Zero) = 0) then
    begin
      Inc(Result);
      if (FpFcntl(Fd, F_GETFD) and FD_CLOEXEC) <> 0 then Inc(ACloseOnExec);
    end;
end;

{ nativeQueues(): counts the kqueues while the run's timer lives }
function NativeQueues(AArgs: PValue; AArgc: Integer; var AValue: TValue): Boolean;
begin
  QueuesInRun := CountQueues(CloseOnExecQueuesInRun);
  AValue := VUndefined;
  Result := True;
end;
{$ENDIF}

{ nativeWork(): native work that polls the run's limits until they stop it }
function NativeWork(AArgs: PValue; AArgc: Integer; var AValue: TValue): Boolean;
begin
  try
    while True do CheckNativeWork;
  except
    on ENativeWorkStopped do Exit(False);
  end;
end;

{$IFDEF DARWIN}
procedure GiveFilesBack(const AFiles: array of cint; ACount: Integer; const ALimit: TRLimit); forward;

{ takes every file descriptor the process may still open, under a limit lowered to FEW_FILES; Limit keeps the old
  one for GiveFilesBack. One that fails gives back what it took before it raises }
procedure TakeEveryFile(var AFiles: array of cint; out ACount: Integer; out ALimit: TRLimit);
var Lowered: TRLimit; Fd: cint;
begin
  ACount := 0;
  Check(FpGetRLimit(RLIMIT_NOFILE, @ALimit) = 0, 'the file limit could not be read');
  Lowered := ALimit;
  Lowered.rlim_cur := FEW_FILES;
  Check(FpSetRLimit(RLIMIT_NOFILE, @Lowered) = 0, 'the file limit could not be lowered');
  repeat
    Fd := FpOpen('/dev/null', O_RDONLY);
    if Fd >= 0 then
    begin
      AFiles[ACount] := Fd;
      Inc(ACount);
    end;
  until (Fd < 0) or (ACount > High(AFiles));
  if Fd >= 0 then
  begin
    GiveFilesBack(AFiles, ACount, ALimit);
    raise Exception.Create('the process could still open a file');
  end;
end;

procedure GiveFilesBack(const AFiles: array of cint; ACount: Integer; const ALimit: TRLimit);
var I: Integer;
begin
  for I := 0 to ACount - 1 do FpClose(AFiles[I]);
  FpSetRLimit(RLIMIT_NOFILE, @ALimit);
end;
{$ENDIF}

function RunTimed(const ASource: UnicodeString; out AElapsedMs: Int64): TGocciaRunResult;
var
  Engine: TGocciaEngine;
  ErrorText: UnicodeString;
  Profile: TLangProfile;
  Started: QWord;
  {$IFDEF DARWIN}
  Files: array[0..FEW_FILES] of cint;
  FileCount: Integer;
  Limit: TRLimit;
  Taken: Boolean;
  {$ENDIF}
begin
  Engine := TGocciaEngine.Create;
  try
    Check(Engine.PrepareHost(ErrorText), 'host setup failed: ' + ErrorText);
    Profile := Engine.Profile;
    Profile.WhileLoop := True;
    Engine.Profile := Profile;
    DefineNative(GlobalObj, 'nativeWait', @NativeWait, 0);
    DefineNative(GlobalObj, 'nativeWork', @NativeWork, 0);
    DefineNative(GlobalObj, 'nativeWaitOn', @NativeWaitOn, 0);
    {$IFDEF UNIX}
    DefineNative(GlobalObj, 'nativeIdle', @NativeIdle, 0);
    {$ENDIF}
    {$IFDEF DARWIN}
    DefineNative(GlobalObj, 'nativeQueues', @NativeQueues, 0);
    {$ENDIF}
    Engine.TimeoutMs := RunDeadlineMs;
    {$IFDEF DARWIN}
    FileCount := 0;
    Taken := False;
    try
      if NoFilesLeft then
      begin
        TakeEveryFile(Files, FileCount, Limit);
        Taken := True;
      end;
    {$ENDIF}
      Started := GetTickCount64;
      Result := Engine.Run('limit-timer.js', ASource);
      AElapsedMs := Int64(GetTickCount64 - Started);
    {$IFDEF DARWIN}
    finally
      if Taken then GiveFilesBack(Files, FileCount, Limit);
    end;
    {$ENDIF}
  finally
    Engine.Free;
  end;
end;

function Outcome(const AResult: TGocciaRunResult): string;
begin
  if AResult.Aborted = gaTimeout then
    Result := 'a timeout'
  else if AResult.Ok then
    Result := 'a run to its end'
  else
    Result := 'the error ' + string(AResult.ErrorMessage);
end;

{ the case ends as a timeout in each of three attempts, within ABoundMs of its start in at least one of them }
procedure ExpectStop(const AName: string; const ASource: UnicodeString; ABoundMs: Int64);
var
  Attempt: Integer;
  RunResult: TGocciaRunResult;
  ElapsedMs: Int64;
  Seen: string;
begin
  Seen := '';
  for Attempt := 1 to 3 do
  begin
    RunResult := RunTimed(ASource, ElapsedMs);
    Check(RunResult.Aborted = gaTimeout, AName + ' under a deadline of ' + IntToStr(DEADLINE_MS) + ' ms ended in ' +
      Outcome(RunResult));
    if Seen <> '' then Seen := Seen + ', ';
    Seen := Seen + IntToStr(ElapsedMs) + ' ms';
    if ElapsedMs <= ABoundMs then Exit;
  end;
  raise Exception.Create(AName + ' under a deadline of ' + IntToStr(DEADLINE_MS) + ' ms should end within ' +
    IntToStr(ABoundMs) + ' ms in one of three attempts, and ended after ' + Seen);
end;

{ the case ends as a timeout within WOKEN_BOUND_MS in each of ON_TIME_TRIES attempts, and its timer fires within
  FIRE_LATE_MOST_MS of the deadline in ON_TIME_NEEDED of them }
procedure ExpectTimerOnTime(const AName: string; const ASource: UnicodeString);
var
  Attempt, OnTime: Integer;
  RunResult: TGocciaRunResult;
  ElapsedMs, LateMs: Int64;
  Seen: string;
begin
  Seen := '';
  OnTime := 0;
  for Attempt := 1 to ON_TIME_TRIES do
  begin
    LimitTimerFiredLateMs := -1;
    RunResult := RunTimed(ASource, ElapsedMs);
    LateMs := LimitTimerFiredLateMs;
    Check(RunResult.Aborted = gaTimeout, AName + ' under a deadline of ' + IntToStr(DEADLINE_MS) + ' ms ended in ' +
      Outcome(RunResult));
    Check(ElapsedMs <= WOKEN_BOUND_MS, AName + ' under a deadline of ' + IntToStr(DEADLINE_MS) + ' ms ended after ' +
      IntToStr(ElapsedMs) + ' ms');
    if Seen <> '' then Seen := Seen + ', ';
    if LateMs < 0 then Seen := Seen + 'not' else Seen := Seen + IntToStr(LateMs) + ' ms late';
    Seen := Seen + ' (the run ended after ' + IntToStr(ElapsedMs) + ' ms)';
    if (LateMs >= 0) and (LateMs <= FIRE_LATE_MOST_MS) then Inc(OnTime);
    if OnTime >= ON_TIME_NEEDED then Exit;
    if Attempt - OnTime > ON_TIME_TRIES - ON_TIME_NEEDED then Break;
  end;
  raise Exception.Create('the timer of ' + AName + ' under a deadline of ' + IntToStr(DEADLINE_MS) +
    ' ms should fire within ' + IntToStr(FIRE_LATE_MOST_MS) + ' ms of it in ' + IntToStr(ON_TIME_NEEDED) + ' of ' +
    IntToStr(ON_TIME_TRIES) + ' attempts, and fired ' + Seen);
end;

var
  RunResult: TGocciaRunResult;
  ElapsedMs: Int64;
  Watchdog: TFarWatchdog;
{$IFDEF DARWIN}
  QueuesBefore, CloseOnExecBefore: Integer;
{$ENDIF}

begin
  try
    if (ParamCount >= 1) and (ParamStr(1) = '--plain-wait') then LimitTimerPlainWait := True;
    NeverSet := RTLEventCreate;

    { every platform with threads: the fire ends a wait in one piece, which would otherwise last LONG_WAIT_MS }
    WaitReturned := False;
    ExpectStop('a long native wait', 'nativeWait(); while (true) {}', WOKEN_BOUND_MS);
    Check(WaitReturned, 'the run ended, but not after the native wait returned');
    { a wait that goes on past the fire sleeps, and does not spin }
    ExpectStop('a native wait that goes on past the deadline', 'nativeWaitOn(); while (true) {}', WOKEN_BOUND_MS);
    Check(WaitOnCalls <= WAIT_ON_MOST_CALLS, 'a native wait that goes on past the deadline waited ' +
      IntToStr(WaitOnCalls) + ' times in ' + IntToStr(WAIT_ON_MS) + ' ms, more than ' + IntToStr(WAIT_ON_MOST_CALLS) +
      ': its waits returned at once');
    {$IFDEF UNIX}
    { a deadline far off: the timer thread sleeps until a day has passed, and looks at the clock again then }
    RunDeadlineMs := FAR_DEADLINE_MS;
    FarDone := RTLEventCreate;
    Watchdog := TFarWatchdog.Create(False);
    RunResult := RunTimed('nativeIdle();', ElapsedMs);
    Watchdog.Terminate;
    RTLEventSetEvent(FarDone);
    Watchdog.WaitFor;
    Watchdog.Free;
    RTLEventDestroy(FarDone);
    RunDeadlineMs := DEADLINE_MS;
    Check(RunResult.Ok, 'a run under a deadline of ' + IntToStr(FAR_DEADLINE_MS) + ' ms ended in ' +
      Outcome(RunResult));
    Check(IdleCpuMs <= IDLE_MOST_CPU_MS, 'the process used ' + IntToStr(IdleCpuMs) + ' ms of processor time in ' +
      IntToStr(IDLE_MS) + ' ms of a run under a deadline of ' + IntToStr(FAR_DEADLINE_MS) +
      ' ms, more than ' + IntToStr(IDLE_MOST_CPU_MS) + ': the timer thread did not sleep');
    { a deadline on the wall clock, as macOS's was, is the time since 1970 further off than that }
    Check((LeftAtIdleMs <= FAR_DEADLINE_MS) and (LeftAtIdleMs >= FAR_DEADLINE_MS - FAR_RUN_MOST_MS), 'a deadline of ' +
      IntToStr(FAR_DEADLINE_MS) + ' ms was ' + IntToStr(LeftAtIdleMs) +
      ' ms away by the monotonic clock: it follows another clock');
    {$ENDIF}

    {$IFDEF DARWIN}
    { macOS: the timer's kqueue is the run's one more, closes on exec, and is given back when the run ends }
    QueuesBefore := CountQueues(CloseOnExecBefore);
    ExpectStop('a loop that counts the kqueues', 'nativeQueues(); while (true) {}', WOKEN_BOUND_MS);
    { with the plain wait the timer makes none, and the count must not find one }
    Check(QueuesInRun = QueuesBefore + Ord(not LimitTimerPlainWait), 'a run under a deadline held ' +
      IntToStr(QueuesInRun) + ' kqueues, where the process held ' + IntToStr(QueuesBefore) + ' before it');
    Check(CloseOnExecQueuesInRun = CloseOnExecBefore + Ord(not LimitTimerPlainWait),
      'the timer''s kqueue does not close on exec');
    Check(CountQueues(CloseOnExecBefore) = QueuesBefore, 'the timer''s kqueue was not closed when the run ended');

    { macOS: a plain timed wait ends up to 75 ms late; the critical timer barely }
    ExpectTimerOnTime('a loop', 'while (true) {}');
    ExpectTimerOnTime('a loop of calls', 'const f = (n) => n + 1; let i = 0; while (true) { i = f(i); }');
    ExpectTimerOnTime('native work', 'nativeWork();');
    ExpectTimerOnTime('an Atomics.wait', 'Atomics.wait(new Int32Array(new SharedArrayBuffer(4)), 0, 0, 60000);');
    WaitReturned := False;
    ExpectTimerOnTime('a long native wait, timed', 'nativeWait(); while (true) {}');
    Check(WaitReturned, 'the run ended, but not after the native wait returned');
    { with no file descriptor left the timer makes no kqueue: it naps in the plain timed wait, and the run still ends
      at its deadline, as late as that wait wakes }
    QueuesBefore := CountQueues(CloseOnExecBefore);
    NoFilesLeft := True;
    ExpectStop('a loop that starts with no file descriptor left', 'nativeQueues(); while (true) {}', WOKEN_BOUND_MS);
    NoFilesLeft := False;
    Check(QueuesInRun = QueuesBefore, 'a run that started with no file descriptor left held ' + IntToStr(QueuesInRun) +
      ' kqueues, where the process held ' + IntToStr(QueuesBefore) + ' before it');
    {$ENDIF}

    RTLEventDestroy(NeverSet);
    WriteLn('Limit timer on time: passed');
  except
    on E: Exception do
    begin
      WriteLn('Limit timer on time: FAILED: ', E.Message);
      Halt(1);
    end;
  end;
end.
