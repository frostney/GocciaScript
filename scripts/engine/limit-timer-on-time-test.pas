program LimitTimerOnTimeTest;

{ A run under a deadline stops at the deadline, not when the system lets a late timed wait end (ADR 0314). Two parts.
  CI runs it on Linux and on both macOS runner types.

  On every platform with threads: the timer's fire ends a wait the engine's thread is in. A native waits for an event
  that nothing sets, for 20 s in one wait (Goccia.NativeLimits' WaitForNativeEvent), under a deadline of 200 ms: the
  run must end as a timeout within two seconds, however busy the machine is. An engine whose fire does not end the
  wait holds the run for the 20 s. A native that goes on waiting past the fire, in slices, still sleeps: its waits do
  not return at once.

  On macOS: the timer thread sleeps on a critical kqueue timer, which the system does not delay. The run holds one
  kqueue more than the process held before it, that kqueue closes on exec, and it is closed when the run ends. The
  process then sets itself to background priority, where macOS lets a plain timed wait end 100 ms or more late, and
  runs a loop, calls, native work, an Atomics.wait and the native wait under a deadline of 200 ms. Each must end within
  30 ms of it in two of three attempts. A loop that starts with no file descriptor left, so that its timer makes no
  kqueue, must still end as a timeout. With --plain-wait every timer sleeps in the plain timed wait (Goccia.VM's
  LimitTimerPlainWait), as main's did.

  Prints "Limit timer on time: passed". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads, BaseUnix,{$ENDIF}
  SysUtils,
  Goccia.Core,
  Goccia.Embed,
  Goccia.NativeLimits,
  Goccia.VM;

const
  DEADLINE_MS = 200;
  { the latest a run may end after its deadline where the timer thread wakes on time: the engine's setup, the stop
    and the return, on a busy machine }
  ON_TIME_MS = 30;
  { a wait the fire does not end: 20 s, so that three attempts stay inside the CI step's time limit }
  LONG_WAIT_MS = 20000;
  { how long nativeWaitOn() goes on waiting, past the deadline, without looking at the run's interrupt }
  WAIT_ON_MS = 500;
  { the most waits nativeWaitOn() may make: waits of a millisecond or more once the deadline has fired, and of 50 ms
    before. A wait that returned at once would make millions }
  WAIT_ON_MOST_CALLS = 2000;
  { the latest a run whose wait the fire ends may take, however busy the machine is }
  WOKEN_BOUND_MS = 2000;

{$IFDEF DARWIN}
const
  PRIO_DARWIN_PROCESS = 4;
  PRIO_DARWIN_BG = $1000;

function setpriority(AWhich, AWho, APrio: LongInt): LongInt; cdecl; external 'c' name 'setpriority';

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
  waits for its worker until its own deadline }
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
  AValue := VUndefined;
  Result := True;
end;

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
{ takes every file descriptor the process may still open, under a limit lowered to FEW_FILES; Limit keeps the old
  one for GiveFilesBack }
procedure TakeEveryFile(var AFiles: array of cint; out ACount: Integer; out ALimit: TRLimit);
var Lowered: TRLimit; Fd: cint;
begin
  Check(FpGetRLimit(RLIMIT_NOFILE, @ALimit) = 0, 'the file limit could not be read');
  Lowered := ALimit;
  Lowered.rlim_cur := FEW_FILES;
  Check(FpSetRLimit(RLIMIT_NOFILE, @Lowered) = 0, 'the file limit could not be lowered');
  ACount := 0;
  repeat
    Fd := FpOpen('/dev/null', O_RDONLY);
    if Fd >= 0 then
    begin
      AFiles[ACount] := Fd;
      Inc(ACount);
    end;
  until (Fd < 0) or (ACount > High(AFiles));
  Check(Fd < 0, 'the process could still open a file');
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
    {$IFDEF DARWIN}
    DefineNative(GlobalObj, 'nativeQueues', @NativeQueues, 0);
    {$ENDIF}
    Engine.TimeoutMs := DEADLINE_MS;
    {$IFDEF DARWIN}
    FileCount := 0;
    if NoFilesLeft then TakeEveryFile(Files, FileCount, Limit);
    try
    {$ENDIF}
      Started := GetTickCount64;
      Result := Engine.Run('limit-timer.js', ASource);
      AElapsedMs := Int64(GetTickCount64 - Started);
    {$IFDEF DARWIN}
    finally
      if NoFilesLeft then GiveFilesBack(Files, FileCount, Limit);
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

{ the case ends as a timeout in each of three attempts, within ABoundMs of its start in ANeeded of them }
procedure ExpectStop(const AName: string; const ASource: UnicodeString; ABoundMs: Int64; ANeeded: Integer = 1);
var
  Attempt, OnTime: Integer;
  RunResult: TGocciaRunResult;
  ElapsedMs: Int64;
  Seen: string;
begin
  Seen := '';
  OnTime := 0;
  for Attempt := 1 to 3 do
  begin
    RunResult := RunTimed(ASource, ElapsedMs);
    Check(RunResult.Aborted = gaTimeout, AName + ' under a deadline of ' + IntToStr(DEADLINE_MS) + ' ms ended in ' +
      Outcome(RunResult));
    if Seen <> '' then Seen := Seen + ', ';
    Seen := Seen + IntToStr(ElapsedMs) + ' ms';
    if ElapsedMs <= ABoundMs then Inc(OnTime);
    if OnTime >= ANeeded then Exit;
    if Attempt - OnTime > 3 - ANeeded then Break;
  end;
  raise Exception.Create(AName + ' under a deadline of ' + IntToStr(DEADLINE_MS) + ' ms should end within ' +
    IntToStr(ABoundMs) + ' ms in ' + IntToStr(ANeeded) + ' of three attempts, and ended after ' + Seen);
end;

{$IFDEF DARWIN}
var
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

    {$IFDEF DARWIN}
    { macOS: the timer's kqueue is the run's one more, closes on exec, and is given back when the run ends }
    QueuesBefore := CountQueues(CloseOnExecBefore);
    ExpectStop('a loop that counts the kqueues', 'nativeQueues(); while (true) {}', WOKEN_BOUND_MS);
    { with the plain wait the timer makes none, which shows the count sees a kqueue that is not there }
    Check(QueuesInRun = QueuesBefore + Ord(not LimitTimerPlainWait), 'a run under a deadline held ' +
      IntToStr(QueuesInRun) + ' kqueues, where the process held ' + IntToStr(QueuesBefore) + ' before it');
    Check(CloseOnExecQueuesInRun = CloseOnExecBefore + Ord(not LimitTimerPlainWait),
      'the timer''s kqueue does not close on exec');
    Check(CountQueues(CloseOnExecBefore) = QueuesBefore, 'the timer''s kqueue was not closed when the run ended');

    { macOS: at background priority a plain timed wait ends 100 ms or more late; the critical timer does not }
    Check(setpriority(PRIO_DARWIN_PROCESS, FpGetPid, PRIO_DARWIN_BG) = 0, 'the process could not set itself to ' +
      'background priority');
    ExpectStop('a loop', 'while (true) {}', DEADLINE_MS + ON_TIME_MS, 2);
    ExpectStop('a loop of calls', 'const f = (n) => n + 1; let i = 0; while (true) { i = f(i); }',
      DEADLINE_MS + ON_TIME_MS, 2);
    ExpectStop('native work', 'nativeWork();', DEADLINE_MS + ON_TIME_MS, 2);
    ExpectStop('an Atomics.wait', 'Atomics.wait(new Int32Array(new SharedArrayBuffer(4)), 0, 0, 60000);',
      DEADLINE_MS + ON_TIME_MS, 2);
    WaitReturned := False;
    ExpectStop('a long native wait, at background priority', 'nativeWait(); while (true) {}',
      DEADLINE_MS + ON_TIME_MS, 2);
    Check(WaitReturned, 'the run ended, but not after the native wait returned');
    { with no file descriptor left the timer makes no kqueue: it naps in the plain timed wait, and the run still ends
      at its deadline, as late as that wait wakes }
    NoFilesLeft := True;
    ExpectStop('a loop that starts with no file descriptor left', 'while (true) {}', WOKEN_BOUND_MS);
    NoFilesLeft := False;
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
