program LimitTimerOnTimeTest;

{ A run under a deadline stops at the deadline, not when the system lets a late timed wait end (ADR 0314). Two parts.
  On every platform: the timer's fire ends a wait the engine's thread is in. A native waits for an event that
  nothing sets, for a minute in one wait (Goccia.NativeLimits' WaitForNativeEvent), under a deadline of 200 ms: the
  run must end as a timeout within two seconds, however busy the machine is. An engine whose fire does not end the
  wait holds the run for the minute. On macOS: the timer thread sleeps on a critical timer, which the system does not
  delay. The process sets itself to background priority, where macOS lets a plain timed wait end 100 ms or more late,
  and runs a loop, calls, native work and an Atomics.wait under a deadline of 200 ms: each must end within 60 ms of it,
  in one of three attempts. With --plain-wait every timer sleeps in the plain timed wait (Goccia.VM's
  LimitTimerPlainWait), as main's did, and that part fails there. Prints "Limit timer on time: passed". }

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
  ON_TIME_MS = 60;
  { a minute: a wait the fire does not end }
  LONG_WAIT_MS = 60000;
  { the latest a run whose wait the fire ends may take, however busy the machine is }
  WOKEN_BOUND_MS = 2000;

{$IFDEF DARWIN}
const
  PRIO_DARWIN_PROCESS = 4;
  PRIO_DARWIN_BG = $1000;

function setpriority(AWhich, AWho, APrio: LongInt): LongInt; cdecl; external 'c' name 'setpriority';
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

{ nativeWait(): one wait of a minute for an event nothing sets, as a unit below the engine waits for its worker }
function NativeWait(AArgs: PValue; AArgc: Integer; var AValue: TValue): Boolean;
begin
  WaitForNativeEvent(NeverSet, LONG_WAIT_MS);
  WaitReturned := True;
  AValue := VUndefined;
  Result := True;
end;

{ nativeWork(): native work that polls the run's limits until they stop it }
function NativeWork(AArgs: PValue; AArgc: Integer; var AValue: TValue): Boolean;
begin
  try
    while True do CheckNativeWork;
  except
    on ENativeWorkStopped do Exit(False);
  end;
end;

function RunTimed(const ASource: UnicodeString; out AElapsedMs: Int64): TGocciaRunResult;
var
  Engine: TGocciaEngine;
  ErrorText: UnicodeString;
  Profile: TLangProfile;
  Started: QWord;
begin
  Engine := TGocciaEngine.Create;
  try
    Check(Engine.PrepareHost(ErrorText), 'host setup failed: ' + ErrorText);
    Profile := Engine.Profile;
    Profile.WhileLoop := True;
    Engine.Profile := Profile;
    DefineNative(GlobalObj, 'nativeWait', @NativeWait, 0);
    DefineNative(GlobalObj, 'nativeWork', @NativeWork, 0);
    Engine.TimeoutMs := DEADLINE_MS;
    Started := GetTickCount64;
    Result := Engine.Run('limit-timer.js', ASource);
    AElapsedMs := Int64(GetTickCount64 - Started);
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

{ the case ends as a timeout within ABoundMs of its start in one of three attempts }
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
    if ElapsedMs <= ABoundMs then Exit;
    if Seen <> '' then Seen := Seen + ', ';
    Seen := Seen + IntToStr(ElapsedMs) + ' ms';
  end;
  raise Exception.Create(AName + ' under a deadline of ' + IntToStr(DEADLINE_MS) + ' ms should end within ' +
    IntToStr(ABoundMs) + ' ms, and ended after ' + Seen);
end;

begin
  try
    if (ParamCount >= 1) and (ParamStr(1) = '--plain-wait') then LimitTimerPlainWait := True;
    NeverSet := RTLEventCreate;

    { every platform: the fire ends a wait in one piece, which would otherwise last a minute }
    WaitReturned := False;
    ExpectStop('a native wait of a minute', 'nativeWait(); while (true) {}', WOKEN_BOUND_MS);
    Check(WaitReturned, 'the run ended, but not after the native wait returned');

    {$IFDEF DARWIN}
    { macOS: at background priority a plain timed wait ends 100 ms or more late; the critical timer does not }
    Check(setpriority(PRIO_DARWIN_PROCESS, FpGetPid, PRIO_DARWIN_BG) = 0, 'the process could not set itself to ' +
      'background priority');
    ExpectStop('a loop', 'while (true) {}', DEADLINE_MS + ON_TIME_MS);
    ExpectStop('a loop of calls', 'const f = (n) => n + 1; let i = 0; while (true) { i = f(i); }',
      DEADLINE_MS + ON_TIME_MS);
    ExpectStop('native work', 'nativeWork();', DEADLINE_MS + ON_TIME_MS);
    ExpectStop('an Atomics.wait', 'Atomics.wait(new Int32Array(new SharedArrayBuffer(4)), 0, 0, 60000);',
      DEADLINE_MS + ON_TIME_MS);
    WaitReturned := False;
    ExpectStop('a native wait of a minute, at background priority', 'nativeWait(); while (true) {}',
      DEADLINE_MS + ON_TIME_MS);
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
