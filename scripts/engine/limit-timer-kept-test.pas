program LimitTimerKeptTest;

{ A run's deadline is kept by a thread that waits for the next run once its own has ended (Goccia.VM's
  IdleLimitTimers). Each run here is an engine of its own.

  One thread. Runs under a deadline one after another leave one thread behind, not one each (counted on Linux).

  The ended run's fire. The system can suspend the timer thread after its look at the clock, or after it has found
  its deadline unchanged and before its stores (LimitTimerHoldsFire, LimitTimerKeepsLockMs). A run ends there, and
  the next one takes the timer: the ended run's fire must not reach it, however long the timer thread was away.

  The next run's deadline. A kept timer sleeps until the ended run's deadline, or until it is woken when that
  deadline had fired. A run that takes it and never ends by itself is stopped at its own deadline, after a run whose
  deadline was much later and after one whose deadline had fired.

  A forked child (on Linux). A child made by a plain fork inherits the list of kept timers and none of their threads:
  its runs must still stop at their deadlines.

  Prints "Kept deadline timers: passed". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  {$IFDEF LINUX}BaseUnix,{$ENDIF}
  SysUtils,
  Goccia.Core,
  Goccia.Embed,
  Goccia.VM;

const
  RUNS_IN_A_ROW = 50;
  SHORT_MS = 50;
  FAR_MS = 600000;
  { how long a script waits for the timer thread to be at its fire or past it, on a busy machine }
  HOLD_WAIT_MS = 20000;
  { longer than the stop of a run under SHORT_MS takes on a busy machine, and far shorter than FAR_MS }
  STOPPED_WITHIN_MS = 60000;
  ENDLESS = 'while (true) {}';
  WORK = 'const a = new Array(500).fill(1); let n = 0; for (const i of a) for (const j of a) n += j; ' +
    'if (n !== 250000) throw new Error("n is " + n);';

var
  GaveUp: Integer;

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
    Result := Engine.Run('kept-timer.js', ASource);
  finally
    Engine.Free;
  end;
end;

procedure ExpectOk(const AName: string; ATimeoutMs: Int64; const ASource: UnicodeString);
var R: TGocciaRunResult;
begin
  R := RunUnder(ATimeoutMs, ASource);
  Check(R.Ok, Format('%s should run to its end: aborted=%d, %s', [AName, Ord(R.Aborted), string(R.ErrorMessage)]));
end;

procedure ExpectStopped(const AName: string);
var R: TGocciaRunResult; Started: QWord; Elapsed: Int64;
begin
  Started := GetTickCount64;
  R := RunUnder(SHORT_MS, ENDLESS);
  Elapsed := GetTickCount64 - Started;
  Check(not R.Ok and (R.Aborted = gaTimeout) and (Elapsed <= STOPPED_WITHIN_MS),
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
procedure LateFire(AKeepsLock: Boolean);
const NEXT = 'untilTimerLetsGo(); ' + WORK;
var MoveWaits: LongInt; Where: string;
begin
  if AKeepsLock then Where := 'before its stores' else Where := 'after its look at the clock';
  LimitTimerHoldsFire := not AKeepsLock;
  if AKeepsLock then LimitTimerKeepsLockMs := HOLD_WAIT_MS div 2;
  MoveWaits := LimitTimerMoveWaits;
  try
    ExpectOk('a run whose timer thread is held ' + Where, SHORT_MS, 'untilTimerHolds();');
    ExpectOk('the run after one whose timer thread was held ' + Where, FAR_MS, NEXT);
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
{$IFDEF LINUX}
  Before, After: Integer;
{$ENDIF}

begin
  try
    {$IFDEF LINUX}Before := ThreadCount;{$ENDIF}
    for I := 1 to RUNS_IN_A_ROW do ExpectOk('run ' + IntToStr(I), FAR_MS, '1 + 1;');
    {$IFDEF LINUX}
    After := ThreadCount;
    Check(After = Before + 1, Format('%d runs one after another should leave one thread, and left %d',
      [RUNS_IN_A_ROW, After - Before]));
    {$ENDIF}
    LateFire(False);
    LateFire(True);
    ExpectOk('a run under a far deadline', FAR_MS, '1 + 1;');
    ExpectStopped('a run after one under a far deadline');
    ExpectStopped('a run after one its deadline stopped');
    ExpectOk('a run after two their deadlines stopped', FAR_MS, WORK);
    {$IFDEF LINUX}ForkedChild;{$ENDIF}
    WriteLn('Kept deadline timers: passed');
  except
    on E: Exception do
    begin
      WriteLn('Kept deadline timers: ', E.Message);
      Halt(1);
    end;
  end;
end.
