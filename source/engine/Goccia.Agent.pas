unit Goccia.Agent;
{ test262's agent API ($262.agent, test262 INTERPRETING.md): the main agent starts agents, each a script in
  an engine of its own on a thread of its own, broadcasts a SharedArrayBuffer and a number to them and
  collects their reports.

  Main agent:  start(source), broadcast(sab, id), getReport(), sleep(ms), monotonicNow()
  Agents:      receiveBroadcast(callback), report(value), leaving(), sleep(ms), monotonicNow()

  An agent runs its script, then waits for the broadcast if it called receiveBroadcast, calls the callback
  with a SharedArrayBuffer of its own engine over the broadcast's block, drains its jobs and ends. broadcast
  returns once every running agent has taken the message. Reports go to one process-wide queue. }
{$mode delphiunicode}{$H+}
{$I Goccia.Checks.inc}
{$MINFPCONSTPREC 64}

interface

uses
  SysUtils, Classes, Goccia.Core, Goccia.VM;

{ defines $262agent (main agent) on this engine's global object }
procedure InitAgentHost;

implementation

uses
  Goccia.Engine, Goccia.FloatingPoint, Goccia.Shared, Goccia.Atomics, Goccia.Promise, Goccia.ThreadCleanupRegistry, Goccia.EngineFault,
  Goccia.TimingUtils, Goccia.ThreadState, Goccia.UnicodeStringList;

type
  TArgs = PValue;

  TAgentThread = class(TThread)
  public
    Source: UnicodeString;
    Ceiling: Int64;   { the starting thread's HeapCeiling, the agent's engine's too }
    Zone, Locale: UnicodeString;   { the starting thread's TimeZoneOverride and LocaleOverride, the agent's too }
    { the pending broadcast, guarded by AgentLock }
    MsgBlock: PSharedBlock;
    MsgId: Double;
    HasMsg, TookMsg, Done: Boolean;
    MsgEvent: PRTLEvent;
    constructor Create(const ASource: UnicodeString);
    destructor Destroy; override;
  protected
    procedure Execute; override;
  end;

var
  AgentLock: TRTLCriticalSection;
  Agents: TFPList;            { of TAgentThread, guarded by AgentLock }
  Reports: TUnicodeStringList; { guarded by AgentLock; UTF-16, so a report comes back code unit for code unit }
  { guarded by AgentLock: an agent ended because it was refused memory, which getReport has not said yet }
  AgentRefused: Boolean;
  StartTicks: QWord;

threadvar
  { thread-owned: the agent thread, set before its engine exists }
  CurrentAgent: TAgentThread;   { nil in the main agent }
  BroadcastCallback: TValue;
  AgentObj: TValue;

function Arg(Args: TArgs; Argc, I: Integer): TValue; inline;
begin
  if I <= Argc then Result := Args[I] else Result := VUndefined;
end;

function Agent_Sleep(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var D: Double;
begin
  if not ToNumberV(Arg(Args, Argc, 1), D) then Exit(False);
  if D > 0 then Sleep(Trunc(D));
  Res := VUndefined;
  Result := True;
end;

function Agent_MonotonicNow(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
begin
  Res := MkNumber(GetTickMilliseconds - StartTicks);
  Result := True;
end;

{ ---------------- main agent ---------------- }

{ the agents that have ended are freed, each with its thread, its event and its script. Takes no memory: lowering a
  TFPList's Count does not }
procedure FreeEndedAgents;
var I: Integer; Ended: TAgentThread;
begin
  repeat
    Ended := nil;
    EnterCriticalSection(AgentLock);
    for I := Agents.Count - 1 downto 0 do
      if TAgentThread(Agents[I]).Done then
      begin
        Ended := TAgentThread(Agents[I]);
        Agents[I] := Agents[Agents.Count - 1];
        Agents.Count := Agents.Count - 1;
        Break;
      end;
    LeaveCriticalSection(AgentLock);
    if Ended <> nil then
    begin
      { it gives back its thread's state still }
      Ended.WaitFor;
      Ended.Free;
    end;
  until Ended = nil;
end;

function Agent_Start(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var S: TValue; A: TAgentThread;
begin
  if not ToStringV(Arg(Args, Argc, 1), S) then Exit(False);
  {$IFDEF GOCCIA_NO_THREADS}
  { an agent is a thread of its own, running beside this one: a host without threads (HostPlatform.inc) has none }
  Exit(ThrowTypeError('$262.agent.start needs threads, which this host does not have'));
  {$ENDIF}
  FreeEndedAgents;
  { its place first: a thread that no list names could be neither started nor freed }
  EnterCriticalSection(AgentLock);
  try
    if Agents.Count = Agents.Capacity then Agents.Expand;
  finally
    LeaveCriticalSection(AgentLock);
  end;
  A := TAgentThread.Create(StrToUnicode(StrOf(S)));
  EnterCriticalSection(AgentLock);
  try
    Agents.Add(A);
  finally
    LeaveCriticalSection(AgentLock);
  end;
  A.Start;
  Res := VUndefined;
  Result := True;
end;

function Agent_Broadcast(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var B: PSharedBlock; Id: Double; I: Integer; A: TAgentThread; Waiting: Boolean;
begin
  if not IsSharedBuffer(Arg(Args, Argc, 1)) then Exit(ThrowTypeError('broadcast requires a SharedArrayBuffer'));
  B := SharedBlockOf(Args[1]);
  if not ToNumberV(Arg(Args, Argc, 2), Id) then Exit(False);
  EnterCriticalSection(AgentLock);
  for I := 0 to Agents.Count - 1 do
  begin
    A := TAgentThread(Agents[I]);
    if A.Done then Continue;
    RetainBlock(B);
    A.MsgBlock := B;
    A.MsgId := Id;
    A.HasMsg := True;
    A.TookMsg := False;
    RTLEventSetEvent(A.MsgEvent);
  end;
  LeaveCriticalSection(AgentLock);
  { until every running agent has the message }
  repeat
    Waiting := False;
    EnterCriticalSection(AgentLock);
    for I := 0 to Agents.Count - 1 do
      with TAgentThread(Agents[I]) do
        if HasMsg and not TookMsg and not Done then Waiting := True;
    LeaveCriticalSection(AgentLock);
    if Waiting then Sleep(1);
  until not Waiting;
  Res := VUndefined;
  Result := True;
end;

function Agent_GetReport(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var S: UnicodeString; Have: Boolean;
begin
  EnterCriticalSection(AgentLock);
  try
    Have := Reports.Count > 0;
    if Have then begin S := Reports[0]; Reports.Delete(0); end
    else if AgentRefused then
    begin
      { the run that waits for a report ends as if it had been refused the memory itself }
      AgentRefused := False;
      OutOfMemoryError;
    end;
  finally
    LeaveCriticalSection(AgentLock);
  end;
  if Have then Res := StrFromUnicode(S) else Res := VNull;
  Result := True;
end;

{ ---------------- agents ---------------- }

function Agent_ReceiveBroadcast(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
begin
  if not IsCallable(Arg(Args, Argc, 1)) then Exit(ThrowTypeError('receiveBroadcast requires a function'));
  BroadcastCallback := Args[1];
  Res := VUndefined;
  Result := True;
end;

function Agent_Report(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var S: TValue;
begin
  if not ToStringV(Arg(Args, Argc, 1), S) then Exit(False);
  EnterCriticalSection(AgentLock);
  try
    Reports.Add(StrToUnicode(StrOf(S)));
  finally
    LeaveCriticalSection(AgentLock);
  end;
  Res := VUndefined;
  Result := True;
end;

function Agent_Leaving(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
begin
  Res := VUndefined;
  Result := True;
end;

constructor TAgentThread.Create(const ASource: UnicodeString);
begin
  Source := ASource;
  Ceiling := HeapCeiling;
  Zone := TimeZoneOverride;
  Locale := LocaleOverride;
  MsgEvent := RTLEventCreate;
  FreeOnTerminate := False;
  inherited Create(True);
end;

destructor TAgentThread.Destroy;
begin
  { nil when the system had no memory for it }
  if MsgEvent <> nil then RTLEventDestroy(MsgEvent);
  inherited;
end;

procedure TAgentThread.Execute;
var Err: UnicodeString; G, Sab, CbArgs: array[0..1] of TValue; R: TValue; B: PSharedBlock; Id: Double;
  Started: TGocciaFloatingPointState;
begin
  { for the thread's whole life: it may have started with the host's rounding and exceptions }
  EnterGocciaFloatingPointScope(Started);
  { a fault anywhere in the thread's body, its teardown included, stops the process: escaping Execute it would
    end the thread silently in FatalException (ADR 0201) }
  try
    try
      CurrentAgent := Self;
      HeapCeiling := Ceiling;
      try
        try
          { inside: refused memory, an engine that is half made gives back what it has }
          EngineInit;
          TimeZoneOverride := Zone;
          LocaleOverride := Locale;
          AddRoot(@BroadcastCallback); AddRoot(@AgentObj);
          BroadcastCallback := VUndefined;
          AgentObj := MkPtr(NewPlainObject(ObjectProto, 8));
          DefineNative(AgentObj, 'receiveBroadcast', Agent_ReceiveBroadcast, 1);
          DefineNative(AgentObj, 'report', Agent_Report, 1);
          DefineNative(AgentObj, 'leaving', Agent_Leaving, 0);
          DefineNative(AgentObj, 'sleep', Agent_Sleep, 1);
          DefineNative(AgentObj, 'monotonicNow', Agent_MonotonicNow, 0);
          G[0] := MkPtr(NewPlainObject(ObjectProto, 4));
          PushRoot(G[0]);
          DefineOwn(RootAt(TempTop - 1), AtomOf('agent'), AgentObj, pfDefault);
          DefineOwn(GlobalObj, AtomOf('$262'), RootAt(TempTop - 1), pfHidden);
          PopRoots(1);
          if EngineRunScript(Source, '<agent>', Err, True) and IsCallable(BroadcastCallback) then
          begin
            { wait for the broadcast }
            repeat
              EnterCriticalSection(AgentLock);
              if HasMsg then
              begin
                B := MsgBlock; Id := MsgId; HasMsg := False; TookMsg := True;
                LeaveCriticalSection(AgentLock);
                Break;
              end;
              LeaveCriticalSection(AgentLock);
              RTLEventWaitFor(MsgEvent, 100);
            until False;
            try
              Sab[0] := WrapSharedBlock(B);
            finally
              ReleaseBlock(B);   { the agent's own object holds its reference now }
            end;
            PushRoot(Sab[0]);
            CbArgs[0] := RootAt(TempTop - 1);
            CbArgs[1] := MkNumber(Id);
            { an async callback may wait (Atomics.waitAsync): the host loop settles its waiters }
            if CallValue(BroadcastCallback, VUndefined, @CbArgs[0], 2, R) then
              if RunMicrotasks then RunHostLoop(True);
            PopRoots(1);
          end;
        finally
          EngineDone;
        end;
      except
        on E: Exception do
        begin
          if IsEngineFault(E) then AbortOnEngineFault('<$262.agent>', E);
          if E is EOutOfMemory then
          begin
            EnterCriticalSection(AgentLock);
            AgentRefused := True;
            LeaveCriticalSection(AgentLock);
          end;
        end;
      end;
      EnterCriticalSection(AgentLock);
      Done := True;
      { a broadcast the agent never took (it never called receiveBroadcast, or one came while its callback ran)
        gives back the reference Agent_Broadcast retained for it }
      if HasMsg then
      begin
        HasMsg := False;
        ReleaseBlock(MsgBlock);
      end;
      LeaveCriticalSection(AgentLock);
    finally
      { this thread's engine state: FPC does not finalize managed threadvars }
      RunThreadvarCleanupsOrAbort('<$262.agent>');
    end;
  except
    on E: Exception do
    begin
      if IsEngineFault(E) then AbortOnEngineFault('<$262.agent>', E);
      raise;
    end;
  end;
end;

procedure InitAgentHost;
begin
  AddRoot(@AgentObj);
  AgentObj := MkPtr(NewPlainObject(ObjectProto, 8));
  DefineNative(AgentObj, 'start', Agent_Start, 1);
  DefineNative(AgentObj, 'broadcast', Agent_Broadcast, 2);
  DefineNative(AgentObj, 'getReport', Agent_GetReport, 0);
  DefineNative(AgentObj, 'sleep', Agent_Sleep, 1);
  DefineNative(AgentObj, 'monotonicNow', Agent_MonotonicNow, 0);
  DefineOwn(GlobalObj, AtomOf('$262agent'), AgentObj, pfHidden);
end;

{ the program ends. Of its agents, one that is done only has its thread's state to give back, and is waited for. One
  that still runs script may never end, and what this unit uses, the engine included, is about to be finalized under
  it: the process then ends here, with nothing finalized. (The RTL has written the program's output before) }
procedure EndAgents;
var I: Integer; A: TAgentThread; Runs, AnyRuns: Boolean;
begin
  AnyRuns := False;
  for I := 0 to Agents.Count - 1 do
  begin
    A := TAgentThread(Agents[I]);
    EnterCriticalSection(AgentLock);
    Runs := not A.Done;
    LeaveCriticalSection(AgentLock);
    if Runs then AnyRuns := True else A.WaitFor;
  end;
  if AnyRuns then TerminateProcessNow(ExitCode);
end;

initialization
  {$I Goccia.Agent.ThreadState.inc}
  InitCriticalSection(AgentLock);
  Agents := TFPList.Create;
  Reports := TUnicodeStringList.Create;
  StartTicks := GetTickMilliseconds;

finalization
  EndAgents;
  DoneCriticalSection(AgentLock);

end.
