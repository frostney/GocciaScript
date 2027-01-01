unit Goccia.Fetch;
{ fetch() (docs/built-ins-fetch.md): the host side of prelude/fetch.js's fetch. fetchCheck reads the
  URL with the parser new URL() uses and judges its host by the engine's net capability before anything else,
  synchronously; fetchStart hands the request to a worker
  thread, which performs it with HTTPClient (lwpt's httpclient package), checking the net capability on every hop,
  before the name is looked up and again against the address it resolved to; the event loop (Goccia.HostAPI) settles
  each finished request through the prelude's settle function.

  A run's requests belong to its engine: FetchDone detaches the ones still running, whose answers are dropped. At
  most 16 requests of an engine are in flight at once, each on its own worker; the ones past that wait their turn, in
  the order they were made, with no thread of their own, and start as workers finish. A waiting request is the
  engine's as a running one is: its storage counts against the memory limit, its signal's deadline runs from the
  call, the run waits for it, and an abort or an aborted run drops it before it starts. A running request that is
  aborted, dropped or detached has its worker's network cancellation cancelled: the worker stops waiting on its
  socket within one poll (NETWORK_CANCELLATION_POLL_MILLISECONDS), closes it and finishes, and its slot frees.

  An engine with a fetch transport (Goccia.FetchTransport, ADR 0146) hands each request to it in place of a worker,
  when the request would start one: after every check above, in the same order and under the same cap. The answer
  comes through the request's exchange, its IGocciaFetchResponder, from any thread, and joins the workers' finished
  requests, so it settles at the next pump as theirs do. A transport's request holds its slot until it leaves the
  pending set: settled, aborted or discarded. FetchOverNetwork performs a request as a worker does, for a transport
  that forwards it.

  An engine with a fetch handler (Goccia.FetchHandler, ADR 0411) has a function of its own answer in the same way. That
  function may need the engine's timers and promise callbacks to answer, so its requests are no work outside the engine:
  the event loop never stands still for them (FetchWaitsOutside). }
{$mode delphiunicode}{$H+}
{$I Goccia.Checks.inc}
{$MINFPCONSTPREC 64}
{$POINTERMATH ON}

interface

uses
  Goccia.Capabilities, Goccia.Core, Goccia.FetchTransport, HTTPClient.Cancellation, HTTPClient.Types;

{ the engine's net capability set, response-body ceiling (0: the default) and fetch transport (nil: none, every
  request goes to the network), before its host is installed }
procedure SetFetchPolicy(const Caps: TGocciaCapabilities; MaxResponseBytes: Integer;
  const Transport: IGocciaFetchTransport = nil);
{ fetchCheck, fetchStart, fetchCancel and fetchRegister on the host's natives object N }
procedure DefineFetchNatives(N: TValue);
{ whether a request of this engine is in flight }
function FetchPending: Boolean;
{ waits for the threads of requests that were in flight when their engine was freed: each stops at its next step on the
  network, which a name lookup is not. Any thread may call it }
procedure JoinLeftFetches;
{ whether one of them waits for something outside the engine, as all do but those a fetch handler answers }
function FetchWaitsOutside(Since: Integer = 0 { FetchMark: only those that started since }): Boolean;
{ whether a request is in flight that a fetch handler answers, or a signal of one that a run dropped is to be aborted }
function FetchWaitsInside: Boolean;
{ whether a fetch task waits (WHATWG Fetch, queue a fetch task): the response of a request answered without the
  network, a data: URL's, which the event loop delivers before it waits on any host work }
function FetchTaskPending: Boolean;
{ runs the next fetch task; the caller runs the microtasks it queued. False when script failed or the run ended }
function RunFetchTask: Boolean;
{ the waiting fetch tasks dropped: a failed run's, or a failed test unit's (what it left must not run in the next) }
procedure DiscardFetchTasks;
{ the count of fetch tasks this engine has queued: DiscardFetchTasksFrom(FetchTaskMark) later drops the ones queued
  since and still waiting }
function FetchTaskMark: Int64;
procedure DiscardFetchTasksFrom(Mark: Int64);
{ whether a fetch task queued before Mark still waits }
function FetchTaskPendingBefore(Mark: Int64): Boolean;
{ the id the next request gets: FetchCancelFrom(FetchMark) later cancels every request started since }
function FetchMark: Integer;
{ whether a request that started since Mark is in flight }
function FetchPendingSince(Mark: Integer): Boolean;
{ the requests started since Mark stop being waited for, as their signals' aborts stop them (fetchCancel): a test
  that timed out leaves no request for the next one to wait on. False when the sink could not record their abandoned
  events (the run then ends) }
function FetchCancelFrom(Mark: Integer): Boolean;
{ ends the aborted run's requests and drops their JS completions without settling them }
procedure DiscardFetches;
{ settles the requests that finished; with Block, first waits for one to finish, for a request's signal deadline
  (whose signals are then observed), for the run's interrupt, or until the tick Until_ (0: none). False when script
  failed or the run ended }
function FetchPump(Block: Boolean; Until_: QWord = 0): Boolean;
{ settles every request whose answer is there or whose signal's deadline passed, and waits for nothing. False with an
  exception pending }
function FetchSettleReady: Boolean;
{ whether FetchPump would do something without waiting (a request that finished, a fetch handler to call, one that waits
  for its turn and has a slot since others were cancelled, a signal deadline that passed); Due is the tick of the next signal deadline of the
  requests that started since Since (FetchMark; 0: all), High(QWord) for none }
function FetchReady(out Due: QWord; Since: Integer = 0): Boolean;
{ while a host that runs pending work in steps waits for every kind of work at once, a request that finishes sets its
  event E too; nil once it waits no longer }
procedure FetchAlsoWakes(E: PRTLEvent);
{ On: the time limit of the call or step that starts a request ends that call alone, and the request goes on after it
  (a host that runs pending work in steps); off, a request has the time its run has left }
procedure SetFetchOutlivesCall(On: Boolean);
{ a step of a host that runs pending work in steps was refused memory in the middle. Its work stays, and what it cut may
  have been what a request waits for: the next pump sees to it, and the fetch handler's requests that are not answered
  yet fail. Asks for no memory }
procedure FetchStepRefused;
{ the engine is torn down: its requests in flight are detached, their answers dropped }
procedure FetchDone;
{ performs ARequest over the network as fetch() does with no transport (the net capability checked on every redirect
  hop and against every resolved address, the redirect mode, the ceiling, the timeout) and answers AResponder with
  the result. Blocking: a transport that forwards to the network, to record what it answers say, calls it from a
  thread of its own. The hops it allows are not audited; a destination it refuses is, once its answer settles, as a
  net.fetch deny (the responder's Fail with a denied scope). Its answer passes the responder's rules, which a
  conforming server's response meets unchanged. AOnExchange, when given, is told of every hop the request made, with
  its headers, the address it connected to and how long each step took, before AResponder is answered
  (THTTPExchangeEvent).
  AConnections, when given, are the connections it shares with the caller's other requests (THTTPConnectionPool,
  HTTPClient.Connections); without them it closes its own. Cancelling ACancellation ends it, during a name lookup once
  that returns }
procedure FetchOverNetwork(const ARequest: TGocciaFetchTransportRequest; const AResponder: IGocciaFetchResponder;
  const AOnExchange: THTTPExchangeEvent = nil; const AConnections: THTTPConnections = nil;
  const ACancellation: TNetworkCancellation = nil);

implementation

uses
  SysUtils, Classes, Math, HTTPClient, HTTPClient.Connections, HTTPClient.NetworkAddress, Goccia.HTTP, Goccia.ThreadLaunch,
  Goccia.Builtins, Goccia.FetchHandler, {$IFDEF GOCCIA_FAULT_INJECTION}Goccia.FaultInjection, {$ENDIF}
  Goccia.Error.Messages,
  Goccia.Error.Suggestions, Goccia.FloatingPoint, Goccia.VM, Goccia.Typed, Goccia.TypedArrays, Goccia.ThreadCleanupRegistry, Goccia.EngineFault, Goccia.NativeLimits, Goccia.Promise, Goccia.CriticalSections, Goccia.TextEncoding,
  Goccia.TimingUtils, Goccia.ThreadState;

const
  MAX_FETCH_WORKERS = 16;
  FETCH_WORKER_STACK_SIZE = 8 * 1024 * 1024;
  { how long past the run's or its signal's deadline a request's socket may wait: that deadline ends it first. A
    WebAssembly build's fetch device gets less (FETCH_DEVICE_DEADLINE_SLACK_MS, Goccia.FetchDevice.Protocol), which
    the playground's kill grace bounds }
  FETCH_DEADLINE_SLACK_MS = 2000;
  { the slice the event loop waits in, so that the run's interrupt is seen }
  WAIT_SLICE_MS = 50;
  { how soon the pump observes a waiting request's signal again when observing it did not abort it yet: the host's
    tick and the signal's clock can differ by a tick }
  SIGNAL_RECHECK_MS = 10;
  { what a transport's answer must meet, as a network response does (WHATWG Fetch) }
  TRANSPORT_INVALID_STATUS = 'fetch transport answered an invalid status: %d';
  TRANSPORT_INVALID_HEADER = 'fetch transport answered an invalid header';
  TRANSPORT_INVALID_STATUS_TEXT = 'fetch transport answered an invalid status text';
  TRANSPORT_INVALID_URL = 'fetch transport answered an invalid URL';
  { the audit reason of a destination a transport refused without saying why }
  TRANSPORT_REFUSED_DESTINATION = 'the fetch transport refused this destination';
  { a response body over the ceiling, the network's and a transport's alike }
  RESPONSE_BODY_LIMIT = 'HTTP response body exceeds %d byte limit';
  REQUEST_TIMED_OUT = 'HTTP request timed out';
  REQUEST_CANCELLED = 'HTTP request cancelled';
  { an exchange's answer: none yet, taken, or refused for good (cancelled) }
  EXCHANGE_OPEN = 0;
  EXCHANGE_ANSWERED = 1;
  EXCHANGE_CLOSED = 2;

type
  THop = record
    Allowed: Boolean;
    Host, Reason: string;
  end;

  TFetchOwner = class;

  { one request, performed on its own thread }
  TFetchWorker = class(TThread)
  public
    Owner: TFetchOwner;
    Id: Integer;
    URL, Method: string;
    Headers: THTTPHeaders;
    Body: TBytes;
    Redirect: THTTPRedirectMode;
    TimeoutMs, MaxBytes: Integer;
    Caps: TGocciaCapabilities;
    { set under Owner.Lock: the script no longer waits for the answer }
    Cancelled: Boolean;
    { cancelled with Cancelled: the request ends wherever it waits on the network. The worker's own reference }
    Cancellation: TNetworkCancellation;
    Ok: Boolean;
    { the system had no memory for the request }
    NoMemory: Boolean;
    Response: THTTPResponse;
    ErrorMessage, DeniedScope: string;
    Hops: array of THop;
    NameChecks: Integer;
    function CheckDestination(const AMethod, AHost: string; const APort: Integer; const AResolvedAddress: string;
      out AReason: string; out AMethodDenied: Boolean): Boolean;
    procedure Execute; override;
    destructor Destroy; override;
    { under Owner.Lock: the script no longer waits, and the request stops }
    procedure Cancel;
  end;

  { a runtime thread's side of its requests: the workers that finished, under Lock, and the connections the workers
    share; shared with the workers, freed by the last reference }
  TFetchOwner = class
  public
    Lock: TRTLCriticalSection;
    Wake: PRTLEvent;
    { FetchAlsoWakes' event, read and set under Lock }
    AlsoWakes: PRTLEvent;
    Done: TFPList;
    { closed when the engine ends; a worker still running then closes its own as it finishes }
    Connections: THTTPConnections;
    Detached: Boolean;
    Refs: LongInt;
    constructor Create;
    destructor Destroy; override;
    procedure Reserve(ACount: Integer);
    procedure List(Finished: TObject);
    procedure Unlist(AIndex: Integer);
    procedure Release;
  end;

  { the engine's own responder, for FetchOverNetwork: the system had no memory for the request, which ends the run }
  IRefusedFetch = interface
    ['{2E7B0C64-51D9-4F0B-8C3A-96D1E4A7F852}']
    procedure FailWithoutMemory;
  end;

  { a request the engine's transport answers: its responder, which the transport may call from any thread. An answer
    is checked, copied, and posted to the owner's finished requests, where the pump settles it as a worker's. The
    engine's entry holds one reference (Hold, Drop), the finished list another while it lists the exchange, and the
    transport what it keeps; the exchange keeps its owner, so an answer that arrives after the engine is gone is
    dropped, not delivered to freed state }
  TFetchExchange = class(TInterfacedObject, IGocciaFetchResponder, IRefusedFetch)
  private
    { EXCHANGE_OPEN, EXCHANGE_ANSWERED or EXCHANGE_CLOSED: the first answer takes it }
    FState: LongInt;
    { 1 once the script will not see an answer (IsCancelled) }
    FCancelled: LongInt;
    function Claim: Boolean;
    { under the owner's lock: the answer recorded and listed unless the request is cancelled or its engine gone }
    procedure Post(AOk: Boolean; const AResponse: THTTPResponse; const AError, AScope: string; ANoMemory: Boolean = False);
  public
    Owner: TFetchOwner;
    Id: Integer;
    IsHead: Boolean;
    MaxBytes: Integer;
    { set under Owner.Lock, on the engine's thread: the script stopped waiting (an abort or a discard), so the exchange
      is not listed again }
    Dropped: Boolean;
    { the answer, written under Owner.Lock before the exchange is listed }
    Ok: Boolean;
    Response: THTTPResponse;
    ErrorMessage, DeniedScope: string;
    { the system had no memory for the answer, written with it }
    NoMemory: Boolean;
    { set on the engine's thread before it fails the request itself, as the built-in client would refuse it: that
      refusal is not audited (RequestRefusal), where a destination the transport refused is }
    RefusedByEngine: Boolean;
    constructor Create(AOwner: TFetchOwner; AId: Integer; AIsHead: Boolean; AMaxBytes: Integer);
    destructor Destroy; override;
    procedure Hold;
    procedure Drop;
    { the engine's: no answer is taken any more, and IsCancelled turns true }
    procedure Cancel;
    { the engine's, when the transport's Fetch raised: the request is cancelled and fails with AError, listed in place
      of anything the transport answered }
    procedure FailRaised(const AError: string);
    { the engine's, once it settled the answer or will not: the copies go, so a responder the transport keeps (to
      read IsCancelled, say) holds no body }
    procedure ReleaseAnswer;
    function Respond(const AResponse: THTTPResponse): Boolean;
    function Fail(const AMessage: string; const ADeniedScope: string = ''): Boolean;
    procedure FailWithoutMemory;
    function IsCancelled: Boolean;
  end;

  { a request of this thread: running on its worker or with the transport, or waiting for one (Worker and Exchange
    nil), in the order of the calls }
  TPendingFetch = record
    Id: Integer;
    Worker: TFetchWorker;
    { the transport's exchange, with the entry's reference to it (nil: none) }
    Exchange: TFetchExchange;
    { the exchange is the fetch handler's to answer }
    Inside: Boolean;
    { the request, kept for its worker until it starts }
    URL, Method: string;
    Headers: THTTPHeaders;
    Body: TBytes;
    Redirect: THTTPRedirectMode;
    { the bytes of the entry charged against the memory limit (Charge), until it is removed }
    Bytes: Int64;
    { GetTickMilliseconds at which the pump next has the signals observed for the request (0: none): its signal's deadline,
      then for a request still waiting a recheck shortly after }
    Deadline: QWord;
    { GetTickMilliseconds at the request's signal deadline (0: none): the socket's timeout when it starts, and for a
      waiting request the time past which it never starts }
    SignalDeadline: QWord;
    { the fetch() call, which the hop decisions are attributed to }
    Site: UnicodeString;
    Line, Column: Integer;
    { the script stopped waiting (fetchCancel): a running entry keeps its slot until its worker finishes, so at
      most MAX_FETCH_WORKERS workers run, but the run no longer waits for it (FetchPending), and its request stops
      within one poll, so the worker finishes then. A waiting entry is removed instead }
    Cancelled: Boolean;
  end;

threadvar
  Caps: TGocciaCapabilities;
  MaxResponseBytes: Integer;
  { the engine's fetch transport (nil: none) }
  Transport: IGocciaFetchTransport;
  Owner: TFetchOwner;
  { the first PendingCount are in use }
  Pendings: array of TPendingFetch;
  PendingCount: Integer;
  NextId: Integer;
  SettleFn, PendingCompletions: TValue;
  { the prelude's fetch tasks, a JS array of functions (fetchRegister's third argument) }
  FetchTasks: TValue;
  { the fetch tasks that left the queue, run or dropped: with the queue's length, the count ever queued }
  FetchTasksGone: Int64;
  RootedGen: Integer;
  { the entries' storage, charged against the memory limit }
  Charge: THeapExternalCharge;
  { SetFetchOutlivesCall }
  OutlivesCall: Boolean;
  { FetchStepRefused }
  StepRefused: Boolean;
  { the URL fetchCheck last allowed, as the script gave it and normalized: fetchStart, called next for the same
    fetch(), takes the normalized one rather than normalizing the URL again (#2466) }
  CheckedURL, CheckedNormalizedURL: string;

{ ---------------- the owner ---------------- }

constructor TFetchOwner.Create;
begin
  inherited Create;
  InitCriticalSection(Lock);
  Wake := RTLEventCreate;
  Done := TFPList.Create;
  Connections := THTTPConnectionPool.Create;
  Refs := 1;
end;

destructor TFetchOwner.Destroy;
begin
  Connections.Free;
  Done.Free;
  { nil when the system had no memory for it }
  if Wake <> nil then RTLEventDestroy(Wake);
  DoneCriticalSection(Lock);
  inherited Destroy;
end;

{ room in Done for ACount finished requests }
procedure TFetchOwner.Reserve(ACount: Integer);
begin
  EnterCriticalSection(Lock);
  try
    if Done.Capacity < ACount then Done.Capacity := ACount * 2 + 4;
  finally
    LeaveCriticalSection(Lock);
  end;
end;

{ a finished request listed, under Lock. Each is an entry's of Pendings, which reserved its place (Fetch_Start): a worker
  that the system had no memory for a place would leave its fetch waiting without end }
procedure TFetchOwner.List(Finished: TObject);
begin
  Done.Add(Finished);
  if AlsoWakes <> nil then RTLEventSetEvent(AlsoWakes);
end;

{ one taken off the list, under Lock. Delete makes a long list that got short smaller, which asks for memory and gives
  back the places of the requests that still run. So does lowering a TList's Count, but not a TFPList's }
procedure TFetchOwner.Unlist(AIndex: Integer);
var I: Integer;
begin
  for I := AIndex to Done.Count - 2 do Done[I] := Done[I + 1];
  Done.Count := Done.Count - 1;
end;

procedure TFetchOwner.Release;
begin
  { fenced: a worker's last use of the owner happens before the engine's free, and the other way round }
  if AtomicDecrementInt32(Refs) = 0 then Free;
end;

{ ---------------- the worker ---------------- }

{ the engine's net rules for one hop: its name before it is looked up (AResolvedAddress empty), or an address it
  resolved to; the reason the audit records }
function DestinationVerdict(const ACaps: TGocciaCapabilities; const AMethod, AHost: string; const APort: Integer;
  const AResolvedAddress: string; out AReason: string; out AMethodDenied: Boolean): Boolean;
begin
  AMethodDenied := False;
  if AResolvedAddress = '' then
  begin
    Result := ACaps.AllowsNetHost(AHost, APort, AMethod);
    if Result then AReason := 'redirect target is allowed by the net capability'
    else
    begin
      AMethodDenied := (AMethod <> '') and ACaps.AllowsNetHost(AHost, APort, '');
      if AMethodDenied then
        AReason := Format('redirect target does not allow %s under the net capability', [UpperCase(AMethod)])
      else
        AReason := 'redirect target is not allowed by the net capability';
    end;
  end
  else
  begin
    Result := ACaps.AllowsNetAddress(AHost, APort, AResolvedAddress, AMethod);
    if Result then AReason := 'resolved to ' + AResolvedAddress + ', which the net capability allows'
    else
    begin
      AMethodDenied := (AMethod <> '') and ACaps.AllowsNetAddress(AHost, APort, AResolvedAddress, '');
      if AMethodDenied then
        AReason := Format('resolved to %s, where the net capability does not allow %s',
          [AResolvedAddress, UpperCase(AMethod)])
      else
        AReason := 'resolved to ' + AResolvedAddress +
          ', a private or denied address the net capability does not allow';
    end;
  end;
end;

{ the engine's net rules on every hop: before the name is looked up, and again for the address it resolved to; the
  first hop's name was judged by fetchCheck, so only later hops record a name decision }
function TFetchWorker.CheckDestination(const AMethod, AHost: string; const APort: Integer;
  const AResolvedAddress: string; out AReason: string; out AMethodDenied: Boolean): Boolean;
var N: Integer;
begin
  Result := DestinationVerdict(Caps, AMethod, AHost, APort, AResolvedAddress, AReason, AMethodDenied);
  if AResolvedAddress = '' then
  begin
    Inc(NameChecks);
    if NameChecks = 1 then Exit;
  end;
  N := Length(Hops);
  SetLength(Hops, N + 1);
  Hops[N].Allowed := Result;
  Hops[N].Host := AHost;
  Hops[N].Reason := AReason;
end;

{ one request over the network with the built-in client: the response, or the network error (and the scope the
  host check refused) }
procedure PerformRequest(const AURL, AMethod: string; const AHeaders: THTTPHeaders; const ABody: TBytes;
  ARedirect: THTTPRedirectMode; ATimeoutMs, AMaxBytes: Integer; AHostCheck: THTTPMethodHostCheck;
  AConnections: THTTPConnections; ACancellation: TNetworkCancellation; AOnExchange: THTTPExchangeEvent;
  out AOk: Boolean; out AResponse: THTTPResponse; out AError, AScope: string);
var Options: THTTPRequestOptions;
begin
  AOk := False;
  AResponse := Default(THTTPResponse);
  AError := '';
  AScope := '';
  try
    Options := GocciaHTTPRequestOptions(ATimeoutMs);
    Options.MaxResponseBodyBytes := AMaxBytes;
    Options.MethodHostCheck := AHostCheck;
    Options.RedirectMode := ARedirect;
    Options.Connections := AConnections;
    Options.Cancellation := ACancellation;
    Options.OnExchange := AOnExchange;
    AResponse := HTTPRequest(AMethod, AURL, ABody, WithGocciaUserAgent(AHeaders), Options);
    AOk := True;
  except
    { the caller's: the run ends with it, and it is no answer of the network's }
    on EOutOfMemory do raise;
    on E: EHTTPDestinationDenied do
    begin
      AError := E.Message;
      AScope := E.Scope;
    end;
    on E: EHTTPResponseTooLarge do AError := Format(RESPONSE_BODY_LIMIT, [AMaxBytes]);
    on E: EHTTPRequestTimeout do AError := REQUEST_TIMED_OUT;
    on E: EHTTPRequestCancelled do AError := REQUEST_CANCELLED;
    on E: EHTTPError do AError := E.Message;
    on E: Exception do
    begin
      if IsEngineFault(E) then AbortOnEngineFault('<fetch>', E);
      AError := 'fetch failed: ' + E.Message;
    end;
  end;
end;

var
  { the workers whose engine was freed before they finished: how many still run, and the last that finished. Under
    LeftLock }
  LeftLock: TRTLCriticalSection;
  LeftRunning: Integer = 0;
  LastLeft: TFetchWorker = nil;

{ the last step of AWorker, whose engine is gone. It joins and frees the one that did this before it, so one ended thread
  at most waits for that, and joining the last (JoinLeftFetches) is joining them all }
procedure LeaveFetch(AWorker: TFetchWorker);
var Before: TFetchWorker;
begin
  { it can wait long for the one that frees it: what it carried goes now }
  AWorker.URL := '';
  AWorker.Headers := nil;
  AWorker.Body := nil;
  AWorker.Hops := nil;
  AWorker.Response := Default(THTTPResponse);
  EnterCriticalSection(LeftLock);
  Before := LastLeft;
  LastLeft := AWorker;
  Dec(LeftRunning);
  LeaveCriticalSection(LeftLock);
  {$IFDEF GOCCIA_FAULT_INJECTION}
  InjectFaultAt('fetch-ending');
  {$ENDIF}
  if Before = nil then Exit;
  JoinThread(Before);
  Before.Free;
end;

procedure JoinLeftFetches;
const POLL_MS = 1;
var Last: TFetchWorker; Running: Boolean;
begin
  repeat
    Last := nil;
    EnterCriticalSection(LeftLock);
    Running := LeftRunning > 0;
    if not Running then
    begin
      Last := LastLeft;
      LastLeft := nil;
    end;
    LeaveCriticalSection(LeftLock);
    if Running then Sleep(POLL_MS);
  until not Running;
  if Last = nil then Exit;
  JoinThread(Last);
  Last.Free;
end;

procedure TFetchWorker.Execute;
var O: TFetchOwner; Left: Boolean; Started: TGocciaFloatingPointState;
begin
  { for the thread's whole life: it may have started with the host's exceptions enabled, and the system's TLS library
    and resolver, which the request goes through, expect the usual settings }
  EnterGocciaFloatingPointScope(Started);
  { a fault anywhere in the thread's body, its teardown included, stops the process: escaping Execute it would
    end the thread silently in FatalException (ADR 0201) }
  try
    try
      {$IFDEF GOCCIA_FAULT_INJECTION}
      InjectFaultAt('fetch-worker');
      {$ENDIF}
      PerformRequest(URL, Method, Headers, Body, Redirect, TimeoutMs, MaxBytes, CheckDestination, Owner.Connections,
        Cancellation, nil, Ok, Response, ErrorMessage, DeniedScope);
    except
      { the system had no memory for the request, or for the message of its error. The thread goes on, or the fetch
        would never settle and JoinLeftFetches would wait for ever }
      on E: Exception do
      begin
        if IsEngineFault(E) then AbortOnEngineFault('<fetch>', E);
        Ok := False;
        NoMemory := E is EOutOfMemory;
        ErrorMessage := REQUEST_WITHOUT_ANSWER;
      end;
    end;
    O := Owner;
    EnterCriticalSection(O.Lock);
    try
      { the engine gone: the next worker so left frees this one (LeaveFetch). A cancelled request's worker still goes to
        Done, where the engine frees it and its slot (its entry names it until then) }
      if Cancelled then Response := Default(THTTPResponse);
      Left := O.Detached;
      if not Left then O.List(Self);
    finally
      LeaveCriticalSection(O.Lock);
    end;
    RTLEventSetEvent(O.Wake);
    O.Release;
    if Left then
    begin
      {$IFDEF GOCCIA_FAULT_INJECTION}
      InjectFaultAt('fetch-left');
      {$ENDIF}
      LeaveFetch(Self);
    end;
  except
    on E: Exception do
    begin
      if IsEngineFault(E) then AbortOnEngineFault('<fetch>', E);
      raise;
    end;
  end;
end;

destructor TFetchWorker.Destroy;
begin
  { nil when the thread could not be created }
  if Cancellation <> nil then Cancellation.Release;
  inherited Destroy;
end;

procedure TFetchWorker.Cancel;
begin
  Cancelled := True;
  Cancellation.Cancel;
end;

{ ---------------- the transport's answers ---------------- }

{ RFC 9110 §5.6.2: token = 1*tchar }
function IsHTTPToken(const AText: string): Boolean;
var I: Integer;
begin
  if AText = '' then Exit(False);
  for I := 1 to Length(AText) do
    case AText[I] of
      'a'..'z', 'A'..'Z', '0'..'9', '!', '#', '$', '%', '&', '''', '*', '+', '-', '.', '^', '_', '`', '|', '~': ;
    else
      Exit(False);
    end;
  Result := True;
end;

{ WHATWG Fetch: a header value is a byte sequence with no NUL, CR or LF; a character past U+00FF stands for no byte }
function HasForbiddenValueCharacter(const AText: string): Boolean;
var I: Integer;
begin
  for I := 1 to Length(AText) do
    if (AText[I] = #0) or (AText[I] = #10) or (AText[I] = #13) or (AText[I] > #$00FF) then Exit(True);
  Result := False;
end;

{ RFC 9110's reason-phrase, *( HTAB / SP / VCHAR / obs-text ), as bytes: U+0080 to U+00FF stand for obs-text }
function IsReasonPhrase(const AText: string): Boolean;
var I: Integer;
begin
  for I := 1 to Length(AText) do
    if ((AText[I] < ' ') and (AText[I] <> #9)) or (AText[I] = #127) or (AText[I] > #$00FF) then Exit(False);
  Result := True;
end;

{ WHATWG Fetch: the null body statuses a response in 200..599 can have }
function IsNullBodyStatus(AStatus: Integer): Boolean;
begin
  Result := (AStatus = 204) or (AStatus = 205) or (AStatus = 304);
end;

{ why the engine refuses a transport's response, or '' when it takes it. Its final URL is read when the answer is
  settled, on the engine's thread: a host's IDNA polls the run's limits there }
function TransportResponseError(const AResponse: THTTPResponse; AIsHead: Boolean; AMaxBytes: Integer): string;
var I: Integer;
begin
  Result := '';
  if (AResponse.StatusCode < 200) or (AResponse.StatusCode > 599) then
    Exit(Format(TRANSPORT_INVALID_STATUS, [AResponse.StatusCode]));
  if not IsReasonPhrase(AResponse.StatusText) then Exit(TRANSPORT_INVALID_STATUS_TEXT);
  for I := 0 to High(AResponse.Headers) do
    if not IsHTTPToken(AResponse.Headers[I].Name) or HasForbiddenValueCharacter(AResponse.Headers[I].Value) then
      Exit(TRANSPORT_INVALID_HEADER);
  { a body the response does not keep is not held to the ceiling }
  if not AIsHead and not IsNullBodyStatus(AResponse.StatusCode) and (Length(AResponse.Body) > AMaxBytes) then
    Exit(Format(RESPONSE_BODY_LIMIT, [AMaxBytes]));
end;

{ why the built-in client would refuse the request before it connects, in its words, or '' when it would send it: an
  unsupported scheme, the net capability refusing the host of the URL it sends (as the worker's own check does), or a
  control character in the request target or a header. AScope is the refused destination when the capability refused it
  (the fetch then rejects with PermissionDenied), as the client's host check reports it; like the worker's first name
  check, it is not audited }
function RequestRefusal(const AMethod, AURL: string; const AHeaders: THTTPHeaders; out AScope: string): string;
var Parsed: THTTPParsedURL; Reason: string; MethodDenied: Boolean;
begin
  Result := '';
  AScope := '';
  try
    Parsed := ParseHTTPRequestURL(AURL);
    if not DestinationVerdict(Caps, AMethod, Parsed.Host, Parsed.Port, '', Reason, MethodDenied) then
    begin
      AScope := HTTPDestinationScope(Parsed);
      if MethodDenied and (AMethod <> '') then
        AScope := UpperCase(AMethod) + ' ' + AScope;
      Exit('fetch destination not allowed: ' + AScope + ' (' + Reason + ')');
    end;
    { the parser leaves none in the path: a second barrier, as the client has }
    ValidateHTTPRequestText(Parsed.Path, 'request target', False);
    ValidateHTTPRequestHeaders(AHeaders);
  except
    on E: EHTTPError do Result := E.Message;
  end;
end;

constructor TFetchExchange.Create(AOwner: TFetchOwner; AId: Integer; AIsHead: Boolean; AMaxBytes: Integer);
begin
  inherited Create;
  Owner := AOwner;
  InterlockedIncrement(Owner.Refs);
  Id := AId;
  IsHead := AIsHead;
  MaxBytes := AMaxBytes;
  FState := EXCHANGE_OPEN;
  FCancelled := 0;
end;

destructor TFetchExchange.Destroy;
begin
  if Owner <> nil then Owner.Release;
  inherited Destroy;
end;

procedure TFetchExchange.Hold;
begin
  _AddRef;
end;

procedure TFetchExchange.Drop;
begin
  _Release;
end;

function TFetchExchange.Claim: Boolean;
begin
  Result := InterlockedCompareExchange(FState, EXCHANGE_ANSWERED, EXCHANGE_OPEN) = EXCHANGE_OPEN;
end;

procedure TFetchExchange.Cancel;
begin
  { closed first, so a transport that reads IsCancelled as true can never still have an answer taken }
  InterlockedCompareExchange(FState, EXCHANGE_CLOSED, EXCHANGE_OPEN);
  InterlockedExchange(FCancelled, 1);
end;

function TFetchExchange.IsCancelled: Boolean;
begin
  Result := InterlockedCompareExchange(FCancelled, 0, 0) <> 0;
end;

procedure TFetchExchange.Post(AOk: Boolean; const AResponse: THTTPResponse; const AError, AScope: string;
  ANoMemory: Boolean);
var Listed: Boolean;
begin
  Listed := False;
  EnterCriticalSection(Owner.Lock);
  try
    { an answer taken just before an abort, a discard or the engine's end is not listed once that is visible }
    if not Owner.Detached and not Dropped and not IsCancelled then
    begin
      Ok := AOk;
      NoMemory := ANoMemory;
      Response := AResponse;
      ErrorMessage := AError;
      DeniedScope := AScope;
      Hold;
      Owner.List(Self);
      Listed := True;
    end;
  finally
    LeaveCriticalSection(Owner.Lock);
  end;
  if Listed then RTLEventSetEvent(Owner.Wake);
end;

procedure TFetchExchange.FailRaised(const AError: string);
var I: Integer;
begin
  Cancel;
  EnterCriticalSection(Owner.Lock);
  try
    I := Owner.Done.IndexOf(Self);
    Ok := False;
    NoMemory := False;
    Response := Default(THTTPResponse);
    ErrorMessage := AError;
    DeniedScope := '';
    { the list's reference, which an answer the transport gave first already holds }
    if I < 0 then
    begin
      Hold;
      Owner.List(Self);
    end;
  finally
    LeaveCriticalSection(Owner.Lock);
  end;
  RTLEventSetEvent(Owner.Wake);
end;

procedure TFetchExchange.ReleaseAnswer;
begin
  Response := Default(THTTPResponse);
  ErrorMessage := '';
  DeniedScope := '';
end;

function TFetchExchange.Respond(const AResponse: THTTPResponse): Boolean;
var R: THTTPResponse; Err: string; Refused: Boolean;
begin
  Result := Claim;
  if not Result then Exit;
  Refused := False;
  R := Default(THTTPResponse);
  try
    Err := TransportResponseError(AResponse, IsHead, MaxBytes);
    if Err = '' then
    begin
      R.StatusCode := AResponse.StatusCode;
      R.StatusText := AResponse.StatusText;
      { copies of its own: a dynamic array is shared, not copied on write, and the transport may go on using its own on
        another thread }
      R.Headers := Copy(AResponse.Headers);
      { the values are normalized (their surrounding tabs and spaces dropped) where every response's are, in the
        prelude's Headers }
      { WHATWG Fetch, HTTP-network fetch: a HEAD response and a null body status's have a null body, whatever the
        transport gave }
      if IsHead or IsNullBodyStatus(AResponse.StatusCode) then R.Body := nil else R.Body := Copy(AResponse.Body);
      { Response.url reads as from the built-in client: its final URL normalized, or refused, when the answer is
        settled, or (empty) the request's, which SettleAnswer supplies as for a worker }
      R.FinalURL := AResponse.FinalURL;
      R.Redirected := AResponse.Redirected;
    end;
  except
    { no other answer is taken after this one, so the run is told, or it would wait for ever }
    on EOutOfMemory do
    begin
      Refused := True;
      R := Default(THTTPResponse);
      Err := REQUEST_WITHOUT_ANSWER;
    end;
  end;
  Post(Err = '', R, Err, '', Refused);
end;

function TFetchExchange.Fail(const AMessage: string; const ADeniedScope: string): Boolean;
begin
  Result := Claim;
  if not Result then Exit;
  Post(False, Default(THTTPResponse), AMessage, ADeniedScope);
end;

procedure TFetchExchange.FailWithoutMemory;
begin
  if Claim then Post(False, Default(THTTPResponse), REQUEST_WITHOUT_ANSWER, '', True);
end;

{ ---------------- FetchOverNetwork ---------------- }

type
  { the net rules a forwarded request's hops are held to, a worker's (TFetchWorker.CheckDestination), unaudited }
  TNetworkHopCheck = class
  public
    Caps: TGocciaCapabilities;
    function CheckDestination(const AMethod, AHost: string; const APort: Integer; const AResolvedAddress: string;
      out AReason: string; out AMethodDenied: Boolean): Boolean;
  end;

function TNetworkHopCheck.CheckDestination(const AMethod, AHost: string; const APort: Integer;
  const AResolvedAddress: string; out AReason: string; out AMethodDenied: Boolean): Boolean;
begin
  Result := DestinationVerdict(Caps, AMethod, AHost, APort, AResolvedAddress, AReason, AMethodDenied);
end;

procedure FetchOverNetwork(const ARequest: TGocciaFetchTransportRequest; const AResponder: IGocciaFetchResponder;
  const AOnExchange: THTTPExchangeEvent; const AConnections: THTTPConnections;
  const ACancellation: TNetworkCancellation);
var Check: TNetworkHopCheck; Ok: Boolean; Response: THTTPResponse; Error, Scope: string; Timeout, MaxBytes: Integer;
  Refused: IRefusedFetch;
begin
  { the slack a worker's socket has: the engine's own deadline ends the request first }
  Timeout := ARequest.TimeoutMilliseconds;
  if Timeout > 0 then Timeout := Integer(Min(Int64(Timeout) + FETCH_DEADLINE_SLACK_MS, High(Integer)));
  MaxBytes := ARequest.MaxResponseBytes;
  if MaxBytes <= 0 then MaxBytes := DEFAULT_FETCH_RESPONSE_BYTES;
  try
    Check := TNetworkHopCheck.Create;
    try
      Check.Caps := ARequest.Capabilities;
      PerformRequest(ARequest.URL, ARequest.Method, ARequest.Headers, ARequest.Body, ARequest.Redirect, Timeout,
        MaxBytes, Check.CheckDestination, AConnections, ACancellation, AOnExchange, Ok, Response, Error, Scope);
    finally
      Check.Free;
    end;
  except
    { answered all the same: the run waits for it. It ends the run as a worker's would, unless the transport put a
      responder of its own in between, which knows only failures }
    on EOutOfMemory do
    begin
      if Supports(AResponder, IRefusedFetch, Refused) then Refused.FailWithoutMemory
      else AResponder.Fail(REQUEST_WITHOUT_ANSWER);
      Exit;
    end;
  end;
  if Ok then AResponder.Respond(Response) else AResponder.Fail(Error, Scope);
end;

{ ---------------- the policy and the checks ---------------- }

procedure SetFetchPolicy(const Caps: TGocciaCapabilities; MaxResponseBytes: Integer;
  const Transport: IGocciaFetchTransport);
begin
  Goccia.Fetch.Caps := Caps;
  Goccia.Fetch.Transport := Transport;
  if MaxResponseBytes > 0 then Goccia.Fetch.MaxResponseBytes := MaxResponseBytes
  else Goccia.Fetch.MaxResponseBytes := DEFAULT_FETCH_RESPONSE_BYTES;
end;

function ArgOf(Args: PValue; Argc, I: Integer): TValue; inline;
begin
  if I <= Argc then Result := Args[I] else Result := VUndefined;
end;

{ the host-side hint for a refused destination: the deny that matched, a private address nothing names, or a
  missing host grant }
function NetDenialSuggestion(const Host: string; Port: Integer; const Method: string = ''): string;
var Scope: string; Address: TNetworkAddress;
begin
  case Caps.NetHostVerdict(Host, Port, Method) of
    nhvDenied:
      if Caps.NetDenyScope(Host, Port, Scope, Method) and (Scope <> '') then
        Result := Format(SSuggestFetchDeniedScope, [Scope, Scope])
      else
        Result := SSuggestFetchDeniedAll;
    nhvPrivateNotNamed:
      Result := SSuggestFetchPrivateDestination;
  else
    if TryParseIPAddress(Host, Address) and IsPrivateIPAddress(Address) then
      Result := SSuggestFetchPrivateDestination
    else
      Result := SSuggestFetchAllowedHosts;
  end;
end;

{ the refusal of a destination by the net capability, audited and thrown }
function RefuseDestination(const AParsed: THTTPParsedURL; const AMethod: string): Boolean;
var Scope: string; E: TValue;
begin
  Result := False;
  if not AuditDecision(akNetFetch, False, AParsed.Host,
     Caps.ExplainNetHostDenial(AParsed.Host, AParsed.Port, AMethod)) then Exit;
  Scope := HTTPDestinationScope(AParsed);
  if AMethod <> '' then Scope := AMethod + ' ' + Scope;
  if NewPermissionDenied('net', Scope, NetDenialSuggestion(AParsed.Host, AParsed.Port, AMethod), E) then
    Pending := E;
end;

{ fetchCheck(url[, method]): the URL read by the parser new URL() uses, and a TypeError for one it refuses and one with
  credentials, whatever the net capability allows. Then, given a method, a TypeError for one that names nothing to
  connect to, and the host that parse gave, the one the request goes to, judged by the net capability, first for any method and then for
  this one. All of it comes before any lookup or body copy, so a refused request has no observable side effect. The
  serialized URL is kept for fetchStart, which takes it rather than parsing the same URL again (#2466) }
function Fetch_Check(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var URL, Method, Subject, Refusal, Serialized: string; Parsed: THTTPParsedURL; S, M: TValue;
  Verdict: TGocciaRequestURLVerdict; Refused: Boolean;
begin
  Res := VUndefined;
  if not ToStringV(ArgOf(Args, Argc, 1), S) then Exit(False);
  URL := StrToUnicode(StrOf(S));
  Method := '';
  M := ArgOf(Args, Argc, 2);
  if M <> VUndefined then
  begin
    if not ToStringV(M, S) then Exit(False);
    Method := UpperCase(StrToUnicode(StrOf(S)));
  end;
  try
    Verdict := ReadHTTPRequestURL(URL, Parsed, Serialized);
  except
    { a host's IDNA polls the run's limits (CheckNativeWork); a refusal leaves the engine's error pending }
    on ENativeWorkStopped do Exit(False);
  end;
  { asked without a method, after a check of new Request(input, init) failed, it says only what that refuses before its
    checks: a URL that does not parse or has credentials. A request about to be sent also needs a port and a host. A
    scheme fetch() has no request for is judged like any other destination, and the client's TypeError when allowed }
  if Method = '' then Refused := Verdict in [ruvInvalid, ruvCredentials]
  else Refused := not (Verdict in [ruvAccepted, ruvUnsupportedScheme]) or (Parsed.Host = '');
  if Refused then
  begin
    if Verdict = ruvUnsupportedScheme then Refusal := QuoteRequestURL(URL) + ' has no host'
    else Refusal := RequestURLRefusal(Verdict, URL, Parsed);
    Subject := Parsed.Host;
    if Subject = '' then Subject := '<invalid URL>';
    if not AuditDecision(akNetFetch, False, Subject, 'fetch URL is invalid') then Exit(False);
    Exit(ThrowTypeError('Invalid fetch URL: ' + Refusal));
  end;
  Result := True;
  if Method = '' then Exit;
  if not Caps.AllowsNetHost(Parsed.Host, Parsed.Port, '') then Exit(RefuseDestination(Parsed, ''));
  if not Caps.AllowsNetHost(Parsed.Host, Parsed.Port, Method) then Exit(RefuseDestination(Parsed, Method));
  if not AuditDecision(akNetFetch, True, Parsed.Host, 'the net capability allows this host') then Exit(False);
  CheckedURL := URL;
  CheckedNormalizedURL := Serialized;
end;

function PendingIndex(Id: Integer): Integer; forward;
procedure RemovePending(I: Integer); forward;
function CancelRequest(I: Integer): Boolean; forward;

{ the hop decisions a cancelled request's worker made, audited after the abandoned event its cancel recorded,
  attributed to the same fetch() call (docs/capability-audit.md: decisions that arrive while the engine still runs
  follow it); False when the sink could not record one (the run then ends) }
function AuditCancelledHops(W: TFetchWorker; const P: TPendingFetch): Boolean;
var J: Integer;
begin
  Result := True;
  for J := 0 to High(W.Hops) do
  begin
    SetAuditSite(P.Site, P.Line, P.Column);
    try
      Result := AuditDecision(akNetFetch, W.Hops[J].Allowed, W.Hops[J].Host, W.Hops[J].Reason);
    finally
      ClearAuditSite;
    end;
    if not Result then Exit;
  end;
end;

{ the finished workers of cancelled requests freed, with their entries, their hop decisions audited first; False when
  the sink could not record one (every worker is freed all the same) }
function ReapCancelled: Boolean;
var I, K: Integer; W: TFetchWorker; P: TPendingFetch;
begin
  Result := True;
  if Owner = nil then Exit;
  repeat
    W := nil;
    EnterCriticalSection(Owner.Lock);
    try
      { an exchange is never listed cancelled: an abort takes it off the list }
      for I := 0 to Owner.Done.Count - 1 do
        if (TObject(Owner.Done[I]) is TFetchWorker) and TFetchWorker(Owner.Done[I]).Cancelled then
        begin
          W := TFetchWorker(Owner.Done[I]);
          Owner.Unlist(I);
          Break;
        end;
    finally
      LeaveCriticalSection(Owner.Lock);
    end;
    if W = nil then Exit;
    JoinThread(W);
    try
      K := PendingIndex(W.Id);
      if K >= 0 then
      begin
        P := Pendings[K];
        RemovePending(K);
        if Result then Result := AuditCancelledHops(W, P);
      end;
    finally
      W.Free;
    end;
  until False;
end;

{ whether entry P has started: on its worker, or with the transport }
function Started(const P: TPendingFetch): Boolean; inline;
begin
  Result := (P.Worker <> nil) or (P.Exchange <> nil);
end;

{ the number of entries that started, finished or not: the slots taken }
function RunningCount: Integer;
var I: Integer;
begin
  Result := 0;
  for I := 0 to PendingCount - 1 do
    if Started(Pendings[I]) then Inc(Result);
end;

{ the milliseconds the run's time limit leaves a request that starts now, 0 for no end }
function RequestTimeLeft: Int64;
begin
  if OutlivesCall then Result := 0 else Result := LimitRemainingMs;
end;

{ StartExchange's hand-over of the waiting request P to the engine's transport ATransport, or without one to its fetch
  handler, with an exchange for its answer: the time left before the run's deadline or the signal's, whichever is
  sooner. A request the built-in client would refuse to send fails with its error without reaching the transport; a
  transport that raises cancels the request, which fails with that error. False when a limit of the run stopped the
  transport, with the engine's error pending }
function HandOver(var P: TPendingFetch; const ATransport: IGocciaFetchTransport): Boolean;
var X: TFetchExchange; Request: TGocciaFetchTransportRequest; Timeout, SignalMs: Int64; Now_: QWord;
  Refusal, Scope: string;
begin
  Result := True;
  X := TFetchExchange.Create(Owner, P.Id, P.Method = 'HEAD', MaxResponseBytes);
  { the entry's reference }
  X.Hold;
  P.Exchange := X;
  P.Inside := ATransport = nil;
  Request.Method := P.Method;
  Request.URL := P.URL;
  Request.Headers := P.Headers;
  Request.Body := P.Body;
  Request.Redirect := P.Redirect;
  Request.MaxResponseBytes := MaxResponseBytes;
  Request.Capabilities := Caps;
  P.Headers := nil;
  P.Body := nil;
  Refusal := RequestRefusal(Request.Method, Request.URL, Request.Headers, Scope);
  if Refusal <> '' then
  begin
    X.RefusedByEngine := True;
    X.Fail(Refusal, Scope);
    Exit;
  end;
  { the time left, read at the hand-over: the run's deadline, or the signal's when that is sooner (the entry's
    deadline is a tick past the signal's own, Fetch_Start). A deadline that passed meanwhile hands nothing over: the
    run's ends the run, whose discard cancels the exchange, and the signal's aborts the request when the pump observes
    it }
  if LimitDeadlinePassed then Exit;
  Timeout := RequestTimeLeft;
  if P.SignalDeadline <> 0 then
  begin
    Now_ := GetTickMilliseconds;
    if P.SignalDeadline <= Now_ + 1 then Exit;
    SignalMs := P.SignalDeadline - Now_ - 1;
    if (Timeout <= 0) or (SignalMs < Timeout) then Timeout := SignalMs;
  end;
  Request.TimeoutMilliseconds := Integer(Min(Max(Timeout, 0), High(Integer)));
  if P.Inside then
  begin
    AskHostFetch(P.Id, Request, X);
    Exit;
  end;
  try
    ATransport.Fetch(Request, X);
  except
    { it read a URL whose host's IDNA polls the run's limits (CheckNativeWork) }
    on ENativeWorkStopped do
    begin
      X.Cancel;
      Exit(False);
    end;
    on EOutOfMemory do raise;
    on E: Exception do
    begin
      if IsEngineFault(E) then AbortOnEngineFault('<fetch transport>', E);
      X.FailRaised('fetch failed: ' + E.Message);
    end;
  end;
end;

{ the system refusing it memory ends the run, or the step of one. The work of an engine used in steps stays, so there the
  next step rejects the fetch: nobody else answers it }
function StartExchange(var P: TPendingFetch; const ATransport: IGocciaFetchTransport): Boolean;
begin
  try
    Result := HandOver(P, ATransport);
  except
    on EOutOfMemory do
    begin
      if P.Exchange <> nil then P.Exchange.FailRaised(REQUEST_WITHOUT_ANSWER);
      raise;
    end;
  end;
end;

{ the waiting request P handed to a worker. Its socket's timeout runs past the run's deadline, or past the signal's.
  Each deadline is the event loop's to act on: the run's ends the run (the loop sees its interrupt), and the signal's
  aborts the signal, which rejects the request with the signal's reason (Fetch, "abort fetch"). A socket timeout at
  the same moment must not settle the request first: the pump observes a passed signal deadline before it takes a
  finished worker, but a worker that timed out just before the deadline passed would still be taken, so on a loaded
  runner the script would catch a TypeError instead. The slack keeps each deadline first, unless the machine's time
  is set forward on macOS, where the HTTP client reads the wall clock (frostney/lwpt#725). Both are read when the
  request starts: the time it waited for a slot is already off them. False as StartExchange's }
function StartWorker(var P: TPendingFetch): Boolean;
var W: TFetchWorker; Cancellation: TNetworkCancellation; Timeout, SignalMs: Int64; Now_: QWord; T: IGocciaFetchTransport;
begin
  if HostFetchSet then T := nil else T := Transport;
  if (T <> nil) or HostFetchSet then Exit(StartExchange(P, T));
  Result := True;
  Timeout := RequestTimeLeft;
  if Timeout > 0 then Timeout := Timeout + FETCH_DEADLINE_SLACK_MS;
  if P.SignalDeadline <> 0 then
  begin
    Now_ := GetTickMilliseconds;
    if P.SignalDeadline > Now_ then SignalMs := P.SignalDeadline - Now_ else SignalMs := 0;
    if (Timeout = 0) or (SignalMs + FETCH_DEADLINE_SLACK_MS < Timeout) then
      Timeout := SignalMs + FETCH_DEADLINE_SLACK_MS;
  end;
  Cancellation := TNetworkCancellation.Create;
  try
    W := TFetchWorker.Create(True, FETCH_WORKER_STACK_SIZE);
  except
    Cancellation.Release;
    raise;
  end;
  W.Cancellation := Cancellation;
  W.FreeOnTerminate := False;
  W.Owner := Owner;
  InterlockedIncrement(Owner.Refs);
  W.Id := P.Id;
  W.URL := P.URL;
  W.Method := P.Method;
  W.Headers := P.Headers;
  W.Body := P.Body;
  W.Redirect := P.Redirect;
  W.TimeoutMs := Integer(Min(Timeout, High(Integer)));
  W.MaxBytes := MaxResponseBytes;
  W.Caps := Caps;
  P.Worker := W;
  { the worker has its own copies now }
  P.Headers := nil;
  P.Body := nil;
  { on a host without threads the request runs now, to its end (Goccia.ThreadLaunch) }
  LaunchThread(W);
end;

{ the waiting requests started, oldest first, while a slot is free; the slots of cancelled requests whose workers
  finished free first. None starts once the run is interrupted (its abort discards them), and none whose signal's
  deadline passed: observing its signal aborts it, which drops it unstarted, and an abort listener that calls fetch()
  before the pump observes the rest must not start them }
function StartWaiting: Boolean;
var I, Running: Integer; Now_: QWord;
begin
  Result := True;
  if (Interrupt <> 0) or LimitDeadlinePassed then Exit;
  Running := RunningCount;
  if Running = PendingCount then Exit;
  if Running >= MAX_FETCH_WORKERS then
  begin
    Result := ReapCancelled;
    if not Result then Exit;
    Running := RunningCount;
  end;
  for I := 0 to PendingCount - 1 do
  begin
    if Running >= MAX_FETCH_WORKERS then Exit;
    { read for each request: handing one to a transport takes the time its Fetch takes. The run's deadline is read
      here too, not only from the timer thread's flag, which it sets once it is scheduled }
    if (Interrupt <> 0) or LimitDeadlinePassed then Exit;
    Now_ := GetTickMilliseconds;
    if not Started(Pendings[I]) and ((Pendings[I].SignalDeadline = 0) or (Pendings[I].SignalDeadline > Now_)) then
    begin
      if not StartWorker(Pendings[I]) then
      begin
        { with an answer that its transport gave before it was stopped }
        CancelRequest(I);
        Exit(False);
      end;
      Inc(Running);
    end;
  end;
end;

{ fetchStart(url, method, headers, redirect, signalTimeoutMs, body): the request's id. It starts on a worker when one
  of the engine's MAX_FETCH_WORKERS slots is free, and otherwise waits its turn behind the requests made before it.
  headers is an array of [name, value] pairs; redirect 0 follow, 1 error, 2 manual; signalTimeoutMs the time left on
  the request's AbortSignal.timeout (-1 none); body is a TypedArray (its bytes), a string (sent as UTF-8, an unpaired
  surrogate as U+FFFD) or null/undefined. The request keeps the one copy of the body made here: fetch() passes a view
  of the caller's own bytes or the string itself, and runs no script between taking them and this call. A RangeError
  when the request's storage would pass the memory limit }
function Fetch_Start(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var URL, Method, Given: string; Parsed: THTTPParsedURL; S, H, P, E, B: TValue; I, N, Id: Integer;
  Len, Bytes, BodyLen, SignalMs: Int64;
  Src: UnicodeString; Line, Col: Integer; Headers: THTTPHeaders; Body: TBytes; Redirect: THTTPRedirectMode;
  Entered: QWord; O: PObj;
begin
  { the signal's time left was read just before this call: its deadline runs from here, before the audit sink, the
    URL's normalization and the reservation take their time }
  Entered := GetTickMilliseconds;
  if not ToStringV(ArgOf(Args, Argc, 1), S) then Exit(False);
  URL := StrToUnicode(StrOf(S));
  if not ToStringV(ArgOf(Args, Argc, 2), S) then Exit(False);
  Method := StrToUnicode(StrOf(S));
  H := ArgOf(Args, Argc, 3);
  SetLength(Headers, 0);
  if IsObject(H) and (ObjOf(H)^.OKind = okArray) then
  begin
    Len := ArrayLength(ObjOf(H));
    N := Len;
    SetLength(Headers, N);
    for I := 0 to N - 1 do
    begin
      if not GetElemV(Args[3], MkInt(I), P) then Exit(False);
      if not GetElemV(P, MkInt(0), E) or not ToStringV(E, S) then Exit(False);
      Headers[I].Name := StrToUnicode(StrOf(S));
      { the pair again: the name's conversion can run script and collect, which moves a young pair }
      if not GetElemV(Args[3], MkInt(I), P) then Exit(False);
      if not GetElemV(P, MkInt(1), E) or not ToStringV(E, S) then Exit(False);
      Headers[I].Value := StrToUnicode(StrOf(S));
    end;
  end;
  case Trunc(NumOf(ArgOf(Args, Argc, 4))) of
    1: Redirect := hrmError;
    2: Redirect := hrmManual;
  else Redirect := hrmFollow;
  end;
  { the signal's time left, rounded up to whole milliseconds and held to a range a tick count adds safely; a
    negative value (no signal, or one without a timeout) means none }
  if IsNumber(ArgOf(Args, Argc, 5)) and (NumOf(Args[5]) >= 0) then
    SignalMs := Trunc(DCeil(Min(NumOf(Args[5]), 1.0 * High(Integer))))
  else
    SignalMs := -1;
  { the URL as the script wrote it, but no line break or other control character of it }
  if not AuditDecision(akNetDispatch, True, EscapeControlCharacters(URL), 'fetch dispatch is allowed') then
    Exit(False);
  { the entry keeps the serialized URL, which percent-encoding can make several times longer: the one fetchCheck kept
    for this URL, or else (script that ran in between started another fetch()) the URL parsed again here, where a
    host's IDNA polls the run's limits and a refusal leaves the engine's error pending. fetchCheck accepted it }
  if URL = CheckedURL then
    URL := CheckedNormalizedURL
  else
    try
      Given := URL;
      ReadHTTPRequestURL(Given, Parsed, URL);
    except
      on ENativeWorkStopped do Exit(False);
    end;
  CheckedURL := '';
  CheckedNormalizedURL := '';
  BodyLen := 0;
  B := ArgOf(Args, Argc, 6);
  if IsString(B) then BodyLen := UTF8CharsLength(StrChars(StrOf(B)), StrOf(B)^.Len)
  else if IsObject(B) and (ObjOf(B)^.OKind = okTypedArray) then
  begin
    O := ObjOf(B);
    BodyLen := Int64(TALength(O)) * TAElemSize[TAKind(O)];
  end;
  Bytes := SizeOf(TPendingFetch) + (Int64(Length(URL)) + Length(Method)) * SizeOf(Char) + BodyLen;
  for I := 0 to High(Headers) do
    Inc(Bytes, (Int64(Length(Headers[I].Name)) + Length(Headers[I].Value)) * SizeOf(Char) + SizeOf(THTTPHeader));
  if CallSiteNow(Src, Line, Col) then Inc(Bytes, Int64(Length(Src)) * SizeOf(WideChar))
  else
  begin
    Src := '';
    Line := 0;
    Col := 0;
  end;
  { collects when the entry does not fit yet; re-read Args[6] from the rooted stack afterward }
  if not Charge.TryGrow(Bytes) then Exit(ThrowMemoryLimit);
  Body := nil;
  N := PendingCount;
  try
    if BodyLen > 0 then
    begin
      B := ArgOf(Args, Argc, 6);
      if IsString(B) then
      begin
        { a string does not change: the length counted before the collection still holds }
        SetLength(Body, BodyLen);
        WriteUTF8Chars(StrChars(StrOf(B)), StrOf(B)^.Len, @Body[0]);
      end
      else if IsObject(B) and (ObjOf(B)^.OKind = okTypedArray) then
      begin
        O := ObjOf(B);
        BodyLen := Int64(TALength(O)) * TAElemSize[TAKind(O)];
        if BodyLen > 0 then
        begin
          SetLength(Body, BodyLen);
          Move(TAData(O)^, Body[0], BodyLen);
        end;
      end;
    end;
    if Owner = nil then Owner := TFetchOwner.Create;
    if N = Length(Pendings) then SetLength(Pendings, N * 2 + 4);
    Owner.Reserve(N + 1);
  except
    { the system refused it memory: there is no entry yet whose removal gives the bytes back }
    Charge.Release(Bytes);
    raise;
  end;
  Id := NextId;
  Inc(NextId);
  PendingCount := N + 1;
  Pendings[N].Id := Id;
  Pendings[N].Worker := nil;
  Pendings[N].Exchange := nil;
  Pendings[N].Inside := False;
  Pendings[N].URL := URL;
  Pendings[N].Method := Method;
  Pendings[N].Headers := Headers;
  Pendings[N].Body := Body;
  Pendings[N].Redirect := Redirect;
  Pendings[N].Bytes := Bytes;
  { the signal's deadline runs from the call, whether the request starts now or waits its turn. A tick past the
    signal's own: when the pump sees it pass, the signal has timed out too, so observing it aborts the request. A
    signal whose deadline had passed at the call (AbortSignal.timeout(0)) has its deadline now: the request does not
    start, and the pump aborts it when the script yields, before any answer could come (ADR 0258) }
  if SignalMs > 0 then Pendings[N].Deadline := Entered + QWord(SignalMs) + 1
  else if SignalMs = 0 then Pendings[N].Deadline := Entered
  else Pendings[N].Deadline := 0;
  Pendings[N].SignalDeadline := Pendings[N].Deadline;
  Pendings[N].Site := Src;
  Pendings[N].Line := Line;
  Pendings[N].Column := Col;
  Pendings[N].Cancelled := False;
  Res := MkInt(Id);
  Result := StartWaiting;
end;

function PendingIndex(Id: Integer): Integer;
var I: Integer;
begin
  for I := 0 to PendingCount - 1 do
    if Pendings[I].Id = Id then Exit(I);
  Result := -1;
end;

{ taking one out asks for no memory, as SetLength to a smaller length would: this happens while an ended run is
  cleared up, possibly one that the system had none for }
procedure RemovePending(I: Integer);
var J: Integer;
begin
  Charge.Release(Pendings[I].Bytes);
  { the entry's reference to its exchange: the finished list and the transport hold their own }
  if Pendings[I].Exchange <> nil then Pendings[I].Exchange.Drop;
  for J := I to PendingCount - 2 do Pendings[J] := Pendings[J + 1];
  Dec(PendingCount);
  Pendings[PendingCount] := Default(TPendingFetch);
end;

const
  ABANDONED_REASON = 'abandoned: the engine stopped waiting for the request; hop decisions reported after the ' +
    'engine ends are not audited';

{ the net.fetch event of P, a request the engine stopped waiting for (docs/capability-audit.md): it was allowed and
  dispatched, so its decision is allow, and the `abandoned:` reason tells it apart from a destination check.
  Attributed to the fetch() call; False when the sink could not record it (the run then ends) }
function AuditAbandoned(const P: TPendingFetch): Boolean;
var Host: string;
begin
  try
    Host := ParseHTTPRequestURL(P.URL, False).Host;
  except
    on EHTTPError do Host := '<invalid URL>';
  end;
  SetAuditSite(P.Site, P.Line, P.Column);
  try
    Result := AuditDecision(akNetFetch, True, Host, ABANDONED_REASON);
  finally
    ClearAuditSite;
  end;
end;

{ the engine stopped waiting for entry I: a waiting request is dropped before it starts, and a running one's answer
  will be. A request the built-in client runs or would run records its abandoned event, once; one a transport answers
  or would answer makes no hop decisions the engine sees, so it records none. False when the event could not be
  recorded }
function CancelRequest(I: Integer): Boolean;
var P: TPendingFetch; X: TFetchExchange; K: Integer;
begin
  Result := True;
  { a request already let go of (a timed-out test's drop, then its signal's abort) keeps its one event }
  if Pendings[I].Cancelled then Exit;
  X := Pendings[I].Exchange;
  if X <> nil then
  begin
    if Pendings[I].Inside then DropFetchQuestion(Pendings[I].Id, True);
    { the transport sees IsCancelled, an answer it gives later is refused, and one it gave is taken off the list:
      the entry leaves the pending set now, and its slot with it }
    X.Cancel;
    EnterCriticalSection(Owner.Lock);
    try
      X.Dropped := True;
      K := Owner.Done.IndexOf(X);
      if K >= 0 then Owner.Unlist(K);
    finally
      LeaveCriticalSection(Owner.Lock);
    end;
    if K >= 0 then
    begin
      X.ReleaseAnswer;
      X.Drop;
    end;
    RemovePending(I);
    Exit;
  end;
  P := Pendings[I];
  if P.Worker = nil then RemovePending(I)
  else
  begin
    EnterCriticalSection(Owner.Lock);
    try
      P.Worker.Cancel;
      { a worker that already posted its reply will not see the cancellation itself }
      if Owner.Done.IndexOf(P.Worker) >= 0 then P.Worker.Response := Default(THTTPResponse);
    finally
      LeaveCriticalSection(Owner.Lock);
    end;
    { the slot stays taken until the worker finishes, which its cancelled request makes it do at once }
    Pendings[I].Cancelled := True;
    Pendings[I].Deadline := 0;
  end;
  { last, because it asks for memory: the request is let go of without it too }
  if (Transport = nil) and not HostFetchSet then Result := AuditAbandoned(P);
end;

{ fetchCancel(id): the script stopped waiting (its signal aborted); the worker's answer is dropped }
function Fetch_Cancel(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var I: Integer;
begin
  Res := VUndefined;
  Result := True;
  I := PendingIndex(Trunc(NumOf(ArgOf(Args, Argc, 1))));
  if I < 0 then Exit;
  { the prelude aborts the fetch handler's signal itself, with the script's reason }
  if Pendings[I].Inside then DropFetchQuestion(Pendings[I].Id, False);
  Result := CancelRequest(I);
end;

function FetchMark: Integer;
begin
  Result := NextId;
end;

function FetchCancelFrom(Mark: Integer): Boolean;
var I: Integer; First: TObject;
begin
  Result := True;
  First := nil;
  { from the end: a waiting entry is removed; every request is let go of, whatever the sink answers or raises }
  for I := PendingCount - 1 downto 0 do
    if (Pendings[I].Id >= Mark) and not Pendings[I].Cancelled then
      try
        if not CancelRequest(I) then Result := False;
      except
        on E: Exception do
        begin
          if IsEngineFault(E) then raise;
          if First = nil then First := TObject(AcquireExceptionObject);
        end;
      end;
  if First <> nil then raise First;
end;

procedure DiscardFetches;
begin
  try
    FetchCancelFrom(0);
  finally
    if SameEngine(RootedGen) and IsObject(PendingCompletions) then DiscardMapEntries(PendingCompletions);
    DiscardFetchTasks;
    StepRefused := False;
  end;
end;

procedure DiscardFetchTasks;
begin
  DiscardFetchTasksFrom(FetchTasksGone);
end;

function FetchTaskMark: Int64;
begin
  Result := FetchTasksGone;
  if IsObject(FetchTasks) then Inc(Result, ArrayLen(ObjOf(FetchTasks)));
end;

procedure DiscardFetchTasksFrom(Mark: Int64);
var Keep: Int64; Len: Integer;
begin
  if not SameEngine(RootedGen) or not IsObject(FetchTasks) then Exit;
  Len := ArrayLen(ObjOf(FetchTasks));
  { the tasks queued before Mark that still wait are the queue's first ones }
  Keep := Mark - FetchTasksGone;
  if Keep < 0 then Keep := 0;
  if Keep >= Len then Exit;
  Inc(FetchTasksGone, Len - Keep);
  { Keep is below Len, an Integer }
  ArraySetLength(ObjOf(FetchTasks), Integer(Keep));
end;

function FetchTaskPendingBefore(Mark: Int64): Boolean;
begin
  Result := FetchTaskPending and (FetchTasksGone < Mark);
end;

{ fetchRegister(settle, pending, tasks): the prelude's settle function, called as settle(id, kind, ...): kind 0 a
  response (status, statusText, [[name, value]...], body ArrayBuffer or null, url, redirected); 1 a rejection (the
  error); 2 a signal deadline passed (the signals are observed); 3 nothing (a call the run's interrupt ends); 4 and 5 are
  the fetch handler's (Goccia.FetchHandler RunHostFetch). tasks:
  the fetch tasks waiting, an array of functions RunFetchTask takes from the front }
function Fetch_Register(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  SettleFn := ArgOf(Args, Argc, 1);
  PendingCompletions := ArgOf(Args, Argc, 2);
  FetchTasks := ArgOf(Args, Argc, 3);
  Res := VUndefined;
  Result := True;
end;

procedure DefineFetchNatives(N: TValue);
var First: Boolean;
begin
  { (a further realm's natives leave the queue to the first one's fetch) }
  First := RootInEngine(RootedGen, [@SettleFn, @PendingCompletions, @FetchTasks]);
  if First then FetchTasksGone := 0;
  if MaxResponseBytes <= 0 then MaxResponseBytes := DEFAULT_FETCH_RESPONSE_BYTES;
  PushRoot(N);
  DefineNative(RootAt(TempTop - 1), 'fetchCheck', Fetch_Check, 1);
  DefineNative(RootAt(TempTop - 1), 'fetchStart', Fetch_Start, 5);
  DefineNative(RootAt(TempTop - 1), 'fetchCancel', Fetch_Cancel, 1);
  DefineNative(RootAt(TempTop - 1), 'fetchRegister', Fetch_Register, 3);
  DefineHostFetchNatives(TempTop - 1, First);
  PopRoots(1);
end;

{ ---------------- settling ---------------- }

function FetchPendingSince(Mark: Integer): Boolean;
var I: Integer;
begin
  for I := 0 to PendingCount - 1 do
    if (Pendings[I].Id >= Mark) and not Pendings[I].Cancelled then Exit(True);
  Result := False;
end;

function FetchPending: Boolean;
begin
  Result := FetchPendingSince(0);
end;

function FetchWaitsOutside(Since: Integer): Boolean;
var I, Inside: Integer; Queued: Boolean;
begin
  Inside := 0;
  Queued := False;
  for I := 0 to PendingCount - 1 do
    if Pendings[I].Inside then Inc(Inside)
    else if (Pendings[I].Id >= Since) and not Pendings[I].Cancelled then
    begin
      if Started(Pendings[I]) then Exit(True);
      Queued := True;
    end;
  { a request that has not started waits for the handler's own when those hold every slot }
  Result := Queued and (Inside < MAX_FETCH_WORKERS);
end;

function FetchWaitsInside: Boolean;
var I: Integer;
begin
  for I := 0 to PendingCount - 1 do
    if Pendings[I].Inside then Exit(True);
  Result := HostFetchDue;
end;

function FetchTaskPending: Boolean;
begin
  Result := IsObject(FetchTasks) and (ArrayLen(ObjOf(FetchTasks)) > 0);
end;

{ calls the settle function with A, passed from root slots, which a collection inside the call updates (A's values
  are rooted by the caller until then) }
function Settle(const A: array of TValue): Boolean;
var I, Base: Integer; R: TValue;
begin
  if not IsCallable(SettleFn) then Exit(True);
  Base := TempTop;
  for I := 0 to High(A) do PushRoot(A[I]);
  ReserveJobRoom;
  Result := CallValue(SettleFn, VUndefined, @TempRoots[Base], Length(A), R);
  PopRoots(TempTop - Base);
end;

{ the task T is the queue's first again }
procedure TaskAgain(T: TValue);
var E: PValueArray;
begin
  PushRoot(T);
  DefineElemRaw(FetchTasks, ArrayLen(ObjOf(FetchTasks)), VUndefined);
  E := ObjOf(FetchTasks)^.Elements;
  Move(E^.Data[0], E^.Data[1], (E^.Len - 1) * SizeOf(TValue));
  DefineElemRaw(FetchTasks, 0, RootAt(TempTop - 1));
  PopRoots(1);
  Dec(FetchTasksGone);
end;

function RunFetchTask: Boolean;
var E: PValueArray; T, R: TValue; Root: Integer;
begin
  Result := True;
  if not FetchTaskPending then Exit;
  { taken off the queue before any script runs, so the count of the tasks gone holds whatever ends the call (a
    test's deadline: DiscardFetchTasksFrom) }
  E := ObjOf(FetchTasks)^.Elements;
  T := E^.Data[0];
  Move(E^.Data[1], E^.Data[0], (E^.Len - 1) * SizeOf(TValue));
  ArraySetLength(ObjOf(FetchTasks), E^.Len - 1);
  Inc(FetchTasksGone);
  if not IsCallable(T) then Exit;
  PushRoot(T);
  Root := TempTop - 1;
  try
    Result := CallValue(RootAt(Root), VUndefined, nil, 0, R);
  except
    { refused memory for the response, the promise waits for it still }
    on EOutOfMemory do
    begin
      TaskAgain(RootAt(Root));
      raise;
    end;
  end;
  PopRoots(1);
end;

{ the host of a denied scope (HTTPDestinationScope): without its port, an IPv6 literal without its brackets }
function ScopeHost(const AScope: string): string;
var S: string; I: Integer;
begin
  S := AScope;
  I := Pos(' ', S);
  if I > 0 then S := TrimLeft(Copy(S, I + 1, MaxInt));
  if (S <> '') and (S[1] = '[') then
  begin
    I := Pos(']', S);
    if I > 0 then Exit(Copy(S, 2, I - 2));
    Exit(S);
  end;
  I := Pos(':', S);
  if I > 0 then Result := Copy(S, 1, I - 1) else Result := S;
end;

{ a finished request's answer for the script (a worker's or the transport's), with the hop decisions it made audited
  at its fetch() call }
function SettleAnswer(AOk: Boolean; const AResponse: THTTPResponse; const AError, AScope: string;
  const AHops: array of THop; const P: TPendingFetch): Boolean;
var I, Base: Integer; B: PObj; HasBody: Boolean; Len, Need, Report: Int64; E, Pair: TValue; URL: string;
begin
  for I := 0 to High(AHops) do
  begin
    SetAuditSite(P.Site, P.Line, P.Column);
    try
      if not AuditDecision(akNetFetch, AHops[I].Allowed, AHops[I].Host, AHops[I].Reason) then Exit(False);
    finally
      ClearAuditSite;
    end;
  end;
  Base := TempTop;
  try
    if not AOk then
    begin
      if AScope <> '' then
      begin
        { a PermissionDenied that does not fit rejects the fetch with the limit's RangeError, as any other error }
        if not NewPermissionDenied('net', AScope, '', E) then
        begin
          E := Pending;
          Pending := VUndefined;
        end;
      end
      else
        E := MakeError(TypeErrorProto, AError);
      PushRoot(E);
      Exit(Settle([MkInt(P.Id), MkInt(1), RootAt(TempTop - 1)]));
    end;
    { a HEAD response, and a 204, 205 or 304, has no body; the body's bytes count against the memory limit }
    HasBody := (P.Method <> 'HEAD') and not IsNullBodyStatus(AResponse.StatusCode);
    Len := Length(AResponse.Body);
    URL := AResponse.FinalURL;
    if URL = '' then URL := P.URL;
    { the URL, the status text and the headers are reserved with or without a body: the URL is as long as the script
      made it }
    Need := ValueArrayBytes(Length(AResponse.Headers)) + ObjectCellBytes +
      StringBytes(Length(AResponse.StatusText)) + StringBytes(Length(URL));
    for I := 0 to High(AResponse.Headers) do
      Inc(Need, ValueArrayBytes(2) + ObjectCellBytes +
        StringBytes(Length(AResponse.Headers[I].Name)) + StringBytes(Length(AResponse.Headers[I].Value)));
    if HasBody then
    begin
      RootShapeFor(RealmArrayBufferProto);
      Inc(Need, BufferBytes(Len));
      Report := Len;
    end
    else
      Report := Need;
    if not HeapReserve(Need, Report) then
    begin
      { a refusal the script gets, as the promise's rejection: it counts toward the run's end (ADR 0210) }
      NoteReserveRefusal;
      PushRoot(MakeError(RangeErrorProto,
        'Allocation failed: GC heap size exceeds the configured memory limit'));
      { the suggestion every early refusal carries (ThrowMemoryLimit's) }
      RefusalError(RootAt(TempTop - 1), SSuggestMemoryLimitExceeded);
      Exit(Settle([MkInt(P.Id), MkInt(1), RootAt(TempTop - 1)]));
    end;
    PushRoot(MkPtr(NewArray(0, Length(AResponse.Headers))));
    for I := 0 to High(AResponse.Headers) do
    begin
      PushRoot(MkPtr(NewArray(0, 2)));
      PushRoot(StrFromUnicode(AResponse.Headers[I].Name));
      DefineElemRaw(RootAt(TempTop - 2), 0, RootAt(TempTop - 1));
      PopRoots(1);
      PushRoot(StrFromUnicode(AResponse.Headers[I].Value));
      DefineElemRaw(RootAt(TempTop - 2), 1, RootAt(TempTop - 1));
      PopRoots(1);
      Pair := RootAt(TempTop - 1);
      DefineElemRaw(RootAt(TempTop - 2), I, Pair);
      PopRoots(1);
    end;
    if HasBody then
    begin
      // the realm's intrinsic prototype, never what a script assigned to the global (this buffer is the one
      // arrayBuffer() hands over), read without running a getter
      B := NewArrayBuffer(Len, RealmArrayBufferProto);
      if Len > 0 then Move(AResponse.Body[0], BufferData(B)^, Len);
      PushRoot(MkPtr(B));
    end
    else
      PushRoot(VNull);
    { every value rooted before the next allocation: a collection inside StrFromUnicode moves what it reaches, so
      the arguments are read from the root slots only after the last of them is made }
    PushRoot(StrFromUnicode(AResponse.StatusText));
    PushRoot(StrFromUnicode(URL));
    Result := Settle([MkInt(P.Id), MkInt(0), MkInt(AResponse.StatusCode), RootAt(TempTop - 2),
      RootAt(TempTop - 4), RootAt(TempTop - 3), RootAt(TempTop - 1), MkBool(AResponse.Redirected)]);
  finally
    PopRoots(TempTop - Base);
  end;
end;

{ whether a request's signal deadline passed and its signal is still to be observed }
function AnyDue(Now_: QWord): Boolean;
var I: Integer;
begin
  for I := 0 to PendingCount - 1 do
    if (Pendings[I].Deadline <> 0) and (Pendings[I].Deadline <= Now_) then Exit(True);
  Result := False;
end;

{ the requests whose signal deadline passed, before their signals are observed: each is observed again shortly while
  it is still pending, until its signal aborts it. That covers a signal whose clock is a tick behind, and the requests
  left unobserved when an abort listener the observation ran threw. An abort takes the request out (a waiting one,
  and an exchange), or cancels it and clears its deadline (a worker's) }
procedure ObserveDue(Now_: QWord);
var I: Integer;
begin
  for I := 0 to PendingCount - 1 do
    if (Pendings[I].Deadline <> 0) and (Pendings[I].Deadline <= Now_) then
      Pendings[I].Deadline := Now_ + SIGNAL_RECHECK_MS;
end;

function AnswersThere: Boolean;
begin
  if Owner = nil then Exit(False);
  EnterCriticalSection(Owner.Lock);
  Result := Owner.Done.Count > 0;
  LeaveCriticalSection(Owner.Lock);
end;

function FetchReady(out Due: QWord; Since: Integer): Boolean;
var I: Integer;
begin
  Due := High(QWord);
  if Owner = nil then Exit(False);
  Result := StepRefused or AnswersThere or HostFetchDue or AnyDue(GetTickMilliseconds);
  for I := 0 to PendingCount - 1 do
    if (Pendings[I].Id >= Since) and (Pendings[I].Deadline <> 0) and (Pendings[I].Deadline < Due) then
      Due := Pendings[I].Deadline;
  if not Result and (RunningCount < MAX_FETCH_WORKERS) then
    for I := 0 to PendingCount - 1 do
      if not Started(Pendings[I]) then Exit(True);
end;

function FetchSettleReady: Boolean;
var Passes: Integer;
begin
  { a pump that observes a signal leaves the answers to the next one }
  for Passes := 0 to PendingCount do
  begin
    if not FetchPump(True, GetTickMilliseconds) then Exit(False);
    if not AnswersThere then Break;
  end;
  Result := True;
end;

procedure FetchAlsoWakes(E: PRTLEvent);
begin
  if Owner = nil then Exit;
  EnterCriticalSection(Owner.Lock);
  Owner.AlsoWakes := E;
  LeaveCriticalSection(Owner.Lock);
end;

procedure SetFetchOutlivesCall(On: Boolean);
begin
  OutlivesCall := On;
end;

{ the script is getting the answer of the request at I: nothing of it is waited for or charged any more. The entry stays
  until the promise is settled. Refused memory for that, the request is the script's still, and the next pump fails it }
procedure BeginSettling(I: Integer);
begin
  Charge.Release(Pendings[I].Bytes);
  Pendings[I].Bytes := 0;
  Pendings[I].Deadline := 0;
  Pendings[I].SignalDeadline := 0;
end;

procedure EndSettling(AId: Integer);
var I: Integer;
begin
  I := PendingIndex(AId);
  if I >= 0 then RemovePending(I);
end;

{ the system had no memory for an answer, which ends the run that waits for it. Only once: the answer goes back to the
  list, and the next step of an engine used in steps rejects the fetch with it }
procedure RaiseForAnswer(var ANoMemory: Boolean);
begin
  ANoMemory := False;
  raise EOutOfMemory.Create('Out of memory');
end;

{ fetch() records its request once fetchStart returns. A call that was refused memory between the two gave the script no
  promise, and nobody waits for the request: it is let go of. False when the audit sink could not record it }
function DropUnkept: Boolean;
var I: Integer;
begin
  Result := True;
  if not IsObject(PendingCompletions) then Exit;
  for I := PendingCount - 1 downto 0 do
    if not Pendings[I].Cancelled and not MapHolds(PendingCompletions, MkInt(Pendings[I].Id)) and not CancelRequest(I) then
      Result := False;
end;

procedure FetchStepRefused;
begin
  if Owner = nil then Exit;
  StepRefused := True;
  FailAskedQuestions;
end;

{ what is left of a step that was refused memory: the requests without a promise go, and an abort that it cut reaches the
  requests that it was for. Refused memory too, it is made again }
function MendRefusedStep: Boolean;
begin
  Result := DropUnkept and Settle([MkInt(-1), MkInt(2)]);
  StepRefused := False;
end;

function FetchPump(Block: Boolean; Until_: QWord): Boolean;
var Taken: TList; I, K: Integer; W: TFetchWorker; X: TFetchExchange; P: TPendingFetch; Now_, Earliest: QWord;
  Refused: array of THop;
  Settled: Boolean;
  Slice: Cardinal;
begin
  Result := True;
  if Owner = nil then Exit;
  { the answers wait for the next pump }
  if StepRefused then Exit(MendRefusedStep);
  { a slot a failed pump left free }
  if not StartWaiting then Exit(False);
  { the caller runs the promise callbacks that this queues before it waits for the answers }
  if HostFetchDue then Exit(RunHostFetch(SettleFn));
  if Block then
    while True do
    begin
      if AnswersThere then Break;
      if not FetchPending then Exit;
      { the run's deadline passed (InterruptPending looks at it where no timer thread sets the interrupt): a call into
        script ends the run }
      if InterruptPending then Exit(Settle([MkInt(-1), MkInt(3)]));
      Now_ := GetTickMilliseconds;
      Earliest := 0;
      for I := 0 to PendingCount - 1 do
        if (Pendings[I].Deadline <> 0) and ((Earliest = 0) or (Pendings[I].Deadline < Earliest)) then
          Earliest := Pendings[I].Deadline;
      { a signal's deadline passed: its signal aborts when observed, which rejects and cancels its request. A waiting
        request is observed again shortly, until its signal aborts: it never starts }
      if (Earliest <> 0) and (Earliest <= Now_) then
      begin
        ObserveDue(Now_);
        Exit(Settle([MkInt(-1), MkInt(2)]));
      end;
      { the caller's own deadline (an async wait's timeout): it waits no longer }
      if (Until_ <> 0) and (Until_ <= Now_) then Exit(True);
      Slice := WAIT_SLICE_MS;
      if (Earliest <> 0) and (Earliest - Now_ < Slice) then Slice := Earliest - Now_;
      if (Until_ <> 0) and (Until_ - Now_ < Slice) then Slice := Until_ - Now_;
      WaitForRunEvent(Owner.Wake, Slice);
      RTLEventResetEvent(Owner.Wake);
    end;
  { a signal whose deadline passed is observed before any answer is delivered: its abort rejects the request with the
    signal's reason and cancels it, so an answer that arrived late (a transport can answer at any moment) does not
    fulfil it first. The answers wait for the next pump }
  Now_ := GetTickMilliseconds;
  if AnyDue(Now_) then
  begin
    ObserveDue(Now_);
    Exit(Settle([MkInt(-1), MkInt(2)]));
  end;
  Taken := TList.Create;
  EnterCriticalSection(Owner.Lock);
  try
    try
      for I := 0 to Owner.Done.Count - 1 do Taken.Add(Owner.Done[I]);
    except
      Taken.Free;
      raise;
    end;
    { not Clear, which gives back the room too (Reserve) }
    Owner.Done.Count := 0;
  finally
    LeaveCriticalSection(Owner.Lock);
  end;
  try
    for I := 0 to Taken.Count - 1 do
    begin
      { a settlement runs script (a response's then getter), during which a later request's signal can come due: it
        is observed before that request's answer is delivered, and the answers not yet delivered go back to the list,
        where an abort finds them }
      if I > 0 then
      begin
        Now_ := GetTickMilliseconds;
        if AnyDue(Now_) then
        begin
          ObserveDue(Now_);
          Result := Settle([MkInt(-1), MkInt(2)]);
          Break;
        end;
      end;
      if TObject(Taken[I]) is TFetchExchange then
      begin
        { the transport's answer: the list's reference is released once it settled }
        X := TFetchExchange(Taken[I]);
        K := PendingIndex(X.Id);
        if X.NoMemory and not X.Dropped and (K >= 0) then RaiseForAnswer(X.NoMemory);
        Taken[I] := nil;
        if X.Dropped or (K < 0) then
        begin
          X.ReleaseAnswer;
          X.Drop;
          Continue;
        end;
        P := Pendings[K];
        BeginSettling(K);
        Settled := False;
        try
          try
            if X.Ok and (X.Response.FinalURL <> '') then
              try
                X.Response.FinalURL := NormalizeHTTPRequestURL(X.Response.FinalURL);
              except
                { a final URL the built-in client could not have reported }
                on EHTTPError do
                begin
                  X.Ok := False;
                  X.ErrorMessage := TRANSPORT_INVALID_URL;
                end;
              end;
            { a destination the transport refused is a capability decision, audited at the fetch() call as a refused
              hop is, with the transport's message as its reason (ADR 0237) }
            if not X.Ok and (X.DeniedScope <> '') and not X.RefusedByEngine then
            begin
              SetLength(Refused, 1);
              Refused[0].Allowed := False;
              Refused[0].Host := ScopeHost(X.DeniedScope);
              if X.ErrorMessage <> '' then Refused[0].Reason := X.ErrorMessage
              else Refused[0].Reason := TRANSPORT_REFUSED_DESTINATION;
            end
            else
              Refused := nil;
            Settled := SettleAnswer(X.Ok, X.Response, X.ErrorMessage, X.DeniedScope, Refused, P);
          except
            { the final URL's IDNA met the run's limits: the engine's error is pending }
            on ENativeWorkStopped do ;
            on EOutOfMemory do
            begin
              X.ReleaseAnswer;
              X.Ok := False;
              X.ErrorMessage := REQUEST_WITHOUT_ANSWER;
              Taken[I] := X;
              raise;
            end;
          end;
          Result := Settled;
        finally
          { the script did not get it (the run's interrupt, or script failed): the entry is gone, so the run's discard
            cannot cancel it, and a recording host must still see it was not delivered }
          if Taken[I] = nil then
          begin
            EndSettling(P.Id);
            if not Settled then X.Cancel;
            X.ReleaseAnswer;
            X.Drop;
          end;
        end;
        if not Result then Break;
        Continue;
      end;
      W := TFetchWorker(Taken[I]);
      K := PendingIndex(W.Id);
      if W.NoMemory and not W.Cancelled and (K >= 0) then RaiseForAnswer(W.NoMemory);
      Taken[I] := nil;
      JoinThread(W);
      if W.Cancelled or (K < 0) then
      begin
        { a cancelled request's worker finished: the hop decisions it made follow the abandoned event its abort
          recorded, attributed to the same fetch() call, and its slot frees now }
        try
          if K >= 0 then
          begin
            P := Pendings[K];
            RemovePending(K);
            Result := AuditCancelledHops(W, P);
          end;
        finally
          W.Free;
        end;
        if not Result then Break;
        Continue;
      end;
      P := Pendings[K];
      BeginSettling(K);
      try
        try
          Result := SettleAnswer(W.Ok, W.Response, W.ErrorMessage, W.DeniedScope, W.Hops, P);
        except
          on EOutOfMemory do
          begin
            W.Ok := False;
            W.Response := Default(THTTPResponse);
            W.ErrorMessage := REQUEST_WITHOUT_ANSWER;
            W.DeniedScope := '';
            W.Hops := nil;
            Taken[I] := W;
            raise;
          end;
        end;
      finally
        if Taken[I] = nil then
        begin
          EndSettling(P.Id);
          W.Free;
        end;
      end;
      if not Result then Break;
    end;
  finally
    { what a failed settle left goes back for the next pump: those requests are still the script's, and their
      entries still name their workers }
    EnterCriticalSection(Owner.Lock);
    try
      for I := Taken.Count - 1 downto 0 do
        if Taken[I] <> nil then
          { an answer whose request an abort dropped while the batch was out (a getter a settlement ran) is not put
            back: its copy and the list's reference go now }
          if (TObject(Taken[I]) is TFetchExchange) and TFetchExchange(Taken[I]).Dropped then
          begin
            TFetchExchange(Taken[I]).ReleaseAnswer;
            TFetchExchange(Taken[I]).Drop;
          end
          else
            Owner.Done.Insert(0, Taken[I]);
    finally
      LeaveCriticalSection(Owner.Lock);
    end;
    Taken.Free;
  end;
  { the slots that freed go to the requests waiting for one, unless the run failed: its abort discards them }
  if Result then Result := StartWaiting;
end;

procedure FetchDone;
var I: Integer; W: TFetchWorker; X: TFetchExchange;
begin
  SettleFn := VUndefined;
  PendingCompletions := VUndefined;
  FetchTasks := VUndefined;
  { the transport goes with its engine: a pooled thread's next engine installs its own }
  Transport := nil;
  HostFetchDone;
  OutlivesCall := False;
  StepRefused := False;
  { so does a URL fetchCheck kept for a fetch() that never started }
  CheckedURL := '';
  CheckedNormalizedURL := '';
  if Owner = nil then Exit;
  EnterCriticalSection(Owner.Lock);
  try
    { nothing is listed from here on }
    Owner.Detached := True;
    for I := 0 to PendingCount - 1 do
      if Pendings[I].Worker <> nil then
      begin
        Pendings[I].Worker.Cancel;
        if Owner.Done.IndexOf(Pendings[I].Worker) < 0 then
        begin
          EnterCriticalSection(LeftLock);
          Inc(LeftRunning);
          LeaveCriticalSection(LeftLock);
        end;
      end
      else if Pendings[I].Exchange <> nil then Pendings[I].Exchange.Cancel;
  finally
    LeaveCriticalSection(Owner.Lock);
  end;
  if Owner.Connections <> nil then Owner.Connections.Close;
  { the finished workers, and the references of the finished list and of the entries to their exchanges, outside the
    lock: an exchange's end releases the owner }
  for I := 0 to Owner.Done.Count - 1 do
    if TObject(Owner.Done[I]) is TFetchExchange then
    begin
      X := TFetchExchange(Owner.Done[I]);
      X.ReleaseAnswer;
      X.Drop;
    end
    else
    begin
      W := TFetchWorker(Owner.Done[I]);
      JoinThread(W);
      W.Free;
    end;
  Owner.Done.Count := 0;
  for I := 0 to PendingCount - 1 do
    if Pendings[I].Exchange <> nil then Pendings[I].Exchange.Drop;
  Pendings := nil;
  PendingCount := 0;
  Charge.Clear;
  Owner.Release;
  Owner := nil;
end;

{ the managed threadvars of this unit, released when the thread ends (Goccia.ThreadCleanupRegistry): FPC does not
  finalize a threadvar, and every engine thread leaves its strings, arrays and objects behind otherwise }
procedure GocciaFetchThreadvarCleanup;
begin
  Caps := Default(TGocciaCapabilities);
  Transport := nil;
  Pendings := nil;
  PendingCount := 0;
  CheckedURL := '';
  CheckedNormalizedURL := '';
end;

initialization
  {$I Goccia.Fetch.ThreadState.inc}
  RegisterThreadvarCleanup(@GocciaFetchThreadvarCleanup);
  InitCriticalSection(LeftLock);
finalization
  { a program that ends with one running leaves it its lock }
  if LeftRunning = 0 then DoneCriticalSection(LeftLock);
end.
