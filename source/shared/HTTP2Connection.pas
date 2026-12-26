unit HTTP2Connection;

{ An HTTP/2 connection that several requests use at the same time, each on the
  thread that performs it. The connection has no thread of its own: of the
  threads that wait for a response, one waits for the socket and reads for all
  of them, and hands that role on when its own response has arrived. }

{$I Goccia.inc}

interface

{$IFNDEF GOCCIA_NO_SOCKETS}
uses
  SyncObjs,
  SysUtils,

  HTTP2Session,
  HTTPConnection,
  HTTPTypes,
  NetworkCancellation,

  Goccia.CriticalSections;

type
  THTTP2Outcome = (
    { The response arrived whole; or its status did, when it is a redirect the
      request stops at. }
    hoAnswered,
    { The server did nothing with the request: any request may be sent
      again. }
    hoRefused,
    { The connection ended before the response began. }
    hoLost,
    hoFailed);

  THTTP2Response = record
    Outcome: THTTP2Outcome;
    { Why the outcome is not hoAnswered. }
    Error: string;
    { These are as THTTP2Stream has them. }
    RequestHeaders: THTTPHeaders;
    RequestHeaderBytes: Integer;
    StatusCode: Integer;
    Headers: THTTPHeaders;
    HeaderBytes: Integer;
    Body: TBytes;
    SentNanoseconds, AnsweredNanoseconds, FinishedNanoseconds: Int64;
    { The connection had answered another request before this one began. }
    FollowedAnother: Boolean;
  end;

  { A thread that waits for its response. }
  THTTP2Waiter = class
  public
    Stream: THTTP2Stream;
    StopsAtRedirect: Boolean;
    Event: TEvent;
    constructor Create(const AStream: THTTP2Stream;
      const AStopsAtRedirect: Boolean);
    destructor Destroy; override;

    function IsDone: Boolean;
  end;

  THTTP2Use = (
    { The caller has the connection until EndUse. }
    huGranted,
    { As many requests use it as the server allows. }
    huFull,
    { It takes no more requests. }
    huEnding);

  { Counted references: a pool holds one while it offers the connection, and
    each use another. The last Release closes it. }
  THTTP2Connection = class
  private
    FReferenceCount: Integer;
    { Guards everything below. }
    FLock: TGocciaCriticalSection;
    FConnection: THTTPConnection;
    FSession: THTTP2Session;
    FUses: Integer;
    FHasAnswered: Boolean;
    FIdleSinceNanoseconds: Int64;
    FWaiters: array of THTTP2Waiter;
    { A thread waits for the socket, without the lock, and will read. }
    FIsAwaited: Boolean;
    { The bytes being sent. }
    FOutput: TBytes;
    FOutputOffset: Integer;
    { The last write, or read, ended because the socket had no room. }
    FWriteNeedsRoom, FReadNeedsRoom: Boolean;
    FInput: TBytes;
    procedure Lose(const AError: string);
    procedure SendOutput;
    function ReadInput: Boolean;
    procedure WakeWaiters;
    procedure Await(const AWaiter: THTTP2Waiter;
      const AMilliseconds: Integer);
  public
    { Takes over AConnection, whose TLS handshake chose HTTP/2. The caller has
      the first use. }
    constructor Create(const AConnection: THTTPConnection);
    destructor Destroy; override;
    procedure AddReference;
    procedure Release;

    { Reads what arrived since the last use, and asks for another one. }
    function TryUse: THTTP2Use;
    { The requests at once that the server allows: AIsSettled once it has said
      so, and before what an earlier connection to it says about that. }
    function StreamsMaximum(out AIsSettled: Boolean): Int64;
    procedure ExpectStreamsMaximum(const ACount: Int64);
    { Ends a use and releases its reference. }
    procedure EndUse;
    { Performs one request of a use. AStopsAtRedirect: a redirect status is
      the answer, whose body is not waited for. }
    function Perform(const ARequest: THTTP2Request;
      const AStopsAtRedirect: Boolean; const ADeadlineNanoseconds: Int64;
      const ACancellation: TNetworkCancellation): THTTP2Response;

    { When its last use ended, or 0 while it has one. }
    function IdleSinceNanoseconds: Int64;
    function Origin: string;
    function Address: string;
  end;
{$ENDIF}

implementation

{$IFNDEF GOCCIA_NO_SOCKETS}
uses
  TransportSecurity,

  Goccia.TimingUtils;

const
  { As much as one TLS record holds, and how many are read before the output
    they led to is sent. }
  INPUT_BYTES = 16 * 1024;
  READS_BEFORE_SENDING = 16;
  { While the server takes no bytes, this many are kept for it before nothing
    more is read from it: it could ask for an answer to every frame. }
  UNSENT_OUTPUT_MAXIMUM = 1024 * 1024;

  { A thread that waits only to send looks this often whether it has to read,
    because no other one is left to. }
  ROLE_POLL_MILLISECONDS = 50;

  CONNECTION_CLOSED_ERROR = 'the server closed the HTTP/2 connection';
  CONNECTION_STALLED_ERROR = 'the HTTP/2 connection cannot go on';
  NO_STREAM_ERROR = 'the HTTP/2 connection takes no more requests';

{ THTTP2Waiter }

constructor THTTP2Waiter.Create(const AStream: THTTP2Stream;
  const AStopsAtRedirect: Boolean);
begin
  inherited Create;
  Stream := AStream;
  StopsAtRedirect := AStopsAtRedirect;
  Event := TEvent.Create(nil, False, False, '');
end;

destructor THTTP2Waiter.Destroy;
begin
  Event.Free;
  inherited;
end;

function THTTP2Waiter.IsDone: Boolean;
begin
  Result := Stream.IsFinished or
    (StopsAtRedirect and IsRedirectStatus(Stream.StatusCode));
end;

{ THTTP2Connection }

constructor THTTP2Connection.Create(const AConnection: THTTPConnection);
begin
  inherited Create;
  FReferenceCount := 1;
  FUses := 1;
  CriticalSectionInit(FLock);
  FConnection := AConnection;
  { No one request's deadline or cancellation ends it any more. }
  FConnection.Bind(0, nil);
  FSession := THTTP2Session.Create(MAX_HTTP_RESPONSE_HEADER_BYTES);
  SetLength(FInput, INPUT_BYTES);
end;

destructor THTTP2Connection.Destroy;
begin
  FSession.Free;
  CloseIdleConnection(FConnection);
  CriticalSectionDone(FLock);
  inherited;
end;

procedure THTTP2Connection.AddReference;
begin
  AtomicIncrementInt32(FReferenceCount);
end;

procedure THTTP2Connection.Release;
begin
  if AtomicDecrementInt32(FReferenceCount) = 0 then
    Free;
end;

{ The socket is of no more use. Shutting it down ends the wait of the thread
  that reads, when this is another one. }
procedure THTTP2Connection.Lose(const AError: string);
begin
  FOutput := nil;
  FOutputOffset := 0;
  FSession.EndConnection(AError);
  ShutDownHTTPSocket(FConnection.Socket);
  WakeWaiters;
end;

{ Sends what the session has to send, as far as the socket takes it. }
procedure THTTP2Connection.SendOutput;
var
  Count: Integer;
begin
  FWriteNeedsRoom := False;
  try
    repeat
      if FOutputOffset = Length(FOutput) then
      begin
        FOutput := FSession.TakeOutput;
        FOutputOffset := 0;
        if Length(FOutput) = 0 then
          Exit;
      end;
      Count := TransportSecurityWriteNow(FConnection.Transport,
        @FOutput[FOutputOffset], Length(FOutput) - FOutputOffset);
      if Count > 0 then
        Inc(FOutputOffset, Count);
    until Count <= 0;
    FWriteNeedsRoom := Count = TRANSPORT_WANTS_WRITE;
    if Count = 0 then
      Lose(CONNECTION_CLOSED_ERROR);
  except
    on E: ETransportSecurityError do
      Lose(E.Message);
  end;
end;

{ Reads what has arrived, without waiting; False when nothing had. }
function THTTP2Connection.ReadInput: Boolean;
var
  Count, Reads: Integer;
begin
  Result := False;
  Reads := 0;
  FReadNeedsRoom := False;
  try
    while (Reads < READS_BEFORE_SENDING) and (FSession.Error = '') and
      (FSession.OutputLength < UNSENT_OUTPUT_MAXIMUM) do
    begin
      Count := TransportSecurityReadNow(FConnection.Transport, FInput);
      FReadNeedsRoom := Count = TRANSPORT_WANTS_WRITE;
      if Count < 0 then
        Break;
      Result := True;
      if Count = 0 then
        Lose(CONNECTION_CLOSED_ERROR)
      else
        FSession.Receive(FInput, Count);
      Inc(Reads);
    end;
  except
    on E: ETransportSecurityError do
    begin
      Result := True;
      Lose(E.Message);
    end;
  end;
  if Result then
    WakeWaiters;
end;

procedure THTTP2Connection.WakeWaiters;
var
  Waiter: THTTP2Waiter;
begin
  for Waiter in FWaiters do
    if Waiter.IsDone then
      Waiter.Event.SetEvent;
end;

{ Waits, for AMilliseconds (-1: no limit) at most, until there may be something
  for AWaiter's thread to do. }
procedure THTTP2Connection.Await(const AWaiter: THTTP2Waiter;
  const AMilliseconds: Integer);
var
  Descriptors: array[0..0] of TSocketPollDescriptor;
  Milliseconds: Integer;
  WillRead: Boolean;
begin
  if FIsAwaited and not FWriteNeedsRoom then
  begin
    CriticalSectionLeave(FLock);
    try
      AWaiter.Event.WaitFor(Cardinal(AMilliseconds));
    finally
      CriticalSectionEnter(FLock);
    end;
    Exit;
  end;

  WillRead := not FIsAwaited;
  Descriptors[0].fd := FConnection.Socket;
  Descriptors[0].events := 0;
  Descriptors[0].revents := 0;
  if WillRead and (FSession.OutputLength < UNSENT_OUTPUT_MAXIMUM) then
    Descriptors[0].events := SOCKET_POLL_READABLE;
  if FWriteNeedsRoom or FReadNeedsRoom then
    Descriptors[0].events := Descriptors[0].events or SOCKET_POLL_WRITABLE;
  if Descriptors[0].events = 0 then
  begin
    { Its output is full, and TLS wants to read before it writes. }
    Lose(CONNECTION_STALLED_ERROR);
    Exit;
  end;
  Milliseconds := AMilliseconds;
  if WillRead then
    FIsAwaited := True
  else if (Milliseconds < 0) or (Milliseconds > ROLE_POLL_MILLISECONDS) then
    Milliseconds := ROLE_POLL_MILLISECONDS;
  CriticalSectionLeave(FLock);
  try
    PollSockets(Descriptors, 1, Milliseconds);
  finally
    CriticalSectionEnter(FLock);
    if WillRead then
      FIsAwaited := False;
  end;
end;

function THTTP2Connection.TryUse: THTTP2Use;
begin
  CriticalSectionEnter(FLock);
  try
    if not FIsAwaited then
    begin
      ReadInput;
      SendOutput;
    end;
    if FSession.IsEnding then
      Exit(huEnding);
    if FUses >= FSession.StreamsMaximum then
      Exit(huFull);
    Inc(FUses);
    AddReference;
    Result := huGranted;
  finally
    CriticalSectionLeave(FLock);
  end;
end;

function THTTP2Connection.StreamsMaximum(out AIsSettled: Boolean): Int64;
begin
  CriticalSectionEnter(FLock);
  AIsSettled := FSession.HasPeerSettings;
  Result := FSession.StreamsMaximum;
  CriticalSectionLeave(FLock);
end;

procedure THTTP2Connection.ExpectStreamsMaximum(const ACount: Int64);
begin
  CriticalSectionEnter(FLock);
  FSession.ExpectStreamsMaximum(ACount);
  CriticalSectionLeave(FLock);
end;

procedure THTTP2Connection.EndUse;
begin
  CriticalSectionEnter(FLock);
  try
    Dec(FUses);
    if FUses = 0 then
      FIdleSinceNanoseconds := GetNanoseconds;
  finally
    CriticalSectionLeave(FLock);
  end;
  Release;
end;

function THTTP2Connection.Perform(const ARequest: THTTP2Request;
  const AStopsAtRedirect: Boolean; const ADeadlineNanoseconds: Int64;
  const ACancellation: TNetworkCancellation): THTTP2Response;
var
  Stream: THTTP2Stream;
  Waiter: THTTP2Waiter;

  { Why the request ends before its response, or ''. }
  function EndReason: string;
  begin
    Result := '';
    if NetworkCancelled(ACancellation) then
      Result := HTTP_REQUEST_CANCELLED_MESSAGE
    else if DeadlinePassed(ADeadlineNanoseconds) then
      Result := HTTP_REQUEST_TIMED_OUT_MESSAGE;
  end;

  procedure DropWaiter;
  var
    Index: Integer;
  begin
    for Index := High(FWaiters) downto 0 do
      if FWaiters[Index] = Waiter then
        Delete(FWaiters, Index, 1);
    Waiter.Free;
  end;

begin
  Result := Default(THTTP2Response);
  CriticalSectionEnter(FLock);
  try
    if not FSession.CanOpenStream then
    begin
      Result.Outcome := hoRefused;
      Result.Error := NO_STREAM_ERROR;
      Exit;
    end;
    Result.FollowedAnother := FHasAnswered;
    Stream := FSession.OpenStream(ARequest);
    Waiter := THTTP2Waiter.Create(Stream, AStopsAtRedirect);
    try
      Insert(Waiter, FWaiters, Length(FWaiters));
      repeat
        SendOutput;
        if Waiter.IsDone then
          Break;
        Result.Error := EndReason;
        if Result.Error <> '' then
          Break;
        if FIsAwaited or not ReadInput then
          Await(Waiter, Integer(RequestWaitMilliseconds(ADeadlineNanoseconds,
            ACancellation)));
      until Waiter.IsDone;

      Result.RequestHeaders := Stream.RequestHeaders;
      Result.RequestHeaderBytes := Stream.RequestHeaderBytes;
      Result.StatusCode := Stream.StatusCode;
      FHasAnswered := FHasAnswered or (Stream.StatusCode <> 0);
      Result.Headers := Stream.ResponseHeaders;
      Result.HeaderBytes := Stream.ResponseHeaderBytes;
      Result.SentNanoseconds := Stream.SentNanoseconds;
      Result.AnsweredNanoseconds := Stream.AnsweredNanoseconds;
      Result.FinishedNanoseconds := Stream.FinishedNanoseconds;
      if Result.Error = '' then
        Result.Error := Stream.Error;
      if Stream.IsFinished then
        Result.Body := Stream.ResponseBody;
      if Result.Error = '' then
        Result.Outcome := hoAnswered
      else if Stream.IsRefused then
        Result.Outcome := hoRefused
      else if (Stream.AnsweredNanoseconds = 0) and (FSession.Error <> '') then
        Result.Outcome := hoLost
      else
        Result.Outcome := hoFailed;
    finally
      DropWaiter;
      { Tells the server to stop when the response is not whole. }
      FSession.CloseStream(Stream);
      SendOutput;
      { Another thread reads from now on. When one reads already, no waiting
        thread has unsent bytes: only what is read lets more of a request go,
        and the thread that read it waits until they are written. }
      if not FIsAwaited and (Length(FWaiters) > 0) then
        FWaiters[0].Event.SetEvent;
    end;
  finally
    CriticalSectionLeave(FLock);
  end;
end;

function THTTP2Connection.IdleSinceNanoseconds: Int64;
begin
  CriticalSectionEnter(FLock);
  if FUses = 0 then
    Result := FIdleSinceNanoseconds
  else
    Result := 0;
  CriticalSectionLeave(FLock);
end;

function THTTP2Connection.Origin: string;
begin
  Result := FConnection.Origin;
end;

function THTTP2Connection.Address: string;
begin
  Result := FConnection.Address;
end;
{$ENDIF}

end.
