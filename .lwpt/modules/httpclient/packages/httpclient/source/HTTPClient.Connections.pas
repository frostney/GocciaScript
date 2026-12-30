unit HTTPClient.Connections;

{ The connections that THTTPRequestOptions.Connections keeps for later requests
  to the same origin: idle HTTP/1.1 ones, which one request uses at a time, and
  HTTP/2 ones, which requests share. }

{$I Shared.inc}

interface

uses
  {$IFNDEF HTTPCLIENT_NO_SOCKETS}
  SyncObjs,

  HTTPClient.Connection,
  HTTPClient.Hop,
  HTTPClient.HTTP2Connection,
  HTTPClient.Limits,
  {$ENDIF}
  HTTPClient.Types;

const
  { A connection that was idle for longer than this is not used. Many servers
    close theirs sooner, which a request finds out before it takes one. }
  IDLE_CONNECTION_LIMIT_SECONDS = 60;
  { The idle connections a pool keeps at most, the most recent ones, of each
    of the two kinds. }
  IDLE_CONNECTIONS_MAXIMUM = 16;
  { The origins a pool remembers at most, the most recent ones. }
  ORIGINS_MAXIMUM = 256;

type
  {$IFDEF HTTPCLIENT_NO_SOCKETS}
  { A build without sockets has no connection to keep. }
  THTTPConnectionPool = class(THTTPConnections)
  public
    procedure Close; override;
  end;
  {$ELSE}
  THTTPIdleConnection = record
    Origin: string;
    Connection: THTTPConnection;
    { MonotonicNanoseconds. }
    IdleSince: Int64;
  end;

  THTTPSharedConnection = record
    Origin: string;
    Connection: THTTP2Connection;
  end;

  { What a pool knows of an https origin. }
  THTTPOriginState = record
    Origin: string;
    { Its last new connection did not choose HTTP/2. }
    HasOwnConnections: Boolean;
    { A request opens a connection to it, and others wait to share it. }
    IsOpening: Boolean;
    { How many connections to it were ever offered to share. }
    OfferedCount: Integer;
    { The requests at once that its server last said it allows, or 0. The next
      connection starts with it, because a server refuses what is sent beyond
      it before its settings arrive. }
    StreamsMaximum: Int64;
  end;

  { A request that waits for another one to open a connection. }
  THTTPOriginWaiter = record
    Origin: string;
    Event: TEvent;
  end;

  { An origin is a name for what connections may stand in for each other. }
  THTTPConnectionPool = class(THTTPHopConnections)
  private
    FLock: TRTLCriticalSection;
    { From the one idle the longest to the one idle the shortest. }
    FIdle: array of THTTPIdleConnection;
    { The pool holds a reference to each. }
    FShared: array of THTTPSharedConnection;
    { From the one asked for the longest ago to the last one. }
    FOrigins: array of THTTPOriginState;
    FWaiters: array of THTTPOriginWaiter;
    FIsClosed: Boolean;
    {$IFDEF HTTPCLIENT_TESTING}
    FWaitCount: Integer;
    {$ENDIF}
    function TakeFirstExpired: THTTPConnection;
    function TakeExpiredShared: THTTP2Connection;
    procedure CloseExpired;
    function OriginIndex(const AOrigin: string): Integer;
    function OfferedCount(const AOrigin: string): Integer;
    procedure KeepStreamsMaximum(const AShared: THTTPSharedConnection);
    function UseShared(const AOrigin: string): THTTP2Connection;
    procedure RemoveShared(const AConnection: THTTP2Connection);
    procedure RemoveWaiter(const AEvent: TEvent);
  public
    constructor Create;
    { No request may use the pool any more. }
    destructor Destroy; override;
    function Perform(const AHop: THTTPRequestHop): THTTPResponse; override;

    { An idle connection to AOrigin that can take a request, or nil. It is the
      caller's until Give. }
    function Take(const AOrigin: string): THTTPConnection;
    { Keeps AConnection, whose last response ended cleanly. }
    procedure Give(const AOrigin: string; const AConnection: THTTPConnection);

    { A use of an HTTP/2 connection to AOrigin (https), or nil: the caller
      needs a connection of its own. While another request opens the first
      connection to AOrigin, this waits for it, to share it, until the caller's
      limits end. When AIsOpener, others wait for the caller in turn, until it
      calls Opened. }
    function Share(const AOrigin: string; const ALimits: THTTPRequestLimits;
      out AIsOpener: Boolean): THTTP2Connection;
    { Offers AConnection to later requests. }
    procedure Offer(const AOrigin: string;
      const AConnection: THTTP2Connection);
    { Ends a use of AConnection. }
    procedure EndUse(const AConnection: THTTP2Connection);
    { The opener's connection was offered; or it is not one to share, when
      AHasOwnConnections; or neither, as it could not be opened. }
    procedure Opened(const AOrigin: string;
      const AHasOwnConnections: Boolean);
    procedure Close; override;

    {$IFDEF HTTPCLIENT_TESTING}
    { Test-only: every idle connection was idle for ASeconds longer. }
    procedure AgeIdleConnections(const ASeconds: Integer);
    { Test-only: how many requests ever waited for another one to open a
      connection. }
    function WaitCount: Integer;
    {$ENDIF}
  end;
  {$ENDIF}

implementation

{$IFDEF HTTPCLIENT_NO_SOCKETS}
procedure THTTPConnectionPool.Close;
begin
end;
{$ELSE}
uses
  SysUtils,

  HTTPClient.Clock,
  HTTPClient.HTTP2Session,
  HTTPClient.ResponseReader,
  TransportSecurity;

const
  HTTP1_PROTOCOL_IDENTIFIER = 'http/1.1';
  { How often a request that servers refuse without acting on it is sent
    again. }
  REFUSED_RETRIES_MAXIMUM = 5;

type
  { One hop over a pool's connections. }
  THTTPPooledHop = class
  private
    FPool: THTTPConnectionPool;
    FHop: THTTPRequestHop;
    FOrigin: string;
    { The connection the hop has for itself, or its use of a shared one. }
    FConnection: THTTPConnection;
    FShared: THTTP2Connection;
    FIsReused: Boolean;
    { Others wait for this request to open a connection to FOrigin. }
    FIsOpener: Boolean;
    { How often the hop was made again. }
    FRetries: Integer;
    { It was sent on a shared connection that ended without a response. }
    FHasLost: Boolean;
    function OffersHTTP2: Boolean;
    function MayBeRepeated: Boolean;
    procedure EndOpening(const AHasOwnConnections: Boolean);
    procedure EndSharedUse;
    procedure Choose;
    procedure Open;
    function TryShared(out AResponse: THTTPResponse): Boolean;
    function TryAlone(out AResponse: THTTPResponse): Boolean;
  public
    constructor Create(const APool: THTTPConnectionPool;
      const AHop: THTTPRequestHop);
    destructor Destroy; override;
    function Perform: THTTPResponse;
  end;

function IsIdleTooLong(const AIdleSince: Int64): Boolean;
const
  LIMIT_NANOSECONDS = Int64(IDLE_CONNECTION_LIMIT_SECONDS) * 1000000000;
begin
  Result := (AIdleSince <> 0) and
    (MonotonicNanoseconds - AIdleSince > LIMIT_NANOSECONDS);
end;

{ THTTPPooledHop }

constructor THTTPPooledHop.Create(const APool: THTTPConnectionPool;
  const AHop: THTTPRequestHop);
begin
  inherited Create;
  FPool := APool;
  FHop := AHop;
  { An HTTP/2 connection has one limit for the headers of every response, so
    only requests with the same one share it. }
  FOrigin := LowerCase(Format('%s://%s:%d %d', [AHop.Destination.Scheme,
    AHop.Destination.Host, AHop.Destination.Port,
    AHop.Options.MaxResponseHeaderBytes]));
end;

destructor THTTPPooledHop.Destroy;
begin
  EndSharedUse;
  EndOpening(False);
  FConnection.Free;
  inherited;
end;

function THTTPPooledHop.OffersHTTP2: Boolean;
begin
  Result := (FHop.Destination.Scheme = 'https') and
    TransportSecurityOffersProtocols;
end;

{ The methods that ask and change nothing (RFC 9110 section 9.2.1). }
function THTTPPooledHop.MayBeRepeated: Boolean;
begin
  Result := IsReadOnlyHTTPMethod(FHop.Method) or (FHop.Method = 'OPTIONS');
end;

{ Tells the requests that wait for this one to open a connection. }
procedure THTTPPooledHop.EndOpening(const AHasOwnConnections: Boolean);
begin
  if not FIsOpener then
    Exit;
  FIsOpener := False;
  FPool.Opened(FOrigin, AHasOwnConnections);
end;

procedure THTTPPooledHop.EndSharedUse;
var
  Used: THTTP2Connection;
begin
  if not Assigned(FShared) then
    Exit;
  Used := FShared;
  FShared := nil;
  FPool.EndUse(Used);
end;

{ Finds a connection to share, or an idle one to take, if there is one.
  Another request opened it, maybe to an address this one's policy refuses:
  the lookup that follows then finds those it permits. }
procedure THTTPPooledHop.Choose;
begin
  FIsReused := False;
  if OffersHTTP2 then
  begin
    FShared := FPool.Share(FOrigin, FHop.Limits, FIsOpener);
    { It may have waited. }
    FHop.Limits.Check;
    if Assigned(FShared) and not FHop.PermitsAddress(FShared.Address) then
      EndSharedUse;
  end;
  { An HTTP/1.1 connection may turn out to be closed, and a request that
    changes something is never sent twice. }
  if not Assigned(FShared) and (FRetries = 0) and MayBeRepeated then
  begin
    FConnection := FPool.Take(FOrigin);
    if Assigned(FConnection) then
      if FHop.PermitsAddress(FConnection.Address) then
        EndOpening(True)
      else
        FreeAndNil(FConnection);
  end;
  FIsReused := Assigned(FShared) or Assigned(FConnection);
  if Assigned(FShared) then
    FHop.Recorder.SetConnection(FShared.Address.Text, True)
  else if Assigned(FConnection) then
    FHop.Recorder.SetConnection(FConnection.Address.Text, True);
end;

{ Opens a connection, which is shared from now on when the server chose HTTP/2
  for it. }
procedure THTTPPooledHop.Open;
var
  Opened: THTTPConnection;
  Protocols: TStringArray;
begin
  Protocols := nil;
  if OffersHTTP2 then
    Protocols := TStringArray.Create(HTTP2_PROTOCOL_IDENTIFIER,
      HTTP1_PROTOCOL_IDENTIFIER);
  FConnection := FHop.OpenConnection(Protocols);
  if FConnection.Protocol <> HTTP2_PROTOCOL_IDENTIFIER then
  begin
    EndOpening(True);
    Exit;
  end;
  Opened := FConnection;
  FConnection := nil;
  FShared := THTTP2Connection.Create(Opened,
    FHop.Options.MaxResponseHeaderBytes);
  FPool.Offer(FOrigin, FShared);
  EndOpening(False);
end;

{ Performs the hop on FShared. False when it is to be made again: the server
  did nothing with the request, or a connection that had answered earlier
  requests ended before it answered this one, which may be repeated. }
function THTTPPooledHop.TryShared(out AResponse: THTTPResponse): Boolean;
var
  Answer: THTTP2Response;
  Request: THTTP2Request;
  Started: Int64;
begin
  Request.Method := FHop.Method;
  Request.Scheme := FHop.Destination.Scheme;
  Request.Authority := HTTPDestinationScope(FHop.Destination);
  Request.Path := FHop.Target;
  Request.Headers := FHop.Headers;
  Request.Body := FHop.Body;
  Request.MaximumResponseBytes := Integer(FHop.Options.MaxResponseBodyBytes);
  Started := MonotonicNanoseconds;
  Answer := FShared.Perform(Request, FHop.Options.RedirectMode = hrmError,
    FHop.Limits);
  FHop.Recorder.SetSharedSteps(Started, Answer.SentNanoseconds,
    Answer.AnsweredNanoseconds, Answer.FinishedNanoseconds);
  EndSharedUse;

  FHop.Recorder.SetRequest(Answer.RequestHeaders, Answer.RequestHeaderBytes,
    Length(FHop.Body));
  AResponse := Default(THTTPResponse);
  AResponse.StatusCode := Answer.StatusCode;
  AResponse.Headers := Answer.Headers;
  AResponse.Body := Answer.Body;
  if Answer.StatusCode <> 0 then
    FHop.Recorder.SetResponse('HTTP/2', AResponse, Answer.HeaderBytes);
  Result := Answer.Outcome = hoAnswered;
  if Result then
  begin
    FHop.Recorder.EndHop(Length(AResponse.Body));
    Exit;
  end;

  FHop.Limits.Check;
  if Answer.IsTooLarge then
    raise EHTTPResponseTooLarge.CreateForLimit(
      FHop.Options.MaxResponseBodyBytes);
  if not (((Answer.Outcome = hoRefused) and
      (FRetries < REFUSED_RETRIES_MAXIMUM)) or
     ((Answer.Outcome = hoLost) and Answer.FollowedAnother and
      not FHasLost and MayBeRepeated)) then
    raise EHTTPError.Create(Answer.Error);
  FHasLost := FHasLost or (Answer.Outcome = hoLost);
end;

{ Performs the hop on FConnection. False when that was a reused connection the
  server had closed. }
function THTTPPooledHop.TryAlone(out AResponse: THTTPResponse): Boolean;
var
  IsReusable: Boolean;
  Used: THTTPConnection;
begin
  try
    AResponse := FHop.PerformOn(FConnection, FIsReused, IsReusable);
  except
    on EHTTPNoResponse do
    begin
      FreeAndNil(FConnection);
      Exit(False);
    end;
  end;
  Used := FConnection;
  FConnection := nil;
  if IsReusable then
    FPool.Give(FOrigin, Used)
  else
    Used.Free;
  Result := True;
end;

function THTTPPooledHop.Perform: THTTPResponse;
var
  IsAnswered: Boolean;
begin
  repeat
    Choose;
    if not FIsReused then
      Open;
    if Assigned(FShared) then
      IsAnswered := TryShared(Result)
    else
      IsAnswered := TryAlone(Result);
    if IsAnswered then
      Exit;
    Inc(FRetries);
    FHop.Recorder.RestartHop;
    FHop.Limits.Check;
  until False;
end;

{ THTTPConnectionPool }

constructor THTTPConnectionPool.Create;
begin
  inherited Create;
  InitCriticalSection(FLock);
end;

destructor THTTPConnectionPool.Destroy;
begin
  Close;
  DoneCriticalSection(FLock);
  inherited;
end;

function THTTPConnectionPool.Perform(
  const AHop: THTTPRequestHop): THTTPResponse;
var
  PooledHop: THTTPPooledHop;
begin
  { Whatever it asks for: no thread does this. }
  CloseExpired;
  PooledHop := THTTPPooledHop.Create(Self, AHop);
  try
    Result := PooledHop.Perform;
  finally
    PooledHop.Free;
  end;
end;

{ nil when no connection of FIdle was idle for too long. }
function THTTPConnectionPool.TakeFirstExpired: THTTPConnection;
begin
  Result := nil;
  EnterCriticalSection(FLock);
  try
    if (Length(FIdle) > 0) and IsIdleTooLong(FIdle[0].IdleSince) then
    begin
      Result := FIdle[0].Connection;
      Delete(FIdle, 0, 1);
    end;
  finally
    LeaveCriticalSection(FLock);
  end;
end;

{ The same for FShared. The caller releases the result. }
function THTTPConnectionPool.TakeExpiredShared: THTTP2Connection;
var
  Index: Integer;
begin
  Result := nil;
  EnterCriticalSection(FLock);
  try
    for Index := 0 to High(FShared) do
      if IsIdleTooLong(FShared[Index].Connection.IdleSinceNanoseconds) then
      begin
        Result := FShared[Index].Connection;
        Delete(FShared, Index, 1);
        Exit;
      end;
  finally
    LeaveCriticalSection(FLock);
  end;
end;

{ Closes them after leaving the lock. }
procedure THTTPConnectionPool.CloseExpired;
var
  Expired: THTTPConnection;
  ExpiredShared: THTTP2Connection;
begin
  repeat
    Expired := TakeFirstExpired;
    Expired.Free;
  until not Assigned(Expired);
  repeat
    ExpiredShared := TakeExpiredShared;
    if Assigned(ExpiredShared) then
      ExpiredShared.Release;
  until not Assigned(ExpiredShared);
end;

function THTTPConnectionPool.Take(const AOrigin: string): THTTPConnection;
var
  Index: Integer;
begin
  CloseExpired;
  repeat
    Result := nil;
    EnterCriticalSection(FLock);
    try
      for Index := High(FIdle) downto 0 do
        if FIdle[Index].Origin = AOrigin then
        begin
          Result := FIdle[Index].Connection;
          Delete(FIdle, Index, 1);
          Break;
        end;
    finally
      LeaveCriticalSection(FLock);
    end;
    if not Assigned(Result) or Result.IsQuiet then
      Exit;
    Result.Free;
  until False;
end;

procedure THTTPConnectionPool.Give(const AOrigin: string;
  const AConnection: THTTPConnection);
var
  Idle: THTTPIdleConnection;
  Unusable: THTTPConnection;
begin
  CloseExpired;
  Idle.Origin := AOrigin;
  Idle.Connection := AConnection;
  Idle.IdleSince := MonotonicNanoseconds;
  Unusable := nil;
  EnterCriticalSection(FLock);
  try
    if FIsClosed then
      Unusable := AConnection
    else
    begin
      Insert(Idle, FIdle, Length(FIdle));
      if Length(FIdle) > IDLE_CONNECTIONS_MAXIMUM then
      begin
        Unusable := FIdle[0].Connection;
        Delete(FIdle, 0, 1);
      end;
    end;
  finally
    LeaveCriticalSection(FLock);
  end;
  Unusable.Free;
end;

{ The state of AOrigin, now the last one, made when there is none. It moves
  FOrigins, so its result goes into a variable before FOrigins is used. }
function THTTPConnectionPool.OriginIndex(const AOrigin: string): Integer;
var
  Index: Integer;
  State: THTTPOriginState;
begin
  State := Default(THTTPOriginState);
  State.Origin := AOrigin;
  for Index := High(FOrigins) downto 0 do
    if FOrigins[Index].Origin = AOrigin then
    begin
      State := FOrigins[Index];
      Delete(FOrigins, Index, 1);
      Break;
    end;
  if Length(FOrigins) >= ORIGINS_MAXIMUM then
    Delete(FOrigins, 0, 1);
  Insert(State, FOrigins, Length(FOrigins));
  Result := High(FOrigins);
end;

function THTTPConnectionPool.OfferedCount(const AOrigin: string): Integer;
var
  Index: Integer;
begin
  EnterCriticalSection(FLock);
  try
    Index := OriginIndex(AOrigin);
    Result := FOrigins[Index].OfferedCount;
  finally
    LeaveCriticalSection(FLock);
  end;
end;

procedure THTTPConnectionPool.RemoveShared(
  const AConnection: THTTP2Connection);
var
  Index: Integer;
  IsRemoved: Boolean;
begin
  IsRemoved := False;
  EnterCriticalSection(FLock);
  try
    for Index := High(FShared) downto 0 do
      if FShared[Index].Connection = AConnection then
      begin
        Delete(FShared, Index, 1);
        IsRemoved := True;
      end;
  finally
    LeaveCriticalSection(FLock);
  end;
  { It may close the connection, so never under the lock. }
  if IsRemoved then
    AConnection.Release;
end;

procedure THTTPConnectionPool.KeepStreamsMaximum(
  const AShared: THTTPSharedConnection);
var
  Index: Integer;
  IsSettled: Boolean;
  Maximum: Int64;
begin
  Maximum := AShared.Connection.StreamsMaximum(IsSettled);
  if not IsSettled then
    Exit;
  EnterCriticalSection(FLock);
  try
    Index := OriginIndex(AShared.Origin);
    FOrigins[Index].StreamsMaximum := Maximum;
  finally
    LeaveCriticalSection(FLock);
  end;
end;

function THTTPConnectionPool.UseShared(
  const AOrigin: string): THTTP2Connection;
var
  Candidate: THTTPSharedConnection;
  Candidates: array of THTTPSharedConnection;
begin
  CloseExpired;
  Result := nil;
  EnterCriticalSection(FLock);
  try
    Candidates := Copy(FShared);
    for Candidate in Candidates do
      Candidate.Connection.AddReference;
  finally
    LeaveCriticalSection(FLock);
  end;
  for Candidate in Candidates do
  begin
    if not Assigned(Result) and (Candidate.Origin = AOrigin) then
      case Candidate.Connection.TryUse of
        huGranted:
          begin
            KeepStreamsMaximum(Candidate);
            Result := Candidate.Connection;
          end;
        huFull:
          KeepStreamsMaximum(Candidate);
        huEnding:
          RemoveShared(Candidate.Connection);
      end;
    Candidate.Connection.Release;
  end;
end;

procedure THTTPConnectionPool.RemoveWaiter(const AEvent: TEvent);
var
  Index: Integer;
begin
  EnterCriticalSection(FLock);
  try
    for Index := High(FWaiters) downto 0 do
      if FWaiters[Index].Event = AEvent then
        Delete(FWaiters, Index, 1);
  finally
    LeaveCriticalSection(FLock);
  end;
end;

function THTTPConnectionPool.Share(const AOrigin: string;
  const ALimits: THTTPRequestLimits;
  out AIsOpener: Boolean): THTTP2Connection;
var
  Count, CountAtWait, Index: Integer;
  Waiter: THTTPOriginWaiter;
begin
  AIsOpener := False;
  Waiter.Origin := AOrigin;
  Waiter.Event := nil;
  CountAtWait := 0;
  try
    while True do
    begin
      Count := OfferedCount(AOrigin);
      Result := UseShared(AOrigin);
      if Assigned(Result) then
        Exit;
      EnterCriticalSection(FLock);
      try
        Index := OriginIndex(AOrigin);
        if FIsClosed or FOrigins[Index].HasOwnConnections then
          Exit;
        if FOrigins[Index].OfferedCount <> Count then
          Continue;
        if not FOrigins[Index].IsOpening then
        begin
          { The requests that waited for an opener that failed do not wait for
            each other; those that found its connection taken do. }
          AIsOpener := not Assigned(Waiter.Event) or (Count <> CountAtWait);
          FOrigins[Index].IsOpening := AIsOpener;
          Exit;
        end;
        if not Assigned(Waiter.Event) then
        begin
          Waiter.Event := TEvent.Create(nil, False, False, '');
          Insert(Waiter, FWaiters, Length(FWaiters));
          {$IFDEF HTTPCLIENT_TESTING}
          Inc(FWaitCount);
          {$ENDIF}
        end;
        CountAtWait := Count;
      finally
        LeaveCriticalSection(FLock);
      end;
      Waiter.Event.WaitFor(Cardinal(ALimits.WaitMilliseconds));
      { The caller finds out itself that it goes no further. }
      if ALimits.AreOver then
        Exit;
    end;
  finally
    if Assigned(Waiter.Event) then
    begin
      RemoveWaiter(Waiter.Event);
      Waiter.Event.Free;
    end;
  end;
end;

procedure THTTPConnectionPool.Offer(const AOrigin: string;
  const AConnection: THTTP2Connection);
var
  Index: Integer;
  Shared: THTTPSharedConnection;
begin
  Shared.Origin := AOrigin;
  Shared.Connection := AConnection;
  EnterCriticalSection(FLock);
  try
    if FIsClosed then
      Exit;
    Index := OriginIndex(AOrigin);
    Inc(FOrigins[Index].OfferedCount);
    if FOrigins[Index].StreamsMaximum > 0 then
      AConnection.ExpectStreamsMaximum(FOrigins[Index].StreamsMaximum);
    AConnection.AddReference;
    Insert(Shared, FShared, Length(FShared));
  finally
    LeaveCriticalSection(FLock);
  end;
end;

{ AConnection may be idle now. When that is one too many, the one idle the
  longest is closed. }
procedure THTTPConnectionPool.EndUse(const AConnection: THTTP2Connection);
var
  IdleCount: Integer;
  IdleSince, OldestSince: Int64;
  Oldest: THTTP2Connection;
  Shared: THTTPSharedConnection;
begin
  AConnection.EndUse;
  Oldest := nil;
  EnterCriticalSection(FLock);
  try
    IdleCount := 0;
    OldestSince := High(Int64);
    for Shared in FShared do
    begin
      IdleSince := Shared.Connection.IdleSinceNanoseconds;
      if IdleSince = 0 then
        Continue;
      Inc(IdleCount);
      if IdleSince < OldestSince then
      begin
        Oldest := Shared.Connection;
        OldestSince := IdleSince;
      end;
    end;
    if IdleCount <= IDLE_CONNECTIONS_MAXIMUM then
      Oldest := nil
    else
      Oldest.AddReference;
  finally
    LeaveCriticalSection(FLock);
  end;
  if Assigned(Oldest) then
  begin
    RemoveShared(Oldest);
    Oldest.Release;
  end;
end;

procedure THTTPConnectionPool.Opened(const AOrigin: string;
  const AHasOwnConnections: Boolean);
var
  Index: Integer;
begin
  EnterCriticalSection(FLock);
  try
    Index := OriginIndex(AOrigin);
    FOrigins[Index].IsOpening := False;
    FOrigins[Index].HasOwnConnections := AHasOwnConnections;
    for Index := 0 to High(FWaiters) do
      if FWaiters[Index].Origin = AOrigin then
        FWaiters[Index].Event.SetEvent;
  finally
    LeaveCriticalSection(FLock);
  end;
end;

{$IFDEF HTTPCLIENT_TESTING}
function THTTPConnectionPool.WaitCount: Integer;
begin
  EnterCriticalSection(FLock);
  try
    Result := FWaitCount;
  finally
    LeaveCriticalSection(FLock);
  end;
end;

procedure THTTPConnectionPool.AgeIdleConnections(const ASeconds: Integer);
var
  Index: Integer;
begin
  EnterCriticalSection(FLock);
  try
    for Index := 0 to High(FIdle) do
      Dec(FIdle[Index].IdleSince, Int64(ASeconds) * 1000000000);
    for Index := 0 to High(FShared) do
      FShared[Index].Connection.Age(ASeconds);
  finally
    LeaveCriticalSection(FLock);
  end;
end;
{$ENDIF}

procedure THTTPConnectionPool.Close;
var
  Idle: array of THTTPIdleConnection;
  IdleConnection: THTTPIdleConnection;
  Shared: array of THTTPSharedConnection;
  SharedConnection: THTTPSharedConnection;
begin
  EnterCriticalSection(FLock);
  try
    FIsClosed := True;
    Idle := Copy(FIdle);
    FIdle := nil;
    Shared := Copy(FShared);
    FShared := nil;
  finally
    LeaveCriticalSection(FLock);
  end;
  for IdleConnection in Idle do
    IdleConnection.Connection.Free;
  for SharedConnection in Shared do
    SharedConnection.Connection.Release;
end;
{$ENDIF}

end.
