unit HTTPConnections;

{ The pool that keeps the HTTP client's connections for later requests to the
  same origin (THTTPRequestPolicy.Connections): the idle HTTP/1.1 ones, which
  one request uses at a time, and the HTTP/2 ones, which requests share. }

{$I Goccia.inc}

interface

{$IFNDEF GOCCIA_NO_SOCKETS}
uses
  SyncObjs,

  HTTP2Connection,
  HTTPConnection,
  HTTPTypes,
  NetworkCancellation,

  Goccia.CriticalSections;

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

  THTTPConnectionPool = class(THTTPConnections)
  private
    FLock: TGocciaCriticalSection;
    { From the one idle the longest to the one idle the shortest. }
    FIdle: array of THTTPConnection;
    { The pool holds a reference to each. }
    FShared: array of THTTP2Connection;
    { From the one asked for the longest ago to the last one. }
    FOrigins: array of THTTPOriginState;
    FWaiters: array of THTTPOriginWaiter;
    FIsClosed: Boolean;
    function RemoveAt(const AIndex: Integer): THTTPConnection;
    procedure CloseExpired;
    function OriginIndex(const AOrigin: string): Integer;
    function OfferedCount(const AOrigin: string): Integer;
    procedure KeepStreamsMaximum(const AConnection: THTTP2Connection);
    function UseShared(const AOrigin: string): THTTP2Connection;
    procedure RemoveShared(const AConnection: THTTP2Connection);
    procedure AddWaiter(const AOrigin: string; const AEvent: TEvent);
    procedure RemoveWaiter(const AEvent: TEvent);
  public
    constructor Create;
    destructor Destroy; override;

    { An idle connection to AOrigin that can take a request, or nil. It is the
      caller's until Give. }
    function Take(const AOrigin: string): THTTPConnection;
    { Keeps AConnection, whose last response ended cleanly. }
    procedure Give(const AConnection: THTTPConnection);

    { A use of an HTTP/2 connection to AOrigin (https), or nil: the caller
      needs a connection of its own. While another request opens the first
      connection to AOrigin, this waits for it, to share it: until the
      caller's deadline (0: none) or its cancellation. When AIsOpener, others
      wait for the caller in turn, until it calls Opened. }
    function Share(const AOrigin: string; const ADeadlineNanoseconds: Int64;
      const ACancellation: TNetworkCancellation;
      out AIsOpener: Boolean): THTTP2Connection;
    { Offers AConnection to later requests. }
    procedure Offer(const AConnection: THTTP2Connection);
    { Ends a use of AConnection. }
    procedure EndUse(const AConnection: THTTP2Connection);
    { The opener's connection was offered; or it is not one to share, when
      AHasOwnConnections; or neither, as it could not be opened. }
    procedure Opened(const AOrigin: string;
      const AHasOwnConnections: Boolean);
    procedure Close; override;
  end;
{$ENDIF}

implementation

{$IFNDEF GOCCIA_NO_SOCKETS}
uses
  Goccia.TimingUtils;

const
  NANOSECONDS_PER_SECOND = Int64(1000000000);
  IDLE_CONNECTION_LIMIT_NANOSECONDS =
    IDLE_CONNECTION_LIMIT_SECONDS * NANOSECONDS_PER_SECOND;

function IsIdleTooLong(const AIdleSinceNanoseconds: Int64): Boolean;
begin
  Result := (AIdleSinceNanoseconds <> 0) and
    (GetNanoseconds - AIdleSinceNanoseconds >
     IDLE_CONNECTION_LIMIT_NANOSECONDS);
end;

constructor THTTPConnectionPool.Create;
begin
  inherited Create;
  CriticalSectionInit(FLock);
end;

destructor THTTPConnectionPool.Destroy;
begin
  Close;
  CriticalSectionDone(FLock);
  inherited;
end;

function THTTPConnectionPool.RemoveAt(const AIndex: Integer): THTTPConnection;
begin
  Result := FIdle[AIndex];
  Delete(FIdle, AIndex, 1);
end;

{ Closes the connections one request uses at a time that were idle for too
  long. }
procedure THTTPConnectionPool.CloseExpired;
var
  Expired: THTTPConnection;
begin
  repeat
    Expired := nil;
    CriticalSectionEnter(FLock);
    try
      if (Length(FIdle) > 0) and
         IsIdleTooLong(FIdle[0].IdleSinceNanoseconds) then
        Expired := RemoveAt(0);
    finally
      CriticalSectionLeave(FLock);
    end;
    if Assigned(Expired) then
      CloseIdleConnection(Expired);
  until not Assigned(Expired);
end;

function THTTPConnectionPool.Take(const AOrigin: string): THTTPConnection;
var
  Index: Integer;
begin
  CloseExpired;
  repeat
    Result := nil;
    CriticalSectionEnter(FLock);
    try
      for Index := High(FIdle) downto 0 do
        if FIdle[Index].Origin = AOrigin then
        begin
          Result := RemoveAt(Index);
          Break;
        end;
    finally
      CriticalSectionLeave(FLock);
    end;
    if not Assigned(Result) or Result.IsQuiet then
      Exit;
    CloseIdleConnection(Result);
  until False;
end;

procedure THTTPConnectionPool.Give(const AConnection: THTTPConnection);
var
  Unusable: THTTPConnection;
begin
  CloseExpired;
  AConnection.Bind(0, nil);
  AConnection.IdleSinceNanoseconds := GetNanoseconds;
  Unusable := nil;
  CriticalSectionEnter(FLock);
  try
    if FIsClosed then
      Unusable := AConnection
    else
    begin
      Insert(AConnection, FIdle, Length(FIdle));
      if Length(FIdle) > IDLE_CONNECTIONS_MAXIMUM then
        Unusable := RemoveAt(0);
    end;
  finally
    CriticalSectionLeave(FLock);
  end;
  if Assigned(Unusable) then
    CloseIdleConnection(Unusable);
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
  CriticalSectionEnter(FLock);
  try
    Index := OriginIndex(AOrigin);
    Result := FOrigins[Index].OfferedCount;
  finally
    CriticalSectionLeave(FLock);
  end;
end;

procedure THTTPConnectionPool.RemoveShared(
  const AConnection: THTTP2Connection);
var
  Index: Integer;
  IsRemoved: Boolean;
begin
  IsRemoved := False;
  CriticalSectionEnter(FLock);
  try
    for Index := High(FShared) downto 0 do
      if FShared[Index] = AConnection then
      begin
        Delete(FShared, Index, 1);
        IsRemoved := True;
      end;
  finally
    CriticalSectionLeave(FLock);
  end;
  { Closing a connection may take a moment, so never under the lock. }
  if IsRemoved then
    AConnection.Release;
end;

procedure THTTPConnectionPool.KeepStreamsMaximum(
  const AConnection: THTTP2Connection);
var
  Index: Integer;
  IsSettled: Boolean;
  Maximum: Int64;
begin
  Maximum := AConnection.StreamsMaximum(IsSettled);
  if not IsSettled then
    Exit;
  CriticalSectionEnter(FLock);
  try
    Index := OriginIndex(AConnection.Origin);
    FOrigins[Index].StreamsMaximum := Maximum;
  finally
    CriticalSectionLeave(FLock);
  end;
end;

{ Looks at every connection, so an idle one is closed in time also when its
  own origin is asked for no more. }
function THTTPConnectionPool.UseShared(
  const AOrigin: string): THTTP2Connection;
var
  Candidates: array of THTTP2Connection;
  Connection: THTTP2Connection;
begin
  Result := nil;
  CriticalSectionEnter(FLock);
  try
    Candidates := Copy(FShared);
    for Connection in Candidates do
      Connection.AddReference;
  finally
    CriticalSectionLeave(FLock);
  end;
  for Connection in Candidates do
  begin
    if IsIdleTooLong(Connection.IdleSinceNanoseconds) then
      RemoveShared(Connection)
    else if not Assigned(Result) and (Connection.Origin = AOrigin) then
      case Connection.TryUse of
        huGranted:
          begin
            KeepStreamsMaximum(Connection);
            Result := Connection;
          end;
        huFull:
          KeepStreamsMaximum(Connection);
        huEnding:
          RemoveShared(Connection);
      end;
    Connection.Release;
  end;
end;

procedure THTTPConnectionPool.AddWaiter(const AOrigin: string;
  const AEvent: TEvent);
var
  Waiter: THTTPOriginWaiter;
begin
  Waiter.Origin := AOrigin;
  Waiter.Event := AEvent;
  Insert(Waiter, FWaiters, Length(FWaiters));
end;

procedure THTTPConnectionPool.RemoveWaiter(const AEvent: TEvent);
var
  Index: Integer;
begin
  CriticalSectionEnter(FLock);
  try
    for Index := High(FWaiters) downto 0 do
      if FWaiters[Index].Event = AEvent then
        Delete(FWaiters, Index, 1);
  finally
    CriticalSectionLeave(FLock);
  end;
end;

function THTTPConnectionPool.Share(const AOrigin: string;
  const ADeadlineNanoseconds: Int64;
  const ACancellation: TNetworkCancellation;
  out AIsOpener: Boolean): THTTP2Connection;
var
  Event: TEvent;
  Count, CountAtWait, Index: Integer;
begin
  AIsOpener := False;
  Event := nil;
  CountAtWait := 0;
  try
    while True do
    begin
      Count := OfferedCount(AOrigin);
      Result := UseShared(AOrigin);
      if Assigned(Result) then
        Exit;
      CriticalSectionEnter(FLock);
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
          AIsOpener := not Assigned(Event) or (Count <> CountAtWait);
          FOrigins[Index].IsOpening := AIsOpener;
          Exit;
        end;
        if not Assigned(Event) then
        begin
          Event := TEvent.Create(nil, False, False, '');
          AddWaiter(AOrigin, Event);
        end;
        CountAtWait := Count;
      finally
        CriticalSectionLeave(FLock);
      end;
      Event.WaitFor(Cardinal(RequestWaitMilliseconds(ADeadlineNanoseconds,
        ACancellation)));
      { The caller finds out itself that it goes no further. }
      if NetworkCancelled(ACancellation) or
         DeadlinePassed(ADeadlineNanoseconds) then
        Exit;
    end;
  finally
    if Assigned(Event) then
    begin
      RemoveWaiter(Event);
      Event.Free;
    end;
  end;
end;

procedure THTTPConnectionPool.Offer(const AConnection: THTTP2Connection);
var
  Index: Integer;
begin
  CriticalSectionEnter(FLock);
  try
    if FIsClosed then
      Exit;
    Index := OriginIndex(AConnection.Origin);
    Inc(FOrigins[Index].OfferedCount);
    if FOrigins[Index].StreamsMaximum > 0 then
      AConnection.ExpectStreamsMaximum(FOrigins[Index].StreamsMaximum);
    AConnection.AddReference;
    Insert(AConnection, FShared, Length(FShared));
  finally
    CriticalSectionLeave(FLock);
  end;
end;

{ AConnection may be idle now. When that is one too many, the one idle the
  longest is closed. }
procedure THTTPConnectionPool.EndUse(const AConnection: THTTP2Connection);
var
  Connection, Oldest: THTTP2Connection;
  IdleCount: Integer;
  IdleSince, OldestSince: Int64;
begin
  AConnection.EndUse;
  Oldest := nil;
  CriticalSectionEnter(FLock);
  try
    IdleCount := 0;
    OldestSince := High(Int64);
    for Connection in FShared do
    begin
      IdleSince := Connection.IdleSinceNanoseconds;
      if IdleSince = 0 then
        Continue;
      Inc(IdleCount);
      if IdleSince < OldestSince then
      begin
        Oldest := Connection;
        OldestSince := IdleSince;
      end;
    end;
    if IdleCount <= IDLE_CONNECTIONS_MAXIMUM then
      Oldest := nil
    else
      Oldest.AddReference;
  finally
    CriticalSectionLeave(FLock);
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
  CriticalSectionEnter(FLock);
  try
    Index := OriginIndex(AOrigin);
    FOrigins[Index].IsOpening := False;
    FOrigins[Index].HasOwnConnections := AHasOwnConnections;
    for Index := 0 to High(FWaiters) do
      if FWaiters[Index].Origin = AOrigin then
        FWaiters[Index].Event.SetEvent;
  finally
    CriticalSectionLeave(FLock);
  end;
end;

procedure THTTPConnectionPool.Close;
var
  Connection: THTTPConnection;
  Idle: array of THTTPConnection;
  Shared: array of THTTP2Connection;
  SharedConnection: THTTP2Connection;
begin
  CriticalSectionEnter(FLock);
  try
    FIsClosed := True;
    Idle := Copy(FIdle);
    FIdle := nil;
    Shared := Copy(FShared);
    FShared := nil;
  finally
    CriticalSectionLeave(FLock);
  end;
  for Connection in Idle do
    CloseIdleConnection(Connection);
  for SharedConnection in Shared do
    SharedConnection.Release;
end;
{$ENDIF}

end.
