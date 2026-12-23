unit HTTPConnections;

{ The connections the HTTP client opens, and the pool that keeps the idle ones
  for later requests to the same origin (THTTPRequestPolicy.Connections). }

{$I Shared.inc}

interface

{$IFNDEF GOCCIA_NO_SOCKETS}
uses
  {$IFDEF UNIX}
  Sockets,
  {$ENDIF}
  {$IFDEF MSWINDOWS}
  WinSock2,
  {$ENDIF}

  CriticalSections,
  HTTPTypes,
  NetworkCancellation,
  TransportSecurity;

const
  { A connection that was idle for longer than this is not used. Many servers close theirs
    sooner, which a request finds out before it takes one. }
  IDLE_CONNECTION_LIMIT_SECONDS = 60;
  { The idle connections a pool keeps at most, the most recent ones. }
  IDLE_CONNECTIONS_MAXIMUM = 16;

type
  { One open connection, which one request uses at a time. Freeing it closes
    it. }
  THTTPConnection = class
  public
    { The scheme, host and port it was opened for. }
    Origin: string;
    { The address it is connected to. }
    Address: string;
    Socket: TSocket;
    { Active for an https origin. }
    Transport: TTransportSecurityConnection;
    { When it became idle (GetNanoseconds). }
    IdleSinceNanoseconds: Int64;
    constructor Create(const AOrigin, AAddress: string;
      const ASocket: TSocket);
    destructor Destroy; override;

    { The deadline (0: none) and the cancellation (nil: none) of the request
      that uses it from now on. }
    procedure Bind(const ADeadlineNanoseconds: Int64;
      const ACancellation: TNetworkCancellation);
    { Nothing arrived since the last response: the server neither closed the
      connection nor sent bytes no request asked for. }
    function IsQuiet: Boolean;
  end;

  THTTPConnectionPool = class(THTTPConnections)
  private
    FLock: TGocciaCriticalSection;
    { From the one idle the longest to the one idle the shortest. }
    FIdle: array of THTTPConnection;
    FIsClosed: Boolean;
    function RemoveAt(const AIndex: Integer): THTTPConnection;
    procedure CloseExpired;
  public
    constructor Create;
    destructor Destroy; override;

    { A connection to AOrigin that can take a request, or nil. It is the
      caller's until Give. }
    function Take(const AOrigin: string): THTTPConnection;
    { Keeps AConnection, whose last response ended cleanly. }
    procedure Give(const AConnection: THTTPConnection);
    procedure Close; override;
  end;

{ The socket is closed whatever its state. }
procedure CloseHTTPSocket(const ASocket: TSocket);
{$ENDIF}

implementation

{$IFNDEF GOCCIA_NO_SOCKETS}
uses
  TimingUtils;

const
  NANOSECONDS_PER_SECOND = Int64(1000000000);
  { How long the close of an idle TLS connection may wait to tell the server. }
  CLOSE_LIMIT_NANOSECONDS = NANOSECONDS_PER_SECOND;

procedure CloseHTTPSocket(const ASocket: TSocket);
begin
  {$IFDEF UNIX}
  CloseSocket(ASocket);
  {$ENDIF}
  {$IFDEF MSWINDOWS}
  WinSock2.closesocket(ASocket);
  {$ENDIF}
end;

{ THTTPConnection }

constructor THTTPConnection.Create(const AOrigin, AAddress: string;
  const ASocket: TSocket);
begin
  inherited Create;
  Origin := AOrigin;
  Address := AAddress;
  Socket := ASocket;
end;

destructor THTTPConnection.Destroy;
begin
  try
    CloseTransportSecurity(Transport);
  except
    { Telling the server is a courtesy: no request fails for it. }
    on ETransportSecurityError do;
  end;
  CloseHTTPSocket(Socket);
  inherited;
end;

procedure THTTPConnection.Bind(const ADeadlineNanoseconds: Int64;
  const ACancellation: TNetworkCancellation);
begin
  if Transport.Active then
    BindTransportSecurity(Transport, ADeadlineNanoseconds, ACancellation);
end;

function THTTPConnection.IsQuiet: Boolean;
var
  Descriptors: array[0..0] of TSocketPollDescriptor;
begin
  if Transport.Active and TransportSecurityHasInput(Transport) then
    Exit(False);
  Descriptors[0].fd := Socket;
  Descriptors[0].events := SOCKET_POLL_READABLE;
  Descriptors[0].revents := 0;
  Result := PollSockets(Descriptors, 1, 0) = 0;
end;

{ Closes a connection no request uses. }
procedure CloseIdleConnection(const AConnection: THTTPConnection);
begin
  AConnection.Bind(GetNanoseconds + CLOSE_LIMIT_NANOSECONDS, nil);
  AConnection.Free;
end;

{ THTTPConnectionPool }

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

{ Closes the connections that were idle for too long. }
procedure THTTPConnectionPool.CloseExpired;
var
  Expired: THTTPConnection;
begin
  repeat
    Expired := nil;
    CriticalSectionEnter(FLock);
    try
      if (Length(FIdle) > 0) and (GetNanoseconds -
         FIdle[0].IdleSinceNanoseconds >
         IDLE_CONNECTION_LIMIT_SECONDS * NANOSECONDS_PER_SECOND) then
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

procedure THTTPConnectionPool.Close;
var
  Connection: THTTPConnection;
  Idle: array of THTTPConnection;
begin
  CriticalSectionEnter(FLock);
  try
    FIsClosed := True;
    Idle := Copy(FIdle);
    FIdle := nil;
  finally
    CriticalSectionLeave(FLock);
  end;
  for Connection in Idle do
    CloseIdleConnection(Connection);
end;
{$ENDIF}

end.
