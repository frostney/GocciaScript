unit HTTPConnection;

{ One connection the HTTP client opened: its socket and its TLS session. }

{$I Goccia.inc}

interface

{$IFNDEF GOCCIA_NO_SOCKETS}
uses
  {$IFDEF UNIX}
  Sockets,
  {$ENDIF}
  {$IFDEF MSWINDOWS}
  WinSock2,
  {$ENDIF}

  NetworkCancellation,
  TransportSecurity;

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

{ The socket is closed whatever its state. }
procedure CloseHTTPSocket(const ASocket: TSocket);
{ Ends both directions of a socket that stays open: every wait on it, on any
  thread, returns. }
procedure ShutDownHTTPSocket(const ASocket: TSocket);
{ Frees a connection no request uses, without waiting long for the server. }
procedure CloseIdleConnection(const AConnection: THTTPConnection);
{$ENDIF}

implementation

{$IFNDEF GOCCIA_NO_SOCKETS}
uses
  Goccia.TimingUtils;

const
  { How long the close of an idle TLS connection may wait to tell the
    server. }
  CLOSE_LIMIT_NANOSECONDS = Int64(1000000000);
  { shutdown's how, which POSIX calls SHUT_RDWR and WinSock SD_BOTH. }
  BOTH_DIRECTIONS = 2;

procedure CloseHTTPSocket(const ASocket: TSocket);
begin
  {$IFDEF UNIX}
  CloseSocket(ASocket);
  {$ENDIF}
  {$IFDEF MSWINDOWS}
  WinSock2.closesocket(ASocket);
  {$ENDIF}
end;

procedure ShutDownHTTPSocket(const ASocket: TSocket);
begin
  {$IFDEF UNIX}
  fpShutdown(ASocket, BOTH_DIRECTIONS);
  {$ENDIF}
  {$IFDEF MSWINDOWS}
  WinSock2.shutdown(ASocket, BOTH_DIRECTIONS);
  {$ENDIF}
end;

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

procedure CloseIdleConnection(const AConnection: THTTPConnection);
begin
  AConnection.Bind(GetNanoseconds + CLOSE_LIMIT_NANOSECONDS, nil);
  AConnection.Free;
end;
{$ENDIF}

end.
