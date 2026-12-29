unit HTTPClient.SocketSupport;

{ The socket calls that HTTP and TLS share. }

{$I Shared.inc}

interface

uses
  {$IFDEF UNIX}
  Sockets;
  {$ELSE}
  WinSock2;
  {$ENDIF}

type
  TSocketWait = record
    Socket: TSocket;
    { What to wait for. A connection attempt ends as writable, whether it
      succeeded or failed. }
    Read: Boolean;
    Write: Boolean;
    { Set by the wait. }
    IsReady: Boolean;
  end;

function SendSocketBytes(const ASocket: TSocket; const ABuffer: Pointer;
  const ALength: Integer): Integer; inline;

{ One wait for at most AMilliseconds. Returns how many of AWaits are ready, 0
  when the time passed and -1 for a failure, which SocketCallInterrupted tells
  from a signal: callers recompute their own deadline after one. }
function WaitForSockets(var AWaits: array of TSocketWait;
  const AMilliseconds: Integer): Integer;
{ The same for one socket. }
function PollSocketOnce(const ASocket: TSocket; const ARead, AWrite: Boolean;
  const AMilliseconds: Integer): Integer;
{ The error of the socket call that just failed. }
function LastSocketError: Integer;
{ Whether AError means that the call on a nonblocking socket is under way or
  has to be repeated once the socket is ready. }
function SocketWouldBlock(const AError: Integer): Boolean;
{ Whether a signal ended the socket call that just failed. }
function SocketCallInterrupted: Boolean;

implementation

{$IFDEF UNIX}
uses
  BaseUnix;
{$ENDIF}

{$IFDEF UNIX}
{ poll takes socket numbers above the size of an fd_set, which select does
  not. }
function WaitForSockets(var AWaits: array of TSocketWait;
  const AMilliseconds: Integer): Integer;
var
  Descriptors: array of TPollFd;
  I: Integer;
begin
  Descriptors := nil;
  SetLength(Descriptors, Length(AWaits));
  for I := 0 to High(AWaits) do
  begin
    Descriptors[I].fd := AWaits[I].Socket;
    if AWaits[I].Read then
      Descriptors[I].events := POLLIN;
    if AWaits[I].Write then
      Descriptors[I].events := Descriptors[I].events or POLLOUT;
  end;
  Result := fpPoll(PPollFd(Descriptors), Length(Descriptors), AMilliseconds);
  for I := 0 to High(AWaits) do
  begin
    { POLLERR and POLLHUP let the caller read SO_ERROR, buffered bytes or EOF.
      POLLNVAL means the descriptor itself cannot be used. }
    AWaits[I].IsReady := (Result > 0) and (Descriptors[I].revents <> 0);
    if AWaits[I].IsReady and ((Descriptors[I].revents and POLLNVAL) <> 0) then
    begin
      fpSetErrno(ESysEBADF);
      Exit(-1);
    end;
  end;
end;

function SocketCallInterrupted: Boolean;
begin
  Result := fpGetErrno = ESysEINTR;
end;
{$ENDIF}

{$IFDEF MSWINDOWS}
procedure AddSocket(var ASet: TFDSet; const ASocket: TSocket);
begin
  ASet.fd_array[ASet.fd_count] := ASocket;
  Inc(ASet.fd_count);
end;

function HasSocket(const ASet: TFDSet; const ASocket: TSocket): Boolean;
var
  I: Integer;
begin
  for I := 0 to Integer(ASet.fd_count) - 1 do
    if ASet.fd_array[I] = ASocket then
      Exit(True);
  Result := False;
end;

{ At most FD_SETSIZE sockets, which is far more than a host has addresses to
  try at once. }
function WaitForSockets(var AWaits: array of TSocketWait;
  const AMilliseconds: Integer): Integer;
var
  FailedSet, ReadSet, WriteSet: TFDSet;
  Timeout: TTimeVal;
  I: Integer;
begin
  if Length(AWaits) > FD_SETSIZE then
  begin
    WSASetLastError(WSAEINVAL);
    Exit(-1);
  end;
  FillChar(ReadSet, SizeOf(ReadSet), 0);
  FillChar(WriteSet, SizeOf(WriteSet), 0);
  FillChar(FailedSet, SizeOf(FailedSet), 0);
  for I := 0 to High(AWaits) do
  begin
    if AWaits[I].Read then
      AddSocket(ReadSet, AWaits[I].Socket);
    if AWaits[I].Write then
    begin
      AddSocket(WriteSet, AWaits[I].Socket);
      { Winsock reports a failed nonblocking connect only here. }
      AddSocket(FailedSet, AWaits[I].Socket);
    end;
  end;
  Timeout.tv_sec := AMilliseconds div 1000;
  Timeout.tv_usec := (AMilliseconds mod 1000) * 1000;
  Result := WinSock2.select(0, @ReadSet, @WriteSet, @FailedSet, @Timeout);
  for I := 0 to High(AWaits) do
    AWaits[I].IsReady := (Result > 0) and
      (HasSocket(ReadSet, AWaits[I].Socket) or
       HasSocket(WriteSet, AWaits[I].Socket) or
       HasSocket(FailedSet, AWaits[I].Socket));
end;

function SocketCallInterrupted: Boolean;
begin
  Result := WSAGetLastError = WSAEINTR;
end;
{$ENDIF}

function LastSocketError: Integer;
begin
  {$IFDEF UNIX}
  Result := fpGetErrno;
  {$ENDIF}
  {$IFDEF MSWINDOWS}
  Result := WSAGetLastError;
  {$ENDIF}
end;

function SocketWouldBlock(const AError: Integer): Boolean;
begin
  {$IFDEF UNIX}
  Result := (AError = ESysEAGAIN) or (AError = ESysEWOULDBLOCK) or
    (AError = ESysEINPROGRESS);
  {$ENDIF}
  {$IFDEF MSWINDOWS}
  Result := (AError = WSAEWOULDBLOCK) or (AError = WSAEINPROGRESS);
  {$ENDIF}
end;

function PollSocketOnce(const ASocket: TSocket; const ARead, AWrite: Boolean;
  const AMilliseconds: Integer): Integer;
var
  Waits: array[0..0] of TSocketWait;
begin
  Waits[0].Socket := ASocket;
  Waits[0].Read := ARead;
  Waits[0].Write := AWrite;
  Result := WaitForSockets(Waits, AMilliseconds);
end;

{ Suppress SIGPIPE on this send only. A caller can lend us the socket
  and still own both its options and the process signal disposition. }
function SendSocketBytes(const ASocket: TSocket; const ABuffer: Pointer;
  const ALength: Integer): Integer; inline;
{$IFDEF UNIX}
const
  { MSG_NOSIGNAL in sys/socket.h. FPC 3.2.2 has none for Darwin, and
    FreeBSD's value for the other BSDs. }
  {$IFDEF DARWIN}
  SendFlags = $80000;
  {$ELSE}
  SendFlags = {$IF DEFINED(OPENBSD) OR DEFINED(NETBSD) OR DEFINED(DRAGONFLY)}
    $400{$ELSE}MSG_NOSIGNAL{$ENDIF};
  {$ENDIF}
{$ENDIF}
begin
  {$IFDEF UNIX}
  Result := fpSend(ASocket, ABuffer, ALength, SendFlags);
  {$ELSE}
  Result := WinSock2.send(ASocket, ABuffer^, ALength, 0);
  {$ENDIF}
end;

end.
