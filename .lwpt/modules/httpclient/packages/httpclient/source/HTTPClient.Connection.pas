unit HTTPClient.Connection;

{ Looking a host up, connecting to one of its addresses, and the connection:
  its socket and its TLS session. }

{$I Shared.inc}

interface

uses
  {$IFDEF UNIX}
  Sockets,
  {$ENDIF}
  {$IFDEF MSWINDOWS}
  WinSock2,
  {$ENDIF}
  SysUtils,

  HTTPClient.Limits,
  HTTPClient.NetworkAddress,
  TransportSecurity;

type
  { An address to connect to. }
  THTTPAddress = record
    IP: TNetworkAddress;
    { The interface of a link-local IPv6 address, or 0. }
    ScopeID: Cardinal;
    function Text: string;
  end;

  THTTPAddresses = array of THTTPAddress;

const
  { What a call that never waits returns when it can go on only once the
    socket is readable or writable. }
  HTTP_WANTS_READ = TRANSPORT_WANTS_READ;
  HTTP_WANTS_WRITE = TRANSPORT_WANTS_WRITE;

type
  { One open connection, which one request uses at a time unless its protocol
    lets more share it. Freeing it closes it and never waits for the peer.
    Every call that waits ends with the limits it is given. }
  THTTPConnection = class
  private
    FAddress: THTTPAddress;
    FSocket: TSocket;
    FTransport: TTransportSecurityConnection;
    procedure Bind(const ALimits: THTTPRequestLimits);
  public
    { Takes ASocket, a connected nonblocking socket, over. }
    constructor Create(const ASocket: TSocket; const AAddress: THTTPAddress);
    destructor Destroy; override;
    { The TLS handshake, which verifies the peer against AHost whatever
      address the connection has. AProtocols are offered to it, the preferred
      one first. }
    procedure Secure(const AHost: string;
      const AOptions: TTransportSecurityClientOptions;
      const AProtocols: TStringArray; const ALimits: THTTPRequestLimits);
    { The one of them that the peer chose, or ''. }
    function Protocol: string;
    procedure Send(const AData: TBytes; const ALimits: THTTPRequestLimits);
    { Waits for at least one byte and returns how many arrived; 0 when the
      peer ended the connection. }
    function Receive(var ABuffer: array of Byte;
      const ALimits: THTTPRequestLimits): Integer;
    { Nothing arrived since the last response: the peer neither ended the
      connection nor sent bytes no request asked for. }
    function IsQuiet: Boolean;

    { For a connection with a Protocol: a send and a receive that never wait.
      They return the byte count, 0 when the peer ended the connection, or
      one of the two constants above. A send that wants more is repeated with
      the same bytes first. }
    function SendNow(const ABuffer: Pointer; const ALength: Integer): Integer;
    function ReceiveNow(var ABuffer: TBytes): Integer;
    { Waits until one of these can go on, for AMilliseconds at most. }
    procedure WaitUntilReady(const ARead, AWrite: Boolean;
      const AMilliseconds: Integer);
    { Ends the connection but keeps its socket: a wait for it on any thread
      returns. }
    procedure ShutDown;

    { The address it is connected to. }
    property Address: THTTPAddress read FAddress;
  end;

{ The addresses of AHost, in the order the system prefers them: at least one,
  each once, an IPv4-mapped IPv6 address as the IPv4 address it names. An
  address literal is its own address. localhost and the names under it are
  the loopback addresses, and a name under `invalid` has none, both without a
  lookup (RFC 6761). A lookup itself cannot be interrupted. }
function ResolveHTTPHost(const AHost: string): THTTPAddresses;

{ Connects to one of AAddresses. An address that has not answered after a
  short while gets company from the next one, of the other family where there
  is one, and the first to connect wins (RFC 8305). AHost only names the
  destination in errors. }
function OpenHTTPConnection(const AAddresses: THTTPAddresses;
  const AHost: string; const APort: Integer;
  const ALimits: THTTPRequestLimits): THTTPConnection;

{$IF DEFINED(UNIX) AND DEFINED(HTTPCLIENT_TESTING)}
type
  { Test-only readiness seam. The hook can
    simulate the two syscall outcomes that otherwise depend on signal and
    network timing while leaving ordinary readiness to the real poll call. }
  THTTPClientWaitTestAction = (waitUseSystem, waitInterrupted,
    waitFailed);
  THTTPClientWaitTestHook = function(const ASocket: PtrInt;
    const ARead, AWrite: Boolean;
    const AAttempt: Integer): THTTPClientWaitTestAction;

var
  HTTPClientWaitTestHook: THTTPClientWaitTestHook;
{$ENDIF}

implementation

{ The systems whose struct addrinfo is declared below. The others keep FPC's
  own resolver, which finds IPv4 addresses. }
{$IF DEFINED(DARWIN) OR DEFINED(FREEBSD) OR DEFINED(MSWINDOWS) OR
  (DEFINED(LINUX) AND NOT DEFINED(ANDROID))}
{$DEFINE HTTPCLIENT_NATIVE_RESOLVER}
{$ENDIF}

uses
  {$IFDEF UNIX}
  BaseUnix,
  {$IFNDEF HTTPCLIENT_NATIVE_RESOLVER}
  NetDB,
  {$ENDIF}
  {$ENDIF}
  Math,

  HTTPClient.Cancellation,
  HTTPClient.SocketSupport,
  HTTPClient.Types;

const
  { RFC 8305 section 8. }
  CONNECT_FALLBACK_MILLISECONDS = 250;
  LOCALHOST_DOMAIN = 'localhost';
  INVALID_DOMAIN = 'invalid';
  RESOLVE_ERROR = 'Failed to resolve host: %s';
  RESOLVE_REASON_ERROR = 'Failed to resolve host: %s (%s)';

type
  {$IFDEF UNIX}
  TSocketAddress4 = TInetSockAddr;
  TSocketAddress6 = TInetSockAddr6;
  {$ENDIF}
  {$IFDEF MSWINDOWS}
  TSocketAddress4 = TSockAddrIn;
  TSocketAddress6 = TSockAddrIn6;
  {$ENDIF}
  PSocketAddress4 = ^TSocketAddress4;
  PSocketAddress6 = ^TSocketAddress6;

{$IFDEF HTTPCLIENT_NATIVE_RESOLVER}
type
  PHTTPAddrInfo = ^THTTPAddrInfo;
  {$PUSH}
  {$PACKRECORDS C}
  THTTPAddrInfo = record
    ai_flags: Integer;
    ai_family: Integer;
    ai_socktype: Integer;
    ai_protocol: Integer;
    {$IFDEF MSWINDOWS}
    ai_addrlen: PtrUInt;
    {$ELSE}
    { Unsigned 32-bit everywhere, not pointer-sized. }
    ai_addrlen: Cardinal;
    {$ENDIF}
    {$IFDEF LINUX}
    ai_addr: PSockAddr;
    ai_canonname: PAnsiChar;
    {$ELSE}
    ai_canonname: PAnsiChar;
    ai_addr: PSockAddr;
    {$ENDIF}
    ai_next: PHTTPAddrInfo;
  end;
  {$POP}

{$IFDEF UNIX}
function HostGetAddrInfo(ANodeName, AServiceName: PAnsiChar;
  AHints: PHTTPAddrInfo; out AResult: PHTTPAddrInfo): Integer; cdecl;
  external 'c' name 'getaddrinfo';
procedure HostFreeAddrInfo(AInfo: PHTTPAddrInfo); cdecl;
  external 'c' name 'freeaddrinfo';
function HostGaiStrError(ACode: Integer): PAnsiChar; cdecl;
  external 'c' name 'gai_strerror';
{$ENDIF}
{$IFDEF MSWINDOWS}
function HostGetAddrInfo(ANodeName, AServiceName: PAnsiChar;
  AHints: PHTTPAddrInfo; out AResult: PHTTPAddrInfo): Integer; stdcall;
  external WINSOCK2_DLL name 'getaddrinfo';
procedure HostFreeAddrInfo(AInfo: PHTTPAddrInfo); stdcall;
  external WINSOCK2_DLL name 'freeaddrinfo';
{$ENDIF}
{$ENDIF}

{$IFDEF MSWINDOWS}
var
  IsWinSockInitialized: Boolean = False;

procedure EnsureWinSockInit;
var
  WSAData: TWSAData;
begin
  if IsWinSockInitialized then
    Exit;
  if WSAStartup($0202, WSAData) <> 0 then
    raise EHTTPError.Create('WSAStartup failed');
  IsWinSockInitialized := True;
end;
{$ENDIF}

{ Socket calls that differ between the platforms }

function IsOpenSocket(const ASocket: TSocket): Boolean;
begin
  {$IFDEF UNIX}
  Result := ASocket >= 0;
  {$ENDIF}
  {$IFDEF MSWINDOWS}
  Result := ASocket <> INVALID_SOCKET;
  {$ENDIF}
end;

procedure CloseHTTPSocket(const ASocket: TSocket);
begin
  {$IFDEF UNIX}
  CloseSocket(ASocket);
  {$ENDIF}
  {$IFDEF MSWINDOWS}
  WinSock2.closesocket(ASocket);
  {$ENDIF}
end;

function SetSocketNonBlocking(const ASocket: TSocket): Boolean;
var
  {$IFDEF UNIX}
  Flags: Integer;
  {$ENDIF}
  {$IFDEF MSWINDOWS}
  Mode: u_long;
  {$ENDIF}
begin
  {$IFDEF UNIX}
  Flags := fpFcntl(ASocket, F_GETFL, 0);
  Result := (Flags >= 0) and
    (fpFcntl(ASocket, F_SETFL, Flags or O_NONBLOCK) >= 0);
  {$ENDIF}
  {$IFDEF MSWINDOWS}
  Mode := 1;
  Result := WinSock2.ioctlsocket(ASocket, LongInt(FIONBIO), Mode) = 0;
  {$ENDIF}
end;

{ A new nonblocking socket for AFamily, or none (see IsOpenSocket). }
function OpenSocket(const AFamily: TNetworkAddressFamily): TSocket;
const
  SOCKET_FAMILIES: array[TNetworkAddressFamily] of Integer =
    (AF_INET, AF_INET6);
var
  NoDelay: Integer;
begin
  {$IFDEF UNIX}
  Result := fpSocket(SOCKET_FAMILIES[AFamily], SOCK_STREAM, IPPROTO_TCP);
  {$ENDIF}
  {$IFDEF MSWINDOWS}
  Result := WinSock2.socket(SOCKET_FAMILIES[AFamily], SOCK_STREAM,
    IPPROTO_TCP);
  {$ENDIF}
  if not IsOpenSocket(Result) then
    Exit;
  if not SetSocketNonBlocking(Result) then
  begin
    CloseHTTPSocket(Result);
    raise EHTTPError.Create('Failed to configure nonblocking HTTP socket');
  end;
  { Without it the request can wait behind the TLS handshake's last
    flight. }
  NoDelay := 1;
  {$IFDEF UNIX}
  fpSetSockOpt(Result, IPPROTO_TCP, TCP_NODELAY, @NoDelay, SizeOf(NoDelay));
  {$ENDIF}
  {$IFDEF MSWINDOWS}
  WinSock2.setsockopt(Result, IPPROTO_TCP, TCP_NODELAY,
    PAnsiChar(@NoDelay), SizeOf(NoDelay));
  {$ENDIF}
end;

function ConnectSocketAddress(const ASocket: TSocket; const AAddress: Pointer;
  const ALength: Integer): Integer;
begin
  {$IFDEF UNIX}
  Result := fpConnect(ASocket, PSockAddr(AAddress), ALength);
  {$ENDIF}
  {$IFDEF MSWINDOWS}
  Result := WinSock2.connect(ASocket, PSockAddr(AAddress), ALength);
  {$ENDIF}
end;

{ Starts a connection to exactly AAddress. Returns 0 or the error, which
  SocketWouldBlock tells from one that is under way. }
function StartConnecting(const ASocket: TSocket; const AAddress: THTTPAddress;
  const APort: Integer): Integer;
var
  Address4: TSocketAddress4;
  Address6: TSocketAddress6;
begin
  if AAddress.IP.Family = nafIPv4 then
  begin
    FillChar(Address4, SizeOf(Address4), 0);
    {$IF DEFINED(DARWIN) OR DEFINED(FREEBSD)}
    Address4.sin_len := SizeOf(Address4);
    {$ENDIF}
    Address4.sin_family := AF_INET;
    Address4.sin_port := htons(APort);
    Move(AAddress.IP.Bytes[0], Address4.sin_addr, SizeOf(TIPv4Octets));
    Result := ConnectSocketAddress(ASocket, @Address4, SizeOf(Address4));
  end
  else
  begin
    FillChar(Address6, SizeOf(Address6), 0);
    {$IF DEFINED(DARWIN) OR DEFINED(FREEBSD)}
    Address6.sin6_len := SizeOf(Address6);
    {$ENDIF}
    Address6.sin6_family := AF_INET6;
    Address6.sin6_port := htons(APort);
    Address6.sin6_scope_id := AAddress.ScopeID;
    Move(AAddress.IP.Bytes[0], Address6.sin6_addr, SizeOf(TIPv6Octets));
    Result := ConnectSocketAddress(ASocket, @Address6, SizeOf(Address6));
  end;
  if Result <> 0 then
    Result := LastSocketError;
end;

{ The outcome of a connection that is no longer under way. }
function ConnectedSocketError(const ASocket: TSocket): Integer;
var
  Size: {$IFDEF UNIX}TSockLen{$ELSE}LongInt{$ENDIF};
begin
  Result := 0;
  Size := SizeOf(Result);
  {$IFDEF UNIX}
  if fpGetSockOpt(ASocket, SOL_SOCKET, SO_ERROR, @Result, @Size) <> 0 then
    Result := LastSocketError;
  {$ENDIF}
  {$IFDEF MSWINDOWS}
  if WinSock2.getsockopt(ASocket, SOL_SOCKET, SO_ERROR, PAnsiChar(@Result),
     Size) <> 0 then
    Result := LastSocketError;
  {$ENDIF}
end;

{ True once one of AWaits is ready, False when AUntil (GetTickCount64) comes
  first. }
function WaitForAny(var AWaits: array of TSocketWait; const AUntil: QWord;
  const ALimits: THTTPRequestLimits): Boolean;
var
  NowTick: QWord;
  Ready: Integer;
  {$IF DEFINED(UNIX) AND DEFINED(HTTPCLIENT_TESTING)}
  Attempt: Integer;
  {$ENDIF}
begin
  {$IF DEFINED(UNIX) AND DEFINED(HTTPCLIENT_TESTING)}
  Attempt := 0;
  {$ENDIF}
  Ready := 0;
  repeat
    ALimits.Check;
    NowTick := GetTickCount64;
    if NowTick >= AUntil then
      Exit(False);
    {$IF DEFINED(UNIX) AND DEFINED(HTTPCLIENT_TESTING)}
    Inc(Attempt);
    if Assigned(HTTPClientWaitTestHook) then
      case HTTPClientWaitTestHook(PtrInt(AWaits[0].Socket), AWaits[0].Read,
        AWaits[0].Write, Attempt) of
        waitInterrupted: Continue;
        waitFailed: raise EHTTPError.Create(
          'HTTP socket readiness wait failed');
        waitUseSystem:;
      end;
    {$ENDIF}
    Ready := WaitForSockets(AWaits, NextWaitMilliseconds(NowTick,
      Min(AUntil, ALimits.Deadline), ALimits.Cancellation));
    if (Ready < 0) and not SocketCallInterrupted then
      raise EHTTPError.Create('HTTP socket readiness wait failed');
  until Ready > 0;
  ALimits.Check;
  Result := True;
end;

{ Name resolution }

function THTTPAddress.Text: string;
begin
  Result := FormatIPAddress(IP);
end;

{ ADomain, or any name under it, in any case and with one trailing dot. }
function IsNameInDomain(const AHost, ADomain: string): Boolean;
var
  Host: string;
begin
  Host := LowerCase(AHost);
  if (Length(Host) > 1) and (Host[Length(Host)] = '.') then
    SetLength(Host, Length(Host) - 1);
  Host := '.' + Host;
  Result := Copy(Host, Length(Host) - Length(ADomain), Length(Host)) =
    '.' + ADomain;
end;

procedure AddAddress(var AAddresses: THTTPAddresses; const AIP: TNetworkAddress;
  const AScopeID: Cardinal);
var
  Address: THTTPAddress;
  I: Integer;
begin
  Address.IP := NormalizeIPAddress(AIP);
  if Address.IP.Family = nafIPv6 then
    Address.ScopeID := AScopeID
  else
    Address.ScopeID := 0;
  for I := 0 to High(AAddresses) do
    if (Address.ScopeID = AAddresses[I].ScopeID) and
       AddressesEqual(Address.IP, AAddresses[I].IP) then
      Exit;
  SetLength(AAddresses, Length(AAddresses) + 1);
  AAddresses[High(AAddresses)] := Address;
end;

{$IFDEF HTTPCLIENT_NATIVE_RESOLVER}
{ The system's own resolver, so that DNS and the host database follow the
  same configuration as in other programs. }
function LookUpHost(const AHost: string): THTTPAddresses;
var
  Hints: THTTPAddrInfo;
  First, Current: PHTTPAddrInfo;
  Address: TNetworkAddress;
  Reason: string;
  Status: Integer;
begin
  Result := nil;
  {$IFDEF MSWINDOWS}
  EnsureWinSockInit;
  {$ENDIF}
  FillChar(Hints, SizeOf(Hints), 0);
  Hints.ai_family := AF_UNSPEC;
  Hints.ai_socktype := SOCK_STREAM;
  Hints.ai_protocol := IPPROTO_TCP;
  First := nil;
  Status := HostGetAddrInfo(
    PAnsiChar({$IFDEF HTTPCLIENT_UNICODE_STRINGS}UTF8Encode{$ELSE}AnsiString{$ENDIF}(AHost)),
    nil, @Hints, First);
  if Status <> 0 then
  begin
    {$IFDEF UNIX}
    Reason := string(AnsiString(HostGaiStrError(Status)));
    {$ENDIF}
    {$IFDEF MSWINDOWS}
    Reason := string(SysErrorMessage(Status));
    {$ENDIF}
    raise EHTTPError.CreateFmt(RESOLVE_REASON_ERROR, [AHost, Reason]);
  end;
  try
    Current := First;
    while Assigned(Current) do
    begin
      if Assigned(Current^.ai_addr) then
        if (Current^.ai_family = AF_INET) and
           (Current^.ai_addrlen >= SizeOf(TSocketAddress4)) then
        begin
          Address := Default(TNetworkAddress);
          Address.Family := nafIPv4;
          Move(PSocketAddress4(Current^.ai_addr)^.sin_addr, Address.Bytes[0],
            SizeOf(TIPv4Octets));
          AddAddress(Result, Address, 0);
        end
        else if (Current^.ai_family = AF_INET6) and
           (Current^.ai_addrlen >= SizeOf(TSocketAddress6)) then
        begin
          Address := Default(TNetworkAddress);
          Address.Family := nafIPv6;
          Move(PSocketAddress6(Current^.ai_addr)^.sin6_addr, Address.Bytes[0],
            SizeOf(TIPv6Octets));
          AddAddress(Result, Address,
            PSocketAddress6(Current^.ai_addr)^.sin6_scope_id);
        end;
      Current := Current^.ai_next;
    end;
  finally
    if Assigned(First) then
      HostFreeAddrInfo(First);
  end;
end;
{$ELSE}
function LookUpHost(const AHost: string): THTTPAddresses;
var
  Address: TNetworkAddress;
  Entry: THostEntry;
begin
  Result := nil;
  if not ResolveHostByName(AHost, Entry) then
    Exit;
  Address := Default(TNetworkAddress);
  Address.Family := nafIPv4;
  Move(Entry.Addr, Address.Bytes[0], SizeOf(TIPv4Octets));
  AddAddress(Result, Address, 0);
end;
{$ENDIF}

function ResolveHTTPHost(const AHost: string): THTTPAddresses;
var
  Address: TNetworkAddress;
begin
  Result := nil;
  if AHost = '' then
    raise EHTTPError.CreateFmt(RESOLVE_ERROR, ['(empty)']);
  if TryParseIPAddress(AHost, Address) then
    AddAddress(Result, Address, 0)
  else if Pos(':', AHost) > 0 then
    raise EHTTPError.CreateFmt('Invalid IPv6 address: %s', [AHost])
  else if IsNameInDomain(AHost, LOCALHOST_DOMAIN) then
  begin
    { IPv4 first, which most local servers listen on. }
    TryParseIPAddress('127.0.0.1', Address);
    AddAddress(Result, Address, 0);
    TryParseIPAddress('::1', Address);
    AddAddress(Result, Address, 0);
  end
  else if IsNameInDomain(AHost, INVALID_DOMAIN) then
    raise EHTTPError.CreateFmt(RESOLVE_REASON_ERROR,
      [AHost, 'an .invalid name never resolves'])
  else
    Result := LookUpHost(AHost);
  if Length(Result) = 0 then
    raise EHTTPError.CreateFmt(RESOLVE_ERROR, [AHost]);
end;

{ Connecting }

{ AAddresses with the families taking turns, starting with the first one's,
  each family in the order it had. }
function InterleaveFamilies(const AAddresses: THTTPAddresses): THTTPAddresses;
var
  Taken: array of Boolean;
  Family: TNetworkAddressFamily;
  I, Next: Integer;
begin
  Result := nil;
  SetLength(Result, Length(AAddresses));
  Taken := nil;
  SetLength(Taken, Length(AAddresses));
  Family := AAddresses[0].IP.Family;
  for I := 0 to High(Result) do
  begin
    Next := 0;
    while (Next < Length(AAddresses)) and
      (Taken[Next] or (AAddresses[Next].IP.Family <> Family)) do
      Inc(Next);
    if Next = Length(AAddresses) then
    begin
      Next := 0;
      while Taken[Next] do
        Inc(Next);
    end;
    Taken[Next] := True;
    Result[I] := AAddresses[Next];
    Family := TNetworkAddressFamily(1 - Ord(Result[I].IP.Family));
  end;
end;

type
  { The attempts of one OpenHTTPConnection. Freeing it closes every socket
    that did not win. }
  THTTPConnectionRace = class
  private
    FAddresses: THTTPAddresses;
    FPort: Integer;
    FLimits: THTTPRequestLimits;
    { The first of FAddresses no attempt was made to. }
    FNext: Integer;
    { When to try it although others are under way (GetTickCount64). }
    FNextAt: QWord;
    { The attempts under way and their addresses. }
    FAttempts: array of TSocketWait;
    FAttemptAddresses: THTTPAddresses;
    FLastError: Integer;

    procedure Add(const ASocket: TSocket; const AAddress: THTTPAddress);
    function Take(const AIndex: Integer): TSocket;
    function TryNextAddress: THTTPConnection;
    function TryReadyAttempts: THTTPConnection;
  public
    constructor Create(const AAddresses: THTTPAddresses; const APort: Integer;
      const ALimits: THTTPRequestLimits);
    destructor Destroy; override;
    { nil when every address failed; LastError then says how the last one
      did. }
    function Run: THTTPConnection;
    property LastError: Integer read FLastError;
  end;

constructor THTTPConnectionRace.Create(const AAddresses: THTTPAddresses;
  const APort: Integer; const ALimits: THTTPRequestLimits);
begin
  inherited Create;
  FAddresses := InterleaveFamilies(AAddresses);
  FPort := APort;
  FLimits := ALimits;
end;

destructor THTTPConnectionRace.Destroy;
begin
  while Length(FAttempts) > 0 do
    CloseHTTPSocket(Take(High(FAttempts)));
  inherited;
end;

procedure THTTPConnectionRace.Add(const ASocket: TSocket;
  const AAddress: THTTPAddress);
begin
  SetLength(FAttempts, Length(FAttempts) + 1);
  FAttempts[High(FAttempts)] := Default(TSocketWait);
  FAttempts[High(FAttempts)].Socket := ASocket;
  FAttempts[High(FAttempts)].Write := True;
  SetLength(FAttemptAddresses, Length(FAttempts));
  FAttemptAddresses[High(FAttempts)] := AAddress;
end;

{ Removes an attempt; its socket is the caller's. }
function THTTPConnectionRace.Take(const AIndex: Integer): TSocket;
var
  I: Integer;
begin
  Result := FAttempts[AIndex].Socket;
  for I := AIndex to High(FAttempts) - 1 do
  begin
    FAttempts[I] := FAttempts[I + 1];
    FAttemptAddresses[I] := FAttemptAddresses[I + 1];
  end;
  SetLength(FAttempts, Length(FAttempts) - 1);
  SetLength(FAttemptAddresses, Length(FAttempts));
end;

{ Returns a connection only when the address connected at once. }
function THTTPConnectionRace.TryNextAddress: THTTPConnection;
var
  Address: THTTPAddress;
  NowTick: QWord;
  Socket: TSocket;
begin
  Result := nil;
  Address := FAddresses[FNext];
  Inc(FNext);
  Socket := OpenSocket(Address.IP.Family);
  if not IsOpenSocket(Socket) then
  begin
    FLastError := LastSocketError;
    Exit;
  end;
  FLastError := StartConnecting(Socket, Address, FPort);
  if FLastError = 0 then
    Exit(THTTPConnection.Create(Socket, Address));
  if not SocketWouldBlock(FLastError) then
  begin
    CloseHTTPSocket(Socket);
    Exit;
  end;
  Add(Socket, Address);
  { The next address gets a chance within the request's time, too. }
  NowTick := GetTickCount64;
  FNextAt := NowTick + CONNECT_FALLBACK_MILLISECONDS;
  if FLimits.Deadline > NowTick then
    FNextAt := Min(FNextAt, NowTick + (FLimits.Deadline - NowTick) div 2);
end;

function THTTPConnectionRace.TryReadyAttempts: THTTPConnection;
var
  Address: THTTPAddress;
  I: Integer;
begin
  Result := nil;
  for I := High(FAttempts) downto 0 do
    if FAttempts[I].IsReady then
    begin
      Address := FAttemptAddresses[I];
      FLastError := ConnectedSocketError(FAttempts[I].Socket);
      if FLastError = 0 then
        Exit(THTTPConnection.Create(Take(I), Address));
      CloseHTTPSocket(Take(I));
      { After a failure the next address need not wait. }
      FNextAt := 0;
    end;
end;

function THTTPConnectionRace.Run: THTTPConnection;
var
  WaitUntil: QWord;
begin
  Result := nil;
  while not Assigned(Result) and
    ((FNext < Length(FAddresses)) or (Length(FAttempts) > 0)) do
  begin
    FLimits.Check;
    if (FNext < Length(FAddresses)) and
       ((Length(FAttempts) = 0) or (GetTickCount64 >= FNextAt)) then
      Result := TryNextAddress
    else
    begin
      if FNext < Length(FAddresses) then
        WaitUntil := FNextAt
      else
        WaitUntil := NO_DEADLINE;
      if WaitForAny(FAttempts, WaitUntil, FLimits) then
        Result := TryReadyAttempts;
    end;
  end;
end;

function OpenHTTPConnection(const AAddresses: THTTPAddresses;
  const AHost: string; const APort: Integer;
  const ALimits: THTTPRequestLimits): THTTPConnection;
var
  Host: string;
  Race: THTTPConnectionRace;
begin
  {$IFDEF MSWINDOWS}
  EnsureWinSockInit;
  {$ENDIF}
  Race := THTTPConnectionRace.Create(AAddresses, APort, ALimits);
  try
    Result := Race.Run;
    if not Assigned(Result) then
    begin
      Host := AHost;
      if Pos(':', Host) > 0 then
        Host := '[' + Host + ']';
      raise EHTTPError.CreateFmt('Failed to connect to %s:%d (%s)',
        [Host, APort, string(SysErrorMessage(Race.LastError))]);
    end;
  finally
    Race.Free;
  end;
end;

{ THTTPConnection }

{ TLS reports its failures in its own words and classes. }
procedure RaiseTransportFailure(const AError: ETransportSecurityError;
  const ALimits: THTTPRequestLimits);
begin
  if AError is ETransportSecurityVerificationError then
    raise EHTTPTLSVerificationError.Create(AError.Message);
  if AError is ETransportSecurityTimeout then
    ALimits.RaiseTimeout;
  ALimits.Check;
  raise EHTTPError.Create(AError.Message);
end;

constructor THTTPConnection.Create(const ASocket: TSocket;
  const AAddress: THTTPAddress);
begin
  inherited Create;
  FSocket := ASocket;
  FAddress := AAddress;
end;

destructor THTTPConnection.Destroy;
begin
  { Without a deadline a send that would wait is given up instead. }
  BindTransportSecurity(FTransport, 0, 0, nil);
  try
    CloseTransportSecurity(FTransport);
  except
    { Saying goodbye is a courtesy: no request fails for it. }
    on ETransportSecurityError do;
  end;
  CloseHTTPSocket(FSocket);
  inherited;
end;

procedure THTTPConnection.Secure(const AHost: string;
  const AOptions: TTransportSecurityClientOptions;
  const AProtocols: TStringArray; const ALimits: THTTPRequestLimits);
begin
  try
    StartTransportSecurity(FTransport, FSocket, AHost, AOptions,
      ALimits.Deadline, ALimits.TimeoutMilliseconds, ALimits.Cancellation,
      AProtocols);
  except
    on E: ETransportSecurityError do
      RaiseTransportFailure(E, ALimits);
  end;
end;

function THTTPConnection.Protocol: string;
begin
  Result := TransportSecurityProtocol(FTransport);
end;

{ TLS keeps the limits its waits end with. }
procedure THTTPConnection.Bind(const ALimits: THTTPRequestLimits);
begin
  BindTransportSecurity(FTransport, ALimits.Deadline,
    ALimits.TimeoutMilliseconds, ALimits.Cancellation);
end;

procedure THTTPConnection.Send(const AData: TBytes;
  const ALimits: THTTPRequestLimits);
var
  Count, Sent: Integer;
  Waits: array[0..0] of TSocketWait;
begin
  Waits[0] := Default(TSocketWait);
  Waits[0].Socket := FSocket;
  Waits[0].Write := True;
  Bind(ALimits);
  Sent := 0;
  try
    while Sent < Length(AData) do
    begin
      ALimits.Check;
      if FTransport.Active then
        Count := TransportSecurityWrite(FTransport, @AData[Sent],
          Length(AData) - Sent)
      else
        Count := SendSocketBytes(FSocket, @AData[Sent], Length(AData) - Sent);
      if Count > 0 then
        Inc(Sent, Count)
      else if (Count < 0) and SocketWouldBlock(LastSocketError) then
        WaitForAny(Waits, NO_DEADLINE, ALimits)
      else if (Count = 0) or not SocketCallInterrupted then
        raise EHTTPError.Create('Send failed');
    end;
  except
    on E: ETransportSecurityError do
      RaiseTransportFailure(E, ALimits);
  end;
end;

function THTTPConnection.Receive(var ABuffer: array of Byte;
  const ALimits: THTTPRequestLimits): Integer;
var
  Waits: array[0..0] of TSocketWait;
begin
  Waits[0] := Default(TSocketWait);
  Waits[0].Socket := FSocket;
  Waits[0].Read := True;
  Bind(ALimits);
  Result := -1;
  try
    while Result < 0 do
    begin
      ALimits.Check;
      if FTransport.Active then
        Result := TransportSecurityRead(FTransport, ABuffer, Length(ABuffer))
      else
        {$IFDEF UNIX}
        Result := fpRecv(FSocket, @ABuffer[0], Length(ABuffer), 0);
        {$ENDIF}
        {$IFDEF MSWINDOWS}
        Result := WinSock2.recv(FSocket, ABuffer[0], Length(ABuffer), 0);
        {$ENDIF}
      if Result >= 0 then
        Break;
      if SocketWouldBlock(LastSocketError) then
        WaitForAny(Waits, NO_DEADLINE, ALimits)
      else if not SocketCallInterrupted then
        raise EHTTPError.Create(
          'HTTP connection failed while reading the response');
    end;
  except
    on E: ETransportSecurityError do
      RaiseTransportFailure(E, ALimits);
  end;
  ALimits.Check;
end;

function THTTPConnection.IsQuiet: Boolean;
begin
  Result := not (FTransport.Active and
    TransportSecurityHasInput(FTransport)) and
    (PollSocketOnce(FSocket, True, False, 0) = 0);
end;

function THTTPConnection.SendNow(const ABuffer: Pointer;
  const ALength: Integer): Integer;
begin
  try
    Result := TransportSecurityWriteNow(FTransport, ABuffer, ALength);
  except
    on E: ETransportSecurityError do
      raise EHTTPError.Create(E.Message);
  end;
end;

function THTTPConnection.ReceiveNow(var ABuffer: TBytes): Integer;
begin
  try
    Result := TransportSecurityReadNow(FTransport, ABuffer);
  except
    on E: ETransportSecurityError do
      raise EHTTPError.Create(E.Message);
  end;
end;

procedure THTTPConnection.WaitUntilReady(const ARead, AWrite: Boolean;
  const AMilliseconds: Integer);
begin
  { A failure shows in the call that follows. }
  PollSocketOnce(FSocket, ARead, AWrite, AMilliseconds);
end;

procedure THTTPConnection.ShutDown;
const
  { SHUT_RDWR in POSIX, SD_BOTH in Winsock. }
  BOTH_DIRECTIONS = 2;
begin
  {$IFDEF UNIX}
  fpShutdown(FSocket, BOTH_DIRECTIONS);
  {$ENDIF}
  {$IFDEF MSWINDOWS}
  WinSock2.shutdown(FSocket, BOTH_DIRECTIONS);
  {$ENDIF}
end;

end.
