unit HTTPClient;

// Minimal HTTP/1.1 client built on raw BSD sockets.
// Supports GET, HEAD, POST, PUT, PATCH, DELETE and OPTIONS over HTTP and HTTPS.
// Cross-platform: Unix (macOS, Linux) and Windows.
// Designed for synchronous use today with a path to non-blocking I/O later.

{$I Goccia.inc}

interface

uses
  Classes,
  SysUtils,

  HTTPTypes;

type
  // Re-exported wire types — the definitions moved to HTTPTypes so
  // socket-free layers can import them without this unit's platform
  // closure; existing consumers keep naming them through here.
  THTTPHeader = HTTPTypes.THTTPHeader;
  THTTPHeaders = HTTPTypes.THTTPHeaders;
  THTTPResponse = HTTPTypes.THTTPResponse;
  EHTTPError = HTTPTypes.EHTTPError;
  EHTTPDestinationDenied = HTTPTypes.EHTTPDestinationDenied;
  THTTPHostCheck = HTTPTypes.THTTPHostCheck;
  THTTPRequestPolicy = HTTPTypes.THTTPRequestPolicy;
  THTTPExchangeStep = HTTPTypes.THTTPExchangeStep;
  THTTPExchange = HTTPTypes.THTTPExchange;
  THTTPExchangeEvent = HTTPTypes.THTTPExchangeEvent;
  THTTPConnections = HTTPTypes.THTTPConnections;

const
  DEFAULT_MAX_RESPONSE_BODY_BYTES = HTTPTypes.DEFAULT_MAX_RESPONSE_BODY_BYTES;
  HTTP_REQUEST_CANCELLED_MESSAGE = HTTPTypes.HTTP_REQUEST_CANCELLED_MESSAGE;

function HTTPGet(const AURL: string;
  const AHeaders: THTTPHeaders; const AAllowedHosts: TStrings = nil;
  const ATimeoutMilliseconds: Integer = 0): THTTPResponse; overload;
function HTTPGet(const AURL: string;
  const AHeaders: THTTPHeaders; const AAllowedHosts: TStrings;
  const ATimeoutMilliseconds: Integer;
  const APolicy: THTTPRequestPolicy): THTTPResponse; overload;
function HTTPHead(const AURL: string;
  const AHeaders: THTTPHeaders; const AAllowedHosts: TStrings = nil;
  const ATimeoutMilliseconds: Integer = 0): THTTPResponse; overload;
function HTTPHead(const AURL: string;
  const AHeaders: THTTPHeaders; const AAllowedHosts: TStrings;
  const ATimeoutMilliseconds: Integer;
  const APolicy: THTTPRequestPolicy): THTTPResponse; overload;
function HTTPPost(const AURL: string;
  const AHeaders: THTTPHeaders; const ABody: TBytes;
  const AAllowedHosts: TStrings = nil;
  const ATimeoutMilliseconds: Integer = 0): THTTPResponse; overload;
function HTTPPost(const AURL: string;
  const AHeaders: THTTPHeaders; const ABody: TBytes;
  const AAllowedHosts: TStrings;
  const ATimeoutMilliseconds: Integer;
  const APolicy: THTTPRequestPolicy): THTTPResponse; overload;
{ One request with any method the client sends: GET, HEAD, POST, PUT, PATCH,
  DELETE or OPTIONS, in upper case; EHTTPError for another. A GET or HEAD
  request sends no body, whatever ABody holds. OPTIONS is for a host that asks
  a server what it allows, such as a CORS preflight; fetch() refuses it. }
function HTTPRequest(const AMethod, AURL: string;
  const AHeaders: THTTPHeaders; const ABody: TBytes;
  const AAllowedHosts: TStrings;
  const ATimeoutMilliseconds: Integer;
  const APolicy: THTTPRequestPolicy): THTTPResponse;

{ Connections for requests to share (THTTPRequestPolicy.Connections), which the
  caller frees; nil on a target without sockets. }
function CreateHTTPConnections: THTTPConnections;

{ Exposed for testing: the address-classification and resolution steps that
  DoRequest performs between validating a destination and connecting to it. }
function IsPrivateNetworkAddress(const AAddressText: string): Boolean;
function ResolveHostToAddress(const AHost: string): string;
function HTTPURLHost(const AURL: string): string;
function HTTPURLAuditHost(const AURL: string): string;
function WaitForHTTPConnectionWorkers(
  const ATimeoutMilliseconds: Integer): Boolean;

{ The request URL the client sends (WHATWG Fetch, https://fetch.spec.whatwg.org/:
  a request's URL is what the URL Standard's parser returns): an absolute
  http(s) URL parsed and serialized without its fragment, so the scheme and
  host are lowercase and dot segments are removed (https://h/a/./b/../c is
  https://h/a/c), and a domain with a non-ASCII code point takes its UTS #46
  ToASCII form, as new URL() gives it (https://bücher.example/ is
  https://xn--bcher-kva.example/). A domain ToASCII refuses keeps its code
  points, for the client to refuse. Anything else the URL Standard's parser
  refuses, a URL with a control character and a scheme other than http and
  https come back as given, for the client's own checks to refuse or accept
  as before. Host parsing is the engine's (Goccia.URL.Parser). Every request
  and every redirect hop goes through it, and so does a request handed to an
  embedder's transport. }
function NormalizeHTTPRequestURL(const AURL: string): string;

{ Why the client refuses a request's host before it resolves it, in the words it
  fails with, or '' when it would resolve it: an empty host, a scoped IPv6
  literal (with a zone), or a DNS name with a non-ASCII code unit (one UTS #46
  ToASCII refused, as NormalizeHTTPRequestURL converts every other).
  Socket-free, so a layer that hands a request to something other than the
  client (an embedder's fetch transport) refuses the same hosts. }
function HTTPHostRefusal(const AHost: string): string;

{ True for `invalid` and any name under it, in any case and with one trailing
  dot (RFC 6761 section 6.4): names that never exist, which the client answers
  as unresolvable without asking the platform resolver. }
function IsInvalidHostName(const AHost: string): Boolean;

{ A redirect's target (WHATWG Fetch, HTTP-redirect fetch): the Location value
  parsed by the URL Standard's parser with the redirecting response's URL as
  the base, so a relative, ./, ../, absolute-path, query-only and
  scheme-relative Location are resolved against that URL, then serialized
  without its fragment, its host converted as NormalizeHTTPRequestURL
  converts one. Raises EHTTPError when the value does not parse (a
  network error). }
function ResolveHTTPRedirectURL(const ABaseURL, ALocation: string): string;

{ True when two absolute http(s) URLs have the same origin: the same scheme,
  host and port. The comparison the client makes for a redirect hop, which
  sends the caller's Authorization, Cookie and Proxy-Authorization only while
  every hop so far stayed on the request's origin. Exposed for testing. }
function IsSameHTTPOrigin(const AFromURL, AToURL: string): Boolean;

implementation

uses
  SyncObjs,
  Goccia.URL.Parser,

  {$IFDEF UNIX}
  Sockets, BaseUnix,
  {$ENDIF}
  {$IFDEF MSWINDOWS}
  WinSock2,
  {$ENDIF}
  {$IFNDEF GOCCIA_NO_SOCKETS}
  CompressedData,
  ContentCoding,
  HTTP2Connection,
  HTTP2Session,
  HTTPConnection,
  HTTPConnections,
  {$ENDIF}
  Goccia.CriticalSections,
  NetworkAddress,
  NetworkCancellation,
  Goccia.TextEncoding,
  Goccia.TimingUtils,
  TransportSecurity;

const
  HTTP_CONNECTION_WORKER_STACK_SIZE = 1024 * 1024;
  MAX_HTTP_CONNECTION_WORKERS = 16;
  CONNECT_FALLBACK_NANOSECONDS = 250 * 1000000; // RFC 8305 section 8
  MAX_REDIRECTS = 20;
  { The name HTTP/1.1 has in a TLS handshake (ALPN). }
  HTTP1_PROTOCOL_IDENTIFIER = 'http/1.1';
  HTTP2_RESPONSE_PROTOCOL = 'HTTP/2';
  { How often a request that HTTP/2 servers refused is sent again. A server
    that limits the requests at once may refuse several times, as its limit is
    known only once it answers. }
  REFUSED_RETRIES_MAXIMUM = 5;
  REDIRECT_MODE_ERROR_MESSAGE =
    'redirect refused: the request''s redirect mode is "error"';
  REDIRECT_LIMIT_ERROR_MESSAGE =
    'redirect limit exceeded: more than %d redirects';
  { RFC 6761 sections 6.3 and 6.4 }
  LOCALHOST_DOMAIN = 'localhost';
  INVALID_DOMAIN = 'invalid';
  INVALID_NAME_REFUSAL =
    'Failed to resolve host: %s (an .invalid name never resolves)';
  {$IFDEF GOCCIA_NO_SOCKETS}
  { a build for a host without sockets (WASI preview 1) }
  NO_SOCKETS_MESSAGE =
    'Failed to connect to host: %s (this build has no network sockets)';
  {$ENDIF}
  CRLF = #13#10;
  RECV_BUF_SIZE = 8192;

{$IFNDEF GOCCIA_NO_SOCKETS}
type
  // THTTPParsedURL and ParseHTTPURL now live in HTTPTypes (socket-free) so the
  // fetch builtin's host validation and the Lakon WASM lane can canonicalize a
  // URL without this unit's socket closure. Named here through the used unit.
  THTTPAddress = record
    IP: TNetworkAddress;
    ScopeID: Cardinal;
    Text: string;
  end;
  THTTPAddresses = array of THTTPAddress;

  THTTPConnectionState = class
  private
    FAbandoned: Boolean;
    FCompleted: Boolean;
    FErrorMessage: string;
    FEvent: TEvent;
    FLock: TGocciaCriticalSection;
    FRefCount: Integer;
    FSocket: TSocket;
    FConnectedIndex: Integer;
  public
    constructor Create;
    destructor Destroy; override;

    procedure AddRef;
    procedure Complete(const ASocket: TSocket; const AConnectedIndex: Integer;
      const AErrorMessage: string);
    procedure Release;
    function TakeResult(out ASocket: TSocket; out AConnectedIndex: Integer;
      out AErrorMessage: string): Boolean;
    function TryAbandon: Boolean;
    function WaitFor(const ATimeoutMilliseconds: Integer): TWaitResult;
  end;

  THTTPConnectionWorker = class(TThread)
  private
    FHost: string;
    FAddresses: THTTPAddresses;
    FPort: Integer;
    FState: THTTPConnectionState;
    FDeadlineNs: Int64;
    FCancellation: TNetworkCancellation;
    FWorkerSlotAcquired: Boolean;
  protected
    procedure Execute; override;
  public
    constructor Create(const AHost: string; const APort: Integer;
      const AAddresses: THTTPAddresses; const ADeadlineNs: Int64;
      const AState: THTTPConnectionState;
      const ACancellation: TNetworkCancellation);
    destructor Destroy; override;
  end;

var
  GHTTPConnectionWorkerCount: Integer = 0;

{ Use the host resolver so DNS, /etc/hosts and NSS all follow the same
  configuration as other programs. The field order follows the platform ABI. }
type
  PHTTPAddrInfo = ^THTTPAddrInfo;
  {$IFDEF FPC}
  {$PUSH}
  {$PACKRECORDS C}
  {$ENDIF}
  THTTPAddrInfo = record
    ai_flags: Integer;
    ai_family: Integer;
    ai_socktype: Integer;
    ai_protocol: Integer;
    {$IFDEF MSWINDOWS}
    ai_addrlen: NativeUInt;
    {$ELSE}
    ai_addrlen: TSockLen;
    {$ENDIF}
    {$IF DEFINED(LINUX)}
    ai_addr: PSockAddr;
    ai_canonname: PAnsiChar;
    {$ELSEIF DEFINED(MSWINDOWS) OR DEFINED(DARWIN) OR DEFINED(FREEBSD)}
    ai_canonname: PAnsiChar;
    ai_addr: PSockAddr;
    {$ELSE}
      {$ERROR Declare this host's struct addrinfo field order in HTTPClient}
    {$ENDIF}
    ai_next: PHTTPAddrInfo;
  end;
  {$IFDEF FPC}
  {$POP}
  {$ENDIF}

{$IFDEF UNIX}
type
  TSocketAddress4 = TInetSockAddr;
  PSocketAddress4 = ^TSocketAddress4;
  TSocketAddress6 = TInetSockAddr6;
  PSocketAddress6 = ^TSocketAddress6;

function HostGetAddrInfo(ANodeName, AServName: PAnsiChar;
  AHints: PHTTPAddrInfo; out ARes: PHTTPAddrInfo): Integer; cdecl;
  external 'c' name 'getaddrinfo';
procedure HostFreeAddrInfo(AInfo: PHTTPAddrInfo); cdecl;
  external 'c' name 'freeaddrinfo';
function HostGaiStrError(ACode: Integer): PAnsiChar; cdecl;
  external 'c' name 'gai_strerror';
function HostInetNtop(AFamily: Integer; ASource: Pointer;
  ADestination: PAnsiChar; ASize: TSockLen): PAnsiChar; cdecl;
  external 'c' name 'inet_ntop';
{$ENDIF}

{$IFDEF MSWINDOWS}
type
  TSocketAddress4 = TSockAddrIn;
  PSocketAddress4 = ^TSocketAddress4;
  TSocketAddress6 = TSockAddrIn6;
  PSocketAddress6 = ^TSocketAddress6;

const
  POLL_FAILED = $0007; // POLLERR, POLLHUP or POLLNVAL

function HostGetAddrInfo(ANodeName, AServName: PAnsiChar;
  AHints: PHTTPAddrInfo; out ARes: PHTTPAddrInfo): Integer; stdcall;
  external 'ws2_32.dll' name 'getaddrinfo';
procedure HostFreeAddrInfo(AInfo: PHTTPAddrInfo); stdcall;
  external 'ws2_32.dll' name 'freeaddrinfo';
function HostInetNtop(AFamily: Integer; ASource: Pointer;
  ADestination: PAnsiChar; ASize: NativeUInt): PAnsiChar; stdcall;
  external 'ws2_32.dll' name 'inet_ntop';
{ Delphi's RTL wrapper takes a sockaddr record. Import the native
  pointer ABI so the kernel gets the whole IPv6 address and its length. }
function HostConnect(ASocket: TSocket; AAddress: PSockAddr;
  ALength: Integer): Integer; stdcall;
  external 'ws2_32.dll' name 'connect';

var
  GWinSockInitialized: Boolean = False;

procedure EnsureWinSockInit;
var
  WSAData: TWSAData;
begin
  if GWinSockInitialized then Exit;
  if WSAStartup($0202, WSAData) <> 0 then
    raise EHTTPError.Create('WSAStartup failed');
  GWinSockInitialized := True;
end;
{$ENDIF}

{$ENDIF GOCCIA_NO_SOCKETS}

// ---------------------------------------------------------------------------
// URL parsing (ParseHTTPURL) lives in HTTPTypes so socket-free layers can use
// it; named here through the used unit.
// ---------------------------------------------------------------------------

// Re-exported from HTTPTypes so existing HTTPClient consumers keep naming
// these unchanged; the socket-free implementations live there.
function HTTPURLHost(const AURL: string): string;
begin
  Result := HTTPTypes.HTTPURLHost(AURL);
end;

function HTTPURLAuditHost(const AURL: string): string;
begin
  Result := HTTPTypes.HTTPURLAuditHost(AURL);
end;

{$IFNDEF GOCCIA_NO_SOCKETS}
// ---------------------------------------------------------------------------
// Socket connect (cross-platform)
// ---------------------------------------------------------------------------

{$IFDEF UNIX}
{ Darwin and the BSDs raise SIGPIPE for a write to a reset connection unless
  the socket says not to, and SecureTransport and OpenSSL write to the
  socket themselves. Linux has no such option; it sends with MSG_NOSIGNAL
  and runs OpenSSL with SIGPIPE blocked on the thread (TransportSecurity). }
{$IF DEFINED(DARWIN) OR DEFINED(FREEBSD)}
const
  {$IFDEF DARWIN}
  SO_NOSIGPIPE = $1022;
  {$ELSE}
  SO_NOSIGPIPE = $800;
  {$ENDIF}
{$IFEND}

procedure DisableSocketSigPipe(const ASocket: TSocket);
{$IF DEFINED(DARWIN) OR DEFINED(FREEBSD)}
var
  Enabled: Integer;
begin
  Enabled := 1;
  fpSetSockOpt(ASocket, SOL_SOCKET, SO_NOSIGPIPE, @Enabled, SizeOf(Enabled));
end;
{$ELSE}
begin
end;
{$IFEND}

procedure ConfigureSocketTimeout(const ASocket: TSocket;
  const ATimeoutMilliseconds: Integer);
var
  Timeout: TTimeVal;
begin
  Timeout.tv_sec := ATimeoutMilliseconds div 1000;
  Timeout.tv_usec := (ATimeoutMilliseconds mod 1000) * 1000;
  fpSetSockOpt(ASocket, SOL_SOCKET, SO_RCVTIMEO, @Timeout,
    SizeOf(Timeout));
  fpSetSockOpt(ASocket, SOL_SOCKET, SO_SNDTIMEO, @Timeout,
    SizeOf(Timeout));
end;

{$ENDIF}

{$IFDEF MSWINDOWS}
procedure ConfigureSocketTimeout(const ASocket: TSocket;
  const ATimeoutMilliseconds: Integer);
var
  Timeout: LongInt;
begin
  Timeout := ATimeoutMilliseconds;
  WinSock2.setsockopt(ASocket, SOL_SOCKET, SO_RCVTIMEO,
    PAnsiChar(@Timeout), SizeOf(Timeout));
  WinSock2.setsockopt(ASocket, SOL_SOCKET, SO_SNDTIMEO,
    PAnsiChar(@Timeout), SizeOf(Timeout));
end;

{$ENDIF}

// ---------------------------------------------------------------------------
// Platform-neutral socket I/O wrappers
// ---------------------------------------------------------------------------

function SocketSend(const ASock: TSocket; const ABuf: Pointer;
  const ALen: Integer): Integer; {$IFDEF FPC}inline;{$ENDIF}
begin
  {$IFDEF UNIX}
  { MSG_NOSIGNAL (Linux) makes a send to a peer that reset the connection
    fail with EPIPE instead of ending the process with SIGPIPE; Darwin and
    the BSDs get SO_NOSIGPIPE on the socket in ConnectSocketBlocking. }
  {$IFDEF LINUX}
  Result := fpSend(ASock, ABuf, ALen, MSG_NOSIGNAL);
  {$ELSE}
  Result := fpSend(ASock, ABuf, ALen, 0);
  {$ENDIF}
  {$ENDIF}
  {$IFDEF MSWINDOWS}
  Result := WinSock2.send(ASock, ABuf^, ALen, 0);
  {$ENDIF}
end;

function SocketRecv(const ASock: TSocket; const ABuf: Pointer;
  const ALen: Integer): Integer; {$IFDEF FPC}inline;{$ENDIF}
begin
  {$IFDEF UNIX}
  Result := fpRecv(ASock, ABuf, ALen, 0);
  {$ENDIF}
  {$IFDEF MSWINDOWS}
  Result := WinSock2.recv(ASock, ABuf^, ALen, 0);
  {$ENDIF}
end;

type
  TSocketReadFailure = (srfOther, srfInterrupted, srfTimedOut);

{ Why the SocketRecv that just returned a negative count failed. Call it
  before anything else can replace the thread's last socket error. }
function LastSocketReadFailure: TSocketReadFailure;
begin
  Result := srfOther;
  {$IFDEF UNIX}
  case fpGetErrNo of
    ESysEINTR:
      Result := srfInterrupted;
    ESysEAGAIN:
      Result := srfTimedOut;
  end;
  {$ENDIF}
  {$IFDEF MSWINDOWS}
  case WSAGetLastError of
    WSAEINTR:
      Result := srfInterrupted;
    WSAETIMEDOUT:
      Result := srfTimedOut;
  end;
  {$ENDIF}
end;

function InvalidHTTPSocket: TSocket; {$IFDEF FPC}inline;{$ENDIF}
begin
  {$IFDEF UNIX}
  Result := -1;
  {$ENDIF}
  {$IFDEF MSWINDOWS}
  Result := INVALID_SOCKET;
  {$ENDIF}
end;

function IsValidHTTPSocket(const ASocket: TSocket): Boolean; {$IFDEF FPC}inline;{$ENDIF}
begin
  {$IFDEF UNIX}
  Result := ASocket >= 0;
  {$ENDIF}
  {$IFDEF MSWINDOWS}
  Result := ASocket <> INVALID_SOCKET;
  {$ENDIF}
end;

function SocketErrorCode: Integer;
begin
  {$IFDEF UNIX}
  Result := fpGetErrNo;
  {$ENDIF}
  {$IFDEF MSWINDOWS}
  Result := WSAGetLastError;
  {$ENDIF}
end;

function SocketFamily(const AAddress: THTTPAddress): Integer;
begin
  if AAddress.IP.Family = nafIPv4 then
    Result := AF_INET
  else
    Result := AF_INET6;
end;

function ConnectToAddress(const ASocket: TSocket;
  const AAddress: THTTPAddress; const APort: Integer): Integer;
var
  IPv4SocketAddress: TSocketAddress4;
  IPv6SocketAddress: TSocketAddress6;
  SockAddr: PSockAddr;
  AddrLength: Integer;
begin
  if AAddress.IP.Family = nafIPv4 then
  begin
    FillChar(IPv4SocketAddress, SizeOf(IPv4SocketAddress), 0);
    {$IF DEFINED(DARWIN) OR DEFINED(FREEBSD)}
    IPv4SocketAddress.sin_len := SizeOf(IPv4SocketAddress);
    {$IFEND}
    IPv4SocketAddress.sin_family := AF_INET;
    IPv4SocketAddress.sin_port := htons(APort);
    Move(AAddress.IP.Bytes[0], IPv4SocketAddress.sin_addr, 4);
    SockAddr := PSockAddr(@IPv4SocketAddress);
    AddrLength := SizeOf(IPv4SocketAddress);
  end
  else
  begin
    FillChar(IPv6SocketAddress, SizeOf(IPv6SocketAddress), 0);
    {$IF DEFINED(DARWIN) OR DEFINED(FREEBSD)}
    IPv6SocketAddress.sin6_len := SizeOf(IPv6SocketAddress);
    {$IFEND}
    IPv6SocketAddress.sin6_family := AF_INET6;
    IPv6SocketAddress.sin6_port := htons(APort);
    IPv6SocketAddress.sin6_scope_id := AAddress.ScopeID;
    Move(AAddress.IP.Bytes[0], IPv6SocketAddress.sin6_addr, 16);
    SockAddr := PSockAddr(@IPv6SocketAddress);
    AddrLength := SizeOf(IPv6SocketAddress);
  end;
  {$IFDEF UNIX}
  Result := fpConnect(ASocket, SockAddr, AddrLength);
  {$ENDIF}
  {$IFDEF MSWINDOWS}
  Result := HostConnect(ASocket, SockAddr, AddrLength);
  {$ENDIF}
end;

function SetSocketBlocking(const ASocket: TSocket;
  const ABlocking: Boolean): Boolean;
var
  {$IFDEF UNIX}
  Flags: Integer;
  {$ENDIF}
  {$IFDEF MSWINDOWS}
  NonBlocking: u_long;
  {$ENDIF}
begin
  {$IFDEF UNIX}
  Flags := fpFcntl(ASocket, F_GETFL, 0);
  if Flags < 0 then
    Exit(False);
  if ABlocking then
    Flags := Flags and not O_NONBLOCK
  else
    Flags := Flags or O_NONBLOCK;
  Result := fpFcntl(ASocket, F_SETFL, Flags) = 0;
  {$ENDIF}
  {$IFDEF MSWINDOWS}
  NonBlocking := Ord(not ABlocking);
  Result := WinSock2.ioctlsocket(ASocket, LongInt(FIONBIO), NonBlocking) = 0;
  {$ENDIF}
end;

function OpenConnectSocket(const AAddress: THTTPAddress): TSocket;
var
  NoDelay: Integer;
begin
  NoDelay := 1;
  {$IFDEF UNIX}
  Result := fpSocket(SocketFamily(AAddress), SOCK_STREAM, IPPROTO_TCP);
  if not IsValidHTTPSocket(Result) then
    Exit;
  DisableSocketSigPipe(Result);
  { Avoid delaying the request behind the TLS handshake's last flight. }
  fpSetSockOpt(Result, IPPROTO_TCP, TCP_NODELAY, @NoDelay, SizeOf(NoDelay));
  {$ENDIF}
  {$IFDEF MSWINDOWS}
  Result := WinSock2.socket(SocketFamily(AAddress), SOCK_STREAM, IPPROTO_TCP);
  if not IsValidHTTPSocket(Result) then
    Exit;
  WinSock2.setsockopt(Result, IPPROTO_TCP, TCP_NODELAY,
    PAnsiChar(@NoDelay), SizeOf(NoDelay));
  {$ENDIF}
end;

function ConnectionSocketError(const ASocket: TSocket): Integer;
var
  Size: {$IFDEF UNIX}TSockLen{$ELSE}LongInt{$ENDIF};
begin
  Result := 0;
  Size := SizeOf(Result);
  {$IFDEF UNIX}
  if fpGetSockOpt(ASocket, SOL_SOCKET, SO_ERROR, @Result, @Size) <> 0 then
    Result := SocketErrorCode;
  {$ENDIF}
  {$IFDEF MSWINDOWS}
  if WinSock2.getsockopt(ASocket, SOL_SOCKET, SO_ERROR, PAnsiChar(@Result),
      Size) <> 0 then
    Result := SocketErrorCode;
  {$ENDIF}
end;

function SocketConnectInProgress(const AError: Integer): Boolean;
begin
  {$IFDEF UNIX}
  Result := AError = ESysEINPROGRESS;
  {$ENDIF}
  {$IFDEF MSWINDOWS}
  Result := AError = WSAEWOULDBLOCK;
  {$ENDIF}
end;

{ Keep the resolver's first choice, then alternate families while both have
  candidates. Preserve the resolver's order within a family. A pending
  connection stays in the race as the next one starts. }
function ConnectionOrder(const AAddresses: THTTPAddresses): TArray<Integer>;
var
  Next: array[TNetworkAddressFamily] of Integer;
  Family: TNetworkAddressFamily;
  I: Integer;
begin
  SetLength(Result, Length(AAddresses));
  Next[nafIPv4] := 0;
  Next[nafIPv6] := 0;
  Family := AAddresses[0].IP.Family;
  for I := 0 to High(Result) do
  begin
    while (Next[Family] < Length(AAddresses)) and
      (AAddresses[Next[Family]].IP.Family <> Family) do
      Inc(Next[Family]);
    if Next[Family] = Length(AAddresses) then
    begin
      Family := TNetworkAddressFamily(1 - Ord(Family));
      while AAddresses[Next[Family]].IP.Family <> Family do
        Inc(Next[Family]);
    end;
    Result[I] := Next[Family];
    Inc(Next[Family]);
    Family := TNetworkAddressFamily(1 - Ord(Family));
  end;
end;

{ Races connections to AAddresses (RFC 8305) until one connects, every one
  failed, the deadline (0: none) passed or ACancellation (nil: none) is
  cancelled. With a cancellation no poll lasts longer than
  NETWORK_CANCELLATION_POLL_MILLISECONDS, so a cancelled attempt closes its
  sockets and raises within one. }
function ConnectSocketBlocking(const AHost: string; const APort: Integer;
  const AAddresses: THTTPAddresses; const ADeadlineNs: Int64;
  const ACancellation: TNetworkCancellation;
  out AConnectedIndex: Integer): TSocket;
var
  Order, PendingIndices: TArray<Integer>;
  Pending: array of TSocketPollDescriptor;
  Sock: TSocket;
  NowNs, NextAttemptNs, WakeNs, DelayNs: Int64;
  I, Next, Count, AddressIndex, LastAddressIndex, LastError, PollForMs, PollResult: Integer;
  Endpoint: string;

  function TakeSocket(const ASocket: TSocket;
    const AAddressIndex: Integer): TSocket;
  begin
    if not SetSocketBlocking(ASocket, True) then
      raise EHTTPError.Create('Failed to restore blocking socket');
    AConnectedIndex := AAddressIndex;
    Result := ASocket;
  end;

begin
  {$IFDEF MSWINDOWS}
  EnsureWinSockInit;
  {$ENDIF}
  Order := ConnectionOrder(AAddresses);
  SetLength(Pending, Length(Order));
  SetLength(PendingIndices, Length(Order));
  Count := 0;
  Next := 0;
  NextAttemptNs := 0;
  LastAddressIndex := 0;
  LastError := 0;
  try
    while (Next < Length(Order)) or (Count > 0) do
    begin
      if NetworkCancelled(ACancellation) then
        raise EHTTPError.Create(HTTP_REQUEST_CANCELLED_MESSAGE);
      NowNs := GetNanoseconds;
      if (ADeadlineNs <> 0) and (NowNs >= ADeadlineNs) then
        raise EHTTPError.Create(HTTP_REQUEST_TIMED_OUT_MESSAGE);
      if (Next < Length(Order)) and (NowNs >= NextAttemptNs) then
      begin
        AddressIndex := Order[Next];
        Inc(Next);
        Sock := OpenConnectSocket(AAddresses[AddressIndex]);
        if not IsValidHTTPSocket(Sock) then
        begin
          LastAddressIndex := AddressIndex;
          LastError := SocketErrorCode;
          Continue;
        end;
        try
          if not SetSocketBlocking(Sock, False) then
          begin
            LastAddressIndex := AddressIndex;
            LastError := SocketErrorCode;
            Continue;
          end;
          if ConnectToAddress(Sock, AAddresses[AddressIndex], APort) = 0 then
          begin
            Result := TakeSocket(Sock, AddressIndex);
            Sock := InvalidHTTPSocket;
            Exit;
          end;
          LastAddressIndex := AddressIndex;
          LastError := SocketErrorCode;
          if SocketConnectInProgress(LastError) then
          begin
            Pending[Count].fd := Sock;
            Pending[Count].events := SOCKET_POLL_WRITABLE;
            Pending[Count].revents := 0;
            PendingIndices[Count] := AddressIndex;
            Inc(Count);
            Sock := InvalidHTTPSocket;
            NowNs := GetNanoseconds;
            DelayNs := CONNECT_FALLBACK_NANOSECONDS;
            if (ADeadlineNs <> 0) and
               ((ADeadlineNs - NowNs) div 2 < DelayNs) then
              DelayNs := (ADeadlineNs - NowNs) div 2;
            NextAttemptNs := NowNs + DelayNs;
          end;
        finally
          if IsValidHTTPSocket(Sock) then
            CloseHTTPSocket(Sock);
        end;
        Continue;
      end;

      WakeNs := ADeadlineNs;
      if (Next < Length(Order)) and
         ((WakeNs = 0) or (NextAttemptNs < WakeNs)) then
        WakeNs := NextAttemptNs;
      PollForMs := -1;
      if WakeNs <> 0 then
      begin
        DelayNs := WakeNs - NowNs;
        if DelayNs <= 0 then
          Continue;
        PollForMs := Integer((DelayNs + 999999) div 1000000);
      end;
      PollForMs := Integer(CancellableWaitMilliseconds(ACancellation,
        PollForMs));
      PollResult := PollSockets(Pending, Count, PollForMs);
      if PollResult < 0 then
        raise EHTTPError.CreateFmt('Failed to wait for a connection to %s:%d (%s)',
          [AHost, APort, SysErrorMessage(SocketErrorCode)]);
      if PollResult = 0 then
        Continue;
      for I := Count - 1 downto 0 do
      begin
        if Pending[I].revents = 0 then
          Continue;
        LastAddressIndex := PendingIndices[I];
        LastError := ConnectionSocketError(Pending[I].fd);
        if (LastError = 0) and
           ((Pending[I].revents and SOCKET_POLL_WRITABLE) <> 0) then
        begin
          {$IFDEF MSWINDOWS}
          { Windows may report POLLOUT alongside errors for a failed connect. }
          if (Pending[I].revents and POLL_FAILED) <> 0 then
            LastError := WSAECONNREFUSED
          else
          {$ENDIF}
          begin
            Result := TakeSocket(Pending[I].fd, PendingIndices[I]);
            Pending[I].fd := InvalidHTTPSocket;
            Exit;
          end;
        end;
        CloseHTTPSocket(Pending[I].fd);
        Dec(Count);
        Pending[I] := Pending[Count];
        PendingIndices[I] := PendingIndices[Count];
        { A failed attempt need not wait for the stagger timer. }
        NextAttemptNs := 0;
      end;
    end;
  finally
    for I := 0 to Count - 1 do
      if IsValidHTTPSocket(Pending[I].fd) then
        CloseHTTPSocket(Pending[I].fd);
  end;
  Endpoint := AAddresses[LastAddressIndex].Text;
  if Pos(':', Endpoint) > 0 then
    Endpoint := '[' + Endpoint + ']';
  raise EHTTPError.CreateFmt('Failed to connect to %s:%d (%s)',
    [Endpoint, APort, SysErrorMessage(LastError)]);
end;

function TryAcquireHTTPConnectionWorker: Boolean;
begin
  Result := AtomicIncrementInt32(GHTTPConnectionWorkerCount) <=
    MAX_HTTP_CONNECTION_WORKERS;
  if not Result then
    AtomicDecrementInt32(GHTTPConnectionWorkerCount);
end;

procedure ReleaseHTTPConnectionWorker;
begin
  AtomicDecrementInt32(GHTTPConnectionWorkerCount);
end;

function WaitForHTTPConnectionWorkers(
  const ATimeoutMilliseconds: Integer): Boolean;
var
  DeadlineNanoseconds: Int64;
begin
  DeadlineNanoseconds := GetNanoseconds +
    Int64(ATimeoutMilliseconds) * 1000000;
  repeat
    ReadMemoryBarrier;
    if GHTTPConnectionWorkerCount = 0 then
      Exit(True);
    Sleep(1);
  until GetNanoseconds >= DeadlineNanoseconds;
  ReadMemoryBarrier;
  Result := GHTTPConnectionWorkerCount = 0;
end;

{ THTTPConnectionState }

constructor THTTPConnectionState.Create;
begin
  inherited;
  FSocket := InvalidHTTPSocket;
  CriticalSectionInit(FLock);
  FEvent := TEvent.Create(nil, True, False, '');
  FRefCount := 1;
end;

destructor THTTPConnectionState.Destroy;
begin
  if IsValidHTTPSocket(FSocket) then
    CloseHTTPSocket(FSocket);
  FEvent.Free;
  CriticalSectionDone(FLock);
  inherited;
end;

procedure THTTPConnectionState.AddRef;
begin
  AtomicIncrementInt32(FRefCount);
end;

procedure THTTPConnectionState.Release;
begin
  if AtomicDecrementInt32(FRefCount) = 0 then
    Free;
end;

procedure THTTPConnectionState.Complete(const ASocket: TSocket;
  const AConnectedIndex: Integer; const AErrorMessage: string);
var
  CloseSocketAfterCompletion: Boolean;
begin
  CloseSocketAfterCompletion := False;
  CriticalSectionEnter(FLock);
  try
    FCompleted := True;
    if FAbandoned then
      CloseSocketAfterCompletion := IsValidHTTPSocket(ASocket)
    else
    begin
      FSocket := ASocket;
      FConnectedIndex := AConnectedIndex;
      FErrorMessage := AErrorMessage;
    end;
  finally
    CriticalSectionLeave(FLock);
  end;
  if CloseSocketAfterCompletion then
    CloseHTTPSocket(ASocket);
  FEvent.SetEvent;
end;

function THTTPConnectionState.TakeResult(out ASocket: TSocket;
  out AConnectedIndex: Integer; out AErrorMessage: string): Boolean;
begin
  ASocket := InvalidHTTPSocket;
  AConnectedIndex := -1;
  AErrorMessage := '';
  CriticalSectionEnter(FLock);
  try
    Result := FCompleted and not FAbandoned;
    if Result then
    begin
      ASocket := FSocket;
      AConnectedIndex := FConnectedIndex;
      FSocket := InvalidHTTPSocket;
      AErrorMessage := FErrorMessage;
    end;
  finally
    CriticalSectionLeave(FLock);
  end;
end;

function THTTPConnectionState.TryAbandon: Boolean;
begin
  CriticalSectionEnter(FLock);
  try
    Result := not FCompleted;
    if Result then
      FAbandoned := True;
  finally
    CriticalSectionLeave(FLock);
  end;
end;

function THTTPConnectionState.WaitFor(
  const ATimeoutMilliseconds: Integer): TWaitResult;
begin
  Result := FEvent.WaitFor(ATimeoutMilliseconds);
end;

{ THTTPConnectionWorker }

constructor THTTPConnectionWorker.Create(const AHost: string;
  const APort: Integer; const AAddresses: THTTPAddresses;
  const ADeadlineNs: Int64; const AState: THTTPConnectionState;
  const ACancellation: TNetworkCancellation);
begin
  {$IFDEF FPC}
  inherited Create(True, HTTP_CONNECTION_WORKER_STACK_SIZE);
  {$ELSE}
  inherited Create(True);
  {$ENDIF}
  FreeOnTerminate := True;
  if not TryAcquireHTTPConnectionWorker then
    raise EHTTPError.Create('HTTP connection worker limit exceeded');
  FWorkerSlotAcquired := True;
  FHost := AHost;
  FPort := APort;
  FAddresses := AAddresses;
  FDeadlineNs := ADeadlineNs;
  FState := AState;
  FState.AddRef;
  { The attempt can outlive the request that started it by one poll: it
    keeps the cancellation until it ends. }
  FCancellation := ACancellation;
  if Assigned(FCancellation) then
    FCancellation.AddReference;
end;

destructor THTTPConnectionWorker.Destroy;
begin
  if Assigned(FState) then
    FState.Release;
  if Assigned(FCancellation) then
    FCancellation.Release;
  if FWorkerSlotAcquired then
    ReleaseHTTPConnectionWorker;
  inherited;
end;

procedure THTTPConnectionWorker.Execute;
var
  ErrorMessage: string;
  Socket: TSocket;
  ConnectedIndex: Integer;
begin
  ConnectedIndex := -1;
  ErrorMessage := '';
  Socket := InvalidHTTPSocket;
  try
    try
      Socket := ConnectSocketBlocking(FHost, FPort, FAddresses, FDeadlineNs,
        FCancellation, ConnectedIndex);
    except
      on E: Exception do
        ErrorMessage := E.Message;
    end;
    { The slot goes back before the waiter learns the outcome: a request it
      ends, such as a cancelled one, frees its own slot for the next request,
      which must find this one free too. }
    if FWorkerSlotAcquired then
    begin
      FWorkerSlotAcquired := False;
      ReleaseHTTPConnectionWorker;
    end;
    FState.Complete(Socket, ConnectedIndex, ErrorMessage);
  except
    if IsValidHTTPSocket(Socket) then
      CloseHTTPSocket(Socket);
  end;
end;

function ConnectSocket(const AHost: string; const APort: Integer;
  const AAddresses: THTTPAddresses; const ADeadlineNs: Int64;
  const ATimeoutMilliseconds: Integer;
  const ACancellation: TNetworkCancellation;
  out AConnectedIndex: Integer): TSocket;
var
  ErrorMessage: string;
  State: THTTPConnectionState;
  WaitResult: TWaitResult;
  Worker: THTTPConnectionWorker;
begin
  if ATimeoutMilliseconds <= 0 then
    Exit(ConnectSocketBlocking(AHost, APort, AAddresses, ADeadlineNs,
      ACancellation, AConnectedIndex));

  State := THTTPConnectionState.Create;
  Worker := nil;
  try
    Worker := THTTPConnectionWorker.Create(AHost, APort, AAddresses,
      ADeadlineNs, State, ACancellation);
    Worker.Start;
    Worker := nil;

    { A cancellation is not abandoned here: the attempt observes it within
      one poll and completes with its error, having given its worker slot
      back, so the request that starts next finds the slot free. }
    WaitResult := State.WaitFor(ATimeoutMilliseconds);
    if WaitResult = wrTimeout then
    begin
      if State.TryAbandon then
        raise EHTTPError.Create(HTTP_REQUEST_TIMED_OUT_MESSAGE);
    end
    else if WaitResult <> wrSignaled then
      raise EHTTPError.Create('HTTP connection wait failed');

    if not State.TakeResult(Result, AConnectedIndex, ErrorMessage) then
      raise EHTTPError.Create(HTTP_REQUEST_TIMED_OUT_MESSAGE);
    if ErrorMessage <> '' then
      raise EHTTPError.Create(ErrorMessage);
    if not IsValidHTTPSocket(Result) then
      raise EHTTPError.Create('HTTP connection failed');
  finally
    Worker.Free;
    State.Release;
  end;
end;

// ---------------------------------------------------------------------------
// Send / Receive wrappers (unified TLS + plain)
// ---------------------------------------------------------------------------

procedure SendAll(const ASock: TSocket;
  var ATransport: TTransportSecurityConnection;
  const AData: TBytes; const ADeadlineNs: Int64;
  const ACancellation: TNetworkCancellation);
const
  {$IFDEF MSWINDOWS}
  MAX_SEND_CHUNK = 65536;
  {$ELSE}
  MAX_SEND_CHUNK = High(Integer);
  {$ENDIF}
var
  Sent, Total, Len, N: Integer;
begin
  Total := Length(AData);
  Sent := 0;
  while Sent < Total do
  begin
    if NetworkCancelled(ACancellation) then
      raise EHTTPError.Create(HTTP_REQUEST_CANCELLED_MESSAGE);
    if DeadlinePassed(ADeadlineNs) then
      raise EHTTPError.Create(HTTP_REQUEST_TIMED_OUT_MESSAGE);
    Len := Total - Sent;
    if Len > MAX_SEND_CHUNK then
      Len := MAX_SEND_CHUNK;
    if ATransport.Active then
      N := TransportSecurityWrite(ATransport, @AData[Sent], Len)
    else
      N := SocketSendBefore(ASock, @AData[Sent], Len, ADeadlineNs,
        ACancellation);
    if N <= 0 then
    begin
      if NetworkCancelled(ACancellation) then
        raise EHTTPError.Create(HTTP_REQUEST_CANCELLED_MESSAGE);
      if DeadlinePassed(ADeadlineNs) then
        raise EHTTPError.Create(HTTP_REQUEST_TIMED_OUT_MESSAGE);
      raise EHTTPError.Create('Send failed');
    end;
    Inc(Sent, N);
  end;
end;

procedure AppendBytes(var ADestination: TBytes; const ASource: Pointer;
  const ALength: Integer; const AMaxLength: Integer);
var
  DestinationLength: Integer;
begin
  if ALength <= 0 then
    Exit;
  DestinationLength := Length(ADestination);
  if (DestinationLength > AMaxLength - ALength) then
    raise EHTTPError.CreateFmt(HTTP_RESPONSE_LIMIT_MESSAGE, [AMaxLength]);
  SetLength(ADestination, DestinationLength + ALength);
  Move(ASource^, ADestination[DestinationLength], ALength);
end;

function FindCRLF(const ABytes: TBytes): Integer;
var
  I: Integer;
begin
  for I := 0 to Length(ABytes) - 2 do
    if (ABytes[I] = 13) and (ABytes[I + 1] = 10) then
      Exit(I);
  Result := -1;
end;

function FindHeaderTerminator(const ABytes: TBytes): Integer;
var
  I: Integer;
begin
  for I := 0 to Length(ABytes) - 4 do
    if (ABytes[I] = 13) and (ABytes[I + 1] = 10) and
       (ABytes[I + 2] = 13) and (ABytes[I + 3] = 10) then
      Exit(I);
  Result := -1;
end;

{ Each code unit of AText as the byte it stands for (WHATWG Infra's isomorphic
  encode), appended to ABytes: a header's name and value are byte sequences,
  and ValidateHTTPRequestHeaders has refused a code unit above U+00FF. }
procedure AppendIsomorphicEncoded(var ABytes: TBytes; const AText: string);
var
  I, Start: Integer;
begin
  Start := Length(ABytes);
  SetLength(ABytes, Start + Length(AText));
  for I := 1 to Length(AText) do
    ABytes[Start + I - 1] := Byte(Ord(AText[I]));
end;

function IsomorphicDecode(const ABytes: TBytes; const AOffset,
  ALength: Integer): string;
var
  I: Integer;
begin
  if ALength <= 0 then
    Exit('');
  SetLength(Result, ALength);
  for I := 0 to ALength - 1 do
    Result[I + 1] := Char(ABytes[AOffset + I]);
end;

procedure RemoveLeadingBytes(var ABytes: TBytes; const ACount: Integer);
var
  Remaining: Integer;
begin
  if ACount <= 0 then
    Exit;
  if ACount >= Length(ABytes) then
  begin
    SetLength(ABytes, 0);
    Exit;
  end;
  Remaining := Length(ABytes) - ACount;
  Move(ABytes[ACount], ABytes[0], Remaining);
  SetLength(ABytes, Remaining);
end;

function RecvBytes(const ASock: TSocket;
  var ATransport: TTransportSecurityConnection;
  var ABuf: array of Byte; const ALen: Integer): Integer;
begin
  if ATransport.Active then
    Result := TransportSecurityRead(ATransport, ABuf, ALen)
  else
    Result := SocketRecv(ASock, @ABuf[0], ALen);
end;

// ---------------------------------------------------------------------------
// HTTP response parsing
// ---------------------------------------------------------------------------

type
  TRawHTTPResponse = record
    StatusCode: Integer;
    StatusText: string;
    Headers: THTTPHeaders;
    Body: TBytes;
    { The message ended where its framing said and nothing followed it, on
      an HTTP/1.1 connection the server did not close: the connection may
      carry the next request. }
    Reusable: Boolean;
  end;

  { No response came back for the request: the send failed, the connection
    ended or failed before the first byte, or (on a reused connection) what
    arrived is no status line, bytes the previous response left behind.
    RequestWithRedirects makes the hop again only when its connection was
    reused. }
  EHTTPNoResponse = class(EHTTPError);

  { Fills in the THTTPExchange of the hop under way and reports it once what
    it led to is known. Without an event it does nothing. }
  THTTPExchangeRecorder = class
  private
    FOnExchange: THTTPExchangeEvent;
    FExchange: THTTPExchange;
    FStep: THTTPExchangeStep;
    FStepStarted: Int64;
    { A hop has begun and was not reported yet. }
    FActive: Boolean;
  public
    constructor Create(const AOnExchange: THTTPExchangeEvent);

    procedure BeginHop(const AMethod, AURL: string);
    { The hop is made again on a connection of its own. }
    procedure RestartHop;
    { Ends the step under way, if any, and begins AStep. }
    procedure BeginStep(const AStep: THTTPExchangeStep);
    { Ends the step under way, if any: what follows belongs to none. }
    procedure EndStep;
    procedure SetConnection(const AAddress: string; const AReused: Boolean);
    procedure SetRequest(const AHeaders: THTTPHeaders;
      const AHeaderBytes, ABodyBytes: Integer);
    procedure SetResponse(const AProtocol: string;
      const AResponse: TRawHTTPResponse; const AHeaderBytes: Integer);
    { The steps of a request that began to be sent at AStarted and shared its
      connection, from the times its response has (0: not reached). }
    procedure SetSharedSteps(const AStarted: Int64;
      const AResponse: THTTP2Response);
    { The hop's response has been read; ReportHop or FailHop follows. }
    procedure EndHop(const ABodyBytes: Integer);
    { Reports the hop under way, if any. }
    procedure ReportHop;
    { Reports it as the one the request failed at. }
    procedure FailHop(const AError: Exception);
  end;

  { Ends a body's decoding when its request is cancelled or out of time. }
  THTTPDecodingCheck = class
  private
    FCancellation: TNetworkCancellation;
    FDeadlineNanoseconds: Int64;
  public
    constructor Create(const ACancellation: TNetworkCancellation;
      const ADeadlineNanoseconds: Int64);

    procedure Check;
  end;

constructor THTTPExchangeRecorder.Create(
  const AOnExchange: THTTPExchangeEvent);
begin
  inherited Create;
  FOnExchange := AOnExchange;
end;

procedure THTTPExchangeRecorder.BeginHop(const AMethod, AURL: string);
begin
  if not Assigned(FOnExchange) then
    Exit;
  FExchange := Default(THTTPExchange);
  FExchange.Method := AMethod;
  FExchange.URL := AURL;
  FExchange.StartedEpochNanoseconds := GetEpochNanoseconds;
  FExchange.StartedNanoseconds := GetNanoseconds;
  RestartHop;
end;

procedure THTTPExchangeRecorder.RestartHop;
var
  Step: THTTPExchangeStep;
begin
  if not Assigned(FOnExchange) then
    Exit;
  FExchange.RequestHeaders := nil;
  FExchange.RequestHeaderBytes := 0;
  FExchange.RequestBodyBytes := 0;
  FExchange.RemoteAddress := '';
  FExchange.ReusedConnection := False;
  for Step := Low(THTTPExchangeStep) to High(THTTPExchangeStep) do
    FExchange.StepNanoseconds[Step] := HTTP_STEP_NOT_MADE;
  FActive := True;
  FStepStarted := 0;
end;

procedure THTTPExchangeRecorder.EndStep;
begin
  if FStepStarted = 0 then
    Exit;
  FExchange.StepNanoseconds[FStep] := GetNanoseconds - FStepStarted;
  FStepStarted := 0;
end;

procedure THTTPExchangeRecorder.BeginStep(const AStep: THTTPExchangeStep);
begin
  if not FActive then
    Exit;
  EndStep;
  FStep := AStep;
  FStepStarted := GetNanoseconds;
end;

procedure THTTPExchangeRecorder.SetConnection(const AAddress: string;
  const AReused: Boolean);
begin
  if not FActive then
    Exit;
  FExchange.RemoteAddress := AAddress;
  FExchange.ReusedConnection := AReused;
end;

procedure THTTPExchangeRecorder.SetRequest(const AHeaders: THTTPHeaders;
  const AHeaderBytes, ABodyBytes: Integer);
begin
  if not FActive then
    Exit;
  FExchange.RequestHeaders := AHeaders;
  FExchange.RequestHeaderBytes := AHeaderBytes;
  FExchange.RequestBodyBytes := ABodyBytes;
end;

procedure THTTPExchangeRecorder.SetResponse(const AProtocol: string;
  const AResponse: TRawHTTPResponse; const AHeaderBytes: Integer);
begin
  if not FActive then
    Exit;
  FExchange.ResponseProtocol := AProtocol;
  FExchange.StatusCode := AResponse.StatusCode;
  FExchange.StatusText := AResponse.StatusText;
  FExchange.ResponseHeaders := Copy(AResponse.Headers);
  FExchange.ResponseHeaderBytes := AHeaderBytes;
end;

procedure THTTPExchangeRecorder.SetSharedSteps(const AStarted: Int64;
  const AResponse: THTTP2Response);
var
  Answered, Finished, Sent: Int64;
begin
  if not FActive then
    Exit;
  Finished := AResponse.FinishedNanoseconds;
  if Finished = 0 then
    Finished := GetNanoseconds;
  Answered := AResponse.AnsweredNanoseconds;
  Sent := AResponse.SentNanoseconds;
  { A server may answer before it has read the whole request. }
  if (Answered <> 0) and ((Sent = 0) or (Sent > Answered)) then
    Sent := Answered;
  if Sent = 0 then
    FExchange.StepNanoseconds[hesSend] := Finished - AStarted
  else
  begin
    FExchange.StepNanoseconds[hesSend] := Sent - AStarted;
    if Answered = 0 then
      FExchange.StepNanoseconds[hesWait] := Finished - Sent
    else
    begin
      FExchange.StepNanoseconds[hesWait] := Answered - Sent;
      FExchange.StepNanoseconds[hesReceive] := Finished - Answered;
    end;
  end;
end;

procedure THTTPExchangeRecorder.EndHop(const ABodyBytes: Integer);
begin
  if not FActive then
    Exit;
  EndStep;
  FExchange.ResponseBodyBytes := ABodyBytes;
  FExchange.FinishedNanoseconds := GetNanoseconds;
end;

procedure THTTPExchangeRecorder.ReportHop;
begin
  if not FActive then
    Exit;
  FActive := False;
  FOnExchange(FExchange);
end;

procedure THTTPExchangeRecorder.FailHop(const AError: Exception);
begin
  if not FActive then
    Exit;
  EndStep;
  if FExchange.FinishedNanoseconds = 0 then
    FExchange.FinishedNanoseconds := GetNanoseconds;
  FExchange.Error := AError.Message;
  if AError is EHTTPDestinationDenied then
    FExchange.DeniedScope := EHTTPDestinationDenied(AError).Scope;
  ReportHop;
end;

constructor THTTPDecodingCheck.Create(
  const ACancellation: TNetworkCancellation;
  const ADeadlineNanoseconds: Int64);
begin
  inherited Create;
  FCancellation := ACancellation;
  FDeadlineNanoseconds := ADeadlineNanoseconds;
end;

procedure THTTPDecodingCheck.Check;
begin
  if NetworkCancelled(FCancellation) then
    raise EHTTPError.Create(HTTP_REQUEST_CANCELLED_MESSAGE);
  if DeadlinePassed(FDeadlineNanoseconds) then
    raise EHTTPError.Create(HTTP_REQUEST_TIMED_OUT_MESSAGE);
end;

function FindHeaderValue(const AHeaders: THTTPHeaders;
  const AName: string): string;
var
  I: Integer;
  Lower: string;
begin
  Result := '';
  Lower := LowerCase(AName);
  for I := 0 to High(AHeaders) do
    if AHeaders[I].Name = Lower then
    begin
      Result := AHeaders[I].Value;
      Exit;
    end;
end;

const
  MALFORMED_CHUNK_ERROR = 'Invalid HTTP response: malformed chunked body';
  NO_HEADER_TERMINATOR_ERROR = 'Invalid HTTP response: no header terminator';
  UNASKED_UPGRADE_ERROR = 'Invalid HTTP response: an upgrade no request asked for';

{ A chunk-size line's size: one or more hexadecimal digits and nothing else.
  A size larger than any Integer parses to HTTP_LENGTH_OVERSIZED, which every body
  limit refuses. }
function TryParseChunkSize(const AText: string; out ASize: Int64): Boolean;
var
  Digit, I: Integer;
begin
  ASize := 0;
  Result := AText <> '';
  for I := 1 to Length(AText) do
  begin
    case AText[I] of
      '0'..'9': Digit := Ord(AText[I]) - Ord('0');
      'a'..'f': Digit := Ord(AText[I]) - Ord('a') + 10;
      'A'..'F': Digit := Ord(AText[I]) - Ord('A') + 10;
    else
      Exit(False);
    end;
    if ASize < HTTP_LENGTH_OVERSIZED then
      ASize := ASize * 16 + Digit;
    if ASize > HTTP_LENGTH_OVERSIZED then
      ASize := HTTP_LENGTH_OVERSIZED;
  end;
end;

{ A trailer field line (RFC 9112 section 7.1.2, a field line as in section
  5): a non-empty token, a colon, and a value without CR, LF or NUL. }
function IsFieldLine(const ALine: string): Boolean;
var
  ColonAt, I: Integer;
begin
  ColonAt := Pos(':', ALine);
  if ColonAt <= 1 then
    Exit(False);
  for I := 1 to ColonAt - 1 do
    if not (ALine[I] in ['!', '#'..'''', '*', '+', '-', '.', '0'..'9',
      'A'..'Z', '^'..'z', '|', '~']) then
      Exit(False);
  for I := ColonAt + 1 to Length(ALine) do
    if (ALine[I] = #0) or (ALine[I] = #10) or (ALine[I] = #13) then
      Exit(False);
  Result := True;
end;

function HasHeader(const AHeaders: THTTPHeaders; const AName: string): Boolean;
var
  I: Integer;
begin
  for I := 0 to High(AHeaders) do
    if AHeaders[I].Name = AName then
      Exit(True);
  Result := False;
end;

{ The last coding a Transfer-Encoding value lists, lowercased, such as
  'chunked' for 'gzip, chunked'. }
function FinalTransferCoding(const AValue: string): string;
var
  I: Integer;
begin
  Result := AValue;
  for I := Length(AValue) downto 1 do
    if AValue[I] = ',' then
    begin
      Result := Copy(AValue, I + 1, MaxInt);
      Break;
    end;
  Result := LowerCase(Trim(Result));
end;

{ HasHeader for a caller's headers, whose names keep their case. }
function HasRequestHeader(const AHeaders: THTTPHeaders;
  const AName: string): Boolean;
var
  Header: THTTPHeader;
begin
  for Header in AHeaders do
    if SameText(Header.Name, AName) then
      Exit(True);
  Result := False;
end;

{ The Accept-Encoding of a request that names none. A Range counts the bytes
  of the coded body, and a part of one cannot be decoded, so a request with a
  Range asks for the body as it is (WHATWG Fetch, HTTP-network-or-cache
  fetch). }
function AcceptedContentCodings(const AHeaders: THTTPHeaders;
  const AScheme: string): string;
begin
  if HasRequestHeader(AHeaders, 'range') then
    Result := 'identity'
  else if AScheme = 'https' then
    Result := ACCEPTED_CONTENT_CODINGS_HTTPS
  else
    Result := ACCEPTED_CONTENT_CODINGS_HTTP;
end;

{ The values of every AName field, joined by commas as one list (RFC 9110
  section 5.3). }
function JoinedHeaderValues(const AHeaders: THTTPHeaders;
  const AName: string): string;
var
  Header: THTTPHeader;
begin
  Result := '';
  for Header in AHeaders do
    if SameText(Header.Name, AName) then
    begin
      if Result <> '' then
        Result := Result + ',';
      Result := Result + Header.Value;
    end;
end;

{ The body a script reads: AResponse's with its content codings undone. A 205
  has none (WHATWG Fetch, a null body status), so what a server sends with one
  is left as it is. }
function DecodedBody(const AResponse: TRawHTTPResponse;
  const AMaximumBytes: Integer; const ACancellation: TNetworkCancellation;
  const ADeadlineNanoseconds: Int64): TBytes;
var
  Check: THTTPDecodingCheck;
begin
  if AResponse.StatusCode = HTTP_STATUS_RESET_CONTENT then
    Exit(AResponse.Body);
  Check := THTTPDecodingCheck.Create(ACancellation, ADeadlineNanoseconds);
  try
    try
      Result := DecodeContentCodings(
        JoinedHeaderValues(AResponse.Headers, 'content-encoding'),
        AResponse.Body, AMaximumBytes, Check.Check);
    except
      on ECompressedDataTooLarge do
        raise EHTTPError.CreateFmt(HTTP_BODY_LIMIT_MESSAGE, [AMaximumBytes]);
      on E: ECompressedData do
        raise EHTTPError.Create('HTTP response body could not be decoded: ' +
          E.Message);
    end;
  finally
    Check.Free;
  end;
end;

function ReadResponse(const ASock: TSocket;
  var ATransport: TTransportSecurityConnection;
  const AIsHead: Boolean; const ADeadlineNs: Int64;
  const AMaxBodyBytes: Integer;
  const ASkipRedirectBody: Boolean;
  const AReused: Boolean;
  const ACancellation: TNetworkCancellation;
  const ARecorder: THTTPExchangeRecorder): TRawHTTPResponse;
var
  Buf: array[0..RECV_BUF_SIZE - 1] of Byte;
  RawHeader: TBytes;
  N, HeaderEnd, Interim, InterimBytes, I, J, ContentLen, ChunkSize: Integer;
  DeclaredLength: Int64;
  TrailerBytes: Integer;
  Line, HeaderBlock, Protocol: string;
  Lines: array of string;
  ColonPos: Integer;
  TransferEncoding: string;
  BodyBytes: TBytes;
  BodyLen: Integer;
  ChunkBuf: TBytes;
  ChunkBufLimit: Integer;
  Remaining: Integer;
  HasAnswered, MayBeRepeated, Persistent, FramingInDoubt: Boolean;
  TransferEncodingFields: Integer;

  function RemainingTimeoutMilliseconds: Integer;
  begin
    if ADeadlineNs = 0 then
      Exit(0);
    Result := Integer(MillisecondsBefore(ADeadlineNs));
    if Result = 0 then
      raise EHTTPError.Create(HTTP_REQUEST_TIMED_OUT_MESSAGE);
  end;

  { An HTTP/1.x status line: version, a space, a three-digit code, and an
    optional reason phrase after a space. }
  function IsStatusLine(const ALine: string): Boolean;
  begin
    Result := (Length(ALine) >= 12) and (Copy(ALine, 1, 7) = 'HTTP/1.') and
      CharInSet(ALine[8], ['0'..'9']) and (ALine[9] = ' ') and
      CharInSet(ALine[10], ['0'..'9']) and
      CharInSet(ALine[11], ['0'..'9']) and
      CharInSet(ALine[12], ['0'..'9']) and
      ((Length(ALine) = 12) or (ALine[13] = ' '));
  end;

  function Receive(var ABuffer: array of Byte;
    const ALength: Integer): Integer;
  var
    Failure: TSocketReadFailure;
  begin
    { A read that fails returns nothing, exactly like a peer that closed the
      connection, and every caller takes "nothing" for the end of the
      response. Two failures are not that. An interrupted read is tried
      again. A read the socket timeout cut short is the request timing out,
      and is reported as that rather than as whatever a short response would
      be taken for: a missing header terminator, or a complete body. }
    repeat
      { A plain read that can be cancelled first waits for the socket in
        polls that observe the cancellation, so a silent peer cannot hold
        it; a TLS backend's own waits observe it (TransportSecurity). }
      if Assigned(ACancellation) and not ATransport.Active and
         not WaitForSocketBefore(ASock, False, ADeadlineNs, ACancellation) then
      begin
        if NetworkCancelled(ACancellation) then
          raise EHTTPError.Create(HTTP_REQUEST_CANCELLED_MESSAGE);
        raise EHTTPError.Create(HTTP_REQUEST_TIMED_OUT_MESSAGE);
      end;
      ConfigureSocketTimeout(ASock, RemainingTimeoutMilliseconds);
      try
        Result := RecvBytes(ASock, ATransport, ABuffer, ALength);
      except
        { A cancelled TLS read ends with its backend's read error. }
        if NetworkCancelled(ACancellation) then
          raise EHTTPError.Create(HTTP_REQUEST_CANCELLED_MESSAGE);
        { A TLS backend that cannot tell a timeout from a broken
          connection raises its read error when the socket timeout ends
          the read. Past the deadline that is the request timing out. }
        if DeadlinePassed(ADeadlineNs) then
          raise EHTTPError.Create(HTTP_REQUEST_TIMED_OUT_MESSAGE);
        raise;
      end;
      if (Result < 0) and NetworkCancelled(ACancellation) then
        raise EHTTPError.Create(HTTP_REQUEST_CANCELLED_MESSAGE);
      Failure := srfOther;
      if Result < 0 then
        Failure := LastSocketReadFailure;
    until Failure <> srfInterrupted;
    if (Result <= 0) and ((Failure = srfTimedOut) or
       DeadlinePassed(ADeadlineNs)) then
      raise EHTTPError.Create(HTTP_REQUEST_TIMED_OUT_MESSAGE);
    { A failed read (a reset connection) is not the peer closing it, which
      is what ends a body without a declared length. }
    if Result < 0 then
      raise EHTTPError.Create('HTTP connection failed while reading the response');
  end;

  { Reads until RawHeader holds a whole response head, and sets HeaderEnd to
    where its last line ends. }
  procedure ReceiveHead;
  begin
    HeaderEnd := FindHeaderTerminator(RawHeader);
    while HeaderEnd < 0 do
    begin
      try
        N := Receive(Buf, RECV_BUF_SIZE);
      except
        on E: Exception do
        begin
          { On a reused connection, a failed read before the first byte (a
            reset, or the TLS backend's read error) is no response at all; a
            timeout stays a timeout. }
          if AReused and not HasAnswered and not DeadlinePassed(ADeadlineNs) then
            raise EHTTPNoResponse.Create(E.Message);
          raise;
        end;
      end;
      if (N <= 0) and not HasAnswered then
        raise EHTTPNoResponse.Create(NO_HEADER_TERMINATOR_ERROR);
      if N <= 0 then
        raise EHTTPError.Create(NO_HEADER_TERMINATOR_ERROR);
      if not HasAnswered then
        ARecorder.BeginStep(hesReceive);
      HasAnswered := True;
      if N > MAX_HTTP_RESPONSE_HEADER_BYTES - InterimBytes -
         Length(RawHeader) then
        raise EHTTPError.CreateFmt(HTTP_RESPONSE_LIMIT_MESSAGE,
          [MAX_HTTP_RESPONSE_HEADER_BYTES]);
      AppendBytes(RawHeader, @Buf[0], N, MAX_HTTP_RESPONSE_HEADER_BYTES);
      HeaderEnd := FindHeaderTerminator(RawHeader);
    end;
  end;

  { The status of the head in RawHeader when it is an interim response's (RFC
    9110 section 15.2), or 0. }
  function InterimStatus: Integer;
  const
    { where IsStatusLine finds the code }
    CODE_START = 10;
    CODE_LENGTH = 3;
  var
    StatusLine: string;
  begin
    StatusLine := IsomorphicDecode(RawHeader, 0, FindCRLF(RawHeader));
    if not IsStatusLine(StatusLine) then
      Exit(0);
    Result := StrToInt(Copy(StatusLine, CODE_START, CODE_LENGTH));
    if (Result < HTTP_STATUS_FIRST) or (Result >= HTTP_STATUS_FIRST_FINAL) then
      Result := 0;
  end;

begin
  Result.StatusCode := 0;
  Result.StatusText := '';
  SetLength(Result.Headers, 0);
  SetLength(Result.Body, 0);
  Result.Reusable := False;

  { The header limit holds for the final head and the interim ones before it
    together, so a server cannot send those without end. }
  SetLength(RawHeader, 0);
  HasAnswered := False;
  InterimBytes := 0;
  repeat
    ReceiveHead;
    Interim := InterimStatus;
    if Interim = 0 then
      Break;
    if Interim = HTTP_STATUS_SWITCHING_PROTOCOLS then
      raise EHTTPError.Create(UNASKED_UPGRADE_ERROR);
    Inc(InterimBytes, HeaderEnd + 4);
    RemoveLeadingBytes(RawHeader, HeaderEnd + 4);
  until False;

  // Split headers from any body bytes already received
  HeaderBlock := IsomorphicDecode(RawHeader, 0, HeaderEnd);
  I := HeaderEnd + 4;
  if I < Length(RawHeader) then
  begin
    SetLength(BodyBytes, Length(RawHeader) - I);
    Move(RawHeader[I], BodyBytes[0], Length(BodyBytes));
  end
  else
    SetLength(BodyBytes, 0);

  // Split the status line, "HTTP/1.1 200 OK", from the header lines, if any
  I := Pos(CRLF, HeaderBlock);
  if I > 0 then
  begin
    Line := Copy(HeaderBlock, 1, I - 1);
    Delete(HeaderBlock, 1, I + 1);
  end
  else
  begin
    Line := HeaderBlock;
    HeaderBlock := '';
  end;

  { On a reused connection, bytes the previous response left behind are no
    status line: the connection is given up before any of them is read as
    a body. A server that sent an interim response has the request, which is
    then never made twice. }
  MayBeRepeated := AReused and (InterimBytes = 0);
  if MayBeRepeated and not IsStatusLine(Line) then
    raise EHTTPNoResponse.Create('Invalid HTTP response: malformed status line');
  { HTTP/1.1 connections persist unless a Connection field says close
    (RFC 9112 section 9.3); an HTTP/1.0 one is never reused here. }
  Persistent := IsStatusLine(Line) and (Copy(Line, 1, 8) = 'HTTP/1.1');
  if IsStatusLine(Line) then
    Protocol := Copy(Line, 1, 8)
  else
    Protocol := '';
  J := Pos(' ', Line);
  if J > 0 then
  begin
    Delete(Line, 1, J);
    J := Pos(' ', Line);
    if J > 0 then
    begin
      Result.StatusCode := StrToIntDef(Copy(Line, 1, J - 1), 0);
      Result.StatusText := Copy(Line, J + 1, Length(Line));
    end
    else
      Result.StatusCode := StrToIntDef(Line, 0);
  end;
  { RFC 9110 section 15.5.9: a server says 408 as it closes an idle
    connection, and the request may be sent again on another one. }
  if MayBeRepeated and (Result.StatusCode = HTTP_STATUS_REQUEST_TIMEOUT) then
    raise EHTTPNoResponse.Create('HTTP connection closed while it was idle');

  // Parse header lines
  SetLength(Lines, 0);
  while Length(HeaderBlock) > 0 do
  begin
    I := Pos(CRLF, HeaderBlock);
    if I > 0 then
    begin
      SetLength(Lines, Length(Lines) + 1);
      Lines[High(Lines)] := Copy(HeaderBlock, 1, I - 1);
      Delete(HeaderBlock, 1, I + 1);
    end
    else
    begin
      if HeaderBlock <> '' then
      begin
        SetLength(Lines, Length(Lines) + 1);
        Lines[High(Lines)] := HeaderBlock;
      end;
      Break;
    end;
  end;

  SetLength(Result.Headers, Length(Lines));
  for I := 0 to High(Lines) do
  begin
    ColonPos := Pos(':', Lines[I]);
    if ColonPos > 0 then
    begin
      Result.Headers[I].Name := LowerCase(Trim(Copy(Lines[I], 1, ColonPos - 1)));
      Result.Headers[I].Value := Trim(Copy(Lines[I], ColonPos + 1, Length(Lines[I])));
    end
    else
    begin
      Result.Headers[I].Name := LowerCase(Trim(Lines[I]));
      Result.Headers[I].Value := '';
    end;
  end;

  ARecorder.SetResponse(Protocol, Result, HeaderEnd + 4);

  if Persistent then
    for I := 0 to High(Result.Headers) do
      if (Result.Headers[I].Name = 'connection') and
         (Pos('close', LowerCase(Result.Headers[I].Value)) > 0) then
        Persistent := False;

  { RFC 9112 section 6.3: a Transfer-Encoding beside Content-Length, or a
    second Transfer-Encoding field that could name a coding after chunked,
    leaves the message's length in doubt, and a later message could hide
    behind it. Such a message never leaves its connection for another. }
  TransferEncodingFields := 0;
  for I := 0 to High(Result.Headers) do
    if Result.Headers[I].Name = 'transfer-encoding' then
      Inc(TransferEncodingFields);
  FramingInDoubt := (TransferEncodingFields > 1) or
    ((TransferEncodingFields > 0) and
     HasHeader(Result.Headers, 'content-length'));

  if AIsHead or HTTPStatusHasNoBody(Result.StatusCode) then
  begin
    Result.Reusable := Persistent and (Length(BodyBytes) = 0);
    Exit;
  end;
  { A redirect the caller will refuse whatever its body holds (redirect
    mode "error") is refused from its status line and headers, without
    waiting for a body. }
  if ASkipRedirectBody and IsRedirectStatus(Result.StatusCode) then
    Exit;

  // Read body
  TransferEncoding := LowerCase(FindHeaderValue(Result.Headers, 'transfer-encoding'));

  if Pos('chunked', TransferEncoding) > 0 then
  begin
    { Chunked transfer coding (RFC 9112 section 7.1). A connection that
      ends before the last chunk is an incomplete message, which fetch
      reports as a network error rather than as a shorter body, and only
      bytes that arrived are ever copied into the body. }
    ChunkBuf := Copy(BodyBytes, 0, Length(BodyBytes));
    SetLength(Result.Body, 0);
    { Room for a whole chunk plus one receive; kept within an Integer for a
      body limit near High(Integer). }
    if AMaxBodyBytes > High(Integer) - RECV_BUF_SIZE then
      ChunkBufLimit := High(Integer)
    else
      ChunkBufLimit := AMaxBodyBytes + RECV_BUF_SIZE;

    repeat
      while FindCRLF(ChunkBuf) < 0 do
      begin
        N := Receive(Buf, RECV_BUF_SIZE);
        if N <= 0 then
          raise EHTTPError.Create(HTTP_BODY_CUT_SHORT_MESSAGE);
        AppendBytes(ChunkBuf, @Buf[0], N, ChunkBufLimit);
      end;

      I := FindCRLF(ChunkBuf);
      Line := IsomorphicDecode(ChunkBuf, 0, I);
      RemoveLeadingBytes(ChunkBuf, I + 2);

      J := Pos(';', Line);
      if J > 0 then
        Line := Copy(Line, 1, J - 1);

      if not TryParseChunkSize(Trim(Line), DeclaredLength) then
        raise EHTTPError.Create(MALFORMED_CHUNK_ERROR);
      if DeclaredLength > AMaxBodyBytes - Length(Result.Body) then
        raise EHTTPError.CreateFmt(HTTP_BODY_LIMIT_MESSAGE, [AMaxBodyBytes]);
      ChunkSize := Integer(DeclaredLength);
      if ChunkSize = 0 then
      begin
        { The last chunk is followed by the trailer section: field lines,
          then an empty line. The fields are checked and dropped, and the
          section is held to the header size limit. }
        TrailerBytes := 0;
        repeat
          while FindCRLF(ChunkBuf) < 0 do
          begin
            if Length(ChunkBuf) > MAX_HTTP_RESPONSE_HEADER_BYTES - TrailerBytes then
              raise EHTTPError.Create(MALFORMED_CHUNK_ERROR);
            N := Receive(Buf, RECV_BUF_SIZE);
            if N <= 0 then
              raise EHTTPError.Create(HTTP_BODY_CUT_SHORT_MESSAGE);
            AppendBytes(ChunkBuf, @Buf[0], N, ChunkBufLimit);
          end;
          I := FindCRLF(ChunkBuf);
          Inc(TrailerBytes, I + 2);
          if TrailerBytes > MAX_HTTP_RESPONSE_HEADER_BYTES then
            raise EHTTPError.Create(MALFORMED_CHUNK_ERROR);
          if (I > 0) and not IsFieldLine(IsomorphicDecode(ChunkBuf, 0, I)) then
            raise EHTTPError.Create(MALFORMED_CHUNK_ERROR);
          RemoveLeadingBytes(ChunkBuf, I + 2);
        until I = 0;
        Break;
      end;

      while Length(ChunkBuf) < Int64(ChunkSize) + 2 do
      begin
        N := Receive(Buf, RECV_BUF_SIZE);
        if N <= 0 then
          raise EHTTPError.Create(HTTP_BODY_CUT_SHORT_MESSAGE);
        AppendBytes(ChunkBuf, @Buf[0], N, ChunkBufLimit);
      end;
      if (ChunkBuf[ChunkSize] <> 13) or (ChunkBuf[ChunkSize + 1] <> 10) then
        raise EHTTPError.Create(MALFORMED_CHUNK_ERROR);

      BodyLen := Length(Result.Body);
      SetLength(Result.Body, BodyLen + ChunkSize);
      Move(ChunkBuf[0], Result.Body[BodyLen], ChunkSize);
      RemoveLeadingBytes(ChunkBuf, ChunkSize + 2);
    until False;
    { Chunked frames the message only as the final coding (RFC 9112
      section 6.3), and bytes past the last chunk would belong to no
      request. }
    Result.Reusable := Persistent and not FramingInDoubt and
      (Length(ChunkBuf) = 0) and
      (FinalTransferCoding(TransferEncoding) = 'chunked');
  end
  else
  begin
    ContentLen := -1;
    if HasHeader(Result.Headers, 'content-length') then
    begin
      if not TryReadHTTPContentLength(Result.Headers, DeclaredLength) then
        raise EHTTPError.CreateFmt(HTTP_MALFORMED_RESPONSE_MESSAGE,
          [HTTP_MALFORMED_LENGTH_REASON]);
      if DeclaredLength > AMaxBodyBytes then
        raise EHTTPError.CreateFmt(HTTP_BODY_LIMIT_MESSAGE, [AMaxBodyBytes]);
      ContentLen := Integer(DeclaredLength);
    end;

    if ContentLen >= 0 then
    begin
      if ContentLen > AMaxBodyBytes then
        raise EHTTPError.CreateFmt(HTTP_BODY_LIMIT_MESSAGE, [AMaxBodyBytes]);
      SetLength(Result.Body, ContentLen);
      BodyLen := 0;

      { Bytes past the declared length would belong to no request. }
      Result.Reusable := Persistent and not FramingInDoubt and
        (Length(BodyBytes) <= ContentLen);

      // Copy bytes already read with headers; with no body to fill, bytes
      // past it are only counted (Result.Reusable above)
      if (Length(BodyBytes) > 0) and (ContentLen > 0) then
      begin
        if Length(BodyBytes) >= ContentLen then
        begin
          Move(BodyBytes[0], Result.Body[0], ContentLen);
          BodyLen := ContentLen;
        end
        else
        begin
          Move(BodyBytes[0], Result.Body[0], Length(BodyBytes));
          BodyLen := Length(BodyBytes);
        end;
      end;

      // Read remaining; a connection that ends first is an incomplete
      // message (RFC 9112 section 8), not a body padded with zeros.
      while BodyLen < ContentLen do
      begin
        N := Receive(Buf, RECV_BUF_SIZE);
        if N <= 0 then
          raise EHTTPError.Create(HTTP_BODY_CUT_SHORT_MESSAGE);
        Remaining := ContentLen - BodyLen;
        if N > Remaining then
        begin
          N := Remaining;
          Result.Reusable := False;
        end;
        Move(Buf[0], Result.Body[BodyLen], N);
        Inc(BodyLen, N);
      end;
    end
    else
    begin
      // Read until connection close
      Result.Body := Copy(BodyBytes);
      repeat
        N := Receive(Buf, RECV_BUF_SIZE);
        if N <= 0 then Break;
        BodyLen := Length(Result.Body);
        if BodyLen > AMaxBodyBytes - N then
          raise EHTTPError.CreateFmt(HTTP_BODY_LIMIT_MESSAGE, [AMaxBodyBytes]);
        SetLength(Result.Body, BodyLen + N);
        Move(Buf[0], Result.Body[BodyLen], N);
      until False;
    end;
  end;
end;

{$ELSE GOCCIA_NO_SOCKETS}

function WaitForHTTPConnectionWorkers(
  const ATimeoutMilliseconds: Integer): Boolean;
begin
  Result := True;
end;

{$ENDIF GOCCIA_NO_SOCKETS}

// ---------------------------------------------------------------------------
// Destination resolution and address policy
// ---------------------------------------------------------------------------

{ The address classification lives in NetworkAddress, which carries no socket
  dependency; this unit re-exports it under its original name. }
function IsPrivateNetworkAddress(const AAddressText: string): Boolean;
begin
  Result := NetworkAddress.IsPrivateNetworkAddress(AAddressText);
end;

{ Resolve each hop once. Keep the binary address in the same record as the
  text passed to the policy. The socket code only accepts these records. }

{ ADomain (a lowercase top-level label), or any name under it, in any case
  and with one trailing dot. }
function IsNameInDomain(const AHost, ADomain: string): Boolean;
var
  Host: string;
begin
  Host := LowerCase(AHost);
  if (Length(Host) > 1) and (Host[Length(Host)] = '.') then
    Delete(Host, Length(Host), 1);
  Result := (Host = ADomain) or
    ((Length(Host) > Length(ADomain) + 1) and
     (Copy(Host, Length(Host) - Length(ADomain), MaxInt) = '.' + ADomain));
end;

function IsLocalhostName(const AHost: string): Boolean;
begin
  Result := IsNameInDomain(AHost, LOCALHOST_DOMAIN);
end;

function IsInvalidHostName(const AHost: string): Boolean;
begin
  Result := IsNameInDomain(AHost, INVALID_DOMAIN);
end;

function HTTPHostRefusal(const AHost: string): string;
var
  Address: TNetworkAddress;
  HostBytes: TBytes;
  ErrorOffset: Integer;
begin
  Result := '';
  if AHost = '' then
    Exit('Failed to resolve host: (empty)');
  if TryParseIPAddress(AHost, Address) then
  begin
    if Pos('%', AHost) > 0 then
      Result := 'Scoped IPv6 literals are not supported by HTTP';
    Exit;
  end;
  if IsLocalhostName(AHost) then
    Exit;
  if not TryEncodeASCIINullTerminated(AHost, HostBytes, ErrorOffset) then
    Result := Format('HTTP host contains a non-ASCII code unit at offset %d',
      [ErrorOffset]);
end;

{ The refusal of AHost before any lookup ('' for none): a host HTTP cannot
  name (HTTPHostRefusal), or an .invalid name, which never resolves (RFC 6761
  section 6.4): the answer is negative at once, before getaddrinfo, where a
  platform resolver can send a query and wait until a DNS server replies or it
  times out. }
function HostRefusalBeforeResolution(const AHost: string): string;
begin
  Result := HTTPHostRefusal(AHost);
  if (Result = '') and IsInvalidHostName(AHost) then
    Result := Format(INVALID_NAME_REFUSAL, [AHost]);
end;

{$IFNDEF GOCCIA_NO_SOCKETS}
function ResolveHostAddresses(const AHost: string): THTTPAddresses;
var
  Hints: THTTPAddrInfo;
  Addresses, Current: PHTTPAddrInfo;
  Address: THTTPAddress;
  HostBytes: TBytes;
  NumericText: array[0..45] of AnsiChar; // INET6_ADDRSTRLEN
  ErrorOffset, Status: Integer;
  Refusal: string;

  procedure AddAddress;
  var
    I: Integer;
  begin
    for I := 0 to High(Result) do
      if (Address.ScopeID = Result[I].ScopeID) and
         AddressesEqual(Address.IP, Result[I].IP) then
        Exit;
    SetLength(Result, Length(Result) + 1);
    Result[High(Result)] := Address;
  end;

begin
  Result := nil;
  Refusal := HostRefusalBeforeResolution(AHost);
  if Refusal <> '' then
    raise EHTTPError.Create(Refusal);
  Address := Default(THTTPAddress);
  if TryParseIPAddress(AHost, Address.IP) then
  begin
    Address.Text := AHost;
    AddAddress;
    Exit;
  end;
  { RFC 6761 section 6.3: localhost and its subdomains are loopback. Keep
    IPv4 first for existing local servers, and try IPv6 when needed. }
  if IsLocalhostName(AHost) then
  begin
    Address.Text := '127.0.0.1';
    TryParseIPAddress(Address.Text, Address.IP);
    AddAddress;
    Address.Text := '::1';
    TryParseIPAddress(Address.Text, Address.IP);
    AddAddress;
    Exit;
  end;
  { HTTPHostRefusal refused a non-ASCII name above }
  TryEncodeASCIINullTerminated(AHost, HostBytes, ErrorOffset);

  {$IFDEF MSWINDOWS}
  EnsureWinSockInit;
  {$ENDIF}
  FillChar(Hints, SizeOf(Hints), 0);
  Hints.ai_family := AF_UNSPEC;
  Hints.ai_socktype := SOCK_STREAM;
  Hints.ai_protocol := IPPROTO_TCP;
  Addresses := nil;
  Status := HostGetAddrInfo(PAnsiChar(@HostBytes[0]), nil, @Hints, Addresses);
  if Status <> 0 then
    raise EHTTPError.CreateFmt('Failed to resolve host: %s (%s)',
      [AHost, {$IFDEF UNIX}string(AnsiString(HostGaiStrError(Status)))
              {$ELSE}SysErrorMessage(Status){$ENDIF}]);
  try
    Current := Addresses;
    while Assigned(Current) do
    begin
      if Assigned(Current^.ai_addr) then
      begin
        Address := Default(THTTPAddress);
        if (Current^.ai_family = AF_INET) and
           (Current^.ai_addrlen >= SizeOf(TSocketAddress4)) then
        begin
          Address.IP.Family := nafIPv4;
          Move(PSocketAddress4(Current^.ai_addr)^.sin_addr,
            Address.IP.Bytes[0], 4);
        end
        else if (Current^.ai_family = AF_INET6) and
                (Current^.ai_addrlen >= SizeOf(TSocketAddress6)) then
        begin
          Address.IP.Family := nafIPv6;
          Address.ScopeID := PSocketAddress6(Current^.ai_addr)^.sin6_scope_id;
          Move(PSocketAddress6(Current^.ai_addr)^.sin6_addr,
            Address.IP.Bytes[0], 16);
        end
        else
        begin
          Current := Current^.ai_next;
          Continue;
        end;
        Address.IP := NormalizeIPAddress(Address.IP);
        if Address.IP.Family = nafIPv4 then
          Address.ScopeID := 0;
        if Assigned(HostInetNtop(SocketFamily(Address), @Address.IP.Bytes[0],
            @NumericText[0], SizeOf(NumericText))) then
        begin
          Address.Text := string(AnsiString(PAnsiChar(@NumericText[0])));
          AddAddress;
        end;
      end;
      Current := Current^.ai_next;
    end;
  finally
    if Assigned(Addresses) then
      HostFreeAddrInfo(Addresses);
  end;
  if Length(Result) = 0 then
    raise EHTTPError.CreateFmt('Failed to resolve host: %s', [AHost]);
end;

function ResolveHostToAddress(const AHost: string): string;
var
  Addresses: THTTPAddresses;
begin
  Addresses := ResolveHostAddresses(AHost);
  Result := Addresses[0].Text;
end;

{$ELSE GOCCIA_NO_SOCKETS}

{ Without sockets, a host is refused as the resolver would refuse it before
  any lookup (HostRefusalBeforeResolution), and any other fails for want of a
  connection }
procedure RefuseHostWithoutSockets(const AHost: string);
var
  Refusal: string;
begin
  Refusal := HostRefusalBeforeResolution(AHost);
  if Refusal <> '' then
    raise EHTTPError.Create(Refusal);
  raise EHTTPError.CreateFmt(NO_SOCKETS_MESSAGE, [AHost]);
end;

function ResolveHostToAddress(const AHost: string): string;
begin
  Result := '';
  RefuseHostWithoutSockets(AHost);
end;

{$ENDIF GOCCIA_NO_SOCKETS}

{ HTML Standard, same origin: two tuple origins with the same scheme, host
  and port. }
function SameHTTPOrigin(const AFrom, ATo: THTTPParsedURL): Boolean;
begin
  Result := SameText(AFrom.Scheme, ATo.Scheme) and
    SameText(AFrom.Host, ATo.Host) and (AFrom.Port = ATo.Port);
end;

{ The origin two URLs share exactly when SameHTTPOrigin holds for them. }
function HTTPOrigin(const AURL: THTTPParsedURL): string;
begin
  Result := LowerCase(Format('%s://%s:%d', [AURL.Scheme, AURL.Host,
    AURL.Port]));
end;

function IsSameHTTPOrigin(const AFromURL, AToURL: string): Boolean;
begin
  Result := SameHTTPOrigin(ParseHTTPURL(AFromURL), ParseHTTPURL(AToURL));
end;

// ---------------------------------------------------------------------------
// Core request logic
// ---------------------------------------------------------------------------

{$IFNDEF GOCCIA_NO_SOCKETS}
{ Whether a request with AMethod may be sent again when the connection it was
  on closed without an answer: the methods that ask and change nothing (RFC
  9110, section 9.2.1). }
function MayRepeatHTTPMethod(const AMethod: string): Boolean;
begin
  Result := IsReadOnlyHTTPMethod(AMethod) or (AMethod = 'OPTIONS');
end;

{ The request and every redirect it follows, each a hop ARecorder is told of. }
function RequestWithRedirects(const AMethod, AURL: string;
  const AHeaders: THTTPHeaders; const ABody: TBytes;
  const AMaxRedirects: Integer; const AAllowedHosts: TStrings;
  const ATimeoutMilliseconds: Integer; const APolicy: THTTPRequestPolicy;
  const ARecorder: THTTPExchangeRecorder): THTTPResponse;
type
  TAddressDenial = (adNone, adCapability, adPrivate);
var
  Parsed, NextParsed: THTTPParsedURL;
  Addresses: THTTPAddresses;
  ConnectedIndex: Integer;
  Sock: TSocket;
  MaxBodyBytes: Integer;
  Body: TBytes;
  SentHeaders: THTTPHeaders;
  Raw: TRawHTTPResponse;
  Answered: Boolean;
  { The application protocols a TLS handshake offers. }
  Protocols: TStringArray;
  I, Redirects: Integer;
  CurrentURL, Location: string;
  SendCredentials: Boolean;
  DropBodyHeaders: Boolean;
  IsHead: Boolean;
  Method: string;
  HeaderNameLower: string;
  DeadlineNs: Int64;
  { The open connection, nil between hops that do not share one; Reused: it
    carried an earlier hop or request. }
  Connection: THTTPConnection;
  Reused: Boolean;
  { An HTTP/2 connection the hop has a use of, or nil. }
  Shared: THTTP2Connection;
  { Others wait for this request to open a connection to Origin. }
  IsOpener: Boolean;
  Origin: string;
  { How often the hop was made again. }
  Retries: Integer;
  { The hop was sent on a shared connection that ended without a response. }
  HasLost: Boolean;
  Cancellation: TNetworkCancellation;
  Pool: THTTPConnectionPool;

  procedure AddSentHeader(const AName, AValue: string);
  begin
    SetLength(SentHeaders, Length(SentHeaders) + 1);
    SentHeaders[High(SentHeaders)].Name := AName;
    SentHeaders[High(SentHeaders)].Value := AValue;
  end;

  { Between the steps that wait (a lookup, a connection, a handshake, a
    send and read): a cancelled request goes no further. }
  procedure CheckCancelled;
  begin
    if NetworkCancelled(Cancellation) then
      raise EHTTPError.Create(HTTP_REQUEST_CANCELLED_MESSAGE);
  end;

  function RemainingTimeoutMilliseconds: Integer;
  begin
    if DeadlineNs = 0 then
      Exit(0);
    Result := Integer(MillisecondsBefore(DeadlineNs));
    if Result = 0 then
      raise EHTTPError.Create(HTTP_REQUEST_TIMED_OUT_MESSAGE);
  end;

  { The checks of a destination, in the order they run. The name check runs
    first so an off-allowlist host is rejected without a DNS lookup, which
    keeps a denied request from becoming an observable side effect. The
    address check runs on the resolved value, because that is the only form
    in which "is this target internal" is a meaningful question. }
  procedure ValidateName(const AParsed: THTTPParsedURL);
  var
    Reason, Scope: string;
    MethodDenied: Boolean;
  begin
    if Assigned(AAllowedHosts) and
       (AAllowedHosts.IndexOf(AParsed.Host) < 0) then
      raise EHTTPError.CreateFmt('fetch host not allowed: %s',
        [AParsed.Host]);
    if Assigned(APolicy.MethodHostCheck) then
    begin
      MethodDenied := False;
      if not APolicy.MethodHostCheck(Method, AParsed.Host, AParsed.Port, '',
         Reason, MethodDenied) then
      begin
        Scope := HTTPDestinationScope(AParsed);
        if MethodDenied and (Method <> '') then
          Scope := Method + ' ' + Scope;
        raise EHTTPDestinationDenied.CreateDenied(Scope, Reason);
      end;
    end
    else if Assigned(APolicy.HostCheck) and
       not APolicy.HostCheck(AParsed.Host, AParsed.Port, '', Reason) then
      raise EHTTPDestinationDenied.CreateDenied(HTTPDestinationScope(AParsed),
        Reason);
  end;

  function AddressDenial(const AParsed: THTTPParsedURL; const AAddress: string;
    out AReason: string; out AMethodDenied: Boolean): TAddressDenial;
  begin
    AReason := '';
    AMethodDenied := False;
    if Assigned(APolicy.MethodHostCheck) then
    begin
      if not APolicy.MethodHostCheck(Method, AParsed.Host, AParsed.Port,
         AAddress, AReason, AMethodDenied) then
        Exit(adCapability);
    end
    else if Assigned(APolicy.HostCheck) and
       not APolicy.HostCheck(AParsed.Host, AParsed.Port, AAddress, AReason) then
      Exit(adCapability);
    if APolicy.DenyPrivateRanges and IsPrivateNetworkAddress(AAddress) then
      Exit(adPrivate);
    Result := adNone;
  end;

  procedure RaiseAddressDenial(const AParsed: THTTPParsedURL;
    const AAddress, AReason: string; const ADenial: TAddressDenial;
    const AMethodDenied: Boolean);
  var
    Scope: string;
  begin
    case ADenial of
      adCapability:
        begin
          Scope := HTTPDestinationScope(AParsed);
          if AMethodDenied and (Method <> '') then
            Scope := Method + ' ' + Scope;
          raise EHTTPDestinationDenied.CreateDenied(Scope, AReason);
        end;
      adPrivate:
        raise EHTTPError.CreateFmt(
          'fetch destination not allowed: %s resolves to private address %s',
          [AParsed.Host, AAddress]);
    end;
  end;

  procedure ValidateAddress(const AParsed: THTTPParsedURL;
    const AAddress: string);
  var
    Reason: string;
    Denial: TAddressDenial;
    MethodDenied: Boolean;
  begin
    Denial := AddressDenial(AParsed, AAddress, Reason, MethodDenied);
    RaiseAddressDenial(AParsed, AAddress, Reason, Denial, MethodDenied);
  end;

  { Resolves the destination once and returns the addresses the caller may
    connect to. }
  function ResolveDestination(
    const AParsed: THTTPParsedURL): THTTPAddresses;
  var
    Address: THTTPAddress;
    DeniedAddress, FirstReason, Reason: string;
    FirstDenial, Denial: TAddressDenial;
    FirstMethodDenied, MethodDenied: Boolean;
  begin
    Result := nil;
    FirstDenial := adNone;
    FirstMethodDenied := False;
    for Address in ResolveHostAddresses(AParsed.Host) do
    begin
      Denial := AddressDenial(AParsed, Address.Text, Reason, MethodDenied);
      if Denial = adNone then
      begin
        SetLength(Result, Length(Result) + 1);
        Result[High(Result)] := Address;
      end
      else if FirstDenial = adNone then
      begin
        FirstDenial := Denial;
        DeniedAddress := Address.Text;
        FirstReason := Reason;
        FirstMethodDenied := MethodDenied;
      end;
    end;
    if Length(Result) = 0 then
      RaiseAddressDenial(AParsed, DeniedAddress, FirstReason, FirstDenial,
        FirstMethodDenied);
  end;

  procedure CloseConnection;
  begin
    FreeAndNil(Connection);
  end;

  procedure EndSharedUse;
  var
    Used: THTTP2Connection;
  begin
    if not Assigned(Shared) then
      Exit;
    Used := Shared;
    Shared := nil;
    Pool.EndUse(Used);
  end;

  { Tells the requests that wait for this one to open a connection. }
  procedure EndOpening(const AHasOwnConnections: Boolean);
  begin
    if not IsOpener then
      Exit;
    IsOpener := False;
    Pool.Opened(Origin, AHasOwnConnections);
  end;

  { The connection just opened is shared from now on when the server chose
    HTTP/2 for it. }
  procedure ShareConnection;
  var
    Opened: THTTPConnection;
  begin
    if TransportSecurityProtocol(Connection.Transport) <>
       HTTP2_PROTOCOL_IDENTIFIER then
    begin
      EndOpening(True);
      Exit;
    end;
    Opened := Connection;
    Connection := nil;
    Shared := THTTP2Connection.Create(Opened);
    Pool.Offer(Shared);
    EndOpening(False);
  end;

  { Performs the hop on Shared. False when it is to be made again: the server
    did nothing with the request, or a connection that had answered earlier
    requests ended before it answered this request, which may be repeated. }
  function PerformShared: Boolean;
  var
    Request: THTTP2Request;
    Response: THTTP2Response;
    Started: Int64;
  begin
    Request.Method := Method;
    Request.Scheme := Parsed.Scheme;
    Request.Authority := HTTPDestinationScope(Parsed);
    Request.Path := Parsed.Path;
    Request.Headers := SentHeaders;
    Request.Body := Body;
    Request.MaximumResponseBytes := MaxBodyBytes;
    Started := GetNanoseconds;
    Response := Shared.Perform(Request, APolicy.RedirectMode = hrmError,
      DeadlineNs, Cancellation);
    ARecorder.SetSharedSteps(Started, Response);
    EndSharedUse;
    ARecorder.SetRequest(Response.RequestHeaders, Response.RequestHeaderBytes,
      Length(Body));
    Raw := Default(TRawHTTPResponse);
    Raw.StatusCode := Response.StatusCode;
    Raw.Headers := Response.Headers;
    Raw.Body := Response.Body;
    if Response.StatusCode <> 0 then
      ARecorder.SetResponse(HTTP2_RESPONSE_PROTOCOL, Raw,
        Response.HeaderBytes);
    Result := Response.Outcome = hoAnswered;
    if Result then
      ARecorder.EndHop(Length(Raw.Body))
    else if not (((Response.Outcome = hoRefused) and
        (Retries < REFUSED_RETRIES_MAXIMUM)) or
       ((Response.Outcome = hoLost) and Response.FollowedAnother and
        not HasLost and MayRepeatHTTPMethod(Method))) then
      raise EHTTPError.Create(Response.Error);
    HasLost := HasLost or (Response.Outcome = hoLost);
  end;

  { Performs the hop on Connection. False when it is to be made again, as
    PerformShared; only a method that may be repeated is sent on a reused
    connection. }
  function PerformAlone: Boolean;
  var
    BodyStart, Index: Integer;
    Request: TBytes;
  begin
    { the request line as text, the header fields one byte per code unit }
    Request := EncodeUTF8WithReplacement(
      Method + ' ' + Parsed.Path + ' HTTP/1.1' + CRLF);
    for Index := 0 to High(SentHeaders) do
      AppendIsomorphicEncoded(Request,
        SentHeaders[Index].Name + ': ' + SentHeaders[Index].Value + CRLF);
    AppendIsomorphicEncoded(Request, CRLF);
    BodyStart := Length(Request);
    ARecorder.SetRequest(SentHeaders, BodyStart, Length(Body));
    if Length(Body) > 0 then
    begin
      SetLength(Request, BodyStart + Length(Body));
      Move(Body[0], Request[BodyStart], Length(Body));
    end;

    try
      ARecorder.BeginStep(hesSend);
      try
        SendAll(Connection.Socket, Connection.Transport, Request,
          DeadlineNs, Cancellation);
      except
        { A send on a reused connection that fails (plain or TLS): the
          server closed it, and no response can come. }
        on E: Exception do
          if Reused then
            raise EHTTPNoResponse.Create(E.Message)
          else
            raise;
      end;
      ARecorder.BeginStep(hesWait);
      Raw := ReadResponse(Connection.Socket, Connection.Transport, IsHead,
        DeadlineNs, MaxBodyBytes, APolicy.RedirectMode = hrmError, Reused,
        Cancellation, ARecorder);
      ARecorder.EndHop(Length(Raw.Body));
    except
      on E: Exception do
      begin
        { Closing the connection is no part of the step that failed. }
        ARecorder.EndStep;
        CloseConnection;
        { A cancelled request is not retried, whatever its read reported. }
        CheckCancelled;
        { A send or a read the deadline ended is the request timing out:
          the TLS backends end a send by it, as they end a read. }
        if DeadlinePassed(DeadlineNs) then
          raise EHTTPError.Create(HTTP_REQUEST_TIMED_OUT_MESSAGE);
        { A reused connection the server closed between two hops, before
          any response arrived, or with a 408: the hop (a GET, HEAD or
          OPTIONS) is made again, once, on a connection of its own. Any
          other response that did arrive is never requested twice. }
        if Reused and (E is EHTTPNoResponse) then
          Exit(False);
        raise;
      end;
    end;
    Result := True;
  end;

  { Whether the policy allows a connection another request opened. Another
    policy may have opened it to an address this one refuses; the lookup that
    follows then finds those it allows. }
  function MayReach(const AAddress: string): Boolean;
  var
    MethodDenied: Boolean;
    Reason: string;
  begin
    Result := AddressDenial(Parsed, AAddress, Reason, MethodDenied) = adNone;
  end;

  { Finds a connection to share, or an idle one to take. Only GET, HEAD and
    OPTIONS take an HTTP/1.1 connection: it may turn out dead, and a request
    that changes something is never sent twice. }
  procedure ChooseConnection;
  begin
    if (Parsed.Scheme = 'https') and TransportSecurityOffersProtocols then
    begin
      Shared := Pool.Share(Origin, DeadlineNs, Cancellation, IsOpener);
      { It may have waited. }
      CheckCancelled;
      RemainingTimeoutMilliseconds;
      if Assigned(Shared) and not MayReach(Shared.Address) then
        EndSharedUse;
    end;
    if Assigned(Shared) or (Retries > 0) or
       not MayRepeatHTTPMethod(Method) then
      Exit;
    Connection := Pool.Take(Origin);
    if not Assigned(Connection) then
      Exit;
    Connection.Bind(DeadlineNs, Cancellation);
    if MayReach(Connection.Address) then
      EndOpening(True)
    else
      CloseConnection;
  end;

  { The hop is done with the connection, which another request may use when
    the response ended cleanly. }
  procedure ReleaseConnection;
  var
    Released: THTTPConnection;
  begin
    if not Raw.Reusable or not Assigned(Pool) then
    begin
      CloseConnection;
      Exit;
    end;
    Released := Connection;
    Connection := nil;
    Pool.Give(Released);
  end;

begin
  if ATimeoutMilliseconds < 0 then
    raise EHTTPError.Create('Invalid HTTP timeout');
  MaxBodyBytes := APolicy.MaxResponseBytes;
  if MaxBodyBytes <= 0 then
    MaxBodyBytes := DEFAULT_MAX_RESPONSE_BODY_BYTES;
  if ATimeoutMilliseconds > 0 then
    DeadlineNs := GetNanoseconds +
      Int64(ATimeoutMilliseconds) * 1000000
  else
    DeadlineNs := 0;
  CurrentURL := NormalizeHTTPRequestURL(AURL);
  SendCredentials := True;
  DropBodyHeaders := False;
  Redirects := 0;
  Result.Redirected := False;
  Method := UpperCase(AMethod);
  IsHead := (Method = 'HEAD');
  if IsReadOnlyHTTPMethod(Method) then
    Body := nil
  else
    Body := ABody;
  Cancellation := APolicy.Cancellation;

  Pool := APolicy.Connections as THTTPConnectionPool;
  Protocols := nil;
  if Assigned(Pool) then
    Protocols := TStringArray.Create(HTTP2_PROTOCOL_IDENTIFIER,
      HTTP1_PROTOCOL_IDENTIFIER);

  Connection := nil;
  Shared := nil;
  IsOpener := False;
  Retries := 0;
  HasLost := False;
  try
    while True do
    begin
      { A URL that does not parse is no hop, so it is parsed before one
        begins; a redirect's was parsed on the hop that answered it. }
      Parsed := ParseHTTPURL(CurrentURL);
      if Retries > 0 then
        ARecorder.RestartHop
      else
        ARecorder.BeginHop(Method, CurrentURL);
      CheckCancelled;
      { A hop made again asks for the same name. }
      if Retries = 0 then
        ValidateName(Parsed);
      Origin := HTTPOrigin(Parsed);
      if Assigned(Connection) then
        { The address the connection was pinned to is checked again, without a
          second lookup. }
        ValidateAddress(Parsed, Connection.Address)
      else if Assigned(Pool) then
        ChooseConnection;
      Reused := Assigned(Connection) or Assigned(Shared);
      if not Reused then
      begin
        ARecorder.BeginStep(hesLookup);
        { Runs on every pass of this loop that opens a connection, so a
          redirect hop is resolved, validated, and pinned exactly like the
          initial request. }
        Addresses := ResolveDestination(Parsed);
      end;
      { The lookup cannot be interrupted: a request cancelled during it ends
        here. }
      CheckCancelled;
      ValidateHTTPRequestText(Parsed.Path, 'request target', False);
      if not Reused then
      begin
        ARecorder.BeginStep(hesConnect);
        { The worker receives only the checked endpoints. The winning one
          stays pinned for the later hops and requests on this connection. }
        Sock := ConnectSocket(Parsed.Host, Parsed.Port, Addresses, DeadlineNs,
          RemainingTimeoutMilliseconds, Cancellation, ConnectedIndex);
        Connection := THTTPConnection.Create(Origin,
          Addresses[ConnectedIndex].Text, Sock);
        ARecorder.SetConnection(Connection.Address, False);
        CheckCancelled;
        ConfigureSocketTimeout(Sock, RemainingTimeoutMilliseconds);
        { TLS still verifies against the hostname. Pinning changes which
          address we dial, never which identity we require the peer to
          prove — handing the literal here would break certificate
          validation and silently downgrade the connection's guarantees. }
        if Parsed.Scheme = 'https' then
        begin
          ARecorder.BeginStep(hesSecure);
          try
            StartTransportSecurity(Connection.Transport, Sock, Parsed.Host,
              DeadlineNs, Cancellation, Protocols);
          except
            CheckCancelled;
            { A handshake the deadline ended is the request timing out. }
            if DeadlinePassed(DeadlineNs) then
              raise EHTTPError.Create(HTTP_REQUEST_TIMED_OUT_MESSAGE);
            raise;
          end;
          ARecorder.EndStep;
          if Assigned(Pool) then
            ShareConnection;
        end;
        ARecorder.EndStep;
      end
      else if Assigned(Shared) then
        ARecorder.SetConnection(Shared.Address, True)
      else
      begin
        ARecorder.SetConnection(Connection.Address, True);
        ConfigureSocketTimeout(Connection.Socket,
          RemainingTimeoutMilliseconds);
      end;

      ValidateHTTPRequestHeaders(AHeaders);
      SentHeaders := nil;
      if not Assigned(Shared) then
        AddSentHeader('Host', HTTPDestinationScope(Parsed));
      { HTTP/1.1 connections persist by default (RFC 9112 section 9.3), so
        a redirect within the origin can reuse this one. When nothing can
        follow on it, the server is asked to close it, so the closed socket
        waits out TIME-WAIT on its side, not here. }
      if not Assigned(Pool) and ((APolicy.RedirectMode <> hrmFollow) or
         (Redirects >= AMaxRedirects)) then
        AddSentHeader('Connection', 'close');

      if not HasRequestHeader(AHeaders, 'user-agent') then
        AddSentHeader('User-Agent', 'GocciaScript/1.0');
      if not HasRequestHeader(AHeaders, 'accept-encoding') then
        AddSentHeader('Accept-Encoding',
          AcceptedContentCodings(AHeaders, Parsed.Scheme));

      // the custom headers after the client's own (skip Host, Content-Length,
      // and Transfer-Encoding since the client owns framing)
      for I := 0 to High(AHeaders) do
      begin
        HeaderNameLower := LowerCase(AHeaders[I].Name);
        if (HeaderNameLower = 'host') or
           (HeaderNameLower = 'content-length') or
           (HeaderNameLower = 'transfer-encoding') then Continue;
        if not SendCredentials and
           IsCredentialHTTPHeader(HeaderNameLower) then Continue;
        if DropBodyHeaders and
           ((HeaderNameLower = 'content-encoding') or
            (HeaderNameLower = 'content-language') or
            (HeaderNameLower = 'content-location') or
            (HeaderNameLower = 'content-type')) then Continue;
        AddSentHeader(AHeaders[I].Name, AHeaders[I].Value);
      end;
      { RFC 9110 section 8.6: a method that defines a meaning for content
        states its length, 0 included; DELETE and OPTIONS define none, so
        they state only the length of a body they have. }
      if (Length(Body) > 0) or ((Method <> 'DELETE') and
         (Method <> 'OPTIONS') and not IsReadOnlyHTTPMethod(Method)) then
        AddSentHeader('Content-Length', IntToStr(Length(Body)));

      if Assigned(Shared) then
        Answered := PerformShared
      else
        Answered := PerformAlone;
      if not Answered then
      begin
        Inc(Retries);
        Continue;
      end;

      { WHATWG Fetch, HTTP fetch: a redirect status is handled by the
        request's redirect mode. "error" is a network error, "manual"
        answers with the redirect response itself, and "follow" runs
        HTTP-redirect fetch, which answers with the response when it has
        no Location. }
      if IsRedirectStatus(Raw.StatusCode) and
         (APolicy.RedirectMode <> hrmManual) then
      begin
        if APolicy.RedirectMode = hrmError then
          raise EHTTPError.Create(REDIRECT_MODE_ERROR_MESSAGE);
        { HTTP-redirect fetch: no Location header answers with the
          response; a present one, even empty, is parsed against the
          response's URL. }
        if HasHeader(Raw.Headers, 'location') then
        begin
          Location := FindHeaderValue(Raw.Headers, 'location');
          // WHATWG Fetch: Location parsed against the response's URL.
          CurrentURL := ResolveHTTPRedirectURL(CurrentURL, Location);
          NextParsed := ParseHTTPURL(CurrentURL);
          { HTTP-redirect fetch: a request that has already been
            redirected AMaxRedirects (20) times fails with a network
            error. }
          if Redirects >= AMaxRedirects then
            raise EHTTPError.CreateFmt(REDIRECT_LIMIT_ERROR_MESSAGE,
              [AMaxRedirects]);
          Inc(Redirects);
          Result.Redirected := True;
          Retries := 0;
          HasLost := False;

          { Fetch removes Authorization once a redirect changes origin.
            Keep caller credentials off every later hop, even if it
            returns here. }
          if not SameHTTPOrigin(Parsed, NextParsed) then
            SendCredentials := False;

          { WHATWG Fetch, HTTP-redirect fetch: 301 or 302 on POST, or 303 on
            any method other than GET or HEAD, turns the request into GET
            and drops its body and body-specific headers (Content-Encoding,
            Content-Language, Content-Location, Content-Type). 307 and 308
            keep the method and body. }
          if (((Raw.StatusCode = HTTP_STATUS_MOVED_PERMANENTLY) or
               (Raw.StatusCode = HTTP_STATUS_FOUND)) and (Method = 'POST')) or
             ((Raw.StatusCode = HTTP_STATUS_SEE_OTHER) and
              not IsReadOnlyHTTPMethod(Method)) then
          begin
            Method := 'GET';
            IsHead := False;
            Body := nil;
            DropBodyHeaders := True;
          end;

          { The next hop reuses this connection only within the origin
            (scheme, host and port), on a message that ended cleanly, and
            only for GET, HEAD or OPTIONS, so a closed keep-alive socket
            never makes the client send a request that changes something
            twice. }
          if not Raw.Reusable or not SameHTTPOrigin(Parsed, NextParsed) or
             not MayRepeatHTTPMethod(Method) then
            ReleaseConnection;
          ARecorder.ReportHop;
          Continue;
        end;
      end;

      // No redirect — build final response; decoding needs no connection
      ReleaseConnection;
      Result.StatusCode := Raw.StatusCode;
      Result.StatusText := Raw.StatusText;
      Result.Headers := Raw.Headers;
      Result.Body := DecodedBody(Raw, MaxBodyBytes, Cancellation, DeadlineNs);
      Result.FinalURL := CurrentURL;
      Break;
    end;
  finally
    ARecorder.EndStep;
    EndSharedUse;
    EndOpening(False);
    CloseConnection;
  end;
end;

function DoRequest(const AMethod, AURL: string;
  const AHeaders: THTTPHeaders; const ABody: TBytes;
  const AMaxRedirects: Integer; const AAllowedHosts: TStrings;
  const ATimeoutMilliseconds: Integer;
  const APolicy: THTTPRequestPolicy): THTTPResponse;
var
  Recorder: THTTPExchangeRecorder;
begin
  Recorder := THTTPExchangeRecorder.Create(APolicy.OnExchange);
  try
    try
      Result := RequestWithRedirects(AMethod, AURL, AHeaders, ABody,
        AMaxRedirects, AAllowedHosts, ATimeoutMilliseconds, APolicy, Recorder);
      Recorder.ReportHop;
    except
      on E: Exception do
      begin
        Recorder.FailHop(E);
        raise;
      end;
    end;
  finally
    Recorder.Free;
  end;
end;

{$ELSE GOCCIA_NO_SOCKETS}

function DoRequest(const AMethod, AURL: string;
  const AHeaders: THTTPHeaders; const ABody: TBytes;
  const AMaxRedirects: Integer; const AAllowedHosts: TStrings;
  const ATimeoutMilliseconds: Integer;
  const APolicy: THTTPRequestPolicy): THTTPResponse;
begin
  Result := Default(THTTPResponse);
  RefuseHostWithoutSockets(HTTPURLHost(AURL));
end;

{$ENDIF GOCCIA_NO_SOCKETS}

{ A header value read off the wire is a byte sequence held one byte per
  character, not a string of code points, so the URL parser (which encodes
  code points as UTF-8) would encode each byte again: the bytes past 0x7F are
  percent-encoded here, as they are, before the parser sees the value. }
function PercentEncodeHeaderBytes(const AText: string): string;
const
  HEX_DIGITS = '0123456789ABCDEF';
var
  I: Integer;
  B: Byte;
begin
  Result := '';
  for I := 1 to Length(AText) do
  begin
    B := Byte(Ord(AText[I]) and $FF);
    if Ord(AText[I]) > 127 then
      Result := Result + '%' + HEX_DIGITS[(B shr 4) + 1] +
        HEX_DIGITS[(B and $0F) + 1]
    else
      Result := Result + AText[I];
  end;
end;

{ An http(s) URL parsed as fetch() sends it: a non-ASCII domain through
  UTS #46 ToASCII, as the URL Standard's host parser does. A domain ToASCII
  refuses is parsed again keeping its code points (AKeepNonASCIIDomain), so
  it reaches the client's own refusal of a non-ASCII host, and the `net`
  checks, as the name the script wrote. }
function ParseHTTPRequestURL(const AURL: string): TGocciaURLRecord; overload;
begin
  Result := ParseURL(AURL);
  if not Result.IsValid then
    Result := ParseURL(AURL, True);
end;

{ As ParseHTTPRequestURL, against ABase (a redirect's Location) }
function ParseHTTPRequestURL(const AURL: string;
  const ABase: TGocciaURLRecord): TGocciaURLRecord; overload;
begin
  Result := ParseURLWithBase(AURL, ABase);
  if not Result.IsValid then
    Result := ParseURLWithBase(AURL, ABase, True);
end;

function NormalizeHTTPRequestURL(const AURL: string): string;
var
  Parsed: TGocciaURLRecord;
  I: Integer;
begin
  Result := AURL;
  for I := 1 to Length(AURL) do
    if (Ord(AURL[I]) < 32) or (Ord(AURL[I]) = 127) then
      Exit;
  { The parser percent-encodes the path's and the query's non-ASCII code
    points as UTF-8, and gives a non-ASCII domain its UTS #46 ToASCII form,
    so the `net` checks and the client see the name new URL() would. }
  Parsed := ParseHTTPRequestURL(AURL);
  if Parsed.IsValid and ((Parsed.Scheme = 'http') or
     (Parsed.Scheme = 'https')) then
    Result := SerializeURL(Parsed, True);
end;

function ResolveHTTPRedirectURL(const ABaseURL, ALocation: string): string;
var
  Base, Target: TGocciaURLRecord;
  Location: string;
begin
  Location := PercentEncodeHeaderBytes(ALocation);
  { As for a request URL, a non-ASCII domain gets its ToASCII form, and one
    ToASCII refuses keeps its name for the client to refuse. }
  Base := ParseHTTPRequestURL(ABaseURL);
  if Base.IsValid then
    Target := ParseHTTPRequestURL(Location, Base)
  else
    Target := ParseHTTPRequestURL(Location);
  if not Target.IsValid then
    raise EHTTPError.Create('Invalid URL: malformed redirect location');
  Result := SerializeURL(Target, True);
end;

// ---------------------------------------------------------------------------
// Public API
// ---------------------------------------------------------------------------

function CreateHTTPConnections: THTTPConnections;
begin
  {$IFDEF GOCCIA_NO_SOCKETS}
  Result := nil;
  {$ELSE}
  Result := THTTPConnectionPool.Create;
  {$ENDIF}
end;

function HTTPGet(const AURL: string;
  const AHeaders: THTTPHeaders; const AAllowedHosts: TStrings;
  const ATimeoutMilliseconds: Integer): THTTPResponse;
begin
  Result := DoRequest('GET', AURL, AHeaders, nil, MAX_REDIRECTS, AAllowedHosts,
    ATimeoutMilliseconds, DefaultHTTPPolicy);
end;

function HTTPGet(const AURL: string;
  const AHeaders: THTTPHeaders; const AAllowedHosts: TStrings;
  const ATimeoutMilliseconds: Integer;
  const APolicy: THTTPRequestPolicy): THTTPResponse;
begin
  Result := DoRequest('GET', AURL, AHeaders, nil, MAX_REDIRECTS, AAllowedHosts,
    ATimeoutMilliseconds, APolicy);
end;

function HTTPHead(const AURL: string;
  const AHeaders: THTTPHeaders; const AAllowedHosts: TStrings;
  const ATimeoutMilliseconds: Integer;
  const APolicy: THTTPRequestPolicy): THTTPResponse;
begin
  Result := DoRequest('HEAD', AURL, AHeaders, nil, MAX_REDIRECTS, AAllowedHosts,
    ATimeoutMilliseconds, APolicy);
end;

function HTTPHead(const AURL: string;
  const AHeaders: THTTPHeaders; const AAllowedHosts: TStrings;
  const ATimeoutMilliseconds: Integer): THTTPResponse;
begin
  Result := DoRequest('HEAD', AURL, AHeaders, nil, MAX_REDIRECTS, AAllowedHosts,
    ATimeoutMilliseconds, DefaultHTTPPolicy);
end;

function HTTPPost(const AURL: string;
  const AHeaders: THTTPHeaders; const ABody: TBytes;
  const AAllowedHosts: TStrings;
  const ATimeoutMilliseconds: Integer): THTTPResponse;
begin
  Result := DoRequest('POST', AURL, AHeaders, ABody, MAX_REDIRECTS,
    AAllowedHosts, ATimeoutMilliseconds, DefaultHTTPPolicy);
end;

function HTTPPost(const AURL: string;
  const AHeaders: THTTPHeaders; const ABody: TBytes;
  const AAllowedHosts: TStrings;
  const ATimeoutMilliseconds: Integer;
  const APolicy: THTTPRequestPolicy): THTTPResponse;
begin
  Result := DoRequest('POST', AURL, AHeaders, ABody, MAX_REDIRECTS,
    AAllowedHosts, ATimeoutMilliseconds, APolicy);
end;

function HTTPRequest(const AMethod, AURL: string;
  const AHeaders: THTTPHeaders; const ABody: TBytes;
  const AAllowedHosts: TStrings;
  const ATimeoutMilliseconds: Integer;
  const APolicy: THTTPRequestPolicy): THTTPResponse;
begin
  if not IsReadOnlyHTTPMethod(AMethod) and (AMethod <> 'POST') and
     (AMethod <> 'PUT') and (AMethod <> 'PATCH') and
     (AMethod <> 'DELETE') and (AMethod <> 'OPTIONS') then
    raise EHTTPError.Create('Unsupported HTTP method');
  Result := DoRequest(AMethod, AURL, AHeaders, ABody, MAX_REDIRECTS,
    AAllowedHosts, ATimeoutMilliseconds, APolicy);
end;

end.
