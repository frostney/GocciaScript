unit HTTPTypes;

// The wire-facing TYPES of the HTTP client, split out of HTTPClient
// so abstraction layers (Goccia.FetchManager's abstract base, the
// fetch builtin's request assembly) can name THTTPHeaders without
// pulling the socket implementation into their unit closure —
// HTTPClient itself does not compile on runtimes without BSD
// sockets (the Lakon WASM lane). HTTPClient re-exports these under
// their original names, so existing native consumers are untouched.

{$I Shared.inc}

interface

uses
  SysUtils,

  NetworkCancellation;

type
  THTTPHeader = record
    Name: string;
    Value: string;
  end;

  THTTPHeaders = array of THTTPHeader;

  THTTPResponse = record
    StatusCode: Integer;
    StatusText: string;
    Headers: THTTPHeaders;
    Body: TBytes;
    FinalURL: string;
    Redirected: Boolean;
  end;

  EHTTPError = class(Exception);

  { Raised when THTTPRequestPolicy.HostCheck refuses a destination. Scope is
    the destination as a request would name it — host, plus a non-default
    port — never a resolved address. }
  EHTTPDestinationDenied = class(EHTTPError)
  private
    FScope: string;
  public
    constructor CreateDenied(const AScope, AReason: string);
    property Scope: string read FScope;
  end;

  { Asked for every hop of a request, redirects included: once with
    AResolvedAddress empty before the name is looked up, and once for each
    candidate address before connecting. Returning False excludes the address
    or refuses the hop when checking its name. AReason says why. Runs on the
    thread performing the request. }
  THTTPHostCheck = function(const AHost: string; const APort: Integer;
    const AResolvedAddress: string; out AReason: string): Boolean of object;

  { Method-aware destination policy consulted on every hop, including after a
    redirect changes the method to GET (a POST's 301/302, a 303 of any method
    but GET and HEAD) or keeps it. When returning False, setting AMethodDenied
    to True marks the denial scope with AMethod (e.g. `POST api.example.com`)
    because the host itself is permitted only for other methods. }
  THTTPMethodHostCheck = function(const AMethod, AHost: string;
    const APort: Integer; const AResolvedAddress: string;
    out AReason: string; out AMethodDenied: Boolean): Boolean of object;

  { What a request does with a redirect response (WHATWG Fetch, a request's
    redirect mode, the RequestRedirect enum): follow it (the default), fail
    with a network error, or answer with the redirect response itself. }
  THTTPRedirectMode = (hrmFollow, hrmError, hrmManual);

  { The steps of one hop, in the order it makes them. hesLookup includes the
    checks of the addresses it finds; hesConnect covers every address tried;
    hesSecure is the TLS handshake; hesWait ends at the response's first
    byte, an interim response's included. A hop on an open connection makes
    no lookup, connection or handshake, and one to a name the policy refuses,
    or that was cancelled before it began, makes no step. }
  THTTPExchangeStep = (hesLookup, hesConnect, hesSecure, hesSend, hesWait,
    hesReceive);

  { One hop of a request: what was sent, what came back and how long each
    step took. StartedNanoseconds and FinishedNanoseconds are GetNanoseconds
    readings (TimingUtils). }
  THTTPExchange = record
    Method: string;
    { The hop's URL, without its fragment. }
    URL: string;
    { Every header field as it was sent, the client's own included; empty for
      a hop that ended before it could send. }
    RequestHeaders: THTTPHeaders;
    { The request line and the header fields; the body alone. }
    RequestHeaderBytes: Integer;
    RequestBodyBytes: Integer;
    { The address connected to; empty for a hop that connected to none. }
    RemoteAddress: string;
    { The hop used a connection an earlier one had opened. }
    ReusedConnection: Boolean;
    { The version the status line names, such as 'HTTP/1.1', or 'HTTP/2', which
      has no status text. This and the fields down to ResponseBodyBytes are
      empty for a hop no response's headers arrived for. }
    ResponseProtocol: string;
    StatusCode: Integer;
    StatusText: string;
    { In the order they arrived, their names in lower case and their values
      without the white space around them, as THTTPResponse.Headers. }
    ResponseHeaders: THTTPHeaders;
    { The status line and the header fields as received; the body without its
      chunked framing and before its content codings are undone (0 for one
      that was not read whole). }
    ResponseHeaderBytes: Integer;
    ResponseBodyBytes: Integer;
    { The start on the wall clock, since the Unix epoch. }
    StartedEpochNanoseconds: Int64;
    StartedNanoseconds: Int64;
    FinishedNanoseconds: Int64;
    { Each step's time, up to the failure for the one that failed, and
      HTTP_STEP_NOT_MADE for a step the hop did not make. What they leave of
      the hop's whole time was spent on none of them, such as an attempt on
      an open connection the server had closed, or the wait for another
      request to open one that both use. }
    StepNanoseconds: array[THTTPExchangeStep] of Int64;
    { Why the request ended here without a response: the hop failed, or its
      redirect could not be followed or its body not decoded. Empty
      otherwise. And the destination, when its check refused it
      (EHTTPDestinationDenied.Scope). }
    Error: string;
    DeniedScope: string;
  end;

  { Called once for each hop, in order, on the thread that performs the
    request: for a redirect before the next hop begins, for the last hop once
    the request has succeeded or failed. An event that raises fails the
    request. }
  THTTPExchangeEvent = procedure(const AExchange: THTTPExchange) of object;

  { Connections that stay open between requests. A request whose policy names
    one leaves its connection there when its response ended cleanly, and a
    GET or HEAD request to the same origin takes it, after the checks of the
    policy it carries. Requests on any thread may share one. The caller keeps
    it until every request that uses it has ended; freeing it closes what is
    idle. Only HTTPClient.CreateHTTPConnections makes one the client can
    use. }
  THTTPConnections = class
  public
    { Closes every idle connection, and from then on each one a request still
      uses as soon as its response has been read. }
    procedure Close; virtual; abstract;
  end;

  { Per-request network policy.

    Separate from the allowlist because the allowlist answers "which names may
    this script reach" while these answer "what may those names resolve to,
    and how much may they return" — questions the allowlist cannot express.
    Use DefaultHTTPPolicy to get the historical behavior.

    Lives here rather than in HTTPClient for the same reason THTTPHeaders
    does: the fetch manager's abstract base carries a policy in its interface
    and must not pull the socket implementation into its unit closure. }
  THTTPRequestPolicy = record
    { Exclude private and other non-public IPv4 or IPv6 destinations. Applied
      to each resolved address on the initial request and every redirect hop. }
    DenyPrivateRanges: Boolean;
    { Hard ceiling on the response body, in bytes. Zero selects
      DEFAULT_MAX_RESPONSE_BODY_BYTES. }
    MaxResponseBytes: Integer;
    { Optional destination policy consulted on every hop; see
      THTTPHostCheck. }
    HostCheck: THTTPHostCheck;
    { Optional method-aware destination policy consulted ahead of HostCheck on
      every hop; see THTTPMethodHostCheck. }
    MethodHostCheck: THTTPMethodHostCheck;
    { What the request does with a redirect response; see
      THTTPRedirectMode. DefaultHTTPPolicy sets hrmFollow; start from it
      rather than from an uninitialized record. }
    RedirectMode: THTTPRedirectMode;
    { Optional: once cancelled, the request ends within one poll of
      NETWORK_CANCELLATION_POLL_MILLISECONDS, wherever it waits on the
      network, and raises EHTTPError (HTTP_REQUEST_CANCELLED_MESSAGE). The
      caller keeps its reference for the length of the call. }
    Cancellation: TNetworkCancellation;
    { Optional: told of every hop the request made; see THTTPExchangeEvent. }
    OnExchange: THTTPExchangeEvent;
    { Optional: the connections this request shares with others. Without them
      it closes its own when it ends. }
    Connections: THTTPConnections;
  end;

  THTTPParsedURL = record
    Scheme: string;
    Host: string;
    Port: Integer;
    Path: string;
  end;

const
  { Ceiling on a response body when the caller states no preference. Matches
    the limit that was hard-coded in HTTPClient before it became configurable,
    so an embedder that never sets a policy sees no behavior change. }
  DEFAULT_MAX_RESPONSE_BODY_BYTES = 8 * 1024 * 1024;
  { The error of a request its policy's Cancellation ended. }
  HTTP_REQUEST_CANCELLED_MESSAGE = 'HTTP request cancelled';
  { The error of a request that took longer than it may. }
  HTTP_REQUEST_TIMED_OUT_MESSAGE = 'HTTP request timed out';
  HTTP_RESPONSE_LIMIT_MESSAGE = 'HTTP response exceeds %d byte limit';
  HTTP_BODY_LIMIT_MESSAGE = 'HTTP response body exceeds %d byte limit';
  HTTP_BODY_CUT_SHORT_MESSAGE =
    'HTTP response body ended before its declared length';
  HTTP_MALFORMED_RESPONSE_MESSAGE = 'Invalid HTTP response: %s';
  HTTP_MALFORMED_LENGTH_REASON = 'malformed Content-Length';
  { What a length larger than any body limit parses to. }
  HTTP_LENGTH_OVERSIZED = Int64(High(Integer)) + 1;
  { The most a response's header fields may take. }
  MAX_HTTP_RESPONSE_HEADER_BYTES = 64 * 1024;
  { The first status there is, an interim response's, and the first one of a
    final response (RFC 9110 section 15). }
  HTTP_STATUS_FIRST = 100;
  HTTP_STATUS_FIRST_FINAL = 200;
  HTTP_STATUS_SWITCHING_PROTOCOLS = 101;
  HTTP_STATUS_NO_CONTENT = 204;
  HTTP_STATUS_RESET_CONTENT = 205;
  HTTP_STATUS_NOT_MODIFIED = 304;
  { WHATWG Fetch's redirect statuses. }
  HTTP_STATUS_MOVED_PERMANENTLY = 301;
  HTTP_STATUS_FOUND = 302;
  HTTP_STATUS_SEE_OTHER = 303;
  HTTP_STATUS_TEMPORARY_REDIRECT = 307;
  HTTP_STATUS_PERMANENT_REDIRECT = 308;
  HTTP_STATUS_REQUEST_TIMEOUT = 408;
  { THTTPExchange.StepNanoseconds of a step the hop did not make. }
  HTTP_STEP_NOT_MADE = -1;

function DefaultHTTPPolicy: THTTPRequestPolicy;

{ Parses an absolute http(s) URL into scheme/host/port/path. This is pure
  string work with no socket dependency, so it lives here rather than in
  HTTPClient: socket-free layers (the fetch builtin's host validation, the
  Lakon WASM lane) can canonicalize a URL without pulling the socket closure.
  HTTPClient re-exports these under their original names. }
function ParseHTTPURL(const AURL: string;
  const ARequireSupportedScheme: Boolean = True;
  const AAllowUserInfo: Boolean = False): THTTPParsedURL;
function HTTPURLHost(const AURL: string): string;
function HTTPURLAuditHost(const AURL: string): string;
{ True for GET and HEAD, in upper case: the methods a request may be sent
  again for, as they change nothing on the server, and the ones fetch() sends
  without a body. }
function IsReadOnlyHTTPMethod(const AMethod: string): Boolean;
function IsRedirectStatus(const AStatus: Integer): Boolean;
{ Whether a response with AStatus has no body whatever its fields say (RFC 9112
  section 6.3): an interim one, 204 and 304. }
function HTTPStatusHasNoBody(const AStatus: Integer): Boolean;
{ A field, its name in lower case, that signs a request in. }
function IsCredentialHTTPHeader(const AName: string): Boolean;
{ A Content-Length value: decimal digits and nothing else. A value larger
  than any Integer parses to HTTP_LENGTH_OVERSIZED, which every body limit
  refuses. }
function TryParseHTTPContentLength(const AText: string;
  out ALength: Int64): Boolean;
{ The length AHeaders, their names in lower case, declare, or -1 for none.
  False when a Content-Length is none, or two of them differ (RFC 9112 section
  6.3; Fetch's "extract a length"). }
function TryReadHTTPContentLength(const AHeaders: THTTPHeaders;
  out ALength: Int64): Boolean;
{ A destination as a request names it, for a net refusal's scope and the Host
  header: the host (an IPv6 literal in brackets), plus the port when it is
  not the scheme's default. Never a resolved address. }
function HTTPDestinationScope(const AParsed: THTTPParsedURL): string;

{ The request text checks the client makes before it writes a request: a
  value with a control character (a tab only where AAllowTab) raises
  EHTTPError `Invalid HTTP <AKind>`. Socket-free, so a layer that hands a
  request to something other than the client can apply the same checks. }
procedure ValidateHTTPRequestText(const AValue, AKind: string;
  const AAllowTab: Boolean);
{ The client's checks on a request's header list, header by header, in the
  order it makes them while writing the request. A name or value is a
  ByteString, written one byte per code unit: a code unit above U+00FF
  raises `Invalid HTTP header name` or `Invalid HTTP header value`. }
procedure ValidateHTTPRequestHeaders(const AHeaders: THTTPHeaders);

implementation

uses
  StringIndex;

function DefaultHTTPPolicy: THTTPRequestPolicy;
begin
  Result.DenyPrivateRanges := False;
  Result.MaxResponseBytes := DEFAULT_MAX_RESPONSE_BODY_BYTES;
  Result.HostCheck := nil;
  Result.MethodHostCheck := nil;
  Result.RedirectMode := hrmFollow;
  Result.Cancellation := nil;
  Result.OnExchange := nil;
  Result.Connections := nil;
end;

function HTTPStatusHasNoBody(const AStatus: Integer): Boolean;
begin
  Result := (AStatus div 100 = 1) or (AStatus = HTTP_STATUS_NO_CONTENT) or
    (AStatus = HTTP_STATUS_NOT_MODIFIED);
end;

function TryReadHTTPContentLength(const AHeaders: THTTPHeaders;
  out ALength: Int64): Boolean;
var
  FieldLength: Int64;
  Header: THTTPHeader;
begin
  ALength := -1;
  for Header in AHeaders do
    if Header.Name = 'content-length' then
    begin
      if not TryParseHTTPContentLength(Header.Value, FieldLength) or
         ((ALength >= 0) and (FieldLength <> ALength)) then
        Exit(False);
      ALength := FieldLength;
    end;
  Result := True;
end;

constructor EHTTPDestinationDenied.CreateDenied(const AScope, AReason: string);
begin
  inherited Create('fetch destination not allowed: ' + AScope + ' (' +
    AReason + ')');
  FScope := AScope;
end;

{ A bracketed authority must hold an IPv6 literal, not an arbitrary name:
  without this check ParseHTTPURL would strip the brackets off
  `[allowed.example]` and hand back `allowed.example` as a valid host, so a
  malformed URL would slip past the invalid-URL reject+audit path in
  TGocciaGlobalFetch.ValidateHost. This is deliberately a plausibility gate,
  not a full RFC 4291 parser: the address portion must contain a ':' and use
  only IPv6-legal characters (hex digits, ':', '.', for embedded IPv4), with an
  optional non-empty '%zone' suffix (RFC 6874), which is enough to keep a
  hostname from masquerading as an IPv6 literal. }
function IsPlausibleIPv6Literal(const AContent: string): Boolean;
var
  I, PercentPos: Integer;
  AddressPart: string;
  HasColon: Boolean;
begin
  Result := False;
  if AContent = '' then
    Exit;
  PercentPos := Pos('%', AContent);
  if PercentPos > 0 then
  begin
    // A zone identifier follows '%'; require it to be non-empty and validate
    // only the address portion that precedes it.
    if PercentPos = Length(AContent) then
      Exit;
    AddressPart := Copy(AContent, 1, PercentPos - 1);
  end
  else
    AddressPart := AContent;
  if AddressPart = '' then
    Exit;
  HasColon := False;
  for I := 1 to Length(AddressPart) do
    case AddressPart[I] of
      '0'..'9', 'a'..'f', 'A'..'F', '.':
        ;
      ':':
        HasColon := True;
    else
      Exit;
    end;
  Result := HasColon;
end;

{ A URI scheme must match RFC 3986 §3.1 syntax —
  scheme = ALPHA *( ALPHA / DIGIT / "+" / "-" / "." ) — i.e. non-empty, first
  character a letter, remaining characters letters/digits/'+'/'-'/'.'. Without
  this gate ParseHTTPURL would accept an empty scheme (`://allowed.example`) or
  one with illegal characters (`ht*tp://allowed.example`) whenever
  ARequireSupportedScheme is False, returning a bare host that skips the fetch
  invalid-URL reject+audit path in TGocciaGlobalFetch.ValidateHost. The scheme
  is validated on the raw (case-preserved) text; letter-case does not affect
  validity. }
function IsValidURIScheme(const AScheme: string): Boolean;
var
  I: Integer;
begin
  Result := False;
  if AScheme = '' then
    Exit;
  case AScheme[1] of
    'a'..'z', 'A'..'Z':
      ;
  else
    Exit;
  end;
  for I := 2 to Length(AScheme) do
    case AScheme[I] of
      'a'..'z', 'A'..'Z', '0'..'9', '+', '-', '.':
        ;
    else
      Exit;
    end;
  Result := True;
end;

function ParseHTTPURL(const AURL: string;
  const ARequireSupportedScheme: Boolean = True;
  const AAllowUserInfo: Boolean = False): THTTPParsedURL;
var
  S, Rest, HostContent, RawScheme: string;
  I, AuthorityEnd, ColonCount, ParsedPort: Integer;
  PortText: string;
begin
  Result.Scheme := '';
  Result.Host := '';
  Result.Port := 0;
  Result.Path := '/';

  S := AURL;
  for I := 1 to Length(S) do
    if (Ord(S[I]) < 32) or (Ord(S[I]) = 127) then
      raise EHTTPError.Create('Invalid URL: control character');

  // Scheme
  I := Pos('://', S);
  if I > 0 then
  begin
    RawScheme := Copy(S, 1, I - 1);
    if not IsValidURIScheme(RawScheme) then
      raise EHTTPError.Create('Invalid URL: malformed scheme');
    Result.Scheme := LowerCase(RawScheme);
    Rest := Copy(S, I + 3, Length(S));
  end
  else
    raise EHTTPError.Create('Invalid URL: missing scheme');

  if ARequireSupportedScheme and
     (Result.Scheme <> 'http') and (Result.Scheme <> 'https') then
    raise EHTTPError.Create('Unsupported scheme: ' + Result.Scheme);

  AuthorityEnd := Length(Rest) + 1;
  for I := 1 to Length(Rest) do
    // CharInSet: `in` would convert a non-ASCII character to '?' first and end the authority at it
    if CharInSet(Rest[I], ['/', '?', '#']) then
    begin
      AuthorityEnd := I;
      Break;
    end;
  if AuthorityEnd <= Length(Rest) then
  begin
    Result.Path := Copy(Rest, AuthorityEnd, MaxInt);
    Rest := Copy(Rest, 1, AuthorityEnd - 1);
    I := Pos('#', Result.Path);
    if I > 0 then
      Delete(Result.Path, I, MaxInt);
    if (Result.Path <> '') and (Result.Path[1] = '?') then
      Result.Path := '/' + Result.Path;
  end;

  I := LastCharIndex('@', Rest);
  if I > 0 then
  begin
    if not AAllowUserInfo then
      raise EHTTPError.Create('Invalid URL: userinfo is not allowed');
    Rest := Copy(Rest, I + 1, MaxInt);
  end;

  // Parse host:port
  if (Length(Rest) > 0) and (Rest[1] = '[') then
  begin
    // IPv6 — strip brackets for DNS resolution
    I := Pos(']', Rest);
    if I > 1 then
    begin
      HostContent := Copy(Rest, 2, I - 2);
      if not IsPlausibleIPv6Literal(HostContent) then
        raise EHTTPError.Create('Invalid URL: malformed IPv6 authority');
      Result.Host := LowerCase(HostContent);
      Rest := Copy(Rest, I + 1, Length(Rest));
      if (Length(Rest) > 0) and (Rest[1] = ':') then
      begin
        PortText := Copy(Rest, 2, MaxInt);
        ParsedPort := StrToIntDef(PortText, -1);
        if (ParsedPort < 1) or (ParsedPort > 65535) then
          raise EHTTPError.Create('Invalid URL: invalid port');
        Result.Port := ParsedPort;
      end
      else if Rest <> '' then
        raise EHTTPError.Create('Invalid URL: malformed IPv6 authority');
    end
    else
      raise EHTTPError.Create('Invalid URL: malformed IPv6 authority');
  end
  else
  begin
    ColonCount := 0;
    for I := 1 to Length(Rest) do
      if Rest[I] = ':' then
        Inc(ColonCount);
    if ColonCount > 1 then
      raise EHTTPError.Create('Invalid URL: IPv6 address must use brackets');
    I := Pos(':', Rest);
    if I > 0 then
    begin
      Result.Host := LowerCase(Copy(Rest, 1, I - 1));
      PortText := Copy(Rest, I + 1, MaxInt);
      ParsedPort := StrToIntDef(PortText, -1);
      if (ParsedPort < 1) or (ParsedPort > 65535) then
        raise EHTTPError.Create('Invalid URL: invalid port');
      Result.Port := ParsedPort;
    end
    else
      Result.Host := LowerCase(Rest);
  end;

  if Result.Host = '' then
    raise EHTTPError.Create('Invalid URL: empty host');

  // Default ports
  if Result.Port = 0 then
  begin
    if Result.Scheme = 'https' then
      Result.Port := 443
    else
      Result.Port := 80;
  end;

  if Result.Path = '' then
    Result.Path := '/';
end;

function HTTPURLHost(const AURL: string): string;
begin
  // Host validation is synchronous, but fetch network failures (including an
  // unsupported scheme) are delivered through the returned promise. Parse the
  // authority canonically here while leaving scheme enforcement to DoRequest.
  Result := ParseHTTPURL(AURL, False).Host;
end;

function HTTPURLAuditHost(const AURL: string): string;
begin
  // This parser is only for capability-audit subjects. It canonicalizes the
  // destination after userinfo without relaxing request validation.
  Result := ParseHTTPURL(AURL, False, True).Host;
end;

function IsReadOnlyHTTPMethod(const AMethod: string): Boolean;
begin
  Result := (AMethod = 'GET') or (AMethod = 'HEAD');
end;

function IsRedirectStatus(const AStatus: Integer): Boolean;
begin
  Result := (AStatus = HTTP_STATUS_MOVED_PERMANENTLY) or
    (AStatus = HTTP_STATUS_FOUND) or (AStatus = HTTP_STATUS_SEE_OTHER) or
    (AStatus = HTTP_STATUS_TEMPORARY_REDIRECT) or
    (AStatus = HTTP_STATUS_PERMANENT_REDIRECT);
end;

function IsCredentialHTTPHeader(const AName: string): Boolean;
begin
  Result := (AName = 'authorization') or (AName = 'cookie') or
    (AName = 'proxy-authorization');
end;

function TryParseHTTPContentLength(const AText: string;
  out ALength: Int64): Boolean;
var
  I: Integer;
begin
  ALength := 0;
  Result := AText <> '';
  for I := 1 to Length(AText) do
  begin
    if not CharInSet(AText[I], ['0'..'9']) then
      Exit(False);
    if ALength < HTTP_LENGTH_OVERSIZED then
      ALength := ALength * 10 + Ord(AText[I]) - Ord('0');
    if ALength > HTTP_LENGTH_OVERSIZED then
      ALength := HTTP_LENGTH_OVERSIZED;
  end;
end;

procedure ValidateHTTPRequestText(const AValue, AKind: string;
  const AAllowTab: Boolean);
const
  DELETE_CHARACTER = 127;
  FIRST_PRINTABLE_CHARACTER = 32;
  TAB_CHARACTER = 9;
var
  I, Code: Integer;
begin
  for I := 1 to Length(AValue) do
  begin
    Code := Ord(AValue[I]);
    if (Code = DELETE_CHARACTER) or
       ((Code < FIRST_PRINTABLE_CHARACTER) and
        not (AAllowTab and (Code = TAB_CHARACTER))) then
      raise EHTTPError.CreateFmt('Invalid HTTP %s', [AKind]);
  end;
end;

{ every code unit is one byte: U+0000 to U+00FF (Web IDL's ByteString) }
function IsByteString(const AValue: string): Boolean;
const
  LAST_BYTE = $FF;
var
  I: Integer;
begin
  for I := 1 to Length(AValue) do
    if Ord(AValue[I]) > LAST_BYTE then
      Exit(False);
  Result := True;
end;

procedure ValidateHTTPRequestHeaders(const AHeaders: THTTPHeaders);
var
  I: Integer;
  HeaderName: string;
begin
  for I := 0 to High(AHeaders) do
  begin
    HeaderName := AHeaders[I].Name;
    ValidateHTTPRequestText(HeaderName, 'header name', False);
    ValidateHTTPRequestText(AHeaders[I].Value, 'header value', True);
    if not IsByteString(HeaderName) then
      raise EHTTPError.Create('Invalid HTTP header name');
    if not IsByteString(AHeaders[I].Value) then
      raise EHTTPError.Create('Invalid HTTP header value');
    if (HeaderName = '') or (Pos(':', HeaderName) > 0) or
       (Pos(' ', HeaderName) > 0) or (Pos(#9, HeaderName) > 0) then
      raise EHTTPError.Create('Invalid HTTP header name');
  end;
end;

function HTTPDestinationScope(const AParsed: THTTPParsedURL): string;
begin
  if Pos(':', AParsed.Host) > 0 then
    Result := '[' + AParsed.Host + ']'
  else
    Result := AParsed.Host;
  if not (((AParsed.Scheme = 'http') and (AParsed.Port = 80)) or
          ((AParsed.Scheme = 'https') and (AParsed.Port = 443))) then
    Result := Result + ':' + IntToStr(AParsed.Port);
end;

end.
