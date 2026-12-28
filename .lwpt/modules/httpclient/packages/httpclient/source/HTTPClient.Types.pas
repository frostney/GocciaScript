unit HTTPClient.Types;

{ What a request is made of and what comes back: headers, options, responses,
  exchange events, errors and URLs. Uses no sockets, so a layer that only
  describes requests does not pull the client in. HTTPClient passes these
  names on. }

{$I Shared.inc}

interface

uses
  SysUtils,

  HTTPClient.Cancellation,
  TransportSecurity.Options;

type
  THTTPHeader = record
    Name: string;
    Value: string;
  end;

  { For a request, a name that is no token or a value with a control character
    other than tab fails it before any connection. Once a redirect leaves the
    origin (scheme, host and port) of the first URL, Authorization, Cookie and
    Proxy-Authorization are sent on no later hop. Every other header still
    is, so a caller that sends a credential in one of its own sets
    MaximumRedirects to 0. A redirect that turns the request into a GET also
    drops the headers that describe its content. }
  THTTPHeaders = array of THTTPHeader;

  THTTPResponse = record
    StatusCode: Integer;
    StatusText: string;
    { In the order they arrived, their names in lower case. }
    Headers: THTTPHeaders;
    Body: TBytes;
    FinalURL: string;
    Redirected: Boolean;
  end;

  EHTTPError = class(Exception);
  { The response body is larger than MaxResponseBodyBytes. Raised as soon as
    the limit is known to be exceeded (a declared Content-Length, a chunk
    size, or the received bytes), before the excess is read, or once a coded
    body decodes to more. }
  EHTTPResponseTooLarge = class(EHTTPError)
  public
    constructor CreateForLimit(const AMaximumBytes: Int64);
  end;
  { TLS refused the peer: its certificate chain, validity, purpose, or host
    name failed verification (ETransportSecurityVerificationError). Unlike
    other transport failures, retrying the same request cannot succeed. }
  EHTTPTLSVerificationError = class(EHTTPError);
  { The request took longer than RequestTimeoutMilliseconds. }
  EHTTPRequestTimeout = class(EHTTPError);
  { The request's Cancellation was cancelled. }
  EHTTPRequestCancelled = class(EHTTPError);
  { HostCheck or MethodHostCheck refused a destination. }
  EHTTPDestinationDenied = class(EHTTPError)
  private
    FScope: string;
  public
    constructor CreateDenied(const AScope, AReason: string);
    { The destination as a request names it: the host, plus a port that is not
      the scheme's own, never a resolved address. The method comes first when
      only that was refused, as in `POST api.example.com`. }
    property Scope: string read FScope;
  end;

  { How a request treats destinations whose address is not globally
    reachable according to the IANA IPv4 and IPv6 special-purpose address
    registries (loopback, private-use, link-local, shared, documentation,
    benchmarking, multicast, reserved, and similar ranges). }
  THTTPPrivateAddressPolicy = (
    { No address classification. }
    papAllow,
    { Every hop, including the first, connects only to a globally reachable
      address. }
    papDeny
  );

  { Per-request destination policy, applied to the initial request and to
    every redirect hop, in this order: the scheme check, then the host
    allowlist (before any name resolution, so a refused host causes no DNS
    lookup and no connection), then the address policy. The host is resolved
    once into binary addresses, each is classified, and the connection dials
    only those the policy allows; TLS still verifies the peer against the host
    name. }
  THTTPDestinationPolicy = record
    { Case-insensitive exact host names; empty allows any host. }
    AllowedHosts: TStringArray;
    PrivateAddressPolicy: THTTPPrivateAddressPolicy;
    { Refuse any hop, including a redirect target, whose scheme is not
      https, so a redirect can never downgrade to plaintext. }
    RequireHTTPS: Boolean;
  end;

  { Asked about every hop of a request: once with AResolvedAddress empty
    before the name is looked up, and once for each address it has before
    connecting. False refuses the hop, or leaves the address out; AReason says
    why. Runs on the thread that performs the request, after the allowlist. }
  THTTPHostCheck = function(const AHost: string; const APort: Integer;
    const AResolvedAddress: string; out AReason: string): Boolean of object;
  { The same with the hop's method, which a redirect can change. When it
    returns False, AMethodDenied says that the host is permitted for other
    methods. }
  THTTPMethodHostCheck = function(const AMethod, AHost: string;
    const APort: Integer; const AResolvedAddress: string;
    out AReason: string; out AMethodDenied: Boolean): Boolean of object;

  { What a request does with a redirect response. }
  THTTPRedirectMode = (
    { Follow it, up to MaximumRedirects. }
    hrmFollow,
    { Fail. }
    hrmError,
    { Return it. }
    hrmManual
  );

  { The steps of one hop, in the order it makes them. hesLookup includes the
    checks of the addresses it finds; hesConnect covers every address tried;
    hesSecure is the TLS handshake; hesWait ends at the response's first
    byte. A hop the policy refuses by name makes none. }
  THTTPExchangeStep = (hesLookup, hesConnect, hesSecure, hesSend, hesWait,
    hesReceive);

  { One hop of a request: what was sent, what came back and how long each
    step took. }
  THTTPExchange = record
    Method: string;
    URL: string;
    { Every header field as it was sent, the client's own included; empty for
      a hop that ended before it could send. }
    RequestHeaders: THTTPHeaders;
    { The request line and the header fields; the body alone. }
    RequestHeaderBytes: Integer;
    RequestBodyBytes: Integer;
    { The address connected to; empty for a hop that connected to none. }
    RemoteAddress: string;
    { An earlier hop or request opened the connection. }
    ReusedConnection: Boolean;
    { The version the status line names, such as 'HTTP/1.1', or 'HTTP/2'. This
      and the fields down to ResponseBodyBytes are empty for a hop no
      response's headers arrived for. }
    ResponseProtocol: string;
    StatusCode: Integer;
    StatusText: string;
    ResponseHeaders: THTTPHeaders;
    { The status line and the header fields as received; the body without its
      chunked framing (0 for one that was not read whole). }
    ResponseHeaderBytes: Integer;
    ResponseBodyBytes: Integer;
    { The start on the wall clock, since the Unix epoch. }
    StartedEpochNanoseconds: Int64;
    { HTTPClient.Clock's MonotonicNanoseconds. }
    StartedNanoseconds: Int64;
    FinishedNanoseconds: Int64;
    { Each step's time, up to the failure for the one that failed, and
      HTTP_STEP_NOT_MADE for a step the hop did not make. What they leave of
      the hop's whole time was spent on none of them. }
    StepNanoseconds: array[THTTPExchangeStep] of Int64;
    { Why the request ended at this hop without a response, or ''. And the
      destination, when its check refused it (EHTTPDestinationDenied.Scope). }
    Error: string;
    DeniedScope: string;
  end;

  { Called once for each hop, in order, on the thread that performs the
    request: for a redirect before the next hop begins, for the last hop once
    the request has succeeded or failed. An event that raises fails the
    request. }
  THTTPExchangeEvent = procedure(const AExchange: THTTPExchange) of object;

  THTTPParsedURL = record
    Scheme: string;
    { Without the brackets of an IPv6 address. }
    Host: string;
    Port: Integer;
    { What the request line asks for. }
    Path: string;
  end;

  { How a request reads URLs. A program with a URL parser of its own names a
    descendant in THTTPRequestOptions.URLParser. Each method raises EHTTPError
    for text it refuses. }
  THTTPURLParser = class
  public
    { The first URL as the request uses it, and as FinalURL returns it when
      there was no redirect. }
    class function Normalize(const AURL: string): string; virtual;
    { The URL ALocation, a redirect's Location value, names in a response from
      ABaseURL. '' when it names none, which makes that response the
      answer. }
    class function Resolve(const ABaseURL,
      ALocation: string): string; virtual;
    { The parts of a URL one of the other two returned. The client refuses a
      Host or Path with a space or control character, a Host that is not in
      ASCII, a Scheme that is not exactly http or https and a Port outside 1
      to 65535. }
    class function Parse(const AURL: string): THTTPParsedURL; virtual;
  end;

  THTTPURLParserClass = class of THTTPURLParser;

  { Raises once the request is over. }
  THTTPCheck = procedure of object;

  { Undoes the content codings of response bodies, such as gzip. Naming a
    descendant in THTTPRequestOptions.ContentDecoder links its decoders;
    HTTPClient.ContentCodings has one. }
  THTTPContentDecoder = class
  public
    { The Accept-Encoding value a request sends. }
    class function Accepted(const AIsHTTPS: Boolean): string;
      virtual; abstract;
    { ABody as it was before the codings that AContentEncoding, every such
      field of the response as one list, names. Raises EHTTPResponseTooLarge
      past AMaximumBytes and EHTTPError for a body that does not decode.
      ACheck is called now and then during long work. }
    class function Decode(const AContentEncoding: string;
      const ABody: TBytes; const AMaximumBytes: Integer;
      const ACheck: THTTPCheck): TBytes; virtual; abstract;
  end;

  THTTPContentDecoderClass = class of THTTPContentDecoder;

  { Connections that stay open between requests, on any thread. Naming one in
    THTTPRequestOptions.Connections links the code for them;
    HTTPClient.Connections has the class. The caller frees it once no request
    uses it any more. }
  THTTPConnections = class
  public
    { Closes every idle connection, and from now on each other one when the
      request on it ends. }
    procedure Close; virtual; abstract;
  end;

  THTTPRequestOptions = record
    MaxResponseBodyBytes: Int64;
    { For a response's head, the interim responses before it included, and for
      each chunk-size line and the trailer section of a chunked body. }
    MaxResponseHeaderBytes: Integer;
    { For the whole request, redirects included. HTTP_NO_TIMEOUT sets none. }
    RequestTimeoutMilliseconds: QWord;
    { How many redirects to follow. The next one is the answer, or an error
      with RedirectLimitIsError. }
    MaximumRedirects: Integer;
    RedirectLimitIsError: Boolean;
    RedirectMode: THTTPRedirectMode;
    Destination: THTTPDestinationPolicy;
    { Checks of the caller's own, which run after Destination's scheme and
      host checks. HostCheck is not asked when there is a MethodHostCheck. }
    HostCheck: THTTPHostCheck;
    MethodHostCheck: THTTPMethodHostCheck;
    { Optional canonical literal IPv4 address dialled for the first hop
      without name resolution. The URL still supplies the Host header and
      the TLS server name; redirects dial their own hosts. Cannot be combined
      with an address policy. Empty dials the URL host as usual. }
    ConnectAddress: string;
    { Outbound TLS client options (trust anchors, client identity, insecure
      mode) for https hops to the request's own origin: the same scheme,
      host, and port as the initial URL. A redirect to any other origin
      connects with the default options (system trust, full verification,
      no client certificate), so a client certificate, private trust
      anchors, or an insecure exemption never follow a redirect off the
      configured origin. The zero value is today's behaviour. Invalid
      options fail before any connection is attempted. }
    TLS: TTransportSecurityClientOptions;
    { nil for this package's own. }
    URLParser: THTTPURLParserClass;
    { nil asks for no coding and returns every body as it came. Otherwise
      the request asks for the decoder's codings, unless AHeaders have an
      Accept-Encoding, and Body is the decoded body, within
      MaxResponseBodyBytes too. Headers stay as they came. }
    ContentDecoder: THTTPContentDecoderClass;
    { nil opens a connection for every hop and closes it after. Otherwise a
      hop may use one an earlier request to the same origin left open, once the
      address it has passed this request's checks, and over TLS may share one
      by HTTP/2 with others. A hop that dials ConnectAddress or has TLS
      options always opens its own. }
    Connections: THTTPConnections;
    { Optional: once cancelled, the request raises EHTTPRequestCancelled within
      NETWORK_CANCELLATION_POLL_MILLISECONDS wherever it waits on the network,
      except while the system looks a name up. The caller keeps its reference
      for the length of the call. }
    Cancellation: TNetworkCancellation;
    { Optional: told of every hop the request made. }
    OnExchange: THTTPExchangeEvent;
  end;

const
  DEFAULT_MAX_RESPONSE_BODY_BYTES = Int64(64) * 1024 * 1024;
  DEFAULT_MAX_RESPONSE_HEADER_BYTES = 64 * 1024;
  DEFAULT_REQUEST_TIMEOUT_MILLISECONDS = 120 * 1000;
  DEFAULT_MAXIMUM_REDIRECTS = 20;
  HTTP_NO_TIMEOUT = NO_DEADLINE;
  { THTTPExchange.StepNanoseconds of a step the hop did not make. }
  HTTP_STEP_NOT_MADE = -1;

  { The text of the error for a URL that HasHTTPControlCharacter refuses. }
  CONTROL_CHARACTER_ERROR = 'HTTP request URL contains a control character';

  HTTP_STATUS_SWITCHING_PROTOCOLS = 101;
  HTTP_STATUS_NO_CONTENT = 204;
  HTTP_STATUS_RESET_CONTENT = 205;
  HTTP_STATUS_MOVED_PERMANENTLY = 301;
  HTTP_STATUS_FOUND = 302;
  HTTP_STATUS_SEE_OTHER = 303;
  HTTP_STATUS_NOT_MODIFIED = 304;
  HTTP_STATUS_TEMPORARY_REDIRECT = 307;
  HTTP_STATUS_PERMANENT_REDIRECT = 308;
  HTTP_STATUS_REQUEST_TIMEOUT = 408;

function DefaultHTTPRequestOptions: THTTPRequestOptions;
{ The parts of an absolute http or https URL. Raises EHTTPError for a URL that
  is none. }
function ParseHTTPURL(const AURL: string): THTTPParsedURL;
{ Lowercased host of an absolute http or https URL, parsed exactly as a
  request would parse it (userinfo, port and IPv6 brackets removed). Raises
  EHTTPError for a URL a request would reject. }
function HTTPURLHost(const AURL: string): string;
{ A destination as a request names it, in the Host header and in a refusal's
  scope: the host, an IPv6 address in brackets, and a port that is not the
  scheme's own. }
function HTTPDestinationScope(const AURL: THTTPParsedURL): string;
{ True when AText has a character below a space or DEL. A tab is none with
  AAllowsTab. Such a character could end a line of the request. }
function HasHTTPControlCharacter(const AText: string;
  const AAllowsTab: Boolean): Boolean;
{ True when both name the same scheme, host and port. }
function IsSameHTTPOrigin(const AFirst, ASecond: THTTPParsedURL): Boolean;

{ The statuses of a redirect that Location can name the target of. }
function IsHTTPRedirectStatus(const AStatus: Integer): Boolean;
{ An answer still to come (RFC 9110 section 15.2). }
function IsHTTPInterimStatus(const AStatus: Integer): Boolean;
{ Whether a response with AStatus has no body whatever its headers say (RFC
  9112 section 6.3). }
function HTTPStatusHasNoBody(const AStatus: Integer): Boolean;
{ True for GET and HEAD, in upper case, which send no body. }
function IsReadOnlyHTTPMethod(const AMethod: string): Boolean;
{ The value of the first field AName, in lower case, of a response's
  headers. False when there is none. }
function TryGetHTTPHeader(const AHeaders: THTTPHeaders; const AName: string;
  out AValue: string): Boolean;

implementation

uses
  HTTPClient.NetworkAddress;

const
  SCHEME_SEPARATOR = '://';
  HTTP_SCHEME = 'http';
  HTTPS_SCHEME = 'https';
  HTTP_PORT = 80;
  HTTPS_PORT = 443;

constructor EHTTPDestinationDenied.CreateDenied(const AScope,
  AReason: string);
begin
  inherited CreateFmt('fetch destination not allowed: %s (%s)',
    [AScope, AReason]);
  FScope := AScope;
end;

constructor EHTTPResponseTooLarge.CreateForLimit(
  const AMaximumBytes: Int64);
begin
  inherited CreateFmt(
    'HTTP response body exceeds configured limit of %d bytes',
    [AMaximumBytes]);
end;

function DefaultHTTPRequestOptions: THTTPRequestOptions;
begin
  Result := Default(THTTPRequestOptions);
  Result.MaxResponseBodyBytes := DEFAULT_MAX_RESPONSE_BODY_BYTES;
  Result.MaxResponseHeaderBytes := DEFAULT_MAX_RESPONSE_HEADER_BYTES;
  Result.RequestTimeoutMilliseconds :=
    DEFAULT_REQUEST_TIMEOUT_MILLISECONDS;
  Result.MaximumRedirects := DEFAULT_MAXIMUM_REDIRECTS;
  Result.TLS := DefaultTransportSecurityClientOptions;
end;

function DefaultHTTPPort(const AScheme: string): Integer;
begin
  if AScheme = HTTPS_SCHEME then
    Result := HTTPS_PORT
  else
    Result := HTTP_PORT;
end;

function HasHTTPControlCharacter(const AText: string;
  const AAllowsTab: Boolean): Boolean;
const
  DELETE = #127;
var
  Character: Char;
begin
  for Character in AText do
    if (Character < ' ') and not (AAllowsTab and (Character = #9)) or
       (Character = DELETE) then
      Exit(True);
  Result := False;
end;

{ The position of the last ACharacter in AText, or 0. SysUtils' LastDelimiter
  counts in UTF-8. }
function LastPosition(const ACharacter: Char; const AText: string): Integer;
begin
  Result := Length(AText);
  while (Result > 0) and (AText[Result] <> ACharacter) do
    Dec(Result);
end;

{ SysUtils' StringReplace would take a UnicodeString through the system's code
  page. }
function EncodeSpaces(const AText: string): string;
const
  ENCODED_SPACE = '%20';
var
  Character: Char;
  Position, SpaceCount: Integer;
begin
  SpaceCount := 0;
  for Character in AText do
    if Character = ' ' then
      Inc(SpaceCount);
  if SpaceCount = 0 then
    Exit(AText);
  { Sized once: a server chooses the text of a redirect. }
  SetLength(Result, Length(AText) +
    SpaceCount * (Length(ENCODED_SPACE) - 1));
  Position := 1;
  for Character in AText do
    if Character = ' ' then
    begin
      Result[Position] := ENCODED_SPACE[1];
      Result[Position + 1] := ENCODED_SPACE[2];
      Result[Position + 2] := ENCODED_SPACE[3];
      Inc(Position, Length(ENCODED_SPACE));
    end
    else
    begin
      Result[Position] := Character;
      Inc(Position);
    end;
end;

{ The characters of a registered name or an IPv4 address (RFC 3986 section
  2.3). A percent-encoded or non-ASCII name would have more than one reading,
  so a caller states such a host in its ASCII form. }
function IsHostName(const AText: string): Boolean;
var
  Character: Char;
begin
  for Character in AText do
    case Character of
      'A'..'Z', 'a'..'z', '0'..'9', '-', '.', '_', '~':;
    else
      Exit(False);
    end;
  Result := AText <> '';
end;

{ The port that APort, the text after the colon, states: the scheme's own for
  none (RFC 3986 section 3.2.3), and 0 for text that is no port. }
function ParsePort(const APort, AScheme: string): Integer;
var
  Character: Char;
begin
  if APort = '' then
    Exit(DefaultHTTPPort(AScheme));
  Result := 0;
  for Character in APort do
  begin
    if (Character < '0') or (Character > '9') then
      Exit(0);
    Result := Result * 10 + Ord(Character) - Ord('0');
    if Result > High(Word) then
      Exit(0);
  end;
end;

function ParseHTTPURL(const AURL: string): THTTPParsedURL;
var
  Authority, Rest: string;
  I: Integer;
  Octets: TIPv6Octets;
begin
  if HasHTTPControlCharacter(AURL, False) then
    raise EHTTPError.Create(CONTROL_CHARACTER_ERROR);

  I := Pos(SCHEME_SEPARATOR, AURL);
  if I = 0 then
    raise EHTTPError.Create('Invalid URL: missing scheme');
  Result.Scheme := LowerCase(Copy(AURL, 1, I - 1));
  Rest := Copy(AURL, I + Length(SCHEME_SEPARATOR), Length(AURL));
  if (Result.Scheme <> HTTP_SCHEME) and (Result.Scheme <> HTTPS_SCHEME) then
    raise EHTTPError.Create('Unsupported scheme: ' + Result.Scheme);

  { A fragment is never sent. }
  I := Pos('#', Rest);
  if I > 0 then
    SetLength(Rest, I - 1);
  I := 1;
  while (I <= Length(Rest)) and (Rest[I] <> '/') and (Rest[I] <> '?') do
    Inc(I);
  Authority := Copy(Rest, 1, I - 1);
  Result.Path := Copy(Rest, I, Length(Rest));
  if (Result.Path = '') or (Result.Path[1] <> '/') then
    Result.Path := '/' + Result.Path;
  { A space would end the request target. }
  Result.Path := EncodeSpaces(Result.Path);

  { Browsers read a backslash as a slash, so the two would contact different
    hosts. }
  if Pos('\', Authority) > 0 then
    raise EHTTPError.Create('Invalid URL: backslash before the path');
  Authority := Copy(Authority, LastPosition('@', Authority) + 1,
    Length(Authority));

  if (Authority <> '') and (Authority[1] = '[') then
  begin
    I := Pos(']', Authority);
    Result.Host := Copy(Authority, 2, I - 2);
    if (I = 0) or (Pos('[', Result.Host) > 0) or
       not TryParseIPv6(Result.Host, Octets) then
      raise EHTTPError.Create('Invalid URL: invalid IPv6 address');
    Delete(Authority, 1, I);
    if (Authority <> '') and (Authority[1] <> ':') then
      raise EHTTPError.Create('Invalid URL: invalid host');
  end
  else
  begin
    I := Pos(':', Authority);
    if I = 0 then
      I := Length(Authority) + 1;
    Result.Host := Copy(Authority, 1, I - 1);
    if Result.Host = '' then
      raise EHTTPError.Create('Invalid URL: empty host');
    if not IsHostName(Result.Host) then
      raise EHTTPError.Create('Invalid URL: invalid host');
    Delete(Authority, 1, I - 1);
  end;
  Result.Port := ParsePort(Copy(Authority, 2, Length(Authority)),
    Result.Scheme);
  if Result.Port = 0 then
    raise EHTTPError.Create('Invalid URL: invalid port');
end;

function HTTPURLHost(const AURL: string): string;
begin
  Result := LowerCase(ParseHTTPURL(AURL).Host);
end;

function HTTPDestinationScope(const AURL: THTTPParsedURL): string;
begin
  if Pos(':', AURL.Host) > 0 then
    Result := '[' + AURL.Host + ']'
  else
    Result := AURL.Host;
  if AURL.Port <> DefaultHTTPPort(AURL.Scheme) then
    Result := Result + ':' + IntToStr(AURL.Port);
end;

function IsSameHTTPOrigin(const AFirst, ASecond: THTTPParsedURL): Boolean;
begin
  Result := (AFirst.Scheme = ASecond.Scheme) and
    SameText(AFirst.Host, ASecond.Host) and (AFirst.Port = ASecond.Port);
end;

class function THTTPURLParser.Normalize(const AURL: string): string;
begin
  Result := AURL;
end;

{ Whether AReference begins with a scheme (RFC 3986 section 3.1), whether or
  not this client speaks it. }
function HasScheme(const AReference: string): Boolean;
var
  I: Integer;
begin
  for I := 1 to Length(AReference) do
    case AReference[I] of
      'A'..'Z', 'a'..'z':;
      '0'..'9', '+', '-', '.':
        if I = 1 then
          Exit(False);
      ':':
        Exit(I > 1);
    else
      Exit(False);
    end;
  Result := False;
end;

{ RFC 3986 section 5.2.4, for a path that begins with a slash. }
function RemoveDotSegments(const APath: string): string;
var
  Position, SegmentEnd: Integer;
  Segment: string;
begin
  Result := '';
  Position := 1;
  while Position <= Length(APath) do
  begin
    SegmentEnd := Position + 1;
    while (SegmentEnd <= Length(APath)) and (APath[SegmentEnd] <> '/') do
      Inc(SegmentEnd);
    Segment := Copy(APath, Position, SegmentEnd - Position);
    if Segment = '/..' then
      SetLength(Result, LastPosition('/', Result) - 1)
    else if Segment <> '/.' then
      Result := Result + Segment;
    { One at the end leaves the directory it names. }
    if (SegmentEnd > Length(APath)) and
       ((Segment = '/..') or (Segment = '/.')) then
      Result := Result + '/';
    Position := SegmentEnd;
  end;
end;

{ RFC 3986 section 5.2.2. }
class function THTTPURLParser.Resolve(const ABaseURL,
  ALocation: string): string;
var
  Base: THTTPParsedURL;
  BasePath, Path: string;
  I, PathStart: Integer;

  function PathEnds(const ACharacter: Char): Boolean;
  begin
    Result := (ACharacter = '?') or (ACharacter = '#');
  end;

begin
  if (ALocation = '') or HasScheme(ALocation) then
    Exit(ALocation);
  Base := Parse(ABaseURL);
  if Copy(ALocation, 1, 2) = '//' then
  begin
    { The target has a host of its own, and its path is absolute. }
    I := 3;
    while (I <= Length(ALocation)) and not PathEnds(ALocation[I]) and
      (ALocation[I] <> '/') do
      Inc(I);
    PathStart := I;
    while (I <= Length(ALocation)) and not PathEnds(ALocation[I]) do
      Inc(I);
    Exit(Base.Scheme + ':' + Copy(ALocation, 1, PathStart - 1) +
      RemoveDotSegments(Copy(ALocation, PathStart, I - PathStart)) +
      Copy(ALocation, I, Length(ALocation)));
  end;

  Result := Base.Scheme + SCHEME_SEPARATOR + HTTPDestinationScope(Base);
  if ALocation[1] = '#' then
    Exit(Result + Base.Path + ALocation);
  BasePath := Base.Path;
  I := Pos('?', BasePath);
  if I > 0 then
    SetLength(BasePath, I - 1);
  if ALocation[1] = '?' then
    Exit(Result + BasePath + ALocation);

  I := 1;
  while (I <= Length(ALocation)) and not PathEnds(ALocation[I]) do
    Inc(I);
  Path := Copy(ALocation, 1, I - 1);
  if Path[1] <> '/' then
    Path := Copy(BasePath, 1, LastPosition('/', BasePath)) + Path;
  Result := Result + RemoveDotSegments(Path) +
    Copy(ALocation, I, Length(ALocation));
end;

class function THTTPURLParser.Parse(const AURL: string): THTTPParsedURL;
begin
  Result := ParseHTTPURL(AURL);
end;

function IsHTTPRedirectStatus(const AStatus: Integer): Boolean;
begin
  case AStatus of
    HTTP_STATUS_MOVED_PERMANENTLY, HTTP_STATUS_FOUND, HTTP_STATUS_SEE_OTHER,
    HTTP_STATUS_TEMPORARY_REDIRECT, HTTP_STATUS_PERMANENT_REDIRECT:
      Result := True;
  else
    Result := False;
  end;
end;

function IsHTTPInterimStatus(const AStatus: Integer): Boolean;
begin
  Result := AStatus div 100 = 1;
end;

function HTTPStatusHasNoBody(const AStatus: Integer): Boolean;
begin
  Result := IsHTTPInterimStatus(AStatus) or
    (AStatus = HTTP_STATUS_NO_CONTENT) or
    (AStatus = HTTP_STATUS_NOT_MODIFIED);
end;

function IsReadOnlyHTTPMethod(const AMethod: string): Boolean;
begin
  Result := (AMethod = 'GET') or (AMethod = 'HEAD');
end;

function TryGetHTTPHeader(const AHeaders: THTTPHeaders; const AName: string;
  out AValue: string): Boolean;
var
  Header: THTTPHeader;
begin
  for Header in AHeaders do
    if Header.Name = AName then
    begin
      AValue := Header.Value;
      Exit(True);
    end;
  AValue := '';
  Result := False;
end;

end.
