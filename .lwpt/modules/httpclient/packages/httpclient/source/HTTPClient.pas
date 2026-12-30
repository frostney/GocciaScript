unit HTTPClient;

{ HTTP and HTTPS requests on raw sockets, over HTTP/1.1, or over HTTP/2 with
  THTTPRequestOptions.Connections.

  A request runs on the calling thread and returns when its response is
  whole. The sockets underneath never block, so its time limit and its
  cancellation hold wherever it waits on the network.

  The types it takes and returns live in HTTPClient.Types, which uses no
  sockets, and are passed on here. HTTPCLIENT_NO_SOCKETS builds a client for a
  target that has none: every request fails, with the error of other builds
  where they need no lookup to refuse the host. }

{$I Shared.inc}

interface

uses
  SysUtils,

  HTTPClient.Types;

type
  THTTPHeader = HTTPClient.Types.THTTPHeader;
  THTTPHeaders = HTTPClient.Types.THTTPHeaders;
  THTTPResponse = HTTPClient.Types.THTTPResponse;

  EHTTPError = HTTPClient.Types.EHTTPError;
  EHTTPResponseTooLarge = HTTPClient.Types.EHTTPResponseTooLarge;
  EHTTPTLSVerificationError = HTTPClient.Types.EHTTPTLSVerificationError;
  EHTTPRequestTimeout = HTTPClient.Types.EHTTPRequestTimeout;
  EHTTPRequestCancelled = HTTPClient.Types.EHTTPRequestCancelled;
  EHTTPDestinationDenied = HTTPClient.Types.EHTTPDestinationDenied;

  THTTPPrivateAddressPolicy = HTTPClient.Types.THTTPPrivateAddressPolicy;
  THTTPDestinationPolicy = HTTPClient.Types.THTTPDestinationPolicy;
  THTTPHostCheck = HTTPClient.Types.THTTPHostCheck;
  THTTPMethodHostCheck = HTTPClient.Types.THTTPMethodHostCheck;
  THTTPRedirectMode = HTTPClient.Types.THTTPRedirectMode;
  THTTPExchangeStep = HTTPClient.Types.THTTPExchangeStep;
  THTTPExchange = HTTPClient.Types.THTTPExchange;
  THTTPExchangeEvent = HTTPClient.Types.THTTPExchangeEvent;
  THTTPURLParser = HTTPClient.Types.THTTPURLParser;
  THTTPURLParserClass = HTTPClient.Types.THTTPURLParserClass;
  THTTPContentDecoder = HTTPClient.Types.THTTPContentDecoder;
  THTTPContentDecoderClass = HTTPClient.Types.THTTPContentDecoderClass;
  THTTPConnections = HTTPClient.Types.THTTPConnections;
  THTTPRequestOptions = HTTPClient.Types.THTTPRequestOptions;

  {$IFDEF HTTPCLIENT_TESTING}
  { Test-only resolver seam. Production code must leave this nil. Returning
    True supplies the IPv4 literal to dial for AHost and whether the
    destination policy must treat it as private, so a loopback mock server can
    stand in for a public host. Returning False keeps real resolution and
    classification. Consulted only while an address policy is active. }
  THTTPClientResolveTestHook = function(const AHost: string;
    out AAddress: string; out APrivate: Boolean): Boolean;
  { Test-only scheme seam. Production code must leave this nil. Returning
    True lets a plaintext hop to AHost stand in for an authenticated https
    hop under RequireHTTPS, so a loopback mock can play an HTTPS origin whose
    redirect is then checked like every other hop. }
  THTTPClientHTTPSStandInTestHook = function(const AHost: string): Boolean;
  {$ENDIF}

const
  papAllow = HTTPClient.Types.papAllow;
  papDeny = HTTPClient.Types.papDeny;

  hrmFollow = HTTPClient.Types.hrmFollow;
  hrmError = HTTPClient.Types.hrmError;
  hrmManual = HTTPClient.Types.hrmManual;

  hesLookup = HTTPClient.Types.hesLookup;
  hesConnect = HTTPClient.Types.hesConnect;
  hesSecure = HTTPClient.Types.hesSecure;
  hesSend = HTTPClient.Types.hesSend;
  hesWait = HTTPClient.Types.hesWait;
  hesReceive = HTTPClient.Types.hesReceive;
  HTTP_STEP_NOT_MADE = HTTPClient.Types.HTTP_STEP_NOT_MADE;

  DEFAULT_MAX_RESPONSE_BODY_BYTES =
    HTTPClient.Types.DEFAULT_MAX_RESPONSE_BODY_BYTES;
  DEFAULT_MAX_RESPONSE_HEADER_BYTES =
    HTTPClient.Types.DEFAULT_MAX_RESPONSE_HEADER_BYTES;
  DEFAULT_REQUEST_TIMEOUT_MILLISECONDS =
    HTTPClient.Types.DEFAULT_REQUEST_TIMEOUT_MILLISECONDS;
  DEFAULT_MAXIMUM_REDIRECTS = HTTPClient.Types.DEFAULT_MAXIMUM_REDIRECTS;
  HTTP_NO_TIMEOUT = HTTPClient.Types.HTTP_NO_TIMEOUT;

{$IFDEF HTTPCLIENT_TESTING}
var
  HTTPClientResolveTestHook: THTTPClientResolveTestHook;
  HTTPClientHTTPSStandInTestHook: THTTPClientHTTPSStandInTestHook;

{ True when AHost may be contacted under APolicy's host allowlist. }
function IsHTTPHostAllowed(const APolicy: THTTPDestinationPolicy;
  const AHost: string): Boolean;
{$ENDIF}

function DefaultHTTPRequestOptions: THTTPRequestOptions;
{ HTTPURLHost of HTTPClient.Types, NonGlobalAddressReason of
  HTTPClient.NetworkAddress. }
function HTTPURLHost(const AURL: string): string;
function NonGlobalAddressReason(const AAddressText: string): string;

function HTTPGet(const AURL: string;
  const AHeaders: THTTPHeaders): THTTPResponse; overload;
function HTTPGet(const AURL: string; const AHeaders: THTTPHeaders;
  const AOptions: THTTPRequestOptions): THTTPResponse; overload;
function HTTPHead(const AURL: string;
  const AHeaders: THTTPHeaders): THTTPResponse; overload;
function HTTPHead(const AURL: string; const AHeaders: THTTPHeaders;
  const AOptions: THTTPRequestOptions): THTTPResponse; overload;
function HTTPPost(const AURL: string; const ABody: TBytes;
  const AContentType: string;
  const AHeaders: THTTPHeaders): THTTPResponse; overload;
function HTTPPost(const AURL: string; const ABody: TBytes;
  const AContentType: string; const AHeaders: THTTPHeaders;
  const AOptions: THTTPRequestOptions): THTTPResponse; overload;
{ PUT and DELETE send their byte content through the same core as POST: an
  exact Content-Length from the body, the caller's Content-Type, and no
  caller-supplied framing headers. A 301, 302, 307, or 308 redirect keeps
  the method and content (only POST is rewritten to GET on 301 and 302); a
  303 retrieves the target with a bodyless GET. Every hop remains subject to
  MaximumRedirects and the destination policy. An empty body still sends
  Content-Length: 0. }
function HTTPPut(const AURL: string; const ABody: TBytes;
  const AContentType: string;
  const AHeaders: THTTPHeaders): THTTPResponse; overload;
function HTTPPut(const AURL: string; const ABody: TBytes;
  const AContentType: string; const AHeaders: THTTPHeaders;
  const AOptions: THTTPRequestOptions): THTTPResponse; overload;
function HTTPDelete(const AURL: string; const ABody: TBytes;
  const AContentType: string;
  const AHeaders: THTTPHeaders): THTTPResponse; overload;
function HTTPDelete(const AURL: string; const ABody: TBytes;
  const AContentType: string; const AHeaders: THTTPHeaders;
  const AOptions: THTTPRequestOptions): THTTPResponse; overload;
{ Any of GET, HEAD, POST, PUT, PATCH, DELETE and OPTIONS, in upper case, with
  its media type among AHeaders. Redirects as above. GET and HEAD send no
  body, whatever ABody holds; an empty one sends Content-Length: 0 with POST,
  PUT and PATCH only. }
function HTTPRequest(const AMethod, AURL: string; const ABody: TBytes;
  const AHeaders: THTTPHeaders;
  const AOptions: THTTPRequestOptions): THTTPResponse;

implementation

uses
  {$IFNDEF HTTPCLIENT_NO_SOCKETS}
  HTTPClient.Connection,
  HTTPClient.ResponseReader,
  TransportSecurity,
  {$ENDIF}
  HTTPClient.Addresses,
  HTTPClient.Framing,
  HTTPClient.Hop,
  HTTPClient.Limits,
  HTTPClient.NetworkAddress,
  HTTPClient.Recorder;

const
  DEFAULT_USER_AGENT = 'lwpt-httpclient';

type
  { One request and the redirects it follows. }
  THTTPRequester = class(THTTPRequestHop)
  private
    FURLParser: THTTPURLParserClass;
    FHeaders: THTTPHeaders;
    { The hop under way. }
    FURL: string;
    { The first hop's destination. }
    FOrigin: THTTPParsedURL;
    FRedirects: Integer;
    { A hop went to another origin. It chose every URL since, so credential
      headers meant for the first origin stay off later hops, also those back
      to it. }
    FHasLeftOrigin: Boolean;
    { A redirect turned the request into a GET. }
    FHasDroppedContent: Boolean;

    procedure ValidateOptions;
    procedure ValidateHeaders;
    { The parts of FURL, whichever parser read it. }
    function ParseURL: THTTPParsedURL;
    procedure CheckScheme;
    procedure CheckHost;
    procedure RaiseDenied(const AIsMethodDenied: Boolean;
      const AReason: string);
    function IsPermitted(const AAddress: string; out AReason: string;
      out AIsMethodDenied: Boolean): Boolean;
    function PerformHop: THTTPResponse;
    function IsFollowed(const AResponse: THTTPResponse): Boolean;
    procedure DropContent;
    procedure DecodeBody(var AResponse: THTTPResponse);
    function DialsConnectAddress: Boolean;
    function FindAddresses: THTTPAddresses;
    function AddressRefusal(const AAddress: THTTPAddress): Exception;
    function PermittedAddresses: THTTPAddresses;
    {$IFNDEF HTTPCLIENT_NO_SOCKETS}
    { The TLS options are for the request's own origin only. }
    function TLSOptions: TTransportSecurityClientOptions;
    function UsesConnections: Boolean;
    function SendsHeader(const AName: string): Boolean;
    function NamesHeader(const AName: string): Boolean;
    function HopBytes: TBytes;
    {$ENDIF}
  public
    {$IFNDEF HTTPCLIENT_NO_SOCKETS}
    function Headers: THTTPHeaders; override;
    function PermitsAddress(const AAddress: THTTPAddress): Boolean; override;
    function OpenConnection(
      const AProtocols: TStringArray): THTTPConnection; override;
    function PerformOn(const AConnection: THTTPConnection;
      const AIsReused: Boolean; out AIsReusable: Boolean): THTTPResponse;
      override;
    {$ENDIF}
    constructor Create(const AURL: string; const AContent: THTTPRequestContent;
      const AHeaders: THTTPHeaders; const AOptions: THTTPRequestOptions);
    destructor Destroy; override;
    function Perform: THTTPResponse;
  end;

function IsHTTPHostAllowed(const APolicy: THTTPDestinationPolicy;
  const AHost: string): Boolean;
var
  AllowedHost: string;
begin
  Result := Length(APolicy.AllowedHosts) = 0;
  for AllowedHost in APolicy.AllowedHosts do
    if SameText(AllowedHost, AHost) then
      Exit(True);
end;

{$IFDEF HTTPCLIENT_NO_SOCKETS}
procedure RaiseNoSockets(const AHost: string);
begin
  raise EHTTPError.CreateFmt(
    'Failed to connect to host: %s (this build has no network sockets)',
    [AHost]);
end;

{ Stands in for HTTPClient.Connection's, which looks a name up. }
function ResolveHTTPHost(const AHost: string): THTTPAddresses;
begin
  if not TryResolveWithoutLookup(AHost, Result) then
    RaiseNoSockets(AHost);
end;
{$ENDIF}

{ THTTPRequester }

constructor THTTPRequester.Create(const AURL: string;
  const AContent: THTTPRequestContent; const AHeaders: THTTPHeaders;
  const AOptions: THTTPRequestOptions);
begin
  inherited Create;
  FURL := AURL;
  FContent := AContent;
  { A copy, so that every hop sends what ValidateHeaders saw. }
  FHeaders := Copy(AHeaders);
  FOptions := AOptions;
  FURLParser := AOptions.URLParser;
  if not Assigned(FURLParser) then
    FURLParser := THTTPURLParser;
  FRecorder := THTTPExchangeRecorder.Create(AOptions.OnExchange);
end;

destructor THTTPRequester.Destroy;
begin
  FRecorder.Free;
  FLimits.Free;
  inherited;
end;

procedure THTTPRequester.ValidateOptions;
const
  MINIMUM_HEADER_BYTES = 4;
  { Leaves the reader's buffer room to grow. }
  MAXIMUM_HEADER_BYTES = High(Integer) div 4;
var
  ConnectAddress: TIPv4Octets;
begin
  if (FOptions.MaxResponseBodyBytes < 0) or
     (FOptions.MaxResponseBodyBytes > High(Integer)) then
    raise EHTTPError.Create(
      'HTTP maximum response body size must be between 0 and High(Integer)');
  if FOptions.MaxResponseHeaderBytes < MINIMUM_HEADER_BYTES then
    raise EHTTPError.CreateFmt(
      'HTTP maximum response header size must be at least %d bytes',
      [MINIMUM_HEADER_BYTES]);
  if FOptions.MaxResponseHeaderBytes > MAXIMUM_HEADER_BYTES then
    raise EHTTPError.Create(
      'HTTP maximum response header size is too large');
  if FOptions.RequestTimeoutMilliseconds = 0 then
    raise EHTTPError.Create('HTTP request timeout must be greater than zero');
  if FOptions.MaximumRedirects < 0 then
    raise EHTTPError.Create('HTTP maximum redirects must not be negative');
  {$IFNDEF HTTPCLIENT_NO_SOCKETS}
  try
    ValidateTransportSecurityClientOptions(FOptions.TLS);
  except
    on E: ETransportSecurityError do
      raise EHTTPError.Create(E.Message);
  end;
  {$ENDIF}
  if FOptions.ConnectAddress <> '' then
  begin
    if not TryParseIPv4(FOptions.ConnectAddress, ConnectAddress) then
      raise EHTTPError.Create(
        'HTTP connect address must be a canonical literal IPv4 address');
    if FOptions.Destination.PrivateAddressPolicy <> papAllow then
      raise EHTTPError.Create(
        'HTTP connect address cannot be combined with an address policy');
  end;
end;

{ Header text stands for bytes, one for each character. }
procedure CheckHeaderText(const AText: string);
{$IFDEF HTTPCLIENT_UNICODE_STRINGS}
var
  Character: Char;
begin
  for Character in AText do
    if Ord(Character) > High(Byte) then
      raise EHTTPError.CreateFmt(
        'HTTP header text has a character above U+00FF: U+%.4x',
        [Ord(Character)]);
end;
{$ELSE}
begin
end;
{$ENDIF}

{ The errors never quote a value, which can be a credential, and quote a name
  only once it is known to be a token. }
procedure THTTPRequester.ValidateHeaders;
var
  Header: THTTPHeader;
begin
  for Header in FHeaders do
  begin
    if not IsHTTPToken(Header.Name) then
      raise EHTTPError.Create('HTTP request header name is invalid');
    if HasHTTPControlCharacter(Header.Value, True) then
      raise EHTTPError.Create('HTTP request header value is invalid: ' +
        Header.Name);
    CheckHeaderText(Header.Value);
  end;
  CheckHeaderText(FContent.ContentType);
end;

function THTTPRequester.ParseURL: THTTPParsedURL;
begin
  Result := FURLParser.Parse(FURL);
  if HasHTTPControlCharacter(Result.Host, False) or
     HasHTTPControlCharacter(Result.Path, False) then
    raise EHTTPError.Create(CONTROL_CHARACTER_ERROR);
  if (Pos(' ', Result.Host) > 0) or (Pos(' ', Result.Path) > 0) then
    raise EHTTPError.Create('HTTP request URL contains a space');
  { Exactly these: any other spelling of https would go out without TLS. }
  if (Result.Scheme <> 'http') and (Result.Scheme <> 'https') then
    raise EHTTPError.Create('HTTP request URL has an unsupported scheme');
  { A connection takes 16 bits of it, a host check all of them. }
  if (Result.Port < 1) or (Result.Port > High(Word)) then
    raise EHTTPError.Create('HTTP request URL has an invalid port');
end;

procedure THTTPRequester.CheckScheme;
begin
  if not FOptions.Destination.RequireHTTPS or
     (FDestination.Scheme = 'https') then
    Exit;
  {$IFDEF HTTPCLIENT_TESTING}
  if Assigned(HTTPClientHTTPSStandInTestHook) and
     HTTPClientHTTPSStandInTestHook(FDestination.Host) then
    Exit;
  {$ENDIF}
  raise EHTTPError.CreateFmt(
    'fetch scheme not allowed: %s://%s (https is required)',
    [FDestination.Scheme, FDestination.Host]);
end;

{ Asks the caller's own check about AAddress, or about the name alone with
  ''. }
function THTTPRequester.IsPermitted(const AAddress: string;
  out AReason: string; out AIsMethodDenied: Boolean): Boolean;
begin
  AReason := '';
  AIsMethodDenied := False;
  if Assigned(FOptions.MethodHostCheck) then
    Result := FOptions.MethodHostCheck(FContent.Method, FDestination.Host,
      FDestination.Port, AAddress, AReason, AIsMethodDenied)
  else
    Result := not Assigned(FOptions.HostCheck) or
      FOptions.HostCheck(FDestination.Host, FDestination.Port, AAddress,
      AReason);
end;

function DeniedDestination(const AContent: THTTPRequestContent;
  const ADestination: THTTPParsedURL; const AIsMethodDenied: Boolean;
  const AReason: string): EHTTPDestinationDenied;
var
  Scope: string;
begin
  Scope := HTTPDestinationScope(ADestination);
  if AIsMethodDenied then
    Scope := AContent.Method + ' ' + Scope;
  Result := EHTTPDestinationDenied.CreateDenied(Scope, AReason);
end;

procedure THTTPRequester.RaiseDenied(const AIsMethodDenied: Boolean;
  const AReason: string);
begin
  raise DeniedDestination(FContent, FDestination, AIsMethodDenied, AReason);
end;

{ The checks that need no address, so a refused host causes no lookup. }
procedure THTTPRequester.CheckHost;
const
  HIGHEST_ASCII = 127;
var
  Character: Char;
  IsMethodDenied: Boolean;
  Reason: string;
begin
  if not IsHTTPHostAllowed(FOptions.Destination, FDestination.Host) then
    raise EHTTPError.CreateFmt('fetch host not allowed: %s',
      [FDestination.Host]);
  if not IsPermitted('', Reason, IsMethodDenied) then
    RaiseDenied(IsMethodDenied, Reason);
  { Last, because the program's own reason says more. A URLParser of the
    program's can return such a host. Text beyond ASCII compares through a code
    page and resolves as UTF-8, so two hosts could pass for one origin. }
  for Character in FDestination.Host do
    if Ord(Character) > HIGHEST_ASCII then
      raise EHTTPError.Create('HTTP request URL has a host that is not in ' +
        'ASCII');
end;

function THTTPRequester.DialsConnectAddress: Boolean;
begin
  Result := (FOptions.ConnectAddress <> '') and (FRedirects = 0);
end;

function THTTPRequester.FindAddresses: THTTPAddresses;
{$IFDEF HTTPCLIENT_TESTING}
var
  IsPrivate: Boolean;
  TestAddress: string;
{$ENDIF}
begin
  if DialsConnectAddress then
    Exit(ResolveHTTPHost(FOptions.ConnectAddress));
  {$IFDEF HTTPCLIENT_TESTING}
  if (FOptions.Destination.PrivateAddressPolicy = papDeny) and
     Assigned(HTTPClientResolveTestHook) and
     HTTPClientResolveTestHook(FDestination.Host, TestAddress, IsPrivate) then
    Exit(ResolveHTTPHost(TestAddress));
  {$ENDIF}
  Result := ResolveHTTPHost(FDestination.Host);
end;

{ nil when the hop may connect to AAddress. }
function THTTPRequester.AddressRefusal(
  const AAddress: THTTPAddress): Exception;
var
  IsMethodDenied: Boolean;
  Reason: string;
  {$IFDEF HTTPCLIENT_TESTING}
  IsPrivate: Boolean;
  TestAddress: string;
  {$ENDIF}
begin
  Result := nil;
  if not IsPermitted(AAddress.Text, Reason, IsMethodDenied) then
    Exit(DeniedDestination(FContent, FDestination, IsMethodDenied, Reason));
  if FOptions.Destination.PrivateAddressPolicy = papAllow then
    Exit;
  Reason := NonGlobalReason(AAddress.IP);
  {$IFDEF HTTPCLIENT_TESTING}
  if Assigned(HTTPClientResolveTestHook) and
     HTTPClientResolveTestHook(FDestination.Host, TestAddress, IsPrivate) then
    if IsPrivate then
      Reason := 'test-designated private'
    else
      Reason := '';
  {$ENDIF}
  if Reason <> '' then
    Result := EHTTPError.CreateFmt(
      'fetch destination not allowed: %s resolves to %s address %s',
      [FDestination.Host, Reason, AAddress.Text]);
end;

{ Looks the host up once. What the policy judged is what gets dialled: the
  connection takes these addresses and never sees the name. }
function THTTPRequester.PermittedAddresses: THTTPAddresses;
var
  Address: THTTPAddress;
  FirstRefusal, Refusal: Exception;
begin
  Result := nil;
  FirstRefusal := nil;
  try
    for Address in FindAddresses do
    begin
      Refusal := AddressRefusal(Address);
      if not Assigned(Refusal) then
      begin
        SetLength(Result, Length(Result) + 1);
        Result[High(Result)] := Address;
      end
      else if Assigned(FirstRefusal) then
        Refusal.Free
      else
        FirstRefusal := Refusal;
    end;
  except
    FirstRefusal.Free;
    raise;
  end;
  if Length(Result) = 0 then
    raise FirstRefusal;
  FirstRefusal.Free;
end;

{$IFNDEF HTTPCLIENT_NO_SOCKETS}
function THTTPRequester.TLSOptions: TTransportSecurityClientOptions;
begin
  if IsSameHTTPOrigin(FOrigin, FDestination) then
    Result := FOptions.TLS
  else
    Result := DefaultTransportSecurityClientOptions;
end;

{ Whether FOptions.Connections performs the hop. Its connections go where the
  name leads and were made without TLS options, so no other hop may. }
function THTTPRequester.UsesConnections: Boolean;
begin
  Result := Assigned(FOptions.Connections) and not DialsConnectAddress and
    TransportSecurityClientOptionsAreDefault(TLSOptions);
end;

function THTTPRequester.PermitsAddress(const AAddress: THTTPAddress): Boolean;
var
  Refusal: Exception;
begin
  Refusal := AddressRefusal(AAddress);
  Result := not Assigned(Refusal);
  Refusal.Free;
end;

function THTTPRequester.OpenConnection(
  const AProtocols: TStringArray): THTTPConnection;
var
  Addresses: THTTPAddresses;
begin
  FRecorder.BeginStep(hesLookup);
  Addresses := PermittedAddresses;
  { A lookup cannot be interrupted, so a request that ended during it ends
    here. }
  FLimits.Check;
  FRecorder.BeginStep(hesConnect);
  Result := OpenHTTPConnection(Addresses, FDestination.Host,
    FDestination.Port, FLimits);
  try
    FRecorder.SetConnection(Result.Address.Text, False);
    if FDestination.Scheme = 'https' then
    begin
      FRecorder.BeginStep(hesSecure);
      Result.Secure(FDestination.Host, TLSOptions, AProtocols, FLimits);
    end;
  except
    FRecorder.EndStep;
    Result.Free;
    raise;
  end;
  FRecorder.EndStep;
end;

{ Credentials that must not follow a redirect to another origin. Fetch's
  HTTP-redirect fetch removes Authorization; RFC 9110 section 15.4 names the
  other two as well. AName is in lower case. }
function IsCredentialHeader(const AName: string): Boolean;
begin
  Result := (AName = 'authorization') or (AName = 'cookie') or
    (AName = 'proxy-authorization');
end;

{ Fields that describe the content which a redirect to GET discards: Fetch's
  request-body-header names, the rest of RFC 9110 section 15.4's list, the
  digests of RFC 9530 that replaced Digest and the older Content-MD5, and the
  part and the disposition of the content. AName is in lower case. }
function IsContentHeader(const AName: string): Boolean;
begin
  Result := (AName = 'content-type') or (AName = 'content-encoding') or
    (AName = 'content-language') or (AName = 'content-location') or
    (AName = 'digest') or (AName = 'content-digest') or
    (AName = 'repr-digest') or (AName = 'last-modified') or
    (AName = 'content-md5') or (AName = 'content-range') or
    (AName = 'content-disposition');
end;

{ Which of the caller's headers this hop sends, AName in lower case. The
  client states the destination and the length of what it sends itself. }
function THTTPRequester.SendsHeader(const AName: string): Boolean;
begin
  if (AName = 'host') or (AName = 'content-length') or
     (AName = 'transfer-encoding') then
    Exit(False);
  if FHasLeftOrigin and IsCredentialHeader(AName) or
     FHasDroppedContent and IsContentHeader(AName) then
    Exit(False);
  Result := not FContent.HasContentType or (AName <> 'content-type');
end;

{ Whether the caller's headers name AName, in lower case. }
function THTTPRequester.NamesHeader(const AName: string): Boolean;
var
  Header: THTTPHeader;
begin
  for Header in FHeaders do
    if SameText(Header.Name, AName) then
      Exit(True);
  Result := False;
end;

function THTTPRequester.Headers: THTTPHeaders;
var
  Fields: THTTPHeaders;
  Header: THTTPHeader;

  procedure Add(const AName, AValue: string);
  begin
    CheckHeaderText(AValue);
    SetLength(Fields, Length(Fields) + 1);
    Fields[High(Fields)].Name := AName;
    Fields[High(Fields)].Value := AValue;
  end;

begin
  Fields := nil;
  Add('Host', HTTPDestinationScope(FDestination));
  if not UsesConnections then
    Add('Connection', 'close');
  if not NamesHeader('user-agent') then
    Add('User-Agent', DEFAULT_USER_AGENT);
  { A range counts the bytes of the coded body, and a part of that cannot be
    decoded. }
  if Assigned(FOptions.ContentDecoder) and
     not NamesHeader('accept-encoding') then
    if NamesHeader('range') then
      Add('Accept-Encoding', 'identity')
    else
      Add('Accept-Encoding',
        FOptions.ContentDecoder.Accepted(FDestination.Scheme = 'https'));
  if FContent.StatesLength then
    Add('Content-Length', IntToStr(Length(FContent.Body)));
  if FContent.HasContentType and FContent.StatesLength then
    Add('Content-Type', FContent.ContentType);
  for Header in FHeaders do
    if SendsHeader(LowerCase(Header.Name)) then
      Add(Header.Name, Header.Value);
  Result := Fields;
end;

{ AText is what CheckHeaderText lets through. }
procedure AppendHeaderText(var ABytes: TBytes; const AText: string);
var
  I, Start: Integer;
begin
  Start := Length(ABytes);
  SetLength(ABytes, Start + Length(AText));
  for I := 1 to Length(AText) do
    ABytes[Start + I - 1] := Ord(AText[I]);
end;

{ The whole message of the hop. }
function THTTPRequester.HopBytes: TBytes;
const
  LINE_END = #13#10;
var
  Fields: THTTPHeaders;
  Header: THTTPHeader;
  HeadLength: Integer;
begin
  Fields := Headers;
  Result := nil;
  AppendHeaderText(Result,
    FContent.Method + ' ' + Target + ' HTTP/1.1' + LINE_END);
  for Header in Fields do
    AppendHeaderText(Result, Header.Name + ': ' + Header.Value + LINE_END);
  AppendHeaderText(Result, LINE_END);

  HeadLength := Length(Result);
  FRecorder.SetRequest(Fields, HeadLength, Length(FContent.Body));
  if FContent.Body = nil then
    Exit;
  SetLength(Result, HeadLength + Length(FContent.Body));
  Move(FContent.Body[0], Result[HeadLength], Length(FContent.Body));
end;

function THTTPRequester.PerformOn(const AConnection: THTTPConnection;
  const AIsReused: Boolean; out AIsReusable: Boolean): THTTPResponse;
var
  Message: TBytes;
  Reader: THTTPResponseReader;
begin
  Message := HopBytes;
  Reader := THTTPResponseReader.Create(AConnection, AIsReused, FOptions,
    FLimits, FRecorder);
  try
    try
      FRecorder.BeginStep(hesSend);
      try
        AConnection.Send(Message, FLimits);
      except
        on E: EHTTPError do
        begin
          if not AIsReused or IsLimitError(E) then
            raise;
          raise EHTTPNoResponse.Create(E.Message);
        end;
      end;
      FRecorder.BeginStep(hesWait);
      Result := Reader.Read(FContent.Method,
        FOptions.RedirectMode = hrmError);
      AIsReusable := Reader.IsReusable;
    finally
      { What becomes of the connection is no part of the step. }
      FRecorder.EndStep;
    end;
    FRecorder.EndHop(Length(Result.Body));
  finally
    Reader.Free;
  end;
end;

function THTTPRequester.PerformHop: THTTPResponse;
var
  Connection: THTTPConnection;
  IsReusable: Boolean;
begin
  if UsesConnections then
    Exit((FOptions.Connections as THTTPHopConnections).Perform(Self));
  Connection := OpenConnection(nil);
  try
    Result := PerformOn(Connection, False, IsReusable);
  finally
    Connection.Free;
  end;
end;
{$ELSE}
function THTTPRequester.PerformHop: THTTPResponse;
begin
  Result := Default(THTTPResponse);
  PermittedAddresses;
  FLimits.Check;
  RaiseNoSockets(FDestination.Host);
end;
{$ENDIF}

{ The next hop is a GET. }
procedure THTTPRequester.DropContent;
begin
  FContent.Method := 'GET';
  FContent.Body := nil;
  FContent.StatesLength := False;
  FHasDroppedContent := True;
end;

{ Whether AResponse is a redirect to follow, for which it prepares the next
  hop, or the answer. }
function THTTPRequester.IsFollowed(const AResponse: THTTPResponse): Boolean;
var
  Location: string;
begin
  Result := False;
  if not IsHTTPRedirectStatus(AResponse.StatusCode) then
    Exit;
  if FOptions.RedirectMode = hrmError then
    raise EHTTPError.Create(
      'redirect refused: the request''s redirect mode is "error"');
  if (FOptions.RedirectMode = hrmManual) or
     not TryGetHTTPHeader(AResponse.Headers, 'location', Location) then
    Exit;
  if FRedirects >= FOptions.MaximumRedirects then
  begin
    if FOptions.RedirectLimitIsError then
      raise EHTTPError.CreateFmt(
        'redirect limit exceeded: more than %d redirects',
        [FOptions.MaximumRedirects]);
    Exit;
  end;
  Location := FURLParser.Resolve(FURL, Location);
  if Location = '' then
    Exit;

  FURL := Location;
  Inc(FRedirects);
  { RFC 9110 sections 15.4.2 to 15.4.4: 303 retrieves the target, and a POST
    becomes a GET on 301 and 302 as it does in browsers. 307 and 308 keep the
    method and the body. }
  case AResponse.StatusCode of
    HTTP_STATUS_SEE_OTHER:
      if not IsReadOnlyHTTPMethod(FContent.Method) then
        DropContent;
    HTTP_STATUS_MOVED_PERMANENTLY, HTTP_STATUS_FOUND:
      if FContent.Method = 'POST' then
        DropContent;
  end;
  Result := True;
end;

{ A 205 has no body to read, so what a server sends with one is left as it
  is. }
procedure THTTPRequester.DecodeBody(var AResponse: THTTPResponse);
var
  Codings: string;
  Header: THTTPHeader;
begin
  if not Assigned(FOptions.ContentDecoder) or
     (AResponse.StatusCode = HTTP_STATUS_RESET_CONTENT) then
    Exit;
  Codings := '';
  for Header in AResponse.Headers do
    if Header.Name = 'content-encoding' then
      Codings := Codings + ',' + Header.Value;
  if Codings <> '' then
    AResponse.Body := FOptions.ContentDecoder.Decode(Codings,
      AResponse.Body, Integer(FOptions.MaxResponseBodyBytes), FLimits.Check);
end;

function THTTPRequester.Perform: THTTPResponse;
var
  IsAnswer: Boolean;
begin
  ValidateOptions;
  ValidateHeaders;
  FLimits := THTTPRequestLimits.Create(FOptions.RequestTimeoutMilliseconds,
    FOptions.Cancellation);
  FURL := FURLParser.Normalize(FURL);
  FOrigin := ParseURL;
  FDestination := FOrigin;
  repeat
    { Each redirect is checked exactly like the first request, before
      anything reaches the network. }
    FRecorder.BeginHop(FContent.Method, FURL);
    try
      FLimits.Check;
      CheckScheme;
      CheckHost;
      Result := PerformHop;
      IsAnswer := not IsFollowed(Result);
      if IsAnswer then
        DecodeBody(Result)
      else
      begin
        FDestination := ParseURL;
        FHasLeftOrigin := FHasLeftOrigin or
          not IsSameHTTPOrigin(FOrigin, FDestination);
      end;
    except
      on E: Exception do
      begin
        FRecorder.FailHop(E);
        raise;
      end;
    end;
    FRecorder.ReportHop;
  until IsAnswer;
  Result.FinalURL := FURL;
  Result.Redirected := FRedirects > 0;
end;

{ Public API }

function DefaultHTTPRequestOptions: THTTPRequestOptions;
begin
  Result := HTTPClient.Types.DefaultHTTPRequestOptions;
end;

function HTTPURLHost(const AURL: string): string;
begin
  Result := HTTPClient.Types.HTTPURLHost(AURL);
end;

function NonGlobalAddressReason(const AAddressText: string): string;
begin
  Result := HTTPClient.NetworkAddress.NonGlobalAddressReason(AAddressText);
end;

function PerformRequest(const AURL: string;
  const AContent: THTTPRequestContent; const AHeaders: THTTPHeaders;
  const AOptions: THTTPRequestOptions): THTTPResponse;
var
  Requester: THTTPRequester;
begin
  Requester := THTTPRequester.Create(AURL, AContent, AHeaders, AOptions);
  try
    Result := Requester.Perform;
  finally
    Requester.Free;
  end;
end;

{ A request without content. }
function Retrieve(const AMethod, AURL: string; const AHeaders: THTTPHeaders;
  const AOptions: THTTPRequestOptions): THTTPResponse;
var
  Content: THTTPRequestContent;
begin
  Content := Default(THTTPRequestContent);
  Content.Method := AMethod;
  Result := PerformRequest(AURL, Content, AHeaders, AOptions);
end;

{ A request with content of AContentType. }
function Submit(const AMethod, AURL: string; const ABody: TBytes;
  const AContentType: string; const AHeaders: THTTPHeaders;
  const AOptions: THTTPRequestOptions): THTTPResponse;
var
  Content: THTTPRequestContent;
begin
  if HasHTTPControlCharacter(AContentType, True) then
    raise EHTTPError.Create(
      'HTTP content type must not contain control characters');
  Content.Method := AMethod;
  Content.Body := ABody;
  Content.HasContentType := True;
  Content.ContentType := AContentType;
  Content.StatesLength := True;
  Result := PerformRequest(AURL, Content, AHeaders, AOptions);
end;

function HTTPGet(const AURL: string;
  const AHeaders: THTTPHeaders): THTTPResponse;
begin
  Result := HTTPGet(AURL, AHeaders, DefaultHTTPRequestOptions);
end;

function HTTPGet(const AURL: string; const AHeaders: THTTPHeaders;
  const AOptions: THTTPRequestOptions): THTTPResponse;
begin
  Result := Retrieve('GET', AURL, AHeaders, AOptions);
end;

function HTTPHead(const AURL: string;
  const AHeaders: THTTPHeaders): THTTPResponse;
begin
  Result := HTTPHead(AURL, AHeaders, DefaultHTTPRequestOptions);
end;

function HTTPHead(const AURL: string; const AHeaders: THTTPHeaders;
  const AOptions: THTTPRequestOptions): THTTPResponse;
begin
  Result := Retrieve('HEAD', AURL, AHeaders, AOptions);
end;

function HTTPPost(const AURL: string; const ABody: TBytes;
  const AContentType: string;
  const AHeaders: THTTPHeaders): THTTPResponse;
begin
  Result := HTTPPost(AURL, ABody, AContentType, AHeaders,
    DefaultHTTPRequestOptions);
end;

function HTTPPost(const AURL: string; const ABody: TBytes;
  const AContentType: string; const AHeaders: THTTPHeaders;
  const AOptions: THTTPRequestOptions): THTTPResponse;
begin
  Result := Submit('POST', AURL, ABody, AContentType, AHeaders, AOptions);
end;

function HTTPPut(const AURL: string; const ABody: TBytes;
  const AContentType: string;
  const AHeaders: THTTPHeaders): THTTPResponse;
begin
  Result := HTTPPut(AURL, ABody, AContentType, AHeaders,
    DefaultHTTPRequestOptions);
end;

function HTTPPut(const AURL: string; const ABody: TBytes;
  const AContentType: string; const AHeaders: THTTPHeaders;
  const AOptions: THTTPRequestOptions): THTTPResponse;
begin
  Result := Submit('PUT', AURL, ABody, AContentType, AHeaders, AOptions);
end;

function HTTPDelete(const AURL: string; const ABody: TBytes;
  const AContentType: string;
  const AHeaders: THTTPHeaders): THTTPResponse;
begin
  Result := HTTPDelete(AURL, ABody, AContentType, AHeaders,
    DefaultHTTPRequestOptions);
end;

function HTTPDelete(const AURL: string; const ABody: TBytes;
  const AContentType: string; const AHeaders: THTTPHeaders;
  const AOptions: THTTPRequestOptions): THTTPResponse;
begin
  Result := Submit('DELETE', AURL, ABody, AContentType, AHeaders, AOptions);
end;

function HTTPRequest(const AMethod, AURL: string; const ABody: TBytes;
  const AHeaders: THTTPHeaders;
  const AOptions: THTTPRequestOptions): THTTPResponse;
var
  Content: THTTPRequestContent;
  ExpectsContent: Boolean;
begin
  if IsReadOnlyHTTPMethod(AMethod) then
    Exit(Retrieve(AMethod, AURL, AHeaders, AOptions));
  { RFC 9110 section 8.6: these define a meaning for content, so its absence
    is stated. }
  ExpectsContent := (AMethod = 'POST') or (AMethod = 'PUT') or
    (AMethod = 'PATCH');
  if not ExpectsContent and (AMethod <> 'DELETE') and
     (AMethod <> 'OPTIONS') then
    raise EHTTPError.CreateFmt('Unsupported HTTP method: %s', [AMethod]);
  Content := Default(THTTPRequestContent);
  Content.Method := AMethod;
  Content.Body := ABody;
  Content.StatesLength := ExpectsContent or (Length(ABody) > 0);
  Result := PerformRequest(AURL, Content, AHeaders, AOptions);
end;

end.
