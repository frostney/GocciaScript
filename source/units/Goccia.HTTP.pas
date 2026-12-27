unit Goccia.HTTP;

{ How GocciaScript uses lwpt's HTTP client (the httpclient package): the URLs
  it sends, which the engine's own URL parser reads, the hosts and request text
  it refuses, and the limits a request starts from.

  Uses no sockets, so a layer that hands a request to something other than the
  client, such as an embedder's fetch transport or the fetch device of a
  WebAssembly build, refuses what the client would. }

{$I Goccia.inc}

interface

uses
  HTTPClient.Types;

const
  { Ceiling on a response body when nobody states one. }
  DEFAULT_FETCH_RESPONSE_BYTES = 8 * 1024 * 1024;
  { The User-Agent of a request whose headers name none. }
  GOCCIA_USER_AGENT = 'GocciaScript/1.0';

type
  { The URLs of a request and of the redirects it follows. }
  TGocciaHTTPURLParser = class(THTTPURLParser)
  public
    class function Normalize(const AURL: string): string; override;
    class function Resolve(const ABaseURL,
      ALocation: string): string; override;
    class function Parse(const AURL: string): THTTPParsedURL; override;
  end;

{ What every request of GocciaScript's starts from: its URL parser, the content
  codings undone, a 21st redirect a network error, and a body of at most
  DEFAULT_FETCH_RESPONSE_BYTES. ATimeoutMilliseconds is for the whole request;
  0 sets no end. }
function GocciaHTTPRequestOptions(
  const ATimeoutMilliseconds: Integer): THTTPRequestOptions;

{ The request URL the client sends (WHATWG Fetch, https://fetch.spec.whatwg.org/:
  a request's URL is what the URL Standard's parser returns): an absolute
  http(s) URL parsed and serialized without its fragment, so the scheme and
  host are lowercase and dot segments are removed (https://h/a/./b/../c is
  https://h/a/c), and a domain with a non-ASCII code point takes its UTS #46
  ToASCII form, as new URL() gives it (https://bücher.example/ is
  https://xn--bcher-kva.example/). A domain ToASCII refuses keeps its code
  points, for HTTPHostRefusal. Anything else the URL Standard's parser
  refuses, a URL with a control character and a scheme other than http and
  https come back as given, for ParseHTTPRequestURL to refuse or accept. }
function NormalizeHTTPRequestURL(const AURL: string): string;

{ A redirect's target (WHATWG Fetch, HTTP-redirect fetch): the Location value
  parsed by the URL Standard's parser with the redirecting response's URL as
  the base, so a relative, ./, ../, absolute-path, query-only and
  scheme-relative Location are resolved against that URL, then serialized
  without its fragment, its host converted as NormalizeHTTPRequestURL
  converts one. Raises EHTTPError when the value does not parse (a
  network error). }
function ResolveHTTPRedirectURL(const ABaseURL, ALocation: string): string;

{ The parts of an absolute URL, its host in lower case and without the brackets
  of an IPv6 literal. Raises EHTTPError for a control character, user
  information (unless AAllowUserInfo), a malformed scheme, authority or port,
  and, with ARequireSupportedScheme, a scheme other than http and https. }
function ParseHTTPRequestURL(const AURL: string;
  const ARequireSupportedScheme: Boolean = True;
  const AAllowUserInfo: Boolean = False): THTTPParsedURL;
{ The host a capability audit names for AURL, user information or not. A
  request to it is still held to ParseHTTPRequestURL. }
function HTTPURLAuditHost(const AURL: string): string;

{ Why GocciaScript refuses a request's host before its name is looked up, or
  '' when it does not: an empty host, an IPv6 literal with a zone, or a name
  with a non-ASCII code unit (one UTS #46 ToASCII refused, as
  NormalizeHTTPRequestURL converts every other). The client refuses the last
  one too, but without its position. }
function HTTPHostRefusal(const AHost: string): string;

{ A value with a control character (a tab only where AAllowTab) raises
  EHTTPError `Invalid HTTP <AKind>`. }
procedure ValidateHTTPRequestText(const AValue, AKind: string;
  const AAllowTab: Boolean);
{ Raises EHTTPError for a header list the client would refuse. A name or value
  is a ByteString, written one byte per code unit: a code unit above U+00FF
  raises `Invalid HTTP header name` or `Invalid HTTP header value`. }
procedure ValidateHTTPRequestHeaders(const AHeaders: THTTPHeaders);
{ AHeaders with GOCCIA_USER_AGENT as the User-Agent, unless they name one: the
  client would send its own. An empty User-Agent is one too. }
function WithGocciaUserAgent(const AHeaders: THTTPHeaders): THTTPHeaders;

implementation

uses
  SysUtils,

  HTTPClient.ContentCodings,

  Goccia.StringIndex,
  Goccia.URL.Parser;

{ TGocciaHTTPURLParser }

class function TGocciaHTTPURLParser.Normalize(const AURL: string): string;
begin
  Result := NormalizeHTTPRequestURL(AURL);
end;

class function TGocciaHTTPURLParser.Resolve(const ABaseURL,
  ALocation: string): string;
begin
  Result := ResolveHTTPRedirectURL(ABaseURL, ALocation);
end;

class function TGocciaHTTPURLParser.Parse(const AURL: string): THTTPParsedURL;
begin
  Result := ParseHTTPRequestURL(AURL);
end;

function GocciaHTTPRequestOptions(
  const ATimeoutMilliseconds: Integer): THTTPRequestOptions;
begin
  if ATimeoutMilliseconds < 0 then
    raise EHTTPError.Create('Invalid HTTP timeout');
  Result := DefaultHTTPRequestOptions;
  Result.MaxResponseBodyBytes := DEFAULT_FETCH_RESPONSE_BYTES;
  if ATimeoutMilliseconds = 0 then
    Result.RequestTimeoutMilliseconds := HTTP_NO_TIMEOUT
  else
    Result.RequestTimeoutMilliseconds := ATimeoutMilliseconds;
  Result.RedirectLimitIsError := True;
  Result.URLParser := TGocciaHTTPURLParser;
  Result.ContentDecoder := THTTPContentCodings;
end;

{ URLs }

{ A bracketed authority must hold an IPv6 literal, not an arbitrary name:
  without this check ParseHTTPRequestURL would strip the brackets off
  `[allowed.example]` and hand back `allowed.example` as a valid host, so a
  malformed URL would slip past the invalid-URL reject+audit path in
  Goccia.Fetch's fetchCheck. This is deliberately a plausibility gate,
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
  this gate ParseHTTPRequestURL would accept an empty scheme (`://allowed.example`) or
  one with illegal characters (`ht*tp://allowed.example`) whenever
  ARequireSupportedScheme is False, returning a bare host that skips the fetch
  invalid-URL reject+audit path in Goccia.Fetch's fetchCheck. The scheme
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

function ParseHTTPRequestURL(const AURL: string;
  const ARequireSupportedScheme: Boolean;
  const AAllowUserInfo: Boolean): THTTPParsedURL;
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

function HTTPURLAuditHost(const AURL: string): string;
begin
  Result := ParseHTTPRequestURL(AURL, False, True).Host;
end;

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
  it reaches the refusal of a non-ASCII host (HTTPHostRefusal), and the `net`
  checks, as the name the script wrote. }
function ParseRequestRecord(const AURL: string): TGocciaURLRecord; overload;
begin
  Result := ParseURL(AURL);
  if not Result.IsValid then
    Result := ParseURL(AURL, True);
end;

{ As ParseRequestRecord, against ABase (a redirect's Location) }
function ParseRequestRecord(const AURL: string;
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
  Parsed := ParseRequestRecord(AURL);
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
  Base := ParseRequestRecord(ABaseURL);
  if Base.IsValid then
    Target := ParseRequestRecord(Location, Base)
  else
    Target := ParseRequestRecord(Location);
  if not Target.IsValid then
    raise EHTTPError.Create('Invalid URL: malformed redirect location');
  Result := SerializeURL(Target, True);
end;

{ Hosts and request text }

function HTTPHostRefusal(const AHost: string): string;
const
  LAST_ASCII = $7F;
var
  I: Integer;
begin
  if AHost = '' then
    Exit('Failed to resolve host: (empty)');
  if (Pos(':', AHost) > 0) and (Pos('%', AHost) > 0) then
    Exit('Scoped IPv6 literals are not supported by HTTP');
  for I := 1 to Length(AHost) do
    if Ord(AHost[I]) > LAST_ASCII then
      Exit(Format('HTTP host contains a non-ASCII code unit at offset %d',
        [I - 1]));
  Result := '';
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

function WithGocciaUserAgent(const AHeaders: THTTPHeaders): THTTPHeaders;
const
  USER_AGENT_HEADER = 'User-Agent';
var
  Header: THTTPHeader;
begin
  for Header in AHeaders do
    if SameText(Header.Name, USER_AGENT_HEADER) then
      Exit(AHeaders);
  Result := Copy(AHeaders);
  SetLength(Result, Length(Result) + 1);
  Result[High(Result)].Name := USER_AGENT_HEADER;
  Result[High(Result)].Value := GOCCIA_USER_AGENT;
end;

end.
