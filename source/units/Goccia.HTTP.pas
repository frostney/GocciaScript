unit Goccia.HTTP;

{ How GocciaScript uses lwpt's HTTP client (the httpclient package): the URLs
  it sends, which the engine's own URL parser reads, the request text it
  refuses, and the limits a request starts from.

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

type
  { What Goccia.URL.Parser makes of a request's URL. }
  TGocciaRequestURLVerdict = (
    { an http(s) URL the client sends }
    ruvAccepted,
    { a URL with another scheme, which may have no host }
    ruvUnsupportedScheme,
    { port 0, which nothing listens on }
    ruvPortZero,
    { a username or password, which new Request(input) refuses }
    ruvCredentials,
    { no URL: new URL() refuses it }
    ruvInvalid);

{ AURL as new URL() reads it (WHATWG Fetch, https://fetch.spec.whatwg.org/: a
  request's URL is what the URL Standard's parser returns). Every other
  function here reads a URL with it, so the `net` checks, the name lookup, the
  Host header and TLS see the one host the URL Standard gives. AParsed has the
  URL's parts, the host without the brackets of an IPv6 literal and '' where
  the URL has none; ASerialized is the URL without its fragment. Both are
  empty for ruvInvalid. Raises ENativeWorkStopped when a limit of the run ends
  the UTS #46 ToASCII of a non-ASCII host. }
function ReadHTTPRequestURL(const AURL: string; out AParsed: THTTPParsedURL;
  out ASerialized: string): TGocciaRequestURLVerdict;
{ AText with each control character and line separator (U+0000 to U+001F,
  U+007F to U+009F, U+2028 and U+2029) written as its \u escape: a URL as a
  script gave it, for a message or an audit. }
function EscapeControlCharacters(const AText: string): string;
{ AURL in quotes for an error's message, through EscapeControlCharacters. Only
  the start of a long URL, then an ellipsis: a script that catches the error in
  a loop does not pay for a copy of its URL each time. }
function QuoteRequestURL(const AURL: string): string;
{ Why a URL of AVerdict is refused, '' for ruvAccepted. }
function RequestURLRefusal(const AVerdict: TGocciaRequestURLVerdict;
  const AURL: string; const AParsed: THTTPParsedURL): string;

{ The request URL the client sends: AURL serialized without its fragment.
  Raises EHTTPError unless ReadHTTPRequestURL accepts AURL. }
function NormalizeHTTPRequestURL(const AURL: string): string;

{ A redirect's target (WHATWG Fetch, HTTP-redirect fetch): the Location value
  parsed by the URL Standard's parser with the redirecting response's URL as
  the base, so a relative, ./, ../, absolute-path, query-only and
  scheme-relative Location are resolved against that URL, then serialized
  without its fragment. Raises EHTTPError when the value does not parse (a
  network error). }
function ResolveHTTPRedirectURL(const ABaseURL, ALocation: string): string;

{ The parts of an absolute URL. Raises EHTTPError unless ReadHTTPRequestURL
  accepts AURL; without ARequireSupportedScheme, another scheme is accepted
  too when the URL has a host. }
function ParseHTTPRequestURL(const AURL: string;
  const ARequireSupportedScheme: Boolean = True): THTTPParsedURL;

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

  Goccia.StringBuffer,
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

function ReadHTTPRequestURL(const AURL: string; out AParsed: THTTPParsedURL;
  out ASerialized: string): TGocciaRequestURLVerdict;
const
  HTTP_DEFAULT_PORT = 80;
  HTTPS_DEFAULT_PORT = 443;
var
  URL: TGocciaURLRecord;
begin
  AParsed := Default(THTTPParsedURL);
  ASerialized := '';
  URL := ParseURL(AURL);
  if not URL.IsValid then
    Exit(ruvInvalid);
  ASerialized := SerializeURL(URL, True);
  AParsed.Scheme := URL.Scheme;
  { The parser lowercases a domain, but not the host of a scheme it has no
    rules for. }
  AParsed.Host := LowerCase(URL.Host);
  if (AParsed.Host <> '') and (AParsed.Host[1] = '[') then
    AParsed.Host := Copy(AParsed.Host, 2, Length(AParsed.Host) - 2);
  AParsed.Port := URL.Port;
  if URL.Port = URL_NULL_PORT then
    if URL.Scheme = 'https' then
      AParsed.Port := HTTPS_DEFAULT_PORT
    else
      AParsed.Port := HTTP_DEFAULT_PORT;
  AParsed.Path := SerializePath(URL);
  if not URL.HasNullQuery then
    AParsed.Path := AParsed.Path + '?' + URL.Query;
  if URLHasCredentials(URL) then
    Exit(ruvCredentials);
  if AParsed.Port = 0 then
    Exit(ruvPortZero);
  if (URL.Scheme <> 'http') and (URL.Scheme <> 'https') then
    Exit(ruvUnsupportedScheme);
  Result := ruvAccepted;
end;

function EscapeControlCharacters(const AText: string): string;

  function IsControl(const ACharacter: Char): Boolean;
  begin
    case Ord(ACharacter) of
      0..$1F, $7F..$9F, $2028, $2029:
        Result := True;
    else
      Result := False;
    end;
  end;

var
  Escaped: TStringBuffer;
  First, I: Integer;
begin
  First := 1;
  while (First <= Length(AText)) and not IsControl(AText[First]) do
    Inc(First);
  if First > Length(AText) then
    Exit(AText);
  Escaped := TStringBuffer.Create(Length(AText) + 16);
  Escaped.Append(Copy(AText, 1, First - 1));
  for I := First to Length(AText) do
    if IsControl(AText[I]) then
      Escaped.Append('\u' + IntToHex(Ord(AText[I]), 4))
    else
      Escaped.AppendChar(AText[I]);
  Result := Escaped.ToString;
end;

function QuoteRequestURL(const AURL: string): string;
const
  MAXIMUM_QUOTED_LENGTH = 500;
var
  Quoted: Integer;
begin
  if Length(AURL) <= MAXIMUM_QUOTED_LENGTH then
    Exit('''' + EscapeControlCharacters(AURL) + '''');
  Quoted := MAXIMUM_QUOTED_LENGTH;
  if (AURL[Quoted] >= #$D800) and (AURL[Quoted] <= #$DBFF) then
    Dec(Quoted); // a high surrogate, whose other half is left out
  Result := '''' + EscapeControlCharacters(Copy(AURL, 1, Quoted)) +
    WideChar($2026) + '''';
end;

function RequestURLRefusal(const AVerdict: TGocciaRequestURLVerdict;
  const AURL: string; const AParsed: THTTPParsedURL): string;
begin
  case AVerdict of
    ruvUnsupportedScheme:
      Result := 'Unsupported scheme: ' + AParsed.Scheme;
    ruvPortZero:
      Result := 'port 0 cannot be requested';
    ruvCredentials:
      Result := 'userinfo is not allowed';
    ruvInvalid:
      Result := QuoteRequestURL(AURL) + ' is not a valid URL';
  else
    Result := '';
  end;
end;

{ ReadHTTPRequestURL, raising for a URL the client does not send }
function AcceptedRequestURL(const AURL: string;
  const ARequireSupportedScheme: Boolean;
  out ASerialized: string): THTTPParsedURL;
var
  Verdict: TGocciaRequestURLVerdict;
  Refusal: string;
begin
  Verdict := ReadHTTPRequestURL(AURL, Result, ASerialized);
  if (Verdict = ruvAccepted) or ((Verdict = ruvUnsupportedScheme) and
     not ARequireSupportedScheme and (Result.Host <> '')) then
    Exit;
  Refusal := RequestURLRefusal(Verdict, AURL, Result);
  if Verdict <> ruvUnsupportedScheme then
    Refusal := 'Invalid URL: ' + Refusal;
  raise EHTTPError.Create(Refusal);
end;

function NormalizeHTTPRequestURL(const AURL: string): string;
begin
  AcceptedRequestURL(AURL, True, Result);
end;

function ParseHTTPRequestURL(const AURL: string;
  const ARequireSupportedScheme: Boolean): THTTPParsedURL;
var
  Serialized: string;
begin
  Result := AcceptedRequestURL(AURL, ARequireSupportedScheme, Serialized);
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

function ResolveHTTPRedirectURL(const ABaseURL, ALocation: string): string;
var
  Target: TGocciaURLRecord;
begin
  Target := ParseURLWithBase(PercentEncodeHeaderBytes(ALocation),
    ParseURL(ABaseURL));
  if not Target.IsValid then
    raise EHTTPError.Create('Invalid URL: malformed redirect location');
  Result := SerializeURL(Target, True);
end;

{ Request text }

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
