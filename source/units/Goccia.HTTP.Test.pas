program Goccia.HTTP.Test;

{$I Goccia.inc}

uses
  SysUtils,

  HTTPClient.ContentCodings,
  HTTPClient.Types,
  TestingPascalLibrary,

  Goccia.HTTP,
  Goccia.ProcessEncoding,
  Goccia.TestSetup;

type
  THTTPTests = class(TTestSuite)
  private
    procedure TestPartsAreTheParsersOwn;
    procedure TestRefusesWhatTheParserRefuses;
    procedure TestVerdicts;
    procedure TestNormalizesRequestURL;
    procedure TestResolvesRedirectLocation;
    procedure TestRequestOptions;
    procedure TestHeaderText;
    procedure TestUserAgent;
  public
    procedure SetupTests; override;
  end;

function Rejects(const AURL: string): Boolean;
begin
  Result := False;
  try
    ParseHTTPRequestURL(AURL, False);
  except
    on E: EHTTPError do
      Result := True;
  end;
end;

procedure THTTPTests.SetupTests;
begin
  Test('The parts of a request URL are the URL parser''s',
    TestPartsAreTheParsersOwn);
  Test('Refuses every URL the URL parser refuses',
    TestRefusesWhatTheParserRefuses);
  Test('Tells the refusals of a URL apart', TestVerdicts);
  Test('Normalizes a request URL by the URL Standard',
    TestNormalizesRequestURL);
  Test('Resolves a redirect Location against the response URL',
    TestResolvesRedirectLocation);
  Test('A request starts from the limits of GocciaScript',
    TestRequestOptions);
  Test('Refuses header text that is no ByteString or holds a control character',
    TestHeaderText);
  Test('Sends its own User-Agent unless the headers name one', TestUserAgent);
end;

procedure THTTPTests.TestPartsAreTheParsersOwn;

  procedure Check(const AURL, AHost: string; const APort: Integer;
    const APath: string);
  var
    Parsed: THTTPParsedURL;
  begin
    Parsed := ParseHTTPRequestURL(AURL, False);
    Expect<string>(Parsed.Host).ToBe(AHost);
    Expect<Integer>(Parsed.Port).ToBe(APort);
    Expect<string>(Parsed.Path).ToBe(APath);
  end;

begin
  Check('http://API.Example.COM:8080/path?q=1#f', 'api.example.com', 8080,
    '/path?q=1');
  Check('https://example.com', 'example.com', 443, '/');
  Check('http://example.com?', 'example.com', 80, '/?');
  Check('https://[2001:DB8:0::1]/resource', '2001:db8::1', 443, '/resource');
  Check('http://0x7f.1/', '127.0.0.1', 80, '/');
  Check('http://ex%41mple.test/a b', 'example.test', 80, '/a%20b');
  // The host a script wrote is decoded and converted before it is judged.
  Check('http://ex' + WideChar($00E4) + 'mple.test/a?b#c',
    'xn--exmple-cua.test', 80, '/a?b');
  Check('http://' + WideChar($FF11) + '27.0.0.1/', '127.0.0.1', 80, '/');
  // The parser removes tabs and line breaks, so none reaches the request.
  Check(' http://example.com/pa'#13#10'th'#9' ', 'example.com', 80, '/path');
  Check('http:\\example.com\a', 'example.com', 80, '/a');
  Check('http:example.com', 'example.com', 80, '/');
  // Without ARequireSupportedScheme another scheme's host is given too.
  Check('ftp://0x7f.1/x', '127.0.0.1', 80, '/x');
  Check('custom+v1.0://Allowed.Example/', 'allowed.example', 80, '/');
end;

procedure THTTPTests.TestRefusesWhatTheParserRefuses;
const
  { The forbidden domain code points (URL Standard, section 3.1) a URL can hold
    percent-encoded in its host: C0 controls, space, # / : < > ? @ [ \ ] ^ |
    percent and DEL. }
  FORBIDDEN: array[0..15] of Byte = ($20, $23, $25, $2F, $3A, $3C, $3E, $3F,
    $40, $5B, $5C, $5D, $5E, $7C, $7F, $1F);
var
  I: Integer;
  Encoded: string;
begin
  for I := 0 to $1F do
    Expect<Boolean>(Rejects('http://a%' + IntToHex(I, 2) + '.evil.test/'))
      .ToBe(True);
  for I := Low(FORBIDDEN) to High(FORBIDDEN) do
  begin
    Encoded := '%' + IntToHex(FORBIDDEN[I], 2);
    Expect<Boolean>(Rejects('http://a' + Encoded + 'b.evil.test/')).ToBe(True);
    Expect<Boolean>(Rejects('http://a.evil.test' + Encoded + '/')).ToBe(True);
  end;
  Expect<Boolean>(Rejects('http://a b.test/')).ToBe(True);
  Expect<Boolean>(Rejects('http://a%zz.test/')).ToBe(True);
  // An IPv4 address that is none, and what only looks like an IPv6 literal.
  Expect<Boolean>(Rejects('http://1.2.3.4.5/')).ToBe(True);
  Expect<Boolean>(Rejects('http://256.1.1.1/')).ToBe(True);
  Expect<Boolean>(Rejects('http://a.0x/x')).ToBe(True);
  Expect<Boolean>(Rejects('http://[allowed.example]/')).ToBe(True);
  Expect<Boolean>(Rejects('http://[]/')).ToBe(True);
  Expect<Boolean>(Rejects('http://[::1%25eth0]/')).ToBe(True);
  Expect<Boolean>(Rejects('http://[::1/')).ToBe(True);
  // A label ToASCII refuses: it starts with a combining mark.
  Expect<Boolean>(Rejects('http://' + WideChar($0300) + 'x.test/')).ToBe(True);
  Expect<Boolean>(Rejects('http://%CC%80x.test/')).ToBe(True);
  // Empty hosts, ports and schemes that are none.
  Expect<Boolean>(Rejects('http://')).ToBe(True);
  Expect<Boolean>(Rejects('http://:80/')).ToBe(True);
  Expect<Boolean>(Rejects('http://a:65536/')).ToBe(True);
  Expect<Boolean>(Rejects('http://a:$50/')).ToBe(True);
  Expect<Boolean>(Rejects('://allowed.example')).ToBe(True);
  Expect<Boolean>(Rejects('ht*tp://allowed.example')).ToBe(True);
  Expect<Boolean>(Rejects('1http://x')).ToBe(True);
  Expect<Boolean>(Rejects('allowed.example')).ToBe(True);
end;

procedure THTTPTests.TestVerdicts;

  procedure Check(const AURL: string; const AVerdict: TGocciaRequestURLVerdict;
    const AHost, ARefusal: string);
  var
    Parsed: THTTPParsedURL;
    Serialized: string;
    Verdict: TGocciaRequestURLVerdict;
  begin
    Verdict := ReadHTTPRequestURL(AURL, Parsed, Serialized);
    Expect<Boolean>(Verdict = AVerdict).ToBe(True);
    Expect<string>(Parsed.Host).ToBe(AHost);
    Expect<string>(RequestURLRefusal(Verdict, AURL, Parsed)).ToBe(ARefusal);
    Expect<Boolean>(Serialized = '').ToBe(AVerdict = ruvInvalid);
  end;

begin
  Check('http://a.test/', ruvAccepted, 'a.test', '');
  // The host an audit names for a URL with user information.
  Check('http://user:password@Blocked.Test/private?token=secret',
    ruvCredentials, 'blocked.test', 'userinfo is not allowed');
  Check('http://allowed.example@127.0.0.1/', ruvCredentials, '127.0.0.1',
    'userinfo is not allowed');
  Check('ftp://a.test/', ruvUnsupportedScheme, 'a.test',
    'Unsupported scheme: ftp');
  Check('about:blank', ruvUnsupportedScheme, '', 'Unsupported scheme: about');
  Check('http://a.test:0/', ruvPortZero, 'a.test',
    'port 0 cannot be requested');
  Check('http://a%2Fb.test/', ruvInvalid, '',
    '''http://a%2Fb.test/'' is not a valid URL');
  // A refusal repeats the URL without its line breaks and controls.
  Check('http://a'#10'%2F'#9'b.test/'#1, ruvInvalid, '',
    '''http://a\u000A%2F\u0009b.test/\u0001'' is not a valid URL');
  Expect<string>(EscapeControlCharacters('/caf' + WideChar($E9) + #$007F +
    WideChar($0085) + WideChar($2028) + '/' + WideChar($4E2D))).ToBe('/caf' +
    WideChar($E9) + '\u007F\u0085\u2028/' + WideChar($4E2D));
  // Of a long URL a refusal repeats the start, never half a surrogate pair.
  Expect<string>(QuoteRequestURL(StringOfChar('a', 500)))
    .ToBe('''' + StringOfChar('a', 500) + '''');
  Expect<string>(QuoteRequestURL(StringOfChar('a', 501)))
    .ToBe('''' + StringOfChar('a', 500) + WideChar($2026) + '''');
  Expect<string>(QuoteRequestURL(StringOfChar('a', 499) + WideChar($D83D) +
    WideChar($DCA9))).ToBe('''' + StringOfChar('a', 499) + WideChar($2026) +
    '''');
  // A URL without a host names nothing to connect to, whatever its scheme.
  Expect<Boolean>(Rejects('about:blank')).ToBe(True);
  Expect<Boolean>(Rejects('file:///x')).ToBe(True);
end;

procedure THTTPTests.TestNormalizesRequestURL;
const
  TWICE_INPUTS: array[0..5] of string = ('http://ex%41mple.test/',
    'http://0x7f.1/a', 'http://[0:0::1]/', 'HTTP://Example.COM/a/./b',
    'http://caf%C3%A9/a/./b', 'http://h/%2541?%zz');
var
  I: Integer;

  function Refused(const AURL: string): Boolean;
  begin
    Result := False;
    try
      NormalizeHTTPRequestURL(AURL);
    except
      on E: EHTTPError do
        Result := True;
    end;
  end;

begin
  Expect<string>(NormalizeHTTPRequestURL('HTTP://Example.COM/a/./b/../c?x=1#f'))
    .ToBe('http://example.com/a/c?x=1');
  Expect<string>(NormalizeHTTPRequestURL('http://h/a/%2e/%2E%2e/b'))
    .ToBe('http://h/b');
  // No line break of the URL reaches the request line.
  Expect<string>(NormalizeHTTPRequestURL('http://h/a' + #13#10 + 'x: y'))
    .ToBe('http://h/ax:%20y');
  Expect<string>(NormalizeHTTPRequestURL('http://h/a' + #1 + 'b'))
    .ToBe('http://h/a%01b');
  // Non-ASCII path and query code points are percent-encoded as UTF-8.
  Expect<string>(NormalizeHTTPRequestURL(
    'http://h/caf' + WideChar($00E9) + '/../x/' + WideChar($0100) +
    '?q=' + WideChar($00E9) + '#f')).ToBe('http://h/x/%C4%80?q=%C3%A9');
  // A non-ASCII domain takes its UTS #46 ToASCII form, as new URL() gives it.
  Expect<string>(NormalizeHTTPRequestURL('http://h' + WideChar($00E9) +
    '/a/./b')).ToBe('http://xn--h-bga/a/b');
  Expect<string>(NormalizeHTTPRequestURL('https://B' + WideChar($00DC) +
    'cher.example/')).ToBe('https://xn--bcher-kva.example/');
  // U+012F has the low byte of '/', and is still part of the host.
  Expect<string>(NormalizeHTTPRequestURL('http://h' + WideChar($012F) +
    'x/a/./b')).ToBe('http://xn--hx-bpa/a/b');
  // An IPv4 or IPv6 host is serialized as the URL Standard serializes it.
  Expect<string>(NormalizeHTTPRequestURL('http://0x7f.1/a'))
    .ToBe('http://127.0.0.1/a');
  Expect<string>(NormalizeHTTPRequestURL('http://[0:0::1]:8080/a'))
    .ToBe('http://[::1]:8080/a');
  Expect<string>(NormalizeHTTPRequestURL('http://ex%41mple.test/'))
    .ToBe('http://example.test/');
  // A percent-encoded non-ASCII host is decoded, then given its ASCII form.
  Expect<string>(NormalizeHTTPRequestURL('http://caf%C3%A9/a/./b'))
    .ToBe('http://xn--caf-dma/a/b');
  // The client parses what this returns: a second time changes nothing.
  for I := Low(TWICE_INPUTS) to High(TWICE_INPUTS) do
    Expect<string>(NormalizeHTTPRequestURL(NormalizeHTTPRequestURL(
      TWICE_INPUTS[I]))).ToBe(NormalizeHTTPRequestURL(TWICE_INPUTS[I]));
  Expect<Boolean>(Refused('not a url')).ToBe(True);
  Expect<Boolean>(Refused('ftp://h/a')).ToBe(True);
  Expect<Boolean>(Refused('http://u@h/a')).ToBe(True);
  Expect<Boolean>(Refused('http://a%2541/x')).ToBe(True);
  Expect<Boolean>(Refused('http://' + WideChar($0300) + 'x.test/')).ToBe(True);
end;

procedure THTTPTests.TestResolvesRedirectLocation;
const
  BASE = 'http://h:81/dir/page?q=1';

  function Refused(const ALocation: string): Boolean;
  begin
    Result := False;
    try
      ResolveHTTPRedirectURL(BASE, ALocation);
    except
      on E: EHTTPError do
        Result := True;
    end;
  end;

begin
  Expect<string>(ResolveHTTPRedirectURL(BASE, 'sibling'))
    .ToBe('http://h:81/dir/sibling');
  Expect<string>(ResolveHTTPRedirectURL(BASE, './sibling'))
    .ToBe('http://h:81/dir/sibling');
  Expect<string>(ResolveHTTPRedirectURL(BASE, '../up'))
    .ToBe('http://h:81/up');
  Expect<string>(ResolveHTTPRedirectURL(BASE, '/abs/./p'))
    .ToBe('http://h:81/abs/p');
  Expect<string>(ResolveHTTPRedirectURL(BASE, '//other/x'))
    .ToBe('http://other/x');
  Expect<string>(ResolveHTTPRedirectURL(BASE, '?k=v'))
    .ToBe('http://h:81/dir/page?k=v');
  Expect<string>(ResolveHTTPRedirectURL(BASE, 'https://o/a/../b#f'))
    .ToBe('https://o/b');
  // A header value's bytes: UTF-8 for e-acute.
  Expect<string>(ResolveHTTPRedirectURL(BASE, 'caf' + Chr($C3) + Chr($A9)))
    .ToBe('http://h:81/dir/caf%C3%A9');
  // A non-ASCII host takes its ToASCII form, so the next hop's net check
  // and the client see the name new URL() would.
  Expect<string>(ResolveHTTPRedirectURL(BASE,
    'http://caf' + Chr($C3) + Chr($A9) + '/x'))
    .ToBe('http://xn--caf-dma/x');
  // A Location's tab, the one control character a header value can hold, is no
  // part of the URL.
  Expect<string>(ResolveHTTPRedirectURL(BASE, 'http://lo'#9'cal:8'#9'2/a'#9'b'))
    .ToBe('http://local:82/ab');
  Expect<Boolean>(Refused('http://')).ToBe(True);
  // The hosts new URL() refuses: a label ToASCII refuses, and one that
  // decodes to a forbidden code point.
  Expect<Boolean>(Refused('http://' + Chr($CC) + Chr($80) + 'x.test/x'))
    .ToBe(True);
  Expect<Boolean>(Refused('http://a%00.evil.test/')).ToBe(True);
  Expect<Boolean>(Refused('//a%2Fb.evil.test/')).ToBe(True);
  Expect<Boolean>(Refused('http://[::1%25lo]/')).ToBe(True);
end;

procedure THTTPTests.TestRequestOptions;
var
  Options: THTTPRequestOptions;
begin
  Options := GocciaHTTPRequestOptions(1500);
  Expect<QWord>(Options.RequestTimeoutMilliseconds).ToBe(1500);
  Expect<Int64>(Options.MaxResponseBodyBytes).ToBe(8 * 1024 * 1024);
  Expect<Integer>(Options.MaximumRedirects).ToBe(20);
  Expect<Boolean>(Options.RedirectLimitIsError).ToBe(True);
  Expect<Boolean>(Options.RedirectMode = hrmFollow).ToBe(True);
  Expect<Boolean>(Options.URLParser = TGocciaHTTPURLParser).ToBe(True);
  Expect<Boolean>(Options.ContentDecoder = THTTPContentCodings).ToBe(True);
  Expect<Boolean>(GocciaHTTPRequestOptions(0).RequestTimeoutMilliseconds =
    HTTP_NO_TIMEOUT).ToBe(True);
end;

procedure THTTPTests.TestHeaderText;

  function Refusal(const AName, AValue: string): string;
  var
    Headers: THTTPHeaders;
  begin
    SetLength(Headers, 1);
    Headers[0].Name := AName;
    Headers[0].Value := AValue;
    Result := '';
    try
      ValidateHTTPRequestHeaders(Headers);
    except
      on E: EHTTPError do
        Result := E.Message;
    end;
  end;

begin
  Expect<string>(Refusal('X-Name', 'a'#9'b' + Chr($FF))).ToBe('');
  Expect<string>(Refusal('X-Name', 'a'#13#10'X-Other: b'))
    .ToBe('Invalid HTTP header value');
  Expect<string>(Refusal('X-Name', WideChar($0100)))
    .ToBe('Invalid HTTP header value');
  Expect<string>(Refusal('X-N' + WideChar($0100), 'a'))
    .ToBe('Invalid HTTP header name');
  Expect<string>(Refusal('X Name', 'a')).ToBe('Invalid HTTP header name');
  Expect<string>(Refusal('X:Name', 'a')).ToBe('Invalid HTTP header name');
  Expect<string>(Refusal('', 'a')).ToBe('Invalid HTTP header name');
end;

procedure THTTPTests.TestUserAgent;
var
  Given, Sent: THTTPHeaders;
begin
  Sent := WithGocciaUserAgent(nil);
  Expect<Integer>(Length(Sent)).ToBe(1);
  Expect<string>(Sent[0].Name).ToBe('User-Agent');
  Expect<string>(Sent[0].Value).ToBe('GocciaScript/1.0');

  SetLength(Given, 1);
  Given[0].Name := 'X-One';
  Given[0].Value := '1';
  Sent := WithGocciaUserAgent(Given);
  Expect<Integer>(Length(Given)).ToBe(1);
  Expect<Integer>(Length(Sent)).ToBe(2);
  Expect<string>(Sent[0].Name).ToBe('X-One');
  Expect<string>(Sent[1].Value).ToBe('GocciaScript/1.0');

  Given[0].Name := 'user-AGENT';
  Given[0].Value := '';
  Sent := WithGocciaUserAgent(Given);
  Expect<Integer>(Length(Sent)).ToBe(1);
  Expect<string>(Sent[0].Value).ToBe('');
end;

begin
  TestRunnerProgram.AddSuite(THTTPTests.Create('Goccia HTTP'));
  RunGocciaTests;
  ExitCode := TestResultToExitCode;
end.
