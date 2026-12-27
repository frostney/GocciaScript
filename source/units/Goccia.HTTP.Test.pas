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
    procedure TestCanonicalAuthorityParsing;
    procedure TestNonASCIIHostKeepsItsWholeAuthority;
    procedure TestAuditAuthorityOmitsUserInfo;
    procedure TestRejectsAmbiguousAuthority;
    procedure TestAcceptsValidIPv6Literals;
    procedure TestRejectsNonIPv6BracketedAuthority;
    procedure TestAcceptsValidSchemes;
    procedure TestRejectsMalformedScheme;
    procedure TestRejectsRequestTargetControls;
    procedure TestNormalizesRequestURL;
    procedure TestHostRefusals;
    procedure TestResolvesRedirectLocation;
    procedure TestRequestOptions;
    procedure TestHeaderText;
    procedure TestUserAgent;
  public
    procedure SetupTests; override;
  end;

{ As fetchCheck reads a host: a scheme that is not http(s) is refused later. }
function HostOf(const AURL: string): string;
begin
  Result := ParseHTTPRequestURL(AURL, False).Host;
end;

procedure THTTPTests.SetupTests;
begin
  Test('Canonical authority parsing',
    TestCanonicalAuthorityParsing);
  Test('A non-ASCII host keeps its whole authority',
    TestNonASCIIHostKeepsItsWholeAuthority);
  Test('Audit authority omits userinfo',
    TestAuditAuthorityOmitsUserInfo);
  Test('Rejects ambiguous authority',
    TestRejectsAmbiguousAuthority);
  Test('Accepts valid IPv6 literals',
    TestAcceptsValidIPv6Literals);
  Test('Rejects non-IPv6 bracketed authority',
    TestRejectsNonIPv6BracketedAuthority);
  Test('Accepts valid URI schemes',
    TestAcceptsValidSchemes);
  Test('Rejects malformed URI scheme',
    TestRejectsMalformedScheme);
  Test('Rejects request-target controls',
    TestRejectsRequestTargetControls);
  Test('Normalizes a request URL by the URL Standard',
    TestNormalizesRequestURL);
  Test('Refuses the hosts it cannot resolve before resolving them',
    TestHostRefusals);
  Test('Resolves a redirect Location against the response URL',
    TestResolvesRedirectLocation);
  Test('A request starts from the limits of GocciaScript',
    TestRequestOptions);
  Test('Refuses header text that is no ByteString or holds a control character',
    TestHeaderText);
  Test('Sends its own User-Agent unless the headers name one', TestUserAgent);
end;

procedure THTTPTests.TestCanonicalAuthorityParsing;
begin
  Expect<string>(HostOf(
    'http://API.Example.COM:8080/path?q=1')).ToBe('api.example.com');
  Expect<string>(HostOf(
    'https://[2001:db8::1]/resource')).ToBe('2001:db8::1');
end;

{ under the applications' string manager (Goccia.ProcessEncoding, which this program uses) a character outside the code
  page converts to '?' in an `in` test, so a non-ASCII host once ended at its first non-ASCII character }
procedure THTTPTests.TestNonASCIIHostKeepsItsWholeAuthority;
var
  Parsed: THTTPParsedURL;
begin
  Parsed := ParseHTTPRequestURL('http://ex' + #$00E4 + 'mple.test/a?b#c');
  Expect<string>(Parsed.Host).ToBe('ex' + #$00E4 + 'mple.test');
  Expect<string>(Parsed.Path).ToBe('/a?b');
  Expect<string>(ParseHTTPRequestURL('http://ex' + #$0100 + 'mple.test/').Host).ToBe('ex' + #$0100 + 'mple.test');
  Expect<string>(ParseHTTPRequestURL('http://' + #$65E5 + #$672C + '.test:8080/').Host).ToBe(#$65E5 + #$672C + '.test');
  Expect<Integer>(ParseHTTPRequestURL('http://' + #$65E5 + #$672C + '.test:8080/').Port).ToBe(8080);
  // the userinfo ends at the authority's last '@', counted in the string's own code units
  Expect<string>(HTTPURLAuditHost('http://us' + #$00E4 + 'er:p' + #$00E4 + 'ss@Blocked.Test/x')).ToBe('blocked.test');
end;

procedure THTTPTests.TestAuditAuthorityOmitsUserInfo;
begin
  Expect<string>(HTTPURLAuditHost(
    'http://user:password@Blocked.Test/private?token=secret')).ToBe(
    'blocked.test');
end;

procedure THTTPTests.TestRejectsAmbiguousAuthority;
var
  Raised: Boolean;
begin
  Raised := False;
  try
    HostOf('http://allowed.example@127.0.0.1/');
  except
    on E: EHTTPError do
      Raised := True;
  end;
  Expect<Boolean>(Raised).ToBe(True);
end;

{ Valid IPv6 literals must survive bracket stripping unchanged — including a
  compressed loopback and a percent-encoded zone id (RFC 6874). Regression
  guard for the bracket-content plausibility check. }
procedure THTTPTests.TestAcceptsValidIPv6Literals;
begin
  Expect<string>(HostOf('http://[2001:db8::1]/')).ToBe('2001:db8::1');
  Expect<string>(HostOf('http://[::1]/')).ToBe('::1');
  Expect<string>(HostOf(
    'http://[fe80::1%25eth0]/')).ToBe('fe80::1%25eth0');
end;

{ A bracketed authority whose content is not a plausible IPv6 literal must
  raise, so a hostname like [allowed.example] can never masquerade as a valid
  host and slip past the invalid-URL reject+audit path. }
procedure THTTPTests.TestRejectsNonIPv6BracketedAuthority;

  function Rejects(const AURL: string): Boolean;
  begin
    Result := False;
    try
      HostOf(AURL);
    except
      on E: EHTTPError do
        Result := True;
    end;
  end;

begin
  Expect<Boolean>(Rejects('http://[allowed.example]/')).ToBe(True);
  Expect<Boolean>(Rejects('http://[example]/')).ToBe(True);
  Expect<Boolean>(Rejects('http://[]/')).ToBe(True);
  Expect<Boolean>(Rejects('http://[fe80::1%]/')).ToBe(True);
end;

{ A syntactically valid RFC 3986 scheme must parse even when it is not http(s):
  HostOf passes ARequireSupportedScheme=False, so a non-HTTP scheme like
  `file` or `custom+v1.0` canonicalizes to its host rather than being rejected. }
procedure THTTPTests.TestAcceptsValidSchemes;
begin
  Expect<string>(HostOf('http://allowed.example/')).ToBe('allowed.example');
  Expect<string>(HostOf(
    'https://allowed.example/')).ToBe('allowed.example');
  Expect<string>(HostOf('file://allowed.example/')).ToBe('allowed.example');
  Expect<string>(HostOf(
    'custom+v1.0://allowed.example/')).ToBe('allowed.example');
end;

{ A scheme that violates RFC 3986 syntax — empty, a non-letter first character,
  an illegal character, or absent entirely — must raise before host extraction,
  so a malformed URL can never leak a bare host past the fetch invalid-URL
  reject+audit path. }
procedure THTTPTests.TestRejectsMalformedScheme;

  function Rejects(const AURL: string): Boolean;
  begin
    Result := False;
    try
      HostOf(AURL);
    except
      on E: EHTTPError do
        Result := True;
    end;
  end;

begin
  Expect<Boolean>(Rejects('://allowed.example')).ToBe(True);
  Expect<Boolean>(Rejects('ht*tp://allowed.example')).ToBe(True);
  Expect<Boolean>(Rejects('1http://x')).ToBe(True);
  Expect<Boolean>(Rejects('allowed.example')).ToBe(True);
end;

procedure THTTPTests.TestRejectsRequestTargetControls;
var
  Raised: Boolean;
begin
  Raised := False;
  try
    HostOf('http://example.com/path' + #13 + #10 + 'Injected: yes');
  except
    on E: EHTTPError do
      Raised := True;
  end;
  Expect<Boolean>(Raised).ToBe(True);
end;

procedure THTTPTests.TestNormalizesRequestURL;
const
  TWICE_INPUTS: array[0..9] of string = ('http://a%2541/x',
    'http://EX%2541MPLE.test/', 'http://a%252e/', 'http://xn--a%2525/',
    'http://ex%41mple.test/', 'http://0x7f.1/a', 'http://[0:0::1]/',
    'HTTP://Example.COM/a/./b', 'http://caf%C3%A9/a/./b',
    'http://%CC%80x.test/');
var
  I: Integer;
begin
  Expect<string>(NormalizeHTTPRequestURL('HTTP://Example.COM/a/./b/../c?x=1#f'))
    .ToBe('http://example.com/a/c?x=1');
  Expect<string>(NormalizeHTTPRequestURL('http://h/a/%2e/%2E%2e/b'))
    .ToBe('http://h/b');
  // What the client's own checks decide stays as given.
  Expect<string>(NormalizeHTTPRequestURL('ftp://h/a/./b'))
    .ToBe('ftp://h/a/./b');
  Expect<string>(NormalizeHTTPRequestURL('http://h/a/./b' + #10 + 'x'))
    .ToBe('http://h/a/./b' + #10 + 'x');
  Expect<string>(NormalizeHTTPRequestURL('not a url')).ToBe('not a url');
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
  // One ToASCII refuses, a label that starts with a combining mark, keeps its
  // code points for the client to refuse.
  Expect<string>(NormalizeHTTPRequestURL('http://' + WideChar($0300) +
    'x.test/a/./b')).ToBe('http://' + WideChar($0300) + 'x.test/a/b');
  // An IPv4 or IPv6 host is serialized as the URL Standard serializes it.
  Expect<string>(NormalizeHTTPRequestURL('http://0x7f.1/a'))
    .ToBe('http://127.0.0.1/a');
  Expect<string>(NormalizeHTTPRequestURL('http://[0:0::1]:8080/a'))
    .ToBe('http://[::1]:8080/a');
  // A host the parser refuses, such as one that percent-decodes to a
  // forbidden domain code point, stays as given.
  Expect<string>(NormalizeHTTPRequestURL('http://a%2541/x'))
    .ToBe('http://a%2541/x');
  Expect<string>(NormalizeHTTPRequestURL('http://EX%2541MPLE.test/'))
    .ToBe('http://EX%2541MPLE.test/');
  Expect<string>(NormalizeHTTPRequestURL('http://a%252e/'))
    .ToBe('http://a%252e/');
  Expect<string>(NormalizeHTTPRequestURL('http://xn--a%2525/'))
    .ToBe('http://xn--a%2525/');
  // So normalizing a second time changes nothing.
  for I := Low(TWICE_INPUTS) to High(TWICE_INPUTS) do
    Expect<string>(NormalizeHTTPRequestURL(NormalizeHTTPRequestURL(
      TWICE_INPUTS[I]))).ToBe(NormalizeHTTPRequestURL(TWICE_INPUTS[I]));
  Expect<string>(NormalizeHTTPRequestURL('http://ex%41mple.test/'))
    .ToBe('http://example.test/');
  // A percent-encoded non-ASCII host is decoded, then given its ASCII form.
  Expect<string>(NormalizeHTTPRequestURL('http://caf%C3%A9/a/./b'))
    .ToBe('http://xn--caf-dma/a/b');
  Expect<string>(NormalizeHTTPRequestURL('http://%CC%80x.test/'))
    .ToBe('http://' + WideChar($0300) + 'x.test/');
end;

procedure THTTPTests.TestHostRefusals;
begin
  Expect<string>(HTTPHostRefusal('')).ToBe('Failed to resolve host: (empty)');
  Expect<string>(HTTPHostRefusal('fe80::1%eth0'))
    .ToBe('Scoped IPv6 literals are not supported by HTTP');
  Expect<string>(HTTPHostRefusal('ex' + WideChar($00E4) + 'mple.test'))
    .ToBe('HTTP host contains a non-ASCII code unit at offset 2');
  // What it resolves, and an address it needs no lookup for.
  Expect<string>(HTTPHostRefusal('example.test')).ToBe('');
  Expect<string>(HTTPHostRefusal('localhost')).ToBe('');
  Expect<string>(HTTPHostRefusal('127.0.0.1')).ToBe('');
  Expect<string>(HTTPHostRefusal('::1')).ToBe('');
end;

procedure THTTPTests.TestResolvesRedirectLocation;
const
  BASE = 'http://h:81/dir/page?q=1';
var
  Raised: Boolean;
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
  // One ToASCII refuses keeps its code points for the client to refuse.
  Expect<string>(ResolveHTTPRedirectURL(BASE,
    'http://' + Chr($CC) + Chr($80) + 'x.test/x'))
    .ToBe('http://' + WideChar($0300) + 'x.test/x');
  Raised := False;
  try
    ResolveHTTPRedirectURL(BASE, 'http://');
  except
    on E: EHTTPError do
      Raised := True;
  end;
  Expect<Boolean>(Raised).ToBe(True);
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
