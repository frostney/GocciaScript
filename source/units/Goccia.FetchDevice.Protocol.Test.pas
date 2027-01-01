program Goccia.FetchDevice.Protocol.Test;

{$I Goccia.inc}

uses
  SysUtils,

  HTTPClient.Types,
  TestingPascalLibrary,

  Goccia.Capabilities,
  Goccia.FetchDevice.Protocol;

const
  { the net rules of TGocciaCapabilities.None, as a request carries them }
  NO_NET_RULES =
    ',"net":[{"allowAll":false,"allow":[],"denyAll":false,"deny":[]}]}';

type
  TFetchDeviceProtocolTests = class(TTestSuite)
  private
    function Encode(const AMethod: string; const AHeaders: THTTPHeaders;
      const ARedirect: THTTPRedirectMode;
      const ATimeoutMilliseconds: Integer): string;
    function Bytes(const AText: RawByteString): TBytes;
    function Text(const ABytes: TBytes): string;
    function DecodeRaises(const AAnswer: RawByteString): Boolean;
    procedure TestRequestIsOneJSONObject;
    procedure TestRequestCarriesHeaderBytesAndModes;
    procedure TestRequestCarriesPostBody;
    procedure TestRequestTimeoutHasSlackPastTheDeadline;
    procedure TestResponseIsALineThenTheBody;
    procedure TestNetworkErrorCarriesItsDeniedScope;
    procedure TestUnknownFieldsAreSkipped;
    procedure TestMalformedAnswersAreRefused;
    procedure TestFinalURLIsHeldToTheCapability;
    procedure TestFinalURLRefusesDisallowedRedirectMethod;
    procedure TestFinalURLJudgesRedirectedPostConservativelyWithoutFinalMethod;
    procedure TestFinalURLHonorsReportedFinalMethod;
    procedure TestDecodeParsesAndValidatesFinalMethod;
    procedure TestDestinationIsAllowedByURLMethodAndAddress;
    procedure TestPrivateOnlyNameIsRefused;
    procedure TestRequestCarriesTheNetRules;
    procedure TestAnswerLimitHoldsALineAndABody;
  public
    procedure SetupTests; override;
  end;

procedure TFetchDeviceProtocolTests.SetupTests;
begin
  Test('A request is one UTF-8 JSON object', TestRequestIsOneJSONObject);
  Test('A request carries its header bytes and its redirect mode',
    TestRequestCarriesHeaderBytesAndModes);
  Test('A POST request carries bodyLength and raw body bytes after a line feed',
    TestRequestCarriesPostBody);
  Test('A request''s timeout runs past the engine''s deadline',
    TestRequestTimeoutHasSlackPastTheDeadline);
  Test('A response is a JSON line, then exactly its body''s bytes',
    TestResponseIsALineThenTheBody);
  Test('A network error carries its message and denied scope',
    TestNetworkErrorCarriesItsDeniedScope);
  Test('Fields the transport does not know are skipped',
    TestUnknownFieldsAreSkipped);
  Test('An answer that breaks the contract is refused',
    TestMalformedAnswersAreRefused);
  Test('A final URL the host reached is held to the net capability',
    TestFinalURLIsHeldToTheCapability);
  Test('A redirected GET to a POST-only target is refused with GET scope',
    TestFinalURLRefusesDisallowedRedirectMethod);
  Test('A redirected POST without finalMethod requires both POST and GET on target',
    TestFinalURLJudgesRedirectedPostConservativelyWithoutFinalMethod);
  Test('A redirected POST with reported finalMethod GET allows a GET-only target',
    TestFinalURLHonorsReportedFinalMethod);
  Test('A destination is allowed by its URL, its method and its address',
    TestDestinationIsAllowedByURLMethodAndAddress);
  Test('DecodeFetchDeviceAnswer parses valid finalMethod and rejects invalid ones',
    TestDecodeParsesAndValidatesFinalMethod);
  Test('A name only the private scope allows is refused',
    TestPrivateOnlyNameIsRefused);
  Test('A request carries the run''s net rules', TestRequestCarriesTheNetRules);
  Test('The limit for an answer holds a line and a body at any response limit',
    TestAnswerLimitHoldsALineAndABody);
end;

function TFetchDeviceProtocolTests.Encode(const AMethod: string;
  const AHeaders: THTTPHeaders; const ARedirect: THTTPRedirectMode;
  const ATimeoutMilliseconds: Integer): string;
begin
  Result := Text(EncodeFetchDeviceRequest(AMethod, 'https://jokes.example/',
    AHeaders, ARedirect, ATimeoutMilliseconds, 1024,
    TGocciaCapabilities.None));
end;

function TFetchDeviceProtocolTests.Bytes(const AText: RawByteString): TBytes;
begin
  SetLength(Result, Length(AText));
  if Length(AText) > 0 then
    Move(AText[1], Result[0], Length(AText));
end;

function TFetchDeviceProtocolTests.Text(const ABytes: TBytes): string;
var
  Raw: UTF8String;
begin
  SetLength(Raw, Length(ABytes));
  if Length(ABytes) > 0 then
    Move(ABytes[0], Raw[1], Length(ABytes));
  Result := UTF8Decode(Raw);
end;

function TFetchDeviceProtocolTests.DecodeRaises(
  const AAnswer: RawByteString): Boolean;
begin
  Result := False;
  try
    DecodeFetchDeviceAnswer(Bytes(AAnswer));
  except
    on EGocciaFetchDeviceAnswer do
      Result := True;
  end;
end;

procedure TFetchDeviceProtocolTests.TestRequestIsOneJSONObject;
begin
  Expect<string>(Encode('GET', nil, hrmFollow, 0)).ToBe(
    '{"version":1,"method":"GET","url":"https://jokes.example/",' +
    '"headers":[],"redirect":"follow","timeoutMs":0,' +
    '"maxResponseBytes":1024' + NO_NET_RULES);
end;

procedure TFetchDeviceProtocolTests.TestRequestCarriesHeaderBytesAndModes;
var
  Headers: THTTPHeaders;
begin
  SetLength(Headers, 2);
  Headers[0].Name := 'accept';
  Headers[0].Value := 'application/json';
  Headers[1].Name := 'x-quote';
  Headers[1].Value := 'caf' + #$00E9 + ' "a"';
  Expect<string>(Encode('HEAD', Headers, hrmManual, 0)).ToBe(
    '{"version":1,"method":"HEAD","url":"https://jokes.example/",' +
    '"headers":[["accept","application/json"],["x-quote","caf' + #$00E9 +
    ' \"a\""]],"redirect":"manual","timeoutMs":0,' +
    '"maxResponseBytes":1024' + NO_NET_RULES);
  Expect<Boolean>(Pos('"redirect":"error"',
    Encode('GET', nil, hrmError, 0)) > 0).ToBe(True);
end;

procedure TFetchDeviceProtocolTests.TestRequestCarriesPostBody;
var
  Body, Encoded: TBytes;
begin
  Expect<string>(Encode('POST', nil, hrmFollow, 0)).ToBe(
    '{"version":1,"method":"POST","url":"https://jokes.example/",' +
    '"headers":[],"redirect":"follow","timeoutMs":0,' +
    '"maxResponseBytes":1024' + NO_NET_RULES);
  Body := Bytes('line1'#10#0'line2');
  Encoded := EncodeFetchDeviceRequest('POST', 'https://jokes.example/', nil,
    hrmFollow, 0, 1024, TGocciaCapabilities.None, Body);
  Expect<string>(Text(Encoded)).ToBe(
    '{"version":1,"method":"POST","url":"https://jokes.example/",' +
    '"headers":[],"redirect":"follow","timeoutMs":0,' +
    '"maxResponseBytes":1024,"net":[{"allowAll":false,"allow":[],' +
    '"denyAll":false,"deny":[]}],"bodyLength":12}'#10'line1'#10#0'line2');
end;

procedure TFetchDeviceProtocolTests.TestRequestTimeoutHasSlackPastTheDeadline;
begin
  Expect<Boolean>(Pos('"timeoutMs":' +
    IntToStr(2000 + FETCH_DEVICE_DEADLINE_SLACK_MS),
    Encode('GET', nil, hrmFollow, 2000)) > 0).ToBe(True);
  Expect<Boolean>(Pos('"timeoutMs":' + IntToStr(High(Integer)),
    Encode('GET', nil, hrmFollow, High(Integer))) > 0).ToBe(True);
end;

procedure TFetchDeviceProtocolTests.TestResponseIsALineThenTheBody;
var
  Answer: TGocciaFetchDeviceAnswer;
begin
  Answer := DecodeFetchDeviceAnswer(Bytes(
    '{"ok":true,"status":404,"statusText":"Not Found",' +
    '"url":"https://jokes.example/final","redirected":true,' +
    '"headers":[["content-type","text/plain"],["x-byte","café"]],' +
    '"bodyLength":9}' + #10 + 'two'#10'lines'));
  Expect<Boolean>(Answer.Ok).ToBe(True);
  Expect<Integer>(Answer.Response.StatusCode).ToBe(404);
  Expect<string>(Answer.Response.StatusText).ToBe('Not Found');
  Expect<string>(Answer.Response.FinalURL).ToBe(
    'https://jokes.example/final');
  Expect<Boolean>(Answer.Response.Redirected).ToBe(True);
  Expect<Integer>(Length(Answer.Response.Headers)).ToBe(2);
  Expect<string>(Answer.Response.Headers[0].Name).ToBe('content-type');
  Expect<string>(Answer.Response.Headers[1].Value).ToBe('caf' + #$00E9);
  Expect<Integer>(Length(Answer.Response.Body)).ToBe(9);
  Expect<Integer>(Answer.Response.Body[3]).ToBe(10);
end;

procedure TFetchDeviceProtocolTests.TestNetworkErrorCarriesItsDeniedScope;
var
  Answer: TGocciaFetchDeviceAnswer;
begin
  Answer := DecodeFetchDeviceAnswer(Bytes(
    '{"ok":false,"error":"fetch destination not allowed",' +
    '"deniedScope":"elsewhere.example:8443"}' + #10));
  Expect<Boolean>(Answer.Ok).ToBe(False);
  Expect<string>(Answer.ErrorMessage).ToBe('fetch destination not allowed');
  Expect<string>(Answer.DeniedScope).ToBe('elsewhere.example:8443');
  Answer := DecodeFetchDeviceAnswer(Bytes(
    '{"ok":false,"error":"HTTP request timed out"}' + #10));
  Expect<string>(Answer.ErrorMessage).ToBe('HTTP request timed out');
  Expect<string>(Answer.DeniedScope).ToBe('');
end;

procedure TFetchDeviceProtocolTests.TestUnknownFieldsAreSkipped;
var
  Answer: TGocciaFetchDeviceAnswer;
begin
  Answer := DecodeFetchDeviceAnswer(Bytes(
    '{"later":{"nested":[1,{"status":7}]},"ok":true,"status":200,' +
    '"hops":["a","b"],"headers":[],"bodyLength":0,"note":null}' + #10));
  Expect<Boolean>(Answer.Ok).ToBe(True);
  Expect<Integer>(Answer.Response.StatusCode).ToBe(200);
  Expect<Integer>(Length(Answer.Response.Body)).ToBe(0);
end;

procedure TFetchDeviceProtocolTests.TestMalformedAnswersAreRefused;
begin
  Expect<Boolean>(DecodeRaises('')).ToBe(True);
  Expect<Boolean>(DecodeRaises('{"ok":true,"status":200,"bodyLength":0}'))
    .ToBe(True);
  Expect<Boolean>(DecodeRaises('not json' + #10)).ToBe(True);
  Expect<Boolean>(DecodeRaises('[1]' + #10)).ToBe(True);
  Expect<Boolean>(DecodeRaises('{"status":200,"bodyLength":0}' + #10))
    .ToBe(True);
  Expect<Boolean>(DecodeRaises('{"ok":true,"bodyLength":0}' + #10))
    .ToBe(True);
  Expect<Boolean>(DecodeRaises('{"ok":true,"status":200}' + #10)).ToBe(True);
  Expect<Boolean>(DecodeRaises(
    '{"ok":true,"status":200,"bodyLength":3}' + #10 + 'ab')).ToBe(True);
  Expect<Boolean>(DecodeRaises(
    '{"ok":true,"status":200,"bodyLength":1}' + #10 + 'ab')).ToBe(True);
  Expect<Boolean>(DecodeRaises(
    '{"ok":true,"status":"200","bodyLength":0}' + #10)).ToBe(True);
  Expect<Boolean>(DecodeRaises(
    '{"ok":true,"status":200,"headers":[["a"]],"bodyLength":0}' + #10))
    .ToBe(True);
  Expect<Boolean>(DecodeRaises(
    '{"ok":true,"status":200,"headers":[["a",1]],"bodyLength":0}' + #10))
    .ToBe(True);
  Expect<Boolean>(DecodeRaises(
    '{"ok":true,"status":200,"headers":{},"bodyLength":0}' + #10))
    .ToBe(True);
  Expect<Boolean>(DecodeRaises('{"ok":false}' + #10)).ToBe(True);
  Expect<Boolean>(DecodeRaises('{"ok":false,"error":"x"}' + #10 + 'body'))
    .ToBe(True);
end;

procedure TFetchDeviceProtocolTests.TestFinalURLIsHeldToTheCapability;
var
  Capabilities: TGocciaCapabilities;
  Scope, Reason: string;
begin
  Capabilities := TGocciaCapabilities.None.Allow(gcNet, 'jokes.example');
  Expect<Boolean>(FetchDeviceFinalURLRefused(Capabilities,
    'https://jokes.example/', 'https://jokes.example/final', Scope,
    Reason)).ToBe(False);
  Expect<Boolean>(FetchDeviceFinalURLRefused(Capabilities,
    'https://jokes.example/', '', Scope, Reason)).ToBe(False);
  Expect<Boolean>(FetchDeviceFinalURLRefused(Capabilities,
    'https://jokes.example/', 'https://elsewhere.example:8443/x', Scope,
    Reason)).ToBe(True);
  Expect<string>(Scope).ToBe('elsewhere.example:8443');
  Expect<Boolean>(Reason <> '').ToBe(True);
  Expect<Boolean>(FetchDeviceFinalURLRefused(Capabilities,
    'https://jokes.example/', 'http://[::1]/', Scope, Reason)).ToBe(True);
  Expect<string>(Scope).ToBe('[::1]');
end;

procedure TFetchDeviceProtocolTests.TestFinalURLRefusesDisallowedRedirectMethod;
var
  Capabilities: TGocciaCapabilities;
  Scope, Reason: string;
begin
  Capabilities := TGocciaCapabilities.None
    .Allow(gcNet, 'GET a.example')
    .Allow(gcNet, 'POST b.example');
  Expect<Boolean>(FetchDeviceFinalURLRefused(Capabilities,
    'https://a.example/', 'https://b.example/target', Scope, Reason,
    'GET', True)).ToBe(True);
  Expect<string>(Scope).ToBe('GET b.example');
  Expect<Boolean>(Reason <> '').ToBe(True);
end;

procedure TFetchDeviceProtocolTests.
  TestFinalURLJudgesRedirectedPostConservativelyWithoutFinalMethod;
var
  Capabilities: TGocciaCapabilities;
  Scope, Reason: string;
begin
  { Without finalMethod, a redirected POST could have arrived as POST or GET. }
  Capabilities := TGocciaCapabilities.None
    .Allow(gcNet, 'POST a.example')
    .Allow(gcNet, 'GET b.example');
  Expect<Boolean>(FetchDeviceFinalURLRefused(Capabilities,
    'https://a.example/', 'https://b.example/done', Scope, Reason,
    'POST', True)).ToBe(True);
  Expect<string>(Scope).ToBe('POST b.example');

  { Even without ARedirected and with identical URL, a POST answer lacking
    finalMethod (e.g. browser XHR after a same-URL 303) requires GET too. }
  Expect<Boolean>(FetchDeviceFinalURLRefused(Capabilities,
    'https://a.example/form', 'https://a.example/form', Scope, Reason,
    'POST', False)).ToBe(True);
  Expect<string>(Scope).ToBe('GET a.example');

  { When a host reports finalMethod=POST on the same URL, POST-only suffices. }
  Expect<Boolean>(FetchDeviceFinalURLRefused(Capabilities,
    'https://a.example/form', 'https://a.example/form', Scope, Reason,
    'POST', False, 'POST')).ToBe(False);

  { The same for every method a 303 changes. }
  Expect<Boolean>(FetchDeviceFinalURLRefused(
    TGocciaCapabilities.None.Allow(gcNet, 'PUT a.example'),
    'https://a.example/form', 'https://a.example/form', Scope, Reason,
    'PUT', False)).ToBe(True);
  Expect<string>(Scope).ToBe('GET a.example');
  Expect<Boolean>(FetchDeviceFinalURLRefused(
    TGocciaCapabilities.None.Allow(gcNet, 'GET+DELETE a.example'),
    'https://a.example/form', 'https://a.example/form', Scope, Reason,
    'DELETE', False)).ToBe(False);

  { Allowing both POST and GET on the final target accepts the redirected POST. }
  Capabilities := Capabilities.Allow(gcNet, 'POST b.example');
  Expect<Boolean>(FetchDeviceFinalURLRefused(Capabilities,
    'https://a.example/', 'https://b.example/done', Scope, Reason,
    'POST', True)).ToBe(False);
end;

procedure TFetchDeviceProtocolTests.TestFinalURLHonorsReportedFinalMethod;
var
  Capabilities: TGocciaCapabilities;
  Scope, Reason: string;
begin
  Capabilities := TGocciaCapabilities.None
    .Allow(gcNet, 'POST a.example')
    .Allow(gcNet, 'GET b.example');
  Expect<Boolean>(FetchDeviceFinalURLRefused(Capabilities,
    'https://a.example/', 'https://b.example/done', Scope, Reason,
    'POST', True, 'GET')).ToBe(False);
  Expect<Boolean>(FetchDeviceFinalURLRefused(Capabilities,
    'https://a.example/', 'https://b.example/done', Scope, Reason,
    'POST', True, 'POST')).ToBe(True);
  Expect<string>(Scope).ToBe('POST b.example');
end;

procedure TFetchDeviceProtocolTests.TestDestinationIsAllowedByURLMethodAndAddress;
var
  Capabilities: TGocciaCapabilities;

  procedure Check(const AURL, AMethod, AAddress: string;
    const AAllowed: Boolean);
  begin
    Expect<Boolean>(FetchDeviceDestinationAllowed(Capabilities, AURL, AMethod,
      AAddress)).ToBe(AAllowed);
  end;

begin
  Capabilities := TGocciaCapabilities.None
    .Allow(gcNet, 'a.example')
    .Allow(gcNet, 'POST b.example')
    .Allow(gcNet, '10.1.0.0/16')
    .Deny(gcNet, '8.8.4.0/24');
  Check('https://a.example/x', 'GET', '', True);
  Check('https://a.example/x', 'get', '8.8.8.8', True);
  Check('https://A.example' + WideChar($FF0E) + '/x', 'GET', '', True);
  Check('https://c.example/', 'GET', '', False);
  { the method }
  Check('https://b.example/', 'POST', '', True);
  Check('https://b.example/', 'GET', '', False);
  Check('https://b.example/', 'GET', '8.8.8.8', False);
  Check('https://a.example/', '', '', False);
  Check('https://a.example/', 'TRACE', '', False);
  Check('https://a.example/', 'PATCH', '', True);
  Check('https://a.example/', 'patch', '', False);
  { the address }
  Check('https://a.example/', 'GET', '10.0.0.1', False);
  Check('https://a.example/', 'GET', '10.1.0.1', True);
  Check('https://a.example/', 'GET', '::1', False);
  Check('https://a.example/', 'GET', '::ffff:127.0.0.1', False);
  Check('https://a.example/', 'GET', '8.8.4.4', False);
  Check('https://a.example/', 'GET', 'a.example', False);
  Check('http://10.1.0.1/', 'GET', '', True);
  Check('http://10.0.0.1/', 'GET', '', False);
  { an address has no other }
  Check('http://10.1.0.1/', 'GET', '10.1.0.1', True);
  Check('http://10.1.0.1/', 'GET', '::ffff:10.1.0.1', True);
  Check('http://10.1.0.1/', 'GET', '10.1.0.2', False);
  Check('http://10.1.0.1/', 'GET', '8.8.8.8', False);
  { no request goes there }
  Check('https://a.example:$1F90/', 'GET', '', False);
  Check('https://a.example:8080/', 'GET', '', True);
  Check('https://a|b.example/', 'GET', '', False);
  Check('https://user@a.example/', 'GET', '', False);
  { the backslash ends the host, as in fetch() }
  Check('https://a.example\@c.example/', 'GET', '', True);
  Check('https://c.example\@a.example/', 'GET', '', False);
  Check('ftp://a.example/', 'GET', '', False);
  Check('/x', 'GET', '', False);
  Check('', 'GET', '', False);
  { a name that only the private scope allows }
  Capabilities := TGocciaCapabilities.None.Allow(gcNet, 'private');
  Check('http://intranet/', 'GET', '', False);
  Check('http://intranet/', 'GET', '10.0.0.1', False);
  Check('http://10.0.0.1/', 'GET', '10.0.0.1', True);
end;

procedure TFetchDeviceProtocolTests.TestDecodeParsesAndValidatesFinalMethod;
var
  Answer: TGocciaFetchDeviceAnswer;
  Method: string;
begin
  Answer := DecodeFetchDeviceAnswer(Bytes(
    '{"ok":true,"status":200,"statusText":"OK","url":"https://b.example/",' +
    '"redirected":true,"finalMethod":"GET","headers":[],"bodyLength":0}' + #10));
  Expect<string>(Answer.FinalMethod).ToBe('GET');
  for Method in ['PUT', 'PATCH', 'DELETE'] do
  begin
    Answer := DecodeFetchDeviceAnswer(Bytes(
      '{"ok":true,"status":200,"finalMethod":"' + Method + '","headers":[],' +
      '"bodyLength":0}' + #10));
    Expect<string>(Answer.FinalMethod).ToBe(Method);
  end;
  Expect<Boolean>(DecodeRaises(
    '{"ok":true,"status":200,"finalMethod":"OPTIONS","headers":[],"bodyLength":0}' +
    #10)).ToBe(True);
  Expect<Boolean>(DecodeRaises(
    '{"ok":true,"status":200,"finalMethod":123,"headers":[],"bodyLength":0}' +
    #10)).ToBe(True);
end;

procedure TFetchDeviceProtocolTests.TestPrivateOnlyNameIsRefused;
var
  Capabilities: TGocciaCapabilities;
  Scope, Reason: string;
begin
  Capabilities := TGocciaCapabilities.None.Allow(gcNet, 'private');
  { the name check alone allows it, provisionally }
  Expect<Boolean>(Capabilities.AllowsNetHost('localhost', 8080)).ToBe(True);
  Expect<Boolean>(FetchDeviceDestinationRefused(Capabilities,
    'http://localhost:8080/', Scope, Reason)).ToBe(True);
  Expect<string>(Scope).ToBe('localhost:8080');
  Expect<Boolean>(Reason <> '').ToBe(True);
  { an address literal is its own address: private allows it }
  Expect<Boolean>(FetchDeviceDestinationRefused(Capabilities,
    'http://127.0.0.1:8080/', Scope, Reason)).ToBe(False);
  { a host allow is not refused here; a host that resolves the name checks
    its address }
  Expect<Boolean>(FetchDeviceDestinationRefused(
    TGocciaCapabilities.None.Allow(gcNet, 'localhost'),
    'http://localhost:8080/', Scope, Reason)).ToBe(False);
end;

procedure TFetchDeviceProtocolTests.TestRequestCarriesTheNetRules;
var
  Text: string;
begin
  Text := Self.Text(EncodeFetchDeviceRequest('GET', 'https://jokes.example/',
    nil, hrmFollow, 0, 1024, TGocciaCapabilities.None
    .Allow(gcNet, 'Jokes.Example').Allow(gcNet, 'private')
    .Deny(gcNet, '10.0.0.0/8')));
  Expect<Boolean>(Pos('"net":[{"allowAll":false,' +
    '"allow":["jokes.example","private"],"denyAll":false,' +
    '"deny":["10.0.0.0/8"]}]}', Text) > 0).ToBe(True);
end;

{ The limits are variables, as the transport's is: the sum has to hold at run
  time on a 32-bit processor too. }
procedure TFetchDeviceProtocolTests.TestAnswerLimitHoldsALineAndABody;
const
  LINE = FETCH_DEVICE_MAX_HEAD_BYTES + 1;
  DEFAULT_LIMIT = 8 * 1024 * 1024;
var
  MaxResponseBytes: Integer;
begin
  MaxResponseBytes := 0;
  Expect<Integer>(FetchDeviceAnswerLimit(MaxResponseBytes)).ToBe(LINE);
  MaxResponseBytes := DEFAULT_LIMIT;
  Expect<Integer>(FetchDeviceAnswerLimit(MaxResponseBytes))
    .ToBe(DEFAULT_LIMIT + LINE);
  MaxResponseBytes := FETCH_DEVICE_MAX_ANSWER_BYTES - LINE;
  Expect<Integer>(FetchDeviceAnswerLimit(MaxResponseBytes))
    .ToBe(FETCH_DEVICE_MAX_ANSWER_BYTES);
  Inc(MaxResponseBytes);
  Expect<Integer>(FetchDeviceAnswerLimit(MaxResponseBytes))
    .ToBe(FETCH_DEVICE_MAX_ANSWER_BYTES);
  MaxResponseBytes := High(Integer);
  Expect<Integer>(FetchDeviceAnswerLimit(MaxResponseBytes))
    .ToBe(FETCH_DEVICE_MAX_ANSWER_BYTES);
end;

begin
  TestRunnerProgram.AddSuite(TFetchDeviceProtocolTests.Create('Fetch device protocol'));
  TestRunnerProgram.Run;
  ExitCode := TestResultToExitCode;
end.
