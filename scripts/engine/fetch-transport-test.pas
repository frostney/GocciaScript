program FetchTransportTest;

{ An embedder's fetch transport (ADR 0146, Goccia.FetchTransport, TGocciaEngine.FetchTransport): the request it
  receives after fetch()'s own checks, and its audit trail; an answer given inside Fetch and one given later from
  another thread, settled at the pump, after the script's microtasks; Fail with and without a denied scope; the
  response rules; the first answer winning; an abort and a failed run cancelling the responder, also after an answer
  was taken; a raising transport; the requests fetch() or the client refuses before the transport; the 16-request
  cap and the order requests reach the transport; a pooled thread's next engine going to the network; a sandbox
  child with no transport unless its host gives it one; and FetchOverNetwork forwarding to the network with the
  redirect mode and the hop checks, reporting its hops, with connections a host keeps and a cancel; and a module the
  host loads before the entry (globals, a manifest, a host environment) awaiting a request. Builds against the runner
  target (the sandbox host); takes the fetch test server's base URL (scripts/fetch_test_server.py); prints "Fetch
  transport: passed". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes, SysUtils, Goccia.HTTP, HTTPClient.Cancellation, HTTPClient.Connections, HTTPClient.Types,
  Goccia.CapabilityAudit,
  Goccia.Capabilities,
  Goccia.Sandbox.Host,
  Goccia.Core,
  Goccia.HostAPI,
  Goccia.Sandbox,
  Goccia.Sandbox.Context,
  Goccia.Embed,
  Goccia.VM,
  Goccia.Fetch,
  Goccia.FetchTransport;

type
  TMode = (mRespond, mRespondHold, mFail, mHold, mLater, mRaise, mRespondRaise, mTwice, mForward);

  TTestTransport = class(TInterfacedObject, IGocciaFetchTransport)
  public
    Mode: TMode;
    Calls: Integer;
    Last: TGocciaFetchTransportRequest;
    Answer: THTTPResponse;
    FailMessage, FailScope: string;
    Held: array of IGocciaFetchResponder;
    { the requests' URLs in the order they reached the transport }
    URLs: array of string;
    Threads: TList;
    { mForward: "<path> <status>;" for each hop FetchOverNetwork reported }
    Hops: string;
    { mForward: what FetchOverNetwork is given besides }
    Connections: THTTPConnections;
    Cancellation: TNetworkCancellation;
    { mForward: the request's time, when not 0 }
    TimeoutMilliseconds: Integer;
    { mTwice: what the first and the second answer returned }
    FirstTaken, SecondTaken: Boolean;
    constructor Create(AMode: TMode);
    destructor Destroy; override;
    procedure Fetch(const ARequest: TGocciaFetchTransportRequest; const AResponder: IGocciaFetchResponder);
    procedure WaitThreads;
  end;

  { answers a held responder from another thread, after a pause }
  TAnswerThread = class(TThread)
  public
    Responder: IGocciaFetchResponder;
    Answer: THTTPResponse;
    procedure Execute; override;
  end;

  { forwards a request to the network, as a recording transport does }
  TForwardThread = class(TThread)
  public
    Request: TGocciaFetchTransportRequest;
    Responder: IGocciaFetchResponder;
    Transport: TTestTransport;
    procedure Execute; override;
    procedure AddHop(const AExchange: THTTPExchange);
  end;

  TSink = class
  public
    Lines, AuditLines: TStringList;
    constructor Create;
    destructor Destroy; override;
    procedure Console(const AMethod, ALine: UnicodeString);
    { the run's net decisions, "<kind> <decision>" }
    procedure Audit(const AEvent: TGocciaCapabilityAuditEvent);
  end;

  { gives the root engine of a sandbox run the transport, and its children too when Children }
  TSandboxFixture = class
  public
    Transport: IGocciaFetchTransport;
    Children: Boolean;
    procedure Configure(const ARun: TGocciaSandboxRun);
  end;

var
  BaseURL: string;
  { the last run's net audit events, comma-separated }
  LastAudit: string;
  { the calls the current engine's transport received, which the script reads as transportCalls() }
  TransportCalls: Integer;

function TransportCallsNative(AArgs: PValue; AArgc: Integer; var AValue: TValue): Boolean;
begin
  AValue := MkInt(TransportCalls);
  Result := True;
end;

{ sleepMs(n): the script's thread blocked for n milliseconds, running nothing }
function SleepNative(AArgs: PValue; AArgc: Integer; var AValue: TValue): Boolean;
begin
  if AArgc >= 1 then Sleep(Trunc(NumOf(AArgs[1])));
  AValue := VUndefined;
  Result := True;
end;

procedure Check(ACondition: Boolean; const AMessage: string);
begin
  if not ACondition then raise Exception.Create(AMessage);
end;

function Header(const AName, AValue: string): THTTPHeader;
begin
  Result.Name := AName;
  Result.Value := AValue;
end;

function Response(AStatus: Integer; const AText: string; const AHeaders: array of THTTPHeader;
  const ABody, AFinalURL: string): THTTPResponse;
var I: Integer;
begin
  Result := Default(THTTPResponse);
  Result.StatusCode := AStatus;
  Result.StatusText := AText;
  SetLength(Result.Headers, Length(AHeaders));
  for I := 0 to High(AHeaders) do Result.Headers[I] := AHeaders[I];
  Result.Body := TEncoding.UTF8.GetBytes(ABody);
  Result.FinalURL := AFinalURL;
end;

constructor TTestTransport.Create(AMode: TMode);
begin
  inherited Create;
  Mode := AMode;
  Threads := TList.Create;
end;

destructor TTestTransport.Destroy;
begin
  WaitThreads;
  Threads.Free;
  inherited Destroy;
end;

procedure TTestTransport.WaitThreads;
var I: Integer;
begin
  for I := 0 to Threads.Count - 1 do
  begin
    TThread(Threads[I]).WaitFor;
    TThread(Threads[I]).Free;
  end;
  Threads.Clear;
end;

procedure TTestTransport.Fetch(const ARequest: TGocciaFetchTransportRequest; const AResponder: IGocciaFetchResponder);
var A: TAnswerThread; F: TForwardThread;
begin
  Inc(Calls);
  TransportCalls := Calls;
  Last := ARequest;
  SetLength(URLs, Length(URLs) + 1);
  URLs[High(URLs)] := ARequest.URL;
  case Mode of
    mRespond: AResponder.Respond(Answer);
    mRespondHold:
      begin
        AResponder.Respond(Answer);
        SetLength(Held, Length(Held) + 1);
        Held[High(Held)] := AResponder;
      end;
    mFail: AResponder.Fail(FailMessage, FailScope);
    mHold:
      begin
        SetLength(Held, Length(Held) + 1);
        Held[High(Held)] := AResponder;
      end;
    mLater:
      begin
        A := TAnswerThread.Create(True);
        A.Responder := AResponder;
        A.Answer := Answer;
        Threads.Add(A);
        A.Start;
      end;
    mRaise: raise Exception.Create('the transport broke');
    mRespondRaise:
      begin
        AResponder.Respond(Answer);
        SetLength(Held, Length(Held) + 1);
        Held[High(Held)] := AResponder;
        raise Exception.Create('the transport broke after answering');
      end;
    mTwice:
      begin
        FirstTaken := AResponder.Respond(Answer);
        SecondTaken := AResponder.Fail('a second answer');
      end;
    mForward:
      begin
        F := TForwardThread.Create(True);
        F.Request := ARequest;
        if TimeoutMilliseconds > 0 then F.Request.TimeoutMilliseconds := TimeoutMilliseconds;
        F.Responder := AResponder;
        F.Transport := Self;
        Threads.Add(F);
        F.Start;
      end;
  end;
end;

procedure TAnswerThread.Execute;
begin
  Sleep(50);
  Responder.Respond(Answer);
  Responder := nil;
end;

procedure TForwardThread.Execute;
begin
  FetchOverNetwork(Request, Responder, AddHop, Transport.Connections, Transport.Cancellation);
  Responder := nil;
end;

procedure TForwardThread.AddHop(const AExchange: THTTPExchange);
begin
  Transport.Hops := Transport.Hops + StringReplace(AExchange.URL, BaseURL, '', []) + ' ' +
    IntToStr(AExchange.StatusCode) + ';';
end;

constructor TSink.Create;
begin
  inherited Create;
  Lines := TStringList.Create;
  AuditLines := TStringList.Create;
end;

destructor TSink.Destroy;
begin
  Lines.Free;
  AuditLines.Free;
  inherited Destroy;
end;

procedure TSink.Audit(const AEvent: TGocciaCapabilityAuditEvent);
var Kind: string;
begin
  Kind := CapabilityKindName(AEvent.Kind);
  if Copy(Kind, 1, 4) = 'net.' then AuditLines.Add(Kind + ' ' + CapabilityDecisionName(AEvent.Decision));
end;

procedure TSandboxFixture.Configure(const ARun: TGocciaSandboxRun);
begin
  if (ARun.Parent = nil) or Children then ARun.Engine.FetchTransport := Transport;
end;

procedure TSink.Console(const AMethod, ALine: UnicodeString);
begin
  Lines.Add(ALine);
end;

{ runs ABody, an async function body, on an engine with ATransport, the net capability for example.test and the
  server's host; its console lines, the last of them what the body returned (as JSON) or what it threw }
function RunWith(const ATransport: IGocciaFetchTransport; const ABody: string; AMaxBytes: Integer = 0;
  ATimeoutMs: Int64 = 0; AAllowAll: Boolean = False): string;
var Engine: TGocciaEngine; Sink: TSink; R: TGocciaRunResult; Err: UnicodeString; I: Integer;
begin
  Sink := TSink.Create;
  Engine := TGocciaEngine.Create;
  try
    if AAllowAll then Engine.Capabilities := TGocciaCapabilities.None.Allow(gcNet)
    else Engine.Capabilities := TGocciaCapabilities.None.Allow(gcNet, 'example.test').Allow(gcNet, '127.0.0.1');
    Engine.AuditSink := Sink.Audit;
    Engine.FetchTransport := ATransport;
    Engine.FetchMaxResponseBytes := AMaxBytes;
    Engine.TimeoutMs := ATimeoutMs;
    Engine.OnConsole := Sink.Console;
    Check(Engine.PrepareHost(Err), 'host setup: ' + Err);
    DefineNative(GlobalObj, 'transportCalls', @TransportCallsNative, 0);
    DefineNative(GlobalObj, 'sleepMs', @SleepNative, 1);
    R := Engine.Run('/transport.js', 'globalThis.base = ' + '"' + BaseURL + '";' +
      '(async () => { try { const v = await (async () => {' + ABody + '})(); console.log(JSON.stringify(v)); }' +
      ' catch (e) { console.log("threw " + e.name + ": " + e.message); } })();');
    Check(R.Ok, 'the run failed: ' + R.ErrorMessage);
    Check(Sink.Lines.Count > 0, 'the run printed nothing');
    Result := Sink.Lines[Sink.Lines.Count - 1];
    LastAudit := '';
    for I := 0 to Sink.AuditLines.Count - 1 do
    begin
      if I > 0 then LastAudit := LastAudit + ',';
      LastAudit := LastAudit + Sink.AuditLines[I];
    end;
  finally
    Engine.Free;
    Sink.Free;
  end;
end;

function HeaderText(const AHeaders: THTTPHeaders): string;
var I: Integer;
begin
  Result := '';
  for I := 0 to High(AHeaders) do Result := Result + '[' + AHeaders[I].Name + '=' + AHeaders[I].Value + ']';
end;

procedure Expect(const AActual, AExpected, ALabel: string);
begin
  Check(AActual = AExpected, ALabel + ': expected ' + AExpected + ', got ' + AActual);
end;

{ the request the transport receives, the answer the script reads, and the order: never inside fetch() }
procedure CheckRequestAndAnswer;
var T: TTestTransport; Ref: IGocciaFetchTransport; Out_: string;
begin
  T := TTestTransport.Create(mRespond);
  Ref := T;
  T.Answer := Response(201, 'Made Here', [Header('X-Kind', '  plain'#9), Header('Set', 'a')], 'hello', '');
  Out_ := RunWith(Ref,
    'let settled = false;' +
    'const p = fetch("http://EXAMPLE.test/a/b/../c#frag", { headers: { "X-One": "1", "x-two": "2" } })' +
    '  .then((r) => { settled = true; return r; });' +
    { a fetch settled inside the call would have run its reaction within these turns }
    'for (const _ of [1, 2, 3, 4, 5, 6]) await null;' +
    'const early = settled;' +
    'const r = await p;' +
    'return [early, r.status, r.statusText, r.headers.get("x-kind"), await r.text(), r.url, r.redirected];');
  Expect(Out_, '[false,201,"Made Here","plain","hello","http://example.test/a/c",false]',
    'an answer inside Fetch, settled after the script''s microtasks');
  Expect(LastAudit, 'net.fetch allow,net.dispatch allow', 'a transport request''s audit trail');
  Check(T.Calls = 1, 'the transport should be called once');
  Expect(T.Last.Method, 'GET', 'the method');
  Expect(T.Last.URL, 'http://example.test/a/c', 'the request URL');
  Check((Length(T.Last.Headers) = 2) and (T.Last.Headers[0].Name = 'x-one') and (T.Last.Headers[0].Value = '1') and
    (T.Last.Headers[1].Name = 'x-two') and (T.Last.Headers[1].Value = '2'),
    'the request headers in order: ' + HeaderText(T.Last.Headers));
  Check(Length(T.Last.Body) = 0, 'no request body');
  Check(T.Last.Redirect = hrmFollow, 'redirect follow by default');
  Check(T.Last.TimeoutMilliseconds = 0, 'no deadline without a timeout or a signal timeout');
  Check(T.Last.MaxResponseBytes = DEFAULT_FETCH_RESPONSE_BYTES, 'the resolved default ceiling');
  Check(T.Last.Capabilities.AllowsNetHost('example.test', 80), 'the engine''s capability set');

  { the redirect mode, a HEAD request, the run's deadline and a signal timeout, the ceiling the engine sets }
  T.Answer := Response(200, 'OK', [], 'dropped', 'http://example.test/final#x');
  Out_ := RunWith(Ref,
    'const r = await fetch("http://example.test/h", { method: "HEAD", redirect: "manual",' +
    '  signal: AbortSignal.timeout(4000) });' +
    'return [r.status, await r.text(), r.url];', 1234, 10000);
  Expect(Out_, '[200,"","http://example.test/final"]', 'a HEAD answer drops its body');
  Expect(T.Last.Method, 'HEAD', 'the HEAD method');
  Check(T.Last.Redirect = hrmManual, 'redirect manual');
  Check((T.Last.TimeoutMilliseconds > 0) and (T.Last.TimeoutMilliseconds <= 4000),
    'the signal timeout is sooner than the run''s deadline: ' + IntToStr(T.Last.TimeoutMilliseconds));
  Check(T.Last.MaxResponseBytes = 1234, 'the engine''s ceiling');
end;

{ a non-ASCII host reaches the transport in its UTS #46 ToASCII form (ADR 0221), and a final URL the transport gives
  with one, percent-encoded, reaches Response.url in that form too }
procedure CheckNonASCIIHost;
var T: TTestTransport; Ref: IGocciaFetchTransport;
begin
  T := TTestTransport.Create(mRespond);
  Ref := T;
  T.Answer := Response(200, 'OK', [], 'idn', 'http://b%C3%BCcher.example/f');
  Expect(RunWith(Ref, 'const r = await fetch("http://b\u00fccher.example/a"); return [await r.text(), r.url];',
    0, 0, True), '["idn","http://xn--bcher-kva.example/f"]', 'a non-ASCII host''s answer');
  Expect(T.Last.URL, 'http://xn--bcher-kva.example/a', 'a non-ASCII host''s request URL');
end;

{ an answer from another thread, later; one that arrives after the signal's deadline, while the script is busy,
  loses to the signal }
procedure CheckLaterAnswer;
var T: TTestTransport; Ref: IGocciaFetchTransport;
begin
  T := TTestTransport.Create(mLater);
  Ref := T;
  T.Answer := Response(200, 'OK', [], 'later', 'http://example.test/moved');
  Expect(RunWith(Ref, 'const r = await fetch("http://example.test/x"); return [await r.text(), r.url];'),
    '["later","http://example.test/moved"]', 'an answer from another thread');
  { the answer comes at 50 ms, the deadline at 20 ms, and the script holds the thread for 300 ms: both are due when
    the pump next looks }
  Expect(RunWith(Ref, 'const p = fetch("http://example.test/x", { signal: AbortSignal.timeout(20) });' +
    'sleepMs(300); try { await p; return "fulfilled"; } catch (e) { return e.name; }'),
    '"TimeoutError"', 'a due signal wins over an answer that is already in');
  T.WaitThreads;
end;

{ Fail: a TypeError, or PermissionDenied for a denied scope }
procedure CheckFail;
var T: TTestTransport; Ref: IGocciaFetchTransport;
begin
  T := TTestTransport.Create(mFail);
  Ref := T;
  T.FailMessage := 'connection refused';
  Expect(RunWith(Ref, 'await fetch("http://example.test/x");'), 'threw TypeError: connection refused',
    'a network error');
  T.FailScope := 'other.test:8080';
  Check(Pos('threw PermissionDenied', RunWith(Ref, 'await fetch("http://example.test/x");')) = 1,
    'a denied scope rejects with PermissionDenied');
  Expect(LastAudit, 'net.fetch allow,net.dispatch allow,net.fetch deny',
    'a destination the transport refused is audited as a deny');
end;

{ the rules a transport's response meets }
procedure CheckRules;
var T: TTestTransport; Ref: IGocciaFetchTransport;
  procedure Refused(const AAnswer: THTTPResponse; const AMessage, ALabel: string; AMaxBytes: Integer = 0);
  begin
    T.Answer := AAnswer;
    Expect(RunWith(Ref, 'await fetch("http://example.test/x");', AMaxBytes), 'threw TypeError: ' + AMessage, ALabel);
  end;
begin
  T := TTestTransport.Create(mRespond);
  Ref := T;
  Refused(Response(199, 'OK', [], '', ''), 'fetch transport answered an invalid status: 199', 'a status below 200');
  Refused(Response(600, 'OK', [], '', ''), 'fetch transport answered an invalid status: 600', 'a status above 599');
  Refused(Response(200, 'O'#10'K', [], '', ''), 'fetch transport answered an invalid status text', 'status text');
  Refused(Response(200, 'OK', [Header('bad name', 'v')], '', ''), 'fetch transport answered an invalid header',
    'a header name that is not a token');
  Refused(Response(200, 'OK', [Header('x', 'a'#13'b')], '', ''), 'fetch transport answered an invalid header',
    'a header value with CR');
  Refused(Response(200, 'OK', [Header('x', 'a'#$0100)], '', ''), 'fetch transport answered an invalid header',
    'a header value past U+00FF');
  Refused(Response(200, 'OK', [], '', 'ftp://example.test/x'), 'fetch transport answered an invalid URL',
    'a final URL that is not http(s)');
  Refused(Response(200, 'OK', [], '', '/relative'), 'fetch transport answered an invalid URL', 'a relative final URL');
  Refused(Response(200, 'OK', [], '', 'http://exa mple.test/'), 'fetch transport answered an invalid URL',
    'a final URL whose host the URL parser refuses');
  Refused(Response(200, 'OK', [], '', 'http://a%00.test/'), 'fetch transport answered an invalid URL',
    'a final URL whose host decodes to a forbidden code point');
  Refused(Response(200, 'OK', [], '', 'http://'#$0300'x.test/'), 'fetch transport answered an invalid URL',
    'a final URL whose host ToASCII refuses');
  Refused(Response(200, 'OK', [], '', 'http://u@example.test/'), 'fetch transport answered an invalid URL',
    'a final URL with a username');
  Refused(Response(200, 'OK', [], 'hello', ''), 'HTTP response body exceeds 4 byte limit', 'a body over the ceiling', 4);
  { a body the response does not keep is not held to the ceiling }
  T.Answer := Response(204, 'No Content', [], 'hello', '');
  Expect(RunWith(Ref, 'const r = await fetch("http://example.test/x"); return [r.status, await r.text()];', 4),
    '[204,""]', 'a null body status drops its body');
end;

{ the first answer wins }
procedure CheckFirstAnswerWins;
var T: TTestTransport; Ref: IGocciaFetchTransport;
begin
  T := TTestTransport.Create(mTwice);
  Ref := T;
  T.Answer := Response(200, 'OK', [], 'first', '');
  Expect(RunWith(Ref, 'return await (await fetch("http://example.test/x")).text();'), '"first"', 'the first answer');
  Check(T.FirstTaken and not T.SecondTaken, 'the first answer is taken and the second refused');
end;

{ a run whose script throws while its request is unanswered: the run's discard, before the engine ends, cancels it }
procedure CheckFailedRun(ATransport: TTestTransport);
var Engine: TGocciaEngine; R: TGocciaRunResult; Err: UnicodeString;
begin
  Engine := TGocciaEngine.Create;
  try
    Engine.Capabilities := TGocciaCapabilities.None.Allow(gcNet, 'example.test');
    Engine.FetchTransport := ATransport;
    Check(Engine.PrepareHost(Err), 'host setup: ' + Err);
    R := Engine.Run('/fail.js', 'fetch("http://example.test/x"); throw new Error("stop");');
    Check(not R.Ok, 'the run should fail');
    Check((Length(ATransport.Held) = 1) and ATransport.Held[0].IsCancelled,
      'the failed run''s discard cancels the responder while the engine lives');
  finally
    Engine.Free;
  end;
end;

{ an abort cancels the responder, also after an answer was taken but not settled; a failed run cancels what it
  left; a raising transport fails its request }
procedure CheckCancel;
var T: TTestTransport; Ref: IGocciaFetchTransport; Out_: string;
begin
  T := TTestTransport.Create(mHold);
  Ref := T;
  Out_ := RunWith(Ref,
    'const c = new AbortController(); const p = fetch("http://example.test/x", { signal: c.signal });' +
    'c.abort(); try { await p; return "settled"; } catch (e) { return e.name; }');
  Expect(Out_, '"AbortError"', 'an abort rejects');
  Check((Length(T.Held) = 1) and T.Held[0].IsCancelled, 'an abort cancels the responder');
  Check(not T.Held[0].Respond(Response(200, 'OK', [], '', '')), 'a cancelled request refuses an answer');

  { a transport that raises, after answering or without an answer }
  T.Mode := mRespondRaise;
  T.Held := nil;
  T.Answer := Response(200, 'OK', [], 'x', '');
  Expect(RunWith(Ref, 'return await fetch("http://example.test/x").then(() => "settled", (e) => e.message);'),
    '"fetch failed: the transport broke after answering"', 'a transport that raises after answering');
  Check((Length(T.Held) = 1) and T.Held[0].IsCancelled, 'a raising transport cancels its request');

  T.Mode := mRaise;
  Expect(RunWith(Ref, 'await fetch("http://example.test/x");'), 'threw TypeError: fetch failed: the transport broke',
    'a raising transport');

  { answered inside Fetch, aborted before the pump settled it }
  T.Mode := mRespondHold;
  T.Held := nil;
  T.Answer := Response(200, 'OK', [], 'x', '');
  Out_ := RunWith(Ref,
    'const c = new AbortController(); const p = fetch("http://example.test/x", { signal: c.signal });' +
    'c.abort(); try { await p; return "settled"; } catch (e) { return e.name; }');
  Expect(Out_, '"AbortError"', 'an abort wins over an answer not yet settled');
  Check((Length(T.Held) = 1) and T.Held[0].IsCancelled, 'an answer the script never saw is cancelled');
  { one the script saw is not }
  T.Held := nil;
  Expect(RunWith(Ref, 'return await (await fetch("http://example.test/x")).text();'), '"x"', 'a settled answer');
  Check((Length(T.Held) = 1) and not T.Held[0].IsCancelled, 'a settled request is not cancelled');

  { a run that fails discards its request: the responder is cancelled and refuses a late answer }
  T.Mode := mHold;
  T.Held := nil;
  CheckFailedRun(T);
  Check((Length(T.Held) = 1) and T.Held[0].IsCancelled, 'a failed run cancels the responder');
  Check(not T.Held[0].Fail('late'), 'an answer after the run discarded its request is refused');
  T.Held := nil;
end;

{ a data: URL's response comes in a fetch task the event loop runs before it waits on a request in flight (#2652):
  a held request does not hold it up }
procedure CheckDataURLWhileHeld;
var T: TTestTransport; Ref: IGocciaFetchTransport;
begin
  T := TTestTransport.Create(mHold);
  Ref := T;
  Expect(RunWith(Ref,
    'const c = new AbortController();' +
    'const held = fetch("http://example.test/x", { signal: c.signal }).then(() => "settled", (e) => e.name);' +
    'const text = await (await fetch("data:,a")).text();' +
    'const heldThen = transportCalls(); c.abort(); return [text, heldThen, await held];'),
    '["a",1,"AbortError"]', 'a data: URL answered while a request is held');
  Check((Length(T.Held) = 1) and T.Held[0].IsCancelled, 'the held request was cancelled by its abort');
  T.Held := nil;
end;

{ what fetch() or the built-in client refuses never reaches the transport }
procedure CheckRefusedFirst;
const
  BAD_HOSTS: array[0..4] of string = ('http://example.com%00.evil.test/', 'http://a%2Fb.evil.test/',
    'http://a%25.evil.test/', 'http://1.2.3.4.5/', 'http://\u0300x.evil.test/');
var T: TTestTransport; Ref: IGocciaFetchTransport; Out_, URL: string;
begin
  T := TTestTransport.Create(mRespond);
  Ref := T;
  Check(Pos('threw TypeError: Invalid fetch URL', RunWith(Ref, 'await fetch("http://");')) = 1, 'an invalid URL');
  Expect(LastAudit, 'net.fetch deny', 'the audit trail of an invalid URL');
  { new URL() refuses these hosts too: nothing is allowed or dispatched, with every host granted }
  for URL in BAD_HOSTS do
  begin
    Out_ := RunWith(Ref, 'await fetch("' + URL + '");', 0, 0, True);
    Check(Pos('threw TypeError: Invalid fetch URL', Out_) = 1, URL + ' is an invalid URL: ' + Out_);
    Expect(LastAudit, 'net.fetch deny', URL + ' is audited as a refusal');
  end;
  Out_ := RunWith(Ref, 'await fetch("http://other.test/x");');
  Check(Pos('threw PermissionDenied', Out_) = 1, 'a host the capability does not allow: ' + Out_);
  Expect(LastAudit, 'net.fetch deny', 'a refused host''s audit trail');
  Check(Pos('threw TypeError', RunWith(Ref, 'await fetch("http://example.test/x", { method: "OPTIONS" });')) = 1,
    'an unsupported method');
  Check(Pos('threw TypeError', RunWith(Ref, 'await fetch("http://example.test/x", { method: "GET", body: "x" });')) = 1,
    'a GET request with a body');
  Expect(RunWith(Ref, 'const c = new AbortController(); c.abort();' +
    'try { await fetch("http://example.test/x", { signal: c.signal }); } catch (e) { return e.name; }'),
    '"AbortError"', 'a signal aborted before the call');
  Check(Pos('threw TypeError', RunWith(Ref, 'await fetch("ftp://example.test/x");')) = 1,
    'an unsupported scheme is the client''s TypeError');
  Out_ := RunWith(Ref, 'await fetch("http://[2606:4700::1%25eth0]:8080/");', 0, 0, True);
  { the URL Standard refuses a zone identifier in an IPv6 literal }
  Check(Pos('threw TypeError: Invalid fetch URL', Out_) = 1,
    'a scoped IPv6 literal is an invalid URL: ' + Out_);
  Out_ := RunWith(Ref, 'await fetch("http://example.test/x", { headers: { "x-a": "a\u0001b" } });');
  Check(Pos('threw TypeError', Out_) = 1, 'a header value with a control character is the client''s refusal: ' + Out_);
  Check(T.Calls = 0, 'the transport never sees a refused request');
end;

{ the thread's cap: 16 requests reach the transport at once, the rest as slots free, in order }
procedure CheckCap;
var T: TTestTransport; Ref: IGocciaFetchTransport; I: Integer;
begin
  T := TTestTransport.Create(mRespond);
  Ref := T;
  T.Answer := Response(200, 'OK', [], 'ok', '');
  Expect(RunWith(Ref,
    'const ps = Array.from({ length: 20 }, (_, i) => fetch("http://example.test/n" + i));' +
    'const started = transportCalls();' +
    'const rs = await Promise.all(ps); return [started, rs.map((r) => r.url.slice(-3)).join(",")];'),
    '[16,"/n0,/n1,/n2,/n3,/n4,/n5,/n6,/n7,/n8,/n9,n10,n11,n12,n13,n14,n15,n16,n17,n18,n19"]',
    'twenty requests: sixteen at once, the rest as slots free');
  Check(T.Calls = 20, 'every request reached the transport');
  for I := 0 to 19 do
    Expect(T.URLs[I], 'http://example.test/n' + IntToStr(I), 'request ' + IntToStr(I) + ' reached it in order');
end;

{ a request cancelled while it waits for a slot never reaches the transport }
procedure CheckQueuedCancel;
var T: TTestTransport; Ref: IGocciaFetchTransport;
begin
  T := TTestTransport.Create(mHold);
  Ref := T;
  Expect(RunWith(Ref,
    'const c = new AbortController(); const last = new AbortController();' +
    'const held = Array.from({ length: 16 }, (_, i) =>' +
    '  fetch("http://example.test/h" + i, { signal: c.signal }).catch((e) => e.name));' +
    'const queued = fetch("http://example.test/queued", { signal: last.signal }).catch((e) => e.name);' +
    'const started = transportCalls();' +
    'last.abort(); c.abort();' +
    'return [started, await queued, (await Promise.all(held)).length, transportCalls()];'),
    '[16,"AbortError",16,16]', 'a request aborted while it waits');
  Check(T.URLs[High(T.URLs)] <> 'http://example.test/queued', 'the aborted waiting request never reached it');
  T.Held := nil;
end;

{ a pooled thread's next engine without a transport goes to the network }
procedure CheckNextEngine;
var T: TTestTransport; Ref: IGocciaFetchTransport;
begin
  T := TTestTransport.Create(mRespond);
  Ref := T;
  T.Answer := Response(200, 'OK', [], 'from the transport', '');
  Expect(RunWith(Ref, 'return await (await fetch(base + "/text")).text();'), '"from the transport"',
    'the transport answers');
  Expect(RunWith(nil, 'return await (await fetch(base + "/text")).text();'), '"hello world"',
    'the next engine goes to the network');
  Check(T.Calls = 1, 'the next engine does not reach the old transport');
end;

{ a sandbox child: none unless its host gives it the transport (TGocciaSandboxHost.OnConfigureEngine) }
procedure CheckSandboxChild;
var T: TTestTransport; Ref: IGocciaFetchTransport; Fixture: TSandboxFixture;
  function RunHost(AChildren: Boolean): TGocciaSandboxRunResult;
  var Host: TGocciaSandboxHost;
  begin
    Host := TGocciaSandboxHost.Create(DEFAULT_SANDBOX_BYTE_QUOTA, DEFAULT_SANDBOX_NODE_QUOTA);
    try
      Host.RootCapabilities := TGocciaCapabilities.None.Allow(gcNet, 'example.test').Allow(gcNet, '127.0.0.1');
      Host.TimeoutMilliseconds := 20000;
      Fixture.Children := AChildren;
      Host.OnConfigureEngine := Fixture.Configure;
      { without a transport the child's request goes to the network: the fetch test server's /text }
      Host.Context.Fs.WriteAllText('/child.js',
        'const r = await fetch("' + BaseURL + '/text").then((x) => x.text(), (e) => e.name); console.log(r);');
      Host.Context.Fs.WriteAllText('/main.js',
        'import { runScript } from "goccia";' +
        'console.log(await (await fetch("http://example.test/root")).text());' +
        'const child = runScript("/child.js");' +
        'console.log("child " + child.stdout.trim());');
      Result := Host.Run('/main.js');
    finally
      Host.Free;
    end;
  end;
var R: TGocciaSandboxRunResult;
begin
  T := TTestTransport.Create(mRespond);
  Ref := T;
  T.Answer := Response(200, 'OK', [], 'from the transport', '');
  Fixture := TSandboxFixture.Create;
  try
    Fixture.Transport := Ref;
    R := RunHost(False);
    Check(R.Ok, 'the sandbox run failed: ' + R.ErrorMessage);
    Check(Pos('from the transport', R.Output) = 1, 'the root engine uses the transport: ' + R.Output);
    Check(Pos('child hello world', R.Output) > 0, 'the child has no transport by default: ' + R.Output);
    Expect(T.URLs[High(T.URLs)], 'http://example.test/root', 'only the root''s request reached the transport');
    Check(T.Calls = 1, 'only the root reaches the transport');
    R := RunHost(True);
    Check(R.Ok, 'the sandbox run failed: ' + R.ErrorMessage);
    Check(Pos('child from the transport', R.Output) > 0, 'a child its host gives the transport uses it: ' + R.Output);
    Check(T.Calls = 3, 'the root and the child reach the transport');
  finally
    Fixture.Free;
  end;
end;

{ FetchOverNetwork: the network's answer, the redirect mode, and the hop checks }
procedure CheckForward;
var T: TTestTransport; Ref: IGocciaFetchTransport;
begin
  T := TTestTransport.Create(mForward);
  Ref := T;
  Expect(RunWith(Ref, 'const r = await fetch(base + "/text"); return [r.status, await r.text()];'),
    '[200,"hello world"]', 'a forwarded request');
  Expect(RunWith(Ref, 'const r = await fetch(base + "/redirect"); return [r.redirected, r.url.endsWith("/json")];'),
    '[true,true]', 'a forwarded redirect');
  Expect(T.Hops, '/text 200;/redirect 302;/json 200;', 'every hop is reported once, in order');
  Expect(RunWith(Ref, 'const r = await fetch(base + "/redirect", { redirect: "manual" }); return r.status;'),
    '302', 'a forwarded manual redirect');
  Check(Pos('threw PermissionDenied', RunWith(Ref, 'await fetch(base + "/redirect-external");')) = 1,
    'a forwarded redirect to a host the capability does not allow');
  Expect(RunWith(Ref,
    'const r = await fetch(base + "/echo", { method: "POST", headers: { "Content-Type": "application/json" }, body: "{\"k\":1}" });' +
    'const d = await r.json(); return [r.status, d.method, d.body, d.headers["content-type"]];'),
    '[200,"POST","{\"k\":1}","application/json"]', 'a forwarded POST request with body');
  Check(T.Last.Method = 'POST', 'the transport received method POST');
  Check(TEncoding.UTF8.GetString(T.Last.Body) = '{"k":1}', 'the transport received the POST body bytes');
  Expect(RunWith(Ref,
    'const seen = []; for (const method of ["PUT", "PATCH", "DELETE"]) {' +
    ' const d = await (await fetch(base + "/echo", { method, body: method })).json(); seen.push(d.method, d.body); }' +
    ' return seen;'),
    '["PUT","PUT","PATCH","PATCH","DELETE","DELETE"]', 'forwarded PUT, PATCH and DELETE requests with their bodies');
  Check(T.Last.Method = 'DELETE', 'the transport received method DELETE');
  T.TimeoutMilliseconds := 200;
  Expect(RunWith(Ref, 'await fetch(base + "/sleep/5000/late");'), 'threw TypeError: HTTP request timed out',
    'a forwarded request past its time');
  T.WaitThreads;
end;

type
  { cancels a request 100 ms after its start }
  TCancelThread = class(TThread)
  public
    Cancellation: TNetworkCancellation;
    procedure Execute; override;
  end;

procedure TCancelThread.Execute;
begin
  Sleep(100);
  Cancellation.Cancel;
end;

{ FetchOverNetwork with connections the host keeps across engines, and a cancel from another thread }
procedure CheckForwardShared;
const READ_PORT_SCRIPT = 'return await (await fetch(base + "/connection")).text();';
var T: TTestTransport; Ref: IGocciaFetchTransport; First: string; Canceller: TCancelThread;
begin
  T := TTestTransport.Create(mForward);
  Ref := T;
  T.Connections := THTTPConnectionPool.Create;
  try
    First := RunWith(Ref, READ_PORT_SCRIPT);
    Expect(RunWith(Ref, READ_PORT_SCRIPT), First, 'the next engine''s request uses the connection the first one left');
    T.Connections.Close;
    Check(RunWith(Ref, READ_PORT_SCRIPT) <> First, 'closed connections are not used again');
    T.Cancellation := TNetworkCancellation.Create;
    Canceller := TCancelThread.Create(True);
    try
      Canceller.Cancellation := T.Cancellation;
      Canceller.Start;
      Expect(RunWith(Ref, 'await fetch(base + "/sleep/5000/cancelled");'), 'threw TypeError: HTTP request cancelled',
        'a cancelled forwarded request');
      Canceller.WaitFor;
    finally
      Canceller.Free;
      T.WaitThreads;
      T.Cancellation.Release;
    end;
  finally
    T.WaitThreads;
    T.Connections.Free;
  end;
end;

type
  { host work whose pump answers the requests a transport holds, once it has waited for it a few times; Idle: the
    waits it was given no time for }
  TAnsweringWork = class(TGocciaEmbedderWork)
  public
    Transport: TTestTransport;
    Waits, Idle: Integer;
    function HasPending: Boolean; override;
    function Pump(ATimeoutMs: Cardinal): Boolean; override;
    procedure Discard; override;
    function Mark: QWord; override;
    procedure DiscardFrom(AMark: QWord); override;
  end;

  { stops an entry 200 ms after its start }
  TStopThread = class(TThread)
  public
    Handle: IGocciaAbortHandle;
    procedure Execute; override;
  end;

function TAnsweringWork.HasPending: Boolean;
begin
  Result := Length(Transport.Held) > 0;
end;

function TAnsweringWork.Pump(ATimeoutMs: Cardinal): Boolean;
var I: Integer;
begin
  Result := True;
  Inc(Waits);
  if ATimeoutMs = 0 then Inc(Idle);
  if Waits < 5 then
  begin
    Sleep(ATimeoutMs);
    Exit;
  end;
  for I := 0 to High(Transport.Held) do Transport.Held[I].Respond(Transport.Answer);
  Transport.Held := nil;
end;

procedure TAnsweringWork.Discard;
begin
end;

function TAnsweringWork.Mark: QWord;
begin
  Result := 0;
end;

procedure TAnsweringWork.DiscardFrom(AMark: QWord);
begin
end;

procedure TStopThread.Execute;
begin
  Sleep(200);
  Handle.Request;
end;

{ a host function that loads the manifest AData names during a run, and has its request answered after that: ARes is what
  the load said }
type
  TNestedLoad = class
    Engine: TGocciaEngine;
    Transport: TTestTransport;
    Path, Err: UnicodeString;
    Loaded: Boolean;
  end;

procedure LoadsNested(const AValues: IGocciaValues; AData: Pointer; const AThis: TGocciaHandle;
  const AArgs: array of TGocciaHandle; var ARes: TGocciaHandle);
var N: TNestedLoad; I: Integer;
begin
  N := TNestedLoad(AData);
  N.Loaded := N.Engine.DefineModuleManifestVirtualModules(N.Path, N.Err);
  for I := 0 to High(N.Transport.Held) do N.Transport.Held[I].Respond(N.Transport.Answer);
  N.Transport.Held := nil;
end;

{ a module the host loads before its entry awaits a request as a script does: a globals module, a manifest and a host
  environment. The time limit and a stop request end the wait, a module that awaits what nothing settles still fails
  once its request is answered, and the requests of the steps before it are not waited for (#3917) }
procedure CheckModuleLoads;
const
  ENVIRONMENT = 'export const epochNanoseconds = () => 0n, monotonicNanoseconds = () => 0n, random = () => 0.5;' +
    'const zone = await (await fetch("http://example.test/zone")).text();' +
    'export const timeZoneIdentifier = () => zone;';
  UNFINISHED = 'did not finish evaluating';
var T: TTestTransport; Ref: IGocciaFetchTransport; Engine: TGocciaEngine; Sink: TSink; R: TGocciaRunResult;
  Err, Json: UnicodeString; Path: string; HostWork: TAnsweringWork; Stopper: TStopThread; Nested: TNestedLoad;
  Loaded: Boolean; Aborted: TGocciaAbort; Handler: TGocciaHandle;

  procedure NewEngine(const ATransport: IGocciaFetchTransport);
  begin
    FreeAndNil(Engine);
    Sink.Lines.Clear;
    Err := '';
    Engine := TGocciaEngine.Create;
    Engine.Capabilities := TGocciaCapabilities.None.Allow(gcNet, 'example.test');
    Engine.FetchTransport := ATransport;
    Engine.OnConsole := Sink.Console;
    { what a wait without an end becomes, instead of a test without one }
    Engine.TimeoutMs := 20000;
  end;

  procedure WriteModule(const ASource: string);
  var Text: TStringList;
  begin
    Text := TStringList.Create;
    try
      Text.Text := ASource;
      Text.SaveToFile(Path);
    finally
      Text.Free;
    end;
  end;

  { the globals module Path loads }
  procedure Loads(const ALabel: string);
  var Loaded: Boolean;
  begin
    Loaded := Engine.InjectModuleGlobals(UnicodeString(Path), Err);
    Check(Loaded, ALabel + ': ' + string(Err));
  end;

  { the globals module Path is still evaluating when nothing is left to wait for }
  procedure StaysUnfinished(const ALabel: string);
  var Loaded: Boolean;
  begin
    Loaded := Engine.InjectModuleGlobals(UnicodeString(Path), Err);
    Check(not Loaded and (Pos(UNFINISHED, string(Err)) > 0), ALabel + ' is an error: ' + string(Err));
  end;

  { a stop request that comes while the step waits ends it: AManifest a manifest, otherwise a globals module }
  procedure IsStopped(AManifest: Boolean; const ALabel: string);
  var Stopper: TStopThread; Loaded: Boolean;
  begin
    NewEngine(Ref);
    Check(Engine.PrepareHost(Err), ALabel + ': ' + string(Err));
    Stopper := TStopThread.Create(True);
    try
      Stopper.Handle := Engine.CaptureAbortHandle;
      Stopper.Start;
      if AManifest then Loaded := Engine.DefineModuleManifestVirtualModules(UnicodeString(Path), Err)
      else Loaded := Engine.InjectModuleGlobals(UnicodeString(Path), Err);
      Stopper.WaitFor;
    finally
      Stopper.Free;
    end;
    Check(not Loaded and (Engine.SetupAborted = gaHostAbort), 'a stop request ends ' + ALabel + ': ' + string(Err));
    Check((Length(T.Held) = 1) and T.Held[0].IsCancelled, 'the request of ' + ALabel + ' is cancelled');
    T.Held := nil;
    { the handle was captured for the entry, which it stops too }
    Check(Engine.Run('/entry.js', '1;').Aborted = gaHostAbort, 'the entry after ' + ALabel + ' is stopped');
  end;

  procedure Prints(const ASource, AExpected, ALabel: string);
  begin
    R := Engine.Run('/entry.js', UnicodeString(ASource));
    Check(R.Ok, ALabel + ': the run failed: ' + R.ErrorMessage);
    Check(Sink.Lines.Count = 1, ALabel + ': one line expected: ' + Sink.Lines.Text);
    Expect(Sink.Lines[0], AExpected, ALabel);
  end;

  { the function that ASource, a file of its own by AName, evaluates to answers the engine's requests }
  procedure AnswerBy(const AName, ASource: string);
  var Handler: TGocciaHandle;
  begin
    Engine.ResultForm := grfValue;
    R := Engine.Run(UnicodeString(AName), UnicodeString(ASource));
    Check(R.Ok, AName + ': ' + R.ErrorMessage);
    Handler := R.Value;
    Engine.SetFetchFunction(Handler);
    Engine.Values.Release(Handler);
    Engine.ResultForm := grfString;
  end;

begin
  Path := IncludeTrailingPathDelimiter(ExtractFileDir(ExpandFileName(ParamStr(0)))) + 'fetching-module.mjs';
  Engine := nil;
  HostWork := nil;
  Sink := TSink.Create;
  T := TTestTransport.Create(mLater);
  Ref := T;
  try
    T.Answer := Response(200, 'OK', [], 'answered', '');
    WriteModule('export const fetched = await (await fetch("http://example.test/globals")).text();');
    NewEngine(Ref);
    Loads('a globals module that awaits a request');
    Prints('console.log(fetched);', 'answered', 'what the globals module fetched');

    { more requests than run at once }
    WriteModule('export const count = (await Promise.all(Array.from({ length: 40 }, async (_, i) =>' +
      ' (await fetch("http://example.test/" + i)).text()))).length;');
    NewEngine(Ref);
    Loads('a globals module that awaits 40 requests');
    Prints('console.log(count);', '40', 'the requests the globals module made');

    WriteModule('const text = await (await fetch("http://example.test/manifest")).text();' +
      'export default { "app:remote": { content: "export const text = " + JSON.stringify(text) } };');
    NewEngine(Ref);
    Check(Engine.DefineModuleManifestVirtualModules(UnicodeString(Path), Err), 'a manifest that awaits a request');
    Prints('import { text } from "app:remote"; console.log(text);', 'answered', 'the module the manifest made');

    T.Answer := Response(200, 'OK', [], 'Asia/Tokyo', '');
    WriteModule(ENVIRONMENT);
    NewEngine(Ref);
    Engine.HostEnvironment := UnicodeString(Path);
    Prints('console.log(Temporal.Now.timeZoneId());', 'Asia/Tokyo', 'a host environment that awaits a request');

    { what never settles is an error once nothing is in flight }
    WriteModule('console.log((await fetch("http://example.test/x")).status); await new Promise(() => {});');
    NewEngine(Ref);
    StaysUnfinished('a globals module that awaits what nothing settles');
    Expect(Trim(Sink.Lines.Text), '200', 'its request was answered first');
    T.WaitThreads;

    { the answer comes from host work, which the wait pumps }
    T.Mode := mHold;
    T.Answer := Response(200, 'OK', [], 'pumped', '');
    WriteModule('export const fetched = await (await fetch("http://example.test/globals")).text();');
    NewEngine(Ref);
    HostWork := TAnsweringWork.Create;
    HostWork.Transport := T;
    Engine.SetHostWork(HostWork);
    Loads('a request that host work answers');
    Prints('console.log(fetched);', 'pumped', 'what host work answered');
    Engine.SetHostWork(nil);

    { an async wait whose time is over is the entry's to settle, and takes no time from the pump's }
    WriteModule('Atomics.waitAsync(new Int32Array(new SharedArrayBuffer(4)), 0, 0, 1);' +
      'export const fetched = await (await fetch("http://example.test/globals")).text();');
    NewEngine(Ref);
    HostWork.Waits := 0;
    HostWork.Idle := 0;
    Engine.SetHostWork(HostWork);
    Loads('a request beside an async wait');
    Check((HostWork.Waits = 5) and (HostWork.Idle = 0), Format('the pump had %d waits, %d of them without time',
      [HostWork.Waits, HostWork.Idle]));
    Engine.SetHostWork(nil);

    { a signal's deadline }
    WriteModule('export const fetched = await fetch("http://example.test/late", { signal: AbortSignal.timeout(100) })' +
      '.catch((e) => e.name);');
    NewEngine(Ref);
    Loads('a request with a signal');
    Prints('console.log(fetched);', 'TimeoutError', 'the signal''s deadline');
    T.Held := nil;

    { a request that a step left under way is the step's: a load does not wait for it, and leaves it alone }
    WriteModule('await new Promise(() => {});');
    NewEngine(Ref);
    R := Engine.Start('/step.js', '(async () => console.log(await (await fetch("http://example.test/step")).text()))();');
    Check(R.Ok and R.HasPending, 'a step that awaits a request: ' + R.ErrorMessage);
    StaysUnfinished('a globals module beside a request that a step made');
    Check((Length(T.Held) = 1) and not T.Held[0].IsCancelled, 'the step''s request goes on');
    T.Held[0].Respond(T.Answer);
    T.Held := nil;
    while Sink.Lines.Count = 0 do
    begin
      R := Engine.RunPending(1000);
      Check(R.Ok and (R.HasPending or (Sink.Lines.Count > 0)), 'the step after the load: ' + R.ErrorMessage);
    end;
    Expect(Sink.Lines[0], 'pumped', 'what the step''s request brought');

    { a request nobody answers: the step's time limit }
    WriteModule('await fetch("http://example.test/unanswered");');
    NewEngine(Ref);
    Engine.TimeoutMs := 200;
    Check(not Engine.InjectModuleGlobals(UnicodeString(Path), Err) and (Engine.SetupAborted = gaTimeout),
      'the time limit ends the wait for a request');
    Check((Length(T.Held) = 1) and T.Held[0].IsCancelled, 'the request the time limit ended is cancelled');
    T.Held := nil;

    { and a stop request }
    IsStopped(False, 'a globals module');
    IsStopped(True, 'a manifest');
    WriteModule(ENVIRONMENT);
    NewEngine(Ref);
    Engine.HostEnvironment := UnicodeString(Path);
    Stopper := TStopThread.Create(True);
    try
      Stopper.Handle := Engine.CaptureAbortHandle;
      Stopper.Start;
      R := Engine.Run('/entry.js', '1;');
      Stopper.WaitFor;
    finally
      Stopper.Free;
    end;
    Check(R.Aborted = gaHostAbort, 'a stop request ends a host environment: ' + R.ErrorMessage);
    Check((Length(T.Held) = 1) and T.Held[0].IsCancelled, 'the request the stop ended is cancelled');
    T.Held := nil;

    { a function of the host's that answers fetch() }
    WriteModule('export const fetched = await (await fetch("http://example.test/globals")).text();');
    NewEngine(nil);
    AnswerBy('/answers.js', '(async ({ url }) => { await null; return { body: "handled " + url.slice(-7) }; })');
    Loads('a request that a function answers');
    Prints('console.log(fetched);', 'handled globals', 'what the function answered');
    WriteModule('await fetch("http://example.test/unanswered");');
    NewEngine(nil);
    AnswerBy('/never-answers.js', '(() => new Promise(() => {}))');
    StaysUnfinished('a globals module whose request a function leaves unanswered');
    WriteModule('export const fetched = await fetch("http://example.test/late", { signal: AbortSignal.timeout(100) })' +
      '.catch((e) => e.name);');
    NewEngine(nil);
    AnswerBy('/never-answers-a-signal.js', '(() => new Promise(() => {}))');
    Loads('a request with a signal that a function leaves unanswered');
    Prints('console.log(fetched);', 'TimeoutError', 'the signal''s deadline, with a function');

    { nor is a step's request, with a signal of its own, waited for in place of one that a function leaves unanswered }
    WriteModule('await fetch("http://example.test/unanswered");');
    NewEngine(Ref);
    Engine.ResultForm := grfValue;
    R := Engine.Run('/never-answers-beside-a-step.js', '(() => new Promise(() => {}))');
    Check(R.Ok, 'a function that never answers: ' + R.ErrorMessage);
    Handler := R.Value;
    Engine.ResultForm := grfString;
    R := Engine.Start('/step.js', '(async () => console.log(await (await fetch("http://example.test/step",' +
      ' { signal: AbortSignal.timeout(60000) })).text()))();');
    Check(R.Ok and R.HasPending, 'a step that awaits a request: ' + R.ErrorMessage);
    Engine.SetFetchFunction(Handler);
    Engine.Values.Release(Handler);
    StaysUnfinished('a globals module whose request is unanswered, beside a step''s');
    Check((Length(T.Held) = 1) and not T.Held[0].IsCancelled, 'the step''s request goes on beside it');
    T.Held := nil;

    { a load that a run asks for holds the run up for no request }
    WriteModule('await fetch("http://example.test/nested"); export default {};');
    NewEngine(Ref);
    { (it reads the file as the script would) }
    Engine.Capabilities := Engine.Capabilities.Allow(gcRead, ExtractFileDir(Path));
    Nested := TNestedLoad.Create;
    try
      Nested.Engine := Engine;
      Nested.Transport := T;
      Nested.Path := UnicodeString(Path);
      Engine.Values.DefineGlobal('load', Engine.Values.NewFunction('load', 0, LoadsNested, Nested));
      R := Engine.Run('/nested.js', 'load();');
      Check(R.Ok, 'a run that loads a manifest: ' + R.ErrorMessage);
      Check(not Nested.Loaded and (Pos(UNFINISHED, string(Nested.Err)) > 0),
        'a manifest loaded during a run does not wait: ' + string(Nested.Err));
      FreeAndNil(Engine);
    finally
      Nested.Free;
    end;

    { a stop request between a test file and its suites ends the load and the suites }
    WriteModule('await fetch("http://example.test/unanswered");');
    NewEngine(Ref);
    Engine.TestMode := True;
    Check(Engine.PrepareHost(Err) and InstallTestingAPI(Err), 'a test host: ' + string(Err));
    R := Engine.Run('/suite.mjs', 'test("runs", () => {});');
    Check(R.Ok, 'a test file: ' + R.ErrorMessage);
    Stopper := TStopThread.Create(True);
    try
      Stopper.Handle := Engine.CaptureAbortHandle;
      Stopper.Start;
      Loaded := Engine.InjectModuleGlobals(UnicodeString(Path), Err);
      Stopper.WaitFor;
    finally
      Stopper.Free;
    end;
    Check(not Loaded and (Pos('cancelled by the host', string(Err)) > 0),
      'a stop request ends a load before the suites: ' + string(Err));
    T.Held := nil;
    Check(not Engine.RunTests(Json, Err, Aborted) and (Aborted = gaHostAbort), 'and the suites: ' + string(Err));
  finally
    T.WaitThreads;
    Engine.Free;
    HostWork.Free;
    Sink.Free;
    DeleteFile(Path);
  end;
end;

begin
  if ParamCount < 1 then
  begin
    WriteLn('usage: fetch-transport-test <fetch test server base URL>');
    Halt(2);
  end;
  BaseURL := ParamStr(1);
  try
    CheckRequestAndAnswer;
    CheckNonASCIIHost;
    CheckLaterAnswer;
    CheckFail;
    CheckRules;
    CheckFirstAnswerWins;
    CheckCancel;
    CheckDataURLWhileHeld;
    CheckRefusedFirst;
    CheckCap;
    CheckQueuedCancel;
    CheckNextEngine;
    CheckSandboxChild;
    CheckForward;
    CheckForwardShared;
    CheckModuleLoads;
    WriteLn('Fetch transport: passed');
  except
    on E: Exception do
    begin
      WriteLn('Fetch transport: FAILED: ', E.Message);
      Halt(1);
    end;
  end;
end.
