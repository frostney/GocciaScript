program FetchTransportTest;

{ An embedder's fetch transport (ADR 0146, Goccia.FetchTransport, TGocciaEngine.FetchTransport): the request it
  receives after fetch()'s own checks; an answer given inside Fetch and one given later from another thread, settled
  after the fetch() call returns; Fail with and without a denied scope; the response rules; the first answer winning;
  an abort and a failed run cancelling the responder; a raising transport; a request the client would refuse; the
  16-request cap; a pooled thread's next engine going to the network; and FetchOverNetwork forwarding to the
  network with the redirect mode and the hop checks. Takes the fetch test server's base URL
  (scripts/fetch_test_server.py); prints "Fetch transport: passed". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes, SysUtils, HTTPTypes,
  Goccia.Capabilities,
  Goccia.Core,
  Goccia.Embed,
  Goccia.VM,
  Goccia.Fetch,
  Goccia.FetchTransport;

type
  TMode = (mRespond, mFail, mHold, mLater, mRaise, mRespondRaise, mTwice, mForward);

  TTestTransport = class(TInterfacedObject, IGocciaFetchTransport)
  public
    Mode: TMode;
    Calls: Integer;
    Last: TGocciaFetchTransportRequest;
    Answer: THTTPResponse;
    FailMessage, FailScope: string;
    Held: array of IGocciaFetchResponder;
    Threads: TList;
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
    procedure Execute; override;
  end;

  TSink = class
  public
    Lines: TStringList;
    constructor Create;
    destructor Destroy; override;
    procedure Console(const AMethod, ALine: UnicodeString);
  end;

var
  BaseURL: string;
  { the calls the current engine's transport received, which the script reads as transportCalls() }
  TransportCalls: Integer;

function TransportCallsNative(AArgs: PValue; AArgc: Integer; var AValue: TValue): Boolean;
begin
  AValue := MkInt(TransportCalls);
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
  case Mode of
    mRespond: AResponder.Respond(Answer);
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
        F.Responder := AResponder;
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
  FetchOverNetwork(Request, Responder);
  Responder := nil;
end;

constructor TSink.Create;
begin
  inherited Create;
  Lines := TStringList.Create;
end;

destructor TSink.Destroy;
begin
  Lines.Free;
  inherited Destroy;
end;

procedure TSink.Console(const AMethod, ALine: UnicodeString);
begin
  Lines.Add(ALine);
end;

{ runs ABody, an async function body, on an engine with ATransport, the net capability for example.test and the
  server's host; its console lines, the last of them what the body returned (as JSON) or what it threw }
function RunWith(const ATransport: IGocciaFetchTransport; const ABody: string; AMaxBytes: Integer = 0;
  ATimeoutMs: Int64 = 0): string;
var Engine: TGocciaEngine; Sink: TSink; R: TGocciaRunResult; Err: UnicodeString;
begin
  Sink := TSink.Create;
  Engine := TGocciaEngine.Create;
  try
    Engine.Capabilities := TGocciaCapabilities.None.Allow(gcNet, 'example.test').Allow(gcNet, '127.0.0.1');
    Engine.FetchTransport := ATransport;
    Engine.FetchMaxResponseBytes := AMaxBytes;
    Engine.TimeoutMs := ATimeoutMs;
    Engine.OnConsole := Sink.Console;
    Check(Engine.PrepareHost(Err), 'host setup: ' + Err);
    DefineNative(GlobalObj, 'transportCalls', @TransportCallsNative, 0);
    R := Engine.Run('/transport.js', 'globalThis.base = ' + '"' + BaseURL + '";' +
      '(async () => { try { const v = await (async () => {' + ABody + '})(); console.log(JSON.stringify(v)); }' +
      ' catch (e) { console.log("threw " + e.name + ": " + e.message); } })();');
    Check(R.Ok, 'the run failed: ' + R.ErrorMessage);
    Check(Sink.Lines.Count > 0, 'the run printed nothing');
    Result := Sink.Lines[Sink.Lines.Count - 1];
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
    'const order = ["start"];' +
    'const p = fetch("http://EXAMPLE.test/a/b/../c#frag", { headers: { "X-One": "1", "x-two": "2" } })' +
    '  .then((r) => { order.push("settled"); return r; });' +
    'order.push("after");' +
    'const r = await p;' +
    'return [order.join(","), r.status, r.statusText, r.headers.get("x-kind"), await r.text(), r.url, r.redirected];');
  Expect(Out_, '["start,after,settled",201,"Made Here","plain","hello","http://example.test/a/c",false]',
    'an answer inside Fetch');
  Check(T.Calls = 1, 'the transport should be called once');
  Expect(T.Last.Method, 'GET', 'the method');
  Expect(T.Last.URL, 'http://example.test/a/c', 'the request URL');
  Check((Length(T.Last.Headers) = 2) and (T.Last.Headers[0].Name = 'x-one') and (T.Last.Headers[0].Value = '1') and
    (T.Last.Headers[1].Name = 'x-two') and (T.Last.Headers[1].Value = '2'),
    'the request headers in order: ' + HeaderText(T.Last.Headers));
  Check(Length(T.Last.Body) = 0, 'no request body');
  Check(T.Last.Redirect = hrmFollow, 'redirect follow by default');
  Check(T.Last.TimeoutMilliseconds = 0, 'no deadline without a timeout or a signal timeout');
  Check(T.Last.MaxResponseBytes = DEFAULT_MAX_RESPONSE_BODY_BYTES, 'the resolved default ceiling');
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

{ an answer from another thread, later }
procedure CheckLaterAnswer;
var T: TTestTransport; Ref: IGocciaFetchTransport;
begin
  T := TTestTransport.Create(mLater);
  Ref := T;
  T.Answer := Response(200, 'OK', [], 'later', 'http://example.test/moved');
  Expect(RunWith(Ref, 'const r = await fetch("http://example.test/x"); return [await r.text(), r.url];'),
    '["later","http://example.test/moved"]', 'an answer from another thread');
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

{ a run whose script throws while its request is unanswered }
procedure CheckFailedRun(const ATransport: IGocciaFetchTransport);
var Engine: TGocciaEngine; R: TGocciaRunResult; Err: UnicodeString;
begin
  Engine := TGocciaEngine.Create;
  try
    Engine.Capabilities := TGocciaCapabilities.None.Allow(gcNet, 'example.test');
    Engine.FetchTransport := ATransport;
    Check(Engine.PrepareHost(Err), 'host setup: ' + Err);
    R := Engine.Run('/fail.js', 'fetch("http://example.test/x"); throw new Error("stop");');
    Check(not R.Ok, 'the run should fail');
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

  T.Mode := mRespond;
  T.Held := nil;
  T.Answer := Response(200, 'OK', [], 'x', '');
  Out_ := RunWith(Ref,
    'const c = new AbortController(); const p = fetch("http://example.test/x", { signal: c.signal });' +
    'c.abort(); try { await p; return "settled"; } catch (e) { return e.name; }');
  Expect(Out_, '"AbortError"', 'an abort wins over an answer not yet settled');

  { a run that fails discards its request: the responder is cancelled and refuses a late answer }
  T.Mode := mHold;
  T.Held := nil;
  CheckFailedRun(Ref);
  Check((Length(T.Held) = 1) and T.Held[0].IsCancelled, 'a failed run cancels the responder');
  Check(not T.Held[0].Fail('late'), 'an answer after the run discarded its request is refused');
  T.Held := nil;
end;

{ a request the built-in client would refuse never reaches the transport }
procedure CheckClientRefusal;
var T: TTestTransport; Ref: IGocciaFetchTransport;
begin
  T := TTestTransport.Create(mRespond);
  Ref := T;
  Check(Pos('threw TypeError', RunWith(Ref, 'await fetch("ftp://example.test/x");')) = 1,
    'an unsupported scheme is a TypeError');
  Check(T.Calls = 0, 'the transport never sees it');
end;

{ the thread's cap: 16 requests reach the transport at once, the rest as slots free, in order }
procedure CheckCap;
var T: TTestTransport; Ref: IGocciaFetchTransport;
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
  Expect(T.Last.URL, 'http://example.test/n19', 'the last request reached it last');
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
  Expect(RunWith(Ref, 'const r = await fetch(base + "/redirect", { redirect: "manual" }); return r.status;'),
    '302', 'a forwarded manual redirect');
  Check(Pos('threw PermissionDenied', RunWith(Ref, 'await fetch(base + "/redirect-external");')) = 1,
    'a forwarded redirect to a host the capability does not allow');
  T.WaitThreads;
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
    CheckLaterAnswer;
    CheckFail;
    CheckRules;
    CheckFirstAnswerWins;
    CheckCancel;
    CheckClientRefusal;
    CheckCap;
    CheckNextEngine;
    CheckForward;
    WriteLn('Fetch transport: passed');
  except
    on E: Exception do
    begin
      WriteLn('Fetch transport: FAILED: ', E.Message);
      Halt(1);
    end;
  end;
end.
