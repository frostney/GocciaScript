program HostsNoMemoryTest;

{ Refused memory where an engine meets its host: requests, agents, waits on shared memory, and native functions that call
  back. In each case the test's memory manager refuses the first allocation after arm(), then in an engine of its own the
  second, and so on until nothing is refused. The run gives the right result or ends as out of memory. The next runs in
  the same engine, with memory, give the right result.

  The cases in steps (Start and RunPending) have more to hold: the work that a refused step did not do stays, so each
  promise settles, and then nothing is pending. Two cases refuse the memory to the threads that the engine started.

  A case's name as the argument runs it alone, and a second argument starts with that allocation. 'cases' prints the
  names. Run it from the repository's root, with the library of fixtures/ffi built. Prints "hosts without memory: ok". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads, dl,{$ENDIF}
  {$IFDEF MSWINDOWS}Windows,{$ENDIF}
  Classes,
  SysUtils,

  Goccia.Agent,
  Goccia.Core,
  Goccia.Embed,
  Goccia.Engine,
  Goccia.FFI.CallbackSlots,
  Goccia.Fetch,
  Goccia.FetchTransport,
  Goccia.Shared,
  HTTPClient.Types,
  RefusedMemory;

const
  { connecting fails at once. Windows tries a closed port of 127.0.0.1 again for two seconds }
  NO_SERVER = 'http://0.0.0.0:9/';
  ANSWERING = 'http://example.test/';
  { the C library and its size_t, for a native function that calls back }
  LIBC = {$IFDEF MSWINDOWS}'msvcrt.dll'{$ELSE}{$IFDEF DARWIN}'/usr/lib/libSystem.B.dylib'{$ELSE}'libc.so.6'{$ENDIF}{$ENDIF};
  SIZE_T = {$IFDEF CPU64}'u64'{$ELSE}'u32'{$ENDIF};
  FIXTURE_SUFFIX = {$IFDEF MSWINDOWS}'.dll'{$ELSE}{$IFDEF DARWIN}'.dylib'{$ELSE}'.so'{$ENDIF}{$ENDIF};
  { a script in a loop that does not end is a failure. A right one takes a fraction of a second }
  TIMEOUT_MS = 60 * 1000;
  FAILURES_MAX = 5;
  OUT_OF_MEMORY = '<out of memory>';
  { more steps than any case needs }
  STEPS_MAX = 3000;
  STEP_WAIT_MS = 5;

type
  TTurn = procedure;

var
  { a copy of the library of fixtures/ffi, which no other program has open, and what opens it in a script }
  FixtureFile, Fixture: UnicodeString;

{ ---- what the cases share ---- }

{ an engine whose function work(turn) is ASource's body }
function WorkingEngine(const ASource: UnicodeString): TGocciaEngine;
var
  Got: UnicodeString;
begin
  Result := NewTestEngine;
  Result.TimeoutMs := TIMEOUT_MS;
  Got := RunOf(Result, 'globalThis.work = (turn) => { ' + ASource + ' }; "";');
  if Got <> '' then Fail(Turn + Got);
end;

{ three runs of work(), memory refused in the first. AAfter reads what the run's promises and callbacks left, in a run
  of its own; '' when nothing does. The result of both has to be AExpected, with the turn's number for %d }
procedure RunThrice(const AEngine: TGocciaEngine; const AAfter, AExpected: UnicodeString);
var
  Got, Arming: UnicodeString;
  I: Integer;
begin
  for I := 1 to 3 do
  begin
    Arming := '';
    if (I = 1) and (RefuseAt > 0) then Arming := 'arm(); ';
    Got := RunOf(AEngine, Arming + 'work(' + IntToStr(I) + ');');
    if (I = 1) and Refused and (Got = OUT_OF_MEMORY) then Continue;
    if AAfter <> '' then Got := Got + ' ' + RunOf(AEngine, AAfter);
    if Got <> StringReplace(AExpected, '%d', IntToStr(I), []) then Fail(Turn + IntToStr(I) + ': ' + Got);
    CollectMinor;
    CollectMajor;
  end;
end;

{ one step: AFile's entry, or without a name the work that is due. ARefused when it was refused memory. Whether work is
  left }
function Step(const AEngine: TGocciaEngine; const AFile, ASource: UnicodeString; AWaitMs: Integer;
  var ARefused: Boolean): Boolean;
var
  R: TGocciaRunResult;
begin
  try
    if AFile = '' then R := AEngine.RunPending(AWaitMs)
    else
    begin
      if AFile.EndsWith('.mjs') then AEngine.SourceKind := gskModule else AEngine.SourceKind := gskScript;
      R := AEngine.Start(string(AFile), ASource);
    end;
    if not R.Ok then Fail(Turn + AFile + ' ' + R.ErrorMessage);
    Result := R.HasPending and R.Ok;
  except
    on EOutOfMemory do
    begin
      if ARefused then Fail(Turn + 'out of memory again');
      ARefused := True;
      Result := True;
    end;
  end;
end;

{ steps until no work is left, or until one is cut when AUntilCut }
procedure StepToTheEnd(const AEngine: TGocciaEngine; AWaitMs: Integer; var ARefused: Boolean; AUntilCut: Boolean = False);
var
  Steps: Integer;
begin
  Steps := 0;
  while not (AUntilCut and ARefused) and Step(AEngine, '', '', AWaitMs, ARefused) do
  begin
    Inc(Steps);
    { a run that waits for it would not end either }
    if Steps >= STEPS_MAX then raise Exception.Create('work is left for ever');
  end;
end;

type
  { when AskInSteps refuses memory: from the entry on, or only in the steps after it }
  TRefusing = (rfEntryAndSteps, rfSteps);

const
  { ask(i, promise) notes the promise i and each time that a reaction of it runs. Each has two reactions, so that the one
    that a refusal cut does not hide how it settled }
  ASK = 'globalThis.how = []; globalThis.asked = 0; globalThis.ask = (i, p) => { how[i] = ["", ""]; for (let k = 0; k < 2; k++) ' +
    'p.then((v) => { how[i][k] += typeof v === "string" ? v : "answered"; }, (e) => { how[i][k] += e.name; }); asked = i + 1; }; "";';
  { how each settled; "never" for one that did not, and both when its reactions do not agree }
  SETTLED = 'how.slice(0, asked).map(([a, b]) => a && b && a !== b ? a + " " + b : a || b || "never").join();';

{ ASource asks for ACount promises and may be cut by the refusal. AThen runs with memory, AStepsBetween steps after the one
  that was. In the end each promise that was asked for has settled once, as AExpected says. After a step that was cut,
  AOthersMax of them may have settled as AOrElse }
procedure AskInSteps(const AEngine: TGocciaEngine; const ASource, AThen: UnicodeString; ACount: Integer;
  const AExpected: array of UnicodeString; const AOrElse: UnicodeString = ''; AOthersMax: Integer = 1;
  ARefusing: TRefusing = rfEntryAndSteps; AStepsBetween: Integer = 0);
const
  { nothing here takes that long: a step that waits for it has missed that there is something to do }
  LONG_WAIT_MS = 10 * 1000;
var
  Got: UnicodeString;
  Hows: TUnicodeStringArray;
  Cut: Boolean;
  I, Others: Integer;
  Start: QWord;
begin
  Got := RunOf(AEngine, ASK);
  if Got <> '' then Fail(Turn + Got);
  Cut := False;
  Disarm;
  if (RefuseAt > 0) and (ARefusing = rfEntryAndSteps) then Arm(RefuseAt);
  Step(AEngine, '/ask.js', ASource, 0, Cut);
  if (RefuseAt > 0) and (ARefusing = rfSteps) then Arm(RefuseAt);
  StepToTheEnd(AEngine, STEP_WAIT_MS, Cut, True);
  Disarm;
  if Cut then
  begin
    for I := 1 to AStepsBetween do Step(AEngine, '', '', 0, Cut);
    if AThen <> '' then Step(AEngine, '/then.js', AThen, 0, Cut);
    Start := GetTickCount64;
    StepToTheEnd(AEngine, LONG_WAIT_MS, Cut);
    if GetTickCount64 - Start >= LONG_WAIT_MS then Fail(Turn + 'a step waited though there was work');
  end;
  Got := RunOf(AEngine, SETTLED);
  Hows := Got.Split([',']);
  if Got = '' then Hows := nil;
  if (Length(Hows) <> ACount) and not Cut then Fail(Turn + IntToStr(Length(Hows)) + ' promises');
  Others := 0;
  for I := 0 to High(Hows) do
    if Hows[I] <> AExpected[I mod Length(AExpected)] then
      if Cut and (AOrElse <> '') and (Hows[I] = AOrElse) then Inc(Others)
      else Fail(Turn + IntToStr(I) + ' settled: ' + Hows[I]);
  if Others > AOthersMax then Fail(Turn + IntToStr(Others) + ' failed');
end;

{ ---- requests ---- }

procedure FirstRequest;
var
  Engine: TGocciaEngine;
begin
  Engine := WorkingEngine('const log = globalThis.late = []; fetch("' + NO_SERVER + '").catch((e) => log.push(e.name)); return "sent";');
  try
    RunThrice(Engine, 'late.join();', 'sent TypeError');
  finally
    Engine.Free;
  end;
end;

{ requests with a body: what the run has charged for them against the memory limit is given back }
procedure Requests;
const
  BODY_BYTES = 1000 * 1000;
  { one that an ended run has cancelled leaves the list once its worker is done and another request is waited for }
  WAITS_MAX = 100;
  WAITS = 'fetch("' + NO_SERVER + '").catch(() => 0); 1;';
var
  Engine: TGocciaEngine;
  Before, Kept: Int64;
  Waited: Integer;

  function Charged: Int64;
  begin
    CollectMinor;
    CollectMajor;
    Result := HeapChargedExternalBytes;
  end;

begin
  Engine := WorkingEngine('late.length = 0; for (let i = 0; i < 2; i++) fetch("' + NO_SERVER + '", { method: "POST", body })' +
    '.catch((e) => late.push(e.name)); return "sent";');
  try
    RunOf(Engine, 'globalThis.body = new Uint8Array(' + IntToStr(BODY_BYTES) + '); globalThis.late = []; work(0);');
    Before := Charged;
    RunThrice(Engine, 'late.join();', 'sent TypeError,TypeError');
    Waited := 0;
    repeat
      Kept := Charged - Before;
      if Kept < BODY_BYTES then Break;
      RunOf(Engine, WAITS);
      Inc(Waited);
    until Waited > WAITS_MAX;
    if Kept >= BODY_BYTES then Fail(Turn + IntToStr(Kept) + ' bytes still charged');
  finally
    Engine.Free;
  end;
end;

type
  { answers each request inside Fetch, but for the ones whose path ends in /never }
  TAnswering = class(TInterfacedObject, IGocciaFetchTransport)
  public
    Unanswered: array of IGocciaFetchResponder;
    procedure Fetch(const ARequest: TGocciaFetchTransportRequest; const AResponder: IGocciaFetchResponder);
  end;

procedure TAnswering.Fetch(const ARequest: TGocciaFetchTransportRequest; const AResponder: IGocciaFetchResponder);
var
  Answer: THTTPResponse;
begin
  if ARequest.URL.EndsWith('/never') then
  begin
    SetLength(Unanswered, Length(Unanswered) + 1);
    Unanswered[High(Unanswered)] := AResponder;
    Exit;
  end;
  Answer := Default(THTTPResponse);
  Answer.StatusCode := 200;
  Answer.StatusText := 'OK';
  SetLength(Answer.Headers, 1);
  Answer.Headers[0].Name := 'content-type';
  Answer.Headers[0].Value := 'text/plain';
  Answer.Body := BytesOf('an answer');
  AResponder.Respond(Answer);
end;

const
  { what answers the third request never answers, so that its own time ends it }
  THREE_REQUESTS = 'ask(0, fetch("' + ANSWERING + '0")); ask(1, fetch("' + ANSWERING + '1", { method: "POST", body: "text" })); ' +
    'ask(2, fetch("' + ANSWERING + 'never", { signal: AbortSignal.timeout(20) }));';

const
  { an abort that reaches a request by its signal, one by a signal that depends on it, and the same for a data: URL. Only
    the abort ends them }
  ABORTED_REQUESTS = '{ globalThis.told = 0; globalThis.control = new AbortController(); const { signal } = control; ' +
    'const any = AbortSignal.any([signal]); any.onabort = () => { told++; }; ' +
    'ask(0, fetch("' + ANSWERING + 'never", { signal })); ask(1, fetch("' + ANSWERING + 'never", { signal: any })); ' +
    'ask(2, fetch("data:,", { signal })); ask(3, fetch("data:,", { signal: any })); control.abort(); }';
  { when the refusal came before it }
  ABORT = 'globalThis.control?.abort();';

{ the listener is not called again when the refusal cut it. ALate: the abort comes only when the step after the one that
  was cut has put right what that left, which answers the two data URLs when the refusal came before the abort }
procedure AbortInSteps(const AEngine: TGocciaEngine; ALate: Boolean);
var
  Got: UnicodeString;
begin
  RunOf(AEngine, 'delete globalThis.told; delete globalThis.control; "";');
  if ALate then AskInSteps(AEngine, ABORTED_REQUESTS, ABORT, 4, ['AbortError'], 'answered', 2, rfEntryAndSteps, 1)
  else AskInSteps(AEngine, ABORTED_REQUESTS, ABORT, 4, ['AbortError']);
  Got := RunOf(AEngine, 'globalThis.told + "";');
  if (Got <> '1') and not (Refused and ((Got = '0') or (Got = 'undefined'))) then Fail(Turn + 'told: ' + Got);
end;

{ "answered" and "TypeError" are equally right for what was refused memory: the request may have been answered before }
procedure RequestsToATransport;
var
  Engine: TGocciaEngine;
begin
  Engine := NewTestEngine(TAnswering.Create);
  try
    RunOf(Engine, 'fetch("' + ANSWERING + '").then(() => 0); 1;');
    AskInSteps(Engine, THREE_REQUESTS, '', 3, ['answered', 'answered', 'TimeoutError'], 'TypeError');
    AskInSteps(Engine, THREE_REQUESTS, '', 3, ['answered', 'answered', 'TimeoutError'], 'TypeError');
  finally
    Engine.Free;
  end;
end;

procedure AbortedRequestsToATransport;
var
  Engine: TGocciaEngine;
begin
  Engine := NewTestEngine(TAnswering.Create);
  try
    AbortInSteps(Engine, False);
    AbortInSteps(Engine, True);
  finally
    Engine.Free;
  end;
end;

{ a step that is cut may have been to answer any of the requests that the function has not answered, so they all fail }
procedure AskAFunction(const AFunction: UnicodeString; AAborting: Boolean);
var
  Engine: TGocciaEngine;
  R: TGocciaRunResult;
  Handler: TGocciaHandle;
begin
  Engine := NewTestEngine;
  try
    Engine.ResultForm := grfValue;
    R := Engine.Run('/function.js', AFunction);
    if not R.Ok then raise Exception.Create(string(R.ErrorMessage));
    Handler := R.Value;
    Engine.SetFetchFunction(Handler);
    Engine.Values.Release(Handler);
    Engine.ResultForm := grfString;
    RunOf(Engine, 'fetch("' + ANSWERING + '").then(() => 0); 1;');
    if AAborting then
    begin
      AbortInSteps(Engine, False);
      AbortInSteps(Engine, True);
    end
    else
    begin
      AskInSteps(Engine, THREE_REQUESTS, '', 3, ['answered', 'answered', 'TimeoutError'], 'TypeError', 3);
      AskInSteps(Engine, THREE_REQUESTS, '', 3, ['answered', 'answered', 'TimeoutError'], 'TypeError', 3);
    end;
  finally
    Engine.Free;
  end;
end;

const
  ANSWERING_FUNCTION = '(({ url }) => url.endsWith("never") ? new Promise(() => {}) : { status: 201, headers: { a: "b" }, body: url });';

procedure RequestsToAFunction;
begin
  AskAFunction(ANSWERING_FUNCTION, False);
end;

procedure AbortedRequestsToAFunction;
begin
  AskAFunction(ANSWERING_FUNCTION, True);
end;

{ whose own request and buffer are made after it has waited }
procedure RequestsToAnAsyncFunction;
begin
  AskAFunction('(async ({ url }) => { if (url.endsWith("never")) await new Promise(() => {}); ' +
    'await new Promise((done) => setTimeout(done, 1)); const body = await (await fetch("data:," + url)).text(); ' +
    'try { new SharedArrayBuffer(8); } catch {} return { status: 201, headers: { a: "b" }, body }; });', False);
end;

procedure RequestsInSteps;
const
  SOURCE = 'for (let i = 0; i < 3; i++) ask(i, fetch("' + NO_SERVER + '"));';
var
  Engine: TGocciaEngine;
begin
  Engine := NewTestEngine;
  try
    RunOf(Engine, 'fetch("' + NO_SERVER + '").catch(() => 0); 1;');
    AskInSteps(Engine, SOURCE, '', 3, ['TypeError'], '');
    AskInSteps(Engine, SOURCE, '', 3, ['TypeError'], '');
  finally
    Engine.Free;
  end;
end;

{ with a getter of `then` that takes memory: it is read once for each response }
procedure DataRequestsInSteps;
const
  { a list of this length has memory of its own, so the getter itself can be refused some }
  COUNTING = 'globalThis.reads = 0; Object.defineProperty(Response.prototype, "then", { configurable: true, get() { reads++; ' +
    'new Array(90000).fill(0); } }); 1;';
  SOURCE = 'for (let i = 0; i < 3; i++) ask(i, fetch("data:text/plain,request" + i));';
var
  Engine: TGocciaEngine;
  Got: UnicodeString;
  I: Integer;
begin
  Engine := NewTestEngine;
  try
    RunOf(Engine, 'fetch("data:,").then(() => 0); 1;');
    AskInSteps(Engine, SOURCE, '', 3, ['answered'], 'TypeError');
    for I := 1 to 2 do
    begin
      RunOf(Engine, COUNTING);
      AskInSteps(Engine, SOURCE, '', 3, ['answered'], 'TypeError');
      Got := RunOf(Engine, 'reads + "";');
      if (Got <> '3') and not (Refused and (StrToInt(string(Got)) < 3)) then Fail(Turn + 'then was read: ' + Got);
    end;
  finally
    Engine.Free;
  end;
end;

{ the getter aborts the request that is being answered, which is too late for it }
procedure AbortedWhileAnswered;
const
  GETTER = 'globalThis.reads = 0; globalThis.reason = new TypeError("stop"); Object.defineProperty(Response.prototype, "then", { ' +
    'configurable: true, get() { reads++; control.abort(reason); new Array(90000).fill(0); } }); "";';
  SOURCE = 'globalThis.control = new AbortController(); ask(0, fetch("data:,", { signal: control.signal }));';
var
  Engine: TGocciaEngine;
  Got: UnicodeString;
  I: Integer;
begin
  Engine := NewTestEngine;
  try
    RunOf(Engine, 'fetch("data:,").then(() => 0); 1;');
    for I := 1 to 2 do
    begin
      RunOf(Engine, GETTER);
      AskInSteps(Engine, SOURCE, '', 1, ['answered'], 'TypeError');
      Got := RunOf(Engine, 'reads + "";');
      if (Got <> '1') and not (Refused and (Got = '0')) then Fail(Turn + 'then was read: ' + Got);
    end;
  finally
    Engine.Free;
  end;
end;

{ promises resolved with objects that have a method `then`, each of which a job calls: so many that the functions the
  jobs make for it, which the script keeps, do not all fit in the memory the engine has, with a nursery this small. A
  call that the refusal cut is not made again }
procedure PromisesOfThenables;
const
  COUNT = 2000;
  NURSERY_BYTES = 64 * 1024;
  SOURCE = 'for (let i = 0; i < %d; i++) ' +
    'ask(i, new Promise((done) => done({ then(ok) { kept[calls++] = ok; ok("ok"); } })));';
var
  Engine: TGocciaEngine;
  Got: UnicodeString;
  Usual: SizeInt;
  I: Integer;
begin
  Usual := EngineNurseryBytes;
  EngineNurseryBytes := NURSERY_BYTES;
  Engine := NewTestEngine;
  EngineNurseryBytes := Usual;
  try
    for I := 1 to 2 do
    begin
      RunOf(Engine, 'globalThis.calls = 0; globalThis.kept = []; "";');
      AskInSteps(Engine, UnicodeString(Format(SOURCE, [COUNT])), '', COUNT, ['ok'], 'never');
      Got := RunOf(Engine, 'calls - asked + "";');
      { one more for the promise that the refusal came after }
      if (Got <> '0') and not (Refused and (Got = '1')) then Fail(Turn + 'calls of then beside one for each: ' + Got);
    end;
  finally
    Engine.Free;
  end;
end;

{ enough requests that the lists of them, once most are answered, could give back a part of their room }
procedure ManyRequests;
const
  COUNT = 400;
  { those that were answered already are taken off the list again }
  SOURCE = 'const control = new AbortController(); for (let i = 0; i < 400; i++) ' +
    'ask(i, fetch("' + ANSWERING + '" + i, i % 2 ? {} : { signal: control.signal })); control.abort();';
var
  Engine: TGocciaEngine;
begin
  OnlyShrinks := True;
  Engine := NewTestEngine(TAnswering.Create);
  try
    AskInSteps(Engine, SOURCE, '', COUNT, ['AbortError', 'answered']);
  finally
    OnlyShrinks := False;
    Engine.Free;
  end;
end;

const
  NO_SERVER_REQUEST = 'late.length = 0; fetch("' + NO_SERVER + '").catch((e) => { globalThis.usual ??= e.message; ' +
    'late.push(e.name + (e.message === usual ? "" : ": " + e.message)); }); return "sent";';

{ the thread that makes the request is refused memory: the run that waits for it ends so. No script is told that the
  request failed in another way than without a server }
procedure RequestsOnTheirThreads;
var
  Engine: TGocciaEngine;
begin
  Engine := WorkingEngine(NO_SERVER_REQUEST);
  try
    { the thread of the time limit would be counted too }
    Engine.TimeoutMs := 0;
    RunOf(Engine, 'globalThis.late = []; work(0);');
    Elsewhere := True;
    RunThrice(Engine, 'late.join();', 'sent TypeError');
  finally
    Elsewhere := False;
    Engine.Free;
  end;
end;

type
  { forwards each request to the network on a thread of its own }
  TForwarding = class(TInterfacedObject, IGocciaFetchTransport)
  public
    procedure Fetch(const ARequest: TGocciaFetchTransportRequest; const AResponder: IGocciaFetchResponder);
  end;

  TForwarder = class(TThread)
  public
    Request: TGocciaFetchTransportRequest;
    Responder: IGocciaFetchResponder;
    procedure Execute; override;
  end;

procedure TForwarding.Fetch(const ARequest: TGocciaFetchTransportRequest; const AResponder: IGocciaFetchResponder);
var
  Forwarder: TForwarder;
begin
  Forwarder := TForwarder.Create(True);
  Forwarder.FreeOnTerminate := True;
  Forwarder.Request := ARequest;
  Forwarder.Responder := AResponder;
  Forwarder.Start;
end;

procedure TForwarder.Execute;
begin
  FetchOverNetwork(Request, Responder);
  Responder := nil;
end;

procedure ForwardedRequests;
var
  Engine: TGocciaEngine;
begin
  Engine := NewTestEngine(TForwarding.Create);
  try
    RunOf(Engine, 'globalThis.late = []; globalThis.work = () => { ' + NO_SERVER_REQUEST + ' }; work();');
    Elsewhere := True;
    RunThrice(Engine, 'late.join();', 'sent TypeError');
  finally
    Elsewhere := False;
    Engine.Free;
  end;
end;

type
  { its Fetch starts an answer on another thread and then raises. The next request is answered }
  TRaising = class(TInterfacedObject, IGocciaFetchTransport)
  public
    procedure Fetch(const ARequest: TGocciaFetchTransportRequest; const AResponder: IGocciaFetchResponder);
  end;

  TAnswerer = class(TThread)
  public
    Responder: IGocciaFetchResponder;
    procedure Execute; override;
  end;

var
  Answerer: TAnswerer = nil;
  { the answer was refused memory; the request has failed }
  AtTheRefusal, HasFailed: PRTLEvent;

procedure WaitForTheFailure;
begin
  RTLEventSetEvent(AtTheRefusal);
  RTLEventWaitFor(HasFailed, TIMEOUT_MS);
end;

procedure TAnswerer.Execute;
var
  Answer: THTTPResponse;
begin
  Answer := Default(THTTPResponse);
  Answer.StatusCode := 200;
  Answer.Body := BytesOf('an answer');
  Arm(1);
  Responder.Respond(Answer);
  Responder := nil;
end;

procedure TRaising.Fetch(const ARequest: TGocciaFetchTransportRequest; const AResponder: IGocciaFetchResponder);
begin
  if Answerer = nil then
  begin
    Answerer := TAnswerer.Create(True);
    Answerer.Responder := AResponder;
    Elsewhere := True;
    { this thread's heap check is off from here on, and the answerer arms for its own first allocation }
    Arm(High(Integer));
    Answerer.Start;
    RTLEventWaitFor(AtTheRefusal, TIMEOUT_MS);
    raise Exception.Create('the transport raised');
  end;
  RTLEventSetEvent(HasFailed);
  Answerer.WaitFor;
  Elsewhere := False;
  AResponder.Fail('the second one');
end;

{ an answer that was refused memory after its request had failed changes nothing any more }
procedure AnswerAfterTheFailure;
var
  Engine: TGocciaEngine;
  Got: UnicodeString;
begin
  Turn := 'an answer after the failure: ';
  AtTheRefusal := RTLEventCreate;
  HasFailed := RTLEventCreate;
  Engine := NewTestEngine(TRaising.Create);
  try
    OnRefused := WaitForTheFailure;
    Refused := False;
    Got := RunOf(Engine, 'globalThis.late = []; for (let i = 0; i < 2; i++) ' +
      'fetch("' + ANSWERING + '" + i).catch((e) => { late.push(e.name + " " + e.message); }); "sent";');
    Got := Got + ' ' + RunOf(Engine, 'late.join();');
    if not Refused then Fail(Turn + 'nothing was refused');
    if Got <> 'sent TypeError fetch failed: the transport raised,TypeError the second one' then Fail(Turn + Got);
  finally
    OnRefused := nil;
    FreeAndNil(Answerer);
    Engine.Free;
    RTLEventDestroy(AtTheRefusal);
    RTLEventDestroy(HasFailed);
  end;
end;

{ a map from which most entries are deleted makes its list and its index shorter. Both are so large that the
  system is asked for each. An iterator that is in the list gets a list of its own }
procedure ShorterMap;
const
  MAKE = 'globalThis.map = new Map(); for (let i = 0; i < 80000; i++) map.set(i, i); for (let i = 0; i < 40000; i++) map.delete(i); ' +
    'if (iterated) { globalThis.entries = map.keys(); entries.next(); } "";';
  { the one that makes the holes more than the entries }
  SHORTEN = 'if (refusing) arm(); map.delete(40000); "";';
  COUNTED = '{ let n = 0; for (let i = 0; i < 80000; i++) if (map.get(i) === i && map.has(i)) n++; map.set("a", "b"); ' +
    '[n, map.size, map.get("a"), iterated ? [...entries].length : 0].join(); }';
var
  Engine: TGocciaEngine;
  Got: UnicodeString;
  Iterated: Boolean;
begin
  Engine := NewTestEngine;
  try
    RunOf(Engine, 'globalThis.refusing = ' + BoolToStr(RefuseAt > 0, 'true', 'false') + '; 1;');
    for Iterated := False to True do
    begin
      RunOf(Engine, 'globalThis.iterated = ' + BoolToStr(Iterated, 'true', 'false') + '; 1;');
      Got := RunOf(Engine, MAKE);
      if Got <> '' then Fail(Turn + Got);
      Got := RunOf(Engine, SHORTEN);
      if (Got <> '') and not (Refused and (Got = OUT_OF_MEMORY)) then Fail(Turn + Got);
      Got := RunOf(Engine, COUNTED);
      if Got <> '39999,40000,b,' + BoolToStr(Iterated, '40000', '0') then Fail(Turn + 'the map: ' + Got);
    end;
  finally
    Engine.Free;
  end;
end;

{ ---- agents ---- }

const
  AGENT = 'const from = "agent " + turn; $262agent.start("$262.agent.report(" + JSON.stringify(from) + ");"); ' +
    'for (let i = 0; i < 30000; i++) { const s = $262agent.getReport(); if (s !== null) return s; $262agent.sleep(1); } return "no report";';

{ each gives a report. Its thread waits for the lock that a refused start would keep }
procedure Agents;
var
  Engine: TGocciaEngine;
begin
  Engine := WorkingEngine(AGENT);
  try
    InitAgentHost;
    RunThrice(Engine, '', 'agent %d');
  finally
    Engine.Free;
  end;
end;

procedure AgentsOnTheirThreads;
var
  Engine: TGocciaEngine;
begin
  Engine := WorkingEngine(AGENT);
  try
    Engine.TimeoutMs := 0;
    InitAgentHost;
    Elsewhere := True;
    RunThrice(Engine, '', 'agent %d');
  finally
    Elsewhere := False;
    Engine.Free;
  end;
end;

{ ---- shared memory ---- }

type
  { another agent's notify, which takes the lock of all waits }
  TNotifier = class(TThread)
  public
    Notified: PRTLEvent;
    procedure Execute; override;
  end;

procedure TNotifier.Execute;
begin
  SharedNotify(nil, 0, -1);
  RTLEventSetEvent(Notified);
end;

procedure CheckWaitLock;
const
  LOCK_WAIT_MS = 10 * 1000;
var
  Notifier: TNotifier;
  Notified: PRTLEvent;
  Start: QWord;
begin
  Notified := RTLEventCreate;
  Notifier := TNotifier.Create(True);
  Notifier.Notified := Notified;
  Start := GetTickCount64;
  Notifier.Start;
  RTLEventWaitFor(Notified, LOCK_WAIT_MS);
  if GetTickCount64 - Start >= LOCK_WAIT_MS then
  begin
    Fail(Turn + 'another thread waits for the lock');
    { the program could not end either }
    Halt(1);
  end;
  Notifier.Free;
  RTLEventDestroy(Notified);
end;

procedure SharedWaits;
var
  Engine: TGocciaEngine;
begin
  { a buffer whose own bytes are refused is a RangeError, which the script can catch }
  Engine := WorkingEngine('const log = globalThis.late = []; let b; try { b = new SharedArrayBuffer(64); } ' +
    'catch { b = new SharedArrayBuffer(64); } const s = new Int32Array(b); ' +
    'for (let i = 0; i < 12; i++) Atomics.waitAsync(s, i % 4, 0).value.then((v) => log.push(v + i)); ' +
    'return [0, 1, 2, 3].map((i) => Atomics.notify(s, i)).join();');
  try
    RunThrice(Engine, 'late.join();', '3,3,3,3 ok0,ok4,ok8,ok1,ok5,ok9,ok2,ok6,ok10,ok3,ok7,ok11');
    CheckWaitLock;
  finally
    Engine.Free;
  end;
end;

const
  { two of three waits are notified, and the time of the third ends }
  ASK_WAITS = 'for (let i = 0; i < count; i++) ask(i, Atomics.waitAsync(cells, i % 3, 0, i % 3 < 2 ? undefined : 1).value); ';
  NOTIFY = 'for (let i = 0; i < 2; i++) Atomics.notify(cells, i); ';

function EngineThatWaits(ACount: Integer): TGocciaEngine;
begin
  Result := NewTestEngine;
  RunOf(Result, 'globalThis.cells = new Int32Array(new SharedArrayBuffer(64)); globalThis.count = ' + IntToStr(ACount) + '; 1;');
end;

{ a wait that the script did not get takes no notification: as many are there as it knows of }
procedure SharedWaitsInSteps;
const
  COUNT = 12;
  MORE = 'for (let i = 0; i < 3; i++) { Atomics.waitAsync(cells, 5, 0); got++; } ';
  COUNT_THEM = 'surplus += Atomics.notify(cells, 5) - got; got = 0; ';
var
  Engine: TGocciaEngine;
  Got: UnicodeString;
  I: Integer;
begin
  Engine := EngineThatWaits(COUNT);
  try
    for I := 1 to 2 do
    begin
      RunOf(Engine, 'globalThis.got = globalThis.surplus = 0; 1;');
      AskInSteps(Engine, ASK_WAITS + MORE + COUNT_THEM + NOTIFY, COUNT_THEM + NOTIFY, COUNT, ['ok', 'ok', 'timed-out']);
      Got := RunOf(Engine, 'surplus + "";');
      if Got <> '0' then Fail(Turn + 'waits that nobody has: ' + Got);
    end;
    CheckWaitLock;
  finally
    Engine.Free;
  end;
end;

{ memory is refused as the waits settle. More of them settle at once than the engine starts with room for jobs, both of
  those that are notified and of those whose time ends }
procedure SettlingWaits;
const
  COUNT = 399;
var
  Engine: TGocciaEngine;
begin
  Engine := EngineThatWaits(COUNT);
  try
    AskInSteps(Engine, ASK_WAITS + NOTIFY + 'const end = Date.now() + 3; while (Date.now() < end);', '', COUNT, ['ok', 'ok', 'timed-out'], '', 0, rfSteps);
    CheckWaitLock;
  finally
    Engine.Free;
  end;
end;

{ more shared buffers than the engine's list of them has room for at first. A collection gives back the bytes of each,
  and what is charged for them, also of the one that the list had no memory for }
procedure SharedBuffers;
const
  BUFFERS = 20;
  BUFFER_BYTES = 1000 * 1000;
  NO_BYTES = '<RangeError: Array buffer allocation failed>';
var
  Engine: TGocciaEngine;
  Got: UnicodeString;
  Charged, Used: Int64;
  At, I: Integer;
begin
  Engine := WorkingEngine('if (armed) arm(); let n = 0; const all = []; while (all.length < count) { ' +
    'all.push(new SharedArrayBuffer(' + IntToStr(BUFFER_BYTES) + ')); n += all.at(-1).byteLength; } return n;');
  try
    RunOf(Engine, 'globalThis.armed = true; globalThis.count = 1;');
    { what the engine makes once, for arm() and for an error that ends a run too, with nothing refused }
    RunOf(Engine, 'throw new RangeError("");');
    At := RefuseAt;
    RefuseAt := High(Integer);
    for I := 1 to 3 do RunOf(Engine, 'work();');
    RefuseAt := At;
    for I := 1 to 2 do
    begin
      RunOf(Engine, 'armed = ' + BoolToStr((I = 1) and (RefuseAt > 0), 'true', 'false') + '; count = ' + IntToStr(BUFFERS) + ';');
      CollectMinor;
      CollectMajor;
      Charged := HeapChargedExternalBytes;
      Used := GetFPCHeapStatus.CurrHeapUsed;
      Got := RunOf(Engine, 'work();');
      if (Got <> IntToStr(BUFFERS * BUFFER_BYTES)) and
         not ((I = 1) and Refused and ((Got = OUT_OF_MEMORY) or (Got = NO_BYTES))) then
        Fail(Turn + IntToStr(I) + ': ' + Got);
      CollectMinor;
      CollectMajor;
      if HeapChargedExternalBytes <> Charged then
        Fail(Turn + IntToStr(I) + ': ' + IntToStr(HeapChargedExternalBytes - Charged) + ' bytes still charged');
      if Int64(GetFPCHeapStatus.CurrHeapUsed) - Used >= BUFFER_BYTES then
        Fail(Turn + IntToStr(I) + ': ' + IntToStr(Int64(GetFPCHeapStatus.CurrHeapUsed) - Used) + ' bytes still taken');
    end;
  finally
    Engine.Free;
  end;
end;

{ ---- waiting entries ---- }

{ three Scripts and two modules wait for one module, which then comes. Then others wait for another one, with memory }
procedure WaitingEntries;
const
  ENTRIES: array[0..4] of UnicodeString = ('/a.js', '/b.mjs', '/c.js', '/d.mjs', '/e.js');
  { the modules come first }
  IN_ORDER = '/b.mjs,/d.mjs,/a.js,/c.js,/e.js';
  AT_ONCE = '/a.js,/b.mjs,/c.js,/d.mjs,/e.js';
var
  Engine: TGocciaEngine;
  Error, Comes, Ran, Entry: UnicodeString;
  Sources: array[0..High(ENTRIES)] of UnicodeString;
  Cut: Boolean;
  I, J, Missing: Integer;
begin
  Engine := NewTestEngine;
  try
    Engine.TimeoutMs := TIMEOUT_MS;
    RunOf(Engine, 'globalThis.ran = []; ""');
    for I := 1 to 2 do
    begin
      if not Engine.DefineInlineVirtualModule('m' + IntToStr(I) + '=await new Promise((r) => { globalThis.come = r; });', '',
        Error) then Fail(Error);
      Comes := 'globalThis.come?.();';
      { made before anything is refused }
      for J := 0 to High(ENTRIES) do Sources[J] := 'import "m' + IntToStr(I) + '"; ran.push("' + ENTRIES[J] + '");';
      Cut := False;
      if (I = 1) and (RefuseAt > 0) then Arm(RefuseAt);
      for J := 0 to High(ENTRIES) do Step(Engine, ENTRIES[J], Sources[J], 0, Cut);
      Step(Engine, '/comes.js', Comes, 0, Cut);
      StepToTheEnd(Engine, 0, Cut);
      Disarm;
      { what the refusal left }
      Step(Engine, '/comes.js', Comes, 0, Cut);
      StepToTheEnd(Engine, 0, Cut);
      Ran := RunOf(Engine, 'ran.splice(0).join();');
      if not Cut and (Ran <> IN_ORDER) then Fail(Turn + 'round ' + IntToStr(I) + ': ' + Ran);
      { the step that was refused memory may have been the end of the entries that it ran; none runs twice }
      Missing := 0;
      for Entry in ENTRIES do
        if Pos(Entry, Ran) = 0 then Inc(Missing)
        else if Pos(Entry, Ran) <> Ran.LastIndexOf(Entry) + 1 then Fail(Turn + Entry + ' ran twice: ' + Ran);
      if Cut and (Missing = Length(ENTRIES)) then
      begin
        { refused as the module's evaluation ends, it ends the entries that wait for the module too. Started again they
          run: at once when the module counts as evaluated, and else when it comes again }
        for J := 0 to High(ENTRIES) do Step(Engine, ENTRIES[J], Sources[J], 0, Cut);
        Step(Engine, '/comes.js', Comes, 0, Cut);
        StepToTheEnd(Engine, 0, Cut);
        Ran := RunOf(Engine, 'ran.splice(0).join();');
        if (Ran <> IN_ORDER) and (Ran <> AT_ONCE) then Fail(Turn + 'started again: ' + Ran);
      end
      else if Cut and (Missing > 1) then Fail(Turn + 'only these ran: ' + Ran);
      CollectMinor;
      CollectMajor;
    end;
  finally
    Engine.Free;
  end;
end;

{ ---- native functions ---- }

procedure NativeCallbacks;
var
  Engine: TGocciaEngine;
begin
  Engine := WorkingEngine('const order = FFI.callback({ args: ["pointer", "pointer"], returns: "i32" }); const c = FFI.open("' + LIBC + '"); ' +
    'const sort = c.bind("qsort", { args: ["pointer", "' + SIZE_T + '", "' + SIZE_T + '", order], returns: "void" }); ' +
    'globalThis.places = () => { const open = []; try { for (;;) open.push(order.create(() => 0)); } catch (e) { ' +
    'open.forEach((c) => c.close()); return open.length + e.name; } }; ' +
    'let calls = 0; for (let i = 0; i < 3; i++) { sort(new Int32Array(4), 4, 4, () => { calls++; return 0; }); ' +
    'order.create(() => 0).close(); } const pair = FFI.struct({ a: "i32", b: FFI.array("u8", 4) }).create({ a: 7 }); ' +
    'pair.b[1] = 9; const abs = FFI.callback({ args: ["i32"], returns: "i32" }).at(c.symbol("abs")); ' +
    'return [calls > 0, pair.a, pair.b[1], abs(-3)].join();');
  try
    { each run gives back the native places for callbacks that it took }
    RunThrice(Engine, 'places();', 'true,7,9,3 ' + IntToStr(MAX_FFI_CALLBACK_SLOTS) + 'RangeError');
  finally
    Engine.Free;
  end;
end;

{ callbacks on a stack of the library's own, a callback whose result is written where C says, and two calls of one that
  throws }
procedure FixtureCallbacks;
var
  Engine: TGocciaEngine;
  Got, Ended: UnicodeString;
begin
  Engine := WorkingEngine('const lib = ' + Fixture + '; const I = FFI.callback({ args: ["i32"], returns: "i32" }); ' +
    'const V = FFI.struct({ first: "f64", second: "f64", third: "f64" }); const L = FFI.callback({ args: [V], returns: V }); ' +
    'const other = lib.bind("ffi_call_on_another_stack", { args: [I, "i32", "i32", "bool"], returns: "i32" }); ' +
    'const twice = lib.bind("ffi_v2_call_i32_callback_twice", { args: [I, "i32"], returns: "i32" }); ' +
    'const capture = lib.bind("ffi_v2_capture_large_callback_result", { args: [L, V], returns: "void" }); ' +
    'globalThis.sum = lib.bind("ffi_v2_get_last_large_callback_sum", { args: [], returns: "f64" }); ' +
    'let calls = 0; let thrown = ""; try { twice(() => { calls++; throw new SyntaxError(""); }, 1); } catch (e) { thrown = e.name; } ' +
    'capture((v) => V.create({ first: 1, second: 2, third: 3 }), V.create({ first: 7, second: 7, third: 7 })); ' +
    'return [other((v) => v * 2, 21, 1 << 18, true), other((v) => other((w) => w + 1, v, 1 << 18, true), 5, 1 << 18, true), ' +
    'calls, thrown].join();');
  try
    RunThrice(Engine, 'sum();', '42,6,1,SyntaxError 6');
  finally
    Engine.Free;
  end;
  { C has the zero value of a callback that was refused memory }
  Engine := WorkingEngine('if (turn === 1) arm(); capture(callback, seven); return sum();');
  try
    Got := RunOf(Engine, 'const V = FFI.struct({ first: "f64", second: "f64", third: "f64" }); const lib = ' + Fixture + '; ' +
      'const L = FFI.callback({ args: [V], returns: V }); globalThis.one = V.create({ first: 1, second: 2, third: 3 }); ' +
      'globalThis.seven = V.create({ first: 7, second: 7, third: 7 }); globalThis.callback = L.create(() => one); ' +
      'globalThis.capture = lib.bind("ffi_v2_capture_large_callback_result", { args: [L, V], returns: "void" }); ' +
      'globalThis.sum = lib.bind("ffi_v2_get_last_large_callback_sum", { args: [], returns: "f64" }); work(0);');
    if Got <> '6' then Fail(Turn + 'the sum: ' + Got);
    if RefuseAt = 0 then Exit;
    Ended := RunOf(Engine, 'work(1);');
    if (Ended <> '6') and not (Refused and (Ended = OUT_OF_MEMORY)) then Fail(Turn + 'the call: ' + Ended);
    Got := RunOf(Engine, 'sum();');
    if (Got <> '6') and not ((Ended = OUT_OF_MEMORY) and (Got = '0')) then Fail(Turn + 'the sum: ' + Got);
  finally
    Engine.Free;
  end;
end;

{ a pointer that C gave, kept in a struct and in a struct that holds that one. Once its library is closed it is refused,
  also where the run that stored it was refused memory }
procedure KeptPointers;
const
  CLOSED = 'TypeError';
var
  Engine: TGocciaEngine;
  Got: UnicodeString;
  I: Integer;
begin
  Engine := NewTestEngine;
  try
    Got := RunOf(Engine, 'globalThis.lib = ' + Fixture + '; const S = FFI.struct({ at: "pointer" }); const T = FFI.struct({ n: "i32", inner: S }); ' +
      'globalThis.native = lib.bind("ffi_get_operations", { args: [], returns: "pointer" })(); ' +
      'globalThis.all = [0, 1].map(() => [S.create({ at: null }), T.create({ n: 0, inner: S.create({ at: null }) })]); ' +
      'globalThis.keep = ([s, t]) => { s.at = native; t.inner = s; return "kept"; }; ' +
      'globalThis.look = (p) => { try { return p === null || p.address === 0 ? "none" : "a pointer"; } catch (e) { return e.name; } }; keep(all[0]);');
    if Got <> 'kept' then Fail(Turn + Got);
    if RefuseAt > 0 then Got := RunOf(Engine, 'arm(); keep(all[1]);') else Got := RunOf(Engine, 'keep(all[1]);');
    if (Got <> 'kept') and not (Refused and (Got = OUT_OF_MEMORY)) then Fail(Turn + Got);
    Got := RunOf(Engine, 'lib.close(); all.map(([s, t]) => look(s.at) + "," + look(t.inner.at)).join();');
    for I := 0 to High(Got.Split([','])) do
      if (Got.Split([','])[I] <> CLOSED) and not (Refused and (I >= 2) and (Got.Split([','])[I] = 'none')) then
        Fail(Turn + 'the pointers: ' + Got);
  finally
    Engine.Free;
  end;
end;

{ the callbacks of one engine, called by native functions that another engine calls. One callback gives a value and one
  throws, and both are called on the library's own stack too }
procedure AnotherEnginesCallbacks;
var
  Engine, Other: TGocciaEngine;
  Got: UnicodeString;
  I, Thrown: Integer;
begin
  Other := nil;
  Engine := NewTestEngine;
  try
    Other := NewTestEngine;
    Got := RunOf(Other, 'globalThis.calls = 0; globalThis.thrown = 0; const order = FFI.callback({ args: ["pointer", "pointer"], returns: "i32" }); ' +
      'const I = FFI.callback({ args: ["i32"], returns: "i32" }); ' +
      'globalThis.all = [order.create(() => { calls += [1, 2].map((v) => v * 2).length; return 0; }), ' +
      'order.create(() => { thrown++; throw new RangeError("after " + (calls > 0)); }), I.create((v) => v * 2), ' +
      'I.create(() => { thrown++; throw new RangeError("on its stack"); })]; all.map((c) => c.address).join();');
    Got := RunOf(Engine, 'const sort = FFI.open("' + LIBC + '").bind("qsort", { args: ["pointer", "' + SIZE_T + '", "' + SIZE_T +
      '", "' + SIZE_T + '"], returns: "void" }); const other = ' + Fixture + '.bind("ffi_call_on_another_stack", ' +
      '{ args: ["' + SIZE_T + '", "i32", "i32", "bool"], returns: "i32" }); const at = [' + Got + ']; ' +
      'globalThis.work = () => at.map((f, i) => { try { if (i >= 2) return other(f, 21, 1 << 18, true); ' +
      'sort(new Int32Array(4), 4, 4, f); return "sorted"; } catch (e) { return e.name + " " + e.message; } }).join(); "";');
    if Got <> '' then Fail(Turn + Got);
    for I := 1 to 3 do
    begin
      if (I = 1) and (RefuseAt > 0) then Got := RunOf(Engine, 'arm(); work();') else Got := RunOf(Engine, 'work();');
      if (Got <> 'sorted,Error RangeError: after true,42,Error RangeError: on its stack') and
         not ((I = 1) and Refused and (Got = OUT_OF_MEMORY)) then Fail(Turn + IntToStr(I) + ': ' + Got);
      { once one has thrown, the other calls of the same native call do nothing }
      if Got = OUT_OF_MEMORY then Thrown := 2 else Thrown := 0;
      Got := RunOf(Other, '(() => { const t = [calls > 0, thrown].join(); calls = thrown = 0; return t; })();');
      if (Got <> 'true,2') and ((Thrown = 0) or (Pos(Got, 'true,1 true,0 false,0 false,1') = 0)) then
        Fail(Turn + 'the other engine: ' + Got);
    end;
  finally
    Engine.Free;
    Other.Free;
  end;
end;

{$IF DEFINED(LINUX)}
function OpenFiles: Integer;
var
  Search: TRawByteSearchRec;
begin
  Result := 0;
  if FindFirst('/proc/self/fd/*', faAnyFile, Search) = 0 then
  begin
    repeat
      Inc(Result);
    until FindNext(Search) <> 0;
    FindClose(Search);
  end;
end;
{$ELSEIF DEFINED(MSWINDOWS)}
{ 1 while the library's file cannot be opened for writing, which a handle left open keeps it from }
function OpenFiles: Integer;
var
  Handle: THandle;
begin
  Handle := FileOpen(FixtureFile, fmOpenReadWrite or fmShareDenyNone);
  Result := Ord(Handle = THandle(-1));
  if Result = 0 then FileClose(Handle);
end;
{$ELSE}
function OpenFiles: Integer;
begin
  Result := 0;
end;
{$ENDIF}

function FixtureLoaded: Boolean;
{$IFDEF MSWINDOWS}
begin
  Result := GetModuleHandleW(PWideChar(ExtractFileName(FixtureFile))) <> 0;
end;
{$ELSE}
const
  RTLD_NOLOAD = {$IFDEF DARWIN}$10{$ELSE}4{$ENDIF};
var
  Handle: Pointer;
begin
  Handle := dlopen(PAnsiChar(AnsiString('./' + FixtureFile)), RTLD_LAZY or RTLD_NOLOAD);
  Result := Handle <> nil;
  if Result then dlclose(Handle);
end;
{$ENDIF}

{ a library that no symbol was asked of is no longer loaded once it is closed, or could not be opened. It runs before the
  cases that use the library, which then stays (ADR 0431) }
procedure UnusedLibrary;
var
  Engine: TGocciaEngine;
  Before: Integer;
begin
  Engine := WorkingEngine('const lib = ' + Fixture + '; lib.close(); return "closed";');
  try
    RunOf(Engine, 'work(0);');
    if FixtureLoaded then Fail(Turn + 'the library was loaded before');
    Before := OpenFiles;
    {$IFDEF MSWINDOWS}
    if Before <> 0 then Fail(Turn + 'its file is in use');
    {$ENDIF}
    RunThrice(Engine, '', 'closed');
    if OpenFiles <> Before then Fail(Turn + 'its file is still open');
    if FixtureLoaded then Fail(Turn + 'the library is still loaded');
  finally
    Engine.Free;
  end;
end;

{ a library by its path, which is opened to see what it is and closed again }
procedure OpenedLibrary;
var
  Engine: TGocciaEngine;
  Before: Integer;
begin
  Engine := WorkingEngine('const lib = ' + Fixture + '; const add = lib.bind("ffi_v2_get_callback_progress", { args: [], returns: "i32" }); ' +
    'const type = FFI.array(FFI.struct({ a: "i32" }), 3); const r = typeof add() + type.size; lib.close(); return r;');
  try
    RunOf(Engine, 'work(0);');
    Before := OpenFiles;
    RunThrice(Engine, '', 'number12');
    if OpenFiles <> Before then Fail(Turn + IntToStr(OpenFiles - Before) + ' files still open');
  finally
    Engine.Free;
  end;
end;

{ ---- }

{ AEachOfTheFirst allocations are refused one by one, then ever fewer of them }
procedure CheckCase(const AName: UnicodeString; AOnce: TTurn; AEachOfTheFirst: Integer = High(Integer));
const
  STEP_DIVISOR = 20;
var
  Refusals, Before: Integer;

  function Once: Boolean;
  begin
    Turn := AName + ', allocation ' + IntToStr(RefuseAt) + ' refused: ';
    Refused := False;
    try
      AOnce();
    except
      on E: Exception do Fail(Turn + UnicodeString(E.ClassName) + ' ' + UnicodeString(E.Message));
    end;
    Disarm;
    Result := Refused;
  end;

begin
  if not Wanted(AName) then Exit;
  Before := Failures;
  RefuseAt := 0;
  Once;
  RefuseAt := StrToIntDef(ParamStr(2), 1);
  Refusals := 0;
  while (Failures - Before <= FAILURES_MAX) and Once do
  begin
    Inc(Refusals);
    NextRefusal(AEachOfTheFirst, STEP_DIVISOR);
  end;
  if Refusals = 0 then Fail(AName + ': nothing was refused');
  WriteLn(AName, ': ', Refusals, ' refusals, ', Failures - Before, ' failed checks');
end;

procedure CopyFixture;
var
  From, Copied: TFileStream;
begin
  FixtureFile := 'build/hosts-no-memory-' + IntToStr(GetProcessID) + FIXTURE_SUFFIX;
  Fixture := 'FFI.open("./' + FixtureFile + '")';
  From := TFileStream.Create('fixtures/ffi/libfixture' + FIXTURE_SUFFIX, fmOpenRead or fmShareDenyNone);
  try
    Copied := TFileStream.Create(string(FixtureFile), fmCreate);
    try
      Copied.CopyFrom(From, 0);
    finally
      Copied.Free;
    end;
  finally
    From.Free;
  end;
end;

begin
  RaiseMaxFrameCount := 0;
  if ParamStr(1) <> 'cases' then CopyFixture;
  RefuseMemory;
  CheckCase('the first request', FirstRequest);
  CheckCase('requests with a body', Requests);
  CheckCase('requests in steps', RequestsInSteps);
  CheckCase('data requests in steps', DataRequestsInSteps);
  CheckCase('requests to a transport', RequestsToATransport);
  CheckCase('aborted requests to a transport', AbortedRequestsToATransport);
  CheckCase('requests to a function', RequestsToAFunction);
  CheckCase('aborted requests to a function', AbortedRequestsToAFunction);
  CheckCase('requests to an async function', RequestsToAnAsyncFunction);
  CheckCase('a request aborted as it is answered', AbortedWhileAnswered);
  CheckCase('promises of thenables', PromisesOfThenables);
  CheckCase('many requests', ManyRequests);
  CheckCase('requests on their threads', RequestsOnTheirThreads);
  CheckCase('forwarded requests', ForwardedRequests);
  if Wanted('an answer after the failure') then AnswerAfterTheFailure;
  CheckCase('a map that gets shorter', ShorterMap);
  CheckCase('agents', Agents);
  CheckCase('agents on their threads', AgentsOnTheirThreads, 300);
  CheckCase('waits on shared memory', SharedWaits);
  CheckCase('waits on shared memory in steps', SharedWaitsInSteps);
  CheckCase('waits that settle', SettlingWaits);
  CheckCase('shared buffers', SharedBuffers);
  CheckCase('waiting entries', WaitingEntries);
  CheckCase('a library that nobody uses', UnusedLibrary);
  CheckCase('callbacks of native functions', NativeCallbacks);
  CheckCase('callbacks with the test library', FixtureCallbacks);
  CheckCase('pointers kept in structs', KeptPointers);
  CheckCase('callbacks of another engine', AnotherEnginesCallbacks);
  CheckCase('an opened library', OpenedLibrary);
  { Windows keeps the file of a library that stays loaded }
  if FixtureFile <> '' then SysUtils.DeleteFile(string(FixtureFile));
  Finish('hosts without memory: ok');
end.
