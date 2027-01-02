program PendingStepsTest;

{ A host that runs an engine in steps (TGocciaEngine.Start, Call and RunPending, ADR 0359).

  What each entry runs: Start and Call the promise callbacks that are ready and no timer, RunPending the rest, a turn at
  a time. Timers follow the monotonic clock, also after the host stalled. A module, and a Script's imports, may still
  wait when an entry returns, on a timer, on the host or on a module its provider has not got yet. A wake from another
  thread ends a wait early, once. A stop request, a time limit and an instruction limit end a direct call, a callback
  and a wait, and take the work that was left with them; the time a step waits is not on the engine's time limit. An
  uncaught error of a callback is RunPending's result and leaves the other work in place. A fetch outlives the call that
  started it. Each entry puts the host's floating-point settings back, an engine that is made leaves those of later threads
  alone, and an agent does not compute with them. Run is as it was, before steps and after them,
  and a deterministic engine keeps its virtual clock. A call that has no room for its arguments, or whose values are of
  an engine that its set-up replaces, is refused, and a globals module may be added between steps. An exception of the
  host's console goes through an entry and leaves none of its calls behind. The JavaScript host environment is there for a
  Call that comes first.

  The timing checks hold however slow the machine is: a wait is never too short, and one that should end early ends long
  before the timer or the timeout it did not wait for (LONG_MS). Prints "Pending work in steps: passed". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes, SysUtils, Math, HTTPClient.Types, Goccia.TimingUtils,
  Goccia.Capabilities,
  Goccia.Agent,
  Goccia.Clone,
  Goccia.Core,
  Goccia.Handles,
  Goccia.Embed,
  Goccia.FetchTransport,
  Goccia.HostAPI,
  Goccia.Promise,
  Goccia.VM,
  TestingPascalLibrary,
  TestingPascalLibrary.FileSystem;

const
  { longer than any step here takes on a busy machine }
  LONG_MS = 600000;
  WELL_BEFORE_MS = 300000;
  { how long another thread lets the engine's wait or script go on }
  AFTER_MS = 100;

type
  { does one thing after AFTER_MS }
  TLater = class(TThread)
  public
    WakeUp: IGocciaWakeHandle;
    Stop: IGocciaAbortHandle;
    Responder: IGocciaFetchResponder;
    procedure Execute; override;
  end;

  TTransport = class(TInterfacedObject, IGocciaFetchTransport)
  public
    Held: IGocciaFetchResponder;
    Requests: Integer;
    { answers by itself, on a thread }
    Answers: TLater;
    procedure Fetch(const ARequest: TGocciaFetchTransportRequest; const AResponder: IGocciaFetchResponder);
  end;

  { host work that is done after some waits, with 42 or the value of globalThis.answer }
  TWork = class(TGocciaEmbedderWork)
  public
    WaitsLeft: Integer;
    WithAnswer, Raises, HasPendingRaises: Boolean;
    { there is always more of it }
    Endless: Boolean;
    { asked for from inside the pump }
    WakeUp: IGocciaWakeHandle;
    Stop: IGocciaAbortHandle;
    { the engine's first root for it }
    Promise: TValue;
    function Mark: QWord; override;
    procedure DiscardFrom(AMark: QWord); override;
    function HasPending: Boolean; override;
    function Pump(ATimeoutMs: Cardinal): Boolean; override;
    procedure Discard; override;
  end;

  THost = class
  public
    Engine: TGocciaEngine;
    Lines: TStringList;
    LateModuleIsThere: Boolean;
    LateSource: UnicodeString;
    constructor Create(ADeterministic: Boolean = False; const ATransport: IGocciaFetchTransport = nil);
    destructor Destroy; override;
    { raises for the line "raise" }
    procedure Console(const AMethod, ALine: UnicodeString);
    procedure OtherConsole(const AMethod, ALine: UnicodeString);
    function LateModule(const ASpecifier: UnicodeString; var AAnswer: TGocciaModuleProviderAnswer): Boolean;
    { the console's lines since the last look, with a space between them }
    function Printed: string;
    { globalThis[AName](AArg) }
    function Call(const AName: string; AArg: TValue; out AValue: TValue): TGocciaRunResult;
  end;

var
  { of the native that calls into the engine from inside it }
  Nested: THost;
  NestedErrors: string;
  { the running call's deadline, as noteDeadline() found it }
  NotedDeadline: QWord;

procedure Check(ACondition: Boolean; const AMessage: string);
begin
  if not ACondition then raise Exception.Create(AMessage);
end;

procedure Expect(const AActual, AExpected, AWhat: string);
begin
  Check(AActual = AExpected, AWhat + ': expected "' + AExpected + '", got "' + AActual + '"');
end;

function Describe(const AResult: TGocciaRunResult): string;
begin
  Result := Format('ok=%s aborted=%d error="%s" pending=%s due=%d waiting=%s', [BoolToStr(AResult.Ok, True),
    Ord(AResult.Aborted), string(AResult.ErrorMessage), BoolToStr(AResult.HasPending, True), AResult.NextDueMs,
    BoolToStr(AResult.Waiting, True)]);
end;

procedure CheckOk(const AResult: TGocciaRunResult; const AWhat: string);
begin
  Check(AResult.Ok, AWhat + ': ' + Describe(AResult));
end;

procedure CheckDone(const AResult: TGocciaRunResult; const AWhat: string);
begin
  Check(AResult.Ok and not AResult.HasPending and not AResult.Waiting and (AResult.NextDueMs = -1),
    AWhat + ' should leave nothing: ' + Describe(AResult));
end;

procedure CheckFailed(const AResult: TGocciaRunResult; const AMessage, AWhat: string);
begin
  Check(not AResult.Ok and (AResult.Aborted = gaNone) and (Pos(AMessage, string(AResult.ErrorMessage)) > 0),
    AWhat + ' should fail with ' + AMessage + ': ' + Describe(AResult));
end;

procedure CheckAborted(const AResult: TGocciaRunResult; AAbort: TGocciaAbort; const AWhat: string);
begin
  Check(not AResult.Ok and (AResult.Aborted = AAbort) and not AResult.HasPending and not AResult.Waiting,
    AWhat + ' should end with abort ' + IntToStr(Ord(AAbort)) + ' and nothing left: ' + Describe(AResult));
end;

function Milliseconds: Double;
begin
  Result := GetNanoseconds / 1000000;
end;

procedure Respond(const AResponder: IGocciaFetchResponder);
var Answer: THTTPResponse;
begin
  Answer := Default(THTTPResponse);
  Answer.StatusCode := 200;
  Answer.Body := TEncoding.UTF8.GetBytes('the answer');
  AResponder.Respond(Answer);
end;

procedure TLater.Execute;
begin
  Sleep(AFTER_MS);
  if WakeUp <> nil then WakeUp.Wake;
  if Stop <> nil then Stop.Request;
  if Responder <> nil then Respond(Responder);
  WakeUp := nil;
  Stop := nil;
  Responder := nil;
end;

function Later: TLater;
begin
  Result := TLater.Create(True);
end;

procedure Finish(AThread: TLater);
begin
  AThread.WaitFor;
  AThread.Free;
end;

procedure TTransport.Fetch(const ARequest: TGocciaFetchTransportRequest; const AResponder: IGocciaFetchResponder);
begin
  Inc(Requests);
  Held := AResponder;
  if Answers = nil then Exit;
  Answers.Responder := AResponder;
  Held := nil;
  Answers.Start;
end;

function TWork.Mark: QWord;
begin
  Result := 0;
end;

procedure TWork.DiscardFrom(AMark: QWord);
begin
end;

function TWork.HasPending: Boolean;
begin
  if HasPendingRaises then raise Exception.Create('HasPending raises');
  Result := Promise <> VUndefined;
end;

function TWork.Pump(ATimeoutMs: Cardinal): Boolean;
var Answer: TValue;
begin
  Result := True;
  if Stop <> nil then Stop.Request;
  if Raises then
  begin
    if WakeUp <> nil then WakeUp.Wake;
    raise Exception.Create('the pump raises');
  end;
  if not HasPending or (ATimeoutMs = 0) then Exit;
  Dec(WaitsLeft);
  if WaitsLeft > 0 then Exit;
  if WakeUp <> nil then WakeUp.Wake;
  Answer := MkInt(42);
  if WithAnswer then Check(GetV(GlobalObj, AtomOf('answer'), Answer), 'answer is not there');
  ResolvePendingPromise(Promise, Answer);
  if Endless then Promise := NewPendingPromise else Promise := VUndefined;
end;

procedure TWork.Discard;
begin
  Promise := VUndefined;
end;

function SleepNative(AArgs: PValue; AArgc: Integer; var AValue: TValue): Boolean;
begin
  if AArgc >= 1 then Sleep(Trunc(NumOf(AArgs[1])));
  AValue := VUndefined;
  Result := True;
end;

function EnterNative(AArgs: PValue; AArgc: Integer; var AValue: TValue): Boolean;
var Value: TValue;
begin
  NestedErrors := string(Nested.Engine.RunPending(0).ErrorMessage) + '; ' +
    string(Nested.Engine.Start('/inner.js', '1').ErrorMessage) + '; ' +
    string(Nested.Engine.Call(VUndefined, VUndefined, [], Value).ErrorMessage);
  AValue := VUndefined;
  Result := True;
end;

{ setContext(value): the async context, a Map or undefined, as AsyncLocalStorage's run sets it }
function SetContextNative(AArgs: PValue; AArgc: Integer; var AValue: TValue): Boolean;
begin
  if AArgc >= 1 then SetAsyncContext(AArgs[1]) else SetAsyncContext(VUndefined);
  AValue := VUndefined;
  Result := True;
end;

{ noteDeadline(): notes the deadline the running call has }
function NoteDeadlineNative(AArgs: PValue; AArgc: Integer; var AValue: TValue): Boolean;
begin
  NotedDeadline := LimitDeadline;
  AValue := VUndefined;
  Result := True;
end;

constructor THost.Create(ADeterministic: Boolean; const ATransport: IGocciaFetchTransport);
var Err: UnicodeString; Profile: TLangProfile;
begin
  inherited Create;
  Lines := TStringList.Create;
  LateSource := 'export const name = "late";';
  Engine := TGocciaEngine.Create;
  Profile := Engine.Profile;
  Profile.WhileLoop := True;
  Engine.Profile := Profile;
  Engine.Deterministic := ADeterministic;
  Engine.Capabilities := TGocciaCapabilities.None.Allow(gcNet, 'example.test').Allow(gcNet, '127.0.0.1');
  Engine.FetchTransport := ATransport;
  Engine.OnConsole := Console;
  Check(Engine.PrepareHost(Err), 'host setup: ' + string(Err));
  DefineNative(GlobalObj, 'sleep', @SleepNative, 1);
  DefineNative(GlobalObj, 'enter', @EnterNative, 0);
  DefineNative(GlobalObj, 'setContext', @SetContextNative, 1);
  DefineNative(GlobalObj, 'noteDeadline', @NoteDeadlineNative, 0);
end;

destructor THost.Destroy;
begin
  Engine.Free;
  Lines.Free;
  inherited Destroy;
end;

procedure THost.Console(const AMethod, ALine: UnicodeString);
begin
  if ALine = 'raise' then raise Exception.Create('the console raises');
  Lines.Add(string(ALine));
end;

procedure THost.OtherConsole(const AMethod, ALine: UnicodeString);
begin
  Lines.Add('other ' + string(ALine));
end;

function THost.LateModule(const ASpecifier: UnicodeString; var AAnswer: TGocciaModuleProviderAnswer): Boolean;
begin
  if LateModuleIsThere then
  begin
    AAnswer.Kind := mpaSource;
    AAnswer.Source := LateSource;
  end
  else AAnswer.Kind := mpaLater;
  Result := True;
end;

function THost.Printed: string;
var I: Integer;
begin
  Result := '';
  for I := 0 to Lines.Count - 1 do
  begin
    if I > 0 then Result := Result + ' ';
    Result := Result + Lines[I];
  end;
  Lines.Clear;
end;

function THost.Call(const AName: string; AArg: TValue; out AValue: TValue): TGocciaRunResult;
var F: TValue;
begin
  Check(GetV(GlobalObj, AtomOf(UnicodeString(AName)), F), AName + ' is not there');
  Result := Engine.Call(F, VUndefined, [AArg], AValue);
end;

function NewWork(AHost: THost; AWaits: Integer): TWork;
begin
  Result := TWork.Create;
  Result.Promise := VUndefined;
  Result.WaitsLeft := AWaits;
  AHost.Engine.SetHostWork(Result);
  AddRoot(@Result.Promise);
  Result.Promise := NewPendingPromise;
  Check(InjectGlobalBinding('hostPromise', Result.Promise), 'could not install hostPromise');
end;

{ RunPending until nothing is left, the last result }
function RunAll(AHost: THost): TGocciaRunResult;
begin
  repeat
    Result := AHost.Engine.RunPending(-1);
  until not Result.Ok or not Result.HasPending;
end;

{ what is ready runs, and nothing waits for more than it was given }
procedure CheckWhatEachEntryRuns;
var Host: THost; R: TGocciaRunResult; Value: TValue; Began: Double; Bytes: TBytes; Packed_: RawByteString;
  TestEngine: TGocciaEngine;
begin
  Host := THost.Create;
  try
    Host.Engine.ResultForm := grfString;
    R := Host.Engine.Start('/start.js',
      'globalThis.add = (n) => { Promise.resolve().then(() => console.log("then"));' +
      '  setTimeout(() => console.log("timer"), 0); return n + 1; };' +
      'Promise.resolve().then(() => console.log("first"));' +
      'setTimeout(() => console.log("start timer"), 0);' +
      '"value"');
    CheckOk(R, 'Start');
    Check(R.Compiled and R.HasResult and (R.ResultText = 'value') and R.HasPending and not R.Waiting, 'Start: ' +
      Describe(R));
    Expect(Host.Printed, 'first', 'Start runs the ready promise callbacks and no timer');
    R := Host.Call('add', MkInt(41), Value);
    CheckOk(R, 'Call');
    Check((Value = MkInt(42)) and (R.ResultText = '42') and R.HasPending, 'Call returns the function''s value: ' +
      Describe(R));
    Expect(Host.Printed, 'then', 'Call runs the ready promise callbacks and no timer');
    { a zero delay is a millisecond, so the first of these may still wait for it }
    R := Host.Engine.RunPending(-1);
    while R.Ok and R.HasPending do R := Host.Engine.RunPending(-1);
    CheckDone(R, 'the timers');
    Expect(Host.Printed, 'start timer timer', 'RunPending runs the timers');
    Began := Milliseconds;
    CheckDone(Host.Engine.RunPending(LONG_MS), 'RunPending with nothing left');
    Check(Milliseconds - Began < WELL_BEFORE_MS, 'RunPending does not wait when nothing is left');
    R := Host.Engine.Start('/syntax.js', 'const = ;');
    Check(not R.Ok and not R.Compiled and (R.ErrorName = 'SyntaxError') and not R.HasPending, 'a syntax error: ' +
      Describe(R));
    { an entry that throws, and a call that throws, leave the work that is there }
    CheckOk(Host.Engine.Start('/kept.js', 'setTimeout(() => console.log("kept"), 1);' +
      'globalThis.fails = (n) => { throw new RangeError("call " + n); };'), 'an entry with a timer');
    CheckFailed(Host.Engine.Start('/throws.js', 'throw new RangeError("entry");'), 'RangeError: entry',
      'an entry that throws');
    R := Host.Call('fails', MkInt(7), Value);
    CheckFailed(R, 'RangeError: call 7', 'a call that throws');
    Check(R.HasPending and IsObject(Value), 'a call that throws gives the value it threw: ' + Describe(R));
    CheckFailed(Host.Engine.Call(MkInt(1), VUndefined, [], Value), 'TypeError', 'a call of what is not a function');
    CheckDone(Host.Engine.RunPending(-1), 'the timer that was kept');
    Expect(Host.Printed, 'kept', 'work an entry left stays when a later one throws');
    { the conversion of the value runs script too, whose promise callbacks are the entry's }
    R := Host.Engine.Start('/converted.js', 'globalThis.converted = () => ({ toString() {' +
      ' queueMicrotask(() => console.log("converted")); return "text"; } }); converted();');
    CheckDone(R, 'an entry whose value converts itself');
    Check(R.ResultText = 'text', 'an entry whose value converts itself: ' + string(R.ResultText));
    Expect(Host.Printed, 'converted', 'what the conversion of an entry''s value queued');
    CheckDone(Host.Call('converted', VUndefined, Value), 'a call whose value converts itself');
    Expect(Host.Printed, 'converted', 'what the conversion of a call''s value queued');
    { a bytecode file }
    Check(Host.Engine.CompileArtifact('/packed.js', 'setTimeout(() => console.log("packed timer"), 1); "packed";',
      Bytes, R),
      'the bytecode file: ' + string(R.ErrorMessage));
    SetString(Packed_, PAnsiChar(@Bytes[0]), Length(Bytes));
    R := Host.Engine.StartArtifact('/packed.gbc', Packed_);
    Check(R.Ok and (R.ResultText = 'packed') and R.HasPending, 'StartArtifact: ' + Describe(R));
    CheckDone(Host.Engine.RunPending(-1), 'the timer of a bytecode file');
    Expect(Host.Printed, 'packed timer', 'StartArtifact');
    { from inside the engine }
    Nested := Host;
    CheckOk(Host.Engine.Start('/enter.js', 'enter();'), 'a native that enters the engine');
    Check((Pos('RunPending', NestedErrors) = 1) and (Pos('; Start', NestedErrors) > 0) and (Pos('; Call',
      NestedErrors) > 0),
      'an entry inside an entry should be refused: ' + NestedErrors);
  finally
    Host.Free;
  end;
  { the limits and errors of a test engine are its suites' }
  TestEngine := TGocciaEngine.Create;
  try
    TestEngine.TestMode := True;
    CheckFailed(TestEngine.RunPending(0), 'RunPending cannot be called on a test or benchmark engine', 'a test engine');
  finally
    TestEngine.Free;
  end;
end;

procedure CheckRealTimers;
var Host: THost; R: TGocciaRunResult; Began: Double; Value: TValue; Turns: Integer;
begin
  Host := THost.Create;
  try
    Began := Milliseconds;
    R := Host.Engine.Start('/timer.js', 'setTimeout(() => console.log("fired"), 300);');
    Check(R.Ok and R.HasPending and (R.NextDueMs > 0) and (R.NextDueMs <= 300), 'when the timer is due: ' +
      Describe(R));
    { a turn that waits for less than the timer }
    R := Host.Engine.RunPending(20);
    Check(Milliseconds - Began >= 20, 'RunPending waits as long as it is asked to while nothing is ready');
    if Milliseconds - Began < 300 then
    begin
      Check(R.Ok and R.HasPending, 'the timer is left after a wait that is too short: ' + Describe(R));
      Expect(Host.Printed, '', 'a timer does not fire before its time');
    end;
    while R.Ok and R.HasPending do R := Host.Engine.RunPending(-1);
    CheckDone(R, 'the timer');
    Check(Milliseconds - Began >= 299, Format('a timer of 300 ms fired after %.1f ms', [Milliseconds - Began]));
    Expect(Host.Printed, 'fired', 'the timer');

    { the host stalls past both timers and several periods of the interval: one turn that waits for nothing runs what
      is due, in its order, and the interval once }
    CheckOk(Host.Engine.Start('/stall.js', 'setTimeout(() => console.log("second"), 60);' +
      'setTimeout(() => { console.log("first"); setTimeout(() => console.log("after"), 1); }, 30);' +
      'setInterval(() => console.log("tick"), 50); setTimeout(() => console.log("far"), ' + IntToStr(LONG_MS) + ');'),
      'the timers before the stall');
    Sleep(400);
    R := Host.Engine.RunPending(0);
    Expect(Host.Printed, 'first tick second', 'the turn after a stall');
    Check(R.Ok and R.HasPending and (R.NextDueMs >= 0) and (R.NextDueMs <= 50), 'after a stall: ' + Describe(R));
    Host.Engine.Free;
    Host.Engine := nil;
  finally
    Host.Free;
  end;

  { a callback of the turn that takes long: an interval that is late by then is next due a whole period after it fires }
  Host := THost.Create;
  try
    CheckOk(Host.Engine.Start('/slow.js', 'globalThis.at = []; setTimeout(() => sleep(200), 40);' +
      'const ticks = setInterval(() => { at.push(performance.now()); if (at.length === 2) clearInterval(ticks); }, 50);' +
      'globalThis.gap = () => at[1] - at[0];'), 'an interval beside a slow callback');
    Sleep(100);
    CheckDone(RunAll(Host), 'an interval beside a slow callback');
    CheckOk(Host.Call('gap', VUndefined, Value), 'its gap');
    Check(NumOf(Value) >= 49, Format('an interval that was late fired again after %.1f ms', [NumOf(Value)]));
  finally
    Host.Free;
  end;

  { the time the script measures is the time its timers wait, and a callback that always starts another timer, or
    another promise callback at each, does not keep a turn from ending }
  Host := THost.Create;
  try
    CheckOk(Host.Engine.Start('/chain.js',
      'globalThis.fired = 0; const again = () => { fired++; setTimeout(again, 0); }; again();' +
      'globalThis.count = () => fired;'), 'a chain of timers');
    Turns := 0;
    Began := Milliseconds;
    while (Milliseconds - Began < 100) or (Turns < 5) do
    begin
      R := Host.Engine.RunPending(5);
      Check(R.Ok and R.HasPending, 'a chain of timers goes on: ' + Describe(R));
      Inc(Turns);
    end;
    R := Host.Call('count', VUndefined, Value);
    Check(R.Ok and (NumOf(Value) >= 2) and (NumOf(Value) <= Turns + 1),
      Format('a turn runs one timer of a chain: %g in %d turns', [NumOf(Value), Turns]));
  finally
    Host.Free;
  end;
end;

procedure CheckWaitingModules;
var Host: THost; R: TGocciaRunResult; Value: TValue; Err: UnicodeString; Work: TWork;
begin
  Host := THost.Create;
  Work := nil;
  try
    { on a timer }
    R := Host.Engine.Start('/timer.mjs',
      'console.log("before"); await new Promise((r) => setTimeout(r, 20)); console.log("after");');
    Check(R.Ok and R.IsModule and R.Waiting and R.HasPending and not R.HasResult, 'a module that waits: ' +
      Describe(R));
    Expect(Host.Printed, 'before', 'a module that waits');
    while R.Ok and R.HasPending do R := Host.Engine.RunPending(-1);
    CheckDone(R, 'a module that waited');
    Expect(Host.Printed, 'after', 'a module that waited');

    { on an Atomics.waitAsync wait that nothing notifies }
    R := Host.Engine.Start('/wait.mjs',
      'console.log(await Atomics.waitAsync(new Int32Array(new SharedArrayBuffer(8)), 0, 0, 20).value);');
    Check(R.Ok and R.Waiting and R.HasPending and (R.NextDueMs <= 20), 'a module that waits for shared memory: ' +
      Describe(R));
    while R.Ok and R.HasPending do R := Host.Engine.RunPending(-1);
    CheckDone(R, 'a module that waited for shared memory');
    Expect(Host.Printed, 'timed-out', 'a module that waited for shared memory');

    { without a timeout it is work only once it is notified }
    R := Host.Engine.Start('/notified.mjs', 'const v = new Int32Array(new SharedArrayBuffer(8));' +
      'globalThis.notify = () => Atomics.notify(v, 0); console.log(await Atomics.waitAsync(v, 0, 0).value);');
    Check(R.Ok and R.Waiting and not R.HasPending, 'a module that waits to be notified: ' + Describe(R));
    R := Host.Engine.RunPending(LONG_MS);
    Check(R.Ok and R.Waiting and not R.HasPending, 'RunPending does not wait for it: ' + Describe(R));
    R := Host.Call('notify', VUndefined, Value);
    Check(R.Ok and R.HasPending and (R.NextDueMs = 0), 'a module that was notified: ' + Describe(R));
    CheckDone(Host.Engine.RunPending(LONG_MS), 'a module that was notified');
    Expect(Host.Printed, 'ok', 'a module that was notified');

    { on the host alone: nothing is left to run, and the module still waits }
    R := Host.Engine.Start('/host.mjs',
      'const value = await new Promise((r) => { globalThis.arrive = r; }); console.log("got", value);' +
      'await null; throw new RangeError("late failure");');
    Check(R.Ok and R.Waiting and not R.HasPending and (R.NextDueMs = -1), 'a module that waits for the host: ' +
      Describe(R));
    R := Host.Engine.RunPending(LONG_MS);
    Check(R.Ok and R.Waiting and not R.HasPending, 'RunPending does not wait for the host: ' + Describe(R));
    R := Host.Call('arrive', MkInt(7), Value);
    Check(R.Ok and R.HasPending and (R.NextDueMs = 0) and not R.Waiting, 'the call that lets a module go on: ' +
      Describe(R));
    Expect(Host.Printed, 'got 7', 'a module goes on in the call that settles its wait');
    R := Host.Engine.RunPending(0);
    CheckFailed(R, 'RangeError: late failure', 'a module that fails after it waited');
    Check((Pos('host.mjs', string(R.ErrorFile)) > 0) and not R.Waiting, 'its failure names its file: ' +
      string(R.ErrorFile));
    CheckDone(Host.Engine.RunPending(0), 'the module''s failure is returned once');
    { one that fails before its first step ends fails that step, and leaves the timer it started }
    CheckFailed(Host.Engine.Start('/early.mjs', 'setTimeout(() => console.log("kept"), 5); await null;' +
      'throw new RangeError("early failure");'), 'RangeError: early failure', 'a module that fails in its first step');
    CheckDone(Host.Engine.RunPending(LONG_MS), 'what a module that failed left');
    Expect(Host.Printed, 'kept', 'what a module that failed left');

    { a Script's imports: it runs once they are there }
    Host.Engine.SourceKind := gskScript;
    Check(Host.Engine.DefineInlineVirtualModule('slow=await new Promise((r) => setTimeout(r, 20));' +
      ' export const name = "slow";', '', Err),
      string(Err));
    R := Host.Engine.Start('/imports.js',
      'import { name } from "slow"; console.log(name); Promise.resolve().then(() => console.log("then"));');
    Check(R.Ok and R.Waiting and R.HasPending, 'a Script whose imports wait: ' + Describe(R));
    Expect(Host.Printed, '', 'a Script whose imports wait does not run');
    while R.Ok and R.HasPending do R := Host.Engine.RunPending(-1);
    CheckDone(R, 'a Script whose imports waited');
    Expect(Host.Printed, 'slow then', 'a Script whose imports waited');
    Host.Engine.SourceKind := gskDetect;

    { on a module its provider has not got }
    Check(Host.Engine.DefineModuleProvider('host:late', Host.LateModule, Err), string(Err));
    R := Host.Engine.Start('/late.mjs', 'const { name } = await import("host:late"); console.log(name);');
    Check(R.Ok and R.Waiting and R.HasPending and (R.NextDueMs = -1), 'an import whose module is late: ' + Describe(R));
    R := Host.Engine.RunPending(10);
    Check(R.Ok and R.Waiting and R.HasPending, 'an import whose module is still late: ' + Describe(R));
    Host.LateModuleIsThere := True;
    Host.Engine.ResumeImports;
    R := Host.Engine.RunPending(LONG_MS);
    while R.Ok and R.HasPending do R := Host.Engine.RunPending(-1);
    CheckDone(R, 'an import whose module came');
    Expect(Host.Printed, 'late', 'an import whose module came');

    { on the host's own work source }
    Work := NewWork(Host, 3);
    R := Host.Engine.Start('/work.mjs', 'console.log(await hostPromise);');
    Check(R.Ok and R.Waiting and R.HasPending, 'a module that waits for host work: ' + Describe(R));
    CheckDone(Host.Engine.RunPending(-1), 'host work that is done');
    Expect(Host.Printed, '42', 'host work that is done');
    Host.Engine.SetHostWork(nil);
  finally
    Host.Free;
    Work.Free;
  end;
end;

procedure CheckWake;
var Host: THost; R: TGocciaRunResult; Thread: TLater; WakeUp: IGocciaWakeHandle; Began: Double; Work: TWork;
  Raised: Boolean;
begin
  { a wake that comes during a wait, together with something to run, ends that wait and no other }
  Host := THost.Create;
  Work := nil;
  try
    CheckOk(Host.Engine.Start('/far.js', 'setTimeout(() => {}, ' + IntToStr(LONG_MS) + ');'), 'a far timer');
    Work := NewWork(Host, 1);
    Work.WakeUp := Host.Engine.WakeHandle;
    CheckOk(Host.Engine.Start('/reaction.js', 'hostPromise.then((v) => console.log(v));'), 'host work');
    R := Host.Engine.RunPending(-1);
    Check(R.Ok and R.HasPending, 'a wait with a wake and an answer: ' + Describe(R));
    Expect(Host.Printed, '42', 'a wait with a wake and an answer');
    Began := Milliseconds;
    CheckOk(Host.Engine.RunPending(50), 'the wait after it');
    Check(Milliseconds - Began >= 50, 'a wake that came during a wait ended the next one too');
    { also when the host's work raises out of that wait }
    Work.Promise := NewPendingPromise;
    Work.Raises := True;
    Raised := False;
    try
      Host.Engine.RunPending(-1);
    except
      on E: Exception do Raised := E.Message = 'the pump raises';
    end;
    Work.Raises := False;
    Work.WaitsLeft := MaxInt;
    Began := Milliseconds;
    CheckOk(Host.Engine.RunPending(50), 'the wait after a pump that raised');
    Check(Raised and (Milliseconds - Began >= 50), 'a wake that came during a wait that raised ended the next one too');
  finally
    Host.Free;
    Work.Free;
  end;

  Host := THost.Create;
  try
    CheckOk(Host.Engine.Start('/wake.js', 'setTimeout(() => console.log("fired"), ' + IntToStr(LONG_MS) + ');'),
      'a far timer');
    WakeUp := Host.Engine.WakeHandle;
    Thread := Later;
    Thread.WakeUp := WakeUp;
    Began := Milliseconds;
    Thread.Start;
    R := Host.Engine.RunPending(-1);
    Check(R.Ok and R.HasPending and (Milliseconds - Began < WELL_BEFORE_MS), 'a wake ends a wait: ' + Describe(R));
    Finish(Thread);
    { one that comes between two waits ends the next, and only that one }
    WakeUp.Wake;
    WakeUp.Wake;
    Began := Milliseconds;
    R := Host.Engine.RunPending(-1);
    Check(R.Ok and R.HasPending and (Milliseconds - Began < WELL_BEFORE_MS), 'a wake ends the next wait: ' +
      Describe(R));
    Began := Milliseconds;
    R := Host.Engine.RunPending(50);
    Check(R.Ok and R.HasPending and (Milliseconds - Began >= 50), 'a wake ends one wait: ' + Describe(R));
    Expect(Host.Printed, '', 'no wake fires the timer');
    { a call that has something to return does not wait, so the wake is still there for the next }
    CheckOk(Host.Engine.Start('/held.js', 'queueMicrotask(() => { throw new RangeError("held"); });'),
      'a callback that throws');
    WakeUp.Wake;
    CheckFailed(Host.Engine.RunPending(-1), 'RangeError: held', 'the error that was held');
    CheckOk(Host.Engine.RunPending(0), 'a look that waits for nothing');
    Began := Milliseconds;
    R := Host.Engine.RunPending(-1);
    Check(R.Ok and R.HasPending and (Milliseconds - Began < WELL_BEFORE_MS), 'a wake waits for a wait: ' +
      Describe(R));
  finally
    Host.Free;
  end;
  WakeUp.Wake;
end;

procedure CheckLimits;
const
  ENTRY = 'globalThis.endless = () => { while (true) {} }; globalThis.one = () => 1;' +
    'globalThis.noted = () => { noteDeadline(); endless(); };' +
    'globalThis.later = () => { setTimeout(() => console.log("dropped"), 1); };' +
    'globalThis.endlessThen = () => { Promise.resolve().then(endless); };' +
    'globalThis.endlessTimer = () => { setTimeout(endless, 0); setTimeout(() => console.log("dropped"), 1); };';
var Host: THost; R: TGocciaRunResult; Thread: TLater; Value: TValue; Began: Double; Stop: IGocciaAbortHandle;
  Work: TWork; Err: UnicodeString; Raised: Boolean; CallBegan, CallEnded: QWord;

  { the engine still runs calls and has no work left. Off the time limit in force, which it is not about and which a
    busy machine can spend before a call ends (#3683) }
  procedure CheckUsable(const AWhat: string);
  var Limit: Int64;
  begin
    Limit := Host.Engine.TimeoutMs;
    Host.Engine.TimeoutMs := 0;
    R := Host.Call('one', VUndefined, Value);
    CheckDone(R, 'the engine after ' + AWhat);
    Check(Value = MkInt(1), 'the engine after ' + AWhat + ' runs calls');
    CheckDone(Host.Engine.RunPending(0), 'the engine after ' + AWhat);
    Expect(Host.Printed, '', 'the work before ' + AWhat + ' is gone');
    Host.Engine.TimeoutMs := Limit;
  end;

  { a call that starts a timer for the case that follows: off the time limit in force, as CheckUsable }
  procedure StartTimer(const AName, AWhat: string);
  var Limit: Int64;
  begin
    Limit := Host.Engine.TimeoutMs;
    Host.Engine.TimeoutMs := 0;
    CheckOk(Host.Call(AName, VUndefined, Value), AWhat);
    Host.Engine.TimeoutMs := Limit;
  end;

begin
  Work := nil;
  Host := THost.Create;
  try
    CheckOk(Host.Engine.Start('/limits.js', ENTRY), 'the functions');

    { a time limit }
    Host.Engine.TimeoutMs := 100;
    StartTimer('later', 'a call that starts a timer');
    { by the limit's own clock, GetTickMilliseconds: on Windows it moves 10 to 16 ms at a time, so by a finer one a
      limit that was kept can look some ms short }
    CallBegan := GetTickMilliseconds;
    R := Host.Call('noted', VUndefined, Value);
    CallEnded := GetTickMilliseconds;
    CheckAborted(R, gaTimeout, 'a call without an end');
    Check(NotedDeadline >= CallBegan + 100,
      Format('a call with a time limit of 100 ms got its deadline %d ms after it began', [Int64(NotedDeadline - CallBegan)]));
    Check((CallEnded >= NotedDeadline) and (Value = VUndefined),
      Format('a call ended %d ms before its deadline', [Int64(NotedDeadline - CallEnded)]));
    CheckUsable('a call its time limit ended');
    CheckAborted(Host.Call('endlessThen', VUndefined, Value), gaTimeout, 'a call whose promise callback has no end');
    CheckUsable('a promise callback its time limit ended');
    StartTimer('endlessTimer', 'a call that starts an endless timer');
    CheckAborted(Host.Engine.RunPending(-1), gaTimeout, 'a timer callback without an end');
    CheckUsable('a timer callback its time limit ended');
    { the limit is each entry's own, and a wait is not on it. The start is not what this is about, and starts without
      the limit, which a slow or busy machine could spend before it ends (#3683) }
    Host.Engine.TimeoutMs := 0;
    CheckOk(Host.Engine.Start('/wait.js', 'setTimeout(() => console.log("fired"), 400);'),
      'a timer past the time limit');
    Host.Engine.TimeoutMs := 100;
    R := Host.Engine.RunPending(-1);
    while R.Ok and R.HasPending do R := Host.Engine.RunPending(-1);
    CheckDone(R, 'a wait longer than the time limit');
    Expect(Host.Printed, 'fired', 'a wait longer than the time limit');
    { a native function that runs past the time limit, with no script after it }
    Host.Engine.TimeoutMs := 50;
    StartTimer('later', 'a call that starts a timer');
    CheckAborted(Host.Call('sleep', MkInt(200), Value), gaTimeout, 'a native function past the time limit');
    CheckUsable('a native function its time limit ended');
    Host.Engine.TimeoutMs := 0;

    { an instruction limit }
    Host.Engine.MaxInstructions := 100000;
    CheckOk(Host.Call('later', VUndefined, Value), 'a call that starts a timer');
    R := Host.Call('endless', VUndefined, Value);
    CheckAborted(R, gaInstructionLimit, 'a call without an end');
    Check(R.HasInstructionCount, 'a call under an instruction limit reports its count');
    CheckUsable('a call its instruction limit ended');
    CheckOk(Host.Call('endlessTimer', VUndefined, Value), 'a call that starts an endless timer');
    CheckAborted(Host.Engine.RunPending(-1), gaInstructionLimit, 'a timer callback without an end');
    CheckUsable('a timer callback its instruction limit ended');
    { waiting is not charged: a timer that is far away is looked at between the pumps }
    CheckOk(Host.Engine.Start('/idle.js', 'const far = setTimeout(() => {}, ' + IntToStr(LONG_MS) + ');' +
      'globalThis.stopFar = () => clearTimeout(far);'), 'a far timer');
    Host.Engine.MaxInstructions := 1000;
    Work := NewWork(Host, 3000);
    CheckOk(Host.Engine.Start('/reaction.js', 'hostPromise.then(() => {});'), 'what the host''s work lets go on');
    CheckOk(Host.Engine.RunPending(-1), 'a wait of many pumps');
    Check(Work.Promise = VUndefined, 'the wait ends with the host''s work');
    Host.Engine.SetHostWork(nil);
    CheckDone(Host.Call('stopFar', VUndefined, Value), 'the far timer stopped');
    Host.Engine.MaxInstructions := 0;

    { script that the host's work runs while it is pumped is on the time limit, however short each piece is }
    CheckOk(Host.Engine.Start('/answer.js', 'globalThis.answer = { get then() { sleep(5); return undefined; } };'),
      'an answer with a getter');
    Work.Endless := True;
    Work.WithAnswer := True;
    Work.WaitsLeft := 0;
    Work.Promise := NewPendingPromise;
    Host.Engine.SetHostWork(Work);
    Host.Engine.TimeoutMs := 100;
    CheckAborted(Host.Engine.RunPending(-1), gaTimeout, 'script that the host''s work runs again and again');
    Host.Engine.TimeoutMs := 0;
    CheckUsable('script that the host''s work ran');

    { what a step left is known also when the host's own work kept the entry from reporting it: the abort that comes next
      takes the module with it, which then loads again }
    Check(Host.Engine.DefineInlineVirtualModule('once=globalThis.times = (globalThis.times ?? 0) + 1;' +
      ' await new Promise((r) => setTimeout(r, 1)); export const count = globalThis.times;', '', Err), string(Err));
    Work.Promise := NewPendingPromise;
    Work.HasPendingRaises := True;
    Raised := False;
    try
      Host.Engine.Start('/once.js', 'import("once");');
    except
      on E: Exception do Raised := E.Message = 'HasPending raises';
    end;
    Work.HasPendingRaises := False;
    Check(Raised, 'host work whose HasPending raises');
    Host.Engine.TimeoutMs := 50;
    CheckAborted(Host.Call('endless', VUndefined, Value), gaTimeout, 'the call after it');
    Host.Engine.TimeoutMs := 0;
    Host.Engine.SetHostWork(nil);
    CheckOk(Host.Engine.Start('/again.js', 'import("once").then((m) => console.log(m.count));'), 'the module again');
    CheckDone(RunAll(Host), 'the module again');
    Expect(Host.Printed, '2', 'a module that an abort cut short loads again');

    { a timer's callback that a limit ends leaves neither its async context nor its nesting level behind, after which a
      zero delay is four milliseconds }
    CheckOk(Host.Engine.Start('/nested.js', '{ let level = 0; setContext(new Map());' +
      'const next = () => { if (++level === 9) while (true) {} setTimeout(next, 0); }; setTimeout(next, 0);' +
      'setContext(undefined); }'), 'nested timers');
    Host.Engine.TimeoutMs := 50;
    CheckAborted(RunAll(Host), gaTimeout, 'a nested timer without an end');
    Host.Engine.TimeoutMs := 0;
    Check(GetAsyncContext = VUndefined, 'the async context of a callback that was stopped');
    R := Host.Engine.Start('/zero.js', 'setTimeout(() => {}, 0);');
    Check(R.Ok and (R.NextDueMs >= 0) and (R.NextDueMs <= 1), 'a timer after a nested one that was stopped: ' + Describe(R));
    CheckDone(RunAll(Host), 'a timer after a nested one that was stopped');

    { a frame limit too low for a look at the timers does not hide them }
    CheckOk(Host.Engine.Start('/frames.js', 'setTimeout(() => console.log("fired"), 1);'), 'a timer');
    Host.Engine.MaxFrames := 1;
    R := Host.Call('one', VUndefined, Value);
    Check(R.Ok and R.HasPending and (R.NextDueMs >= 0), 'a timer under a low frame limit: ' + Describe(R));
    Host.Engine.MaxFrames := 0;
    CheckDone(RunAll(Host), 'the timer under a low frame limit');
    Expect(Host.Printed, 'fired', 'the timer under a low frame limit');

    { a stop request from another thread: a call, a wait and an entry that had not begun }
    CheckOk(Host.Call('later', VUndefined, Value), 'a call that starts a timer');
    Thread := Later;
    Thread.Stop := Host.Engine.CaptureAbortHandle;
    Thread.Start;
    CheckAborted(Host.Call('endless', VUndefined, Value), gaHostAbort, 'a call that is stopped');
    Finish(Thread);
    CheckUsable('a call that was stopped');
    CheckOk(Host.Engine.Start('/far.js', 'setTimeout(() => console.log("fired"), ' + IntToStr(LONG_MS) + ');'),
      'a far timer');
    Thread := Later;
    Thread.Stop := Host.Engine.CaptureAbortHandle;
    Began := Milliseconds;
    Thread.Start;
    CheckAborted(Host.Engine.RunPending(-1), gaHostAbort, 'a wait that is stopped');
    Check(Milliseconds - Began < WELL_BEFORE_MS, 'a stop request ends a wait');
    Finish(Thread);
    CheckUsable('a wait that was stopped');
    { it made nothing, so it drops nothing }
    CheckOk(Host.Engine.Start('/kept.js', 'setTimeout(() => console.log("kept"), 1);'), 'a timer');
    Stop := Host.Engine.CaptureAbortHandle;
    Stop.Request;
    R := Host.Call('one', VUndefined, Value);
    Check(not R.Ok and (R.Aborted = gaHostAbort) and R.HasPending and (Value = VUndefined),
      'a call that is stopped before it began leaves the work before it: ' + Describe(R));
    CheckDone(Host.Engine.RunPending(-1), 'the work before a call that was stopped before it began');
    Expect(Host.Printed, 'kept', 'the work before a call that was stopped before it began');
  finally
    Host.Free;
    Work.Free;
  end;
end;

procedure CheckCallbackErrors;
var Host: THost; R: TGocciaRunResult; Value: TValue; Errors: string; Work: TWork; Top, Turns: Integer; Raised: Boolean;
  Values: IGocciaValues; Later, Promise, Reason: TGocciaHandle; State: TGocciaPromiseState;
begin
  Host := THost.Create;
  try
    Host.Engine.FailOnUnhandledRejection := True;
    CheckOk(Host.Engine.Start('/errors.js',
      'setTimeout(() => { Promise.resolve().then(() => console.log("then")); throw new RangeError("one"); }, 1);' +
      'setTimeout(() => { throw new RangeError("two"); }, 2); setTimeout(() => console.log("last"), 3);' +
      'globalThis.inThen = () => { queueMicrotask(() => { throw new RangeError("three"); });' +
      '  queueMicrotask(() => console.log("next")); return 5; };' +
      'globalThis.rejects = () => { Promise.reject(new RangeError("four"));' +
      '  Promise.reject(new RangeError("five")); };'),
      'the callbacks');
    Errors := '';
    repeat
      R := Host.Engine.RunPending(-1);
      Check(R.Aborted = gaNone, 'an error of a callback ends its callback alone: ' + Describe(R));
      if not R.Ok then Errors := Errors + string(R.ErrorMessage) + ';';
    until not R.HasPending;
    Expect(Errors, 'RangeError: one;RangeError: two;', 'each timer''s error is returned');
    Expect(Host.Printed, 'then last', 'an error leaves the other work in place');

    { the error of a promise callback that a call ran }
    R := Host.Call('inThen', VUndefined, Value);
    Check(R.Ok and (Value = MkInt(5)) and R.HasPending and (R.NextDueMs = 0), 'a call whose callback throws: ' +
      Describe(R));
    Expect(Host.Printed, 'next', 'the callbacks after one that throws');
    CheckFailed(Host.Engine.RunPending(-1), 'RangeError: three', 'the error of a call''s callback');
    CheckDone(Host.Engine.RunPending(-1), 'an error that was returned');

    { rejections nothing handles, when they count as errors }
    R := Host.Call('rejects', VUndefined, Value);
    Check(R.Ok and R.HasPending and (R.NextDueMs = 0), 'a call that leaves rejections: ' + Describe(R));
    CheckFailed(Host.Engine.RunPending(-1), 'RangeError: four', 'the first rejection');
    CheckFailed(Host.Engine.RunPending(-1), 'RangeError: five', 'the second rejection');
    CheckDone(Host.Engine.RunPending(-1), 'rejections that were returned');
    Host.Engine.FailOnUnhandledRejection := False;
    CheckDone(Host.Call('rejects', VUndefined, Value), 'rejections that do not count');
    CheckDone(Host.Engine.RunPending(-1), 'rejections that do not count');
    { nor do they once the host asks for the later ones }
    CheckDone(Host.Call('rejects', VUndefined, Value), 'rejections that do not count');
    Host.Engine.FailOnUnhandledRejection := True;
    CheckDone(Host.Engine.RunPending(-1), 'rejections from before they counted');
    Host.Engine.FailOnUnhandledRejection := False;
    CheckOk(Host.Engine.Run('/ignored.js', 'rejects();'), 'a run whose rejections do not count');
    Host.Engine.FailOnUnhandledRejection := True;
    CheckOk(Host.Engine.Run('/after.js', '1;'), 'a run after rejections that did not count');
    { one that a callback handles which an error kept from running }
    CheckOk(Host.Engine.Start('/handled.js', 'setTimeout(() => { const p = Promise.reject("handled");' +
      'queueMicrotask(() => p.catch(() => {})); throw new RangeError("callback"); }, 0);'), 'a rejection handled late');
    CheckFailed(Host.Engine.RunPending(-1), 'RangeError: callback', 'the callback''s error');
    CheckDone(Host.Engine.RunPending(-1), 'a rejection that its callback handles');
    { those that are handled make no list }
    CheckOk(Host.Engine.Start('/quiet.js', 'globalThis.quiet = () => { Promise.reject(1).catch(() => {}); };'),
      'a handled rejection');
    for Turns := 1 to 100 do CheckDone(Host.Call('quiet', VUndefined, Value), 'a handled rejection');
    Check(RejectionMark = 0, Format('%d handled rejections are kept', [RejectionMark]));
    { the promise of a handle is no failure while the host can ask about it: once asked it is handled, and let go of without
      that it fails the next step }
    CheckOk(Host.Engine.Start('/held.js', 'globalThis.later = async () => {' +
      '  await new Promise((done) => setTimeout(done, 0)); throw new RangeError("held"); };'), 'a function that rejects');
    Values := Host.Engine.Values;
    Later := Values.GetProperty(Values.GlobalObject, 'later');
    for Turns := 0 to 1 do
    begin
      Promise := Values.Call(Later, Values.Undefined, []);
      CheckDone(RunAll(Host), 'a rejected promise that the host holds');
      if Turns = 1 then
      begin
        Reason := Values.PromiseResult(Promise, State);
        Check((State = gpsRejected) and (Values.ToText(Reason) = 'RangeError: held'), 'the promise''s result');
      end;
      Values.Release(Promise);
      if Turns = 0 then CheckFailed(Host.Engine.RunPending(-1), 'RangeError: held', 'a rejection that the host let go of');
      CheckDone(RunAll(Host), 'a rejection that was returned or asked about');
    end;
    { nor does it fail a run, which another one's rejection does }
    Promise := Values.Call(Later, Values.Undefined, []);
    CheckOk(Host.Engine.Run('/beside.js', '1;'), 'a run beside a promise that the host holds');
    CheckFailed(Host.Engine.Run('/own.js', 'Promise.reject(new RangeError("own"));'), 'RangeError: own',
      'a run''s own rejection');
    Values.Release(Promise);
    CheckFailed(Host.Engine.RunPending(-1), 'RangeError: held', 'a rejection let go of after a run');
    { a run fails on its own result too, whose handle it would have given only then }
    Host.Engine.ResultForm := grfValue;
    CheckFailed(Host.Engine.Run('/result.js', 'Promise.reject(new RangeError("result"));'), 'RangeError: result',
      'a run whose result is rejected');
    Host.Engine.ResultForm := grfNone;
  finally
    Host.Free;
  end;

  { host work whose pump raises: the exception is the host's, and the engine is as it was }
  Work := nil;
  Host := THost.Create;
  try
    Work := NewWork(Host, 1);
    Work.Raises := True;
    Top := TempTop;
    for Turns := 0 to 1 do
    begin
      Raised := False;
      try
        { in the turn, and in the wait }
        Host.Engine.RunPending(-Turns);
      except
        on E: Exception do Raised := E.Message = 'the pump raises';
      end;
      Check(Raised and (TempTop = Top), Format('a pump that raises: %d roots more', [TempTop - Top]));
    end;
    { a stop request from inside it drops the work, exception or not }
    CheckOk(Host.Engine.Start('/dropped.js', 'setTimeout(() => console.log("dropped"), 1);'), 'a timer');
    Work.Stop := Host.Engine.CaptureAbortHandle;
    Raised := False;
    try
      Host.Engine.RunPending(0);
    except
      on E: Exception do Raised := E.Message = 'the pump raises';
    end;
    Check(Raised, 'a pump that asks to stop and raises');
    CheckDone(Host.Engine.RunPending(-1), 'after a pump that asked to stop');
    Expect(Host.Printed, '', 'the work before a pump that asked to stop');
    Work.Stop := nil;
    Work.Raises := False;
    Work.Promise := NewPendingPromise;
    Check(InjectGlobalBinding('hostPromise', Work.Promise), 'could not install hostPromise');
    CheckOk(Host.Engine.Start('/raised.js', 'hostPromise.then((v) => console.log(v));'), 'after a pump that raised');
    CheckDone(RunAll(Host), 'after a pump that raised');
    Expect(Host.Printed, '42', 'after a pump that raised');
  finally
    Host.Free;
    Work.Free;
  end;
end;

procedure CheckFetch;
var Host: THost; Transport: TTransport; Ref: IGocciaFetchTransport; R: TGocciaRunResult; Value: TValue; Thread: TLater;
  Work: TWork; Turns: Integer; Lines: string; Began: Double;
begin
  Transport := TTransport.Create;
  Ref := Transport;
  Host := THost.Create(False, Ref);
  try
    CheckOk(Host.Engine.Start('/fetch.js',
      'globalThis.get = () => { fetch("http://example.test/").then((r) => r.text()).then((t) => console.log(t)); };' +
      'globalThis.one = () => 1;'), 'the function that fetches');
    { shorter than the answer takes. The calls and the wait are what this is about, and the start that defines them is
      not, so it is not on the limit: a busy machine can keep a thread from a processor longer than the limit (#3683) }
    Host.Engine.TimeoutMs := 50;
    R := Host.Call('get', VUndefined, Value);
    Check(R.Ok and R.HasPending and (R.NextDueMs = -1) and (Transport.Held <> nil), 'a call that starts a fetch: ' +
      Describe(R));
    R := Host.Call('one', VUndefined, Value);
    Check(R.Ok and R.HasPending, 'a fetch outlives the call that started it, and others: ' + Describe(R));
    Thread := Later;
    Thread.Responder := Transport.Held;
    Thread.Start;
    Transport.Held := nil;
    R := Host.Engine.RunPending(-1);
    while R.Ok and R.HasPending do R := Host.Engine.RunPending(-1);
    CheckDone(R, 'the fetch');
    Expect(Host.Printed, 'the answer', 'the fetch');
    Finish(Thread);
    { one whose signal has a time of its own, longer than the limit: the wait for it is not on the limit either. Its
      start is not what this is about, so it is not on the limit either (#3683) }
    Host.Engine.TimeoutMs := 0;
    R := Host.Engine.Start('/signal.js',
      'fetch("http://example.test/", { signal: AbortSignal.timeout(60) }).catch((e) => console.log(e.name));');
    Check(R.Ok and R.HasPending and (R.NextDueMs >= 0) and (R.NextDueMs <= 61), 'a fetch with a timeout: ' +
      Describe(R));
    Host.Engine.TimeoutMs := 50;
    while R.Ok and R.HasPending do R := Host.Engine.RunPending(-1);
    CheckDone(R, 'a fetch with a timeout');
    Expect(Host.Printed, 'TimeoutError', 'a fetch with a timeout');
    Host.Engine.TimeoutMs := 0;
    { what a callback starts waits for the next turn, however long the callback takes }
    CheckOk(Host.Engine.Start('/turn.js',
      'fetch("data:,x").then(() => { console.log("task"); setTimeout(() => console.log("timer"), 0); sleep(20); });' +
      'setTimeout(() => console.log("later"), 15);'), 'an answer whose callback starts a timer');
    Turns := 0;
    repeat
      R := Host.Engine.RunPending(0);
      Lines := Host.Printed;
      Inc(Turns);
      Check(R.Ok and (Turns < 1000), 'the callback should run: ' + Describe(R));
    until Pos('task', Lines) > 0;
    Check(Pos('timer', Lines) = 0, 'a turn does not fire a timer it started: ' + Lines);
    CheckDone(RunAll(Host), 'the timers of the turns after');
    Check(Pos('timer', Lines + Host.Printed) > 0, 'the next turns fire it');
  finally
    Host.Free;
  end;

  { a turn takes every answer that is there before its timers: one of these gives up the request that was answered, after
    another request's own time ran out }
  Transport := TTransport.Create;
  Ref := Transport;
  Host := THost.Create(False, Ref);
  try
    CheckOk(Host.Engine.Start('/both.js', '{ const url = "http://example.test/"; const c = new AbortController();' +
      'fetch(url, { signal: AbortSignal.timeout(20) }).catch((e) => console.log(e.name));' +
      'fetch(url, { signal: c.signal }).then(() => console.log("answered"), (e) => console.log(e.name));' +
      'setTimeout(() => c.abort(), 30); }'), 'two requests');
    Respond(Transport.Held);
    Transport.Held := nil;
    Sleep(100);
    CheckDone(RunAll(Host), 'two requests');
    Expect(Host.Printed, 'TimeoutError answered', 'an answer beside a request whose time ran out');
  finally
    Host.Free;
  end;

  { a turn that begins with a promise callback which starts a fetch leaves its answer to the next }
  Host := THost.Create;
  try
    CheckOk(Host.Engine.Start('/left.js', 'setTimeout(() => { queueMicrotask(() => {' +
      ' fetch("data:,x").then(() => console.log("answer")); }); throw new RangeError("timer"); }, 0);'), 'a timer');
    CheckFailed(Host.Engine.RunPending(-1), 'RangeError: timer', 'a timer that throws');
    R := Host.Engine.RunPending(0);
    Check(R.Ok and R.HasPending, 'the turn after it: ' + Describe(R));
    Expect(Host.Printed, '', 'a turn does not run a fetch task it started');
    CheckDone(RunAll(Host), 'the turns after that');
    Expect(Host.Printed, 'answer', 'the turns after that');
  finally
    Host.Free;
  end;

  { more requests than run at a time: giving up those that do lets the last one start }
  Transport := TTransport.Create;
  Ref := Transport;
  Thread := Later;
  Host := THost.Create(False, Ref);
  try
    CheckOk(Host.Engine.Start('/many.js', 'const c = new AbortController(); const url = "http://example.test/";' +
      'Array.from({ length: 16 }, () => fetch(url, { signal: c.signal }).catch(() => {}));' +
      'fetch(url).then((r) => r.text()).then((t) => console.log(t)); globalThis.giveUp = () => c.abort();'),
      'many requests');
    Check(Transport.Requests = 16, Format('%d requests started at once', [Transport.Requests]));
    R := Host.Call('giveUp', VUndefined, Value);
    Check(R.Ok and R.HasPending and (R.NextDueMs = 0), 'a request that can start: ' + Describe(R));
    Transport.Answers := Thread;
    CheckDone(RunAll(Host), 'the request that waited for its turn');
    Expect(Host.Printed, 'the answer', 'the request that waited for its turn');
  finally
    Host.Free;
    if Transport.Answers <> nil then Finish(Thread) else Thread.Free;
  end;

  { the first fetch there is starts in the wait, from a getter the host's own work runs: its answer ends the wait }
  Transport := TTransport.Create;
  Ref := Transport;
  Thread := Later;
  Transport.Answers := Thread;
  Work := nil;
  Host := THost.Create(False, Ref);
  try
    CheckOk(Host.Engine.Start('/getter.js', 'globalThis.answer = { get then() {' +
      ' fetch("http://example.test/").then(() => console.log("answered")); return undefined; } };'), 'the getter');
    Work := NewWork(Host, 1);
    Work.WithAnswer := True;
    Began := Milliseconds;
    CheckDone(RunAll(Host), 'a fetch that starts in a wait');
    Check(Milliseconds - Began < WELL_BEFORE_MS, 'its answer ends the wait');
    Expect(Host.Printed, 'answered', 'a fetch that starts in a wait');
  finally
    Host.Free;
    Work.Free;
    Finish(Thread);
  end;

  { the engine's own transport: a request that was given up is no work once it has ended }
  Host := THost.Create;
  try
    CheckOk(Host.Engine.Start('/given-up.js', 'const c = new AbortController();' +
      'fetch("http://127.0.0.1:9/", { signal: c.signal }).catch((e) => console.log(e.name)); c.abort();'),
      'a request that is given up');
    Began := Milliseconds;
    repeat
      Sleep(20);
      R := Host.Engine.RunPending(0);
      CheckOk(R, 'a request that was given up');
    until Milliseconds - Began >= 1000;
    CheckDone(R, 'a request that was given up');
    Expect(Host.Printed, 'AbortError', 'a request that was given up');
  finally
    Host.Free;
  end;
end;

{ each entry, that throws or is ended by a limit included, gives the host back its own settings, and the script computes
  with the engine's: a division that rounds to nearest, and one by zero that does not trap }
procedure CheckFloatingPoint;
const
  DIVIDE = 'globalThis.divide = (n) => { const r = [1 / (n + 2), 1 / (n - 1)].join();' +
    ' if (r !== "0.3333333333333333,Infinity") throw new Error(r); };';
var Host: THost; Mask: TFPUExceptionMask; Rounding: TFPURoundingMode; HostMask: TFPUExceptionMask; Value: TValue;
  F: TValue;

  procedure CheckKept(const AWhat: string);
  var KeptMask: TFPUExceptionMask; KeptRounding: TFPURoundingMode;
  begin
    KeptMask := GetExceptionMask;
    KeptRounding := GetRoundMode;
    SetExceptionMask(Mask);
    SetRoundMode(Rounding);
    Check((KeptMask = HostMask) and (KeptRounding = rmUp), AWhat +
      ' should put the host''s floating-point settings back');
    SetRoundMode(rmUp);
    SetExceptionMask(HostMask);
  end;

begin
  Host := THost.Create;
  Mask := GetExceptionMask;
  Rounding := GetRoundMode;
  try
    { the traps the machine has: some keep every exception masked }
    SetExceptionMask(Mask - [exZeroDivide, exInvalidOp, exOverflow]);
    SetRoundMode(rmUp);
    HostMask := GetExceptionMask;
    CheckOk(Host.Engine.Run('/run.js', DIVIDE + 'divide(1);'), 'Run');
    CheckKept('Run');
    CheckOk(Host.Engine.Start('/start.js', 'divide(1); setTimeout(() => divide(1), 0);'), 'Start');
    CheckKept('Start');
    Check(GetV(GlobalObj, AtomOf('divide'), F), 'divide is not there');
    CheckOk(Host.Engine.Call(F, VUndefined, [MkInt(1)], Value), 'Call');
    CheckKept('Call');
    CheckDone(Host.Engine.RunPending(-1), 'RunPending');
    CheckKept('RunPending');
    Check(GetV(GlobalObj, AtomOf('divide'), F), 'divide is gone');
    CheckFailed(Host.Engine.Call(F, VUndefined, [MkInt(2)], Value), '0.25,1', 'a call that throws');
    CheckKept('a call that throws');
    Host.Engine.TimeoutMs := 50;
    CheckAborted(Host.Engine.Start('/endless.js', 'while (true) {}'), gaTimeout, 'an entry without an end');
    CheckKept('an entry its time limit ended');
  finally
    SetExceptionMask(Mask);
    SetRoundMode(Rounding);
    Host.Free;
  end;
end;

type
  { Notes the settings it starts with, and leaves the usual ones for the threads after it (Free Pascal starts a thread
    with those that SetExceptionMask and SetRoundMode stored last, on whichever thread) }
  TSettingsThread = class(TThread)
  public
    Mask: TFPUExceptionMask;
    Rounding: TFPURoundingMode;
    procedure Execute; override;
  end;

const
  USUAL_MASK = [exDenormalized, exUnderflow, exPrecision];

procedure TSettingsThread.Execute;
begin
  Mask := GetExceptionMask;
  Rounding := GetRoundMode;
  SetExceptionMask(USUAL_MASK);
  SetRoundMode(rmNearest);
end;

{ what a thread that starts now begins with, as text }
function SettingsOfANewThread: string;
var Thread: TSettingsThread;
begin
  Thread := TSettingsThread.Create(False);
  try
    Thread.WaitFor;
    Result := Format('mask %x, rounding %d', [LongWord(Thread.Mask), Ord(Thread.Rounding)]);
  finally
    Thread.Free;
  end;
end;

{ making an engine, and a clone's following of one, masks the exceptions on its own thread: a thread that starts later
  gets neither that mask nor the host's rounding, but what it would have started with before. (On 64-bit Windows that is
  never what Free Pascal stored: the system gives each thread the processor's own settings after the runtime set it up) }
procedure CheckLaterThreads;
var Mask: TFPUExceptionMask; Rounding: TFPURoundingMode; Host: THost; Before, After: string; Cloned: Boolean;
begin
  Mask := GetExceptionMask;
  Rounding := GetRoundMode;
  Host := nil;
  try
    { the usual settings for the threads to come, and the host's here }
    SetExceptionMask([exPrecision]);
    SetRoundMode(rmUp);
    SettingsOfANewThread;
    Before := SettingsOfANewThread;
    Host := THost.Create;
    After := SettingsOfANewThread;
    Cloned := Host.Engine.Cloned;
  finally
    SetExceptionMask(Mask);
    SetRoundMode(Rounding);
    Host.Free;
  end;
  Expect(After, Before, 'the settings of a thread that starts after an engine is made');
  Check(Cloned = (EngineCloningSupported and (GetEnvironmentVariable('GOCCIA_CLONE') = '1')),
    'GOCCIA_CLONE=1 should clone the engine');
end;

{ an agent, an engine on a thread of its own, computes with the engine's settings whatever the host's are: a division
  that rounds to nearest, and one by zero that does not trap }
procedure CheckAgents;
const
  START = '$262agent.start("const n = Number(1); $262.agent.report([n / (n + 2), n / (n - 1)].join());");';
  REPORT = 'let r; while ((r = $262agent.getReport()) === null) $262agent.sleep(1); console.log(r);';
var Host: THost; Mask: TFPUExceptionMask; Rounding: TFPURoundingMode;
begin
  Host := THost.Create;
  Mask := GetExceptionMask;
  Rounding := GetRoundMode;
  try
    InitAgentHost;
    { these setters store their values for every thread that starts later, the agent's included }
    SetExceptionMask(Mask - [exZeroDivide, exInvalidOp, exOverflow]);
    SetRoundMode(rmUp);
    CheckOk(Host.Engine.Run('/agent.js', START + REPORT), 'an agent');
    Expect(Host.Printed, '0.3333333333333333,Infinity', 'an agent''s divisions');
  finally
    SetExceptionMask(Mask);
    SetRoundMode(Rounding);
    Host.Free;
  end;
end;

{ Run runs to its end on the virtual clock, the work that steps left included, and steps go on from there }
procedure CheckRun;
var Host: THost; R: TGocciaRunResult; Began: Double; Err: UnicodeString; Value: TValue;
begin
  Host := THost.Create;
  try
    Began := Milliseconds;
    CheckOk(Host.Engine.Run('/run.js', 'setTimeout(() => console.log("far"), ' + IntToStr(LONG_MS) +
      '); setTimeout(() => console.log("near"), 5);'), 'Run');
    Expect(Host.Printed, 'near far', 'Run fires every timer');
    CheckOk(Host.Engine.Start('/steps.mjs', 'await new Promise((r) => setTimeout(r, ' + IntToStr(LONG_MS) +
      ')); console.log("module");'), 'Start');
    CheckOk(Host.Engine.Run('/after.js', 'setTimeout(() => console.log("run"), 1);'), 'Run after a step');
    Check(Milliseconds - Began < WELL_BEFORE_MS, 'Run waits for no timer');
    Expect(Host.Printed, 'run module', 'Run ends what a step left');
    CheckDone(Host.Engine.RunPending(0), 'a step after Run');
    { a run is not paced: it runs each turn of an interval that fell due while the host stalled before it }
    CheckOk(Host.Engine.Start('/ticks.js', 'let ticks = 0; const id = setInterval(() => { ticks++; }, 20);' +
      'globalThis.late = () => { clearInterval(id); return ticks >= 10; };'), 'an interval before a stall');
    Sleep(300);
    CheckOk(Host.Engine.Run('/late.js', 'setTimeout(() => console.log(late()), 1);'), 'Run after a stall');
    Expect(Host.Printed, 'true', 'the turns of an interval in a run after a stall');
    { a Script whose imports the run let come runs in it, and the run's own value is its result }
    Host.Engine.SourceKind := gskScript;
    Host.Engine.ResultForm := grfString;
    Check(Host.Engine.DefineInlineVirtualModule('slow=await new Promise((r) => setTimeout(r, 20));' +
      ' export const name = "slow";', '', Err), string(Err));
    CheckOk(Host.Engine.Start('/imports.js',
      'import { name } from "slow"; setTimeout(() => console.log(name, "timer"), 1); console.log(name); "imports";'),
      'a Script whose imports wait');
    R := Host.Engine.Run('/value.js', '"own";');
    Check(R.Ok and (R.ResultText = 'own'), 'the value of a run that ends a step: ' + Describe(R));
    Expect(Host.Printed, 'slow slow timer', 'Run runs a Script whose imports came');
    CheckDone(Host.Engine.RunPending(0), 'a step after that run');
    Host.Engine.ResultForm := grfNone;
    Host.Engine.SourceKind := gskDetect;
    { and one that fails in it fails it, under its own name }
    CheckOk(Host.Engine.Start('/late.mjs', 'await new Promise((r) => setTimeout(r, 20)); throw new RangeError("late");'),
      'a module that will fail');
    R := Host.Engine.Run('/value.js', '1;');
    CheckFailed(R, 'RangeError: late', 'a run that ends a module which fails');
    Check(Pos('late.mjs', string(R.ErrorFile)) > 0, 'the module that failed: ' + string(R.ErrorFile));
    CheckDone(Host.Engine.RunPending(0), 'after that run');
    { a module that failed a run, at once or once it had waited, does not fail the steps after it }
    CheckOk(Host.Engine.Run('/two.js', 'globalThis.two = () => 2;'), 'a run that defines a function');
    CheckFailed(Host.Engine.Run('/waited.mjs', 'await 0; throw new RangeError("waited");'), 'RangeError: waited',
      'a module that fails once it has waited');
    CheckDone(Host.Engine.RunPending(0), 'a step after a module that failed once it had waited');
    R := Host.Call('two', VUndefined, Value);
    CheckDone(R, 'a call after a module that failed');
    CheckFailed(Host.Engine.Run('/at-once.mjs', 'throw new RangeError("at once");'), 'RangeError: at once',
      'a module that fails at once');
    CheckDone(Host.Engine.RunPending(0), 'a step after a module that failed at once');
    { and so does an error that no RunPending returned }
    CheckOk(Host.Engine.Start('/held.js', 'queueMicrotask(() => { throw new RangeError("held"); });'),
      'a callback that throws');
    CheckFailed(Host.Engine.Run('/value.js', '1;'), 'RangeError: held', 'a run after a callback that threw');
    CheckDone(Host.Engine.RunPending(0), 'an error that a run returned');
    { a module that nothing settles goes on waiting, and is not the run's }
    CheckOk(Host.Engine.Start('/open.mjs', 'await new Promise((r) => { globalThis.open = r; }); console.log("open");'),
      'a module that waits for the host');
    CheckOk(Host.Engine.Run('/value.js', '1;'), 'a run beside a module that waits for the host');
    R := Host.Engine.RunPending(0);
    Check(R.Ok and R.Waiting and not R.HasPending, 'the module after that run: ' + Describe(R));
    CheckOk(Host.Call('open', VUndefined, Value), 'what the module waits for');
    CheckDone(Host.Engine.RunPending(0), 'the module that went on');
    Expect(Host.Printed, 'open', 'the module that went on');
    CheckFailed(Host.Engine.Run('/never.mjs', 'await new Promise(() => {});'), 'Promise did not settle',
      'a run whose module waits for nothing');
    R := Host.Engine.Run('/fails.js',
      'setTimeout(() => { throw new RangeError("run"); }, 1); setTimeout(() => console.log("dropped"), 2);');
    CheckFailed(R, 'RangeError: run', 'a run whose timer throws');
    CheckDone(Host.Engine.RunPending(-1), 'a run that failed');
    Expect(Host.Printed, '', 'a run that failed takes its work with it');
    { real time again after the virtual clock went far ahead }
    Began := Milliseconds;
    R := Host.Engine.Start('/again.js', 'setTimeout(() => console.log("fired"), 60);');
    while R.Ok and R.HasPending do R := Host.Engine.RunPending(-1);
    CheckDone(R, 'a timer after Run');
    Expect(Host.Printed, 'fired', 'a timer after Run');
    Check((Milliseconds - Began >= 59) and (Milliseconds - Began < WELL_BEFORE_MS),
      'a timer after Run waits its own time');
  finally
    Host.Free;
  end;
end;

procedure CheckDeterministic;
var Host: THost; R: TGocciaRunResult; Began: Double; Turns: Integer;
begin
  Host := THost.Create(True);
  try
    Began := Milliseconds;
    R := Host.Engine.Start('/virtual.js',
      'setTimeout(() => console.log("first"), 100); setTimeout(() => console.log("second"), ' +
      IntToStr(LONG_MS) + ');');
    Check(R.Ok and (R.NextDueMs = 100), 'a virtual timer: ' + Describe(R));
    Sleep(150);
    R := Host.Engine.RunPending(0);
    Check(R.Ok and (R.NextDueMs = 100), 'time that passes moves no virtual clock: ' + Describe(R));
    R := Host.Engine.RunPending(40);
    Check(R.Ok and (R.NextDueMs = 60), 'the timeout moves it: ' + Describe(R));
    Expect(Host.Printed, '', 'a virtual timer that is not due');
    R := Host.Engine.RunPending(LONG_MS);
    Check(R.Ok and (R.NextDueMs = LONG_MS - 100), 'at most to the next timer: ' + Describe(R));
    Expect(Host.Printed, 'first', 'a virtual timer that is due');
    CheckDone(Host.Engine.RunPending(R.NextDueMs), 'the last virtual timer');
    Expect(Host.Printed, 'second', 'the last virtual timer');
    { moving the clock is not the script's work }
    CheckOk(Host.Engine.Start('/charge.js', 'setTimeout(() => console.log("charged"), 100);'), 'a virtual timer');
    Host.Engine.MaxInstructions := 1;
    R := Host.Engine.RunPending(1);
    Check(R.Ok and (R.NextDueMs = 99) and (R.InstructionCount = 0), 'a wait under an instruction limit: ' + Describe(R));
    Host.Engine.MaxInstructions := 0;
    CheckDone(RunAll(Host), 'the timer after it');
    Expect(Host.Printed, 'charged', 'the timer after it');
    { a wait on shared memory that only a timer ends does not stop the clock }
    for Turns := 0 to 1 do
    begin
      CheckOk(Host.Engine.Start('/notify.js', '{ const v = new Int32Array(new SharedArrayBuffer(4));' +
        'Atomics.waitAsync(v, 0, 0).value.then((s) => console.log(s)); setTimeout(() => Atomics.notify(v, 0), 10); }'),
        'a wait that a timer ends');
      if Turns = 0 then R := RunAll(Host)
      else
        repeat
          R := Host.Engine.RunPending(4);
        until not R.Ok or not R.HasPending or (Milliseconds - Began > WELL_BEFORE_MS);
      CheckDone(R, 'a wait that a timer ends');
      Expect(Host.Printed, 'ok', 'a wait that a timer ends');
    end;
    { one that ends by itself, in real time, comes before the timers, as in a run }
    CheckOk(Host.Engine.Start('/timeout.js',
      'Atomics.waitAsync(new Int32Array(new SharedArrayBuffer(4)), 0, 0, 30).value.then((s) => console.log(s));' +
      'setTimeout(() => console.log("timer"), 1);'), 'a wait that ends by itself');
    CheckDone(RunAll(Host), 'a wait that ends by itself');
    Expect(Host.Printed, 'timed-out timer', 'a wait that ends by itself');
    Check(Milliseconds - Began < WELL_BEFORE_MS, 'a deterministic engine waits for no timer');
  finally
    Host.Free;
  end;
end;

{ calls that are refused before anything of the engine is touched }
procedure CheckRefusedCalls;
var Host: THost; R: TGocciaRunResult; Value, F: TValue; Many: array of TValue; I, Top: Integer;
  Template: TGocciaEngineTemplate; Engine: TGocciaEngine; Err: UnicodeString; Stop: IGocciaAbortHandle;
begin
  Host := THost.Create;
  try
    CheckOk(Host.Engine.Start('/many.js', 'globalThis.count = (...all) => all.length;' +
      'setTimeout(() => console.log("kept"), 1);'), 'the function');
    Check(GetV(GlobalObj, AtomOf('count'), F), 'count is not there');
    PushRoot(F);
    Top := TempTop;
    SetLength(Many, 1000);
    for I := 0 to High(Many) do Many[I] := MkInt(I);
    R := Host.Engine.Call(RootAt(Top - 1), VUndefined, Many, Value);
    Check(R.Ok and (Value = MkInt(1000)), 'a call with many arguments: ' + Describe(R));
    SetLength(Many, TEMP_ROOTS_MAX);
    for I := 0 to High(Many) do Many[I] := VUndefined;
    Stop := Host.Engine.CaptureAbortHandle;
    R := Host.Engine.Call(RootAt(Top - 1), VUndefined, Many, Value);
    CheckFailed(R, 'Call cannot pass', 'a call with more arguments than there is room for');
    { the abort handle was for that call }
    Stop.Request;
    Check(R.HasPending and (TempTop = Top) and (Value = VUndefined), 'it changes nothing: ' + Describe(R));
    PopRoots(1);
    CheckDone(RunAll(Host), 'the work beside it');
    Expect(Host.Printed, 'kept', 'the work beside it');
  finally
    Host.Free;
  end;
  { the set-up that a call would make replaces the engine its values are of }
  Template := TGocciaEngineTemplate.Create(DefaultHostSettings);
  try
    if not Template.Available then Exit;
    Engine := Template.NewEngine;
    try
      Check(GetV(GlobalObj, AtomOf('String'), F), 'String is not there');
      Engine.Deterministic := True;
      CheckFailed(Engine.Call(F, VUndefined, [MkInt(1)], Value), 'call PrepareHost first', 'a call before the set-up');
      Check(Engine.PrepareHost(Err), string(Err));
      Check(GetV(GlobalObj, AtomOf('String'), F), 'String is not there');
      CheckOk(Engine.Call(F, VUndefined, [MkInt(1)], Value), 'a call after the set-up');
    finally
      Engine.Free;
    end;
  finally
    Template.Free;
  end;
end;

{ a globals module that the host adds between steps }
procedure CheckGlobalsBetweenSteps;
var Host: THost; R: TGocciaRunResult; Err: UnicodeString; Path: string; Lines: TStringList; Mode: TFPURoundingMode;
  Raised, Loaded: Boolean; Kept: TFPURoundingMode; Throws, Manifest, Endless: UnicodeString; Value: TValue;

  procedure StartWaiting(const AFile: string);
  begin
    CheckOk(Host.Engine.Start(AFile, 'await new Promise((r) => setTimeout(r, 1)); console.log("went on");'),
      'a module that waits');
  end;

  { each in a file of its own: an engine evaluates a module once }
  function ModuleFile(const AName, ASource: string): UnicodeString;
  begin
    Lines.Text := ASource;
    Lines.SaveToFile(Path + AName);
    Result := UnicodeString(Path + AName);
  end;

  function CallMath(const AName: UnicodeString): TGocciaRunResult;
  var Math_, F: TValue;
  begin
    Check(GetV(GlobalObj, AtomOf('Math'), Math_) and GetV(Math_, AtomOf(AName), F), 'Math is not there');
    Result := Host.Engine.Call(F, VUndefined, [], Value);
  end;

begin
  Path := IncludeTrailingPathDelimiter(CreateUniqueTempDir('goccia-pending-steps-'));
  Lines := TStringList.Create;
  Host := THost.Create;
  Mode := GetRoundMode;
  try
    { one that throws reports its error once, and what it calls does not enter the engine beside it }
    Host.Engine.FailOnUnhandledRejection := True;
    Nested := Host;
    NestedErrors := '';
    Throws := ModuleFile('throws.mjs', 'enter(); throw new RangeError("globals");');
    StartWaiting('/throws.mjs');
    Loaded := Host.Engine.InjectModuleGlobals(Throws, Err);
    Check(not Loaded and (Err = 'globals'), 'globals that throw: ' + string(Err));
    Check(Pos('RunPending cannot be called', NestedErrors) = 1, 'an entry inside globals: ' + NestedErrors);
    CheckDone(RunAll(Host), 'a module that waited beside globals that threw');
    Expect(Host.Printed, 'went on', 'a module that waited beside globals that threw');
    Host.Engine.FailOnUnhandledRejection := False;
    { a manifest runs the promise callbacks that are left, under the limits }
    Manifest := ModuleFile('manifest.mjs', 'await null; export default {};');
    CheckOk(Host.Engine.Start('/left.js', 'setTimeout(() => { queueMicrotask(() => { while (true) {} });' +
      'throw new RangeError("timer"); }, 0);'), 'a timer');
    CheckFailed(RunAll(Host), 'RangeError: timer', 'a timer that leaves a promise callback');
    Host.Engine.TimeoutMs := 50;
    Loaded := Host.Engine.DefineModuleManifestVirtualModules(Manifest, Err);
    Check(not Loaded and
      (Host.Engine.SetupAborted = gaTimeout), 'a manifest beside a promise callback without an end: ' + string(Err));
    Host.Engine.TimeoutMs := 0;
    CheckDone(Host.Engine.RunPending(0), 'after that manifest');
    Loaded := Host.Engine.DefineModuleManifestVirtualModules(Manifest, Err);
    Check(Loaded, 'the manifest again: ' + string(Err));
    { they print where the host has its console now }
    CheckOk(Host.Engine.Start('/printed.js', 'setTimeout(() => { queueMicrotask(() => console.log("left"));' +
      'throw new RangeError("timer"); }, 0);'), 'a timer');
    CheckFailed(RunAll(Host), 'RangeError: timer', 'a timer that leaves a promise callback');
    Host.Engine.OnConsole := Host.OtherConsole;
    Check(Host.Engine.DefineModuleManifestVirtualModules(ModuleFile('printed.mjs', 'await null; export default {};'),
      Err), 'a manifest after the console changed');
    Expect(Host.Printed, 'other left', 'the console of a promise callback that a manifest runs');
    Host.Engine.OnConsole := Host.Console;
    { an import that waits for its module through a run is still a step's: what it runs is held to the limits, and enters
      nothing beside it }
    Check(Host.Engine.DefineModuleProvider('host:later', Host.LateModule, Err), string(Err));
    Host.LateSource := 'enter(); while (true) {}';
    CheckOk(Host.Engine.Start('/unawaited.js', 'import("host:later");'), 'an import whose module is late');
    CheckOk(Host.Engine.Run('/beside.js', '1;'), 'a run beside it');
    Host.LateModuleIsThere := True;
    Host.Engine.ResumeImports;
    Host.Engine.MaxInstructions := 100000;
    NestedErrors := '';
    Loaded := Host.Engine.DefineModuleManifestVirtualModules(ModuleFile('resumed.mjs', 'await null; export default {};'),
      Err);
    Check(not Loaded and (Host.Engine.SetupAborted = gaInstructionLimit),
      'a manifest beside a module without an end: ' + string(Err));
    Check(Pos('RunPending cannot be called', NestedErrors) = 1, 'an entry inside that module: ' + NestedErrors);
    Host.Engine.MaxInstructions := 0;
    CheckDone(Host.Engine.RunPending(0), 'after that manifest');
    { one that fails leaves the module that waits, as an entry that throws does }
    StartWaiting('/beside.mjs');
    Check(not Host.Engine.InjectModuleGlobals(Throws, Err), 'globals that throw again');
    CheckDone(RunAll(Host), 'a module that waited beside globals that failed');
    Expect(Host.Printed, 'went on', 'a module that waited beside globals that failed');
    { one that a limit ends drops it }
    Endless := ModuleFile('endless.mjs', 'while (true) {}');
    StartWaiting('/dropped.mjs');
    Host.Engine.TimeoutMs := 50;
    Check(not Host.Engine.InjectModuleGlobals(Endless, Err), 'globals without an end');
    R := Host.Engine.RunPending(-1);
    CheckDone(R, 'after globals without an end');
    Expect(Host.Printed, '', 'the work beside globals without an end');
    { a system that has no thread for the time limit }
    SetRoundMode(rmUp);
    Raised := False;
    LimitTimerFailsStart := 3;
    try
      try
        Host.Engine.InjectModuleGlobals(Endless, Err);
      except
        on E: Exception do Raised := True;
      end;
    finally
      LimitTimerFailsStart := 0;
      Kept := GetRoundMode;
      SetRoundMode(Mode);
    end;
    Check(Raised and (Kept = rmUp) and (LimitRemainingMs = 0),
      'a time limit that cannot start should leave the host''s settings and no limit');
    Host.Engine.TimeoutMs := 0;
    StartWaiting('/after.mjs');
    CheckDone(RunAll(Host), 'the engine after it');
    Expect(Host.Printed, 'went on', 'the engine after it');
    { the same for the module of a host environment }
    Host.Engine.HostEnvironment := ModuleFile('environment.mjs', 'export default {};');
    Host.Engine.TimeoutMs := 60000;
    Host.Engine.MaxInstructions := 100000;
    Raised := False;
    LimitTimerFailsStart := 3;
    try
      try
        Host.Engine.Start('/environment.js', '1;');
      except
        on E: Exception do Raised := True;
      end;
    finally
      LimitTimerFailsStart := 0;
    end;
    Check(Raised and not InstrCounted, 'a host environment whose time limit cannot start should leave no limit');
    { a call that comes before every other entry has the host environment, or its error }
    FreeAndNil(Host);
    Host := THost.Create;
    Host.Engine.HostEnvironment := ModuleFile('random.mjs', 'export const random = () => 0.25;' +
      'export const epochNanoseconds = () => 0n; export const monotonicNanoseconds = () => 0n;' +
      'export const timeZoneIdentifier = () => "UTC";');
    R := CallMath('random');
    CheckDone(R, 'a call that comes first');
    Check(NumOf(Value) = 0.25, Format('the host environment of a call: %g', [NumOf(Value)]));
    FreeAndNil(Host);
    Host := THost.Create;
    Host.Engine.HostEnvironment := ModuleFile('broken.mjs', 'throw new RangeError("environment");');
    R := CallMath('random');
    CheckFailed(R, 'RangeError: environment', 'a call whose host environment fails');
    Check((Value = VUndefined) and not R.Compiled, 'a call whose host environment fails did not run: ' + Describe(R));
  finally
    Host.Free;
    Lines.Free;
    RemoveTempTree(Path);
  end;
end;

{ an exception of the host's console goes through the script to the host: nothing that ran then goes on, now or in the
  next entry, and no handler or finally block sees it }
procedure CheckConsoleThatRaises;
const
  SETUP = 'globalThis.nested = () => { const inner = () => { try { console.log("raise"); } catch (e) {' +
    ' console.log("caught"); } finally { console.log("finally"); } }; inner(); console.log("went on"); };' +
    'const list = { *items() { try { yield 1; console.log("raise"); yield 2; } finally { console.log("finally"); } } };' +
    'globalThis.looped = () => { for (const item of list.items()) console.log("item"); };' +
    'globalThis.spread = () => [...list.items()];' +
    'globalThis.awaited = async () => { await null; console.log("raise"); console.log("went on"); };' +
    'globalThis.timer = () => { setContext(new Map()); setTimeout(() => nested(), 0); setContext(undefined); };' +
    'let kept = list.items(); globalThis.resume = () => { kept.next(); kept.next(); };' +
    'globalThis.ended = () => console.log(kept.next().done);';
var Host: THost; Value: TValue; Top: Integer; Seen: string;

  procedure CheckRaises(AKind: Integer; const AText: string);
  var Raised: Boolean;
  begin
    Raised := False;
    try
      case AKind of
        0: Host.Call(AText, VUndefined, Value);
        1: Host.Engine.Start('/raises.js', UnicodeString(AText));
        2: Host.Engine.Run('/raises.js', UnicodeString(AText));
      else
        RunAll(Host);
      end;
    except
      on E: Exception do Raised := E.Message = 'the console raises';
    end;
    Seen := Host.Printed;
    Check(Raised, AText + ' should raise');
    Check(TempTop = Top, Format('%s: %d roots more', [AText, TempTop - Top]));
    Check((Pos('finally', Seen) = 0) and (Pos('caught', Seen) = 0), AText + ' should end there: ' + Seen);
    Check(GetAsyncContext = VUndefined, 'the async context after ' + AText);
    CheckOk(Host.Engine.Start('/next.js', 'console.log("next");'), 'the entry after ' + AText);
    CheckOk(Host.Engine.Run('/run.js', 'console.log("run");'), 'the run after ' + AText);
    CheckDone(RunAll(Host), 'the steps after ' + AText);
    Expect(Host.Printed, 'next run', 'the entries after ' + AText);
  end;

begin
  Host := THost.Create;
  try
    CheckOk(Host.Engine.Start('/set-up.js', SETUP), 'the functions');
    Top := TempTop;
    CheckRaises(0, 'nested');
    CheckRaises(0, 'looped');
    CheckRaises(0, 'spread');
    CheckRaises(0, 'awaited');
    CheckRaises(0, 'resume');
    CheckOk(Host.Call('ended', VUndefined, Value), 'the generator that was running');
    Expect(Host.Printed, 'true', 'the generator that was running');
    CheckRaises(1, 'nested();');
    CheckRaises(2, 'nested();');
    CheckRaises(2, 'looped();');
    CheckOk(Host.Call('timer', VUndefined, Value), 'a timer');
    CheckRaises(3, 'a timer');
  finally
    Host.Free;
  end;
end;

type
  TCheck = procedure;

var
  Failures: Integer;

{ every part runs, so one report names each part that failed }
procedure Part(const AName: string; ACheck: TCheck);
begin
  try
    ACheck();
  except
    on E: Exception do
    begin
      Inc(Failures);
      WriteLn('Pending work in steps, ', AName, ': ', E.Message);
      Flush(Output);
    end;
  end;
end;

begin
  Part('what each entry runs', @CheckWhatEachEntryRuns);
  Part('real timers', @CheckRealTimers);
  Part('waiting modules', @CheckWaitingModules);
  Part('wake', @CheckWake);
  Part('limits', @CheckLimits);
  Part('callback errors', @CheckCallbackErrors);
  Part('fetch', @CheckFetch);
  Part('floating point', @CheckFloatingPoint);
  Part('later threads', @CheckLaterThreads);
  Part('agents', @CheckAgents);
  Part('Run', @CheckRun);
  Part('deterministic', @CheckDeterministic);
  Part('refused calls', @CheckRefusedCalls);
  Part('globals between steps', @CheckGlobalsBetweenSteps);
  Part('a console that raises', @CheckConsoleThatRaises);
  if Failures > 0 then Halt(1);
  WriteLn('Pending work in steps: passed');
end.
