program PendingStepsTest;

{ A host that runs an engine in steps (TGocciaEngine.Start, Call and RunPending, ADR 0359).

  What each entry runs: Start and Call the promise callbacks that are ready and no timer, RunPending the rest, a turn at
  a time. Timers follow the monotonic clock, also after the host stalled. A module, and a Script's imports, may still
  wait when an entry returns, on a timer, on the host or on a module its provider has not got yet. A wake from another
  thread ends a wait early, once. A stop request, a time limit and an instruction limit end a direct call, a callback
  and a wait, and take the work that was left with them; the time a step waits is not on the engine's time limit. An
  uncaught error of a callback is RunPending's result and leaves the other work in place. A fetch outlives the call that
  started it. Each entry puts the host's floating-point settings back. Run is as it was, before steps and after them,
  and a deterministic engine keeps its virtual clock.

  The timing checks hold however slow the machine is: a wait is never too short, and one that should end early ends long
  before the timer or the timeout it did not wait for (LONG_MS). Prints "Pending work in steps: passed". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes, SysUtils, Math, HTTPTypes, TimingUtils,
  Goccia.Capabilities,
  Goccia.Core,
  Goccia.Embed,
  Goccia.FetchTransport,
  Goccia.HostAPI,
  Goccia.Promise,
  Goccia.VM;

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
    procedure Fetch(const ARequest: TGocciaFetchTransportRequest; const AResponder: IGocciaFetchResponder);
  end;

  { host work that is done after some waits }
  TWork = class(TGocciaEmbedderWork)
  public
    WaitsLeft: Integer;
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
    constructor Create(ADeterministic: Boolean = False; const ATransport: IGocciaFetchTransport = nil);
    destructor Destroy; override;
    procedure Console(const AMethod, ALine: UnicodeString);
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

procedure TLater.Execute;
var Answer: THTTPResponse;
begin
  Sleep(AFTER_MS);
  if WakeUp <> nil then WakeUp.Wake;
  if Stop <> nil then Stop.Request;
  if Responder <> nil then
  begin
    Answer := Default(THTTPResponse);
    Answer.StatusCode := 200;
    Answer.Body := TEncoding.UTF8.GetBytes('the answer');
    Responder.Respond(Answer);
  end;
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
  Held := AResponder;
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
  Result := Promise <> VUndefined;
end;

function TWork.Pump(ATimeoutMs: Cardinal): Boolean;
begin
  Result := True;
  if not HasPending or (ATimeoutMs = 0) then Exit;
  Dec(WaitsLeft);
  if WaitsLeft > 0 then Exit;
  ResolvePendingPromise(Promise, MkInt(42));
  Promise := VUndefined;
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

constructor THost.Create(ADeterministic: Boolean; const ATransport: IGocciaFetchTransport);
var Err: UnicodeString; Profile: TLangProfile;
begin
  inherited Create;
  Lines := TStringList.Create;
  Engine := TGocciaEngine.Create;
  Profile := Engine.Profile;
  Profile.WhileLoop := True;
  Engine.Profile := Profile;
  Engine.Deterministic := ADeterministic;
  Engine.Capabilities := TGocciaCapabilities.None.Allow(gcNet, 'example.test');
  Engine.FetchTransport := ATransport;
  Engine.OnConsole := Console;
  Check(Engine.PrepareHost(Err), 'host setup: ' + string(Err));
  DefineNative(GlobalObj, 'sleep', @SleepNative, 1);
  DefineNative(GlobalObj, 'enter', @EnterNative, 0);
end;

destructor THost.Destroy;
begin
  Engine.Free;
  Lines.Free;
  inherited Destroy;
end;

procedure THost.Console(const AMethod, ALine: UnicodeString);
begin
  Lines.Add(string(ALine));
end;

function THost.LateModule(const ASpecifier: UnicodeString; var AAnswer: TGocciaModuleProviderAnswer): Boolean;
begin
  if LateModuleIsThere then
  begin
    AAnswer.Kind := mpaSource;
    AAnswer.Source := 'export const name = "late";';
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

    { on the host alone: nothing is left to run, and the module still waits }
    R := Host.Engine.Start('/host.mjs',
      'const value = await new Promise((r) => { globalThis.arrive = r; }); console.log("got", value);' +
      'await null; throw new RangeError("late failure");');
    Check(R.Ok and R.Waiting and not R.HasPending and (R.NextDueMs = -1), 'a module that waits for the host: ' +
      Describe(R));
    R := Host.Engine.RunPending(LONG_MS);
    Check(R.Ok and R.Waiting and not R.HasPending, 'RunPending does not wait for the host: ' + Describe(R));
    R := Host.Call('arrive', MkInt(7), Value);
    Check(R.Ok and R.HasPending and (R.NextDueMs = 0), 'the call that lets a module go on: ' + Describe(R));
    Expect(Host.Printed, 'got 7', 'a module goes on in the call that settles its wait');
    R := Host.Engine.RunPending(0);
    CheckFailed(R, 'RangeError: late failure', 'a module that fails after it waited');
    Check((Pos('host.mjs', string(R.ErrorFile)) > 0) and not R.Waiting, 'its failure names its file: ' +
      string(R.ErrorFile));
    CheckDone(Host.Engine.RunPending(0), 'the module''s failure is returned once');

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
    Work := TWork.Create;
    Work.Promise := VUndefined;
    Host.Engine.SetHostWork(Work);
    AddRoot(@Work.Promise);
    Work.Promise := NewPendingPromise;
    Work.WaitsLeft := 3;
    Check(InjectGlobalBinding('hostPromise', Work.Promise), 'could not install hostPromise');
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
var Host: THost; R: TGocciaRunResult; Thread: TLater; WakeUp: IGocciaWakeHandle; Began: Double;
begin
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
  finally
    Host.Free;
  end;
  WakeUp.Wake;
end;

procedure CheckLimits;
const
  ENTRY = 'globalThis.endless = () => { while (true) {} }; globalThis.one = () => 1;' +
    'globalThis.later = () => { setTimeout(() => console.log("dropped"), 1); };' +
    'globalThis.endlessThen = () => { Promise.resolve().then(endless); };' +
    'globalThis.endlessTimer = () => { setTimeout(endless, 0); setTimeout(() => console.log("dropped"), 1); };';
var Host: THost; R: TGocciaRunResult; Thread: TLater; Value: TValue; Began: Double; Stop: IGocciaAbortHandle;

  procedure CheckUsable(const AWhat: string);
  begin
    R := Host.Call('one', VUndefined, Value);
    CheckDone(R, 'the engine after ' + AWhat);
    Check(Value = MkInt(1), 'the engine after ' + AWhat + ' runs calls');
    CheckDone(Host.Engine.RunPending(0), 'the engine after ' + AWhat);
    Expect(Host.Printed, '', 'the work before ' + AWhat + ' is gone');
  end;

begin
  Host := THost.Create;
  try
    CheckOk(Host.Engine.Start('/limits.js', ENTRY), 'the functions');

    { a time limit }
    Host.Engine.TimeoutMs := 100;
    CheckOk(Host.Call('later', VUndefined, Value), 'a call that starts a timer');
    Began := Milliseconds;
    R := Host.Call('endless', VUndefined, Value);
    CheckAborted(R, gaTimeout, 'a call without an end');
    Check((Milliseconds - Began >= 99) and (Value = VUndefined), 'a call ends at its time limit');
    CheckUsable('a call its time limit ended');
    CheckAborted(Host.Call('endlessThen', VUndefined, Value), gaTimeout, 'a call whose promise callback has no end');
    CheckUsable('a promise callback its time limit ended');
    CheckOk(Host.Call('endlessTimer', VUndefined, Value), 'a call that starts an endless timer');
    CheckAborted(Host.Engine.RunPending(-1), gaTimeout, 'a timer callback without an end');
    CheckUsable('a timer callback its time limit ended');
    { the limit is each entry's own, and a wait is not on it }
    CheckOk(Host.Engine.Start('/wait.js', 'setTimeout(() => console.log("fired"), 400);'),
      'a timer past the time limit');
    R := Host.Engine.RunPending(-1);
    while R.Ok and R.HasPending do R := Host.Engine.RunPending(-1);
    CheckDone(R, 'a wait longer than the time limit');
    Expect(Host.Printed, 'fired', 'a wait longer than the time limit');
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
    Host.Engine.MaxInstructions := 0;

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
  end;
end;

procedure CheckCallbackErrors;
var Host: THost; R: TGocciaRunResult; Value: TValue; Errors: string;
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
  finally
    Host.Free;
  end;
end;

procedure CheckFetch;
var Host: THost; Transport: TTransport; Ref: IGocciaFetchTransport; R: TGocciaRunResult; Value: TValue; Thread: TLater;
begin
  Transport := TTransport.Create;
  Ref := Transport;
  Host := THost.Create(False, Ref);
  try
    { shorter than the answer takes }
    Host.Engine.TimeoutMs := 50;
    CheckOk(Host.Engine.Start('/fetch.js',
      'globalThis.get = () => { fetch("http://example.test/").then((r) => r.text()).then((t) => console.log(t)); };' +
      'globalThis.one = () => 1;'), 'the function that fetches');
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
    { one whose signal has a time of its own }
    R := Host.Engine.Start('/signal.js',
      'fetch("http://example.test/", { signal: AbortSignal.timeout(60) }).catch((e) => console.log(e.name));');
    Check(R.Ok and R.HasPending and (R.NextDueMs >= 0) and (R.NextDueMs <= 61), 'a fetch with a timeout: ' +
      Describe(R));
    while R.Ok and R.HasPending do R := Host.Engine.RunPending(-1);
    CheckDone(R, 'a fetch with a timeout');
    Expect(Host.Printed, 'TimeoutError', 'a fetch with a timeout');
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

{ Run runs to its end on the virtual clock, the work that steps left included, and steps go on from there }
procedure CheckRun;
var Host: THost; R: TGocciaRunResult; Began: Double;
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
var Host: THost; R: TGocciaRunResult; Began: Double;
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
    Check(Milliseconds - Began < WELL_BEFORE_MS, 'a deterministic engine waits for no timer');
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
  Part('Run', @CheckRun);
  Part('deterministic', @CheckDeterministic);
  if Failures > 0 then Halt(1);
  WriteLn('Pending work in steps: passed');
end.
