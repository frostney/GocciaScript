program SetupNoMemoryTest;

{ What the system refuses memory for while a built-in is set up on its first use (Goccia.LazySetup), or while a realm is
  made, ends the run and leaves the engine usable (ADR 0438). For each case the test's memory manager refuses the
  first allocation after the script's arm(), then in the next run the second, and so on until nothing is refused:
  every refused run ends as out of memory, no catch or finally of the script runs, and the next run, in the same
  engine, finds the built-in as if nothing had happened. The last one checks what the built-in does, also across
  realms: a realm's built-ins know another realm's values, and take their prototypes from the other realm, by what
  every realm's set-up makes in the same order, which a set-up that ran again must not disturb. Of a case's many
  allocations some are left out, but each of the last ones is refused too, in an engine of its own: there the run puts
  back what it began with. Every new engine gets a new thread. What the engine does after a refusal can be refused
  memory too, a SetLength to a smaller length above 0 among it: at some places of each case one more of the
  allocations that follow is refused, each in turn, and for a realm and for modules also after a limit of the engine's
  own stopped the run. After an exception that a host's function raised while modules were evaluated, one of them is
  refused, then two, then all from a second one on: the host gets its own exception, and the next run none. A clean-up
  of modules that was left unfinished is refused memory once more in the next run or set-up step, or its engine is
  freed. The modules a run loads are checked in the same way: a load that was refused memory runs again at the next
  import. An error keeps what a host reads of it beside its message, whichever of the keys for that was
  refused. The host is told once of every rejection that is its own, also when memory is refused while it is told (ADR
  0444). CI runs it with GOCCIA_GC_VERIFY=1, where a collection checks the heap, and without, where other allocations
  are refused. With the JIT on, a refused run may also finish, with the value it has without a refusal: the JIT leaves
  a function that it has no memory for to the interpreter. With GOCCIA_JIT=0 only a run may that was refused memory
  inside a garbage collection, which then keeps what it cannot tell is dead; CI runs both. An argument names the one
  case to run, or a part of them: 2/3 is the second of three. Prints "set-up without memory: ok". }

{$mode delphiunicode}{$H+}
{$modeswitch nestedprocvars}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes,
  Math,
  SysUtils,

  Goccia.Capabilities,
  Goccia.Core,
  Goccia.Embed,
  Goccia.Handles,
  Goccia.HostAPI,
  Goccia.LazySetup,
  Goccia.VM,
  TestingPascalLibrary.FileSystem;

type
  TCase = record
    Name: UnicodeString;
    { runs once in the engine first, with nothing refused }
    First: UnicodeString;
    { calls arm() before what is refused memory; Expected is its result }
    Source, Expected: UnicodeString;
    { a new engine for each refusal, where the builds inside a build are never done already: the case refuses the outer
      build's own allocations too }
    Afresh: Boolean;
  end;

const
  { a value of one realm that the other's methods accept, and a prototype taken from the other realm }
  ACROSS_INTL =
    'const f = new Intl.NumberFormat("en"); const g = Reflect.construct(Intl.NumberFormat, ["en"], bare(other)); ' +
    '[other.Intl.NumberFormat.prototype.resolvedOptions.call(f).locale, f instanceof other.Intl.NumberFormat, ' +
    'Object.getPrototypeOf(g) === other.Intl.NumberFormat.prototype].join();';
  ACROSS_TEMPORAL =
    'const d = Temporal.PlainDate.from("2020-01-02"); const g = Reflect.construct(Temporal.PlainDate, [2020, 1, 2], bare(other)); ' +
    '[Object.getOwnPropertyDescriptor(other.Temporal.PlainDate.prototype, "day").get.call(d), ' +
    'd instanceof other.Temporal.PlainDate, Object.getPrototypeOf(g) === other.Temporal.PlainDate.prototype].join();';
  { a function of realm r without a prototype of its own }
  BARE = 'const bare = (r) => { const f = new r.Function(); f.prototype = null; return f; }; ';

  CASES: array[0..22] of TCase = (
    (Name: 'Temporal'; First: '';
     Source: 'arm(); Temporal.PlainDate.from("2020-01-02").add({ days: 3 }).toString();'; Expected: '2020-01-05'),
    (Name: 'a function pointer'; First: 'globalThis.lib = FFI.open("libc.so.6"); ' +
       'globalThis.OfInt = FFI.callback({ args: ["i32"], returns: "i32" });';
     Source: 'const p = lib.symbol("abs"); arm(); OfInt.at(p)(-5) + "," + OfInt.at(p)(6);'; Expected: '5,6'),
    (Name: 'Intl'; First: ''; Source: 'arm(); new Intl.NumberFormat("en").format(1234.5);'; Expected: '1,234.5'),
    (Name: 'a locale method'; First: ''; Source: 'arm(); (1234.5).toLocaleString("de");'; Expected: '1.234,5'),
    { Temporal's build declares the methods, Intl's build runs inside the one that defines them }
    (Name: 'toLocaleString of Temporal'; First: '';
     Source: 'arm(); Temporal.PlainDate.from("2020-01-02").toLocaleString("en-US");'; Expected: '1/2/2020'),
    (Name: 'toLocaleString once Temporal is there'; First: 'typeof Temporal;';
     Source: 'const d = Temporal.PlainDate.from("2020-01-02"); arm(); d.toLocaleString("en-US");'; Expected: '1/2/2020'),
    (Name: 'a property replaced before its build'; First: 'globalThis.Intl = 5;';
     Source: 'arm(); [(1234.5).toLocaleString("en"), Intl].join();'; Expected: '1,234.5,5'),
    (Name: 'URL'; First: ''; Source: 'arm(); new URL("../b?c=1", "https://a.example/x/y").href;';
     Expected: 'https://a.example/b?c=1'),
    { Blob's, the encoders' and URL's builds run inside it }
    (Name: 'Response'; First: ''; Source: 'arm(); new Response("ab", { headers: { x: "1" } }).headers.get("X");';
     Expected: '1'; Afresh: True),
    { its build compiles regular expressions }
    (Name: 'Headers'; First: 'typeof Blob; typeof TextEncoder; typeof URL;';
     Source: 'arm(); new Headers({ x: "1" }).get("x");'; Expected: '1'),
    (Name: 'a DOMException'; First: 'typeof DOMException;'; Source: 'arm(); new DOMException("m", "AbortError").name;';
     Expected: 'AbortError'),
    (Name: 'a named time zone'; First: 'typeof Temporal;';
     Source: 'arm(); Temporal.Instant.fromEpochMilliseconds(0).toZonedDateTimeISO("Etc/Greenwich").offset;';
     Expected: '+00:00'),
    { (EXPECTED_ZONE when GOCCIA_TZDIR names a directory with other data than the engine's own) }
    (Name: 'a time zone from a file'; First: 'typeof Temporal;';
     Source: 'arm(); Temporal.Instant.fromEpochMilliseconds(0).toZonedDateTimeISO("Europe/Berlin").offset;';
     Expected: '+01:00'),
    (Name: 'the Function constructor'; First: ''; Source: 'arm(); new Function("a", "b", "return a * b")(4, 2);';
     Expected: '8'),
    (Name: 'a regular expression'; First: ''; Source: 'arm(); [new RegExp("a(b)+", "i").test("xAB"), /c|d/.test("d")].join();';
     Expected: 'true,true'),
    (Name: 'events'; First: ''; Source: 'arm(); AbortSignal.abort(new DOMException("m", "AbortError")).reason.name;';
     Expected: 'AbortError'),
    (Name: 'every descriptor'; First: '';
     Source: 'arm(); const o = Object.getOwnPropertyDescriptors(globalThis); [typeof o.Intl.value, typeof o.Temporal.value, ' +
       'typeof o.URL.value, typeof o.fetch.value].join();'; Expected: 'object,object,function,function'),
    (Name: 'Intl beside another realm'''+'s'; First: 'globalThis.other = newRealm(); typeof other.Intl.NumberFormat;';
     Source: BARE + 'arm(); ' + ACROSS_INTL; Expected: 'en,false,true'),
    (Name: 'Temporal beside another realm'''+'s'; First: 'globalThis.other = newRealm(); typeof other.Temporal.PlainDate;';
     Source: BARE + 'arm(); ' + ACROSS_TEMPORAL; Expected: '2,false,true'),
    (Name: 'a new realm'; First: '';
     Source: BARE + 'arm(); const other = newRealm(); disarm(); ' + ACROSS_INTL; Expected: 'en,false,true'),
    { the script's own functions, which are compiled at their first call; each run parses the script again }
    (Name: 'functions'; First: '';
     Source: 'const twice = (list) => { const add = (n) => n + n; return list.map(add); }; ' +
       'const spread = (...rest) => { const [first, ...others] = rest; return { first, others }; }; ' +
       'const count = (n) => (n === 0 ? 0 : 1 + count(n - 1)); arm(); ' +
       'JSON.stringify([twice([1, 2, 3]), spread(1, 2, 3), count(50)]);'; Expected: '[[2,4,6],{"first":1,"others":[2,3]},50]'),
    (Name: 'classes, generators, collections, regular expressions and strings'; First: '';
     Source: 'class Shape { #side = 2; static made = 0; constructor() { Shape.made += 1; } get area() { return this.#side ** 2; } } ' +
       'class Named extends Shape { name = "n"; toString() { return `${this.name}:${this.area}`; } } ' +
       'function* upTo(n) { for (let i = 0; i < n; i++) yield i; } arm(); ' +
       'const m = new Map([...upTo(40)].map((i) => [`key ${i}`, { i }])); const o = {}; ' +
       'for (const [k, v] of m) o[k.replace(/ (\d)/, "_$1")] = v.i; ' +
       '[new Named(), new Named(), Shape.made, Object.keys(o).length, o.key_39, "b,a".split(",").sort().join("")].join();';
     Expected: 'n:4,n:4,2,40,39,ab'),
    { an object of its own hidden class, which every refused run leaves with some of its keys }
    (Name: 'an object with many keys'; First: 'globalThis.wide = {};';
     Source: 'arm(); for (let i = 0; i < 100; i++) wide[`k${i}`] = i; Object.defineProperty(wide, "k3", { enumerable: false }); ' +
       'let sum = 0; for (const k of Object.getOwnPropertyNames(wide)) sum += wide[k]; [sum, Object.keys(wide).length].join();';
     Expected: '4950,99')
  );

  { what CI's directory for GOCCIA_TZDIR has under Europe/Berlin: the file of Asia/Tokyo }
  EXPECTED_ZONE = '+09:00';

  { which allocations are refused in turn: each of the first ones, then ever fewer, so that a case with many ends, and
    each of the last ones, where what was begun is put back }
  EACH_OF_THE_FIRST = 400;
  STEP_DIVISOR = 200;
  EACH_OF_THE_LAST = 20;

  { what a script may use before the memory limit refuses it, and how its run ends then }
  ROOM = 256 * 1024;
  INSTRUCTIONS = 100000;
  PAST_THE_INSTRUCTIONS = '<Error: Execution exceeded instruction limit of 100000>';
  PAST_THE_LIMIT = '<RangeError: Allocation failed: GC heap size exceeds the configured memory limit>';

var
  { the allocations still let through before one is refused (Armed), and whether one was }
  Armed, Refused: Boolean;
  { the one of those after it (Followed of them so far) that is refused too, 0 for none, and whether it was. How many
    a case's second refusals were }
  SecondAt, Followed: Integer;
  SecondRefused: Boolean;
  Seconds: Integer;
  { from the second refusal on, everything is refused }
  Stays: Boolean;
  { the first refusal is the memory limit's, one more than LimitRefusals, or it is another limit that ends the run }
  LimitFirst: Boolean;
  LimitRefusals: Int64;
  { the thread whose allocations count: an engine's timer thread allocates too }
  TestThread: TThreadID;
  Remaining, RefuseAt: Integer;
  { the next allocation is the record of an exception of the host's, and does not count }
  HostRaises: Boolean;
  OldManager, NewManager: TMemoryManager;
  Failures: Integer = 0;
  { a refused run may finish (MayFinish), and how many of a case's did }
  JitOn: Boolean;
  Finished: Integer;
  { the VM's part of a garbage collection, whether it runs now, and whether the first refusal came in it }
  ScanVMRoots: procedure;
  Scanning, RefusedScanning: Boolean;
  { whether the run that a case's step was to refuse an allocation in was refused it }
  WasRefused: Boolean;
  { the files of CheckModules }
  Dir: string;

{ before a run }
procedure ForgetRefusals;
begin
  Refused := False;
  RefusedScanning := False;
  SecondRefused := False;
  Followed := 0;
  { which Breaks turns off }
  RaiseMaxFrameCount := 16;
end;

procedure Fail(const AMessage: UnicodeString);
begin
  Inc(Failures);
  WriteLn(ErrOutput, 'FAIL ', AMessage);
end;

type
  { the refusals that a run without one puts aside }
  TKept = record
    First, Second, After: Integer;
    Again: Boolean;
  end;

function RefuseNothing: TKept;
begin
  Result.First := RefuseAt;
  Result.Second := SecondAt;
  Result.After := Followed;
  Result.Again := SecondRefused;
  RefuseAt := High(Integer);
  SecondAt := 0;
end;

procedure RefuseAgain(const AKept: TKept);
begin
  RefuseAt := AKept.First;
  SecondAt := AKept.Second;
  Followed := AKept.After;
  SecondRefused := AKept.Again;
end;

type
  TStep = procedure is nested;

  TStepThread = class(TThread)
  private
    FStep: TStep;
  protected
    procedure Execute; override;
  end;

procedure TStepThread.Execute;
begin
  TestThread := GetCurrentThreadId;
  FStep;
end;

{ AStep on a thread of its own, which has had no engine: what one before it left in the thread's variables, such as a
  key, could stand in for what a refused run did not make }
procedure OnNewThread(AStep: TStep);
var
  Thread: TStepThread;
begin
  Thread := TStepThread.Create(True);
  try
    Thread.FStep := AStep;
    Thread.Start;
    Thread.WaitFor;
    TestThread := GetCurrentThreadId;
    if Thread.FatalException <> nil then
      raise Exception.Create(Thread.FatalException.ClassName + ': ' + Exception(Thread.FatalException).Message);
  finally
    Thread.Free;
  end;
end;

{ AStep's last allocations, each refused in turn from the last one on. AStep makes an engine of its own, where a few
  allocations come and go with the addresses: a hidden class makes its hash at the fourth look-up that a cache by
  address leaves to it }
procedure RefuseTheLast(const AName: UnicodeString; AStep: TStep);
var
  Count, Left: Integer;
begin
  RefuseAt := High(Integer);
  OnNewThread(AStep);
  Count := RefuseAt - Remaining;
  RefuseAt := Count;
  Left := Min(Count, EACH_OF_THE_LAST);
  while (Left > 0) and (Failures <= 5) do
  begin
    OnNewThread(AStep);
    if WasRefused then Dec(Left)
    else if Count - RefuseAt >= EACH_OF_THE_LAST then
    begin
      Fail(AName + ': allocation ' + IntToStr(RefuseAt) + ' of ' + IntToStr(Count) + ' was not made');
      Exit;
    end;
    Dec(RefuseAt);
  end;
  RefuseAt := Count;
end;

{ AStep with the allocation at RefuseAt refused, and then also one of those after it until the run ends: each of them
  in turn, or the first AEach, the last AEach and some between. Two more at either end, as the raise of a refusal by
  this test asks for up to two before those }
procedure RefuseASecond(AEach: Integer; AStep: TStep);
var
  Count: Integer;
begin
  Inc(AEach, 2);
  SecondAt := High(Integer);
  OnNewThread(AStep);
  Count := Followed;
  SecondAt := 1;
  while (SecondAt <= Count) and (Failures <= 5) do
  begin
    OnNewThread(AStep);
    if SecondRefused then Inc(Seconds);
    if (SecondAt >= AEach) and (SecondAt < Count - AEach) then
      SecondAt := Min(SecondAt + Max(1, Count div 8), Count - AEach)
    else Inc(SecondAt);
  end;
  SecondAt := 0;
end;

{ RefuseASecond where a case's Count allocations begin, where they end and at two places between, AEach of them at
  either end }
procedure RefuseTwo(ACount, AEach: Integer; AStep: TStep);
var
  I: Integer;
begin
  for I := 1 to ACount do
    if (I <= AEach) or (I > ACount - AEach) or (I = ACount div 3) or (I = 2 * ACount div 3) then
    begin
      if Failures > 5 then Break;
      RefuseAt := I;
      RefuseASecond(EACH_OF_THE_LAST, AStep);
    end;
  RefuseAt := ACount;
end;

{ whether each collection checks the heap, which takes long }
function Verifying: Boolean;
begin
  Result := GetEnvironmentVariable('GOCCIA_GC_VERIFY') <> '';
end;

{ which allocations the run was refused, for a message }
function Places: UnicodeString;
begin
  Result := ', allocation ' + IntToStr(RefuseAt) + ' refused';
  if LimitFirst or (RefuseAt = High(Integer)) then Result := ', stopped by the limit';
  if SecondAt > 0 then Result := Result + ', then number ' + IntToStr(SecondAt) + ' after it';
  if Stays then Result := Result + ' and all from there on';
end;

{ whether a refused run finished as one without a refusal does, which it may with the JIT, or when a collection was
  refused the table of a frame's live registers: it then keeps what every register of the frame holds }
function MayFinish(const AGot, AExpected: UnicodeString): Boolean;
begin
  Result := (JitOn or RefusedScanning) and (AGot = AExpected);
  if Result then Inc(Finished);
end;

{ the case's line of the output }
procedure Report(const AName: UnicodeString; ARefusals: Integer);
begin
  Write(AName, ': ', ARefusals, ' refusals');
  if RefuseAt < High(Integer) then Write(', ', RefuseAt, ' allocations');
  if Seconds > 0 then Write(', ', Seconds, ' second refusals');
  if Finished > 0 then Write(', ', Finished, ' finished');
  Seconds := 0;
  WriteLn;
end;

{ an allocation of any kind: refused when its turn has come. One that the run-time library makes to raise an exception
  counts too (#4103), but for the record of an exception of the host's (HostRaises): refused it, EOutOfMemory arrives
  instead }
procedure MeetAllocation;
var
  E: EOutOfMemory;
begin
  if not Armed or (GetCurrentThreadId <> TestThread) then Exit;
  if HostRaises then
  begin
    HostRaises := False;
    Exit;
  end;
  if LimitFirst and not Refused and ((MemoryRefusalCount > LimitRefusals) or (LimitAbortKind <> 0)) then
  begin
    Refused := True;
    Followed := 0;
  end;
  if Refused then
  begin
    Inc(Followed);
    if Followed < SecondAt then Exit;
    SecondRefused := True;
  end
  else
  begin
    Dec(Remaining);
    if Remaining > 0 then Exit;
    Refused := True;
    RefusedScanning := Scanning;
    Followed := 0;
  end;
  Armed := False;
  E := EOutOfMemory.Create('refused by the test');
  Armed := (SecondAt > 0) and (Stays or not SecondRefused);
  raise E;
end;

function CountedGetMem(ASize: PtrUInt): Pointer;
begin
  MeetAllocation;
  Result := OldManager.GetMem(ASize);
end;

function CountedAllocMem(ASize: PtrUInt): Pointer;
begin
  MeetAllocation;
  Result := OldManager.AllocMem(ASize);
end;

function CountedReallocMem(var AMemory: Pointer; ASize: PtrUInt): Pointer;
begin
  if ASize > 0 then MeetAllocation;
  Result := OldManager.ReallocMem(AMemory, ASize);
end;

function ArmNative(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Remaining := RefuseAt;
  LimitRefusals := MemoryRefusalCount;
  HostRaises := False;
  Armed := True;
  Res := VUndefined;
  Result := True;
end;

function DisarmNative(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Armed := False;
  Res := VUndefined;
  Result := True;
end;

{ arms for the script that is about to run, whose own compile and declarations count too }
procedure ArmNow;
begin
  Remaining := RefuseAt;
  HostRaises := False;
  Armed := True;
end;

{ the allocation to refuse after RefuseAt }
function NextRefusal: Integer;
begin
  if RefuseAt < EACH_OF_THE_FIRST then Result := RefuseAt + 1 else Result := RefuseAt + RefuseAt div STEP_DIVISOR;
end;

{ newRealm(): the global object of a further realm }
function NewRealmNative(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var
  R, Caller: Integer;
begin
  Caller := CurRealm;
  if not CreateHostRealm(R) then Exit(False);
  SwitchRealm(R);
  Res := GlobalObj;
  SwitchRealm(Caller);
  Result := True;
end;

{ bareRealm(): the same without the host's globals }
function BareRealmNative(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var
  R, Caller: Integer;
begin
  Caller := CurRealm;
  if not CreateRealmOrForget(R) then Exit(False);
  SwitchRealm(R);
  Res := GlobalObj;
  SwitchRealm(Caller);
  Result := True;
end;

{ the VM's root scanner, which every collection calls }
procedure ScanRootsWatched;
begin
  Scanning := True;
  try
    ScanVMRoots;
  finally
    Scanning := False;
  end;
end;

function NewEngine(ATestMode: Boolean = False): TGocciaEngine;
var
  Err: UnicodeString;
begin
  Result := TGocciaEngine.Create;
  Result.ResultForm := grfString;
  Result.SourceKind := gskScript;
  { the whole language: its functions are compiled at their first call }
  Result.Profile := Default(TLangProfile);
  Result.Capabilities := TGocciaCapabilities.Unrestricted;
  Result.TestMode := ATestMode;
  if not Result.PrepareHost(Err) then raise Exception.Create('prepare: ' + string(Err));
  if ATestMode and not InstallTestingAPI(Err) then raise Exception.Create('the testing API: ' + string(Err));
  ScanVMRoots := GCRootScanner;
  GCRootScanner := ScanRootsWatched;
  DefineNative(GlobalObj, 'arm', @ArmNative, 0);
  DefineNative(GlobalObj, 'disarm', @DisarmNative, 0);
  DefineNative(GlobalObj, 'newRealm', @NewRealmNative, 0);
  DefineNative(GlobalObj, 'bareRealm', @BareRealmNative, 0);
end;

{ what Source gives, '<out of memory>' when the run ended so, or the error it threw }
function RunOf(const AEngine: TGocciaEngine; const ASource: UnicodeString): UnicodeString;
var
  R: TGocciaRunResult;
begin
  try
    R := AEngine.Run('/case.js', ASource);
    if R.Ok then Result := R.ResultText
    else Result := '<' + R.ErrorMessage + '>';
  except
    on E: EOutOfMemory do Result := '<out of memory>';
  end;
  Armed := False;
end;

{ ASource as a function's body: its last statement, an expression, returned }
function BodyOf(const ASource: UnicodeString): UnicodeString;
var
  I: Integer;
begin
  I := Length(ASource) - 1;
  while (I > 0) and (ASource[I] <> ';') do Dec(I);
  Result := Copy(ASource, 1, I) + ' return ' + Copy(ASource, I + 1, Length(ASource));
end;

procedure CheckCase(const ACase: TCase);
const
  LISTING = '[Object.getOwnPropertyNames(globalThis), Object.getOwnPropertyNames(String.prototype), typeof globalThis.caught].join();';
var
  Engine: TGocciaEngine;
  Got, Keys, Expected: UnicodeString;
  Refusals, Realms: Integer;

  procedure Start;
  begin
    Engine := NewEngine;
    if ACase.First <> '' then
    begin
      Got := RunOf(Engine, ACase.First);
      if Copy(Got, 1, 1) = '<' then Fail(ACase.Name + ': its first script: ' + Got);
    end;
    Keys := RunOf(Engine, LISTING);
    Realms := RealmCount;
  end;

  function Run: UnicodeString;
  begin
    ForgetRefusals;
    Result := RunOf(Engine, '{ let result; try { result = (() => { ' + BodyOf(ACase.Source) + ' })(); } ' +
      'catch (e) { globalThis.caught = e; throw e; } finally { if (result === undefined) globalThis.caught = 1; } result; }');
  end;

  { the run that an allocation is refused in, and what it left of the engine }
  procedure RunRefused;
  begin
    Got := Run;
    WasRefused := Refused;
    if not WasRefused then Exit;
    Inc(Refusals);
    if MayFinish(Got, Expected) then
    begin
      { the realm that the case makes is there }
      if ACase.Name = 'a new realm' then Inc(Realms);
    end
    else if Got <> '<out of memory>' then
      Fail(ACase.Name + Places + ': ' + Got);
    { what a collection finds, and what a script sees }
    CollectMinor;
    CollectMajor;
    Got := RunOf(Engine, LISTING);
    if Got <> Keys then Fail(ACase.Name + Places + ', then: ' + Got);
    if RealmCount <> Realms then Fail(ACase.Name + Places + ': a realm stayed');
  end;

  { one engine, whose every run goes on from what the refused one before it left }
  procedure InOneEngine;
  begin
    Start;
    try
      repeat
        RunRefused;
        if WasRefused then RefuseAt := NextRefusal;
      until not WasRefused or (Failures > 5);
    finally
      FreeAndNil(Engine);
    end;
  end;

  { one refused run in a new engine, and one that finds memory for everything }
  procedure InNewEngine;
  var
    Kept: TKept;
  begin
    Start;
    try
      RunRefused;
      if not WasRefused then Exit;
      Kept := RefuseNothing;
      Got := Run;
      RefuseAgain(Kept);
      if Got <> Expected then Fail(ACase.Name + Places + ', the next run: ' + Got);
    finally
      FreeAndNil(Engine);
    end;
  end;

begin
  Expected := ACase.Expected;
  if (ACase.Name = 'a time zone from a file') and (GetEnvironmentVariable('GOCCIA_TZDIR') <> '') then
    Expected := EXPECTED_ZONE;
  RefuseAt := 1;
  Refusals := 0;
  Finished := 0;
  Engine := nil;
  if not ACase.Afresh then OnNewThread(InOneEngine)
  else
    repeat
      OnNewThread(InNewEngine);
      if WasRefused then RefuseAt := NextRefusal;
    until not WasRefused or (Failures > 5);
  if Failures > 5 then Exit;
  if Got <> Expected then Fail(ACase.Name + ' after ' + IntToStr(Refusals) + ' refusals: ' + Got);
  if Refusals = 0 then Fail(ACase.Name + ': nothing was refused');
  RefuseTheLast(ACase.Name, InNewEngine);
  if ACase.Name = 'a new realm' then RefuseTwo(RefuseAt, EACH_OF_THE_LAST, InNewEngine)
  else RefuseTwo(RefuseAt, 2, InNewEngine);
  Report(ACase.Name, Refusals);
end;

{ a realm that the memory limit refuses, the one with the host's globals or a bare one: the script gets a RangeError.
  Then the system refuses memory for what follows }
procedure CheckRealmLimit(ABare: Boolean);
var
  Engine: TGocciaEngine;
  Name, Make, Got, Expected: UnicodeString;
  Refusals, Realms: Integer;

  procedure InNewEngine;
  var
    Kept: TKept;
  begin
    Engine := NewEngine;
    try
      Realms := RealmCount;
      Engine.MaxMemory := HeapUsedBytes + HeapChargedExternalBytes + ROOM;
      LimitRefusals := High(Int64);
      LimitFirst := True;
      ForgetRefusals;
      Got := RunOf(Engine, 'arm(); ' + Make + ' "made";');
      WasRefused := Refused;
      Inc(Refusals, Ord(WasRefused));
      if (Got <> Expected) and not (SecondRefused and (Got = '<out of memory>')) then Fail(Name + Places + ': ' + Got);
      if RealmCount <> Realms then Fail(Name + Places + ': a realm stayed');
      LimitFirst := False;
      Engine.MaxMemory := 0;
      CollectMinor;
      CollectMajor;
      Kept := RefuseNothing;
      Got := RunOf(Engine, Make + ' typeof other.Object;');
      RefuseAgain(Kept);
      if Got <> 'function' then Fail(Name + ', the next run: ' + Got);
      if RealmCount <> Realms + 1 then Fail(Name + ', the next run: ' + IntToStr(RealmCount) + ' realms');
    finally
      LimitFirst := False;
      Engine.Free;
    end;
  end;

begin
  Name := 'a new realm past the memory limit';
  Make := 'var other = newRealm();';
  if ABare then
  begin
    Name := 'a bare realm past the memory limit';
    Make := 'var other = bareRealm();';
  end;
  Expected := PAST_THE_LIMIT;
  RefuseAt := High(Integer);
  Refusals := 0;
  Finished := 0;
  { so near the limit each run collects again and again, which takes seconds when every collection checks the heap }
  if Verifying then RefuseASecond(4, InNewEngine)
  else RefuseASecond(High(Integer) div 2, InNewEngine);
  if Seconds = 0 then Fail(Name + ': nothing was refused');
  Report(Name, Refusals);
end;

{ a script's own global names, whose tables grow with them: each run declares four more }
procedure CheckGlobals;
const
  HELD = 'let a = 1, b = 2, c = 3, d = 4, e = 5, f = 6, g = 7, h = 8, i = 9, j = 10, k = 11, l = 12, m = 13, n = 14; ';
  SUM = '[a, b, c, d, e, f, g, h, i, j, k, l, m, n].join();';
  EXPECTED = '1,2,3,4,5,6,7,8,9,10,11,12,13,14';
var
  Engine: TGocciaEngine;
  Got, N, Source: UnicodeString;
  Refusals: Integer;
begin
  RefuseAt := 1;
  Refusals := 0;
  Finished := 0;
  Engine := NewEngine;
  try
    Got := RunOf(Engine, HELD + SUM);
    if Got <> EXPECTED then Fail('globals: ' + Got);
    while Failures <= 5 do
    begin
      N := IntToStr(RefuseAt);
      Source := 'let x' + N + ' = 1; const y' + N + ' = 2; var v' + N + ' = 3; function w' + N +
        '() { return 4; } x' + N + ' + y' + N + ' + v' + N + ' + w' + N + '();';
      ForgetRefusals;
      ArmNow;
      Got := RunOf(Engine, Source);
      if not Refused then Break;
      Inc(Refusals);
      if (Got <> '<out of memory>') and not MayFinish(Got, '10') then Fail('globals, allocation ' + N + ' refused: ' + Got);
      CollectMinor;
      CollectMajor;
      Got := RunOf(Engine, SUM);
      if Got <> EXPECTED then Fail('globals, after allocation ' + N + ' was refused: ' + Got);
      Inc(RefuseAt);
    end;
    if Got <> '10' then Fail('globals after ' + IntToStr(Refusals) + ' refusals: ' + Got);
    Report('global names', Refusals);
  finally
    Engine.Free;
  end;
end;

procedure WriteFile(const AName: string; const ABytes: RawByteString);
var
  F: TFileStream;
begin
  F := TFileStream.Create(Dir + AName, fmCreate);
  try
    F.WriteBuffer(ABytes[1], Length(ABytes));
  finally
    F.Free;
  end;
end;

{ a cycle of two modules, a data module and a bytecode file }
procedure WriteModules;
var
  Engine: TGocciaEngine;
  R: TGocciaRunResult;
  Bytes: TBytes;
  Code: RawByteString;
begin
  WriteFile('dep.mjs', 'import { y } from "./leaf.mjs"; import data from "./data.json" with { type: "json" }; ' +
    'export const x = [y].map((v) => v + data.z)[0];');
  WriteFile('leaf.mjs', 'import { x } from "./dep.mjs"; export const y = 1; export const later = () => x;');
  WriteFile('data.json', '{ "z": 2 }');
  { waiting.mjs waits for awaits.mjs, and has a dependency that comes after it }
  WriteFile('awaits.mjs', 'globalThis.evaluating?.(); await 0; globalThis.awaited++; export const d = [1].map((v) => v + 1)[0]; await d;');
  WriteFile('breaking.mjs', 'globalThis.evaluating(); export const x = 7;');
  WriteFile('plain.mjs', 'export const e = [2].map((v) => v + 1)[0];');
  WriteFile('waiting.mjs', 'import { d } from "./awaits.mjs"; import { e } from "./plain.mjs"; ' +
    'globalThis.waited++; export const a = [d, e].join();');
  Engine := NewEngine;
  try
    Engine.SourceKind := gskModule;
    if not Engine.CompileArtifact(Dir + 'code.mjs', 'export const c = 4;', Bytes, R) then
      raise Exception.Create('code.mjs: ' + string(R.ErrorMessage));
  finally
    Engine.Free;
  end;
  SetString(Code, PAnsiChar(@Bytes[0]), Length(Bytes));
  WriteFile('code.gbc', Code);
end;

type
  { the modules of a run: Source, a Module's entry or the Script of a host's step, leaves Expected in out. The refusals
    begin with the run, or (Arms) where Source has arm() called }
  TModuleCase = record
    Name: UnicodeString;
    Step, Arms: Boolean;
    Source, Expected: UnicodeString;
    { the instruction limit ends its first run, and the system refuses memory for what follows }
    Limited: Boolean;
    { an exception of the host's does, which breaks() raises }
    Breaks: Boolean;
  end;

const
  { evaluating(), which awaits.mjs calls: endless, but in the first run only }
  ENDLESS = 'globalThis.evaluating = () => { if (globalThis.stopped) return; globalThis.stopped = true; arm(); for (;;); }; ';
  { each body runs at most once in a run: not at all when the refusal came after its end }
  AWAIT_COUNTS = 'globalThis.awaited = 0; globalThis.waited = 0; ';
  { the same with breaks(), from the evaluation itself or, where awaits.mjs goes on after its await, from a job }
  BREAKING = 'globalThis.evaluating = () => { if (!globalThis.stopped) { globalThis.stopped = true; breaks(); } }; ';
  BREAKING_LATER = 'delete globalThis.awaited; ' + AWAIT_COUNTS + 'if (!globalThis.stopped) { globalThis.stopped = true; ' +
    'Object.defineProperty(globalThis, "awaited", { configurable: true, get: () => 0, set: () => breaks() }); } ';
  AWAIT_OUT = 'globalThis.out = [m.a, globalThis.waited < 2, globalThis.awaited < 2].join();';

  MODULE_CASES: array[0..7] of TModuleCase = (
    (Name: 'modules'; Step: False; Arms: False;
     Source: 'import { x } from "./dep.mjs"; import { c } from "./code.gbc"; import * as leaf from "./leaf.mjs"; ' +
       'globalThis.out = [x, c, leaf.later(), typeof leaf].join();';
     Expected: '3,4,3,object'),
    (Name: 'modules in steps'; Step: True; Arms: False;
     Source: 'globalThis.out = ""; Promise.all([import("./dep.mjs"), import("./code.gbc")]).then(([dep, code]) => ' +
       'import("./leaf.mjs").then((leaf) => { globalThis.out = [dep.x, code.c, leaf.later(), typeof leaf].join(); }));';
     Expected: '3,4,3,object'),
    (Name: 'modules that await'; Step: False; Arms: False;
     Source: AWAIT_COUNTS + 'const m = await import("./waiting.mjs"); ' + AWAIT_OUT;
     Expected: '2,3,true,true'),
    { every allocation of the evaluation: of the many before it only the first are all refused }
    (Name: 'the evaluation of modules that await'; Step: True; Arms: True;
     Source: 'globalThis.out = ""; globalThis.evaluating = arm; ' + AWAIT_COUNTS +
       'import("./waiting.mjs").then((m) => { ' + AWAIT_OUT + ' });';
     Expected: '2,3,true,true'),
    (Name: 'modules that await past the instruction limit'; Step: True; Arms: True;
     Source: 'globalThis.out = ""; ' + ENDLESS + AWAIT_COUNTS +
       'import("./waiting.mjs").then((m) => { ' + AWAIT_OUT + ' });';
     Expected: '2,3,true,true'; Limited: True),
    (Name: 'an exception of the host''s from modules that await'; Step: True; Arms: True;
     Source: 'globalThis.out = ""; ' + AWAIT_COUNTS + BREAKING + 'import("./waiting.mjs").then((m) => { ' + AWAIT_OUT + ' });';
     Expected: '2,3,true,true'; Breaks: True),
    (Name: 'an exception of the host''s from a module that awaited'; Step: True; Arms: True;
     Source: 'globalThis.out = ""; ' + BREAKING_LATER + 'import("./waiting.mjs").then((m) => { ' + AWAIT_OUT + ' });';
     Expected: '2,3,true,true'; Breaks: True),
    { a host's function around the evaluation catches it, and the run imports the module again }
    (Name: 'an exception that the host caught'; Step: False; Arms: True;
     Source: BREAKING + 'import defer * as lazy from "./breaking.mjs"; catches(() => lazy.x); ' +
       'globalThis.out = (await import("./breaking.mjs")).x + "";';
     Expected: '7'; Breaks: True));
  THE_HOSTS_OWN = '<the host''s own>';

{ breaks(): raises an exception of the host's. What is refused memory comes after it }
procedure Breaks(const AValues: IGocciaValues; AData: Pointer; const AThis: TGocciaHandle;
  const AArgs: array of TGocciaHandle; var ARes: TGocciaHandle);
var
  E: EAbort;
begin
  E := EAbort.Create(THE_HOSTS_OWN);
  { the allocation after this is the record of E, which asks for no list of stack frames. Refused, it would put the
    EOutOfMemory of this test in E's place, where System's heap raises none and the run-time library has a record set
    aside }
  RaiseMaxFrameCount := 0;
  ArmNow;
  HostRaises := True;
  raise E;
end;

var
  ModulesLeave: procedure;

{ (HostExceptionLeaves) the engine, which kept the host's exception, raises it again once this returns }
procedure RaisesAgain;
begin
  ModulesLeave;
  HostRaises := True;
end;

{ catches(f): calls f, and handles that exception }
procedure Catches(const AValues: IGocciaValues; AData: Pointer; const AThis: TGocciaHandle;
  const AArgs: array of TGocciaHandle; var ARes: TGocciaHandle);
begin
  try
    AValues.Call(AArgs[0], AValues.Undefined, []);
  except
    on EAbort do;
  end;
end;

{ the modules a run loads, each time in a new engine }
procedure CheckModules(const ACase: TModuleCase);
var
  Engine: TGocciaEngine;
  { Stopped is what the first run gives when nothing is refused, or only what comes after its end }
  Got, Stopped: UnicodeString;
  Refusals, Third, Followers, Count: Integer;
  Kept: TKept;
  { the next run is refused memory from its own start on, not from the script's arm() on }
  FromTheStart: Boolean;
  { it is no run but a step of the host's set-up }
  SetsUp: Boolean;

  { the case's source, armed; what it left in out }
  function Load: UnicodeString;
  var
    R: TGocciaRunResult;
    Turns: Integer;
  begin
    Result := '';
    try
      ForgetRefusals;
      if FromTheStart or not ACase.Arms then ArmNow;
      if ACase.Step then
      begin
        Engine.SourceKind := gskScript;
        R := Engine.Start(Dir + 'step.js', ACase.Source);
        Turns := 0;
        while (R.ErrorMessage = '') and R.HasPending and (Turns < 100) do
        begin
          R := Engine.RunPending(50);
          Inc(Turns);
        end;
      end
      else
      begin
        Engine.SourceKind := gskModule;
        R := Engine.Run(Dir + 'entry.mjs', ACase.Source);
      end;
      Armed := False;
      if R.ErrorMessage <> '' then Exit('<' + R.ErrorMessage + '>');
    except
      on E: EOutOfMemory do Result := '<out of memory>';
      on E: EAbort do
      begin
        Armed := False;
        Result := UnicodeString(E.Message);
      end;
    end;
    Armed := False;
    Engine.SourceKind := gskScript;
    if Result = '' then Result := RunOf(Engine, 'globalThis.out;');
  end;

  procedure MakeEngine;
  var
    Values: IGocciaValues;
  begin
    Engine := NewEngine;
    if ACase.Breaks then
    begin
      Values := Engine.Values;
      Values.DefineGlobal('breaks', Values.NewFunction('breaks', 0, Breaks));
      Values.DefineGlobal('catches', Values.NewFunction('catches', 1, Catches));
    end;
    Engine.ProjectRoot := ExcludeTrailingPathDelimiter(Dir);
  end;

  { a globals module that is not there }
  procedure SetUp;
  var
    Error: UnicodeString;
    Roots: Integer;
  begin
    Roots := TempTop;
    ForgetRefusals;
    ArmNow;
    try
      Engine.InjectModuleGlobals(UnicodeString(Dir) + 'missing.mjs', Error);
      Armed := False;
    except
      on E: EOutOfMemory do Armed := False;
    end;
    WasRefused := Refused;
    if TempTop <> Roots then Fail(ACase.Name + ', allocation ' + IntToStr(Third) + ' of a set-up refused: its roots stayed');
  end;

  { a clean-up that was refused memory is refused it again in the run after, at its allocation Third, and left to the run
    after that; or, Third 0, the engine is freed with it, and the thread's next engine starts anew }
  procedure LeaveUnfinished;
  var
    Stayed: Boolean;
  begin
    Kept := RefuseNothing;
    Stayed := Stays;
    Stays := False;
    if Third = 0 then
    begin
      FreeAndNil(Engine);
      MakeEngine;
      if ACase.Limited then Engine.MaxInstructions := INSTRUCTIONS;
      Got := Load;
      if Got <> Stopped then Fail(ACase.Name + Places + ', the next engine: ' + Got);
      Engine.MaxInstructions := 0;
    end
    else if SetsUp then
    begin
      RefuseAt := Third;
      SetUp;
      RefuseAt := High(Integer);
    end
    else
    begin
      RefuseAt := Third;
      FromTheStart := True;
      Got := Load;
      FromTheStart := False;
      WasRefused := Refused;
      RefuseAt := High(Integer);
      if WasRefused and (Got <> '<out of memory>') and not MayFinish(Got, ACase.Expected) then
        Fail(ACase.Name + ', allocation ' + IntToStr(Third) + ' of the next run refused: ' + Got);
    end;
    Got := Load;
    RefuseAgain(Kept);
    Stays := Stayed;
    if Got <> ACase.Expected then
      Fail(ACase.Name + Places + ', then allocation ' + IntToStr(Third) + ' of the next run, the run after: ' + Got);
  end;

  { one refused load in a new engine, and one that finds memory for everything }
  procedure InNewEngine;
  begin
    MakeEngine;
    try
      LimitFirst := ACase.Limited;
      LimitRefusals := High(Int64);
      if ACase.Limited then Engine.MaxInstructions := INSTRUCTIONS;
      Got := Load;
      WasRefused := Refused;
      if not WasRefused then Exit;
      Inc(Refusals);
      if ACase.Breaks and ACase.Step then
      begin
        if Got <> Stopped then Fail(ACase.Name + Places + ': ' + Got);
      end
      { refused before the host's function could catch its exception, the run ends with that }
      else if (Got <> Stopped) and not (ACase.Breaks and (Got = THE_HOSTS_OWN)) and (Got <> '<out of memory>') and
        not MayFinish(Got, ACase.Expected) then Fail(ACase.Name + Places + ': ' + Got);
      LimitFirst := False;
      Engine.MaxInstructions := 0;
      CollectMinor;
      CollectMajor;
      if Third >= 0 then
      begin
        LeaveUnfinished;
        Exit;
      end;
      Kept := RefuseNothing;
      Got := Load;
      RefuseAgain(Kept);
      if Got <> ACase.Expected then Fail(ACase.Name + Places + ', the next run: ' + Got);
    finally
      LimitFirst := False;
      Engine.Free;
    end;
  end;

begin
  Refusals := 0;
  Finished := 0;
  Third := -1;
  FromTheStart := False;
  SetsUp := False;
  Stopped := '';
  if ACase.Limited then Stopped := PAST_THE_INSTRUCTIONS
  else if ACase.Breaks then
    if ACase.Step then Stopped := THE_HOSTS_OWN else Stopped := ACase.Expected;
  if ACase.Limited then
  begin
    RefuseAt := High(Integer);
    RefuseASecond(High(Integer) div 2, InNewEngine);
    if Seconds = 0 then Fail(ACase.Name + ': nothing was refused');
    Followers := Seconds;
    Third := 0;
    RefuseASecond(High(Integer) div 2, InNewEngine);
    { the last ones are the clean-up's }
    for Third := 1 to 60 do
    begin
      if Failures > 5 then Break;
      SecondAt := Followers - Third mod 20;
      OnNewThread(InNewEngine);
      if not WasRefused then Fail(ACase.Name + ': the run after has no allocation ' + IntToStr(Third));
    end;
    SetsUp := True;
    for Third := 1 to 20 do
    begin
      if Failures > 5 then Break;
      SecondAt := Followers - Third;
      OnNewThread(InNewEngine);
    end;
    SecondAt := 0;
    Report(ACase.Name, Refusals);
    Exit;
  end;
  if ACase.Breaks then
  begin
    RefuseAt := High(Integer);
    OnNewThread(InNewEngine);
    if Got <> Stopped then Fail(ACase.Name + ' without a refusal: ' + Got);
  end;
  RefuseAt := 1;
  repeat
    OnNewThread(InNewEngine);
    if WasRefused then RefuseAt := NextRefusal;
  until not WasRefused or (Failures > 5);
  if Failures > 5 then Exit;
  if ACase.Breaks then
  begin
    if Refusals = 0 then Fail(ACase.Name + ': nothing was refused');
    { those of the clean-up after the exception are the first ones. What the entry does to end asks for it again, so that
      its exception would stay with the engine only if nothing is there }
    Count := RefuseAt - 1;
    RefuseTwo(Count, IfThen(Verifying, 3, EACH_OF_THE_LAST), InNewEngine);
    Stays := True;
    RefuseTwo(Count, 3, InNewEngine);
    for SetsUp := False to True do
      for Third := 0 to 20 do
      begin
        if Failures > 5 then Break;
        RefuseAt := 1 + Third mod 4;
        SecondAt := 1;
        OnNewThread(InNewEngine);
      end;
    Stays := False;
    SecondAt := 0;
    RefuseAt := High(Integer);
    Report(ACase.Name, Refusals);
    Exit;
  end;
  if Got <> ACase.Expected then Fail(ACase.Name + ' after ' + IntToStr(Refusals) + ' refusals: ' + Got);
  RefuseTheLast(ACase.Name, InNewEngine);
  RefuseTwo(RefuseAt, 2, InNewEngine);
  Report(ACase.Name, Refusals);
end;

{ a test file that the instruction limit ends while modules that await are evaluated. The system refuses memory for what
  follows, and a test that the file declared imports them }
procedure CheckSuites;
var
  Engine: TGocciaEngine;
  Json, ErrorText: UnicodeString;
  Aborted: TGocciaAbort;
  Refusals: Integer;
  Kept: TKept;

  procedure InNewEngine;
  begin
    Engine := NewEngine(True);
    try
      Engine.ProjectRoot := ExcludeTrailingPathDelimiter(Dir);
      Engine.SourceKind := gskModule;
      Engine.MaxInstructions := INSTRUCTIONS;
      LimitFirst := True;
      LimitRefusals := High(Int64);
      ForgetRefusals;
      try
        ErrorText := Engine.Run(Dir + 'suite.mjs', 'test("imports", async () => { ' +
          'expect((await import("./waiting.mjs")).a).toBe("2,3"); }); ' + ENDLESS + AWAIT_COUNTS +
          'await import("./waiting.mjs");').ErrorMessage;
        if '<' + ErrorText + '>' <> PAST_THE_INSTRUCTIONS then Fail('the test file' + Places + ': ' + ErrorText);
      except
        on E: EOutOfMemory do;
      end;
      Armed := False;
      LimitFirst := False;
      if Refused then Inc(Refusals);
      Engine.MaxInstructions := 0;
      Kept := RefuseNothing;
      if not Engine.RunTests(Json, ErrorText, Aborted) or (Pos('"passed":1', Json) = 0) then
      begin
        RefuseAgain(Kept);
        Fail('the tests of a file' + Places + ': ' + ErrorText + ' ' + Json);
      end
      else RefuseAgain(Kept);
    finally
      LimitFirst := False;
      Engine.Free;
    end;
  end;

begin
  Refusals := 0;
  Finished := 0;
  RefuseAt := High(Integer);
  RefuseASecond(High(Integer) div 2, InNewEngine);
  if Seconds = 0 then Fail('the tests of a file: nothing was refused');
  Report('the tests of a file past the instruction limit', Refusals);
end;

{ what a host reads of an error beside its message: the suggestion, and the language switch that lets the code run. Each
  has a key that is made with the first such error of an engine }
procedure CheckErrorParts;
const
  MISSING_SWITCH = 'compat-arguments-object';
var
  Engine: TGocciaEngine;
  Got, Expected: UnicodeString;
  Refusals, Kept: Integer;

  function PartsOf: UnicodeString;
  var
    R: TGocciaRunResult;
  begin
    ForgetRefusals;
    try
      R := Engine.Run('/case.js', '({ read() { arm(); return arguments; } }).read();');
      Result := R.ErrorFeature + ',' + IntToStr(Pos('--' + MISSING_SWITCH, R.ErrorSuggestion)) + ',' + R.ErrorMessage;
    except
      on E: EOutOfMemory do Result := '<out of memory>';
    end;
    Armed := False;
  end;

  procedure InNewEngine;
  var
    Profile: TLangProfile;
  begin
    Profile := Default(TLangProfile);
    Profile.Restricted := True;
    Engine := NewEngine;
    try
      Engine.Profile := Profile;
      Got := PartsOf;
      WasRefused := Refused;
      if not WasRefused then Exit;
      Inc(Refusals);
      if (Got <> '<out of memory>') and not MayFinish(Got, Expected) then
        Fail('error parts, allocation ' + IntToStr(RefuseAt) + ' refused: ' + Got);
      CollectMinor;
      CollectMajor;
      Kept := RefuseAt;
      RefuseAt := High(Integer);
      Got := PartsOf;
      RefuseAt := Kept;
      if Got <> Expected then
        Fail('error parts, the run after allocation ' + IntToStr(RefuseAt) + ' was refused: ' + Got);
    finally
      Engine.Free;
    end;
  end;

begin
  Refusals := 0;
  Finished := 0;
  RefuseAt := High(Integer);
  OnNewThread(InNewEngine);
  Expected := Got;
  if (Copy(Expected, 1, Length(MISSING_SWITCH) + 1) <> MISSING_SWITCH + ',') or (Pos(',0,', Expected) > 0) then
    Fail('error parts: ' + Expected);
  RefuseAt := 0;
  repeat
    Inc(RefuseAt);
    OnNewThread(InNewEngine);
  until not WasRefused or (Failures > 5);
  if Got <> Expected then Fail('error parts after ' + IntToStr(Refusals) + ' refusals: ' + Got);
  Report('the parts of an error', Refusals);
end;

type
  { the numbers of the rejections that a host is told of }
  TListener = class
  public
    Values: IGocciaValues;
    Told: string;
    procedure Tell(const AReason: TGocciaHandle);
  end;

{ nothing that is refused is the host's own }
procedure TListener.Tell(const AReason: TGocciaHandle);
var
  WasArmed: Boolean;
begin
  WasArmed := Armed;
  Armed := False;
  Told := Told + IntToStr(Round(Values.ToNumber(AReason))) + ';';
  Armed := WasArmed;
end;

{ promises that the host held when they rejected, and let go of but for each third. What the system refuses memory for
  while the host is told of them ends that call; the calls after it tell of each that was not told, in the same order }
procedure CheckRejections;
const
  PROMISES = 12;
  { the first block of the table of handles, which grows with the next one }
  HANDLES = 256;
var
  Engine: TGocciaEngine;
  Listener: TListener;
  Held: array[0..PROMISES - 1] of TGocciaHandle;
  Settler, Reason: TGocciaHandle;
  Expected: string;
  Refusals: Integer;
  Full: Boolean;

  procedure RunPending(const AWhat: string);
  var
    R: TGocciaRunResult;
  begin
    try
      R := Engine.RunPending(0);
      if R.ErrorMessage <> '' then Fail(UnicodeString(AWhat) + ': ' + R.ErrorMessage);
    except
      on E: EOutOfMemory do if not Refused then raise;
    end;
    Armed := False;
  end;

  procedure ExpectTold(const AWanted, AWhat: string);
  begin
    if Listener.Told <> AWanted then
      Fail(UnicodeString('rejections, allocation ' + IntToStr(RefuseAt) + ' refused, ' + AWhat + ': ' + Listener.Told));
  end;

  procedure InNewEngine;
  var
    I: Integer;
  begin
    Listener := TListener.Create;
    Engine := NewEngine;
    try
      Listener.Values := Engine.Values;
      Engine.OnUnhandledRejection := Listener.Tell;
      for I := 0 to PROMISES - 1 do
      begin
        Held[I] := Listener.Values.NewPromise(Settler);
        Reason := Listener.Values.NewNumber(I);
        Listener.Values.SettlePromise(Settler, Reason, True);
        Listener.Values.Release(Reason);
        Listener.Values.Release(Settler);
      end;
      ForgetRefusals;
      RunPending('the host holds them all');
      ExpectTold('', 'while the host held them all');
      Expected := '';
      for I := 0 to PROMISES - 1 do
        if I mod 3 <> 2 then
        begin
          Listener.Values.Release(Held[I]);
          Expected := Expected + IntToStr(I) + ';';
        end;
      { every handle of the first block is held }
      if Full then
        for I := PROMISES div 3 to HANDLES - 1 do Listener.Values.NewNumber(I);
      ArmNow;
      RunPending('the host let go of some');
      if Refused then
      begin
        Inc(Refusals);
        CollectMinor;
        CollectMajor;
        RunPending('the call after the refused one');
      end;
      ExpectTold(Expected, 'those that the host let go of');
      for I := 0 to PROMISES - 1 do
        if I mod 3 = 2 then
        begin
          Listener.Values.Release(Held[I]);
          Expected := Expected + IntToStr(I) + ';';
        end;
      RunPending('the host let go of the others');
      RunPending('nothing is left');
      ExpectTold(Expected, 'and the others');
    finally
      Listener.Values := nil;
      Engine.Free;
      Listener.Free;
    end;
  end;

begin
  Refusals := 0;
  for Full := False to True do
  begin
    RefuseAt := 1;
    while Failures <= 5 do
    begin
      OnNewThread(InNewEngine);
      if not Refused then Break;
      Inc(RefuseAt);
    end;
  end;
  { the list of the callback's handles, and the next block of the table }
  if Refusals < 2 then Fail('rejections: only ' + IntToStr(Refusals) + ' refusals');
  Finished := 0;
  Report('rejections that the host is told of', Refusals);
end;

var
  { a case ran }
  Any: Boolean = False;
  { the cases so far }
  Asked: Integer = 0;

{ whether the argument names the case, or the part of them all that it is in: 2/3 is the second of three }
function Wanted(const AName: UnicodeString): Boolean;
var
  Argument: string;
  Slash, Part, Parts: Integer;
begin
  Argument := ParamStr(1);
  Slash := Pos('/', Argument);
  Result := (Argument = '') or (AName = UnicodeString(Argument));
  if (Slash > 0) and TryStrToInt(Copy(Argument, 1, Slash - 1), Part) and
    TryStrToInt(Copy(Argument, Slash + 1, MaxInt), Parts) and (Parts > 0) then
    Result := Asked mod Parts = Part - 1;
  Inc(Asked);
  Any := Any or Result;
end;

procedure CheckAll;
var
  I: Integer;
begin
  for I := Low(CASES) to High(CASES) do
    if Wanted(CASES[I].Name) then CheckCase(CASES[I]);
  if Wanted('a new realm past the memory limit') then CheckRealmLimit(False);
  if Wanted('a bare realm past the memory limit') then CheckRealmLimit(True);
  if Wanted('global names') then OnNewThread(CheckGlobals);
  if Wanted('the parts of an error') then CheckErrorParts;
  if Wanted('rejections') then CheckRejections;
  Dir := IncludeTrailingPathDelimiter(CreateUniqueTempDir('goccia-setup-no-memory-'));
  try
    WriteModules;
    for I := Low(MODULE_CASES) to High(MODULE_CASES) do
      if Wanted(MODULE_CASES[I].Name) then CheckModules(MODULE_CASES[I]);
    if Wanted('the tests of a file past the instruction limit') then CheckSuites;
  finally
    RemoveTempTree(Dir);
  end;
end;

begin
  JitOn := GetEnvironmentVariable('GOCCIA_JIT') <> '0';
  ModulesLeave := HostExceptionLeaves;
  HostExceptionLeaves := @RaisesAgain;
  GetMemoryManager(OldManager);
  NewManager := OldManager;
  NewManager.GetMem := @CountedGetMem;
  NewManager.AllocMem := @CountedAllocMem;
  NewManager.ReallocMem := @CountedReallocMem;
  SetMemoryManager(NewManager);
  { the program's first thread looks for the end of another one only once a second }
  OnNewThread(CheckAll);
  if not Any then Fail('no case is named ' + UnicodeString(ParamStr(1)));
  if Failures > 0 then
  begin
    WriteLn(Failures, ' checks failed');
    Halt(1);
  end;
  WriteLn('set-up without memory: ok');
end.
